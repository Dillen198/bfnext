/*
Copyright 2024 Eric Stokes.

This file is part of bflib.

bflib is free software: you can redistribute it and/or modify it under
the terms of the GNU Affero Public License as published by the Free
Software Foundation, either version 3 of the License, or (at your
option) any later version.

bflib is distributed in the hope that it will be useful, but WITHOUT
ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero Public License
for more details.
*/

use std::sync::Arc;

use super::{
    Db,
    ephemeral::SlotInfo,
    group::DeployKind,
    objective::{ObjGroup, ObjGroupClass},
};
use crate::{
    bg::Task,
    db::{
        MapS,
        logistics::Warehouse,
        objective::{Objective, Zone},
    },
    group, group_health, group_mut,
    landcache::LandCache,
    objective, objective_mut,
    spawnctx::{Despawn, SpawnCtx, SpawnLoc},
    unit, unit_mut,
};
use anyhow::{Context, Result, anyhow, bail};
use bfprotocols::{
    cfg::{Cfg, SpecialSamSiteCfg, SpecialSamUnitCfg, UnitTag, Vehicle},
    db::{
        group::GroupId,
        objective::{ObjectiveId, ObjectiveKind},
    },
    perf::PerfInner,
    stats::Stat,
};
use chrono::prelude::*;
use compact_str::{CompactString, format_compact};
use dcso3::land::SurfaceType;
use dcso3::{
    LuaVec2, LuaVec3, MizLua, String, Vector2, Vector3, centroid2d,
    coalition::Side,
    controller::PointType,
    coord::Coord,
    country::Country,
    env::miz::{Group, GroupKind, Miz, MizIndex, Skill, TriggerZone, TriggerZoneTyp},
    land::Land,
    net::Net,
    trigger::Trigger,
};
use enumflags2::BitFlags;
use fxhash::{FxHashMap, FxHashSet};
use log::{debug, error, info, warn};
use smallvec::SmallVec;
use tokio::sync::mpsc::UnboundedSender;

/// Tags marking a group as owned by in-memory scheduler state that does not
/// survive a restart. `respawn_after_load` drops every group carrying one of
/// these instead of respawning it with nothing left to manage it.
const SESSION_SCOPED_TAGS: &[UnitTag] = &[UnitTag::CAP, UnitTag::EventSpawn];

impl Db {
    /// objectives are just trigger zones named according to type codes
    /// the first caracter is the type of the zone
    /// O - Objective
    /// G - Group within an objective
    /// T - Generic trigger zone, ignored by the engine
    ///
    /// Then a 2 character type code
    /// - AB: Airbase
    /// - FO: Fob
    /// - SA: Sam site
    /// - LO: Logistics Objective
    /// - CC: Command Center (IADN network node -- see mizinit's SAM-site
    ///   auto-linking pass)
    ///
    /// Then a 1 character code for the default owner
    /// followed by the display name
    /// - R: Red
    /// - B: Blue
    /// - N: Neutral
    ///
    /// So e.g. Tblisi would be OABBTBLISI -> Objective, Airbase, Default to Blue, named Tblisi
    fn init_objective(
        &mut self,
        lua: MizLua,
        zone: TriggerZone,
        name: &str,
    ) -> Result<()> {
        fn side_and_name(s: &str) -> Result<(Side, String)> {
            if let Some(name) = s.strip_prefix("R") {
                Ok((Side::Red, String::from(name)))
            } else if let Some(name) = s.strip_prefix("B") {
                Ok((Side::Blue, String::from(name)))
            } else if let Some(name) = s.strip_prefix("N") {
                Ok((Side::Neutral, String::from(name)))
            } else {
                bail!("invalid default coalition {s} expected B, R, or N prefix")
            }
        }
        let (kind, owner, name) = if let Some(name) = name.strip_prefix("AB") {
            let (side, name) = side_and_name(name)?;
            (ObjectiveKind::Airbase, side, name)
        } else if let Some(name) = name.strip_prefix("FO") {
            let (side, name) = side_and_name(name)?;
            (ObjectiveKind::Fob, side, name)
        } else if let Some(name) = name.strip_prefix("LO") {
            let (side, name) = side_and_name(name)?;
            (ObjectiveKind::Logistics, side, name)
        } else if let Some(name) = name.strip_prefix("NB") {
            let (side, name) = side_and_name(name)?;
            (ObjectiveKind::NavalBase, side, name)
        } else if let Some(name) = name.strip_prefix("CG") {
            info!(
                "[CARRIER_OBJ_INIT] Parsing carrier group objective, remaining name: {}",
                name
            );
            let (side, name) = side_and_name(name)?;
            info!("[CARRIER_OBJ_INIT] Side: {:?}, Name: {}", side, name);
            (
                ObjectiveKind::CarrierGroup {
                    carrier_template: String::default(),
                    waypoint: None,
                    parent_naval_base: None,
                    repair_start_time: None,
                },
                side,
                name,
            )
        } else if let Some(name) = name.strip_prefix("FAC") {
            let (side, name) = side_and_name(name)?;
            let production_rate = self
                .ephemeral
                .cfg
                .factory
                .as_ref()
                .map(|f| f.production_rate)
                .unwrap_or(100);
            (
                ObjectiveKind::Factory { production_rate, last_production_ts: None },
                side,
                name,
            )
        } else if let Some(name) = name.strip_prefix("CC") {
            let (side, name) = side_and_name(name)?;
            (ObjectiveKind::CommandCenter, side, name)
        } else {
            bail!(
                "invalid objective type for {name}, expected AB, FO, LO, NB, CG, FAC, or CC"
            )
        };
        let id = ObjectiveId::new();
        let mut logistics_detached = false;
        let mut unlimited_supply = false;
        let mut unlimited_aircraft = false;
        for pr in zone.properties()? {
            let pr = pr?;
            if &*pr.key == "LOGISTICS_DETACHED" {
                let v = pr.value.to_ascii_lowercase();
                if &*v == "true" {
                    logistics_detached = true;
                } else if &*v == "false" {
                    logistics_detached = false;
                } else {
                    bail!("invalid value of LOGISTICS_DETACHED {v}")
                }
            } else if &*pr.key == "UNLIMITED_SUPPLY" {
                let v = pr.value.to_ascii_lowercase();
                if &*v == "true" {
                    unlimited_supply = true;
                } else if &*v == "false" {
                    unlimited_supply = false;
                } else {
                    bail!("invalid value of UNLIMITED_SUPPLY {v}")
                }
            } else if &*pr.key == "UNLIMITED_AIRCRAFTS" {
                let v = pr.value.to_ascii_lowercase();
                if &*v == "true" {
                    unlimited_aircraft = true;
                } else if &*v == "false" {
                    unlimited_aircraft = false;
                } else {
                    bail!("invalid value of UNLIMITED_AIRCRAFTS {v}")
                }
            } else {
                bail!("invalid objective property {pr:?}")
            }
        }
        let zone = match zone.typ()? {
            TriggerZoneTyp::Quad(points) => Zone::Quad {
                pos: centroid2d([points.p0.0, points.p1.0, points.p2.0, points.p3.0]),
                points,
            },
            TriggerZoneTyp::Circle { radius } => {
                Zone::Circle { pos: zone.pos()?, radius }
            }
        };
        let obj = Objective {
            id,
            spawned: false,
            enabled: false,
            threatened: false,
            zone,
            name: name.clone(),
            kind,
            owner,
            groups: MapS::new(),
            health: 0,
            logi: 0,
            infantry: 0,
            aircraft: 100,
            supply: 0,
            fuel: 0,
            last_change_ts: self.ephemeral.now(),
            last_threatened_ts: self.ephemeral.now(),
            warehouse: Warehouse::default(),
            points: 0,
            capture_hold: vec![],
            capture_hold_ts: None,
            capture_hold_progress: 0.,
            capture_hold_tick: None,
            capture_hold_in_zone_ts: None,
            capture_hold_stalled: false,
            logistics_detached,
            unlimited_supply,
            unlimited_aircraft,
            priority: false,
            last_activate: DateTime::<Utc>::default(),
            // initialized by load
            threat_pos3: Vector3::default(),
        };
        match obj.kind {
            ObjectiveKind::Logistics => {
                self.persisted.logistics_hubs.insert_cow(id);
            }
            ObjectiveKind::NavalBase => {
                self.persisted.naval_bases.insert_cow(id);
            }
            ObjectiveKind::CarrierGroup { .. } => {
                info!(
                    "[CARRIER_OBJ] Created carrier group objective: {} (id: {:?}, owner: {:?})",
                    name, id, owner
                );
                self.persisted.carrier_groups.insert_cow(id);
            }
            ObjectiveKind::Factory { .. } => {
                self.persisted.factories.insert_cow(id);
            }
            ObjectiveKind::CommandCenter => {
                self.persisted.command_centers.insert_cow(id);
            }
            _ => {}
        }
        let pos = zone.pos();
        let llpos =
            Coord::singleton(lua)?.lo_to_ll(LuaVec3(Vector3::new(pos.x, 0., pos.y)))?;
        self.ephemeral.stat(Stat::Objective {
            name: name.clone(),
            id,
            kind: obj.kind.clone(),
            owner: obj.owner,
            pos: llpos,
        });
        self.persisted.objectives.insert_cow(id, obj);
        self.persisted.objectives_by_name.insert_cow(name, id);
        Ok(())
    }

    /// Objective groups are trigger zones with the first character set to G. They are then a template
    /// name, followed by # and a number. They are associated with an objective by proximity.
    /// e.g. GRIRSRAD#001 would be the 1st instantiation of the template RIRSRAD, which must
    /// correspond to a group in the miz file. There is one special template name called (R|B|N)LOGI
    /// which corresponds to the logistics template for objectives
    fn init_objective_group(
        &mut self,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        _miz: &Miz,
        zone: TriggerZone,
        side: Side,
        name: &str,
    ) -> Result<()> {
        let pos = zone.pos()?;
        let obj = {
            let mut iter = self.persisted.objectives.into_iter();
            loop {
                match iter.next() {
                    None => bail!("group {:?} isn't associated with an objective", name),
                    Some((id, obj)) => {
                        if obj.zone.contains(pos) {
                            break *id;
                        }
                    }
                }
            }
        };
        let gid = self.add_group(
            spctx,
            idx,
            side,
            SpawnLoc::AtPos {
                pos,
                offset_direction: Vector2::default(),
                group_heading: 0.,
            },
            name,
            DeployKind::Objective { origin: obj },
            BitFlags::empty(),
        )?;
        let o = objective_mut!(self, obj)?;
        o.groups.get_or_default_cow(side).insert_cow(gid);
        let owner = o.owner;
        self.persisted.objectives_by_group.insert_cow(gid, obj);
        if side != owner {
            for uid in group!(self, gid)?.units.clone().into_iter() {
                unit_mut!(self, uid)?.dead = true;
            }
        }
        Ok(())
    }

    /// Safety net for the "G" trigger-zone coverage pass above: if an
    /// objective that needs a logistics-defense group (Airbase/Fob/Farp/
    /// Logistics) has no G<template> coverage zone placed for it -- meaning
    /// the proximity pass above never associated one with it -- spawn one
    /// directly from the standard RLOGI/BLOGI template at the objective's
    /// own zone center instead of leaving it permanently defenseless.
    ///
    /// A missing coverage zone is an easy mission-authoring mistake (add a
    /// new base, forget its logistics marker) and otherwise leaves that
    /// objective's Logi stat stuck at 0% forever -- there's no group there
    /// for a repair crate or auto-repair to ever revive. This makes correct
    /// logistics coverage a property of the engine, not something every
    /// mission version has to get exactly right by hand.
    /// Remove LOGI / LOGIA / LOGIB / DEPOT / FUEL groups that are already in
    /// the save from a campaign that started before `logi_from_scenery` was
    /// turned on.
    ///
    /// `init_objective_groups` only skips spawning these on a *fresh* campaign
    /// init. An existing save still carries them in `persisted.groups`, so they
    /// keep respawning on every load, keep counting against objective health,
    /// and keep dropping invisible FARP pads on runways -- the mode looks like
    /// it isn't working at all. This runs at load, before anything is queued
    /// for spawn, so an in-progress campaign converts without a reset.
    ///
    /// Deliberately also drops the units from their objective's group set: the
    /// health fraction is computed over that set, and leaving stale ids in it
    /// would make every affected objective read as permanently damaged.
    /// Drop every crate carried over from the previous session.
    ///
    /// Crates are a delivery in progress, not campaign state. The physical
    /// ones are tracked in `ephemeral.c130_crates`, which does NOT survive a
    /// restart -- so a crate that came back with the save came back as a
    /// static nobody could unpack, load or clear, and they accumulated at
    /// every logistics base across restarts. Anything a player actually
    /// finished is already a deployed group and is unaffected; an unfinished
    /// delivery has to be flown again.
    pub(super) fn purge_carried_over_crates(&mut self) -> Result<()> {
        let doomed: SmallVec<[GroupId; 64]> =
            self.persisted.crates.into_iter().copied().collect();
        self.ephemeral.c130_crates.clear();
        if doomed.is_empty() {
            return Ok(());
        }
        let (mut blue, mut red) = (0usize, 0usize);
        for gid in &doomed {
            match self.persisted.groups.get(gid).map(|g| g.side) {
                Some(Side::Blue) => blue += 1,
                Some(Side::Red) => red += 1,
                Some(Side::Neutral) | None => (),
            }
            if let Err(e) = self.delete_group(gid) {
                warn!("[CRATE] could not drop carried-over crate {gid}: {e:?}");
            }
        }
        info!(
            "[CRATE] dropped {} crate(s) left over from the previous session (blue {blue}, red {red})",
            doomed.len()
        );
        // Tell the crews, or a staged pile that simply isn't there any more
        // looks like the engine ate it. Held back a few minutes: nobody is
        // connected yet while the mission is still loading.
        for (side, n) in [(Side::Blue, blue), (Side::Red, red)] {
            if n > 0 {
                self.ephemeral.queue_restart_notice(
                    chrono::Duration::minutes(5),
                    side,
                    format_compact!(
                        "{n} staged crate(s) were cleared by the server restart -- \
                         unfinished deliveries have to be flown again"
                    ),
                );
            }
        }
        self.ephemeral.dirty();
        Ok(())
    }

    pub(super) fn purge_logi_family_groups(&mut self) -> Result<()> {
        if self.ephemeral.cfg.logi_from_scenery.is_none() {
            return Ok(());
        }
        let doomed: SmallVec<[GroupId; 64]> = self
            .persisted
            .groups
            .into_iter()
            .filter(|(_, g)| {
                // Only objective garrison groups -- never a player deployable,
                // a crate, or a troop squad that happens to be named similarly.
                matches!(
                    g.origin,
                    DeployKind::Objective { .. } | DeployKind::ObjectiveDeprecated
                ) && super::objective::is_logi_family_template(g.template_name.as_str())
            })
            .map(|(gid, _)| *gid)
            .collect();
        if doomed.is_empty() {
            return Ok(());
        }
        for gid in &doomed {
            if let Some(oid) = self.persisted.objectives_by_group.get(gid).copied()
                && let Some(obj) = self.persisted.objectives.get_mut_cow(&oid)
            {
                for (_, gids) in obj.groups.iter_mut_cow() {
                    gids.remove_cow(gid);
                }
            }
            self.persisted.objectives_by_group.remove_cow(gid);
            if let Err(e) = self.delete_group(gid) {
                warn!("[LOGI_SCENERY] could not drop logi group {gid}: {e:?}");
            }
        }
        info!(
            "[LOGI_SCENERY] dropped {} carried-over LOGI/DEPOT/FUEL group(s) from the save -- \
             objective logistics now comes from the map's own buildings",
            doomed.len()
        );
        self.ephemeral.dirty();
        self.warn_objectives_without_substance();
        Ok(())
    }

    /// Flag objectives that now have neither garrison units nor any tracked
    /// map building. Their health can never fall, so they can never reach the
    /// `captureable()` threshold and can never be taken -- an invisible dead
    /// end in the campaign. It is a mission-design problem (a trigger zone
    /// sitting on empty terrain), not something the engine can paper over, so
    /// say so loudly at load rather than letting players find out by bombing a
    /// base for an hour with nothing happening.
    fn warn_objectives_without_substance(&self) {
        let mut orphans: SmallVec<[CompactString; 8]> = SmallVec::new();
        for (oid, obj) in &self.persisted.objectives {
            if obj.kind().is_special_sam_site()
                || matches!(obj.kind(), ObjectiveKind::CarrierGroup { .. })
            {
                continue;
            }
            let units =
                obj.groups().get(&obj.owner).map(|g| g.into_iter().count()).unwrap_or(0);
            let buildings =
                self.ephemeral.scenery_total_by_objective.get(oid).copied().unwrap_or(0);
            if units == 0 && buildings == 0 {
                orphans.push(CompactString::from(obj.name.as_str()));
            }
        }
        if !orphans.is_empty() {
            warn!(
                "[LOGI_SCENERY] {} objective(s) have no garrison units AND no logistics buildings \
                 in their zone, so they can never be bombed down to a capturable state: {}. Move \
                 the trigger zone over real map infrastructure, or give it a garrison template.",
                orphans.len(),
                orphans.join(", ")
            );
        }
    }

    pub fn ensure_default_logi_coverage(
        &mut self,
        spctx: &SpawnCtx,
        idx: &MizIndex,
    ) -> Result<()> {
        // logi_from_scenery replaces spawned logi groups with the map-building
        // mechanic -- there is deliberately nothing to fall back to here.
        if self.ephemeral.cfg.logi_from_scenery.is_some() {
            return Ok(());
        }
        let targets: SmallVec<[(ObjectiveId, Side, Vector2); 64]> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(_, obj)| {
                matches!(
                    obj.kind,
                    ObjectiveKind::Airbase
                        | ObjectiveKind::Fob
                        | ObjectiveKind::Farp { .. }
                        | ObjectiveKind::Logistics
                        | ObjectiveKind::NavalBase
                )
            })
            .map(|(oid, obj)| (*oid, obj.owner, obj.zone.pos()))
            .collect();

        let land = Land::singleton(spctx.lua())?;
        for (oid, owner, pos) in targets {
            // The objective zone centre can sit over water (naval bases,
            // coastal airfields). Ground logi units can't spawn there, so
            // probe outward on a ring for the nearest dry point.
            let land_pos = {
                let dry = |p: Vector2| {
                    matches!(
                        land.get_surface_type(LuaVec2(p)),
                        Ok(SurfaceType::Land | SurfaceType::Road | SurfaceType::Runway)
                    )
                };
                if dry(pos) {
                    Some(pos)
                } else {
                    let mut found = None;
                    'search: for r in [200.0, 500.0, 1000.0, 2000.0, 3500.0] {
                        for k in 0..12 {
                            let a = k as f64 * std::f64::consts::TAU / 12.0;
                            let p = pos + Vector2::new(a.cos() * r, a.sin() * r);
                            if dry(p) {
                                found = Some(p);
                                break 'search;
                            }
                        }
                    }
                    found
                }
            };
            let Some(land_pos) = land_pos else {
                warn!(
                    "[LOGI_FALLBACK] objective {:?} has no dry ground near its zone centre -- skipping default logi coverage",
                    oid
                );
                continue;
            };
            for side in [Side::Red, Side::Blue] {
                let obj = objective!(self, oid)?;
                let has_logi = obj.groups.get(&side).is_some_and(|gids| {
                    gids.into_iter().any(|gid| {
                        group!(self, *gid).map(|g| g.class.is_logi()).unwrap_or(false)
                    })
                });
                if has_logi {
                    continue;
                }
                let template_name = match side {
                    Side::Red => "RLOGI",
                    Side::Blue => "BLOGI",
                    Side::Neutral => continue,
                };
                if spctx
                    .get_template_ref(idx, GroupKind::Any, side, template_name)
                    .is_err()
                {
                    continue;
                }
                let gid = match self.add_group(
                    spctx,
                    idx,
                    side,
                    SpawnLoc::AtPos {
                        pos: land_pos,
                        offset_direction: Vector2::default(),
                        group_heading: 0.,
                    },
                    template_name,
                    DeployKind::Objective { origin: oid },
                    BitFlags::empty(),
                ) {
                    Ok(gid) => gid,
                    Err(e) => {
                        warn!(
                            "[LOGI_FALLBACK] objective {:?} side {:?}: could not place {}: {:?}",
                            oid, side, template_name, e
                        );
                        continue;
                    }
                };
                let o = objective_mut!(self, oid)?;
                o.groups.get_or_default_cow(side).insert_cow(gid);
                self.persisted.objectives_by_group.insert_cow(gid, oid);
                if side != owner {
                    for uid in group!(self, gid)?.units.clone().into_iter() {
                        unit_mut!(self, uid)?.dead = true;
                    }
                }
                info!(
                    "[LOGI_FALLBACK] objective {:?} had no coverage zone for side {:?}, spawned default {} group",
                    oid, side, template_name
                );
            }
        }
        Ok(())
    }

    fn init_carrier_template_groups(
        &mut self,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        miz: &Miz,
        lua: MizLua,
        create_objectives: bool,
    ) -> Result<()> {
        use dcso3::coord::Coord;

        // Index carrier template groups from the miz ship groups
        // These are late-activated ship groups with CARRIER in their name
        // Also create the carrier group objective at the ship's location (if create_objectives is true)
        for side in Side::ALL {
            let coa = miz.coalition(side)?;
            for country in coa.countries()? {
                let country = country?;
                for ship_group in country.ships()? {
                    let ship_group = ship_group?;
                    let name = ship_group.name()?;
                    // Only index groups with CARRIER in the name (template groups)
                    if name.contains("CARRIER") {
                        info!("[CARRIER_TEMPLATE] Indexing ship group: {}", name);

                        // Check if a group with this template name already exists in the database
                        // This prevents duplicate groups when re-indexing after load
                        // Exact match: RCARRIER and RCARRIER2 are distinct
                        // task forces -- a `starts_with` here would make one
                        // suppress creation of the other.
                        let already_exists = self
                            .persisted
                            .groups
                            .into_iter()
                            .any(|(_, g)| g.template_name.as_str() == name.as_str());
                        if already_exists {
                            info!(
                                "[CARRIER_TEMPLATE] Skipping {} - already exists in database",
                                name
                            );
                            continue;
                        }

                        // Get the group's position from the first unit
                        let first_unit = ship_group.units()?.into_iter().next();
                        let first_unit = match first_unit {
                            Some(Ok(unit)) => unit,
                            Some(Err(e)) => {
                                error!(
                                    "[CARRIER_TEMPLATE] Failed to get first unit: {}",
                                    e
                                );
                                continue;
                            }
                            None => {
                                error!("[CARRIER_TEMPLATE] Ship group has no units");
                                continue;
                            }
                        };
                        let pos = first_unit.pos()?;

                        // Create the carrier group objective at this location (only on initial load)
                        // But first check if one already exists for this side (from trigger zone parsing)
                        let obj_id = if create_objectives {
                            // Check if a carrier group objective already exists for this side
                            let existing_cg = self
                                .persisted
                                .carrier_groups
                                .into_iter()
                                .find(|cg_id| {
                                    self.persisted
                                        .objectives
                                        .get(cg_id)
                                        .map(|obj| obj.owner == side)
                                        .unwrap_or(false)
                                })
                                .cloned();

                            if let Some(existing_id) = existing_cg {
                                info!(
                                    "[CARRIER_TEMPLATE] Using existing carrier group objective for {:?} side",
                                    side
                                );
                                Some(existing_id)
                            } else {
                                let obj_id = ObjectiveId::new();
                                let obj_name = format!(
                                    "{} Strike Group",
                                    if side == Side::Red { "Red" } else { "Blue" }
                                );

                                // Create a circular zone around the carrier's position (5000m radius)
                                let zone = Zone::Circle { pos, radius: 5000.0 };

                                let obj = Objective {
                                    id: obj_id,
                                    spawned: false,
                                    enabled: true,
                                    threatened: false,
                                    zone,
                                    name: obj_name.clone().into(),
                                    kind: ObjectiveKind::CarrierGroup {
                                        carrier_template: name.clone(),
                                        waypoint: None,
                                        parent_naval_base: None,
                                        repair_start_time: None,
                                    },
                                    owner: side,
                                    groups: MapS::new(),
                                    health: 100,
                                    logi: 100,
                                    infantry: 0,
                                    aircraft: 100,
                                    supply: 100,
                                    fuel: 100,
                                    last_change_ts: self.ephemeral.now(),
                                    last_threatened_ts: self.ephemeral.now(),
                                    warehouse: Warehouse::default(),
                                    points: 0,
                                    capture_hold: vec![],
                                    capture_hold_ts: None,
                                    capture_hold_progress: 0.,
                                    capture_hold_tick: None,
                                    capture_hold_in_zone_ts: None,
                                    capture_hold_stalled: false,
                                    logistics_detached: true,
                                    unlimited_supply: false,
                                    unlimited_aircraft: false,
                                    priority: false,
                                    last_activate: DateTime::<Utc>::default(),
                                    threat_pos3: Vector3::default(),
                                };

                                info!(
                                    "[CARRIER_OBJ] Created carrier group objective: {}",
                                    obj_name
                                );

                                // Register the objective
                                self.persisted.carrier_groups.insert_cow(obj_id);

                                let llpos = Coord::singleton(lua)?
                                    .lo_to_ll(LuaVec3(Vector3::new(pos.x, 0., pos.y)))?;
                                self.ephemeral.stat(Stat::Objective {
                                    name: obj_name.clone().into(),
                                    id: obj_id,
                                    kind: obj.kind.clone(),
                                    owner: obj.owner,
                                    pos: llpos,
                                });

                                self.persisted.objectives.insert_cow(obj_id, obj);
                                self.persisted
                                    .objectives_by_name
                                    .insert_cow(obj_name.into(), obj_id);

                                Some(obj_id)
                            }
                        } else {
                            None
                        };

                        // Add the ship group to the database
                        info!(
                            "[CARRIER_TEMPLATE] About to add ship group {} to database",
                            name
                        );
                        let gid = match self.add_group(
                            spctx,
                            idx,
                            side,
                            SpawnLoc::AtPos {
                                pos,
                                offset_direction: Vector2::default(),
                                group_heading: 0.,
                            },
                            &name,
                            if let Some(oid) = obj_id {
                                DeployKind::Objective { origin: oid }
                            } else {
                                DeployKind::ObjectiveDeprecated
                            },
                            BitFlags::empty(),
                        ) {
                            Ok(gid) => gid,
                            Err(e) => {
                                error!(
                                    "[CARRIER_TEMPLATE] Failed to add group {}: {}",
                                    name, e
                                );
                                continue;
                            }
                        };

                        info!(
                            "[CARRIER_TEMPLATE] Added ship group {} with GroupId {:?}",
                            name, gid
                        );

                        // If we created an objective, link the group to it immediately
                        if let Some(oid) = obj_id {
                            let obj = objective_mut!(self, &oid)?;
                            obj.groups.get_or_default_cow(side).insert_cow(gid);
                            self.persisted.objectives_by_group.insert_cow(gid, oid);
                            info!(
                                "[CARRIER_TEMPLATE] Linked group {:?} to objective {:?}",
                                gid, oid
                            );
                        }
                    }
                }
            }
        }
        Ok(())
    }

    fn init_carrier_groups(&mut self, miz: &Miz) -> Result<()> {
        use super::objective::ObjGroupClass;

        info!("[CARRIER_INIT] Starting init_carrier_groups");

        // Valid carrier task-force template names, straight from the miz ship
        // groups (e.g. RCARRIER, RCARRIER2, BCARRIER, BCARRIER2). Any
        // persisted carrier group whose template_name isn't one of these is
        // a leftover from an older buggy build (some carried a mangled
        // template_name like "RCARRIER-2023"); it gets deleted here and
        // init_carrier_template_groups (already run) recreates a clean copy.
        let mut valid_names: FxHashSet<String> = FxHashSet::default();
        for side in Side::ALL {
            let coa = miz.coalition(side)?;
            for country in coa.countries()? {
                let country = country?;
                for ship_group in country.ships()? {
                    let name = ship_group?.name()?;
                    if name.contains("CARRIER") {
                        valid_names.insert(name);
                    }
                }
            }
        }
        info!("[CARRIER_INIT] valid carrier templates from miz: {:?}", valid_names);

        // (gid, side, template_name, unit centroid) for every persisted
        // carrier task-force group.
        let mut cgs: Vec<(GroupId, Side, String, Vector2)> = self
            .persisted
            .groups
            .into_iter()
            .filter_map(|(gid, group)| {
                if group.name.contains("CARRIER") && matches!(group.class, ObjGroupClass::Naval) {
                    let mut sum = Vector2::default();
                    let mut n = 0u32;
                    for uid in &group.units {
                        if let Some(u) = self.persisted.units.get(uid) {
                            sum += u.pos;
                            n += 1;
                        }
                    }
                    let pos = if n > 0 { sum / n as f64 } else { Vector2::default() };
                    info!("[CARRIER_INIT] found carrier group {} tmpl={} side={:?} at ({:.0},{:.0})",
                          group.name, group.template_name, group.side, pos.x, pos.y);
                    Some((*gid, group.side, group.template_name.clone(), pos))
                } else {
                    None
                }
            })
            .collect();

        let carrier_ids: Vec<ObjectiveId> =
            self.persisted.carrier_groups.into_iter().copied().collect();
        info!(
            "[CARRIER_INIT] {} carrier task-force group(s), {} carrier objective(s): {:?}",
            cgs.len(),
            carrier_ids.len(),
            carrier_ids
        );

        // Home side per carrier objective, from its NAME ("Red Strike Group"
        // / "Blue Strike Group") -- drift-immune, unlike the zone position.
        let mut home_by_oid: FxHashMap<ObjectiveId, Side> = FxHashMap::default();
        for cg_id in &carrier_ids {
            let obj = objective!(self, cg_id)?;
            let home = if obj.name.starts_with("Red") {
                Side::Red
            } else if obj.name.starts_with("Blue") {
                Side::Blue
            } else {
                Side::Neutral
            };
            home_by_oid.insert(*cg_id, home);
        }

        // --- Delete corrupt / duplicate carrier task-force groups ---
        // Keep a group only if its template_name is a current miz carrier
        // template AND it's the lowest-GroupId group with that template.
        // Everything else (mangled template_name from an old build, or a
        // second copy of a template) is deleted -- two groups from one
        // template collide on DCS deck-airbase unit names. Skip the whole
        // pass if the miz gave us no carrier templates (parse failure) so we
        // don't wipe every carrier group.
        if !valid_names.is_empty() {
            let mut best: FxHashMap<String, GroupId> = FxHashMap::default();
            for (gid, _, tmpl, _) in &cgs {
                if valid_names.contains(tmpl) {
                    best.entry(tmpl.clone())
                        .and_modify(|b| {
                            if gid < b {
                                *b = *gid;
                            }
                        })
                        .or_insert(*gid);
                }
            }
            let keep = |gid: &GroupId, tmpl: &String| {
                valid_names.contains(tmpl) && best.get(tmpl) == Some(gid)
            };
            let doomed: Vec<(GroupId, String)> = cgs
                .iter()
                .filter(|(g, _, t, _)| !keep(g, t))
                .map(|(g, _, t, _)| (*g, t.clone()))
                .collect();
            for (gid, tmpl) in doomed {
                let gname =
                    group!(self, &gid).map(|g| g.name.to_string()).unwrap_or_default();
                info!(
                    "[CARRIER_INIT] deleting stale carrier group {:?} ({} / tmpl {})",
                    gid, gname, tmpl
                );
                // Despawn by name ONLY for a mangled/unknown template name --
                // that name is unique so it can't hit a live carrier. A
                // duplicate of a VALID template (e.g. a second "RCARRIER")
                // shares its DCS group name with the real one, so despawning
                // by name could kill the wrong ship; just drop it from the DB
                // (nothing is spawned yet at init time anyway) and let the
                // real group spawn.
                if !valid_names.contains(&tmpl) {
                    self.ephemeral
                        .push_despawn(gid, Despawn::GroupByName(tmpl.to_string()));
                    if !gname.is_empty() && gname != tmpl.as_str() {
                        self.ephemeral.push_despawn(gid, Despawn::GroupByName(gname));
                    }
                }
                self.persisted.objectives_by_group.remove_cow(&gid);
                if let Err(e) = self.delete_group(&gid) {
                    error!(
                        "[CARRIER_INIT] failed to delete stale carrier group {:?}: {:?}",
                        gid, e
                    );
                }
            }
            cgs.retain(|(g, _, t, _)| keep(g, t));
        }

        // Wipe every carrier objective's task-force group list (any naval
        // CARRIER group, plus dead references) -- rebuilt below.
        for cg_id in &carrier_ids {
            let stale: SmallVec<[(Side, GroupId); 8]> = {
                let obj = objective!(self, cg_id)?;
                (&obj.groups)
                    .into_iter()
                    .flat_map(|(s, set)| {
                        let s = *s;
                        set.into_iter()
                            .copied()
                            .filter(|g| {
                                self.persisted
                                    .groups
                                    .get(g)
                                    .map(|grp| {
                                        grp.name.contains("CARRIER")
                                            && matches!(grp.class, ObjGroupClass::Naval)
                                    })
                                    .unwrap_or(true)
                            })
                            .map(move |g| (s, g))
                    })
                    .collect()
            };
            for (s, g) in stale {
                if let Some(set) = objective_mut!(self, cg_id)?.groups.get_mut_cow(&s) {
                    set.remove_cow(&g);
                }
            }
        }

        // --- Assign each task force to a carrier objective BY NAME ---
        // Each carrier objective holds BOTH sides' task forces (co-located
        // in the miz). The naming convention picks which objective a group
        // belongs to, drift- and zone-collapse-immune:
        //   "<X>CARRIER"  -> the objective whose home side is X
        //   "<X>CARRIER2" -> the objective whose home side is the OTHER side
        //                    (X's reserve, pre-placed to take over when X
        //                    captures the enemy carrier station)
        // Falls back to the nearest carrier objective if the name doesn't
        // resolve. The group whose side == the objective's owner is LIVE
        // (spawned); the other side's group is a RESERVE (units dead) that
        // flip_carrier_group_owner resurrects in place on capture.
        let mut live_taken: FxHashSet<(ObjectiveId, Side)> = FxHashSet::default();
        for (gid, g_side, tmpl, g_pos) in cgs.iter().cloned() {
            let suffixed = tmpl
                .rsplit("CARRIER")
                .next()
                .map(|s| s.chars().any(|c| c.is_ascii_digit()))
                .unwrap_or(false);
            let want_home = if suffixed { g_side.opposite() } else { g_side };
            let target = carrier_ids
                .iter()
                .copied()
                .find(|oid| home_by_oid.get(oid).copied() == Some(want_home))
                .or_else(|| {
                    carrier_ids.iter().copied().min_by(|a, b| {
                        let pa =
                            objective!(self, a).map(|o| o.zone.pos()).unwrap_or_default();
                        let pb =
                            objective!(self, b).map(|o| o.zone.pos()).unwrap_or_default();
                        na::distance_squared(&pa.into(), &g_pos.into())
                            .partial_cmp(&na::distance_squared(&pb.into(), &g_pos.into()))
                            .unwrap()
                    })
                });
            let Some(cg_id) = target else { continue };

            let owner = objective!(self, &cg_id)?.owner;
            let cg_name = objective!(self, &cg_id)?.name.clone();
            let effective_owner = if owner == Side::Neutral {
                home_by_oid.get(&cg_id).copied().unwrap_or(Side::Neutral)
            } else {
                owner
            };
            let live = g_side == effective_owner && live_taken.insert((cg_id, g_side));

            objective_mut!(self, &cg_id)?
                .groups
                .get_or_default_cow(g_side)
                .insert_cow(gid);
            self.persisted.objectives_by_group.insert_cow(gid, cg_id);
            group_mut!(self, &gid)?.origin = DeployKind::Objective { origin: cg_id };

            let uids: SmallVec<[bfprotocols::db::group::UnitId; 8]> =
                group!(self, &gid)?.units.into_iter().copied().collect();
            for uid in &uids {
                unit_mut!(self, uid)?.dead = !live;
            }

            if live {
                if let Zone::Circle { pos, .. } = &mut objective_mut!(self, &cg_id)?.zone
                {
                    *pos = g_pos;
                }
                self.ephemeral.push_spawn(gid);
                let template_name = group!(self, &gid)?.template_name.clone();
                if let ObjectiveKind::CarrierGroup { carrier_template, .. } =
                    &mut objective_mut!(self, &cg_id)?.kind
                {
                    *carrier_template = template_name.clone();
                }
                info!(
                    "[CARRIER_INIT] {} LIVE {} {:?} ({:?})",
                    cg_name, tmpl, gid, g_side
                );
            } else {
                // Reserve task force: keep it out of the DCS world. Push a
                // despawn by template name too -- if the mission author
                // forgot to tick "Late Activation" on the reserve group it
                // spawns as an uncontrolled ship whose deck airbase would
                // otherwise shadow the live carrier's.
                self.ephemeral.push_despawn(
                    gid,
                    Despawn::GroupByName(group!(self, &gid)?.template_name.to_string()),
                );
                info!(
                    "[CARRIER_INIT] {} RESERVE {} {:?} ({:?})",
                    cg_name, tmpl, gid, g_side
                );
            }
        }

        // Mark every carrier objective spawned so cull_or_respawn_objectives
        // leaves it alone (spawned is #[serde(skip)], defaults false on load).
        for cg_id in &carrier_ids {
            objective_mut!(self, cg_id)?.spawned = true;
        }

        // A fleet objective is created at health 0 and skips the first status
        // pass in `init` (its task force is only linked here), and nothing
        // else recomputed it until one of its ships was hit. Health 0 with no
        // infantry is exactly what `captureable()` calls undefended, so every
        // fleet showed "land troops inside the ring" from the start of a
        // round. Its live ships are linked and marked alive now: score it.
        let now = self.ephemeral.now();
        for cg_id in &carrier_ids {
            self.update_objective_status(cg_id, now)?;
        }

        // Link carrier groups to their nearest naval base
        for cg_id in &self.persisted.carrier_groups.clone() {
            let cg_obj = objective!(self, &cg_id)?;
            let cg_pos = cg_obj.zone.pos();
            let cg_owner = cg_obj.owner;

            // Find the nearest naval base of the same owner
            let mut nearest_nb: Option<(ObjectiveId, f64)> = None;
            for nb_id in &self.persisted.naval_bases {
                let nb_obj = objective!(self, nb_id)?;
                if nb_obj.owner == cg_owner {
                    let nb_pos = nb_obj.zone.pos();
                    let dist_sq = na::distance_squared(&cg_pos.into(), &nb_pos.into());
                    if let Some((_, best_dist)) = nearest_nb {
                        if dist_sq < best_dist {
                            nearest_nb = Some((*nb_id, dist_sq));
                        }
                    } else {
                        nearest_nb = Some((*nb_id, dist_sq));
                    }
                }
            }

            // Set the parent naval base
            if let Some((nb_id, _)) = nearest_nb {
                let cg_name = objective!(self, cg_id)?.name.clone();
                let nb_name = objective!(self, nb_id)?.name.clone();
                let cg_obj = objective_mut!(self, cg_id)?;
                if let ObjectiveKind::CarrierGroup { parent_naval_base, .. } =
                    &mut cg_obj.kind
                {
                    *parent_naval_base = Some(nb_id);
                    info!("linked carrier group {} to naval base {}", cg_name, nb_name);
                }
            } else {
                let cg_name = objective!(self, cg_id)?.name.clone();
                debug!("no naval base found for carrier group {}", cg_name);
            }
        }

        // Score every fleet now its task force is linked. A carrier objective
        // starts a fresh round at health 0, and nothing rescored it until one
        // of its ships was hit, so every fleet read UNDEFENDED and capturable
        // from the first minute (Southern Flank, 2 and 10 November 2026).
        let now = self.ephemeral.now();
        for cg_id in &self.persisted.carrier_groups.clone() {
            if let Err(e) = self.update_objective_status(cg_id, now) {
                warn!("[CARRIER_INIT] scoring carrier group {cg_id:?}: {e:?}");
            }
        }

        Ok(())
    }

    /// IADN: link SAM sites to their nearest friendly command center.
    /// A SAM site with no link (or whose linked command center later
    /// dies/changes hands) falls back to plain DCS AI -- see the EMCON
    /// gating in ewr.rs. Must run after init_special_sam_sites: on a fresh
    /// campaign the sites don't exist before it, and none would be linked.
    fn link_sam_sites_to_command_centers(&mut self) -> Result<()> {
        for sam_id in &self.persisted.special_sam_sites.clone() {
            let sam_obj = objective!(self, sam_id)?;
            let sam_pos = sam_obj.zone.pos();
            let sam_owner = sam_obj.owner;

            let mut nearest_cc: Option<(ObjectiveId, f64)> = None;
            for cc_id in &self.persisted.command_centers {
                let cc_obj = objective!(self, cc_id)?;
                if cc_obj.owner == sam_owner {
                    let cc_pos = cc_obj.zone.pos();
                    let dist_sq = na::distance_squared(&sam_pos.into(), &cc_pos.into());
                    if let Some((_, best_dist)) = nearest_cc {
                        if dist_sq < best_dist {
                            nearest_cc = Some((*cc_id, dist_sq));
                        }
                    } else {
                        nearest_cc = Some((*cc_id, dist_sq));
                    }
                }
            }

            if let Some((cc_id, _)) = nearest_cc {
                let sam_name = objective!(self, sam_id)?.name.clone();
                let cc_name = objective!(self, cc_id)?.name.clone();
                self.persisted.sam_command_center_link.insert_cow(*sam_id, cc_id);
                info!("linked SAM site {} to command center {}", sam_name, cc_name);
            } else {
                let sam_name = objective!(self, sam_id)?.name.clone();
                debug!("no command center found for SAM site {}", sam_name);
            }
        }

        Ok(())
    }

    fn init_special_sam_sites(
        &mut self,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        lua: MizLua,
    ) -> Result<()> {
        use super::ephemeral::SyntheticGroupSpec;
        use dcso3::group::GroupCategory;
        let sites: Vec<SpecialSamSiteCfg> = self.ephemeral.cfg.special_sam_sites.clone();
        for cfg_site in &sites {
            // On load, re-register synthetic templates for any inline groups so that
            // spawn_group can find them in ephemeral.synthetic_templates (which is cleared on restart).
            if self.persisted.objectives_by_name.get(&cfg_site.name).is_some() {
                let sides_info: [(Side, &Vec<SpecialSamUnitCfg>, Country); 2] = [
                    (Side::Red, &cfg_site.red_units, cfg_site.red_country),
                    (Side::Blue, &cfg_site.blue_units, cfg_site.blue_country),
                ];
                // Every synthetic group on the side: the main group and, when
                // there is one, the defence group (both built from inline units).
                for (side, _, country) in &sides_info {
                    if let Some(oid) =
                        self.persisted.objectives_by_name.get(&cfg_site.name)
                        && let Some(obj) = self.persisted.objectives.get(oid)
                        && let Some(groups) = obj.groups.get(side)
                    {
                        for gid in groups {
                            if let Some(g) = self.persisted.groups.get(gid)
                                && g.template_name.starts_with("@synthetic:")
                            {
                                self.ephemeral.synthetic_templates.insert(
                                    g.template_name.clone(),
                                    SyntheticGroupSpec {
                                        country: *country,
                                        category: GroupCategory::Ground,
                                    },
                                );
                            }
                        }
                    }
                }
                continue;
            }
            let id = ObjectiveId::new();
            let site_pos = Vector2::new(cfg_site.pos.x, cfg_site.pos.y);
            let zone = Zone::Circle {
                pos: site_pos,
                radius: self.ephemeral.cfg.special_sam_capture_radius_m,
            };
            let obj = Objective {
                id,
                spawned: false,
                enabled: false,
                threatened: false,
                zone,
                name: cfg_site.name.clone(),
                kind: ObjectiveKind::SpecialSamSite {},
                owner: cfg_site.coalition,
                groups: MapS::new(),
                health: 0,
                logi: 0,
                infantry: 0,
                aircraft: 100,
                supply: 0,
                fuel: 0,
                last_change_ts: self.ephemeral.now(),
                last_threatened_ts: self.ephemeral.now(),
                warehouse: Warehouse::default(),
                points: 0,
                capture_hold: vec![],
                capture_hold_ts: None,
                capture_hold_progress: 0.,
                capture_hold_tick: None,
                capture_hold_in_zone_ts: None,
                capture_hold_stalled: false,
                logistics_detached: false,
                unlimited_supply: false,
                unlimited_aircraft: false,
                priority: false,
                last_activate: DateTime::<Utc>::default(),
                threat_pos3: Vector3::default(),
            };
            self.persisted.special_sam_sites.insert_cow(id);
            let llpos = Coord::singleton(lua)?.lo_to_ll(LuaVec3(Vector3::new(
                cfg_site.pos.x,
                0.,
                cfg_site.pos.y,
            )))?;
            self.ephemeral.stat(Stat::Objective {
                name: cfg_site.name.clone(),
                id,
                kind: obj.kind.clone(),
                owner: obj.owner,
                pos: llpos,
            });
            self.persisted.objectives.insert_cow(id, obj);
            self.persisted.objectives_by_name.insert_cow(cfg_site.name.clone(), id);

            // Register a group for BOTH coalitions, just like standard objectives.
            // The non-owner side's units are marked dead so they don't count toward health.
            // When the site is captured, cull_or_respawn_objectives finds the new owner's
            // group in obj.groups and spawns it — this is the standard capture flow.
            let sides: [(Side, Option<String>, &Vec<SpecialSamUnitCfg>, Country); 2] = [
                (
                    Side::Red,
                    cfg_site.red_template.clone(),
                    &cfg_site.red_units,
                    cfg_site.red_country,
                ),
                (
                    Side::Blue,
                    cfg_site.blue_template.clone(),
                    &cfg_site.blue_units,
                    cfg_site.blue_country,
                ),
            ];
            for (side, template, inline_units, country) in &sides {
                let side = *side;
                let country = *country;
                let gid = if !inline_units.is_empty() {
                    self.add_group_from_units(
                        spctx,
                        side,
                        country,
                        inline_units,
                        DeployKind::Objective { origin: id },
                        ObjGroupClass::Lr,
                    )?
                } else if let Some(tmpl) = template {
                    // AtPosWithCenter with pos==center is a pure translation that preserves each
                    // unit's exact template position and heading (no rotation applied).
                    self.add_group(
                        spctx,
                        idx,
                        side,
                        SpawnLoc::AtPosWithCenter { pos: site_pos, center: site_pos },
                        tmpl,
                        DeployKind::Objective { origin: id },
                        BitFlags::empty(),
                    )?
                } else {
                    bail!(
                        "special SAM site '{}': {} side needs either inline units or a template",
                        cfg_site.name,
                        side
                    )
                };
                // The point defence is a group of its own (class Sr): the
                // IADN's emission control only drives the main Lr group, so
                // the defence stays hot while the SAM is dark.
                let defence = match side {
                    Side::Blue => &cfg_site.blue_defence,
                    _ => &cfg_site.red_defence,
                };
                let mut gids = vec![gid];
                if !defence.is_empty() {
                    gids.push(self.add_group_from_units(
                        spctx,
                        side,
                        country,
                        defence,
                        DeployKind::Objective { origin: id },
                        ObjGroupClass::Sr,
                    )?);
                }
                for gid in gids {
                    let o = objective_mut!(self, id)?;
                    o.groups.get_or_default_cow(side).insert_cow(gid);
                    self.persisted.objectives_by_group.insert_cow(gid, id);
                    // Mark non-owner side's units dead (same as init_objective_group)
                    if side != cfg_site.coalition {
                        for uid in group!(self, gid)?.units.clone().into_iter() {
                            unit_mut!(self, uid)?.dead = true;
                        }
                    }
                }
            }
            self.update_objective_status(&id, self.ephemeral.now())?;
        }
        Ok(())
    }

    /// Garrisons laid out unit by unit (`Cfg::garrison_layouts`): the same two
    /// groups per entry a G zone gives (one per side, the non-owner's dead
    /// until it captures the objective), but built from each unit's own
    /// position and heading instead of a template at a zone centre.
    ///
    /// A unit that stands in water is left out with a warning rather than
    /// stopping the mission, unlike a G zone's template; a group with every
    /// unit in water is left out entirely.
    fn init_garrison_layouts(&mut self, spctx: &SpawnCtx) -> Result<()> {
        let Some(layouts) = self.ephemeral.cfg.garrison_layouts.clone() else {
            return Ok(());
        };
        let land = Land::singleton(spctx.lua())?;
        let (mut groups, mut wet) = (0usize, 0usize);
        for g in &layouts.groups {
            let label =
                g.name.as_ref().map(|n| n.as_str()).unwrap_or(g.objective.as_str());
            let oid = *self.persisted.objectives_by_name.get(&g.objective).ok_or_else(
                || anyhow!("garrison {label}: no objective named {}", g.objective),
            )?;
            let owner = objective!(self, oid)?.owner;
            let sides = [
                (Side::Red, &g.red_units, layouts.red_country),
                (Side::Blue, &g.blue_units, layouts.blue_country),
            ];
            for (side, units, country) in sides {
                if units.is_empty() {
                    continue;
                }
                // vehicles must stand on land, ships in water
                let mut dry: Vec<SpecialSamUnitCfg> = Vec::with_capacity(units.len());
                for u in units {
                    let boat = self
                        .ephemeral
                        .cfg
                        .unit_classification
                        .get(u.typ.as_str())
                        .is_some_and(|t| t.contains(UnitTag::Boat));
                    let wet_here = matches!(
                        land.get_surface_type(LuaVec2(Vector2::new(u.pos.x, u.pos.y)))?,
                        SurfaceType::ShallowWater | SurfaceType::Water
                    );
                    if wet_here == boat {
                        dry.push(u.clone());
                    } else {
                        wet += 1;
                        warn!(
                            "garrison {label} ({side}): {} at ({:.0}, {:.0}) is {}, left out",
                            u.typ,
                            u.pos.x,
                            u.pos.y,
                            if boat { "on land" } else { "in water" }
                        );
                    }
                }
                if dry.is_empty() {
                    warn!(
                        "garrison {label} ({side}): no unit stands on its own surface, group left out"
                    );
                    continue;
                }
                let gid = self
                    .add_group_from_units(
                        spctx,
                        side,
                        country,
                        &dry,
                        DeployKind::Objective { origin: oid },
                        ObjGroupClass::from(g.class),
                    )
                    .with_context(|| format_compact!("placing garrison {label}"))?;
                let o = objective_mut!(self, oid)?;
                o.groups.get_or_default_cow(side).insert_cow(gid);
                self.persisted.objectives_by_group.insert_cow(gid, oid);
                if side != owner {
                    for uid in group!(self, gid)?.units.clone().into_iter() {
                        unit_mut!(self, uid)?.dead = true;
                    }
                }
                groups += 1;
            }
        }
        info!(
            "[GARRISON_LAYOUTS] placed {groups} garrison groups from {} layouts ({wet} units on the wrong surface left out)",
            layouts.groups.len()
        );
        Ok(())
    }

    /// After a load: garrison layout groups are synthetic (no .miz template),
    /// and the table that tells the spawner their country is not saved. Put
    /// it back for every objective group still waiting for one, after the
    /// special SAM sites have registered theirs.
    fn register_garrison_layout_templates(&mut self) {
        use super::ephemeral::SyntheticGroupSpec;
        use dcso3::group::GroupCategory;
        let Some(layouts) = self.ephemeral.cfg.garrison_layouts.as_ref() else {
            return;
        };
        let (red, blue) = (layouts.red_country, layouts.blue_country);
        for (_, g) in &self.persisted.groups {
            if !g.template_name.starts_with("@synthetic:")
                || !matches!(g.origin, DeployKind::Objective { .. })
                || self
                    .ephemeral
                    .synthetic_templates
                    .contains_key(g.template_name.as_str())
            {
                continue;
            }
            let country = match g.side {
                Side::Red => red,
                Side::Blue => blue,
                Side::Neutral => continue,
            };
            self.ephemeral.synthetic_templates.insert(
                g.template_name.clone(),
                SyntheticGroupSpec {
                    country,
                    category: g.kind.unwrap_or(GroupCategory::Ground),
                },
            );
        }
    }

    /// Find every neutral-coalition static object placed inside an objective zone
    /// and register it so that if it's ever destroyed, `respawn_protected_static`
    /// (called from the death event handlers) puts it right back — this is the
    /// only way to make a DCS static object effectively immortal, since the
    /// StaticObject class has no controller and no setImmortal/setLife API.
    fn init_protected_statics(&mut self, miz: &Miz, lua: MizLua) -> Result<()> {
        use dcso3::{coalition::Static, object::DcsObject, static_object::StaticObject};
        let zones: Vec<Zone> =
            self.persisted.objectives.into_iter().map(|(_, o)| o.zone).collect();
        if zones.is_empty() {
            return Ok(());
        }
        for country in miz.coalition(Side::Neutral)?.countries()? {
            let country = country?;
            for g in country.statics()? {
                let g = g?;
                let pos = match g.pos() {
                    Ok(p) => p,
                    Err(_) => continue,
                };
                if !zones.iter().any(|z| z.contains(pos)) {
                    continue;
                }
                let name = g.name()?;
                match StaticObject::get_by_name(lua, name.as_str()) {
                    Ok(Static::Static(obj)) => {
                        let id = obj.object_id()?;
                        self.ephemeral.protected_statics.insert(
                            id,
                            super::ephemeral::ProtectedStatic {
                                template_name: name,
                                side: Side::Neutral,
                            },
                        );
                    }
                    Ok(Static::Airbase(_)) => (),
                    Err(e) => {
                        debug!(
                            "protected static '{name}' not found live in the world: {e:?}"
                        )
                    }
                }
            }
        }
        info!(
            "[PROTECTED_STATICS] registered {} neutral statics inside objective zones",
            self.ephemeral.protected_statics.len()
        );
        Ok(())
    }

    /// Find real map-terrain buildings (DCS "Scenery" category -- baked into
    /// the terrain, not placed via the mission editor) inside each objective's
    /// zone, draw a small box on each one (plus a warning marker on objectives
    /// where none were found), and register them in `ephemeral.tracked_scenery`
    /// so `check_scenery_buildings` can later detect when they're destroyed and
    /// dock that objective's `logi` rating accordingly. Resets and re-registers
    /// from scratch every time it runs (every mission load) -- this state is
    /// intentionally not persisted, matching the fact that DCS's own terrain
    /// destruction doesn't survive a server restart either.
    ///
    /// Raw "Scenery" search radius around an airbase sweeps in whole nearby
    /// towns (tens of thousands of houses/props), so results are filtered to
    /// type names that look like actual logistics infrastructure -- otherwise
    /// this would flood the F10 map with tens of thousands of markers.
    pub fn scan_objective_scenery(&mut self, lua: MizLua) -> Result<()> {
        use dcso3::{
            object::{ClassObject, DcsObject, DcsOid, ObjectCategory},
            world::{SearchVolume, World},
        };
        use mlua::Value;
        use std::{cell::RefCell, rc::Rc};
        const RELEVANT_KEYWORDS: &[&str] =
            &["WAREHOUSE", "INDUSTRIAL", "DEPOT", "FUEL", "STORAGE"];
        // Only the few buildings closest to the objective count as its logistics
        // infrastructure -- a scan radius over a town otherwise pulls in dozens
        // of unrelated structures, so destroying any one barely moves the logi
        // bar. This is both the tracked-for-penalty count and the marker count.
        const BUILDINGS_PER_OBJECTIVE: usize = 4;
        let world = World::singleton(lua)?;
        let land = Land::singleton(lua)?;

        self.ephemeral.tracked_scenery.clear();
        self.ephemeral.scenery_check_queue.clear();
        self.ephemeral.scenery_destroyed_by_objective.clear();
        self.ephemeral.scenery_total_by_objective.clear();

        // Collect first so this loop doesn't hold a borrow of self.persisted
        // while we need &mut self.ephemeral below to draw markers/register.
        let objectives: Vec<(ObjectiveId, String, CompactString, Vector2, f64)> = self
            .persisted
            .objectives
            .into_iter()
            .map(|(oid, o)| {
                (
                    *oid,
                    o.name.clone(),
                    CompactString::from(o.kind.name()),
                    o.zone.pos(),
                    o.zone.radius().max(200.),
                )
            })
            .collect();
        for (oid, name, kind_name, center, radius) in objectives {
            let alt = land.get_height(LuaVec2(center))?;
            let point = LuaVec3(Vector3::new(center.x, alt, center.y));
            let vol = SearchVolume::Sphere { point, radius };
            let seen: Rc<RefCell<usize>> = Rc::new(RefCell::new(0));
            let found: Rc<
                RefCell<SmallVec<[(CompactString, LuaVec3, DcsOid<ClassObject>); 8]>>,
            > = Rc::new(RefCell::new(SmallVec::new()));
            let seen_cb = Rc::clone(&seen);
            let found_cb = Rc::clone(&found);
            world.search_objects(
                ObjectCategory::Scenery,
                vol,
                Value::Nil,
                move |_, o, _| {
                    *seen_cb.borrow_mut() += 1;
                    let typ = o.get_type_name().unwrap_or_else(|_| "?".into());
                    let typ_upper = typ.to_uppercase();
                    if !RELEVANT_KEYWORDS.iter().any(|kw| typ_upper.contains(kw)) {
                        return Ok(true);
                    }
                    let id = match o.object_id() {
                        Ok(id) => id,
                        Err(_) => return Ok(true),
                    };
                    let oname = o.get_name().unwrap_or_else(|_| "?".into());
                    let label = CompactString::from(format!("{oname} ({typ})"));
                    let pos = o.get_point().unwrap_or(LuaVec3(Vector3::new(0., 0., 0.)));
                    found_cb.borrow_mut().push((label, pos, id));
                    Ok(true)
                },
            )?;
            let seen = *seen.borrow();
            let mut found = found.borrow().clone();
            // Keep only the closest BUILDINGS_PER_OBJECTIVE to the objective centre.
            found.sort_by(|(_, a, _), (_, b, _)| {
                let da = (a.x - center.x).powi(2) + (a.z - center.y).powi(2);
                let db = (b.x - center.x).powi(2) + (b.z - center.y).powi(2);
                da.total_cmp(&db)
            });
            found.truncate(BUILDINGS_PER_OBJECTIVE);
            if found.is_empty() {
                info!(
                    "[SCENERY_SCAN] {name} ({kind_name}): no relevant buildings within {radius:.0}m ({seen} scenery objects scanned)"
                );
            } else {
                info!(
                    "[SCENERY_SCAN] {name} ({kind_name}): {} relevant building(s) within {radius:.0}m ({seen} scenery objects scanned): {}",
                    found.len(),
                    found
                        .iter()
                        .map(|(l, _, _)| l.as_str())
                        .collect::<Vec<_>>()
                        .join(", ")
                );
                self.ephemeral.scenery_total_by_objective.insert(oid, found.len() as u32);
                // Buildings this objective had already lost before the restart.
                // They come back standing in DCS, so skip registering that many
                // (nearest first, the same deterministic order the scan
                // produces) -- they stay counted as destroyed instead of
                // silently repairing themselves every mission load.
                let already_lost = self
                    .persisted
                    .scenery_destroyed
                    .get(&oid)
                    .copied()
                    .unwrap_or(0)
                    .min(found.len() as u32);
                if already_lost > 0 {
                    self.ephemeral
                        .scenery_destroyed_by_objective
                        .insert(oid, already_lost);
                    info!(
                        "[SCENERY_SCAN] {name}: {already_lost} building(s) carried over as destroyed from the previous run"
                    );
                }
                for (label, pos, id) in found.iter().skip(already_lost as usize) {
                    // Registered for logi tracking always; the F10 marker itself is
                    // created/removed by sync_scenery_markers, tied to the parent
                    // objective's spawn state exactly like its units (culled when
                    // no player is near) so the map isn't carrying hundreds of pins.
                    self.ephemeral.tracked_scenery.insert(
                        id.clone(),
                        super::ephemeral::TrackedScenery {
                            objective: oid,
                            label: label.clone().into(),
                            pos: Vector2::new(pos.x, pos.z),
                            marker: None,
                            marker_side: None,
                        },
                    );
                    self.ephemeral.scenery_check_queue.push_back(id.clone());
                }
            }
        }
        info!(
            "[SCENERY_SCAN] registered {} logistics-relevant scenery buildings across {} objectives",
            self.ephemeral.tracked_scenery.len(),
            self.ephemeral.scenery_total_by_objective.len()
        );
        // Draw markers for whatever's already spawned (the cull loop keeps them
        // in sync from here on).
        let with_buildings: SmallVec<[ObjectiveId; 64]> =
            self.ephemeral.scenery_total_by_objective.keys().copied().collect();
        for oid in with_buildings {
            self.sync_scenery_markers(oid);
        }
        Ok(())
    }

    /// Reconcile `oid`'s logistics-building F10 markers with the objective's
    /// current spawn state and owner. Markers exist only while the parent
    /// objective is spawned (culled the same way its units are, so the F10 map
    /// isn't carrying a pin for every building on the map at once) and are
    /// scoped to the owning coalition (everyone if Neutral). Call on every
    /// spawn/cull transition and on capture.
    pub(super) fn sync_scenery_markers(&mut self, oid: ObjectiveId) {
        let (side, oname, want) = match self.persisted.objectives.get(&oid) {
            Some(o) => {
                (o.owner, o.name.clone(), o.spawned && !o.kind.is_special_sam_site())
            }
            None => return,
        };
        let ids: SmallVec<[_; 8]> = self
            .ephemeral
            .tracked_scenery
            .iter()
            .filter(|(_, ts)| ts.objective == oid)
            .map(|(id, _)| id.clone())
            .collect();
        for id in ids {
            let (label, pos, old, old_side) =
                match self.ephemeral.tracked_scenery.get(&id) {
                    Some(ts) => (ts.label.clone(), ts.pos, ts.marker, ts.marker_side),
                    None => continue,
                };
            let up_to_date = old.is_some() == want && (!want || old_side == Some(side));
            if up_to_date {
                continue;
            }
            if let Some(mk) = old {
                self.ephemeral.msgs().delete_mark(mk);
            }
            let (marker, marker_side) = if want {
                // Shown to both coalitions, like the objective markup itself:
                // these pins ARE the objective's logistics infrastructure now,
                // so an attacker needs to see what to hit and a defender needs
                // to see what they've lost.
                let text = format_compact!("{oname} logi: {label}");
                let mk = self.ephemeral.msgs().mark_to_all(pos, true, text);
                (Some(mk), Some(side))
            } else {
                (None, None)
            };
            if let Some(ts) = self.ephemeral.tracked_scenery.get_mut(&id) {
                ts.marker = marker;
                ts.marker_side = marker_side;
            }
        }
    }

    /// Poll a small round-robin batch of `tracked_scenery` for destruction
    /// (Scenery objects don't reliably fire death events, unlike units/statics,
    /// so this is a periodic `is_exist()` check rather than event-driven).
    /// Confirmed-destroyed buildings are removed from tracking and counted in
    /// `scenery_destroyed_by_objective`, then that objective's status is
    /// recomputed so the `logi` penalty in `compute_objective_status` applies.
    pub fn check_scenery_buildings(
        &mut self,
        lua: MizLua,
        ts: DateTime<Utc>,
    ) -> Result<()> {
        use dcso3::object::{DcsObject, Object};
        const BATCH_SIZE: usize = 25;

        if self.ephemeral.scenery_check_queue.is_empty() {
            // Start a fresh round once everything still standing has been checked.
            self.ephemeral
                .scenery_check_queue
                .extend(self.ephemeral.tracked_scenery.keys().cloned());
            if self.ephemeral.scenery_check_queue.is_empty() {
                return Ok(());
            }
        }

        let mut affected: SmallVec<[ObjectiveId; 8]> = SmallVec::new();
        let mut failed = None;
        for _ in 0..BATCH_SIZE {
            let Some(id) = self.ephemeral.scenery_check_queue.pop_front() else {
                break;
            };
            let Some(tracked) = self.ephemeral.tracked_scenery.get(&id) else {
                continue; // already removed by a previous check this round
            };
            let alive = match Object::get_instance(lua, &id) {
                Ok(obj) => obj.is_exist().unwrap_or(true),
                Err(e) if dcso3::is_gone(&e) => false,
                // DCS failed to answer, which says nothing about the
                // building. On 6 Nov the mission's API broke and this counted
                // every base's logistics buildings as destroyed, and saved
                // it. Keep it tracked and check again later.
                Err(e) => {
                    self.ephemeral.scenery_check_queue.push_front(id);
                    failed =
                        Some(e.context("checking scenery, none counted as destroyed"));
                    break;
                }
            };
            if alive {
                self.ephemeral.scenery_check_queue.push_back(id);
            } else {
                let oid = tracked.objective;
                let label = tracked.label.clone();
                let marker = tracked.marker;
                self.ephemeral.tracked_scenery.remove(&id);
                if let Some(mk) = marker {
                    self.ephemeral.msgs().delete_mark(mk);
                }
                let n =
                    self.ephemeral.scenery_destroyed_by_objective.entry(oid).or_insert(0);
                *n += 1;
                let n = *n;
                self.persisted.scenery_destroyed.insert_cow(oid, n);
                self.ephemeral.dirty();
                info!("[SCENERY_SCAN] destroyed: {label} (objective {:?})", oid);
                affected.push(oid);
            }
        }
        for oid in affected {
            if let Err(e) = self.update_objective_status(&oid, ts) {
                error!(
                    "failed to update objective status after scenery loss {oid:?} {e:?}"
                );
            }
        }
        match failed {
            Some(e) => Err(e),
            None => Ok(()),
        }
    }

    pub fn init_objective_slots(&mut self, side: Side, slot: Group) -> Result<()> {
        // Every player slot -- dynamic-spawn templates included -- is a
        // template a "copy of my aircraft" wingman can be built from.
        if let Some(unit) = slot.units()?.into_iter().next() {
            let unit = unit?;
            if unit.skill()? == Skill::Client
                || slot.raw_get::<bool>("dynSpawnTemplate").unwrap_or(false)
            {
                self.ephemeral
                    .clone_templates
                    .entry((side, unit.typ()?))
                    .or_insert(slot.name()?);
            }
        }
        if slot.raw_get::<bool>("dynSpawnTemplate").unwrap_or(false) {
            return Ok(());
        }
        let mut ground_start = false;
        let mut has_link_unit = false;

        for point in slot.route()?.points()? {
            let point = point?;
            match point.typ {
                // Every start that puts the aircraft on the ground at the base
                // draws its airframe, stores and fuel out of that base's
                // warehouse (and gets them credited back on landing, see
                // player.rs). `TakeOffParking` -- a cold ramp start, which on a
                // campaign server is the most common start of all -- and
                // `TakeOff` (runway) were both classified as *not* ground
                // starts, so those slots consumed nothing whatsoever: free
                // aircraft, free loadout, free fuel.
                PointType::TakeOffGround
                | PointType::TakeOffGroundHot
                | PointType::TakeOffParking
                | PointType::TakeOffParkingHot
                | PointType::TakeOff => ground_start = true,
                PointType::Land
                | PointType::Custom(_)
                | PointType::Nil
                | PointType::TurningPoint => (),
            }
            // Check for link_unit (carrier-based slots have this set to the carrier unit)
            if point.link_unit.is_some() {
                has_link_unit = true;
            }
        }

        for unit in slot.units()? {
            let unit = unit?;
            let vehicle = Vehicle::from(unit.typ()?);
            self.ephemeral.cfg.check_vehicle_has_threat_distance(&vehicle)?;
            if unit.skill()? != Skill::Client {
                continue;
            }
            let id = unit.slot()?;
            let pos = unit.pos()?;

            // For carrier-based slots, find the objective by matching the link_unit to carrier objective
            let obj = if has_link_unit {
                // Carrier-based slot. Map it to the carrier objective whose
                // live task force is physically closest to the slot -- both
                // carrier objectives can be owned by the same side (one
                // captured) with overlapping zones, so "first carrier
                // objective owned by side" would send every carrier's slots
                // to the same objective. init_carrier_groups has already run
                // so the ship positions are known. Falls back to the first
                // carrier objective owned by this side.
                let found_obj =
                    super::logistics::nearest_carrier_objective(&self.persisted, pos)
                        .or_else(|| {
                            self.persisted.objectives.into_iter().find_map(
                                |(oid, obj)| match &obj.kind {
                                    ObjectiveKind::CarrierGroup { .. }
                                        if obj.owner == side =>
                                    {
                                        Some(*oid)
                                    }
                                    _ => None,
                                },
                            )
                        });
                match found_obj {
                    Some(oid) => {
                        info!(
                            "[CARRIER_SLOT] Slot {:?} linked to carrier objective {:?}",
                            slot.name(),
                            oid
                        );
                        oid
                    }
                    None => {
                        info!(
                            "[CARRIER_SLOT] slot {:?} has link_unit but no matching carrier objective found for side {:?}",
                            slot.name(),
                            side
                        );
                        return Ok(());
                    }
                }
            } else {
                // Standard zone-based matching for non-carrier slots
                let mut iter = self.persisted.objectives.into_iter();
                loop {
                    match iter.next() {
                        None => {
                            info!("slot {:?} not associated with an objective", slot);
                            return Ok(());
                        }
                        Some((id, obj)) => {
                            if obj.zone.contains(pos) {
                                break *id;
                            }
                        }
                    }
                }
            };

            self.ephemeral.cfg.check_vehicle_has_life_type(&vehicle)?;
            self.ephemeral.slot_info.insert(
                id,
                SlotInfo {
                    typ: vehicle,
                    unit_name: unit.name()?,
                    objective: obj,
                    ground_start,
                    miz_gid: slot.id()?,
                    side,
                },
            );
        }
        Ok(())
    }

    pub fn init(
        lua: MizLua,
        cfg: Arc<Cfg>,
        idx: &MizIndex,
        miz: &Miz,
        to_bg: UnboundedSender<Task>,
    ) -> Result<Self> {
        let spctx = SpawnCtx::new(lua)?;
        let mut t = Self::default();
        t.ephemeral.set_cfg(miz, idx, cfg, to_bg)?;
        t.story_sync_actions();
        if let Some(sc) = t.ephemeral.cfg.smart_commander.as_ref()
            && sc.treasury_start > 0
        {
            t.persisted.blue_treasury = sc.treasury_start;
            t.persisted.red_treasury = sc.treasury_start;
        }
        let sc_obj_start = t
            .ephemeral
            .cfg
            .smart_commander
            .as_ref()
            .map(|sc| sc.objective_start_points)
            .unwrap_or(0);
        let mut objective_names = FxHashSet::default();
        for zone in miz.triggers()? {
            let zone = zone?;
            let name = zone.name()?;
            if name.starts_with('O') {
                info!("[ZONE] Processing trigger zone: {}", name);
                // The objective's name is everything after the three
                // character prefix. Count characters, not bytes, so a
                // non-ASCII zone name can't slice through a character.
                match name.char_indices().nth(3) {
                    Some((i, _)) if name.chars().count() > 4 => {
                        if !objective_names.insert(CompactString::from(&name[i..])) {
                            bail!("duplicate objective name {name}")
                        }
                    }
                    _ => bail!("malformed objective name {name}"),
                }
                let name = name.strip_prefix("O").unwrap();
                info!("[ZONE] After stripping O prefix: {}", name);
                t.init_objective(lua, zone, name)?
            }
        }
        for side in Side::ALL {
            // Neutral objectives are never given defenders, regardless of
            // what's placed in the trigger zone (e.g. a "Neut" AAA/SR/LOGI
            // template) — they're meant to be undefended and immediately
            // capturable by whichever side gets there first.
            if side == Side::Neutral {
                continue;
            }
            let _coa = miz.coalition(side)?;
            for zone in miz.triggers()? {
                let zone = zone?;
                let name = zone.name()?;
                if let Some(name) = name.strip_prefix("G") {
                    let (template_side, name) = name.parse::<ObjGroup>()?.template(side);
                    if template_side == side {
                        // Skip if the template doesn't exist in the miz for this side
                        // (e.g. unprefixed zones like "GLOGIA" generate "NLOGIA" for Neutral
                        // but missions typically don't define Neutral-coalition variants)
                        if spctx
                            .get_template_ref(idx, GroupKind::Any, side, name.as_str())
                            .is_err()
                        {
                            continue;
                        }
                        // logi_from_scenery: don't spawn the LOGI/LOGIA/LOGIB/
                        // DEPOT template groups at all -- the map's own terrain
                        // buildings stand in for them (see compute_objective_status).
                        if t.ephemeral.cfg.logi_from_scenery.is_some()
                            && super::objective::is_logi_family_template(name.as_str())
                        {
                            continue;
                        }
                        t.init_objective_group(
                            &spctx,
                            idx,
                            miz,
                            zone,
                            side,
                            name.as_str(),
                        )?
                    }
                } else if name.starts_with("T") || name.starts_with("O") {
                    // ignored
                } else {
                    bail!(
                        "invalid trigger zone type code {name}, expected O, G, or T prefix"
                    )
                }
            }
        }

        t.init_garrison_layouts(&spctx).context("init_garrison_layouts failed")?;
        t.ensure_default_logi_coverage(&spctx, idx)
            .context("ensure_default_logi_coverage failed")?;

        // Index carrier template groups BEFORE slot initialization
        // This ensures carrier objectives exist so slots on carriers can be associated with them
        info!("[CARRIER_SETUP] About to init carrier template groups");
        t.init_carrier_template_groups(&spctx, idx, miz, lua, true)
            .context("init_carrier_template_groups failed")?;
        info!("[CARRIER_SETUP] About to init carrier groups");
        t.init_carrier_groups(miz).context("init_carrier_groups failed")?;
        info!("[CARRIER_SETUP] Carrier initialization complete");
        t.init_special_sam_sites(&spctx, idx, lua)
            .context("init_special_sam_sites failed")?;
        t.link_sam_sites_to_command_centers()
            .context("linking SAM sites to command centers")?;
        t.init_protected_statics(miz, lua).context("init_protected_statics failed")?;
        t.scan_objective_scenery(lua).context("scan_objective_scenery failed")?;
        t.scan_bridges(lua).context("scan_bridges failed")?;

        // Now initialize slots - carrier objectives are available for slot association
        for side in Side::ALL {
            let coa = miz.coalition(side)?;
            for country in coa.countries()? {
                let country = country?;
                for plane in country.planes()? {
                    let plane = plane?;
                    t.init_objective_slots(side, plane)?
                }
                for heli in country.helicopters()? {
                    let heli = heli?;
                    t.init_objective_slots(side, heli)?
                }
            }
        }
        let now = t.ephemeral.now();
        let ids =
            t.persisted.objectives.into_iter().map(|(id, _)| *id).collect::<Vec<_>>();
        for id in ids {
            // Skip carrier groups during initial status update - they'll be updated after spawning
            let obj = objective!(&t, id)?;
            if matches!(
                obj.kind,
                ObjectiveKind::CarrierGroup { .. } | ObjectiveKind::SpecialSamSite
            ) {
                continue;
            }
            t.update_objective_status(&id, now)?
        }
        // Seed objective points from cfg (per-side budget distributed by kind weight).
        // cfg.objective_start_points takes priority; falls back to sc_obj_start
        // (which was the old flat equal-per-objective value from smart_commander).
        for (side, budget) in t.ephemeral.cfg.objective_start_points.clone() {
            if budget > 0 {
                t.seed_objective_points(side, budget, false);
                t.persisted.funds_seeded.push(side);
            }
        }
        if t.ephemeral.cfg.objective_start_points.is_empty() && sc_obj_start > 0 {
            for side in dcso3::coalition::Side::ALL {
                t.seed_objective_points(side, sc_obj_start, false);
                t.persisted.funds_seeded.push(side);
            }
        }
        t.init_warehouses(lua).context("initializing warehouses")?;
        crate::navaids::reallocate(&mut t.persisted, &t.ephemeral.cfg.navaids);
        t.ephemeral.dirty();
        Ok(t)
    }

    pub fn respawn_after_load(
        &mut self,
        lua: MizLua,
        perf: &mut PerfInner,
        idx: &MizIndex,
        miz: &Miz,
        landcache: &mut LandCache,
        spctx: &SpawnCtx,
    ) -> Result<()> {
        debug!("init slots");
        // migrate format changes
        if !self.persisted.migrated_v0 {
            self.persisted.migrated_v0 = true;
            self.ephemeral.dirty();
            for (oid, obj) in &self.persisted.objectives {
                for (_, groups) in &obj.groups {
                    for gid in groups {
                        let g = group_mut!(self, gid)?;
                        if let DeployKind::ObjectiveDeprecated = &g.origin {
                            g.origin = DeployKind::Objective { origin: *oid };
                        }
                        for uid in &g.units {
                            let unit = unit_mut!(self, uid)?;
                            if unit.side != obj.owner {
                                unit.dead = true;
                            }
                        }
                    }
                }
            }
        }
        // Reactive CAP and helicopter patrols are session-scoped. Everything
        // that owns one -- the event's group list, the RTB sweep, the station
        // map -- lives in the non-persisted half of the scheduler, so a flight
        // that was airborne when the server went down comes back with nothing
        // able to retask, land or despawn it: it respawns at its field and
        // sits there, alive and weapons-free, for the rest of the campaign.
        // Clear them out before anything is queued to spawn.
        //
        // Any other group owned by that non-persisted scheduler has the same
        // problem (a commander event's ambush force, for one: its despawn is
        // keyed by an event id the restart forgets). Tag such a group with a
        // tag listed in SESSION_SCOPED_TAGS and it is dropped here too.
        let session_scoped: BitFlags<UnitTag> =
            SESSION_SCOPED_TAGS.iter().copied().collect();
        let stale: SmallVec<[GroupId; 8]> = self
            .persisted
            .groups
            .into_iter()
            .filter(|(_, g)| g.tags.0.intersects(session_scoped))
            .map(|(gid, _)| *gid)
            .collect();
        if !stale.is_empty() {
            info!(
                "respawn_after_load: dropping {} orphaned session-scoped group(s) (CAP / event) from the save",
                stale.len()
            );
            for gid in stale {
                if let Err(e) = self.delete_group(&gid) {
                    error!(
                        "respawn_after_load: could not drop stale session-scoped group {gid:?}: {e:?}"
                    );
                }
            }
        }
        // Allocate navaids before any group spawns so the spawn hooks can light
        // the beacons on the first spawn rather than waiting for the slow tick.
        crate::navaids::reallocate(&mut self.persisted, &self.ephemeral.cfg.navaids);
        for side in Side::ALL {
            let coa = miz.coalition(side)?;
            for country in coa.countries()? {
                let country = country?;
                for plane in country.planes()? {
                    let plane = plane?;
                    self.init_objective_slots(side, plane)?
                }
                for heli in country.helicopters()? {
                    let heli = heli?;
                    self.init_objective_slots(side, heli)?
                }
            }
        }
        for name in &self.ephemeral.cfg.extra_fixed_wing_objectives {
            if !self.persisted.objectives_by_name.get(name).is_some() {
                bail!("extra_fixed_wing_objectives {name} does not match any objective")
            }
        }
        // Initialize and spawn carriers FIRST so they exist in DCS before crates/troops
        // that need to be linked to them. Without this, carrier-linked crates fail to
        // re-establish their linkUnit because Unit::get_by_name() can't find the carrier.
        info!("[CARRIER_LOAD] Re-indexing carrier template groups after load");
        self.init_carrier_template_groups(spctx, idx, miz, lua, false)
            .context("re-initializing carrier template groups")?;
        self.init_carrier_groups(miz).context("re-initializing carrier groups")?;
        self.reconcile_carrier_task_forces(lua, idx)
            .context("reconciling carrier task forces")?;
        self.init_special_sam_sites(spctx, idx, lua)
            .context("re-init special sam sites")?;
        self.link_sam_sites_to_command_centers()
            .context("re-linking SAM sites to command centers")?;
        self.register_garrison_layout_templates();
        self.init_protected_statics(miz, lua).context("re-init protected statics")?;
        self.scan_objective_scenery(lua).context("scan_objective_scenery failed")?;
        self.scan_bridges(lua).context("scan_bridges failed")?;
        // Before anything is queued for spawn: convert a save that predates
        // logi_from_scenery, so its carried-over LOGI/DEPOT/FUEL groups don't
        // respawn (and don't drop invisible FARP pads on runways).
        self.purge_logi_family_groups().context("purging carried-over logi groups")?;
        // Same idea for crates: they are an in-flight delivery, not state
        // worth restoring, and their physical-crate tracking is ephemeral.
        self.purge_carried_over_crates().context("purging carried-over crates")?;
        info!("[CARRIER_LOAD] Spawning carrier groups before other entities");
        while self.ephemeral.spawnq_len() > 0 {
            self.ephemeral.process_spawn_queue(
                perf,
                &self.persisted,
                self.ephemeral.now(),
                idx,
                spctx,
            )?
        }
        info!(
            "[CARRIER_LOAD] Carrier groups spawned, now spawning deployed/logistics/crates"
        );

        let mut spawn_deployed_and_logistics = || -> Result<()> {
            debug!("queue respawn deployables");
            let land = Land::singleton(spctx.lua())?;
            for gid in &self.persisted.deployed {
                self.ephemeral.push_spawn(*gid);
            }
            for gid in &self.persisted.crates {
                self.ephemeral.push_spawn(*gid);
            }
            for gid in &self.persisted.troops {
                self.ephemeral.push_spawn(*gid);
            }
            // Dismounts were never respawned: they came back in the db, kept
            // counting toward capture and the dismount cap, and did not exist
            // in DCS -- invisible, unkillable squads that could still take a
            // base. They are real campaign units; bring them back like troops.
            for gid in &self.persisted.dismounts {
                self.ephemeral.push_spawn(*gid);
            }
            let actions: SmallVec<[GroupId; 16]> =
                SmallVec::from_iter(self.persisted.actions.into_iter().copied());
            debug!("respawn actions");
            for gid in actions {
                if let Err(e) = self.respawn_action(perf, spctx, idx, gid) {
                    error!("failed to respawn action {e:?}");
                }
            }
            debug!("respawning farps");
            for (_, obj) in self.persisted.objectives.iter_mut_cow() {
                let pos = obj.zone.pos();
                let alt = land.get_height(LuaVec2(pos))? + 50.;
                obj.threat_pos3 = Vector3::new(pos.x, alt, pos.y);
                if let ObjectiveKind::Farp { spec: _, mobile: _, pad_template } =
                    &obj.kind
                {
                    if let Some(uid) = self.persisted.units_by_name.get(pad_template)
                        && let Some(unit) = self.persisted.units.get(uid)
                    {
                        self.ephemeral.push_spawn(unit.group);
                    } else {
                        let pad =
                            crate::spawnctx::farp_pad_name(&obj.name, obj.id.inner());
                        spctx
                            .move_farp_pad(idx, obj.owner, pad_template, &pad, pos)
                            .context("moving farp pad")?;
                    }
                    self.ephemeral.set_pad_template_used(pad_template.clone());
                }
                if let Some(groups) = obj.groups.get(&obj.owner) {
                    for gid in groups {
                        let group = group!(self, gid)?;
                        if obj.kind.is_farp() || group.class.is_services() {
                            self.ephemeral.push_spawn(*gid)
                        }
                    }
                }
                // spawn left behind base defenses
                if let Some(groups) = obj.groups.get(&obj.owner.opposite()) {
                    for gid in groups {
                        if group_health!(self, gid)?.0 > 0 {
                            self.ephemeral.push_spawn(*gid);
                        }
                    }
                }
            }
            Ok(())
        };
        spawn_deployed_and_logistics().context("spawning deployed and logistics")?;

        // spawn everything before setting up warehouses, so that ship warehouses will also be set up correctly
        while self.ephemeral.spawnq_len() > 0 {
            self.ephemeral.process_spawn_queue(
                perf,
                &self.persisted,
                self.ephemeral.now(),
                idx,
                spctx,
            )?
        }
        self.setup_warehouses_after_load(spctx.lua()).context("setting up warehouses")?;
        // Road troop insertions still under way when the last mission ended
        // lost their vehicle with it; refund them.
        self.reconcile_ground_insertions();
        let mut mark_deployed_and_logistics = || -> Result<()> {
            let groups = self
                .persisted
                .groups
                .into_iter()
                .map(|(gid, _)| *gid)
                .collect::<Vec<_>>();
            for gid in groups {
                self.mark_group(&gid)?
            }
            for (_, obj) in &self.persisted.objectives {
                self.ephemeral.create_objective_markup(&self.persisted, obj)
            }
            Ok(())
        };
        mark_deployed_and_logistics().context("marking deployed and logistics")?;
        let net = Net::singleton(lua)?;
        let act = Trigger::singleton(lua)?.action()?;
        // spawn all the markup
        while self.ephemeral.msgs.len() > 0 {
            self.ephemeral.msgs.process(100, &net, &act);
        }
        let mut queue_check_close_enemies = || -> Result<()> {
            for (uid, unit) in &self.persisted.units {
                if !unit.dead {
                    self.ephemeral.units_potentially_close_to_enemies.insert(*uid);
                }
            }
            Ok(())
        };
        queue_check_close_enemies().context("queuing unit pos checks")?;
        self.cull_or_respawn_objectives(spctx.lua(), landcache, self.ephemeral.now())
            .context("initial cull or respawn")?;
        // return lives to pilots who were airborne on the last restart --
        // only the life their takeoff actually took (see `FlightCharge`; a
        // save from before that record existed falls back to the airborne
        // life type). Points are not refunded: what was fired can't be told
        // from what was still aboard.
        let airborne_players = self
            .persisted
            .players
            .into_iter()
            .filter(|(_, p)| p.airborne.is_some() || p.flight.is_some())
            .map(|(ucid, p)| {
                let lt = match &p.flight {
                    Some(f) => f.life,
                    None => p.airborne,
                };
                (*ucid, lt)
            })
            .collect::<Vec<_>>();
        for (ucid, lt) in airborne_players {
            let player = &mut self.persisted.players[&ucid];
            player.airborne = None;
            player.flight = None;
            self.ephemeral.dirty();
            if let Some(lt) = lt
                && let Some((_, lives)) = player.lives.get_mut_cow(&lt)
            {
                *lives += 1;
                // A life type dropped from the config since the save has no
                // cap to count up to -- treat the entry as full.
                let full = self
                    .ephemeral
                    .cfg
                    .default_lives
                    .get(&lt)
                    .is_none_or(|(n, _)| *lives >= *n);
                if full {
                    player.lives.remove_cow(&lt);
                }
                self.ephemeral.stat(Stat::Life { id: ucid, lives: player.lives.clone() });
                self.ephemeral.dirty();
            }
        }
        Ok(())
    }
}
