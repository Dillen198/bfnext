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

extern crate nalgebra as na;
use self::{group::DeployKind, persisted::Persisted};
use crate::{bg::Task, db::ephemeral::Ephemeral, jtac::JtId};
use anyhow::{Result, anyhow};
use bfprotocols::{
    cfg::{
        Action, ActionKind, AwacsCfg, Cfg, Deployable, DeployableJtac, DroneCfg, Troop,
    },
    db::{
        group::{GroupId, UnitId},
        objective::ObjectiveId,
    },
};
use dcso3::{
    Position3, Vector3, centroid3d,
    coalition::Side,
    env::miz::{Miz, MizIndex},
};
use std::{
    cmp::max,
    fs::{self, File},
    path::{Path, PathBuf},
    sync::Arc,
    time::SystemTime,
};
use tokio::sync::mpsc::UnboundedSender;

pub mod actions;
pub mod air_stock;
pub mod arty_claim;
pub mod balance;
pub mod battle;
pub mod bridges;
pub mod capture_report;
pub mod cargo;
pub mod carrier;
pub mod combat;
pub mod economy;
pub mod emergency_repair;
pub mod ephemeral;
pub mod events;
pub mod fat_cow;
pub mod formation;
pub mod garrison;
pub mod ghosts;
pub mod ground_insertion;
pub mod ground_move;
pub mod group;
pub mod helo_route;
pub mod intel;
pub mod last_defenders;
pub mod logistics;
pub mod map_layer;
pub mod markup;
pub mod mizinit;
pub mod nuclear;
pub mod objective;
pub mod order_supply;
pub mod persisted;
pub mod player;
pub mod recon;
pub mod reinforce;
pub mod story;
pub mod tasking;
pub mod tasks;
pub mod war_effort;
pub mod will;

pub type Map<K, V> = immutable_chunkmap::map::Map<K, V, 256>;
pub type MapM<K, V> = immutable_chunkmap::map::Map<K, V, 64>;
pub type MapS<K, V> = immutable_chunkmap::map::Map<K, V, 16>;

pub type Set<K> = immutable_chunkmap::set::Set<K, 256>;
pub type SetM<K> = immutable_chunkmap::set::Set<K, 64>;
pub type SetS<K> = immutable_chunkmap::set::Set<K, 16>;

pub struct JtDesc {
    pub pos: Vector3,
    pub id: JtId,
    pub side: Side,
    pub spec: DeployableJtac,
    pub state: Option<bfprotocols::cfg::JtacState>,
    pub air: bool,
}

#[macro_export]
macro_rules! maybe {
    ($t:expr, $id:expr, $name:expr) => {
        $t.get(&$id).ok_or_else(|| anyhow!("no such {} {:?}", $name, $id))
    };
}

#[macro_export]
macro_rules! maybe_mut {
    ($t:expr, $id:expr, $name:expr) => {
        $t.get_mut_cow(&$id).ok_or_else(|| anyhow!("no such {} {:?}", $name, $id))
    };
}

#[macro_export]
macro_rules! unit {
    ($t:expr, $id:expr) => {
        $t.persisted.units.get(&$id).ok_or_else(|| anyhow!("no such unit {:?}", $id))
    };
}

#[macro_export]
macro_rules! unit_mut {
    ($t:expr, $id:expr) => {
        $t.persisted
            .units
            .get_mut_cow(&$id)
            .ok_or_else(|| anyhow!("no such unit {:?}", $id))
    };
}

#[macro_export]
macro_rules! unit_by_name {
    ($t:expr, $name:expr) => {
        $t.persisted
            .units_by_name
            .get($name)
            .and_then(|id| $t.persisted.units.get(id))
            .ok_or_else(|| anyhow!("no such unit {}", $name))
    };
}

#[macro_export]
macro_rules! group {
    ($t:expr, $id:expr) => {
        $t.persisted.groups.get(&$id).ok_or_else(|| anyhow!("no such group {:?}", $id))
    };
}

#[macro_export]
macro_rules! group_mut {
    ($t:expr, $id:expr) => {
        $t.persisted
            .groups
            .get_mut_cow(&$id)
            .ok_or_else(|| anyhow!("no such group {:?}", $id))
    };
}

#[macro_export]
macro_rules! group_by_name {
    ($t:expr, $name:expr) => {
        $t.persisted
            .groups_by_name
            .get($name)
            .and_then(|id| $t.persisted.groups.get(id))
            .ok_or_else(|| anyhow!("no such group {}", $name))
    };
}

#[macro_export]
macro_rules! objective {
    ($t:expr, $id:expr) => {
        $t.persisted
            .objectives
            .get(&$id)
            .ok_or_else(|| anyhow!("no such objective {:?}", $id))
    };
}

#[macro_export]
macro_rules! objective_mut {
    ($t:expr, $id:expr) => {
        $t.persisted
            .objectives
            .get_mut_cow(&$id)
            .ok_or_else(|| anyhow!("no such objective {:?}", $id))
    };
}

#[macro_export]
macro_rules! group_health {
    ($t:expr, $gid:expr) => {{
        let group = group!($t, $gid)?;
        let mut alive = 0;
        for uid in &group.units {
            if !unit!($t, uid)?.dead {
                alive += 1;
            }
        }
        Ok::<_, anyhow::Error>((alive, group.units.len()))
    }};
}

#[derive(Debug, Default)]
pub struct Db {
    pub persisted: Persisted,
    pub ephemeral: Ephemeral,
}

/// A donor to the EWR radar network.
/// `aspect_half_angle` is the half-angle of the forward detection cone in degrees;
/// `None` means omnidirectional (ground EWRs, AWACS, ships).
#[derive(Debug, Clone, Copy)]
pub struct RadarDonor {
    pub pos: Position3,
    pub side: Side,
    pub range: u32,
    pub aspect_half_angle: Option<u16>,
    pub airborne: bool,
    pub sensor_type: bfprotocols::cfg::SensorType,
    pub pulse_doppler: bool,
    pub look_down_capable: bool,
    /// Owning group, when this donor is a real DCS ground/naval unit (as
    /// opposed to a deployed EWR or an airborne player). Lets IADN EMCON
    /// control resolve a live Controller for this donor when it needs to --
    /// always by name via Group::get_by_name at the point of use, never
    /// cached, so a donor whose objective gets culled and later respawned
    /// is handled correctly with no stale reference.
    pub gid: Option<GroupId>,
    /// Scales how much a nearby jammer degrades this donor's detection.
    pub ecm_susceptibility: f32,
    pub scan_interval_secs: u32,
    pub frequency_band: bfprotocols::cfg::RadarBand,
}

/// How an objective kind weighs in the side's `objective_start_points`,
/// see `Db::seed_objective_points` and `Db::objective_fund_ceilings`.
fn fund_weight(kind: &bfprotocols::db::objective::ObjectiveKind) -> i32 {
    use bfprotocols::db::objective::ObjectiveKind;
    match kind {
        ObjectiveKind::Airbase => 5,
        ObjectiveKind::NavalBase => 4,
        ObjectiveKind::Factory { .. } => 4,
        ObjectiveKind::Logistics => 3,
        ObjectiveKind::CommandCenter => 3,
        ObjectiveKind::Fob => 2,
        ObjectiveKind::CarrierGroup { .. } => 2,
        ObjectiveKind::Farp { .. } => 1,
        ObjectiveKind::SpecialSamSite => 1,
    }
}

impl Db {
    /// Distribute `budget` points across owned objectives on `side`, weighted by
    /// objective kind. Only seeds objectives whose current points == 0 (when
    /// `only_zero` is true) so existing earned points are preserved on load.
    /// Each base's share is sized against ALL the side's bases, so seeding a
    /// few empty ones gives them their normal share, not the whole budget.
    fn seed_objective_points(&mut self, side: Side, budget: i32, only_zero: bool) {
        let weight = fund_weight;
        let owned: Vec<_> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(_, obj)| obj.owner() == side)
            .map(|(id, obj)| (*id, weight(obj.kind()), obj.points))
            .collect();
        let total_weight: i32 = owned.iter().map(|(_, w, _)| w).sum();
        if total_weight == 0 {
            return;
        }
        let candidates = owned
            .into_iter()
            .filter(|(_, _, pts)| !only_zero || *pts == 0)
            .map(|(id, w, _)| (id, w));
        for (oid, w) in candidates {
            let share = (budget as i64 * w as i64 / total_weight as i64) as i32;
            if share > 0
                && let Some(obj) = self.persisted.objectives.get_mut_cow(&oid)
            {
                obj.points = share;
            }
        }
    }

    /// The most the commander's funding drip tops each objective's fund up
    /// to: its share of its side's `objective_start_points`, weighted exactly
    /// as the start is seeded, among the objectives the side holds now.
    /// Objectives of a side with no start budget are absent.
    ///
    /// The drip had no ceiling. A base that stayed damaged was the neediest
    /// ask on every pass, forever: on vs2 (Sept 29) Sochi-Adler sat on an
    /// 11,487,562 point fund -- free flights for its whole side -- while
    /// Gudauta, at its seeded share, held about 5,000.
    pub(crate) fn objective_fund_ceilings(&self) -> fxhash::FxHashMap<ObjectiveId, i64> {
        let mut out = fxhash::FxHashMap::default();
        for (side, budget) in self.ephemeral.cfg.objective_start_points.iter() {
            if *budget <= 0 {
                continue;
            }
            let owned = || {
                self.persisted
                    .objectives
                    .into_iter()
                    .filter(move |(_, o)| o.owner() == *side)
            };
            let total: i64 = owned().map(|(_, o)| fund_weight(o.kind()) as i64).sum();
            if total == 0 {
                continue;
            }
            for (oid, o) in owned() {
                out.insert(*oid, *budget as i64 * fund_weight(o.kind()) as i64 / total);
            }
        }
        out
    }

    /// decode one save file. both layers are checked here, the zstd frame
    /// and the json inside it, so a candidate that returns Ok is known good
    /// rather than merely present.
    fn load_persisted(path: &Path) -> Result<Persisted> {
        let file = File::open(path)
            .map_err(|e| anyhow!("failed to open save file {:?}, {:?}", path, e))?;
        let mut file = zstd::stream::Decoder::new(file)
            .map_err(|e| anyhow!("failed to read save file {:?}, {:?}", path, e))?;
        let mut text = vec![];
        std::io::Read::read_to_end(&mut file, &mut text)
            .map_err(|e| anyhow!("failed to read save file {:?}, {:?}", path, e))?;
        decode_repairing_nan(&mut text, |at| {
            log::error!("save file {path:?}: a number was NaN, loaded as 0, after: {at}")
        })
        .map_err(|e| anyhow!("failed to decode save file {:?}, {:?}", path, e))
    }

    /// every file we could fall back to if the live save is unreadable,
    /// newest first: the timestamped rotations bg::save leaves behind on
    /// every save, plus the temp file of a save that was interrupted before
    /// its rename. a hard kill can leave the live save zero filled (the
    /// rename reaches the disk, the data doesn't), and losing the whole
    /// campaign to that is much worse than losing the last few minutes of it.
    fn save_file_candidates(path: &Path) -> Vec<PathBuf> {
        let candidates = || -> Result<Vec<(SystemTime, PathBuf)>> {
            let name = path
                .file_name()
                .and_then(|n| n.to_str())
                .ok_or_else(|| anyhow!("save file with no name"))?;
            let dir =
                path.parent().ok_or_else(|| anyhow!("save file has no parent dir"))?;
            let mut candidates = vec![];
            for file in fs::read_dir(dir)? {
                let file = file?;
                if !file.file_type()?.is_file() {
                    continue;
                }
                let fname = file.file_name();
                let fname = match fname.to_str() {
                    Some(s) => s,
                    None => continue,
                };
                let is_candidate = match fname.strip_prefix(name) {
                    None => false,
                    // the live save itself, already tried
                    Some("") => false,
                    Some(rest) => rest == ".tmp" || rest.parse::<i64>().is_ok(),
                };
                if is_candidate {
                    candidates.push((file.metadata()?.modified()?, file.path()));
                }
            }
            Ok(candidates)
        };
        match candidates() {
            Err(e) => {
                log::error!("could not list backup save files, {e:?}");
                vec![]
            }
            Ok(mut candidates) => {
                candidates.sort_by(|(a, _), (b, _)| b.cmp(a));
                candidates.into_iter().map(|(_, path)| path).collect()
            }
        }
    }

    pub fn load(
        miz: &Miz,
        idx: &MizIndex,
        to_bg: UnboundedSender<Task>,
        cfg: Arc<Cfg>,
        path: &Path,
    ) -> Result<Self> {
        let persisted = match Self::load_persisted(path) {
            Ok(persisted) => persisted,
            Err(e) => {
                log::error!("the save file is unreadable, looking for a backup, {e:?}");
                let mut recovered = None;
                for candidate in Self::save_file_candidates(path) {
                    match Self::load_persisted(&candidate) {
                        Ok(persisted) => {
                            log::error!(
                                "resuming the campaign from backup save file {candidate:?}"
                            );
                            recovered = Some(persisted);
                            break;
                        }
                        Err(e) => {
                            log::warn!("backup save file is also unreadable, {e:?}")
                        }
                    }
                }
                match recovered {
                    Some(persisted) => persisted,
                    None => {
                        return Err(
                            e.context("and no backup save file could be read either")
                        );
                    }
                }
            }
        };
        if let Some(w) = persisted.schema_warning() {
            log::error!("!!! {w}");
            crate::bg::fallback_log(
                format!(
                    "bflib: {w}
"
                )
                .as_bytes(),
            );
        } else if persisted.schema_version < persisted::SAVE_SCHEMA_VERSION {
            log::info!(
                "save file is schema {}, it will be written back as schema {}",
                persisted.schema_version,
                persisted::SAVE_SCHEMA_VERSION
            );
        }
        let mut db = Db { persisted, ephemeral: Ephemeral::default() };
        ObjectiveId::setseq(max(db.persisted.oid, ObjectiveId::seq()));
        GroupId::setseq(max(db.persisted.gid, GroupId::seq()));
        UnitId::setseq(max(db.persisted.uid, UnitId::seq()));
        db.ephemeral.set_cfg(miz, idx, cfg, to_bg)?;
        // the round's story changes to the action list (Cfg::story)
        db.story_sync_actions();
        if !db.ephemeral.cfg.garrison.sam_relocate {
            db.home_garrison_sams();
        }
        db.load_veterans(path);
        // Restore the capture/last-stand timers that have to outlive a
        // restart (see Persisted::last_stand_state).
        db.ephemeral.last_stand_state = db.persisted.last_stand_state;
        db.ephemeral.last_owner_change = db
            .persisted
            .last_owner_change
            .into_iter()
            .map(|(oid, ts)| (*oid, *ts))
            .collect();
        // A save from before `funds_seeded` existed gets its empty bases
        // topped up once; after that only a new round seeds.
        for (side, budget) in db.ephemeral.cfg.objective_start_points.clone() {
            if budget > 0 && !db.persisted.funds_seeded.contains(&side) {
                db.seed_objective_points(side, budget, true);
                db.persisted.funds_seeded.push(side);
                db.ephemeral.dirty();
            }
        }
        Ok(db)
    }

    /// Read the veterans list (`bg::veterans_path`) and add everyone in this
    /// save who is already past rookie mode.
    fn load_veterans(&mut self, path: &Path) {
        let vpath = crate::bg::veterans_path(path);
        match fs::read(&vpath) {
            Ok(buf) => match serde_json::from_slice::<Vec<dcso3::net::Ucid>>(&buf) {
                Ok(v) => self.ephemeral.veterans.extend(v),
                Err(e) => log::error!("the veterans list {vpath:?} is unreadable, {e:?}"),
            },
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => (),
            Err(e) => log::error!("could not read the veterans list {vpath:?}, {e:?}"),
        }
        let before = self.ephemeral.veterans.len();
        for (ucid, p) in self.persisted.players() {
            if p.sorties >= player::ROOKIE_SORTIES {
                self.ephemeral.veterans.insert(*ucid);
            }
        }
        self.ephemeral.veterans_path = Some(vpath);
        if self.ephemeral.veterans.len() != before {
            self.ephemeral.save_veterans();
        }
    }

    /// A copy of the campaign to save, if anything changed since the last one.
    pub fn maybe_snapshot(&mut self) -> Option<Persisted> {
        if self.ephemeral.take_dirty() { Some(self.snapshot()) } else { None }
    }

    /// A copy of the campaign to save, unconditionally. Every save must go
    /// through here (or `maybe_snapshot`): it copies the id sequences and the
    /// session state that only lives in `Ephemeral` into `persisted` first. A
    /// save of a bare `persisted.clone()` carries the sequences as they were
    /// at the last snapshot, and after a reload new objects can be handed ids
    /// that are already taken.
    pub fn snapshot(&mut self) -> Persisted {
        self.ephemeral.take_dirty();
        self.persisted.schema_version = persisted::SAVE_SCHEMA_VERSION;
        // Only once the mission has started the clock: before that it reads
        // the wall clock, and a save then would record no pause at all --
        // harmless, but the clock the load resumed is more accurate.
        if self.ephemeral.clock.started() {
            self.persisted.clock = Some(self.ephemeral.clock.saved(chrono::Utc::now()));
        }
        self.persisted.oid = ObjectiveId::seq();
        self.persisted.gid = GroupId::seq();
        self.persisted.uid = UnitId::seq();
        self.persisted.last_stand_state = self.ephemeral.last_stand_state;
        // Only the entries still inside the capture cooldown matter; the
        // rest would just grow the save by one line per base ever flipped.
        let cooldown = self
            .ephemeral
            .cfg
            .campaign_events
            .as_ref()
            .map(|c| c.capture_cooldown_secs as i64)
            .unwrap_or(120);
        let now = self.ephemeral.now();
        self.persisted.last_owner_change = self
            .ephemeral
            .last_owner_change
            .iter()
            .filter(|(_, ts)| (now - **ts).num_seconds() < cooldown)
            .map(|(oid, ts)| (*oid, *ts))
            .collect();
        self.persisted.clone()
    }

    /// Get convoy origin/destination if a group ID belongs to an active supply convoy
    pub fn convoy_info_for_group(
        &self,
        gid: &GroupId,
    ) -> Option<(ObjectiveId, ObjectiveId)> {
        self.ephemeral
            .active_convoys
            .values()
            .find(|c| c.group_id == *gid)
            .map(|c| (c.origin, c.destination))
    }

    /// Count active supply convoys for a given side
    pub fn convoy_count_for_side(&self, side: dcso3::coalition::Side) -> usize {
        self.ephemeral.active_convoys.values().filter(|c| c.side == side).count()
    }

    /// Iterate the active supply convoys belonging to a side (for F10 reports).
    pub fn convoys_for_side(
        &self,
        side: dcso3::coalition::Side,
    ) -> impl Iterator<Item = &crate::db::logistics::SupplyConvoy> {
        self.ephemeral.active_convoys.values().filter(move |c| c.side == side)
    }

    /// True if a capture timer is currently running against this objective.
    pub fn capture_in_progress(&self, oid: &ObjectiveId) -> bool {
        self.ephemeral.capture_progress.contains_key(oid)
    }

    /// Objectives of `side` that enemy troops are actively attempting to capture.
    pub fn objectives_being_captured_by(
        &self,
        side: dcso3::coalition::Side,
    ) -> Vec<ObjectiveId> {
        self.ephemeral
            .capture_progress
            .iter()
            .filter_map(|(oid, (capturing_side, _, _))| {
                if *capturing_side != side {
                    // capturing_side is the ENEMY — oid is a friendly objective being taken
                    let obj = self.persisted.objectives.get(oid)?;
                    if obj.owner() == side { Some(*oid) } else { None }
                } else {
                    None
                }
            })
            .collect()
    }

    /// Iterate over every active radar donor:
    /// - deployed ground EWRs (omnidirectional, from the persisted EWR set)
    /// - AI units whose vehicle type is in `cfg.ground_radar_ewrs` (ships, SAM search radars)
    /// - player aircraft whose vehicle type is in `cfg.airborne_ewrs`
    pub fn radar_donors(&self) -> impl Iterator<Item = RadarDonor> + '_ {
        // Deployed EWR groups (AWACS actions, deployed EWR deployables)
        let deployed = self.persisted.ewrs.into_iter().filter_map(|gid| {
            let group = self.persisted.groups.get(gid)?;
            let (ewr, side) = match &group.origin {
                DeployKind::Action {
                    spec: Action { kind: ActionKind::Awacs(AwacsCfg { ewr, .. }), .. },
                    ..
                }
                | DeployKind::Deployed {
                    spec: Deployable { ewr: Some(ewr), .. }, ..
                } => (ewr, group.side),
                _ => return None,
            };
            // `get`, not `units[u]`: the chunkmap's Index panics on a missing
            // key, and this iterator is drained inside the timed-event tick --
            // one stale unit id in a deployed EWR group took the whole tick
            // down with it.
            let p = centroid3d(
                group
                    .units
                    .into_iter()
                    .filter_map(|u| self.persisted.units.get(u).map(|u| u.position.p.0)),
            );
            Some(RadarDonor {
                pos: Position3 { p: dcso3::LuaVec3(p), ..Default::default() },
                side,
                range: ewr.range,
                aspect_half_angle: None,
                airborne: false,
                sensor_type: bfprotocols::cfg::SensorType::GroundEwr,
                pulse_doppler: false,
                look_down_capable: false,
                gid: Some(*gid),
                ecm_susceptibility: 0.5,
                scan_interval_secs: 8,
                frequency_band: bfprotocols::cfg::RadarBand::Vhf,
            })
        });
        // AI ground / naval units listed in ground_radar_ewrs
        let ai_ground =
            self.persisted.units.into_iter().filter(|(_, u)| !u.dead).filter_map(
                |(_, u)| {
                    self.ephemeral.cfg.ground_radar_ewrs.get(&u.typ).map(|ewr_cfg| {
                        // Explicit override wins -- the aspect_half_angle
                        // guess below is wrong for any ground SAM search
                        // radar correctly configured omnidirectional (which
                        // is physically accurate for most real SAM search
                        // radars), so relying on it alone silently drops
                        // those units out of every SAM-specific IADN
                        // mechanic. See AirborneEwr::sensor_type_override.
                        let sensor_type = ewr_cfg.sensor_type_override.unwrap_or(
                            match ewr_cfg.aspect_half_angle {
                                Some(_) => bfprotocols::cfg::SensorType::SamSearchRadar,
                                None => bfprotocols::cfg::SensorType::NavalRadar,
                            },
                        );
                        RadarDonor {
                            pos: u.position,
                            side: u.side,
                            range: ewr_cfg.range,
                            aspect_half_angle: ewr_cfg.aspect_half_angle,
                            airborne: false,
                            sensor_type,
                            pulse_doppler: ewr_cfg.pulse_doppler,
                            look_down_capable: ewr_cfg.look_down_capable,
                            gid: Some(u.group),
                            ecm_susceptibility: ewr_cfg.ecm_susceptibility,
                            scan_interval_secs: ewr_cfg.scan_interval_secs,
                            frequency_band: ewr_cfg.frequency_band,
                        }
                    })
                },
            );
        // Player aircraft listed in airborne_ewrs
        let airborne = self
            .instanced_players()
            .filter(|(_, _, inst)| inst.in_air)
            .filter_map(|(_, player, inst)| {
                self.ephemeral.cfg.airborne_ewrs.get(&inst.typ).map(|ewr_cfg| {
                    let sensor_type = match ewr_cfg.aspect_half_angle {
                        Some(_) => bfprotocols::cfg::SensorType::AirborneFighter,
                        None => bfprotocols::cfg::SensorType::Awacs,
                    };
                    RadarDonor {
                        pos: inst.position,
                        side: player.side,
                        range: ewr_cfg.range,
                        aspect_half_angle: ewr_cfg.aspect_half_angle,
                        airborne: true,
                        sensor_type,
                        pulse_doppler: ewr_cfg.pulse_doppler,
                        look_down_capable: ewr_cfg.look_down_capable,
                        gid: None,
                        ecm_susceptibility: ewr_cfg.ecm_susceptibility,
                        scan_interval_secs: ewr_cfg.scan_interval_secs,
                        frequency_band: ewr_cfg.frequency_band,
                    }
                })
            });
        deployed.chain(ai_ground).chain(airborne)
    }

    pub fn jtacs<'a>(&'a self) -> impl Iterator<Item = JtDesc> + 'a {
        self.persisted
            .jtacs
            .into_iter()
            .filter_map(|gid| {
                let group = self.persisted.groups.get(gid)?;
                let pos =
                    centroid3d(group.units.into_iter().filter_map(|u| {
                        self.persisted.units.get(u).map(|u| u.position.p.0)
                    }));
                match &group.origin {
                    DeployKind::Troop {
                        spec: Troop { jtac: Some(jtac), .. },
                        jtac: jtac_state,
                        ..
                    } => Some(JtDesc {
                        pos,
                        id: JtId::Group(*gid),
                        side: group.side,
                        spec: jtac.clone(),
                        state: jtac_state.clone(),
                        air: false,
                    }),
                    DeployKind::Deployed {
                        spec: Deployable { jtac: Some(jtac), .. },
                        jtac: jtac_state,
                        ..
                    } => Some(JtDesc {
                        pos,
                        id: JtId::Group(*gid),
                        side: group.side,
                        spec: jtac.clone(),
                        state: jtac_state.clone(),
                        air: false,
                    }),
                    DeployKind::Action {
                        spec:
                            Action { kind: ActionKind::Drone(DroneCfg { jtac, .. }), .. },
                        jtac: jtac_state,
                        ..
                    } => Some(JtDesc {
                        pos,
                        id: JtId::Group(*gid),
                        side: group.side,
                        spec: jtac.clone(),
                        state: jtac_state.clone(),
                        air: true,
                    }),
                    DeployKind::Crate { .. }
                    | DeployKind::Action { .. }
                    | DeployKind::Objective { .. }
                    | DeployKind::ObjectiveDeprecated
                    | DeployKind::Troop { .. }
                    | DeployKind::Deployed { .. }
                    | DeployKind::DownedPilot { .. }
                    | DeployKind::Dismount { .. } => None,
                }
            })
            .chain(self.instanced_players().filter_map(|(_, p, inst)| {
                let slot = p.current_slot.as_ref()?.0;
                let pos = inst.position.p.0;
                let id = JtId::Slot(slot);
                match self.ephemeral.cfg.airborne_jtacs.get(&inst.typ) {
                    Some(jt) => Some(JtDesc {
                        pos,
                        id,
                        side: p.side,
                        spec: jt.clone(),
                        state: None,
                        air: true,
                    }),
                    None => match self.ephemeral.cargo.get(&slot) {
                        None => None,
                        Some(cargo) => {
                            for it in &cargo.troops {
                                if let Some(jt) = &it.troop.jtac {
                                    return Some(JtDesc {
                                        pos,
                                        id,
                                        side: p.side,
                                        spec: jt.clone(),
                                        state: it.jtac.clone(),
                                        air: false,
                                    });
                                }
                            }
                            None
                        }
                    },
                }
            }))
    }
}

/// Most numbers a save repair will patch, so a file that is nothing but
/// nulls fails instead of reparsing for ever.
const MAX_NAN_REPAIRS: usize = 10_000;

/// Decode JSON, loading a float that was saved as `null` as 0.
///
/// serde_json writes a NaN or infinite f64 as `null` (the same as `None`, so
/// the save side can't tell them apart) and then refuses to read it back. One
/// NaN anywhere in the campaign made the save unreadable, and since every
/// backup after it carried the same NaN, vs1 on 2026-12-09 fell back to a
/// save hours old. Each repair replaces the one `null` the decoder stopped
/// at and decodes again; `found` is told the JSON just before it, which names
/// the field.
pub(crate) fn decode_repairing_nan<T: serde::de::DeserializeOwned>(
    text: &mut Vec<u8>,
    mut found: impl FnMut(&str),
) -> serde_json::Result<T> {
    let mut repairs = 0;
    loop {
        match serde_json::from_slice(text) {
            Ok(v) => return Ok(v),
            Err(e) if repairs < MAX_NAN_REPAIRS => match null_float_at(text, &e) {
                Some(i) => {
                    let from = i.saturating_sub(120);
                    found(&String::from_utf8_lossy(&text[from..i]));
                    text.splice(i..i + 4, *b"0");
                    repairs += 1;
                }
                None => return Err(e),
            },
            Err(e) => return Err(e),
        }
    }
}

/// Where the `null` a "null, expected f64" error stopped at starts.
fn null_float_at(text: &[u8], e: &serde_json::Error) -> Option<usize> {
    let msg = e.to_string();
    if !(msg.starts_with("invalid type: null, expected f64")
        || msg.starts_with("invalid type: null, expected f32"))
    {
        return None;
    }
    // line and column are 1-based, the column counted in bytes
    let mut line_start = 0;
    for _ in 1..e.line() {
        line_start += text[line_start..].iter().position(|b| *b == b'\n')? + 1;
    }
    let at = line_start + e.column();
    let lo = at.saturating_sub(8);
    let hi = (at + 4).min(text.len());
    text[lo..hi].windows(4).rposition(|w| w == b"null").map(|i| lo + i)
}

#[cfg(test)]
mod save_repair_tests {
    use super::decode_repairing_nan;
    use serde::{Deserialize, Serialize};

    #[derive(Debug, PartialEq, Serialize, Deserialize)]
    struct S {
        name: Option<String>,
        a: f64,
        list: Vec<f64>,
        b: f32,
    }

    #[test]
    fn a_nan_saved_as_null_loads_as_zero() {
        let saved =
            S { name: None, a: f64::NAN, list: vec![1., f64::INFINITY, 2.], b: f32::NAN };
        let mut text = serde_json::to_vec(&saved).unwrap();
        assert!(
            serde_json::from_slice::<S>(&text).is_err(),
            "serde_json still refuses it"
        );
        let mut seen = vec![];
        let s: S =
            decode_repairing_nan(&mut text, |at| seen.push(at.to_string())).unwrap();
        assert_eq!(s, S { name: None, a: 0., list: vec![1., 0., 2.], b: 0. });
        assert_eq!(seen.len(), 3);
        assert!(seen[0].ends_with("\"a\":"), "{seen:?}");
    }

    #[test]
    fn pretty_printed_and_other_errors() {
        let saved = S { name: Some("null".into()), a: 1., list: vec![f64::NAN], b: 2. };
        let mut text = serde_json::to_vec_pretty(&saved).unwrap();
        let s: S = decode_repairing_nan(&mut text, |_| ()).unwrap();
        assert_eq!(s.list, vec![0.]);
        assert_eq!(s.name.as_deref(), Some("null"));
        // anything else is still an error
        let mut bad = br#"{"name":null,"a":"x","list":[],"b":1}"#.to_vec();
        assert!(decode_repairing_nan::<S>(&mut bad, |_| ()).is_err());
        let mut bad = br#"{"name":3,"a":1,"list":[],"b":1}"#.to_vec();
        assert!(decode_repairing_nan::<S>(&mut bad, |_| ()).is_err());
    }
}
