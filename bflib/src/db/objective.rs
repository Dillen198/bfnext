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

use super::{
    Db, Map, MapM, MapS, Set, fat_cow,
    group::{DeployKind, SpawnedGroup, SpawnedUnit},
    logistics::{Inventory, LogiStage, Warehouse},
};
use crate::{
    group, group_health, group_mut,
    landcache::LandCache,
    maybe,
    msgq::MsgTyp,
    objective, objective_mut,
    spawnctx::{Despawn, SpawnCtx, SpawnLoc},
    unit, unit_mut,
};
use anyhow::{Context, Result, anyhow};
use bfprotocols::{
    cfg::{
        Deployable, DeployableKind, DeployableObjective, FatCowCfg, MATERIEL_ITEM,
        UnitTag, Vehicle, VictoryCondition, fmt_mult, split_by_weight,
    },
    db::{
        group::{GroupId, UnitId},
        objective::{ObjectiveId, ObjectiveKind},
    },
    stats::Stat,
};
use chrono::{Duration, prelude::*};
use compact_str::{CompactString, format_compact};
use dcso3::{
    LuaVec2, LuaVec3, MizLua, Quad2, String, Vector2, Vector3,
    airbase::Airbase,
    azumith2d_to, centroid2d,
    coalition::Side,
    controller::Command,
    coord::Coord,
    cvt_err,
    env::miz::{GroupKind, MizIndex},
    group::Group,
    land::Land,
    net::Ucid,
    object::{DcsObject, DcsOid},
    unit::{ClassUnit, Unit},
    warehouse::LiquidType,
};
use enumflags2::BitFlags;
use fxhash::{FxHashMap, FxHashSet};
use log::{debug, error, info, warn};
use mlua::{Value, prelude::*};
use serde_derive::{Deserialize, Serialize};
use smallvec::{SmallVec, smallvec};
use std::{cmp::max, str::FromStr, sync::Arc};

#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
pub enum ObjGroupClass {
    Logi,
    Aaa,
    Lr,
    Mr,
    Sr,
    Armor,
    Services,
    Naval,
    Infantry,
    Other,
}

impl ObjGroupClass {
    pub fn is_services(&self) -> bool {
        match self {
            Self::Services => true,
            Self::Logi
            | Self::Aaa
            | Self::Lr
            | Self::Mr
            | Self::Sr
            | Self::Armor
            | Self::Naval
            | Self::Infantry
            | Self::Other => false,
        }
    }

    pub fn is_logi(&self) -> bool {
        match self {
            Self::Logi => true,
            Self::Services
            | Self::Aaa
            | Self::Lr
            | Self::Mr
            | Self::Sr
            | Self::Armor
            | Self::Naval
            | Self::Infantry
            | Self::Other => false,
        }
    }

    pub fn is_infantry(&self) -> bool {
        matches!(self, Self::Infantry)
    }
}

impl From<&str> for ObjGroupClass {
    fn from(s: &str) -> Self {
        if s.starts_with("BLOGI")
            || s.starts_with("RLOGI")
            || s.starts_with("NLOGI")
            || s.starts_with("LOGI")
            || s.starts_with("BDEPFARP")
            || s.starts_with("RDEPFARP")
        {
            ObjGroupClass::Logi
        } else if s.starts_with("BSERVICES")
            || s.starts_with("RSERVICES")
            || s.starts_with("NSERVICES")
            || s.starts_with("SERVICES")
        {
            ObjGroupClass::Services
        } else if s.starts_with("BAAA")
            || s.starts_with("RAAA")
            || s.starts_with("NAAA")
            || s.starts_with("AAA")
        {
            ObjGroupClass::Aaa
        } else if s.starts_with("BLR")
            || s.starts_with("RLR")
            || s.starts_with("NLR")
            || s.starts_with("LR")
        {
            ObjGroupClass::Lr
        } else if s.starts_with("BMR")
            || s.starts_with("RMR")
            || s.starts_with("NMR")
            || s.starts_with("MR")
        {
            ObjGroupClass::Mr
        } else if s.starts_with("BSR")
            || s.starts_with("RSR")
            || s.starts_with("NSR")
            || s.starts_with("SR")
        {
            ObjGroupClass::Sr
        } else if s.starts_with("BARMOR")
            || s.starts_with("RARMOR")
            || s.starts_with("NARMOR")
            || s.starts_with("ARMOR")
        {
            ObjGroupClass::Armor
        } else if s.starts_with("BINF")
            || s.starts_with("RINF")
            || s.starts_with("NINF")
            || s.starts_with("INF")
        {
            ObjGroupClass::Infantry
        } else if s.starts_with("BCARRIER")
            || s.starts_with("RCARRIER")
            || s.starts_with("NCARRIER")
            || s.starts_with("CARRIER")
            || s.starts_with("BESCORT")
            || s.starts_with("RESCORT")
            || s.starts_with("NESCORT")
            || s.starts_with("ESCORT")
            || s.starts_with("BNAVALAA")
            || s.starts_with("RNAVALAA")
            || s.starts_with("NNAVALAA")
            || s.starts_with("NAVALAA")
        {
            ObjGroupClass::Naval
        } else {
            ObjGroupClass::Other
        }
    }
}

impl From<bfprotocols::cfg::GarrisonClass> for ObjGroupClass {
    fn from(c: bfprotocols::cfg::GarrisonClass) -> Self {
        use bfprotocols::cfg::GarrisonClass as G;
        match c {
            G::Logi => ObjGroupClass::Logi,
            G::Aaa => ObjGroupClass::Aaa,
            G::Lr => ObjGroupClass::Lr,
            G::Mr => ObjGroupClass::Mr,
            G::Sr => ObjGroupClass::Sr,
            G::Armor => ObjGroupClass::Armor,
            G::Services => ObjGroupClass::Services,
            G::Infantry => ObjGroupClass::Infantry,
            G::Naval => ObjGroupClass::Naval,
            G::Other => ObjGroupClass::Other,
        }
    }
}

/// True for the template names the `logi_from_scenery` mode replaces with the
/// map-building mechanic: the LOGI / LOGIA / LOGIB command-centre groups, the
/// DEPOT resupply-pad groups, and the FUEL depot groups. Each of these is a
/// cluster of `.Ammunition depot` / `FARP Ammo Dump` / `FARP Fuel Depot`
/// statics plus an invisible FARP pad -- structures that (a) count against the
/// objective's health when bombed and (b) drop an invisible pad that can land
/// on a runway. When the mode is on, `G` zones resolving to one of these are
/// skipped entirely (no group spawned) and the objective's logi rating comes
/// from surviving real map buildings instead. `SERVICES` is deliberately NOT
/// included -- that template is actual AA defences (Avenger / Linebacker /
/// Roland / infantry), not infrastructure.
pub fn is_logi_family_template(name: &str) -> bool {
    if matches!(ObjGroupClass::from(name), ObjGroupClass::Logi) {
        return true;
    }
    let stem = name.trim_start_matches(['B', 'R', 'N']);
    stem.starts_with("DEPOT") || stem.starts_with("FUEL")
}

/// Whether a campaign-ending countdown (last stand, victory reset) should be
/// announced on this tick, given the seconds remaining on the previous check
/// (`None` = first check since arming or since a restart) and now.
///
/// Announced when the countdown crosses a whole hour, and then 30, 15, 10, 5,
/// 2 and 1 minutes and 30 and 10 seconds out. Both callers run on a tick, and
/// used to put a fresh screen-clearing panel up on every one of them for the
/// whole of an hour-long countdown.
pub(super) fn countdown_announce_due(prev: Option<i64>, remaining: i64) -> bool {
    const MARKS: [i64; 8] = [1800, 900, 600, 300, 120, 60, 30, 10];
    let Some(prev) = prev else { return true };
    let crossed = |t: i64| prev > t && remaining <= t;
    // The only whole hour this tick can have crossed is the smallest one at
    // or above `remaining`.
    let hour = (remaining.max(1) + 3599).div_euclid(3600) * 3600;
    MARKS.iter().any(|t| crossed(*t)) || crossed(hour)
}

/// The shortest a round-over announcement stays up before the server resets.
/// With no `auto_reset` delay configured the reset used to follow on the very
/// next tick, before a single panel had been drawn: the round ended and
/// nobody in the game was told who won.
const MIN_VICTORY_NOTICE_SECS: i64 = 30;

/// No objective held by another side within `reach_sq` (squared metres) of
/// `pos`: a rear area the fighting has left behind. `held` is every
/// objective a side holds, neutral ones left out.
fn in_rear_area(
    held: &[(Side, na::Point2<f64>)],
    owner: Side,
    pos: na::Point2<f64>,
    reach_sq: f64,
) -> bool {
    !held
        .iter()
        .any(|(side, p)| *side != owner && na::distance_squared(p, &pos) <= reach_sq)
}

/// The line that tells the server a round is over and who won it.
pub(crate) fn round_over_text(side: Side) -> CompactString {
    match side {
        Side::Blue | Side::Red => {
            format_compact!("ROUND OVER: {side:?} has won the war!")
        }
        Side::Neutral => {
            format_compact!(
                "ROUND OVER: the round has run its full length and ends in a draw."
            )
        }
    }
}

/// "1h 05m", "12m 30s", "45s" -- for the countdown panels.
pub(super) fn fmt_countdown(secs: i64) -> CompactString {
    let secs = secs.max(0);
    let (h, m, s) = (secs / 3600, (secs % 3600) / 60, secs % 60);
    if h > 0 {
        format_compact!("{h}h {m:02}m")
    } else if m > 0 {
        format_compact!("{m}m {s:02}s")
    } else {
        format_compact!("{s}s")
    }
}

/// The side that has met the MapOwned victory condition, if any. Only
/// objectives a side actually owns count toward it: Neutral bases used to be
/// credited to *both* sides, and Blue was tested first, so a map with a
/// Neutral-heavy middle handed Blue the win whatever Red held. A side that
/// owns `fraction` of all objectives wins; if both do (only possible with a
/// fraction of 0.5 or less) it is a tie and nobody wins.
pub(super) fn map_owned_winner(
    blue: usize,
    red: usize,
    total: usize,
    fraction: f64,
) -> Option<Side> {
    if total == 0 {
        return None;
    }
    let total = total as f64;
    let blue_met = blue as f64 / total >= fraction;
    let red_met = red as f64 / total >= fraction;
    match (blue_met, red_met) {
        (true, false) => Some(Side::Blue),
        (false, true) => Some(Side::Red),
        (true, true) | (false, false) => None,
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
pub struct ObjGroup(String);

impl FromStr for ObjGroup {
    type Err = LuaError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        Ok(Self(String::from(s)))
    }
}

impl FromLua for ObjGroup {
    fn from_lua(value: LuaValue, _lua: &Lua) -> LuaResult<Self> {
        match value {
            Value::String(s) => s.to_str()?.parse(),
            _ => Err(cvt_err("ObjGroup")),
        }
    }
}

impl ObjGroup {
    pub(super) fn template(&self, side: Side) -> (Side, String) {
        let s = match self.0.rsplit_once("-") {
            Some((l, _)) => l,
            None => self.0.as_str(),
        };
        if s.starts_with("R") {
            (Side::Red, s.into())
        } else if s.starts_with("B") {
            (Side::Blue, s.into())
        } else if s.starts_with("N") {
            (Side::Neutral, s.into())
        } else {
            let pfx = match side {
                Side::Red => "R",
                Side::Blue => "B",
                Side::Neutral => "N",
            };
            (side, format_compact!("{}{}", pfx, s).into())
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Serialize, Deserialize)]
pub enum Zone {
    Circle { pos: Vector2, radius: f64 },
    Quad { pos: Vector2, points: Quad2 },
}

impl Default for Zone {
    fn default() -> Self {
        Self::Circle { pos: Vector2::zeros(), radius: 0. }
    }
}

impl Zone {
    pub fn contains(&self, pos: Vector2) -> bool {
        match self {
            Self::Circle { pos: center, radius } => {
                na::distance_squared(&(*center).into(), &pos.into()) <= radius.powi(2)
            }
            Self::Quad { points, .. } => points.contains(LuaVec2(pos)),
        }
    }

    pub fn pos(&self) -> Vector2 {
        match self {
            Self::Circle { pos, .. } => *pos,
            Self::Quad { pos, .. } => *pos,
        }
    }

    /// returns the radius of the smallest circle that contains the zone
    pub fn radius(&self) -> f64 {
        match self {
            Self::Circle { radius, .. } => *radius,
            Self::Quad { pos, points } => [points.p0, points.p1, points.p2, points.p3]
                .into_iter()
                .fold(0., |max, p| {
                    let d = na::distance_squared(&p.0.into(), &(*pos).into());
                    if d > max { d } else { max }
                })
                .sqrt(),
        }
    }

    /// scale the zone by the specified factor which must be non
    /// negative.
    pub fn scale(&self, factor: f64) -> Self {
        match self {
            Self::Quad { pos, points } => {
                Self::Quad { pos: *pos, points: points.scale(factor) }
            }
            Self::Circle { pos, radius } => {
                let factor = factor.clamp(0., f64::INFINITY);
                Self::Circle { pos: *pos, radius: *radius * factor }
            }
        }
    }

    /// returns true if the specified circle is totally contained by the zone
    #[allow(unused)]
    pub fn contains_circle(&self, center: Vector2, radius: f64) -> bool {
        match self {
            Self::Quad { pos: _, points } => points.contains_circle(center, radius),
            Self::Circle { pos, radius: r } => {
                let d = na::distance(&center.into(), &(*pos).into());
                *r >= radius + d
            }
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Objective {
    pub id: ObjectiveId,
    pub name: String,
    pub owner: Side,
    pub(super) kind: ObjectiveKind,
    pub(super) groups: MapS<Side, Set<GroupId>>,
    pub(super) health: u8,
    pub(super) logi: u8,
    #[serde(default)]
    pub(super) infantry: u8,
    /// Weighted munitions/materiel readiness (0-100). Weighted by how much
    /// of each item the side produces, so the number moves when the base runs
    /// short of something it actually burns through, instead of being an
    /// unweighted mean over hundreds of item types in which a rare store and
    /// a chaff cartridge count the same.
    #[serde(default)]
    pub(super) supply: u8,
    #[serde(default)]
    pub(super) fuel: u8,
    /// Weighted airframe availability (0-100), tracked separately from
    /// `supply` -- a base with full magazines and no aircraft is not a
    /// supplied base, and blending the two hid that.
    #[serde(default)]
    pub(super) aircraft: u8,
    pub(super) threatened: bool,
    pub(super) last_threatened_ts: DateTime<Utc>,
    pub(super) last_change_ts: DateTime<Utc>,
    #[serde(default)]
    pub(super) warehouse: Warehouse,
    #[serde(default)]
    pub(super) zone: Zone,
    #[serde(default)]
    pub(super) logistics_detached: bool,
    /// Set via the UNLIMITED_SUPPLY trigger zone property in the mission
    /// editor (same mechanism as LOGISTICS_DETACHED). Never runs low on
    /// weapons/vehicles/fuel, regardless of production/consumption -- only
    /// affects item types this objective's side already has access to.
    /// Does not cover aircraft; see unlimited_aircraft for that.
    #[serde(default)]
    pub(super) unlimited_supply: bool,
    /// Set via the UNLIMITED_AIRCRAFTS trigger zone property. Same idea as
    /// unlimited_supply but scoped to aircraft types only, so a base's
    /// plane/helicopter roster can be made unlimited independently of its
    /// weapons/fuel stock.
    #[serde(default)]
    pub(super) unlimited_aircraft: bool,
    #[serde(default)]
    pub points: i32,
    /// After a capture, the assaulting troop groups that are holding the base
    /// during the consolidation window. While non-empty the garrison does not
    /// spawn and `captureable()` stays true. Cleared on consolidation (troops
    /// banked the whole window), when the base goes Neutral (every holding
    /// squad killed), or when the last holding squad is removed on purpose
    /// rather than killed (see `Db::scrub_capture_hold`).
    #[serde(default)]
    pub(super) capture_hold: Vec<GroupId>,
    /// When the capture landed. Kept for reporting; the hold itself is driven
    /// by `capture_hold_progress`, not by wall-clock elapsed since this.
    #[serde(default)]
    pub(super) capture_hold_ts: Option<DateTime<Utc>>,
    /// Seconds of consolidation progress banked so far, against
    /// `capture_consolidation_secs`. Accrues while the holding troops are in
    /// the zone -- faster with more squads -- and is bumped outright when a
    /// logistics or supply crate lands. Progress pauses when the troops leave;
    /// it is never rolled back.
    #[serde(default)]
    pub(super) capture_hold_progress: f64,
    /// Last tick progress was accrued on, so accrual is tick-rate independent.
    #[serde(default)]
    pub(super) capture_hold_tick: Option<DateTime<Utc>>,
    /// Last time a holding squad was seen inside the zone, for the
    /// out-of-zone grace period.
    #[serde(default)]
    pub(super) capture_hold_in_zone_ts: Option<DateTime<Utc>>,
    /// True while accrual is paused because the holding troops are outside the
    /// zone past the grace period. Drives the F10 label and the one-shot
    /// paused/resumed panels.
    #[serde(default)]
    pub(super) capture_hold_stalled: bool,
    /// Commander's intent marker, settable via the fowlengine Discord bot / bfdb
    /// admin API. Display/coordination only -- does not affect AI or logistics.
    #[serde(default)]
    pub(super) priority: bool,
    #[serde(skip)]
    pub(super) spawned: bool,
    #[serde(skip)]
    pub(super) enabled: bool,
    #[serde(skip)]
    pub(super) last_activate: DateTime<Utc>,
    #[serde(skip)]
    pub(super) threat_pos3: Vector3,
}

impl Objective {
    pub fn name(&self) -> &str {
        self.name.as_str()
    }

    pub fn health(&self) -> u8 {
        self.health
    }

    pub fn last_change(&self) -> DateTime<Utc> {
        self.last_change_ts
    }

    /// Where the auto-repair countdown runs from: the last time the base
    /// changed, or the last time an enemy was near it, whichever is later.
    ///
    /// It used to be `last_change_ts` alone, and repairs are only *skipped*
    /// while the base is threatened -- the clock kept running underneath. So
    /// a long assault that stopped killing things for a while (a Chinook run
    /// back to a FARP for troops) came back to a base whose countdown had
    /// expired mid-attack: the first quiet tick rebuilt a group at its post,
    /// on the runway, next to the attackers who had just cleared it (Discord,
    /// Sept 28: "repairing is a race against time", "infantry just spawned
    /// in the middle of the runway"). Every sighting of an enemy now restarts
    /// the full countdown, so a base only heals once it has been left alone
    /// for a whole repair interval.
    pub fn repair_clock_start(&self) -> DateTime<Utc> {
        self.last_change_ts.max(self.last_threatened_ts)
    }

    pub fn logi(&self) -> u8 {
        self.logi
    }

    pub fn captureable(&self) -> bool {
        // A base still in its post-capture hold (garrison not yet consolidated)
        // is defended by nothing but the assault force. It is not open to a
        // fresh capture timer (`check_capture` skips it) -- the defender's
        // counterplay is to kill that force, which drops the base to Neutral
        // (`check_capture_hold`) and makes it takeable by either side.
        !self.capture_hold.is_empty() || (self.health <= 20 && self.infantry == 0)
    }

    /// True while the base is held only by the assaulting troops after a
    /// capture and hasn't consolidated its garrison yet.
    pub fn in_capture_hold(&self) -> bool {
        !self.capture_hold.is_empty()
    }

    /// Consolidation progress as (percent complete, seconds remaining), or
    /// `None` when the base isn't mid-hold. `total` is the configured
    /// consolidation window; extra squads and delivered crates make the
    /// seconds-remaining shrink faster than wall clock.
    pub fn capture_hold_pct(&self, total: u32) -> Option<(u8, i64)> {
        if self.capture_hold.is_empty() || total == 0 {
            return None;
        }
        let total = total as f64;
        let done = self.capture_hold_progress.clamp(0., total);
        let pct = ((done / total) * 100.).clamp(0., 100.) as u8;
        Some((pct, (total - done).max(0.).ceil() as i64))
    }

    /// True while consolidation is paused because the holding troops left the
    /// objective zone past the grace period.
    pub fn capture_hold_stalled(&self) -> bool {
        self.capture_hold_stalled
    }

    /// Drop the post-capture hold and every scrap of its accounting, so a base
    /// that is re-taken later starts its next hold from zero.
    pub(super) fn clear_capture_hold(&mut self) {
        self.capture_hold.clear();
        self.capture_hold_ts = None;
        self.capture_hold_progress = 0.;
        self.capture_hold_tick = None;
        self.capture_hold_in_zone_ts = None;
        self.capture_hold_stalled = false;
    }

    pub fn owner(&self) -> Side {
        self.owner
    }

    pub fn priority(&self) -> bool {
        self.priority
    }

    #[allow(dead_code)]
    pub fn is_farp(&self) -> bool {
        match &self.kind {
            ObjectiveKind::Farp { .. } => true,
            ObjectiveKind::Airbase
            | ObjectiveKind::Fob
            | ObjectiveKind::Logistics
            | ObjectiveKind::NavalBase
            | ObjectiveKind::CarrierGroup { .. }
            | ObjectiveKind::Factory { .. }
            | ObjectiveKind::SpecialSamSite
            | ObjectiveKind::CommandCenter => false,
        }
    }

    /// The Fat Cow config, if this objective is a Fat Cow FARP.
    pub fn fat_cow(&self) -> Option<&FatCowCfg> {
        match &self.kind {
            ObjectiveKind::Farp { spec, .. } => match &spec.kind {
                DeployableKind::Objective(parts) => parts.fat_cow.as_ref(),
                DeployableKind::Group { .. } => None,
            },
            _ => None,
        }
    }

    pub fn is_airbase(&self) -> bool {
        match &self.kind {
            ObjectiveKind::Airbase => true,
            ObjectiveKind::Farp { .. }
            | ObjectiveKind::Fob
            | ObjectiveKind::Logistics
            | ObjectiveKind::NavalBase
            | ObjectiveKind::CarrierGroup { .. }
            | ObjectiveKind::Factory { .. }
            | ObjectiveKind::SpecialSamSite
            | ObjectiveKind::CommandCenter => false,
        }
    }

    pub fn get_equipment(&self, name: &str) -> Inventory {
        self.warehouse.equipment.get(name).copied().unwrap_or_default()
    }

    pub fn get_liquids(&self, name: &LiquidType) -> Inventory {
        self.warehouse.liquids.get(name).copied().unwrap_or_default()
    }

    pub fn pos(&self) -> Vector2 {
        self.zone.pos()
    }

    pub fn radius(&self) -> f64 {
        self.zone.radius()
    }

    pub fn contains(&self, pos: Vector2) -> bool {
        self.zone.contains(pos)
    }

    pub fn groups(&self) -> &MapS<Side, Set<GroupId>> {
        &self.groups
    }

    pub fn supply(&self) -> u8 {
        self.supply
    }

    pub fn fuel(&self) -> u8 {
        self.fuel
    }

    /// Weighted airframe availability, 0-100. See the field docs.
    pub fn aircraft(&self) -> u8 {
        self.aircraft
    }

    pub fn threatened(&self) -> bool {
        self.threatened
    }

    pub fn infantry(&self) -> u8 {
        self.infantry
    }

    pub fn unlimited_supply(&self) -> bool {
        self.unlimited_supply
    }

    pub fn unlimited_aircraft(&self) -> bool {
        self.unlimited_aircraft
    }

    pub fn logistics_detached(&self) -> bool {
        self.logistics_detached
    }

    pub fn last_threatened(&self) -> DateTime<Utc> {
        self.last_threatened_ts
    }

    pub fn warehouse(&self) -> &Warehouse {
        &self.warehouse
    }

    pub fn points(&self) -> i32 {
        self.points
    }

    pub fn kind(&self) -> &ObjectiveKind {
        &self.kind
    }
}

/// One friendly capture group's standing relative to an objective, for
/// `Db::capture_diagnosis`.
#[derive(Debug, Clone)]
pub struct CaptureTroopStatus {
    /// Squad name from the troop config, or "dismounted infantry".
    pub name: CompactString,
    /// False for troop types configured `can_capture = false` -- they can
    /// sit in the zone forever and nothing happens.
    pub can_capture: bool,
    /// At least one living unit is inside the capture zone.
    pub in_zone: bool,
    /// Metres the nearest living unit sits outside the zone edge (0 when in
    /// the zone). Approximate for quad zones.
    pub outside_by: f64,
}

/// Why an objective is or isn't being captured -- see `Db::capture_diagnosis`.
#[derive(Debug, Clone)]
pub struct CaptureDiagnosis {
    pub obj_name: CompactString,
    pub owner: Side,
    /// The base is in its post-capture consolidation hold (takeable now by
    /// either side, garrison still down).
    pub in_capture_hold: bool,
    /// The objective itself currently meets the capture preconditions.
    pub obj_eligible: bool,
    /// Objective-level blockers in plain language; empty when `obj_eligible`.
    pub obj_blockers: SmallVec<[CompactString; 3]>,
    /// Seconds left on the post-owner-change cooldown, if one is running.
    pub cooldown_secs: Option<i64>,
    /// (capturing side, seconds held so far, base momentum seconds) if a
    /// capture timer is currently running.
    pub in_progress: Option<(Side, i64, i64)>,
    /// The asking side's capture-capable groups in or near the zone.
    pub troops: SmallVec<[CaptureTroopStatus; 4]>,
    /// Population scaling in force against this objective's owner, in
    /// words, or None when normal rules apply.
    pub undefended: Option<CompactString>,
}

impl CaptureDiagnosis {
    /// A one-line summary for list views (Capturable / Contested).
    pub fn one_liner(&self) -> CompactString {
        if let Some((side, held, base)) = self.in_progress {
            return format_compact!(
                "being taken by {side:?} -- held {held}s (~{base}s needed)"
            );
        }
        if let Some(cd) = self.cooldown_secs {
            return format_compact!(
                "just changed hands -- {cd}s cooldown before a new attempt"
            );
        }
        let have_capture_troops = self.troops.iter().any(|t| t.can_capture);
        let in_zone = self.troops.iter().any(|t| t.can_capture && t.in_zone);
        if !self.obj_eligible {
            return self
                .obj_blockers
                .first()
                .cloned()
                .unwrap_or_else(|| CompactString::from("not eligible yet"));
        }
        if in_zone {
            CompactString::from("eligible -- capture troops in the zone, hold position")
        } else if have_capture_troops {
            CompactString::from("eligible -- move your capture troops into the zone")
        } else {
            CompactString::from("eligible -- no capture troops near the zone")
        }
    }
}

/// What an admin repair put back: groups rebuilt, and logistics buildings
/// counted as standing again.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct AdminRepair {
    pub groups: usize,
    pub buildings: u32,
}

impl std::fmt::Display for AdminRepair {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let plural = |n: u64, one: &str, many: &str| {
            if n == 1 { format!("1 {one}") } else { format!("{n} {many}") }
        };
        match (self.groups, self.buildings) {
            (0, 0) => f.write_str("nothing to repair"),
            (g, 0) => write!(f, "{}", plural(g as u64, "group", "groups")),
            (0, b) => write!(
                f,
                "{}",
                plural(b as u64, "logistics building", "logistics buildings")
            ),
            (g, b) => write!(
                f,
                "{}, {}",
                plural(g as u64, "group", "groups"),
                plural(b as u64, "logistics building", "logistics buildings")
            ),
        }
    }
}
impl Db {
    pub fn objective(&self, id: &ObjectiveId) -> Result<&Objective> {
        objective!(self, id)
    }

    /// Set or clear the commander's-intent priority marker on an objective.
    /// Display/coordination only; intentionally does not touch AI targeting,
    /// logistics weighting, or any other gameplay logic.
    pub fn set_objective_priority(
        &mut self,
        id: &ObjectiveId,
        priority: bool,
    ) -> Result<()> {
        objective_mut!(self, *id)?.priority = priority;
        Ok(())
    }

    pub fn objectives(&self) -> impl Iterator<Item = (&ObjectiveId, &Objective)> {
        self.persisted.objectives.into_iter()
    }

    /// returns the closest objective that matches the critera to the specified point
    /// (distance, heading from objective to point, objective)
    pub fn objective_near_point<P: Fn(&Objective) -> bool>(
        obj: &MapM<ObjectiveId, Objective>,
        pos: Vector2,
        p: P,
    ) -> Option<(f64, f64, &Objective)> {
        let (dist, obj) =
            obj.into_iter().fold((f64::MAX, None), |(cur_dist, cur_obj), (_, obj)| {
                if !p(obj) {
                    (cur_dist, cur_obj)
                } else {
                    let dist = na::distance_squared(&obj.zone.pos().into(), &pos.into());
                    if dist < cur_dist { (dist, Some(obj)) } else { (cur_dist, cur_obj) }
                }
            });
        obj.map(|obj| (dist.sqrt(), azumith2d_to(obj.zone.pos(), pos), obj))
    }

    fn compute_objective_status(&self, obj: &Objective) -> Result<(u8, u8, u8)> {
        let (mut health, mut logi, infantry, unit_total) = obj
            .groups
            .get(&obj.owner)
            .map(|groups| -> Result<(u8, u8, u8, u32)> {
                let mut total = 0;
                let mut alive = 0;
                let mut logi_total = 0;
                let mut logi_alive = 0;
                let mut infantry_total = 0;
                let mut infantry_alive = 0;
                let mut has_supply_ship = false;
                let mut supply_ship_alive = false;

                for gid in groups {
                    let group = group!(self, gid)?;
                    let is_logi = group.class.is_logi();
                    let is_infantry = group.class.is_infantry();
                    for uid in &group.units {
                        let unit = unit!(self, uid)?;

                        // Check if this is a supply ship (for carrier groups)
                        if let ObjectiveKind::CarrierGroup { .. } = &obj.kind
                            && (group.name.contains("SUPPLY")
                                || unit.name.contains("SUPPLY"))
                        {
                            has_supply_ship = true;
                            if !unit.dead {
                                supply_ship_alive = true;
                            }
                        }

                        if !unit.tags.contains(UnitTag::Invincible) {
                            total += 1;
                            if is_logi {
                                logi_total += 1;
                            }
                            if is_infantry {
                                infantry_total += 1;
                            }
                            if !unit.dead {
                                alive += 1;
                                if is_logi {
                                    logi_alive += 1;
                                }
                                if is_infantry {
                                    infantry_alive += 1;
                                }
                            }
                        }
                    }
                }

                // An objective with no destructible units at all has nothing
                // to be bombed out of, so it reads as fully healthy. Without
                // this the division is 0/0, which lands on 0 -- and health 0
                // means `maybe_do_repairs` neutralises the objective and
                // `captureable()` (health <= 20 && infantry == 0) reports it as
                // free for the taking. That is exactly the shape a logistics
                // hub takes once its LOGI/DEPOT/FUEL groups are no longer
                // spawned, so every hub on the map would have quietly gone
                // Neutral on the first repair pass.
                let pct = |alive: u32, total: u32| -> u8 {
                    if total == 0 {
                        return 100;
                    }
                    ((alive as f32 / total as f32) * 100.).trunc() as u8
                };
                let health = pct(alive, total);
                // Logi keeps the 0-when-absent reading: it is what marks a
                // carrier dead in the water, and `logi_from_scenery` overrides
                // it below for every land objective anyway.
                let mut logi = if logi_total == 0 {
                    0
                } else {
                    ((logi_alive as f32 / logi_total as f32) * 100.).trunc() as u8
                };
                // No infantry template means no defenders, which is 0%, not
                // 100% -- this one really is "nothing there".
                let infantry = if infantry_total == 0 {
                    0
                } else {
                    ((infantry_alive as f32 / infantry_total as f32) * 100.).trunc() as u8
                };

                // For carrier groups with supply ships, logi becomes 0 if supply ship is dead
                if let ObjectiveKind::CarrierGroup { .. } = &obj.kind
                    && has_supply_ship
                    && !supply_ship_alive
                {
                    logi = 0;
                }

                Ok((health, logi, infantry, total))
            })
            // No groups registered for the owner at all -- again, nothing to
            // destroy rather than destroyed.
            .unwrap_or(Ok((100, 0, 0, 0)))?;

        // Logistics-relevant map buildings (warehouses, fuel depots, etc.)
        // inside this objective's zone. See scan_objective_scenery /
        // check_scenery_buildings.
        let destroyed = self
            .ephemeral
            .scenery_destroyed_by_objective
            .get(&obj.id)
            .copied()
            .unwrap_or(0);
        let total =
            self.ephemeral.scenery_total_by_objective.get(&obj.id).copied().unwrap_or(0);
        // Carriers keep the supply-ship logi mechanic above; every land
        // objective uses the scenery mode when it's configured.
        let scenery_cfg = self
            .ephemeral
            .cfg
            .logi_from_scenery
            .as_ref()
            // A Fat Cow is its trucks: kill them and it closes, whatever
            // buildings happen to be standing in its zone.
            .filter(|_| {
                !matches!(obj.kind, ObjectiveKind::CarrierGroup { .. })
                    && obj.fat_cow().is_none()
            });
        if let Some(sc) = scenery_cfg {
            // logi IS the surviving-buildings fraction -- there are no logi
            // groups. Objectives the scan found nothing at use the fallback.
            logi = match total {
                0 => sc.fallback_logi.min(100),
                t => {
                    let remaining = t.saturating_sub(destroyed);
                    ((remaining as f32 / t as f32) * 100.).round() as u8
                }
            };
            // An objective whose only substance is those buildings -- a
            // logistics hub or depot, now that its LOGI/DEPOT groups are no
            // longer spawned -- has no units to lose, so unit-based health
            // would pin it at 100 forever: unbombable, and therefore never
            // `captureable()`. Let the buildings be its health too.
            if unit_total == 0 && total > 0 {
                health = logi;
            }
        } else if total > 0 && destroyed > 0 {
            // Legacy: buildings only scale down the group-based rating.
            let remaining_frac = 1. - (destroyed as f32 / total as f32).min(1.);
            logi = ((logi as f32) * remaining_frac).round() as u8;
        }

        // A base only becomes Neutral by having its garrison wiped out (see
        // `neutralize_depleted_objective` and `check_capture_hold`), and
        // `obj.groups` is keyed by side -- there is no Neutral entry to count.
        // So both of the "nothing left to destroy, read it as healthy" branches
        // above fire on a neutralised base and hand it back a health of 100,
        // and the scenery override then pins it to the surviving-warehouse
        // fraction. Either way `captureable()` (health <= 20) goes false the
        // moment anything recomputes the status -- a unit dying in the zone, a
        // warehouse bombed, a scenery sync -- so the base the panel just told
        // everyone "must be retaken with troops" could not be retaken at all.
        // It has no garrison: its health is zero until somebody captures it.
        if obj.owner == Side::Neutral && unit_total == 0 {
            health = 0;
        }

        Ok((health, logi, infantry))
    }

    pub(super) fn delete_objective(&mut self, oid: &ObjectiveId) -> Result<()> {
        let obj = self
            .persisted
            .objectives
            .remove_cow(oid)
            .ok_or_else(|| anyhow!("no such objective {oid}"))?;
        self.persisted.objectives_by_name.remove_cow(&obj.name);
        if let Some(lid) = obj.warehouse.supplier {
            let logi = objective_mut!(self, lid)?;
            logi.warehouse.destination.remove_cow(&obj.id);
            self.ephemeral
                .create_objective_markup(&self.persisted, objective!(self, lid)?);
        }
        for (_, groups) in &obj.groups {
            for gid in groups {
                self.delete_group(gid)?;
                self.persisted.objectives_by_group.remove_cow(gid);
            }
        }
        self.ephemeral.slot_info.retain(|_, si| &si.objective != oid);
        if let ObjectiveKind::Farp { spec: _, mobile, pad_template } = obj.kind {
            self.ephemeral.return_pad_template(&pad_template);
            // Its pad is a heliport of its own (`farp_pad_name`): nothing
            // reuses the name, so it has to go, or it stays a spawn point.
            if !mobile {
                let pad = crate::spawnctx::farp_pad_name(&obj.name, obj.id.inner());
                self.ephemeral.push_despawn(GroupId::new(), Despawn::Static(pad.into()));
            }
        }
        self.persisted.farps.remove_cow(oid);
        self.persisted.fat_cow_expiry.remove_cow(oid);
        self.persisted.special_sam_sites.remove_cow(oid);
        self.ephemeral.airbase_by_oid.remove(oid);
        self.ephemeral.remove_objective_markup(oid);
        self.ephemeral.stat(Stat::ObjectiveDestroyed { id: *oid });
        self.ephemeral.dirty();
        Ok(())
    }

    pub fn add_farp(
        &mut self,
        lua: MizLua,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        pos: Vector2,
        spec: &Deployable,
        parts: &DeployableObjective,
    ) -> Result<ObjectiveId> {
        self.add_farp_facing(lua, spctx, idx, side, pos, 0., spec, parts)
    }

    /// `add_farp` for a FARP laid out around something facing `heading`. Only
    /// a Fat Cow cares: `pos` is then the helicopter that brought it, and its
    /// pad and layout go around it as in `fat_cow`.
    pub fn add_farp_facing(
        &mut self,
        lua: MizLua,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        pos: Vector2,
        heading: f64,
        spec: &Deployable,
        parts: &DeployableObjective,
    ) -> Result<ObjectiveId> {
        let now = self.ephemeral.now();
        let land = Land::singleton(spctx.lua())?;
        let DeployableObjective {
            pad_templates: _,
            defenses_template,
            ammo_template,
            fuel_template,
            barracks_template,
            fat_cow,
        } = parts;
        let location = {
            let mut points: SmallVec<[Vector2; 16]> = smallvec![];
            let defenses = defenses_template
                .as_ref()
                .map(|t| spctx.get_template_ref(idx, GroupKind::Any, side, t))
                .transpose()?;
            let ammo = ammo_template
                .as_ref()
                .map(|t| spctx.get_template_ref(idx, GroupKind::Any, side, t))
                .transpose()?;
            let fuel = fuel_template
                .as_ref()
                .map(|t| spctx.get_template_ref(idx, GroupKind::Any, side, t))
                .transpose()?;
            let barracks = barracks_template
                .as_ref()
                .map(|t| spctx.get_template_ref(idx, GroupKind::Any, side, t))
                .transpose()?;
            macro_rules! acc_points {
                ($group:expr) => {
                    if let Some(g) = $group.as_ref() {
                        for unit in g.group.units()? {
                            let unit = unit?;
                            points.push(unit.pos()?);
                        }
                    }
                };
            }
            acc_points!(defenses);
            acc_points!(ammo);
            acc_points!(fuel);
            acc_points!(barracks);
            if points.is_empty() || fat_cow.is_some() {
                SpawnLoc::AtPosWithCenter { pos, center: pos }
            } else {
                let center = centroid2d(points);
                SpawnLoc::AtPosWithCenter { pos, center }
            }
        };
        // What to spawn once the unpacker is out of the way, and where. A
        // Fat Cow's layout is placed piece by piece around the helicopter;
        // everything else keeps its template's shape around `pos`.
        let components: SmallVec<[(String, SpawnLoc); 8]> = match fat_cow {
            None => [defenses_template, ammo_template, fuel_template, barracks_template]
                .into_iter()
                .flatten()
                .map(|name| (name.clone(), location.clone()))
                .collect(),
            Some(_) => fat_cow::part_templates(side)?
                .into_iter()
                .map(|name| {
                    let template =
                        spctx.get_template_ref(idx, GroupKind::Any, side, &name)?;
                    let local = centroid2d(
                        template
                            .group
                            .units()?
                            .into_iter()
                            .map(|u| u?.pos())
                            .collect::<Result<SmallVec<[Vector2; 8]>>>()?,
                    );
                    let at = SpawnLoc::AtPosExact {
                        pos: fat_cow::place(pos, heading, local),
                        group_heading: heading,
                    };
                    Ok((name, at))
                })
                .collect::<Result<_>>()?,
        };
        // The pad is the objective's position from here on.
        let pos = match fat_cow {
            None => pos,
            Some(_) => fat_cow::place(pos, heading, fat_cow::pad_offset()),
        };
        let dep_name =
            spec.path.last().ok_or_else(|| anyhow!("deployable has no name"))?;
        let pad_template =
            self.ephemeral.take_pad_template(side, dep_name).ok_or_else(|| {
                anyhow!("not enough farp pads available to build this farp")
            })?;
        let oid = ObjectiveId::new();
        let mut groups: Set<GroupId> = Set::new();
        // if the pad template is a boat then add it to units/groups so that it
        // will be handled properly when it is born
        let mut mobile = false;
        if let Ok(gifo) = spctx.get_template_ref(idx, GroupKind::Any, side, &pad_template)
            && let Ok(units) = gifo.group.units()
            && let Ok(unit) = units.first()
            && let Ok(typ) = unit.typ()
            && let Some(tags) = self.ephemeral.cfg.unit_classification.get(&Vehicle(typ))
            && tags.contains(UnitTag::Boat)
        {
            log::info!("adding naval spawn point {pad_template}");
            match self.add_group(
                spctx,
                idx,
                side,
                location.clone(),
                &pad_template,
                DeployKind::Objective { origin: oid },
                UnitTag::NavalSpawnPoint.into(),
            ) {
                Ok(gid) => {
                    mobile = true;
                    groups.insert_cow(gid);
                }
                Err(e) => {
                    self.ephemeral.return_pad_template(&pad_template);
                    return Err(e);
                }
            }
        }
        // delay the spawn of the other components so the unpacker can
        // get out of the way
        for (name, location) in components {
            {
                let gid = match self.add_and_queue_group(
                    spctx,
                    idx,
                    side,
                    location,
                    &name,
                    DeployKind::Objective { origin: oid },
                    BitFlags::empty(),
                    Some(now + Duration::seconds(60)),
                ) {
                    Ok(gid) => gid,
                    Err(e) => {
                        for gid in &groups {
                            let _ = self.delete_group(gid);
                        }
                        self.ephemeral.return_pad_template(&pad_template);
                        return Err(e);
                    }
                };
                groups.insert_cow(gid);
            }
        }
        let name = {
            let get_utm_zone = || -> Result<String> {
                let coord = Coord::singleton(spctx.lua())?;
                let pos = coord.lo_to_ll(LuaVec3(Vector3::new(pos.x, 0., pos.y)))?;
                let mgrs = coord.ll_to_mgrs(pos.latitude, pos.longitude)?;
                Ok(mgrs.utm_zone)
            };
            let utm_zone = get_utm_zone().unwrap_or_else(|_| String::from("UK"));
            let mut n = 0;
            loop {
                let kind = if fat_cow.is_some() { "fat cow" } else { "farp" };
                let name = String::from(format_compact!("{kind} {} {n}", utm_zone));
                if self.persisted.objectives_by_name.get(&name).is_none() {
                    break name;
                } else {
                    n += 1
                }
            }
        };
        let threat_pos3 = {
            let alt = land.get_height(LuaVec2(pos)).unwrap_or(0.);
            Vector3::new(pos.x, alt, pos.y)
        };
        let obj = Objective {
            id: oid,
            name: name.clone(),
            groups: MapS::from_iter([(side, groups)]),
            kind: ObjectiveKind::Farp {
                spec: spec.clone(),
                mobile,
                pad_template: pad_template.clone(),
            },
            zone: Zone::Circle {
                pos,
                radius: fat_cow.as_ref().map(|c| c.radius as f64).unwrap_or(2000.),
            },
            owner: side,
            health: 100,
            logi: 100,
            infantry: 0,
            aircraft: 100,
            supply: 0,
            fuel: 0,
            spawned: true,
            enabled: true,
            threatened: true,
            warehouse: Warehouse::default(),
            logistics_detached: false,
            unlimited_supply: false,
            unlimited_aircraft: false,
            priority: false,
            points: 0,
            capture_hold: vec![],
            capture_hold_ts: None,
            capture_hold_progress: 0.,
            capture_hold_tick: None,
            capture_hold_in_zone_ts: None,
            capture_hold_stalled: false,
            last_threatened_ts: now,
            last_change_ts: now,
            last_activate: DateTime::<Utc>::default(),
            threat_pos3,
        };
        for (_, groups) in &obj.groups {
            for gid in groups {
                self.persisted.objectives_by_group.insert_cow(*gid, oid);
            }
        }
        let pos = obj.zone.pos();
        let llpos =
            Coord::singleton(lua)?.lo_to_ll(LuaVec3(Vector3::new(pos.x, 0., pos.y)))?;
        self.ephemeral.stat(Stat::Objective {
            name: name.clone(),
            id: obj.id,
            kind: obj.kind.clone(),
            owner: obj.owner,
            pos: llpos,
        });
        let name_for_pad = name.clone();
        self.persisted.objectives.insert_cow(oid, obj);
        self.persisted.objectives_by_name.insert_cow(name, oid);
        self.persisted.farps.insert_cow(oid);
        // put the pad down at the new location, under its own name
        let pad_name = crate::spawnctx::farp_pad_name(&name_for_pad, oid.inner());
        spctx
            .move_farp_pad(idx, side, pad_template.as_str(), &pad_name, pos)
            .context("moving farp pad")?;
        let airbase = Airbase::get_by_name(spctx.lua(), pad_name.as_str().into())
            .with_context(|| format_compact!("getting airbase {pad_name}"))?;
        airbase.set_coalition(side)?;
        let airbase = airbase
            .object_id()
            .with_context(|| format_compact!("getting airbase {pad_name} object id"))?;
        self.ephemeral.airbase_by_oid.insert(oid, airbase);
        self.init_farp_warehouse(&oid).context("initializing farp warehouse")?;
        // A Fat Cow is stocked once, from what it flew in with;
        // setup_supply_lines leaves it without a hub.
        self.stock_fat_cow_warehouse(&oid).context("stocking fat cow warehouse")?;
        self.setup_supply_lines().context("setup supply lines")?;
        // Players build a FARP to fly from it: give it its first helicopters
        // now, from its hub, rather than whenever a delivery gets through.
        self.stock_new_farp_helicopters(&oid).context("stocking farp helicopters")?;
        let now = self.ephemeral.now();
        let trs = self
            .deliver_supplies_from_logistics_hubs(lua, now)
            .context("distributing supplies")?;
        match &mut self.ephemeral.logistics_stage {
            LogiStage::ExecuteTransfers { transfers } => transfers.extend(trs),
            stage @ (LogiStage::Complete { .. }
            | LogiStage::Init
            | LogiStage::SyncFromWarehouses { .. }
            | LogiStage::SyncToWarehouses { .. }) => {
                *stage = LogiStage::ExecuteTransfers { transfers: trs };
            }
        }
        crate::navaids::reallocate(&mut self.persisted, &self.ephemeral.cfg.navaids);
        self.ephemeral.create_objective_markup(&self.persisted, objective!(self, oid)?);
        self.ephemeral.dirty();
        Ok(oid)
    }

    pub(super) fn update_objective_status(
        &mut self,
        oid: &ObjectiveId,
        now: DateTime<Utc>,
    ) -> Result<()> {
        let (kind, health, logi, _prev_logi, name, owner, newly_capturable) = {
            let obj = objective!(self, oid)?;
            let prev_logi = obj.logi;
            let prev_health = obj.health;
            let prev_infantry = obj.infantry;
            let prev_eligible = obj.captureable() || obj.kind.is_special_sam_site();
            let (health, logi, infantry) = self.compute_objective_status(obj)?;
            let obj = objective_mut!(self, oid)?;
            obj.health = health;
            obj.logi = logi;
            obj.infantry = infantry;
            // Only advance the "time since last change" clock when the objective
            // actually changed. This function is called from many paths that
            // recompute an unchanged status (culling, scenery sync, threat
            // checks); bumping last_change_ts on every one of them keeps the
            // auto-repair countdown (see maybe_do_repairs) from ever elapsing,
            // which left bombed-out bases stuck showing "Repairing 100% ETA 0s"
            // while never actually rebuilding.
            if health != prev_health || logi != prev_logi || infantry != prev_infantry {
                obj.last_change_ts = now;
            }

            // For carrier groups, mark warehouse as damaged if supply ship is destroyed (logi drops to 0)
            if let ObjectiveKind::CarrierGroup { .. } = &obj.kind
                && prev_logi > 0
                && logi == 0
            {
                obj.warehouse.damaged = true;
                info!(
                    "[CARRIER_SUPPLY] {} warehouse disabled - supply ship destroyed",
                    obj.name
                );
            }

            let new_eligible = obj.captureable() || obj.kind.is_special_sam_site();
            // Don't fire the generic "is now capturable" broadcast while the
            // objective is in its post-capture hold (announced by the capture
            // flow instead), or while its garrison isn't even spawned -- a
            // freshly captured / culled base reads as "capturable" transiently
            // and firing the message right after a capture just confuses.
            let newly_capturable = !prev_eligible
                && new_eligible
                && obj.capture_hold.is_empty()
                && obj.spawned;
            (
                obj.kind.clone(),
                health,
                logi,
                prev_logi,
                obj.name.clone(),
                obj.owner,
                newly_capturable,
            )
        };
        self.will_objective_status(*oid, now);
        if newly_capturable {
            self.ephemeral.msgs().panel_to_all(
                15,
                false,
                match owner {
                    Side::Neutral => format_compact!(
                        "{name} is neutral and capturable -- either side, get troops into the zone."
                    ),
                    _ => format_compact!(
                        "{name} ({owner:?}) is undefended -- {:?} can capture it with troops in the zone.",
                        owner.opposite()
                    ),
                },
            );
        }
        self.ephemeral.stat(Stat::ObjectiveHealth {
            id: *oid,
            last_change: now,
            health,
            logi,
        });
        if let ObjectiveKind::Farp { .. } = &kind
            && logi == 0
        {
            self.delete_objective(oid)?;
        }
        self.ephemeral.dirty();
        debug!("objective {oid} health: {}, logi: {}", health, logi);
        Ok(())
    }

    /// Repair one damaged group, paid for out of the objective's own materiel
    /// (or supply). This is the per-tick auto-repair step -- `do_repairs`
    /// calls it once per objective per pass, so a wrecked base rebuilds a
    /// group at a time. Returns whether anything was actually repaired.
    ///
    /// Does NOT refresh the supply/fuel percentages the repair drew down --
    /// the caller runs `update_supply_status` once after its whole pass.
    pub fn repair_objective(
        &mut self,
        oid: ObjectiveId,
        now: DateTime<Utc>,
    ) -> Result<bool> {
        self.repair_objective_inner(oid, now, false)
    }

    /// Admin override: rebuild the objective outright, ignoring what it can
    /// afford, and report how many groups were put back together.
    ///
    /// `-admin repair` used to call the single-step `repair_objective` and
    /// print "repaired <base>" whatever came back, so it looked like a no-op
    /// twice over: it fixed at most one group per invocation, and it fixed
    /// none at all when the base was below `materiel.repair_cost` (250 on the
    /// live config) -- which is exactly the state a base an admin wants to
    /// repair is usually in.
    pub fn admin_repair_objective(
        &mut self,
        oid: ObjectiveId,
        now: DateTime<Utc>,
    ) -> Result<AdminRepair> {
        let mut repaired = 0;
        // Bounded: one iteration per damaged group, and the loop only
        // continues while a group actually got fixed, but don't let a
        // pathological objective spin the mission thread forever.
        while self.repair_objective_inner(oid, now, true)? {
            repaired += 1;
            if repaired >= 512 {
                break;
            }
        }
        // With logi_from_scenery the base's logistics are buildings, which
        // the group loop above never touches: an admin repair puts them back
        // in the count too. (6 Nov: a broken mission API counted every base's
        // buildings as destroyed, and only a restore could undo it.) The DCS
        // rubble stays until the next mission load rescans the base.
        let buildings = self.persisted.scenery_destroyed.get(&oid).copied().unwrap_or(0);
        if buildings > 0 {
            self.ephemeral.scenery_destroyed_by_objective.remove(&oid);
            self.persisted.scenery_destroyed.remove_cow(&oid);
            self.ephemeral.dirty();
            self.update_objective_status(&oid, now)?;
        }
        Ok(AdminRepair { groups: repaired, buildings })
    }

    /// `free` skips both the affordability check and the charge -- see
    /// `admin_repair_objective`.
    fn repair_objective_inner(
        &mut self,
        oid: ObjectiveId,
        now: DateTime<Utc>,
        free: bool,
    ) -> Result<bool> {
        let repair_supply_cost = self.ephemeral.cfg.repair_supply_cost;
        // When the materiel commodity is in play, repairs are paid for in
        // materiel: a fixed number of units per group put back together, and
        // no materiel means no repair until a convoy gets through. That is
        // the whole point of running a supply line, and it replaces the old
        // draw, which shaved a flat percentage off *every* item type -- so
        // patching a runway also consumed a slice of the base's fighter
        // airframes and of every missile type it held.
        let materiel_cost = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.materiel.as_ref())
            .filter(|m| m.enabled)
            .map(|m| m.repair_cost);
        let obj = self
            .persisted
            .objectives
            .get(&oid)
            .ok_or_else(|| anyhow!("no such objective {:?}", oid))?;
        if !free {
            match materiel_cost {
                Some(cost) => {
                    let have = obj
                        .warehouse
                        .equipment
                        .get(&dcso3::String::from(MATERIEL_ITEM))
                        .map(|inv| inv.stored)
                        .unwrap_or(0);
                    if have < cost {
                        // Info, not debug: "my base won't repair" is the single
                        // most likely support question once repairs are paid for
                        // in materiel, and the answer has to be in the log.
                        info!(
                            "[MATERIEL] {} cannot repair: {have} on hand, {cost} needed per group -- \
                             waiting on resupply",
                            obj.name
                        );
                        return Ok(false);
                    }
                }
                None => {
                    if obj.supply < repair_supply_cost {
                        return Ok(false);
                    }
                }
            }
        }
        if let Some(groups) = obj.groups.get(&obj.owner) {
            let mut damaged_by_class: FxHashMap<ObjGroupClass, Vec<(GroupId, usize)>> =
                groups.into_iter().try_fold(
                    FxHashMap::default(),
                    |mut m, id| -> Result<FxHashMap<ObjGroupClass, Vec<(GroupId, usize)>>> {
                        let group = group!(self, id)?;
                        let mut damaged = 0;
                        for uid in &group.units {
                            damaged += if unit!(self, uid)?.dead { 1 } else { 0 };
                        }
                        if damaged > 0 {
                            m.entry(group.class).or_default().push((*id, damaged));
                            Ok(m)
                        } else {
                            Ok(m)
                        }
                    },
                )?;
            // Repair priority, lowest first. This is an exhaustive match
            // rather than a literal list of classes on purpose: `Naval` was
            // missing from the list this replaces, and a class that is absent
            // here can never be repaired even though `compute_objective_status`
            // still counts its dead units against objective health. The base
            // then reads damaged forever, `-admin repair` answers "no damaged
            // groups to repair", and once health hits 0
            // `neutralize_depleted_objective` drops it to Neutral. Adding a
            // variant to ObjGroupClass now fails to compile until it is given
            // a place in the order.
            let priority = |c: &ObjGroupClass| -> u8 {
                match c {
                    ObjGroupClass::Logi => 0,
                    ObjGroupClass::Services => 1,
                    ObjGroupClass::Infantry => 2,
                    ObjGroupClass::Sr => 3,
                    ObjGroupClass::Aaa => 4,
                    ObjGroupClass::Mr => 5,
                    ObjGroupClass::Lr => 6,
                    ObjGroupClass::Armor => 7,
                    ObjGroupClass::Naval => 8,
                    ObjGroupClass::Other => 9,
                }
            };
            let mut classes: SmallVec<[ObjGroupClass; 10]> =
                damaged_by_class.keys().copied().collect();
            classes.sort_by_key(priority);
            for class in classes {
                if let Some(groups) = damaged_by_class.get_mut(&class) {
                    groups.sort_by_key(|(_, d)| *d); // pick the most damaged group
                    if let Some((gid, _)) = groups.pop() {
                        let group = group!(self, gid)?;
                        for uid in &group.units {
                            unit_mut!(self, uid)?.dead = false;
                        }
                        let spawned = obj.spawned;
                        if spawned || class == ObjGroupClass::Services {
                            self.ephemeral.push_spawn(gid)
                        }
                        let owner = obj.owner;
                        match materiel_cost.filter(|_| !free) {
                            Some(cost) => {
                                if let Some(obj) =
                                    self.persisted.objectives.get_mut_cow(&oid)
                                {
                                    let name = obj.name.clone();
                                    if let Some(inv) = obj
                                        .warehouse
                                        .equipment
                                        .get_mut_cow(&dcso3::String::from(MATERIEL_ITEM))
                                    {
                                        *inv -= cost;
                                        let left = inv.stored;
                                        info!(
                                            "[MATERIEL] {name} repaired a {class:?} group for {cost} -- {left} left"
                                        );
                                    }
                                }
                            }
                            None => {
                                if let Some(production) = self
                                    .ephemeral
                                    .production_by_side
                                    .get(&owner)
                                    .cloned()
                                    .filter(|_| !free)
                                {
                                    let percent = repair_supply_cost as f32 / 100.;
                                    if let Some(obj) =
                                        self.persisted.objectives.get_mut_cow(&oid)
                                    {
                                        for name in production.equipment.keys() {
                                            if let Some(inv) =
                                                obj.warehouse.equipment.get_mut_cow(name)
                                            {
                                                inv.reduce(percent);
                                            }
                                        }
                                        for liq in production.liquids.keys() {
                                            if let Some(inv) =
                                                obj.warehouse.liquids.get_mut_cow(liq)
                                            {
                                                inv.reduce(percent);
                                            }
                                        }
                                    }
                                }
                            }
                        }
                        // No supply/fuel percentage sweep here. It walks every
                        // objective's whole warehouse (~84k item-slots on the
                        // live campaign), and doing it once per repaired group
                        // made a repair pass cost that many times over. A paid
                        // repair is swept once for the whole pass by
                        // `maybe_do_repairs`; a free (admin) one draws nothing,
                        // so there is nothing to sweep.
                        self.update_objective_status(&oid, now)?;
                        self.ephemeral.dirty();
                        return Ok(true);
                    }
                }
            }
        }
        Ok(false)
    }

    /// Draw supply from the objectives that unpacked crates were spawned at --
    /// one share per crate consumed. `origins` is (origin_oid, crates_from_it).
    /// The draw is multiplicative on the warehouse stock (same mechanism as
    /// `repair_objective`), so it tapers with each deploy and never fully
    /// empties a base; several supplying bases each pay only for their crates.
    pub(crate) fn consume_deploy_supply(
        &mut self,
        origins: impl IntoIterator<Item = (ObjectiveId, usize)>,
    ) -> Result<()> {
        // With the materiel commodity enabled, unpacking a crate costs a
        // flat number of materiel units at the base that supplied it, rather
        // than a percentage slice of every item type that base holds.
        if let Some(cost) = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.materiel.as_ref())
            .filter(|m| m.enabled)
            .map(|m| m.deploy_cost)
        {
            if cost == 0 {
                return Ok(());
            }
            for (oid, count) in origins {
                if count == 0 {
                    continue;
                }
                if let Some(obj) = self.persisted.objectives.get_mut_cow(&oid) {
                    let name = obj.name.clone();
                    if let Some(inv) = obj
                        .warehouse
                        .equipment
                        .get_mut_cow(&dcso3::String::from(MATERIEL_ITEM))
                    {
                        let spend = cost.saturating_mul(count as u32);
                        *inv -= spend;
                        info!(
                            "[MATERIEL] {name} paid {spend} for {count} unpacked crate(s) -- {} left",
                            inv.stored
                        );
                    }
                }
            }
            self.update_supply_status()?;
            self.ephemeral.dirty();
            return Ok(());
        }
        let pct = self.ephemeral.cfg.deploy_supply_cost as f32 / 100.;
        if pct <= 0. {
            return Ok(());
        }
        for (oid, count) in origins {
            if count == 0 {
                continue;
            }
            let owner = match self.persisted.objectives.get(&oid) {
                Some(obj) => obj.owner,
                None => continue,
            };
            let production = match self.ephemeral.production_by_side.get(&owner).cloned()
            {
                Some(p) => p,
                None => continue,
            };
            // compounded fraction removed for `count` crates
            let frac = 1. - (1. - pct).powi(count as i32);
            if let Some(obj) = self.persisted.objectives.get_mut_cow(&oid) {
                for name in production.equipment.keys() {
                    if let Some(inv) = obj.warehouse.equipment.get_mut_cow(name) {
                        inv.reduce(frac);
                    }
                }
                for liq in production.liquids.keys() {
                    if let Some(inv) = obj.warehouse.liquids.get_mut_cow(liq) {
                        inv.reduce(frac);
                    }
                }
            }
        }
        self.update_supply_status()?;
        self.ephemeral.dirty();
        Ok(())
    }

    pub fn cull_or_respawn_objectives(
        &mut self,
        lua: MizLua,
        landcache: &mut LandCache,
        now: DateTime<Utc>,
    ) -> Result<(SmallVec<[ObjectiveId; 4]>, SmallVec<[ObjectiveId; 4]>)> {
        let land = Land::singleton(lua)?;
        let players = self
            .ephemeral
            .players_by_slot
            .values()
            .filter_map(|ucid| {
                // `get`, not indexing: a slot entry that outlives its player
                // record must not panic the whole cull pass.
                let player = self.persisted.players.get(ucid)?;
                let side = player.side;
                player.current_slot.as_ref().and_then(|(_, inst)| inst.as_ref()).map(
                    |inst| {
                        (side, inst.position.p, inst.velocity, inst.typ.clone(), *ucid)
                    },
                )
            })
            .collect::<SmallVec<[_; 64]>>();
        let cfg = Arc::clone(&self.ephemeral.cfg);
        let cull_distance = (cfg.unit_cull_distance as f64).powi(2);
        let ground_cull_distance = (cfg.ground_vehicle_cull_distance as f64).powi(2);
        let lr_cull_distance = (cfg.lr_cull_distance as f64).powi(2);
        let ai_air_wake_distance = cfg.ai_air_wake_distance.map(|d| (d as f64).powi(2));
        let rear_area = cfg.rear_area_distance.map(|d| (d as f64).powi(2));
        // Who holds what, for the rear-area test: owner and position of every
        // objective a side holds.
        let held: SmallVec<[(Side, na::Point2<f64>); 128]> = match rear_area {
            None => SmallVec::new(),
            Some(_) => self
                .persisted
                .objectives
                .into_iter()
                .filter(|(_, o)| o.owner != Side::Neutral)
                .map(|(_, o)| (o.owner, o.zone.pos().into()))
                .collect(),
        };
        let mut is_close_to_enemies: FxHashSet<UnitId> = FxHashSet::default();
        // Soldiers left over from a squad that has lost most of its men: they
        // wake a base but no longer threaten it (`threat_remnant_pct`).
        let remnants = self.threat_remnants();
        let mut check_close_units =
            |units: &Map<UnitId, SpawnedUnit>,
             close_units: &FxHashSet<UnitId>,
             obj: &Objective,
             ai_air_dist: Option<f64>,
             spawn: &mut bool,
             threat: &mut bool,
             why: &mut Option<CompactString>| {
                for uid in close_units {
                    let unit =
                        units.get(uid).ok_or_else(|| anyhow!("unknown unit {uid}"))?;
                    if obj.owner != unit.side {
                        let air = unit.tags.0.contains(UnitTag::Aircraft)
                            || unit.tags.0.contains(UnitTag::Helicopter);
                        let unarmed = unit.tags.0.contains(UnitTag::Unarmed);
                        let cull_dist = match (air, ai_air_dist) {
                            (false, _) => ground_cull_distance,
                            (true, Some(d)) => d,
                            // A quiet rear-area base: AI aircraft don't wake it.
                            (true, None) => continue,
                        };
                        let dist = na::distance_squared(
                            &obj.zone.pos().into(),
                            &unit.pos.into(),
                        );
                        if dist <= cull_dist {
                            *spawn = true;
                            if why.is_none() {
                                *why = Some(format_compact!(
                                    "{:?} {} {uid} at {:.1} km",
                                    unit.side,
                                    unit.typ,
                                    dist.sqrt() / 1000.
                                ));
                            }
                            if unarmed || remnants.contains(uid) {
                            } else if air {
                                // AI aircraft wake a base but don't threaten it:
                                // threatened locks its slots and stops its repairs,
                                // and with AI flights tracked every enemy CAP
                                // orbiting near the front would hold bases there
                                // threatened for good. Players still do both
                                // (`check_close_players`).
                            } else {
                                *threat = true;
                            }
                            is_close_to_enemies.insert(*uid);
                        }
                    }
                }
                Ok::<_, anyhow::Error>(())
            };
        let mut check_close_players =
            |obj: &Objective,
             pos3: Vector3,
             air_cull_dist: f64,
             spawn: &mut bool,
             threat: &mut bool,
             why: &mut Option<CompactString>| {
                for (side, pos, v, typ, ucid) in &players {
                    if obj.owner != *side {
                        let threat_dist =
                            (cfg.threatened_distance
                                .get(typ.as_str())
                                .copied()
                                .unwrap_or(14400) as f64)
                                .powi(2);
                        let ppos = Vector2::new(pos.x, pos.z);
                        let (future_ppos30, future_ppos60) = {
                            let pos30 = pos.0 + (v * 30.);
                            let pos60 = pos.0 + (v * 60.);
                            (
                                Vector2::new(pos30.x, pos30.z),
                                Vector2::new(pos60.x, pos60.z),
                            )
                        };
                        let obj_pos = obj.zone.pos();
                        let dist = na::distance_squared(&obj_pos.into(), &ppos.into());
                        let fdist30 =
                            na::distance_squared(&obj_pos.into(), &future_ppos30.into());
                        let fdist60 =
                            na::distance_squared(&obj_pos.into(), &future_ppos60.into());
                        if dist <= air_cull_dist
                            || fdist30 <= air_cull_dist
                            || fdist60 <= air_cull_dist
                        {
                            *spawn = true;
                            if why.is_none() {
                                *why = Some(format_compact!(
                                    "player {ucid} ({typ}) at {:.1} km",
                                    dist.sqrt() / 1000.
                                ));
                            }
                        }
                        if dist <= threat_dist
                            && landcache.is_visible(&land, dist.sqrt(), pos3, pos.0)?
                        {
                            *threat = true;
                        }
                    }
                }
                Ok::<_, anyhow::Error>(())
            };
        let mut became_threatened: SmallVec<[ObjectiveId; 4]> = smallvec![];
        let mut became_clear: SmallVec<[ObjectiveId; 4]> = smallvec![];
        // Objectives whose spawn state flipped this tick -- their scenery markers
        // need creating/removing to match (culled exactly like their units).
        let mut scenery_dirty: SmallVec<[ObjectiveId; 8]> = smallvec![];
        let cooldown = Duration::seconds(self.ephemeral.cfg.threatened_cooldown as i64);
        const ARTY_WAKE_SECS: i64 = 300; // keep objective alive 5 min after last artillery targeting
        const DEPLOY_WAKE_DIST_SQ: f64 = 10_000.0 * 10_000.0; // 10 km radius for deployed-unit wake
        // Precompute live deployed-unit positions once (deployed + troops + dismounts).
        // This avoids repeating O(groups × units) hashmap lookups for every objective
        // and gives the inner wake check a tight, cache-friendly vec to scan instead.
        let mut deployed_positions: SmallVec<[(Vector2, Side); 64]> = SmallVec::new();
        for gid in self
            .persisted
            .deployed
            .into_iter()
            .chain(&self.persisted.troops)
            .chain(&self.persisted.dismounts)
        {
            let group = match self.persisted.groups.get(gid) {
                Some(g) => g,
                None => continue,
            };
            let side = group.side;
            for uid in &group.units {
                if let Some(unit) = self.persisted.units.get(uid)
                    && !unit.dead
                {
                    deployed_positions.push((unit.pos, side));
                }
            }
        }
        for (oid, obj) in self.persisted.objectives.iter_mut_cow() {
            let mut spawn = false;
            let mut is_threatened = false;
            // What woke it, for the [WAKE] line.
            let mut why: Option<CompactString> = None;
            let pos3 = obj.threat_pos3;
            // Special SAM sites wake from farther away if they contain a
            // long-range component, e.g. an SA-10/S-300 or Patriot battery,
            // so it has its full detection/engagement range against an
            // approaching aircraft instead of only reacting once the
            // aircraft is already within a generic ground-objective wake
            // distance. Per-unit-type distances (special_sam_wake_distance)
            // take priority so e.g. an SA-10 site can wake from farther out
            // than an SA-11 site even though both are LR-tagged; anything
            // not explicitly listed falls back to lr_cull_distance (if
            // LR-tagged) or the generic aircraft cull distance.
            let air_cull_dist = if obj.kind.is_special_sam_site() {
                let mut max_dist = cull_distance;
                for gid in obj.groups.get(&obj.owner).unwrap_or(&Set::new()) {
                    if let Some(group) = self.persisted.groups.get(gid) {
                        for uid in &group.units {
                            if let Some(unit) = self.persisted.units.get(uid) {
                                let unit_dist =
                                    match cfg.special_sam_wake_distance.get(&unit.typ) {
                                        Some(d) => (*d as f64).powi(2),
                                        None if unit.tags.0.contains(UnitTag::LR) => {
                                            lr_cull_distance
                                        }
                                        None => cull_distance,
                                    };
                                if unit_dist > max_dist {
                                    max_dist = unit_dist;
                                }
                            }
                        }
                    }
                }
                max_dist
            } else {
                cull_distance
            };
            // AI aircraft wake ordinary objectives from their own, usually
            // shorter, distance, and not at all in a quiet rear area. Special
            // SAM sites keep their full reach so they are up to engage an
            // incoming AI strike.
            let obj_pt: na::Point2<f64> = obj.zone.pos().into();
            let ai_air_dist = if obj.kind.is_special_sam_site() {
                Some(air_cull_dist)
            } else if rear_area
                .is_some_and(|reach| in_rear_area(&held, obj.owner, obj_pt, reach))
            {
                None
            } else {
                Some(ai_air_wake_distance.unwrap_or(air_cull_dist))
            };
            if let Err(e) = check_close_players(
                obj,
                pos3,
                air_cull_dist,
                &mut spawn,
                &mut is_threatened,
                &mut why,
            ) {
                error!("failed to check for close players {} {e}", obj.id)
            }
            if let Err(e) = check_close_units(
                &self.persisted.units,
                &self.ephemeral.units_potentially_close_to_enemies,
                obj,
                ai_air_dist,
                &mut spawn,
                &mut is_threatened,
                &mut why,
            ) {
                error!("failed to check close units {} {e}", obj.id)
            }
            // If enemy artillery has recently targeted this objective, force it to
            // spawn (or stay spawned) so units are present to absorb the incoming fire.
            if let Some(t) = self.ephemeral.artillery_targeted.get(oid)
                && now - *t <= Duration::seconds(ARTY_WAKE_SECS)
            {
                spawn = true;
                why.get_or_insert_with(|| {
                    CompactString::from("enemy artillery targeting it")
                });
            }
            // Its own units have a job to do (a coastal battery and a ship).
            if self.ephemeral.on_alert.get(oid).is_some_and(|until| now < *until) {
                spawn = true;
                why.get_or_insert_with(|| CompactString::from("called into action"));
            }
            // If any enemy-side player-deployed unit (troop, vehicle, or dismount) is
            // within 10 km of this objective, keep it spawned.  Unlike the main
            // check_close_units path, this covers deployed units that have been
            // stationary long enough to age out of units_potentially_close_to_enemies.
            // Uses precomputed deployed_positions to avoid O(groups × units) hashmap
            // lookups per objective — now just a linear scan over a flat vec.
            if !spawn {
                let obj_pos: na::Point2<f64> = obj.zone.pos().into();
                for (pos, side) in &deployed_positions {
                    if *side != obj.owner {
                        let d = na::distance_squared(&obj_pos, &(*pos).into());
                        if d <= DEPLOY_WAKE_DIST_SQ {
                            spawn = true;
                            why = Some(format_compact!(
                                "{side:?} player-deployed unit at {:.1} km",
                                d.sqrt() / 1000.
                            ));
                            break;
                        }
                    }
                }
            }
            if spawn {
                obj.last_activate = now;
            }
            if is_threatened {
                if !obj.threatened {
                    became_threatened.push(*oid);
                    self.ephemeral.threat_spawn_check.insert(*oid, now);
                }
                obj.threatened = true;
                obj.last_threatened_ts = now;
                self.ephemeral.dirty = true;
            } else {
                if now - obj.last_threatened_ts >= cooldown {
                    if obj.threatened {
                        became_clear.push(*oid);
                    }
                    obj.threatened = false;
                    self.ephemeral.dirty = true;
                }
            }
            if !obj.spawned && spawn && obj.capture_hold.is_empty() {
                obj.spawned = true;
                scenery_dirty.push(*oid);
                let queued = obj
                    .groups
                    .get(&obj.owner)
                    .unwrap_or(&Set::new())
                    .into_iter()
                    .filter(|gid| {
                        self.persisted.groups.get(gid).is_some_and(|g| {
                            !obj.kind.is_farp() && !g.class.is_services()
                        })
                    })
                    .count();
                info!(
                    "[WAKE] {} ({:?}) woke, {queued} template group(s) queued -- {}",
                    obj.name,
                    obj.owner,
                    why.as_deref().unwrap_or("?")
                );
                let is_mobile = obj.kind.is_carrier_group();
                for gid in obj.groups.get(&obj.owner).unwrap_or(&Set::new()) {
                    let group = group!(self, gid)?;
                    let farp = obj.kind.is_farp();
                    if !farp && !group.class.is_services() {
                        // Don't reset positions for mobile objectives like carrier groups -
                        // their units naturally move outside the original zone
                        if !is_mobile {
                            for uid in &group.units {
                                let unit = unit_mut!(self, uid)?;
                                if !obj.zone.contains(unit.pos) {
                                    unit.pos = unit.spawn_pos;
                                    unit.position = unit.spawn_position;
                                }
                            }
                        }
                        self.ephemeral.push_spawn(*gid);
                    }
                }
            } else if obj.spawned
                && !spawn
                && !obj.threatened
                && now - obj.last_activate >= Duration::seconds(cfg.cull_after as i64)
            {
                // Don't cull carrier groups — they are always present
                if obj.kind.is_carrier_group() {
                    continue;
                }
                info!(
                    "[CULL] {} ({:?}) culled, nothing near it for {}s",
                    obj.name,
                    obj.owner,
                    (now - obj.last_activate).num_seconds()
                );
                obj.spawned = false;
                scenery_dirty.push(*oid);
                for gid in obj.groups.get(&obj.owner).unwrap_or(&Set::new()) {
                    let group = group!(self, gid)?;
                    let farp = obj.kind.is_farp();
                    let services = group.class.is_services();
                    if !farp && !services && group_health!(self, gid)?.0 > 0 {
                        match group.kind {
                            Some(_) => {
                                if let Some(oid) =
                                    self.ephemeral.object_id_by_gid.get(gid)
                                {
                                    self.ephemeral
                                        .push_despawn(*gid, Despawn::Group(oid.clone()))
                                }
                            }
                            None => {
                                for uid in &group.units {
                                    let unit = unit!(self, uid)?;
                                    self.ephemeral.push_despawn(
                                        *gid,
                                        Despawn::Static(unit.name.clone()),
                                    )
                                }
                            }
                        }
                    }
                }
            } else if spawn != obj.enabled {
                // Don't toggle AI for carrier groups - they need to keep navigating
                // even when no players are nearby
                if obj.kind.is_carrier_group() {
                    obj.enabled = spawn;
                    continue;
                }
                obj.enabled = spawn;
                for gid in obj.groups.get(&obj.owner).unwrap_or(&Set::new()) {
                    let group = group!(self, gid)?;
                    if group.kind.is_none() {
                        // Static groups have no AI controller to toggle
                        continue;
                    }
                    if let Some(oid) = self.ephemeral.object_id_by_gid.get(gid) {
                        // Convert Object oid to Group by getting the Object, converting to Unit, then getting Group
                        let group = match dcso3::object::Object::get_instance(lua, oid) {
                            Ok(obj) => match obj.as_unit() {
                                Ok(unit) => match unit.get_group() {
                                    Ok(group) => group,
                                    Err(e) => {
                                        warn!(
                                            "could not get group from unit {gid} {e:?}"
                                        );
                                        continue;
                                    }
                                },
                                Err(e) => {
                                    // Expected for groups whose DCS object turns out to be a
                                    // static (e.g. cargo crates) despite group.kind being set --
                                    // already handled by skipping via `continue`, so this isn't
                                    // something that needs WARN-level attention.
                                    debug!("object is not a unit {gid} {e:?}");
                                    continue;
                                }
                            },
                            Err(e) => {
                                // The DCS group is gone (every unit dead) but
                                // the handle was never dropped: nothing to
                                // toggle. This warned every time the base woke
                                // or slept.
                                debug!("could not get object {gid} {e:?}");
                                continue;
                            }
                        };
                        group
                            .get_controller()
                            .context("get controller")?
                            .set_on_off(spawn)
                            .context("enable/disable ai")?
                    }
                }
            }
        }
        self.ephemeral
            .units_potentially_close_to_enemies
            .retain(|uid| is_close_to_enemies.contains(uid));
        // Expire stale artillery-targeting entries so the map doesn't grow unbounded.
        self.ephemeral
            .artillery_targeted
            .retain(|_, t| now - *t <= Duration::seconds(ARTY_WAKE_SECS));
        self.ephemeral.on_alert.retain(|_, until| now < *until);
        for oid in scenery_dirty {
            self.sync_scenery_markers(oid);
        }
        self.check_threatened_garrisons(now);
        Ok((became_threatened, became_clear))
    }

    /// Living infantry whose squad is down to `threat_remnant_pct` or less of
    /// its original strength, among the units the threat check reads. They
    /// still wake an objective, but don't hold it threatened: one or two
    /// soldiers stuck in trees, underground or inside a container would
    /// otherwise freeze its repairs for as long as they live.
    pub(crate) fn threat_remnants(&self) -> FxHashSet<UnitId> {
        let pct = self.ephemeral.cfg.threat_remnant_pct;
        let mut out = FxHashSet::default();
        if pct == 0 {
            return out;
        }
        // squad -> remnant?, so a squad is counted once however many of its
        // soldiers are close to a base
        let mut squads: FxHashMap<GroupId, bool> = FxHashMap::default();
        for uid in &self.ephemeral.units_potentially_close_to_enemies {
            let Some(unit) = self.persisted.units.get(uid) else { continue };
            if unit.dead || !unit.tags.0.contains(UnitTag::Infantry) {
                continue;
            }
            let remnant = *squads.entry(unit.group).or_insert_with(|| {
                self.persisted.groups.get(&unit.group).is_some_and(|g| {
                    let alive = g
                        .units
                        .into_iter()
                        .filter(|u| self.persisted.units.get(u).is_some_and(|u| !u.dead))
                        .count();
                    squad_is_remnant(alive, g.units.len(), pct)
                })
            });
            if remnant {
                out.insert(*uid);
            }
        }
        out
    }

    /// A threatened base fights with its own garrison, so that garrison has
    /// to be in the world. Players kept finding bases under threat with
    /// none of their template units there, and nothing in the log said why.
    /// A minute after a base becomes threatened, every garrison group with
    /// living units of which DCS has none (and none queued) is reported with
    /// the base's state -- that line is the evidence for whatever left it
    /// empty -- and spawned. A base in its capture hold keeps its garrison
    /// down on purpose (see `check_capture_hold`), so it is only reported.
    /// Flash the F10 icon of every base under attack or being captured.
    pub fn flash_contested_objectives(&mut self, now: DateTime<Utc>) {
        self.ephemeral.flash_objective_markup(&self.persisted, now);
    }

    fn check_threatened_garrisons(&mut self, now: DateTime<Utc>) {
        const AFTER_SECS: i64 = 60;
        let due: SmallVec<[ObjectiveId; 8]> = self
            .ephemeral
            .threat_spawn_check
            .iter()
            .filter(|(_, t)| now - **t >= Duration::seconds(AFTER_SECS))
            .map(|(oid, _)| *oid)
            .collect();
        if due.is_empty() {
            return;
        }
        let pending = self.ephemeral.spawn_pending_gids();
        for oid in due {
            self.ephemeral.threat_spawn_check.remove(&oid);
            let Some(obj) = self.persisted.objectives.get(&oid) else { continue };
            if !obj.threatened || obj.kind.is_carrier_group() || obj.kind.is_farp() {
                continue;
            }
            let mut missing: SmallVec<[GroupId; 8]> = smallvec![];
            let mut live = 0;
            for gid in obj.groups.get(&obj.owner).unwrap_or(&Set::new()) {
                let Some(group) = self.persisted.groups.get(gid) else { continue };
                if group.class.is_services() || group.kind.is_none() {
                    continue;
                }
                let alive: SmallVec<[UnitId; 16]> = group
                    .units
                    .into_iter()
                    .filter(|uid| self.persisted.units.get(*uid).is_some_and(|u| !u.dead))
                    .copied()
                    .collect();
                if alive.is_empty() {
                    continue;
                }
                live += 1;
                let in_dcs = alive
                    .iter()
                    .any(|uid| self.ephemeral.object_id_by_uid.contains_key(uid));
                if !in_dcs && !pending.contains(gid) {
                    missing.push(*gid);
                }
            }
            if missing.is_empty() {
                continue;
            }
            let names: Vec<std::string::String> = missing
                .iter()
                .filter_map(|g| self.persisted.groups.get(g).map(|g| g.name.to_string()))
                .collect();
            let (name, spawned, enabled, hold) = (
                obj.name.clone(),
                obj.spawned,
                obj.enabled,
                !obj.capture_hold.is_empty(),
            );
            if hold {
                info!(
                    "[THREAT] {name} is threatened with {} of its {live} live garrison group(s) not in \
                     DCS, but it is in its capture hold, which keeps them down: {names:?}",
                    missing.len()
                );
                continue;
            }
            warn!(
                "[THREAT] {name} has been threatened for {AFTER_SECS}s but {} of its {live} live garrison \
                 group(s) are not in DCS (spawned={spawned}, enabled={enabled}) -- spawning them: {names:?}",
                missing.len()
            );
            if let Some(obj) = self.persisted.objectives.get_mut_cow(&oid) {
                // Awake now, so the cull takes them down again once it's quiet.
                obj.spawned = true;
                obj.last_activate = now;
            }
            for gid in missing {
                self.ephemeral.push_spawn(gid);
            }
            self.ephemeral.dirty();
        }
    }

    /// On an ownership change, sweep out everything the *previous* occupant (or
    /// a lingering Neutral state) still had at this objective: mark the units
    /// dead and despawn the DCS object. This covers combat groups (stray
    /// ex-owner armour / infantry / SAM that the new garrison would just ignore)
    /// *and* statics -- the logi command center / warehouse buildings -- which
    /// otherwise stay on the exact footprints where the new owner's equivalents
    /// spawn, stacking two buildings in one spot. The persisted (dead) group is
    /// kept so a later re-capture by that side can revive it, matching the way
    /// the .miz pre-places both sides' infrastructure. `repair_one_logi_step` /
    /// `repair_services` then bring the *new* owner's logi/services back.
    pub fn overrun_previous_occupants(
        &mut self,
        oid: ObjectiveId,
        new_owner: Side,
    ) -> Result<()> {
        let stale_gids: SmallVec<[GroupId; 16]> = {
            let obj = objective!(self, &oid)?;
            [Side::Blue, Side::Red, Side::Neutral]
                .into_iter()
                .filter(|s| *s != new_owner)
                .flat_map(|s| {
                    obj.groups
                        .get(&s)
                        .into_iter()
                        .flat_map(|set| set.into_iter().copied())
                })
                .collect()
        };
        for gid in stale_gids {
            let group_kind = match group!(self, &gid) {
                Ok(g) => g.kind,
                Err(_) => continue,
            };
            if let Some((id, _)) = self.ephemeral.group_marks.remove(&gid) {
                self.ephemeral.msgs.delete_mark(id)
            }
            let uids: SmallVec<[UnitId; 32]> =
                group!(self, &gid)?.units.into_iter().copied().collect();
            for uid in &uids {
                unit_mut!(self, uid)?.dead = true;
            }
            match group_kind {
                Some(_) => {
                    if let Some(dcs_oid) =
                        self.ephemeral.object_id_by_gid.get(&gid).cloned()
                    {
                        self.ephemeral.push_despawn(gid, Despawn::Group(dcs_oid));
                    }
                }
                None => {
                    // Static group: despawn by object id when we have it,
                    // otherwise per-unit by name (same handling as culling).
                    if let Some(dcs_oid) =
                        self.ephemeral.object_id_by_gid.get(&gid).cloned()
                    {
                        self.ephemeral.push_despawn(gid, Despawn::StaticObject(dcs_oid));
                    } else {
                        for uid in &uids {
                            let name = unit!(self, uid)?.name.clone();
                            self.ephemeral.push_despawn(gid, Despawn::Static(name));
                        }
                    }
                }
            }
        }
        Ok(())
    }

    pub fn repair_services(
        &mut self,
        side: Side,
        now: DateTime<Utc>,
        oid: ObjectiveId,
    ) -> Result<()> {
        let obj = objective_mut!(self, oid)?;
        // despawn the previous services
        for side in [Side::Neutral, side.opposite()] {
            if let Some(groups) = obj.groups.get(&side) {
                for gid in groups {
                    if let Some(group) = self.persisted.groups.get(gid)
                        && group.class.is_services()
                        && let Some(oid) = self.ephemeral.object_id_by_gid.get(gid)
                    {
                        self.ephemeral.push_despawn(*gid, Despawn::Group(oid.clone()))
                    }
                }
            }
        }
        // A base with no groups for the new owner (no templates for that
        // side in the .miz) has no services to revive. That's normal, not an
        // error: it used to log "no such side group" on every such capture.
        let Some(groups) = obj.groups.get(&side) else {
            return self.update_objective_status(&oid, now);
        };
        for gid in groups {
            let group = group_mut!(self, gid)?;
            if group.class.is_services() {
                for uid in &group.units {
                    unit_mut!(self, uid)?.dead = false;
                }
                self.ephemeral
                    .delayspawnq
                    .entry(now + Duration::minutes(3))
                    .or_default()
                    .push(*gid);
            }
        }
        self.update_objective_status(&oid, now)
    }

    pub fn repair_one_logi_step(
        &mut self,
        side: Side,
        now: DateTime<Utc>,
        oid: ObjectiveId,
    ) -> Result<()> {
        // logi_from_scenery: no logi groups to revive -- a repair step
        // un-counts destroyed buildings instead (the DCS rubble stays, the
        // objective's logi rating recovers). Same "half the remainder + 1"
        // pace as the unit revive below.
        if self.ephemeral.cfg.logi_from_scenery.is_some() {
            if let Some(d) = self.ephemeral.scenery_destroyed_by_objective.get_mut(&oid) {
                let step = 1 + (*d >> 1);
                *d = d.saturating_sub(step);
                let remaining = *d;
                if remaining == 0 {
                    self.ephemeral.scenery_destroyed_by_objective.remove(&oid);
                    self.persisted.scenery_destroyed.remove_cow(&oid);
                } else {
                    self.persisted.scenery_destroyed.insert_cow(oid, remaining);
                }
                self.ephemeral.dirty();
            }
            return self.update_objective_status(&oid, now);
        }
        let obj = objective_mut!(self, oid)?;
        let mut total_logi = 0;
        let mut logi_groups = 0;
        for gid in maybe!(&obj.groups, &side, "side group")? {
            let group = group!(self, gid)?;
            if group.class.is_logi() {
                logi_groups += 1;
                total_logi = max(total_logi, group.units.len());
            }
        }
        let mut to_repair = 1 + (total_logi >> 1);
        let requested = to_repair;
        for gid in maybe!(&obj.groups, &side, "side group")? {
            let group = group_mut!(self, gid)?;
            if group.class.is_logi() {
                for uid in &group.units {
                    let unit = unit_mut!(self, uid)?;
                    if unit.dead && to_repair > 0 {
                        to_repair -= 1;
                        unit.dead = false;
                    }
                }
                if obj.spawned {
                    self.ephemeral.push_spawn(*gid);
                }
            }
        }
        info!(
            "repair_one_logi_step {oid} side {side:?}: {logi_groups} logi group(s), total_logi={total_logi}, revived {}/{requested}",
            requested - to_repair
        );
        self.update_objective_status(&oid, now)
    }

    pub fn maybe_do_repairs(&mut self, now: DateTime<Utc>) -> Result<()> {
        let mut to_repair: Vec<ObjectiveId> = vec![];
        let mut to_neutralize: Vec<ObjectiveId> = vec![];
        for (oid, obj) in &self.persisted.objectives {
            // A base bombed flat -- garrison ground down to nothing -- falls out
            // of its owner's hands entirely: it goes Neutral and has to be
            // retaken with troops, it does NOT quietly heal itself back to life.
            // Carriers, command centers, and special SAM sites have no garrison
            // model and are handled elsewhere.
            if obj.health == 0
                && obj.owner != Side::Neutral
                && obj.spawned
                && obj.capture_hold.is_empty()
                && !matches!(
                    obj.kind,
                    ObjectiveKind::CarrierGroup { .. }
                        | ObjectiveKind::CommandCenter
                        | ObjectiveKind::SpecialSamSite
                )
            {
                to_neutralize.push(*oid);
                continue;
            }
            // A base under active assault (enemy nearby, or troops already
            // running the capture timer) can't rebuild itself. A capturable
            // but un-pressured base still repairs -- it just burns supply to
            // do it (see repair_objective), so an attacker who leaves gives
            // it the chance to recover from its own stockpile. A Neutral base
            // has no owner-side groups to rebuild -- it's retaken, not healed.
            if obj.owner == Side::Neutral
                || obj.threatened
                || self.ephemeral.capture_progress.contains_key(oid)
            {
                continue;
            }
            // Special SAM sites have no logistics units, so the logi-scaled
            // clock would divide by zero (logi == 0) and never fire; they
            // rebuild on special_sam_repair_time instead (see repair_pulse_secs,
            // which also applies the undefended-side speed-up).
            let speed = super::balance::repair_speed_mult(
                &self.ephemeral,
                &self.persisted,
                obj.owner,
            );
            let repair_time =
                super::balance::repair_pulse_secs(&self.ephemeral.cfg, obj, speed);
            if repair_time.is_finite() && repair_time < i64::MAX as f64 {
                let repair_time = Duration::seconds(repair_time as i64);
                if obj.health < 100 && (now - obj.repair_clock_start()) >= repair_time {
                    to_repair.push(*oid);
                }
            }
        }
        for oid in to_neutralize {
            if let Err(e) = self.neutralize_depleted_objective(oid, now) {
                error!("neutralize {oid} failed: {e:?}");
            }
        }
        let mut repaired_any = false;
        for oid in to_repair {
            // One bad objective (e.g. a stale group id) must not abort the whole
            // repair pass -- that would freeze auto-repair for every other base.
            match self.repair_objective(oid, now) {
                Ok(repaired) => repaired_any |= repaired,
                Err(e) => error!("repair {oid} failed: {e:?}"),
            }
        }
        // One supply/fuel sweep for the whole pass rather than one per
        // repaired group -- see repair_objective_inner.
        if repaired_any {
            self.update_supply_status()
                .context("updating supply status after repairs")?;
        }
        // Rides the slow repair tick; see expire_dismounts.
        self.expire_dismounts(now);
        Ok(())
    }

    /// A base whose garrison has been wiped out (health 0) falls to Neutral:
    /// spawns lock (see `SlotAuth`), it stops self-repairing (no owner-side
    /// groups left to rebuild), and it has to be retaken with capture-capable
    /// troops staged from another friendly objective. Mirrors the "assault
    /// force wiped out" transition in `check_capture_hold`.
    fn neutralize_depleted_objective(
        &mut self,
        oid: ObjectiveId,
        now: DateTime<Utc>,
    ) -> Result<()> {
        let name = {
            let obj = objective_mut!(self, oid)?;
            if obj.owner == Side::Neutral {
                return Ok(());
            }
            obj.owner = Side::Neutral;
            obj.spawned = false;
            obj.last_activate = now;
            obj.last_change_ts = now;
            obj.threatened = false;
            obj.clear_capture_hold();
            obj.name.clone()
        };
        self.settle_captured_fund(oid);
        info!(
            "[CAPTURE] {name} neutralised: garrison health reached 0, ownership dropped to Neutral \
             (spawns locked, self-repair off, must be retaken with troops)"
        );
        self.ephemeral.msgs().panel_to_all(
            15,
            true,
            format_compact!(
                "{name}: the garrison has been wiped out -- the base is now Neutral and must be retaken with troops"
            ),
        );
        self.finish_neutralisation(oid, now)
    }

    /// Everything a base that just dropped to Neutral needs besides the owner
    /// flip itself. Shared by `neutralize_depleted_objective` and the
    /// assault-force-wiped-out path in `check_capture_hold`.
    ///
    /// The DCS airfield is handed to Neutral as well: left alone it stayed on
    /// the old owner's coalition -- their ATC, their parking, their slots --
    /// until the next restart re-synced it from the campaign state. And the
    /// last occupant's leftovers (the services / logi groups, and during a
    /// hold the revived garrison) are swept out the same way a capture sweeps
    /// out the previous owner, so a Neutral base really is empty.
    fn finish_neutralisation(
        &mut self,
        oid: ObjectiveId,
        now: DateTime<Utc>,
    ) -> Result<()> {
        self.ephemeral.capture_progress.remove(&oid);
        self.ephemeral.last_owner_change.insert(oid, now);
        if let Err(e) = self.overrun_previous_occupants(oid, Side::Neutral) {
            error!("could not clear the last occupants out of neutralised {oid}: {e:?}");
        }
        // Special SAM sites never hand an airfield over on capture either: a
        // zone overlap can leave their `airbase_by_oid` entry pointing at a
        // neighbouring field (see Ephemeral::resolve_airbase).
        if !objective!(self, oid)?.kind.is_special_sam_site() {
            self.ephemeral.queue_airbase_coalition(oid, Side::Neutral);
        }
        // Re-read health now that the sweep is done: a base that fell while its
        // revived garrison was still on the books would otherwise keep that
        // garrison's health, which reads as not `captureable()`.
        self.update_objective_status(&oid, now)?;
        // A FARP with no logi left is deleted outright by the status update.
        let Some(obj) = self.persisted.objectives.get(&oid) else {
            return Ok(());
        };
        self.ephemeral.create_objective_markup(&self.persisted, obj);
        self.ephemeral.dirty();
        self.sync_scenery_markers(oid);
        Ok(())
    }

    pub fn capturable_objectives(&self) -> SmallVec<[ObjectiveId; 1]> {
        let mut cap = smallvec![];
        for (oid, obj) in &self.persisted.objectives {
            // A base in its post-capture hold reads as `captureable()` but the
            // "land troops now" advice is wrong -- the enemy has to break the
            // assault force first. Don't advertise it.
            if obj.in_capture_hold() {
                continue;
            }
            if obj.captureable() || obj.kind.is_special_sam_site() {
                cap.push(*oid)
            }
        }
        cap
    }

    pub fn check_victory(&mut self, now: DateTime<Utc>) -> Option<Side> {
        // If victory was already declared (e.g. by last stand expiry), honour it.
        // Use auto_reset delay if configured, otherwise trigger immediately.
        if let Some((vts, side)) = self.ephemeral.victory {
            let delay = self
                .ephemeral
                .cfg
                .auto_reset
                .map(|vc| vc.delay as i64)
                .unwrap_or(0)
                .max(MIN_VICTORY_NOTICE_SECS);
            let delay = Duration::seconds(delay);
            let elapsed = now - vts;
            if elapsed >= delay {
                return Some(side);
            } else {
                // This runs every tick. Announce on the countdown's threshold
                // crossings only, not as a fresh panel every single tick.
                let remaining = (delay - elapsed).num_seconds();
                let prev = self.ephemeral.victory_countdown_last.replace(remaining);
                if countdown_announce_due(prev, remaining) {
                    let msg = format_compact!(
                        "{} The server will reset in {}",
                        round_over_text(side),
                        fmt_countdown(remaining)
                    );
                    // The first one goes to chat as well, where it stays after
                    // the panel has gone, and stays up longer.
                    if prev.is_none() {
                        self.ephemeral.msgs().send(MsgTyp::Chat(None), msg.clone());
                        self.ephemeral.msgs().panel_to_all(30, true, msg);
                    } else {
                        self.ephemeral.msgs().panel_to_all(10, true, msg);
                    }
                }
                return None;
            }
        }
        // A round that has run `max_round_days` ends in a draw (`Neutral`).
        // Real-world days, so the wall clock and not campaign time (see
        // `crate::clock`): a round started on a Monday ends on schedule however
        // long the server stood paused.
        let wall = Utc::now();
        let started = match self.persisted.round_started {
            Some(t) => t,
            None => {
                self.persisted.round_started = Some(wall);
                self.ephemeral.dirty();
                wall
            }
        };
        if let Some(days) = self.ephemeral.cfg.max_round_days.filter(|d| *d > 0)
            && wall - started >= Duration::days(days as i64)
        {
            info!("round has run {days} day(s): ending it in a draw");
            self.ephemeral.victory = Some((now, Side::Neutral));
            self.ephemeral.victory_countdown_last = None;
            return None;
        }
        // War will (`Cfg::war_will`): a side below the threshold for
        // `hold_hours` asks for terms, and the other side wins.
        if let Some(side) = self.will_terms(now) {
            self.ephemeral.victory = Some((now, side));
            self.ephemeral.victory_countdown_last = None;
            return None;
        }
        // A story event (`Cfg::story`) ended the war.
        if let Some(side) = self.story_ending() {
            info!("story: an event ended the round, winner {side:?}");
            self.ephemeral.victory = Some((now, side));
            self.ephemeral.victory_countdown_last = None;
            return None;
        }
        // Check MapOwned condition if auto_reset is configured.
        if let Some(vc) = self.ephemeral.cfg.auto_reset {
            let VictoryCondition::MapOwned { fraction } = vc.condition;
            let (blue, red, total) = self.persisted.objectives.into_iter().fold(
                (0usize, 0usize, 0usize),
                |(blue, red, total), (_, obj)| match obj.owner {
                    Side::Blue => (blue + 1, red, total + 1),
                    Side::Red => (blue, red + 1, total + 1),
                    Side::Neutral => (blue, red, total + 1),
                },
            );
            if let Some(side) = map_owned_winner(blue, red, total, fraction) {
                self.ephemeral.victory = Some((now, side));
                self.ephemeral.victory_countdown_last = None;
            }
        }
        None
    }

    /// Returns true if `kind` qualifies as a primary objective for mercy timer purposes.
    fn is_primary_objective(kind: &ObjectiveKind) -> bool {
        matches!(
            kind,
            ObjectiveKind::Airbase
                | ObjectiveKind::NavalBase
                | ObjectiveKind::Farp { .. }
        )
    }

    /// Check last stand timer: if a side is at or below `trigger_count` primary objectives,
    /// arm the timer. If armed and countdown elapsed, trigger a victory for the other side.
    /// Returns the losing side if the campaign should end now.
    pub fn check_last_stand(&mut self, now: DateTime<Utc>) -> Option<Side> {
        let cfg = self.ephemeral.cfg.last_stand.clone()?;
        // If already armed, check for expiry or send countdown message.
        if let Some((arm_time, losing_side)) = self.ephemeral.last_stand_state {
            let elapsed = now - arm_time;
            let countdown = Duration::seconds(cfg.countdown_secs as i64);
            let remaining = countdown - elapsed;
            if remaining <= Duration::zero() {
                self.ephemeral.last_stand_state = None;
                self.ephemeral.last_stand_countdown_last = None;
                self.ephemeral.dirty();
                return Some(losing_side);
            }
            // Re-check first: if the losing side has recovered objectives,
            // disarm the timer rather than announcing a countdown that is
            // already over.
            let losing_primary = self
                .persisted
                .objectives
                .into_iter()
                .filter(|(_, o)| {
                    o.owner == losing_side && Self::is_primary_objective(&o.kind)
                })
                .count();
            if losing_primary > cfg.trigger_count {
                self.ephemeral.last_stand_state = None;
                self.ephemeral.last_stand_countdown_last = None;
                self.ephemeral.dirty();
                self.ephemeral.msgs().panel_to_all(
                    10,
                    false,
                    format_compact!(
                        "{losing_side:?} has recaptured objectives. Last stand cancelled."
                    ),
                );
                return None;
            }
            // Announce on threshold crossings (each hour, then 30/15/10/5/2/1
            // minutes, ...) rather than a fresh screen-clearing panel on every
            // slow tick for the whole hour-long countdown.
            let remaining_secs = remaining.num_seconds();
            let prev = self.ephemeral.last_stand_countdown_last.replace(remaining_secs);
            if countdown_announce_due(prev, remaining_secs) {
                let winning_side = losing_side.opposite();
                self.ephemeral.msgs().panel_to_all(
                    10,
                    true,
                    format_compact!(
                        "{losing_side:?} is making their last stand! \
                         {winning_side:?} wins in {} unless {losing_side:?} recaptures.",
                        fmt_countdown(remaining_secs)
                    ),
                );
            }
            return None;
        }
        // Not armed — check if any side should trigger it.
        for side in [Side::Blue, Side::Red] {
            let primary_count = self
                .persisted
                .objectives
                .into_iter()
                .filter(|(_, o)| o.owner == side && Self::is_primary_objective(&o.kind))
                .count();
            if primary_count <= cfg.trigger_count {
                self.ephemeral.last_stand_state = Some((now, side));
                // The arming panel below is the first announcement.
                self.ephemeral.last_stand_countdown_last =
                    Some(cfg.countdown_secs as i64);
                // Persisted (see Db::maybe_snapshot) so a scheduled restart
                // can't reset the losing side's countdown.
                self.ephemeral.dirty();
                let winning = side.opposite();
                self.ephemeral.msgs().panel_to_all(
                    15,
                    false,
                    format_compact!(
                        "{side:?} is down to {primary_count} primary objective(s) — Last Stand! \
                         {winning:?} wins in {}s if not recaptured.",
                        cfg.countdown_secs
                    ),
                );
                break;
            }
        }
        None
    }

    /// Declare that `side` has won the round (`Neutral`: a draw). The next
    /// ticks announce it and count down to the reset, as for a map win. Used
    /// by the admin `reset <winner>` command, which used to shut the server
    /// down on the spot without a word to anyone in it.
    pub fn declare_victory(&mut self, now: DateTime<Utc>, side: Side) {
        self.ephemeral.victory = Some((now, side));
        self.ephemeral.victory_countdown_last = None;
    }

    /// Trigger a victory for `winning_side`, used by the last stand timer expiry.
    pub fn trigger_last_stand_victory(&mut self, now: DateTime<Utc>, winning_side: Side) {
        self.ephemeral.victory = Some((now, winning_side));
        self.ephemeral.victory_countdown_last = None;
        let losing_side = winning_side.opposite();
        self.ephemeral.msgs().panel_to_all(
            20,
            true,
            format_compact!(
                "Last Stand over: {losing_side:?} could not hold their objectives. {winning_side:?} wins!"
            ),
        );
    }

    pub(super) fn defender_destruction_ratio(&self, obj: &Objective) -> f64 {
        let Some(gids) = obj.groups.get(&obj.owner) else {
            return 1.0;
        };
        let (total, dead) = gids
            .into_iter()
            .filter_map(|gid| self.persisted.groups.get(gid))
            .flat_map(|g| g.units.into_iter())
            .filter_map(|uid| self.persisted.units.get(uid))
            .fold((0usize, 0usize), |(t, d), u| (t + 1, d + u.dead as usize));
        if total == 0 { 1.0 } else { dead as f64 / total as f64 }
    }

    pub fn check_capture(
        &mut self,
        lua: MizLua,
        now: DateTime<Utc>,
    ) -> Result<SmallVec<[(Side, ObjectiveId); 1]>> {
        let min_unit_pct = self
            .ephemeral
            .cfg
            .campaign_events
            .as_ref()
            .map(|c| c.capture_min_unit_pct_destroyed)
            .unwrap_or(0.0);
        let mut captured: FxHashMap<
            ObjectiveId,
            Vec<(Side, Option<Ucid>, Option<ObjectiveId>, GroupId)>,
        > = FxHashMap::default();
        #[allow(clippy::type_complexity)]
        let mut capture_debug: Vec<(
            ObjectiveId,
            String,
            SmallVec<[CompactString; 8]>,
        )> = vec![];
        let capture_cooldown = self
            .ephemeral
            .cfg
            .campaign_events
            .as_ref()
            .map(|c| c.capture_cooldown_secs as i64)
            .unwrap_or(120);
        for (oid, obj) in &self.persisted.objectives {
            // A base that was just taken is held by its assault force during the
            // consolidation window (`in_capture_hold`). The enemy can't simply
            // walk back in and re-flip it -- they have to eliminate that assault
            // force first, which drops the base to Neutral (see
            // check_capture_hold; the garrison the capture revived isn't
            // spawned yet, so it can't hold the base on its own) and only then
            // makes it contestable again.
            if obj.in_capture_hold() {
                continue;
            }
            // Post-ownership-change cooldown: no fresh capture timer starts
            // against a base that just flipped (or fell Neutral), so a zone with
            // capture troops from both sides in it can't loop every capture
            // timer's length.
            if capture_cooldown > 0
                && self
                    .ephemeral
                    .last_owner_change
                    .get(oid)
                    .map(|t| (now - *t).num_seconds() < capture_cooldown)
                    .unwrap_or(false)
            {
                continue;
            }
            let unit_threshold_met = min_unit_pct <= 0.0
                || obj.kind.is_special_sam_site()
                || self.defender_destruction_ratio(obj) >= min_unit_pct;
            if (obj.captureable() || obj.kind.is_special_sam_site()) && unit_threshold_met
            {
                for gid in &self.persisted.troops {
                    let group = group!(self, gid)?;
                    match &group.origin {
                        DeployKind::Troop { spec, player, origin, .. }
                            if spec.can_capture && group.side != obj.owner =>
                        {
                            let in_range = group
                                .units
                                .into_iter()
                                .filter_map(|uid| self.persisted.units.get(uid))
                                .any(|u| !u.dead && obj.zone.contains(u.pos));
                            if in_range {
                                captured.entry(*oid).or_default().push((
                                    group.side,
                                    Some(*player),
                                    *origin,
                                    *gid,
                                ));
                            }
                        }
                        DeployKind::Crate { .. }
                        | DeployKind::Deployed { .. }
                        | DeployKind::Objective { .. }
                        | DeployKind::ObjectiveDeprecated
                        | DeployKind::Action { .. }
                        | DeployKind::Troop { .. }
                        | DeployKind::DownedPilot { .. }
                        | DeployKind::Dismount { .. } => (),
                    }
                }
                for gid in &self.persisted.dismounts {
                    let group = group!(self, gid)?;
                    if let DeployKind::Dismount { can_capture, .. } = &group.origin
                        && *can_capture
                        && group.side != obj.owner
                    {
                        let in_range = group
                            .units
                            .into_iter()
                            .filter_map(|uid| self.persisted.units.get(uid))
                            .any(|u| !u.dead && obj.zone.contains(u.pos));
                        if in_range {
                            captured
                                .entry(*oid)
                                .or_default()
                                .push((group.side, None, None, *gid));
                        }
                    }
                }
                // Diagnostic: base reads capturable but nothing is registering
                // as a capturing group. Dump every candidate troop group so a
                // "why won't it capture" report has hard data. Throttled below.
                if !captured.contains_key(oid) {
                    let center = obj.zone.pos();
                    let radius = obj.zone.radius();
                    let mut lines: SmallVec<[CompactString; 8]> = smallvec![];
                    // Only actually log if at least one candidate is genuinely
                    // trying to take this base (in the zone, or closing on it).
                    // Otherwise a base that just sits capturable with the
                    // nearest squad 10-20 km away spams the log every 2 min.
                    let mut engaged = false;
                    let mut scan_dbg =
                        |group: &SpawnedGroup, cc: bool, kind: &str, gid: &GroupId| {
                            // Only an *enemy* squad can register as a capturing
                            // group (see the `group.side != obj.owner` guard on
                            // both loops above), so a friendly squad parked in its
                            // own base is not a failed capture. Without this the
                            // diagnostic fired every 2 minutes for the whole
                            // session on every garrisoned base, which buried the
                            // real "why won't this capture" cases it exists for.
                            if group.side == obj.owner {
                                return;
                            }
                            let mut nearest = f64::INFINITY;
                            let mut in_zone = false;
                            let mut alive = 0u32;
                            for uid in &group.units {
                                let Some(u) = self.persisted.units.get(uid) else {
                                    continue;
                                };
                                if u.dead {
                                    continue;
                                }
                                alive += 1;
                                let d = na::distance(&center.into(), &u.pos.into());
                                if d < nearest {
                                    nearest = d;
                                }
                                if obj.zone.contains(u.pos) {
                                    in_zone = true;
                                }
                            }
                            // Only surface candidates close enough that a player is
                            // plausibly trying to capture with them -- a squad 70 km
                            // away is just noise (and there are dozens of them).
                            if nearest > 25_000.0 && !in_zone {
                                return;
                            }
                            if cc && (in_zone || nearest <= 4_000.0) {
                                engaged = true;
                            }
                            lines.push(format_compact!(
                            "{kind} {gid} side={:?} can_capture={cc} alive={alive} in_zone={in_zone} nearest={nearest:.0}m (zone r={radius:.0}m owner={:?})",
                            group.side, obj.owner
                        ));
                        };
                    for gid in &self.persisted.troops {
                        if let Ok(group) = group!(self, gid)
                            && let DeployKind::Troop { spec, .. } = &group.origin
                        {
                            scan_dbg(group, spec.can_capture, "troop", gid);
                        }
                    }
                    for gid in &self.persisted.dismounts {
                        if let Ok(group) = group!(self, gid)
                            && let DeployKind::Dismount { can_capture, .. } =
                                &group.origin
                        {
                            scan_dbg(group, *can_capture, "dismount", gid);
                        }
                    }
                    if engaged && !lines.is_empty() {
                        capture_debug.push((*oid, obj.name.clone(), lines));
                    }
                }
            }
            // Note: no "not capturable yet" broadcast here -- players pull that
            // on demand from Objectives > Capture Advisor (see capture_diagnosis).
        }
        for (oid, name, lines) in capture_debug {
            // Every 2 min while it changes; the same squad parked 3.6 km out
            // for eleven hours is worth a line every half hour, not 343.
            let text = lines.join("\n  ");
            let quiet_secs = match self.ephemeral.last_capture_debug.get(&oid) {
                Some((_, said)) if *said == text => 1800,
                _ => 120,
            };
            if let Some((t, _)) = self.ephemeral.last_capture_debug.get(&oid)
                && (now - *t).num_seconds() < quiet_secs
            {
                continue;
            }
            info!(
                "[CAPTURE_DIAG] {name} is captureable but registered no capturing group. candidates:\n  {text}"
            );
            self.ephemeral.last_capture_debug.insert(oid, (now, text));
        }
        let mut actually_captured = smallvec![];
        let mut to_mark: SmallVec<[GroupId; 32]> = smallvec![];
        // Keep track of which objectives currently have troops in zone (for cleanup)
        let mut in_zone_objectives: FxHashSet<ObjectiveId> = FxHashSet::default();
        for (oid, gids) in captured {
            let (side, _, _, _) = gids.first().ok_or_else(|| anyhow!("no guid"))?;
            if gids.iter().all(|(s, _, _, _)| side == s) {
                in_zone_objectives.insert(oid);
                // Base momentum (default 180s), divided by the number of
                // capturing troop groups in the zone -- bring more squads,
                // take it faster. Floored so it never goes instant.
                //
                // Special SAM sites run the same timer. They used to flip the
                // instant a single squad touched the zone (capture_secs 0),
                // which -- as they are always capturable -- gave the owner no
                // window at all to see the capture coming and answer it.
                //
                // Then stretched by population scaling while the owner has
                // (almost) nobody online -- evaluated every tick, so a
                // defender slotting in mid-capture shortens it at once.
                let owner = self
                    .persisted
                    .objectives
                    .get(&oid)
                    .map_or(Side::Neutral, |o| o.owner);
                let pop_mult = self.capture_time_mult(owner, *side);
                let capture_secs = {
                    let base_secs = self
                        .ephemeral
                        .cfg
                        .campaign_events
                        .as_ref()
                        .map_or(180, |c| c.capture_time_secs)
                        as i64;
                    let n_groups = gids.len().max(1) as i64;
                    ((base_secs / n_groups).max(30) as f64 * pop_mult).round() as i64
                };
                self.ephemeral.capture_total_secs.insert(oid, capture_secs);

                if capture_secs > 0 {
                    let is_new = !self.ephemeral.capture_progress.contains_key(&oid);
                    let entry = self
                        .ephemeral
                        .capture_progress
                        .entry(oid)
                        .or_insert((*side, now, now));
                    // Reset timer if a different side takes over
                    if entry.0 != *side {
                        *entry = (*side, now, now);
                    } else {
                        // Refresh last_seen so the grace-period retain keeps this entry alive
                        entry.2 = now;
                    }
                    let elapsed = (now - entry.1).num_seconds();
                    let remaining = capture_secs - elapsed;
                    if is_new {
                        let obj_name = self
                            .persisted
                            .objectives
                            .get(&oid)
                            .map(|o| o.name.clone())
                            .unwrap_or_else(|| "unknown".into());
                        let enemy = side.opposite();
                        let note = if pop_mult > 1. {
                            info!(
                                "[POP_SCALING] {obj_name}: {owner:?} has {} active player(s), capture by {side:?} takes {} ({capture_secs}s)",
                                self.active_players(owner),
                                fmt_mult(pop_mult)
                            );
                            format_compact!(
                                " (defenders offline: capture takes {} longer)",
                                fmt_mult(pop_mult)
                            )
                        } else {
                            CompactString::new("")
                        };
                        self.ephemeral.msgs().panel_to_side(
                            15,
                            false,
                            *side,
                            format_compact!(
                                "Capturing {} ({} sec){note}",
                                obj_name,
                                remaining.max(0)
                            ),
                        );
                        self.ephemeral.msgs().panel_to_side(
                            15,
                            false,
                            enemy,
                            format_compact!(
                                "{} is being captured! Eliminate enemy troops!{note}",
                                obj_name
                            ),
                        );
                    }
                    if elapsed < capture_secs {
                        // Not enough time yet — skip capture this tick
                        continue;
                    }
                    // Timer elapsed — proceed with capture below
                }

                let obj = objective_mut!(self, oid)?;
                let name = obj.name.clone();
                let previous_owner = obj.owner;
                let new_owner = *side;
                obj.spawned = false;
                obj.threatened = true;
                obj.last_threatened_ts = now;
                obj.last_activate = now;
                obj.owner = new_owner;
                self.ephemeral.capture_progress.remove(&oid);
                self.ephemeral.last_owner_change.insert(oid, now);
                actually_captured.push((*side, oid));
                self.ephemeral.msgs().panel_to_all(
                    15,
                    true,
                    format_compact!(
                        "BASE CAPTURE: {name} has been taken by {new_owner:?}!"
                    ),
                );
                for gid in obj.groups.get(&obj.owner).unwrap_or(&Set::new()) {
                    to_mark.push(*gid);
                }
                self.settle_captured_fund(oid);
                // Everything from here on runs with the owner already
                // flipped, so none of it may `?` out of the pass: a bail-out
                // left the base taken but with the rest undone -- no
                // consolidation hold, no redraw, and no capture reward, since
                // the points are paid at the very end (Discord, Sept 28: "got
                // nothing for capturing a base"). Each step logs and the
                // capture carries on; see the airfield handover below for the
                // first of these that bit.
                if let Err(e) = self.overrun_previous_occupants(oid, new_owner) {
                    error!(
                        "[CAPTURE] {name}: clearing the previous occupants failed: {e:?}"
                    );
                }
                let is_sam = objective!(self, oid)?.kind.is_special_sam_site();
                // Hand the DCS airfield over, if this objective is one. Not
                // every objective is: a zone-only FOB or a command center has
                // no `airbase_by_oid` entry, which is normal rather than an
                // error. This used to `?` on a missing entry, and by this point
                // the objective's owner has already flipped -- so the bail-out
                // left the base owned by the capturing side with none of the
                // work below done (no garrison revive, no warehouse handover,
                // no consolidation hold, no redraw), and took every other
                // objective's capture in the same pass down with it. Log and
                // carry on instead.
                if !is_sam {
                    match self.ephemeral.airbase_by_oid.get(&oid) {
                        None => info!("{name} has no DCS airbase to hand over"),
                        Some(abid) => {
                            match Airbase::get_instance(lua, abid)
                                .context("getting captured airbase")
                                .and_then(|ab| {
                                    ab.set_coalition(*side)
                                        .context("setting airbase coalition")
                                }) {
                                Ok(()) => (),
                                Err(e) => {
                                    error!(
                                        "could not hand over the airfield at {name}: {e:?}"
                                    )
                                }
                            }
                        }
                    }
                }
                if let Err(e) = self.repair_one_logi_step(*side, now, oid) {
                    error!("[CAPTURE] {name}: repairing the captured logi failed: {e:?}");
                }
                if let Err(e) = self.repair_services(*side, now, oid) {
                    error!(
                        "[CAPTURE] {name}: repairing the captured services failed: {e:?}"
                    );
                }
                // Bring a *fraction* of the new owner's combat garrison
                // (armour, infantry, AAA, SAM) back on capture -- config
                // `capture_garrison_revive_fraction`. The .miz pre-places BOTH
                // sides' garrisons with the non-owner's units dead, so without
                // at least a partial revive a freshly-taken base sits near 0%
                // and is instantly re-capturable. The remainder rebuilds
                // through normal auto-repair, so holding a base still leans on
                // logistics instead of handing the capturing side an instant
                // 20-unit fortress. Logi (gradual, via repair_one_logi_step)
                // and services (delayed, via repair_services) are left alone.
                {
                    let (target, include_sam) = self
                        .ephemeral
                        .cfg
                        .campaign_events
                        .as_ref()
                        .map(|c| {
                            (
                                c.capture_garrison_revive_fraction,
                                c.capture_garrison_revive_include_sam,
                            )
                        })
                        .unwrap_or((0.25, false));
                    let target = target.clamp(0.0, 1.0);
                    let is_sam = |c: ObjGroupClass| {
                        matches!(
                            c,
                            ObjGroupClass::Sr | ObjGroupClass::Mr | ObjGroupClass::Lr
                        )
                    };
                    let mut combat_gids: SmallVec<[GroupId; 16]> = objective!(self, oid)?
                        .groups
                        .get(side)
                        .into_iter()
                        .flat_map(|s| s.into_iter().copied())
                        .filter(|gid| {
                            group!(self, gid)
                                .map(|g| {
                                    !g.class.is_logi()
                                        && !g.class.is_services()
                                        && (include_sam || !is_sam(g.class))
                                })
                                .unwrap_or(false)
                        })
                        .collect();
                    // A freshly-taken base comes back as a light target: AAA and
                    // infantry first, then armour. SAMs are excluded entirely
                    // (unless capture_garrison_revive_include_sam) -- they
                    // rebuild slowly through auto-repair or have to be delivered
                    // by crate. Reviving nothing heavy also means you can still
                    // contest a wrecked base from the air right after it flips.
                    combat_gids.sort_by_key(|gid| {
                        group!(self, gid)
                            .map(|g| match g.class {
                                ObjGroupClass::Aaa => 0u8,
                                ObjGroupClass::Infantry => 1,
                                ObjGroupClass::Armor => 2,
                                ObjGroupClass::Naval | ObjGroupClass::Other => 3,
                                ObjGroupClass::Lr => 4,
                                ObjGroupClass::Mr => 5,
                                ObjGroupClass::Sr => 6,
                                _ => 7,
                            })
                            .unwrap_or(8)
                    });
                    let total_units: usize = combat_gids
                        .iter()
                        .filter_map(|gid| group!(self, gid).ok())
                        .map(|g| g.units.len())
                        .sum();
                    if total_units > 0 && target > 0.0 {
                        let want = ((total_units as f64) * target).ceil() as usize;
                        let mut revived = 0usize;
                        let mut revived_infantry = false;
                        for gid in &combat_gids {
                            // Keep going past the budget only to guarantee at
                            // least one infantry group -- otherwise a base with
                            // health <= 20% and infantry 0 is instantly
                            // re-capturable.
                            let need_infantry = !revived_infantry
                                && group!(self, gid)
                                    .map(|g| g.class.is_infantry())
                                    .unwrap_or(false);
                            if revived >= want && !need_infantry {
                                if revived_infantry {
                                    break;
                                }
                                continue;
                            }
                            if need_infantry {
                                revived_infantry = true;
                            }
                            let uids: SmallVec<[UnitId; 32]> =
                                group!(self, gid)?.units.into_iter().copied().collect();
                            for uid in &uids {
                                unit_mut!(self, uid)?.dead = false;
                            }
                            revived += uids.len();
                            if objective!(self, oid)?.spawned {
                                self.ephemeral.push_spawn(*gid);
                            }
                        }
                        if let Err(e) = self.update_objective_status(&oid, now) {
                            error!(
                                "[CAPTURE] {name}: status after the garrison revive: {e:?}"
                            );
                        }
                        let hp = objective!(self, oid)?.health;
                        self.ephemeral.msgs().panel_to_all(
                            15,
                            false,
                            format_compact!(
                                "{name}: light garrison in place (~{hp}% -- AAA and infantry). \
                                 Its SAM cover has to be rebuilt or flown in."
                            ),
                        );
                    }
                }
                if let Err(e) = self.capture_warehouse(lua, oid) {
                    error!("[CAPTURE] {name}: capturing the warehouse failed: {e:?}");
                }
                self.sync_scenery_markers(oid);
                if let Err(e) = self.setup_supply_lines() {
                    error!("[CAPTURE] {name}: rebuilding supply lines failed: {e:?}");
                }
                if let Err(e) = self.deliver_supplies_from_logistics_hubs(lua, now) {
                    error!("[CAPTURE] {name}: delivering supplies failed: {e:?}");
                }
                let mut ucids: SmallVec<[Ucid; 1]> = smallvec![];
                let mut hold_gids: Vec<GroupId> = vec![];
                for (_, ucid, troop_origin, gid) in gids {
                    hold_gids.push(gid);
                    // The all-zero ucid is "no player" (AI troops): no credit,
                    // no share of the points, no "by 0000..." in the feeds.
                    if let Some(ucid) = ucid
                        && ucid != Ucid::default()
                        && (previous_owner != new_owner || troop_origin != Some(oid))
                        && !ucids.contains(&ucid)
                    {
                        ucids.push(ucid);
                    }
                }
                // Keep the assault troops holding the base through the
                // consolidation window: garrison stays down and the base stays
                // capturable until they either survive the timer (consolidate)
                // or are wiped out (base goes Neutral). See check_capture_hold.
                let consolidation = self.ephemeral.cfg.capture_consolidation_secs;
                if consolidation > 0 && !hold_gids.is_empty() {
                    let obj = objective_mut!(self, oid)?;
                    obj.capture_hold = hold_gids;
                    obj.capture_hold_ts = Some(now);
                } else {
                    for gid in hold_gids {
                        self.delete_group(&gid).context("deleting capturing troops")?;
                    }
                }
                self.ephemeral.stat(Stat::Capture {
                    id: oid,
                    side: new_owner,
                    by: ucids.clone(),
                });
                self.war_effort_capture(new_owner, now);
                self.will_capture(oid, previous_owner, new_owner, now);
                self.story_capture(oid, previous_owner, new_owner, &ucids, now);
                if let Some(capture) =
                    self.ephemeral.cfg.points.as_ref().map(|p| p.capture)
                    && !ucids.is_empty()
                {
                    let shares = split_by_weight(capture as i32, &vec![1.; ucids.len()]);
                    for (ucid, ppp) in ucids.iter().zip(shares) {
                        self.earn_points(ucid, ppp, &format!("for capturing {name}"));
                    }
                }
                let obj = objective!(self, oid)?;
                self.ephemeral.create_objective_markup(&self.persisted, obj);
                self.ephemeral.dirty();
            }
        }
        // Clear capture progress only after a grace period with no troops in zone.
        // This prevents brief position-update gaps from resetting the timer.
        const CAPTURE_GRACE_SECS: i64 = 10;
        self.ephemeral.capture_progress.retain(|oid, entry| {
            in_zone_objectives.contains(oid)
                || (now - entry.2).num_seconds() < CAPTURE_GRACE_SECS
        });
        let running = &self.ephemeral.capture_progress;
        self.ephemeral.capture_total_secs.retain(|oid, _| running.contains_key(oid));
        if !actually_captured.is_empty() {
            self.ephemeral.logistics_stage = LogiStage::SyncToWarehouses {
                objectives: self
                    .persisted
                    .objectives
                    .into_iter()
                    .map(|(oid, _)| *oid)
                    .collect(),
            };
        }
        for gid in to_mark {
            if let Err(e) = self
                .mark_group(&gid)
                .with_context(|| format_compact!("marking gid {gid} after capture"))
            {
                error!("{e:?}")
            }
        }
        Ok(actually_captured)
    }

    /// Structured "why isn't this objective being captured" report, backing
    /// the F10 Objectives > Capture Advisor menu. The gating checked here
    /// deliberately mirrors `check_capture` -- when either changes, update
    /// both so the advice can't drift from what the engine actually enforces.
    ///
    /// `by_side` is the side asking (normally the requesting player's
    /// coalition); troop status is reported for that side's capture groups.
    pub fn capture_diagnosis(
        &self,
        oid: &ObjectiveId,
        by_side: Side,
    ) -> Result<CaptureDiagnosis> {
        let now = self.ephemeral.now();
        let obj = objective!(self, oid)?;
        let cev = self.ephemeral.cfg.campaign_events.as_ref();
        let min_unit_pct = cev.map(|c| c.capture_min_unit_pct_destroyed).unwrap_or(0.0);
        let unit_threshold_met = min_unit_pct <= 0.0
            || obj.kind.is_special_sam_site()
            || self.defender_destruction_ratio(obj) >= min_unit_pct;

        let mut obj_blockers: SmallVec<[CompactString; 3]> = smallvec![];
        let obj_eligible = if obj.in_capture_hold() {
            true
        } else if obj.kind.is_special_sam_site() {
            // Open to capture at any health; it only stays dead once taken.
            true
        } else if obj.kind.is_carrier_group() {
            if obj.logi == 0 {
                true
            } else {
                obj_blockers.push(format_compact!(
                    "sink the SUPPLY ship first (logi must reach 0%, now {}%)",
                    obj.logi
                ));
                false
            }
        } else {
            if obj.health > 20 {
                obj_blockers.push(format_compact!(
                    "objective health must be <=20% (now {}%)",
                    obj.health
                ));
            }
            if obj.infantry > 0 {
                // `infantry` is the % of the garrison's infantry still alive,
                // not a head count. This is read by the attacker, so it only
                // gets the figure once health <= 20%, when the F10 label
                // starts showing it to everyone.
                obj_blockers.push(if obj.health <= 20 {
                    format_compact!(
                        "clear the infantry defenders ({}% still alive)",
                        obj.infantry
                    )
                } else {
                    format_compact!("clear the infantry defenders")
                });
            }
            if !unit_threshold_met {
                obj_blockers.push(format_compact!(
                    "destroy {:.0}% of the defending units first (now {:.0}%)",
                    min_unit_pct * 100.0,
                    self.defender_destruction_ratio(obj) * 100.0
                ));
            }
            obj.captureable() && unit_threshold_met
        };

        let cooldown_secs = {
            let cd = cev.map(|c| c.capture_cooldown_secs as i64).unwrap_or(120);
            self.ephemeral.last_owner_change.get(oid).and_then(|t| {
                let left = cd - (now - *t).num_seconds();
                (cd > 0 && left > 0).then_some(left)
            })
        };

        let in_progress =
            self.ephemeral.capture_progress.get(oid).map(|(side, start, _)| {
                // What the capture tick last worked out this capture needs
                // (squads + population scaling), else the scaled base figure.
                let base = match self.ephemeral.capture_total_secs.get(oid) {
                    Some(t) => *t,
                    None => {
                        let base = cev.map(|c| c.capture_time_secs as i64).unwrap_or(180);
                        (base as f64 * self.capture_time_mult(obj.owner, *side)).round()
                            as i64
                    }
                };
                (*side, (now - *start).num_seconds().max(0), base)
            });
        let undefended = self.undefended_note(obj.owner, by_side);

        // Friendly capture-capable troop / dismount groups near this objective.
        const NEAR_M: f64 = 55_560.0; // ~30 nm -- keep the card about this base
        let center = obj.zone.pos();
        let radius = obj.radius();
        let mut troops: SmallVec<[CaptureTroopStatus; 4]> = smallvec![];
        let mut scan = |group: &SpawnedGroup, name: CompactString, can_capture: bool| {
            let mut nearest: Option<f64> = None;
            let mut in_zone = false;
            for uid in &group.units {
                let Some(u) = self.persisted.units.get(uid) else { continue };
                if u.dead {
                    continue;
                }
                if obj.zone.contains(u.pos) {
                    in_zone = true;
                }
                let d = na::distance(&center.into(), &u.pos.into());
                nearest = Some(nearest.map_or(d, |n| n.min(d)));
            }
            let Some(nearest) = nearest else { return }; // whole group dead
            if !in_zone && nearest > NEAR_M {
                return;
            }
            troops.push(CaptureTroopStatus {
                name,
                can_capture,
                in_zone,
                outside_by: if in_zone { 0.0 } else { (nearest - radius).max(0.0) },
            });
        };
        for gid in &self.persisted.troops {
            let group = group!(self, gid)?;
            if group.side != by_side {
                continue;
            }
            if let DeployKind::Troop { spec, .. } = &group.origin {
                scan(group, spec.name.as_str().into(), spec.can_capture);
            }
        }
        for gid in &self.persisted.dismounts {
            let group = group!(self, gid)?;
            if group.side != by_side {
                continue;
            }
            if let DeployKind::Dismount { can_capture, .. } = &group.origin {
                scan(group, "dismounted infantry".into(), *can_capture);
            }
        }

        Ok(CaptureDiagnosis {
            obj_name: obj.name.as_str().into(),
            owner: obj.owner,
            in_capture_hold: obj.in_capture_hold(),
            obj_eligible,
            obj_blockers,
            cooldown_secs,
            in_progress,
            troops,
            undefended,
        })
    }

    /// Force an objective to change hands, applying the same side effects as
    /// a normal troop capture (new owner's garrison revived, airbase
    /// coalition flipped, warehouse re-owned, supply lines rebuilt, carrier
    /// task force swapped). For admin use / testing -- no troops, no
    /// consolidation hold. Returns the previous owner.
    pub fn force_capture(
        &mut self,
        lua: MizLua,
        idx: &MizIndex,
        oid: ObjectiveId,
        new_owner: Side,
        now: DateTime<Utc>,
    ) -> Result<Side> {
        let (previous_owner, name, is_carrier, is_sam) = {
            let obj = objective!(self, &oid)?;
            (
                obj.owner,
                obj.name.clone(),
                obj.kind.is_carrier_group(),
                obj.kind.is_special_sam_site(),
            )
        };
        if previous_owner == new_owner {
            return Err(anyhow!("{name} is already owned by {new_owner:?}"));
        }
        if is_carrier {
            self.flip_carrier_group_owner(lua, idx, now, oid, new_owner)?;
            let obj = objective!(self, &oid)?;
            self.ephemeral.create_objective_markup(&self.persisted, obj);
            self.ephemeral.stat(Stat::Capture {
                id: oid,
                side: new_owner,
                by: smallvec![],
            });
            self.ephemeral.dirty();
            return Ok(previous_owner);
        }

        {
            let obj = objective_mut!(self, &oid)?;
            obj.owner = new_owner;
            obj.spawned = false;
            obj.threatened = true;
            obj.last_threatened_ts = now;
            obj.last_activate = now;
            obj.last_change_ts = now;
            obj.clear_capture_hold();
        }
        self.settle_captured_fund(oid);
        self.ephemeral.capture_progress.remove(&oid);

        if !is_sam
            && let Some(abid) = self.ephemeral.airbase_by_oid.get(&oid)
            && let Ok(airbase) = Airbase::get_instance(lua, abid)
        {
            let _ = airbase.set_coalition(new_owner);
        }

        self.overrun_previous_occupants(oid, new_owner)
            .context("force_capture: clearing previous occupants")?;
        self.repair_one_logi_step(new_owner, now, oid)
            .context("force_capture: repairing logi")?;
        self.repair_services(new_owner, now, oid)
            .context("force_capture: repairing services")?;
        // Revive the new owner's defensive garrison (same as check_capture).
        let garrison: SmallVec<[GroupId; 16]> = objective!(self, &oid)?
            .groups
            .get(&new_owner)
            .into_iter()
            .flat_map(|s| s.into_iter().copied())
            .collect();
        for gid in garrison {
            let g = group!(self, &gid)?;
            if g.class.is_logi() || g.class.is_services() {
                continue;
            }
            let uids: SmallVec<[UnitId; 32]> = g.units.into_iter().copied().collect();
            for uid in uids {
                unit_mut!(self, &uid)?.dead = false;
            }
        }
        self.capture_warehouse(lua, oid).context("force_capture: capturing warehouse")?;
        self.sync_scenery_markers(oid);
        self.setup_supply_lines().context("force_capture: supply lines")?;
        self.deliver_supplies_from_logistics_hubs(lua, now)
            .context("force_capture: delivering supplies")?;

        self.ephemeral.stat(Stat::Capture { id: oid, side: new_owner, by: smallvec![] });
        let obj = objective!(self, &oid)?;
        self.ephemeral.create_objective_markup(&self.persisted, obj);
        self.ephemeral.dirty();
        Ok(previous_owner)
    }

    /// Grant outright consolidation progress for a delivery at a base that is
    /// mid post-capture hold. This is what lets a crew beat the wall clock by
    /// actually flying the logistics sortie in, instead of orbiting a timer.
    /// No-op at a base that isn't currently holding. Returns whether it
    /// actually bought anything -- callers use that to decide whether the
    /// crate was consumed.
    pub fn bump_consolidation(&mut self, oid: ObjectiveId, reason: &str) -> Result<bool> {
        let bump = self.ephemeral.cfg.consolidation_crate_progress_secs;
        let total = self.ephemeral.cfg.capture_consolidation_secs as f64;
        if bump == 0 || total <= 0. {
            return Ok(false);
        }
        let (name, owner, remaining) = {
            let obj = objective_mut!(self, oid)?;
            if obj.capture_hold.is_empty() {
                return Ok(false);
            }
            // A full bar is a full bar: the next check_capture_hold tick hands
            // the base over regardless, so any further crate buys nothing.
            // Dropping a stack of six on a consolidating base otherwise
            // announced "consolidation advanced, 0s to go" once per crate.
            if obj.capture_hold_progress >= total {
                return Ok(false);
            }
            obj.capture_hold_progress =
                (obj.capture_hold_progress + bump as f64).min(total);
            let remaining = (total - obj.capture_hold_progress).max(0.).ceil() as i64;
            (obj.name.clone(), obj.owner, remaining)
        };
        let msg = if remaining <= 0 {
            format_compact!(
                "{name}: {reason} -- consolidation complete, garrison moving in"
            )
        } else {
            format_compact!(
                "{name}: {reason} -- consolidation advanced, {remaining}s to go"
            )
        };
        self.ephemeral.msgs().panel_to_side(10, false, owner, msg);
        self.ephemeral.dirty();
        Ok(true)
    }

    /// Keep `capture_hold` honest when one of its squads is deleted.
    /// `delete_group` calls this for every troop / dismount group it removes.
    ///
    /// A troop group is deleted the moment its last man dies, and
    /// `check_capture_hold` reads a hold squad that no longer exists as
    /// killed -- that is how a wiped-out assault force drops the base to
    /// Neutral, so a `killed` deletion is left for it to find. But a squad
    /// removed with men still alive (an admin delete, a pickup) was not killed,
    /// and leaving its id behind made the hold treat it as wiped out all the
    /// same. Those are scrubbed here instead; if that removes the last squad
    /// still on the ground, the hold ends as consolidated -- nobody beat the
    /// assault force, it just left.
    pub(super) fn scrub_capture_hold(&mut self, gid: &GroupId, killed: bool) {
        if killed {
            return;
        }
        let holding: SmallVec<[ObjectiveId; 1]> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(_, o)| o.capture_hold.contains(gid))
            .map(|(oid, _)| *oid)
            .collect();
        let now = self.ephemeral.now();
        for oid in holding {
            let groups = &self.persisted.groups;
            let Some(obj) = self.persisted.objectives.get_mut_cow(&oid) else {
                continue;
            };
            obj.capture_hold.retain(|g| g != gid);
            // Ids of squads that were killed but not yet pruned by
            // check_capture_hold don't hold anything.
            if obj.capture_hold.iter().any(|g| groups.get(g).is_some()) {
                self.ephemeral.dirty();
                continue;
            }
            obj.clear_capture_hold();
            obj.spawned = false;
            obj.last_activate = now;
            let (name, owner) = (obj.name.clone(), obj.owner);
            info!(
                "[CAPTURE] {name}: last holding squad {gid} was removed, not killed -- hold ends consolidated"
            );
            self.ephemeral.msgs().panel_to_side(
                10,
                false,
                owner,
                format_compact!(
                    "{name}: holding troops withdrawn -- consolidated, garrison moving in"
                ),
            );
            if let Some(obj) = self.persisted.objectives.get(&oid) {
                self.ephemeral.create_objective_markup(&self.persisted, obj);
            }
            self.ephemeral.dirty();
        }
    }

    /// Resolve post-capture holds. A base captured with
    /// `capture_consolidation_secs > 0` is held only by the assaulting troop
    /// groups until either they bank the consolidation window (consolidate ->
    /// garrison may spawn) or they are all killed (base goes Neutral).
    pub fn check_capture_hold(&mut self, now: DateTime<Utc>) -> Result<()> {
        let total = self.ephemeral.cfg.capture_consolidation_secs as f64;
        let grace = self.ephemeral.cfg.consolidation_zone_grace_secs as i64;
        let squad_bonus = self.ephemeral.cfg.consolidation_squad_bonus.max(0.) as f64;
        let held: SmallVec<[ObjectiveId; 4]> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(_, o)| !o.capture_hold.is_empty())
            .map(|(oid, _)| *oid)
            .collect();
        for oid in held {
            // A holding squad only counts while it is physically in the zone.
            // The label promises "hold with troops", so flying them out has to
            // actually stop the clock -- see the grace handling below, which
            // covers position-update gaps and short repositioning.
            let (alive, in_zone, name, owner) = {
                let obj = objective!(self, oid)?;
                let mut alive: Vec<GroupId> = vec![];
                let mut in_zone = 0usize;
                for gid in obj.capture_hold.iter().copied() {
                    if !self.group_health(&gid).map(|(a, _)| a > 0).unwrap_or(false) {
                        continue;
                    }
                    alive.push(gid);
                    let holding = group!(self, gid)
                        .map(|g| {
                            g.units
                                .into_iter()
                                .filter_map(|uid| self.persisted.units.get(uid))
                                .any(|u| !u.dead && obj.zone.contains(u.pos))
                        })
                        .unwrap_or(false);
                    if holding {
                        in_zone += 1;
                    }
                }
                (alive, in_zone, obj.name.clone(), obj.owner)
            };
            // The assault force is gone. It only drops to Neutral if the base
            // is *also* undefended. Only a garrison that is actually on the
            // ground counts for that: the fraction the capture revived is
            // written back into the books but not spawned while the hold runs
            // (spawning is gated on the hold being over), so counting its
            // health meant killing every assault squad still "consolidated"
            // the base behind a garrison nobody could see or shoot -- the
            // defender had no counterplay at all.
            let held_health = {
                let obj = objective!(self, oid)?;
                if obj.spawned { obj.health() } else { 0 }
            };
            if alive.is_empty() && held_health <= 20 {
                let dead_hold: Vec<GroupId> = {
                    let obj = objective_mut!(self, oid)?;
                    let gids = std::mem::take(&mut obj.capture_hold);
                    obj.clear_capture_hold();
                    obj.owner = Side::Neutral;
                    obj.spawned = false;
                    obj.last_activate = now;
                    obj.last_change_ts = now;
                    gids
                };
                self.settle_captured_fund(oid);
                // Nothing in there is alive any more -- drop the wrecks rather
                // than leaving a dead squad sitting in the zone for the rest
                // of the campaign. (Most are already gone: a troop group is
                // deleted the moment its last man dies.)
                for gid in dead_hold {
                    if self.persisted.groups.get(&gid).is_none() {
                        continue;
                    }
                    if let Err(e) = self.delete_group(&gid) {
                        warn!("could not remove wiped-out assault group {gid}: {e:?}");
                    }
                }
                info!(
                    "[CAPTURE] {name}: assault force wiped out mid-hold, base dropped to Neutral"
                );
                self.ephemeral.msgs().panel_to_all(
                    15,
                    true,
                    format_compact!(
                        "{name}: the assault force was wiped out -- the base is contested (Neutral)"
                    ),
                );
                if let Err(e) = self.finish_neutralisation(oid, now) {
                    error!("finishing the neutralisation of {name} failed: {e:?}");
                }
                continue;
            }
            if !alive.is_empty() {
                // Bank progress for this tick. Extra squads in the zone speed
                // consolidation up the same way they shorten the capture timer;
                // stepping outside pauses accrual but never rolls it back, so a
                // crew that has to reposition doesn't lose the work.
                let (holding, was_stalled, before, after) = {
                    let obj = objective_mut!(self, oid)?;
                    let dt = obj
                        .capture_hold_tick
                        .map(|t| (now - t).num_milliseconds().max(0) as f64 / 1000.)
                        .unwrap_or(0.);
                    obj.capture_hold_tick = Some(now);
                    if in_zone > 0 {
                        obj.capture_hold_in_zone_ts = Some(now);
                    }
                    let out_for = obj
                        .capture_hold_in_zone_ts
                        .map(|t| (now - t).num_seconds())
                        .unwrap_or(0);
                    let holding = in_zone > 0 || out_for <= grace;
                    let was_stalled = obj.capture_hold_stalled;
                    obj.capture_hold_stalled = !holding;
                    let before = obj.capture_hold_progress;
                    if holding {
                        let rate = 1. + squad_bonus * in_zone.saturating_sub(1) as f64;
                        obj.capture_hold_progress += dt * rate;
                    }
                    if obj.capture_hold.len() != alive.len() {
                        obj.capture_hold = alive;
                    }
                    (holding, was_stalled, before, obj.capture_hold_progress)
                };
                if holding && was_stalled {
                    self.ephemeral.msgs().panel_to_side(
                        10,
                        false,
                        owner,
                        format_compact!(
                            "{name}: troops back in the zone -- consolidation resumed"
                        ),
                    );
                } else if !holding && !was_stalled {
                    self.ephemeral.msgs().panel_to_side(
                        15,
                        true,
                        owner,
                        format_compact!(
                            "{name}: holding troops have left the zone -- CONSOLIDATION PAUSED"
                        ),
                    );
                }
                // One-shot "nearly there" ping, fired on the crossing so it
                // needs no extra persisted state.
                if total > 60. && before < total - 60. && after >= total - 60. {
                    self.ephemeral.msgs().panel_to_side(
                        10,
                        false,
                        owner,
                        format_compact!(
                            "{name}: one minute to consolidation -- hold the zone"
                        ),
                    );
                }
                self.ephemeral.dirty();
                if after < total {
                    continue;
                }
            }
            // Consolidated: the window is fully banked (or, in principle, the
            // assault force died with a spawned garrison standing -- the hold
            // keeps the garrison unspawned, so in practice that branch is only
            // reachable if something else woke the base).
            let stood_down: Vec<GroupId> = {
                let obj = objective_mut!(self, oid)?;
                let gids = std::mem::take(&mut obj.capture_hold);
                obj.clear_capture_hold();
                obj.spawned = false;
                obj.last_activate = now;
                gids
            };
            // AI squads that took the base are absorbed by the garrison that
            // is moving in -- that is what "consolidated" means, and it is
            // what the no-consolidation path has always done at the moment of
            // capture. Leaving them spawned left every captured objective
            // carrying its assault force forever.
            //
            // A player's squad is different: someone paid for it and carried
            // it in, and it could not be picked up while the hold ran. Deleting
            // it here made it vanish from under the APC or helicopter waiting
            // to lift it back out, so it is released from the hold instead and
            // is an ordinary squad again, ready to be loaded.
            let (kept, removed): (Vec<GroupId>, Vec<GroupId>) =
                stood_down.into_iter().partition(|gid| {
                    self.persisted
                        .groups
                        .get(gid)
                        .is_some_and(|g| player_squad(&g.origin))
                });
            let n = removed.len();
            for gid in removed {
                if let Err(e) = self.delete_group(&gid) {
                    warn!("could not stand down assault group {gid}: {e:?}");
                }
            }
            self.ephemeral.msgs().panel_to_side(
                10,
                false,
                owner,
                consolidated_msg(&name, n, kept.len()),
            );
            let obj = objective!(self, oid)?;
            self.ephemeral.create_objective_markup(&self.persisted, obj);
            self.ephemeral.dirty();
        }
        Ok(())
    }

    pub fn update_objectives_markup(&mut self) -> Result<()> {
        // Collect objectives that need position tracking.
        // For carrier groups, collect the group IDs that belong to the carrier so we can
        // find live units by group membership (more reliable than template_name prefix matching,
        // which breaks if DCS unit names don't follow the "GROUPNAME-N" convention).
        enum PosLookup {
            /// FARP: look up unit by name directly
            ByName(String),
            /// Carrier: find any live unit belonging to these groups
            ByGroup(Set<GroupId>),
        }
        let mut pos_update: SmallVec<[(ObjectiveId, PosLookup); 8]> = smallvec![];
        for (id, obj) in &self.persisted.objectives {
            // Track mobile FARPs
            if let ObjectiveKind::Farp { mobile: true, pad_template, .. } = &obj.kind
                && let Zone::Circle { .. } = &obj.zone
            {
                pos_update.push((*id, PosLookup::ByName(pad_template.clone())))
            }
            // Track Carrier Groups
            if let ObjectiveKind::CarrierGroup { .. } = &obj.kind
                && let Zone::Circle { .. } = &obj.zone
            {
                // Clone the carrier's group set so we can look up units by group membership
                let groups = obj.groups.get(&obj.owner).cloned().unwrap_or_default();
                debug!(
                    "[CARRIER_POS] Carrier objective {:?} '{}' owner={:?}, groups len={}, all_groups={:?}",
                    id,
                    obj.name,
                    obj.owner,
                    groups.len(),
                    obj.groups
                );
                if groups.len() > 0 {
                    pos_update.push((*id, PosLookup::ByGroup(groups)))
                }
            }
        }
        let mut moved: SmallVec<[ObjectiveId; 8]> = smallvec![];
        for (oid, lookup) in pos_update {
            // Find the unit position
            let unit_pos = match &lookup {
                PosLookup::ByGroup(groups) => {
                    // For carriers: find any live unit belonging to the carrier's groups
                    // Always track the actual DCS position so markers follow the carrier
                    let found = self
                        .persisted
                        .units
                        .into_iter()
                        .find(|(_, unit)| !unit.dead && groups.contains(&unit.group));
                    if found.is_none() {
                        info!(
                            "[CARRIER_POS] No live unit found in carrier groups for objective {:?}, groups: {:?}",
                            oid, groups
                        );
                    }
                    found.map(|(_, unit)| unit.pos)
                }
                PosLookup::ByName(template) => {
                    // For FARPs: use direct name lookup (they keep template names)
                    self.persisted
                        .units_by_name
                        .get(template)
                        .and_then(|uid| self.persisted.units.get(uid))
                        .filter(|unit| !unit.dead)
                        .map(|unit| unit.pos)
                }
            };

            if let Some(unit_pos) = unit_pos {
                let obj = objective_mut!(self, oid)?;
                if let Zone::Circle { pos, .. } = &mut obj.zone
                    && pos != &unit_pos
                {
                    info!(
                        "[CARRIER_POS] Updating objective {:?} zone pos from ({:.0}, {:.0}) to ({:.0}, {:.0})",
                        oid, pos.x, pos.y, unit_pos.x, unit_pos.y
                    );
                    *pos = unit_pos;
                    moved.push(oid);
                    self.ephemeral.dirty();
                }
            }
        }
        for (_, obj) in &self.persisted.objectives {
            self.ephemeral.update_objective_markup(&self.persisted, obj, &moved)
        }
        Ok(())
    }

    /// Resurrect and re-queue every ship group belonging to a carrier
    /// objective's current owner. Shared by the repair crate
    /// (`check_carrier_repairs`), the "Repair Carrier" action and the
    /// "Respawn Carrier" action -- the two actions used to just set
    /// `health = 100` and leave the ships on the seabed.
    pub(super) fn resurrect_carrier_groups(&mut self, oid: ObjectiveId) -> Result<()> {
        let obj = objective!(self, &oid)?;
        let owner = obj.owner;
        let gids: SmallVec<[GroupId; 4]> = obj
            .groups
            .get(&owner)
            .into_iter()
            .flat_map(|s| s.into_iter().copied())
            .collect();
        for gid in gids {
            let uids: SmallVec<[UnitId; 16]> =
                group!(self, gid)?.units.into_iter().copied().collect();
            for uid in uids {
                let unit = unit_mut!(self, uid)?;
                if unit.dead {
                    unit.dead = false;
                }
            }
            self.ephemeral.push_spawn(gid);
        }
        Ok(())
    }

    pub fn check_carrier_repairs(
        &mut self,
        now: DateTime<Utc>,
    ) -> Result<Vec<(ObjectiveId, String)>> {
        let base_repair_secs = self
            .ephemeral
            .cfg
            .carrier
            .as_ref()
            .map(|c| c.repair_time as i64)
            .unwrap_or(1800);

        let mut completed_repairs: Vec<(ObjectiveId, String)> = Vec::new();

        for (oid, obj) in self.persisted.objectives.iter_mut_cow() {
            if let ObjectiveKind::CarrierGroup { repair_start_time, .. } = &mut obj.kind
                && let Some(start_time) = repair_start_time
            {
                let elapsed = (now - *start_time).num_seconds();
                // Each delivered repair crate divides the timer; floor at
                // 60s so a pile of crates can't make it instant.
                let crates =
                    self.ephemeral.carrier_repair_crates.get(oid).copied().unwrap_or(1);
                let repair_time_secs = (base_repair_secs / crates.max(1) as i64).max(60);

                if elapsed >= repair_time_secs {
                    // Repair complete! Resurrect all dead units and respawn groups
                    obj.health = 100;
                    obj.logi = 100;
                    obj.warehouse.damaged = false;
                    *repair_start_time = None;
                    self.ephemeral.carrier_repair_crates.remove(oid);

                    completed_repairs.push((*oid, obj.name.clone()));
                    info!(
                        "[CARRIER_REPAIR] {} fully repaired - resurrecting units",
                        obj.name
                    );
                    self.ephemeral.dirty();
                } else {
                    // Log progress at certain intervals
                    let progress_pct =
                        (elapsed as f64 / repair_time_secs as f64 * 100.0) as u8;
                    if elapsed % 300 == 0 && elapsed > 0 {
                        // Every 5 minutes
                        let remaining = repair_time_secs - elapsed;
                        debug!(
                            "[CARRIER_REPAIR] {} repair progress: {}% ({} minutes remaining)",
                            obj.name,
                            progress_pct,
                            remaining / 60
                        );
                    }
                }
            }
        }

        // Resurrect and respawn units for completed repairs
        for (oid, _) in &completed_repairs {
            self.resurrect_carrier_groups(*oid)?;
        }

        Ok(completed_repairs)
    }

    /// Check carrier health and auto-initiate repair if near naval base with supplies.
    /// Returns messages about carrier status changes.
    pub fn check_carrier_auto_repair(
        &mut self,
        now: DateTime<Utc>,
    ) -> Result<Vec<(Side, compact_str::CompactString)>> {
        let repair_cost =
            self.ephemeral.cfg.carrier.as_ref().map(|c| c.repair_cost).unwrap_or(5000);

        let mut messages = Vec::new();

        // Collect carrier states first to avoid borrow issues
        let carriers: Vec<_> = self
            .persisted
            .objectives
            .into_iter()
            .filter_map(|(oid, obj)| {
                if let ObjectiveKind::CarrierGroup {
                    repair_start_time,
                    parent_naval_base,
                    ..
                } = &obj.kind
                {
                    if repair_start_time.is_none() && obj.health > 0 && obj.health < 75 {
                        Some((
                            *oid,
                            obj.owner,
                            obj.health,
                            obj.name.clone(),
                            *parent_naval_base,
                        ))
                    } else {
                        None
                    }
                } else {
                    None
                }
            })
            .collect();

        for (oid, owner, health, name, parent_base) in carriers {
            if let Some(base_oid) = parent_base {
                // Check if naval base has enough supplies
                let base_obj = match self.persisted.objectives.get(&base_oid) {
                    Some(o) => o,
                    None => continue,
                };
                if base_obj.owner != owner {
                    continue;
                }
                let base_supplies = base_obj
                    .warehouse
                    .equipment
                    .get(&dcso3::String::from(MATERIEL_ITEM))
                    .map(|inv| inv.stored)
                    .unwrap_or(0);
                if base_supplies >= repair_cost {
                    // Pay for it, as the message says and as the manual
                    // "Repair Carrier" action does. It used to be free.
                    if let Some(base) = self.persisted.objectives.get_mut_cow(&base_oid)
                        && let Some(inv) =
                            base.warehouse.equipment.get_mut_cow(MATERIEL_ITEM)
                    {
                        inv.debit(repair_cost);
                    }
                    // Auto-initiate repair
                    if let Some(obj) = self.persisted.objectives.get_mut_cow(&oid)
                        && let ObjectiveKind::CarrierGroup { repair_start_time, .. } =
                            &mut obj.kind
                    {
                        *repair_start_time = Some(now);
                        self.ephemeral.carrier_repair_crates.remove(&oid); // auto-repair runs at base speed
                        self.ephemeral.dirty();
                        info!(
                            "[CARRIER_AUTO_REPAIR] {} auto-repair initiated (health: {}%)",
                            name, health
                        );
                        messages.push((
                                owner,
                                compact_str::format_compact!(
                                    "NAVAL: {} auto-repair initiated ({}% health). Supplies deducted from naval base.",
                                    name,
                                    health,
                                ),
                            ));
                    }
                } else if health <= 25 {
                    messages.push((
                        owner,
                        compact_str::format_compact!(
                            "WARNING: {} critically damaged ({}% health)! Insufficient supplies at naval base for auto-repair.",
                            name,
                            health,
                        ),
                    ));
                }
            }
        }

        Ok(messages)
    }

    /// Shared side effects of a carrier group's ownership changing: swaps
    /// ship groups (despawns the old owner's, respawns/resurrects the new
    /// owner's), rebuilds the warehouse for the new owner (keeping any
    /// aircraft the new owner doesn't normally produce, per
    /// capture_warehouse's carrier branch), and reconnects supply lines.
    /// Returns the previous owner. Used both when a carrier is boarded and
    /// captured directly, and when its linked naval base is captured while
    /// the carrier is already disabled (see check_capture's NavalBase arm).
    /// Callers are responsible for troop cleanup, points, stats, and markup
    /// -- those differ (a naval-base-triggered flip has no boarding troops
    /// to award points to).
    fn flip_carrier_group_owner(
        &mut self,
        lua: MizLua,
        idx: &MizIndex,
        now: DateTime<Utc>,
        oid: ObjectiveId,
        new_owner: Side,
    ) -> Result<Side> {
        let obj = objective_mut!(self, oid)?;
        let old_owner = obj.owner;

        obj.owner = new_owner;
        obj.health = 50; // Carrier starts at 50% after changing hands
        obj.logi = 100;
        obj.last_change_ts = now;
        obj.warehouse.damaged = false;
        if let ObjectiveKind::CarrierGroup { repair_start_time, .. } = &mut obj.kind {
            *repair_start_time = None; // a repair in flight belonged to the old owner
        }
        self.ephemeral.carrier_repair_crates.remove(&oid);

        // --- Despawn old owner's ship groups ---
        // The mission defines separate BCARRIER/RCARRIER group sets for each side.
        // On capture: remove old side's groups from DCS world, then spawn new side's groups.
        if let Some(old_groups) = obj.groups.get(&old_owner).cloned() {
            for gid in &old_groups {
                // Push despawn to remove from DCS world. Carrier task forces
                // activate under their bare miz template name (e.g.
                // "BCARRIER"), not the "-<gid>" bflib name, so despawn by
                // that name -- object_id_by_gid may not have tracked the
                // ships that DCS spawned from the raw template.
                // `push_despawn_live`: these ships are at sea, a repair
                // respawn still queued for them must not cancel this out.
                if let Some(live_oid) = self.ephemeral.object_id_by_gid.get(gid) {
                    self.ephemeral
                        .push_despawn_live(*gid, Despawn::Group(live_oid.clone()));
                } else if let Some(group) = self.persisted.groups.get(gid) {
                    self.ephemeral.push_despawn_live(
                        *gid,
                        Despawn::GroupByName(group.template_name.to_string()),
                    );
                }
                // And every ship afloat by its own object id. The group
                // despawn alone missed when its id had gone stale (another
                // task force spawned under the same DCS group name), and the
                // survivors sailed on with no db record: Zobrist's Moskva
                // and Albatros after Novorossiysk fell.
                if let Some(group) = self.persisted.groups.get(gid) {
                    for uid in &group.units {
                        let afloat =
                            self.persisted.units.get(uid).is_some_and(|u| !u.dead);
                        if afloat
                            && let Some(o) = self.ephemeral.object_id_by_uid.get(uid)
                        {
                            let o = o.clone().erased();
                            self.ephemeral.push_despawn_live(*gid, Despawn::Unit(o));
                        }
                    }
                }
                // Mark all units dead in our DB
                if let Some(group) = self.persisted.groups.get(gid) {
                    for uid in &group.units {
                        if let Some(unit) = self.persisted.units.get_mut_cow(uid) {
                            unit.dead = true;
                        }
                    }
                }
            }
        }

        self.settle_captured_fund(oid);

        // --- Spawn new owner's ship groups (BCARRIER → Blue, RCARRIER → Red) ---
        let new_groups = objective!(self, oid)?.groups.get(&new_owner).cloned();
        if let Some(new_groups) = new_groups {
            // Pre-defined co-located group set (mission author placed both
            // sides' task forces at this carrier) -- just resurrect it.
            for gid in &new_groups {
                if let Some(group) = self.persisted.groups.get(gid) {
                    for uid in &group.units {
                        if let Some(unit) = self.persisted.units.get_mut_cow(uid) {
                            unit.dead = false;
                        }
                    }
                }
                self.ephemeral.push_spawn(*gid);
            }
        } else {
            // No pre-defined group set for the new owner -- spawn a fresh task
            // force from that side's own carrier template so a captured carrier
            // becomes a working carrier for the captor instead of a shipless
            // phantom objective with only F10 markers.
            self.ensure_carrier_task_force(lua, idx, oid, new_owner)?;
        }

        // Re-map warehouse capacity to new owner's production (keeps captured aircraft)
        self.capture_warehouse(lua, oid).context("capturing carrier warehouse")?;

        // Recalculate supply lines
        self.setup_supply_lines()
            .context("setup supply lines after carrier ownership change")?;
        self.deliver_supplies_from_logistics_hubs(lua, now)
            .context("delivering supplies after carrier ownership change")?;

        Ok(old_owner)
    }

    /// Where a carrier task force for `owner` puts to sea: open water off
    /// carrier objective `cg`'s parent naval base if `owner` holds it, else
    /// off `owner`'s naval base nearest `near`, with room for the whole
    /// formation (`offsets`, each ship's position about the formation
    /// centre). `None` if `owner` holds no naval base with open water near it.
    pub(super) fn carrier_departure_point(
        &self,
        lua: MizLua,
        cg: &ObjectiveId,
        owner: Side,
        near: Vector2,
        offsets: &[Vector2],
    ) -> Option<(Vector2, String)> {
        let parent = match &self.persisted.objectives.get(cg)?.kind {
            ObjectiveKind::CarrierGroup { parent_naval_base, .. } => *parent_naval_base,
            _ => None,
        };
        let mut bases: SmallVec<[(bool, f64, Vector2, String); 8]> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(_, o)| o.owner == owner && o.kind.is_naval_base())
            .map(|(id, o)| {
                let p = o.zone.pos();
                (Some(*id) != parent, (p - near).norm(), p, o.name.clone())
            })
            .collect();
        // The parent base first, then the rest nearest the station.
        bases.sort_by(|a, b| a.0.cmp(&b.0).then(a.1.total_cmp(&b.1)));
        let room = ships_room(offsets.iter().map(|o| o.norm()));
        bases.into_iter().take(3).find_map(|(_, _, p, name)| {
            crate::sea::put_to_sea(lua, p, room).map(|s| (s, name))
        })
    }

    /// The points carrier group `gid` sails from where its lead ship is to
    /// `to`, going round land. `None` if there is no way by sea.
    pub(super) fn carrier_course(
        &self,
        lua: MizLua,
        gid: &GroupId,
        to: Vector2,
    ) -> Option<Vec<Vector2>> {
        carrier_course(lua, &self.persisted, self.persisted.groups.get(gid)?, to)
    }

    /// Keep the carrier groups that have somewhere to go moving. One that has
    /// stopped short of its station for five minutes gets a new course from
    /// where it lies, and its side is told if that doesn't help.
    pub fn tend_carriers(&mut self, lua: MizLua, now: DateTime<Utc>) {
        const EVERY_SECS: i64 = 30;
        const THERE_M: f64 = 2_000.;
        if self
            .ephemeral
            .carriers_tended
            .is_some_and(|t| (now - t).num_seconds() < EVERY_SECS)
        {
            return;
        }
        self.ephemeral.carriers_tended = Some(now);
        let sailing: SmallVec<[(ObjectiveId, GroupId, Vector2); 4]> = self
            .persisted
            .objectives
            .into_iter()
            .filter_map(|(id, o)| match &o.kind {
                ObjectiveKind::CarrierGroup { waypoint: Some(to), .. } => {
                    let gid = o.groups.get(&o.owner)?.into_iter().next()?;
                    Some((*id, *gid, *to))
                }
                _ => None,
            })
            .collect();
        self.ephemeral
            .carrier_lookouts
            .retain(|id, _| sailing.iter().any(|(s, _, _)| s == id));
        let speed = self.ephemeral.cfg.carrier.as_ref().map_or(5., |c| c.movement_speed);
        for (oid, gid, to) in sailing {
            let Some(template) =
                self.persisted.groups.get(&gid).map(|g| g.template_name.clone())
            else {
                continue;
            };
            let Ok(ships) = Group::get_by_name(lua, &template) else { continue };
            let Ok(at) = ships.get_unit(1).and_then(|u| u.get_point()) else { continue };
            let at = Vector2::new(at.x, at.z);
            let lookout = self.ephemeral.carrier_lookouts.entry(oid).or_default();
            if (at - to).norm() <= THERE_M {
                lookout.clear();
                continue;
            }
            let Some(times) = lookout.stuck(at, now) else { continue };
            let room = self
                .persisted
                .groups
                .get(&gid)
                .and_then(|g| ships_at(&self.persisted, g))
                .map_or(crate::sea::SHIP_ROOM_M, |(_, room)| room);
            let Some(path) = crate::sea::route(lua, at, to, room) else {
                warn!("[CARRIER_COURSE] {template}: no way by sea to its station");
                continue;
            };
            if crate::sea::length(&path) <= THERE_M {
                // as near as the sea goes
                continue;
            }
            info!(
                "[CARRIER_COURSE] {template} has stopped {:.0} km short at ({:.0}, {:.0}), \
                 new course no. {times}",
                crate::sea::length(&path) / 1000.,
                at.x,
                at.y
            );
            let sent = ships.get_controller().and_then(|c| {
                c.set_command(Command::StopRoute(false))?;
                c.set_task(crate::sea::sail_task(&path, speed))
            });
            if let Err(e) = sent {
                warn!("[CARRIER_COURSE] {template}: {e:?}");
            }
            if times == 3
                && let Some((name, owner)) =
                    self.persisted.objectives.get(&oid).map(|o| (o.name.clone(), o.owner))
            {
                self.ephemeral.msgs().panel_to_side(
                    20,
                    false,
                    owner,
                    format_compact!(
                        "{name} has stopped short of its station and isn't answering. \
                         Order it somewhere else, or repair it if it is damaged."
                    ),
                );
            }
        }
    }

    /// Ensure carrier objective `oid` has a ship group set for `owner`,
    /// spawning a fresh task force from that side's own carrier template
    /// (RCARRIER / BCARRIER, found from their existing carrier group) if it
    /// doesn't. The new task force puts to sea off `owner`'s naval base (see
    /// `carrier_departure_point`) and sails out to the objective's station,
    /// its last known ship centroid (any side, live or dead units, falling
    /// back to the objective zone centre). Only if `owner` has no naval base
    /// with open water does it appear on station, as it always used to.
    /// Returns true if a task force was spawned. No-op (with a warning) if
    /// that side has no carrier template in the mission.
    pub(super) fn ensure_carrier_task_force(
        &mut self,
        lua: MizLua,
        idx: &MizIndex,
        oid: ObjectiveId,
        owner: Side,
    ) -> Result<bool> {
        let obj = objective!(self, &oid)?;
        let obj_name = obj.name.clone();
        if obj.groups.get(&owner).map(|s| s.into_iter().next().is_some()).unwrap_or(false)
        {
            return Ok(false); // already has ships for this side
        }
        // Last known position of whatever ships this objective has/had.
        let pos = {
            let mut sum = Vector2::default();
            let mut n = 0u32;
            for (_, groups) in &obj.groups {
                for gid in groups {
                    if let Some(group) = self.persisted.groups.get(gid) {
                        for uid in &group.units {
                            if let Some(u) = self.persisted.units.get(uid) {
                                sum += u.pos;
                                n += 1;
                            }
                        }
                    }
                }
            }
            if n > 0 { sum / n as f64 } else { obj.zone.pos() }
        };
        let template = self.persisted.groups.into_iter().find_map(|(_, g)| {
            let n = g.name.as_str();
            if g.side == owner
                && matches!(g.class, ObjGroupClass::Naval)
                && n.contains("CARRIER")
                && !n.contains("ESCORT")
                && !n.contains("SUPPLY")
            {
                Some(g.template_name.clone())
            } else {
                None
            }
        });
        let Some(template) = template else {
            warn!(
                "[CARRIER_CAPTURE] {} has no ships for {:?} and the mission has no \
                 {:?} carrier template to spawn a replacement -- objective stays shipless",
                obj_name, owner, owner
            );
            return Ok(false);
        };
        let spctx = SpawnCtx::new(lua)?;
        // Each ship's place in the template's formation, so the departure
        // point can be checked for room for all of them.
        let offsets: SmallVec<[Vector2; 8]> = spctx
            .get_template_ref(idx, GroupKind::Any, owner, template.as_str())
            .and_then(|t| {
                let ps: SmallVec<[Vector2; 8]> = t
                    .group
                    .units()?
                    .into_iter()
                    .filter_map(|u| u.ok().and_then(|u| u.pos().ok()))
                    .collect();
                let c = centroid2d(ps.iter().copied());
                Ok(ps.iter().map(|p| p - c).collect())
            })
            .unwrap_or_default();
        let departure = self.carrier_departure_point(lua, &oid, owner, pos, &offsets);
        let start = match &departure {
            Some((p, base)) => {
                info!(
                    "[CARRIER_CAPTURE] {} task force for {:?} puts to sea off {} and sails to \
                     station ({:.0} km)",
                    obj_name,
                    owner,
                    base,
                    (pos - p).norm() / 1000.
                );
                *p
            }
            None => {
                warn!(
                    "[CARRIER_CAPTURE] {:?} holds no naval base with open water to send the {} \
                     task force from -- it appears on station",
                    owner, obj_name
                );
                pos
            }
        };
        let gid = self.add_and_queue_group(
            &spctx,
            idx,
            owner,
            SpawnLoc::AtPosExact { pos: start, group_heading: 0. },
            template.as_str(),
            DeployKind::Objective { origin: oid },
            BitFlags::empty(),
            None,
        )?;
        self.persisted.objectives_by_group.insert_cow(gid, oid);
        let obj = objective_mut!(self, oid)?;
        obj.groups.get_or_default_cow(owner).insert_cow(gid);
        if let ObjectiveKind::CarrierGroup { carrier_template, waypoint, .. } =
            &mut obj.kind
        {
            *carrier_template = template.clone();
            // The carrier spawn sails a task force to its objective's
            // waypoint, so that is how it gets from the base to station. A
            // waypoint someone already ordered stands.
            if departure.is_some() && waypoint.is_none() {
                *waypoint = Some(pos);
            }
        }
        // Any old deck-airbase mapping is stale; a mission reload re-registers
        // the new deck (mid-game deck slotting still needs a reload).
        self.ephemeral.airbase_by_oid.remove(&oid);
        info!(
            "[CARRIER_CAPTURE] {} given a fresh {:?} task force from template {}",
            obj_name, owner, template
        );
        Ok(true)
    }

    /// Remove carrier-template ships that DCS still has but the db holds
    /// dead or doesn't know at all. Those shoot, but no radar picture, map,
    /// order or capture can see them, so nothing else ever cleans them up.
    /// A ship has to be found that way on two sweeps in a row
    /// (`GHOST_SHIP_SWEEP_SECS` apart) before it goes, so one caught between
    /// a spawn and its registration is left alone. Returns how many went.
    pub fn sweep_ghost_ships(
        &mut self,
        lua: MizLua,
        now: DateTime<Utc>,
    ) -> Result<usize> {
        if self
            .ephemeral
            .ghost_ship_sweep
            .is_some_and(|t| now - t < Duration::seconds(GHOST_SHIP_SWEEP_SECS))
        {
            return Ok(0);
        }
        self.ephemeral.ghost_ship_sweep = Some(now);
        // DCS names a carrier task force after its bare miz template.
        let names: FxHashSet<&str> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(_, o)| o.kind.is_carrier_group())
            .flat_map(|(_, o)| o.groups.into_iter().flat_map(|(_, g)| g.into_iter()))
            .filter_map(|gid| self.persisted.groups.get(gid))
            .map(|g| g.template_name.as_str())
            .collect();
        if names.is_empty() {
            self.ephemeral.ghost_ships.clear();
            return Ok(0);
        }
        let coalition = dcso3::coalition::Coalition::singleton(lua)?;
        let mut watch: FxHashSet<DcsOid<ClassUnit>> = FxHashSet::default();
        let mut remove: SmallVec<[(Unit, CompactString); 2]> = SmallVec::new();
        for side in [Side::Red, Side::Blue, Side::Neutral] {
            for group in coalition.get_groups(side)? {
                let group = group?;
                let gname = group.get_name()?;
                if !names.contains(gname.as_str()) {
                    continue;
                }
                for unit in group.get_units()? {
                    let unit = unit?;
                    let oid = unit.object_id()?;
                    let tracked = self
                        .ephemeral
                        .uid_by_object_id
                        .get(&oid)
                        .and_then(|uid| self.persisted.units.get(uid))
                        .is_some_and(|u| !u.dead);
                    let what = format_compact!(
                        "{side:?} {} '{}' of {gname}",
                        unit.as_object()?.get_type_name()?,
                        unit.get_name()?
                    );
                    match ghost_ship_step(
                        tracked,
                        self.ephemeral.ghost_ships.contains(&oid),
                    ) {
                        GhostShipStep::Keep => (),
                        GhostShipStep::Watch => {
                            info!("[GHOST_SHIP] {what} is at sea with no live db record");
                            watch.insert(oid);
                        }
                        GhostShipStep::Remove => remove.push((unit, what)),
                    }
                }
            }
        }
        self.ephemeral.ghost_ships = watch;
        let n = remove.len();
        for (unit, what) in remove {
            warn!("[GHOST_SHIP] removing {what}: still at sea with no live db record");
            if let Err(e) = unit.destroy() {
                warn!("[GHOST_SHIP] could not remove {what}: {e:?}");
            }
        }
        Ok(n)
    }

    /// Spawn missing task forces for any carrier objective that is owned by a
    /// side but has no ship group for that side -- e.g. a carrier captured by
    /// an engine build that couldn't spawn the captor's ships, so the save has
    /// a shipless "phantom" carrier objective. Run once on load; self-heals
    /// without a progress reset.
    pub fn reconcile_carrier_task_forces(
        &mut self,
        lua: MizLua,
        idx: &MizIndex,
    ) -> Result<()> {
        let carriers: SmallVec<[(ObjectiveId, Side); 4]> = self
            .persisted
            .objectives
            .into_iter()
            .filter_map(|(oid, obj)| {
                let ObjectiveKind::CarrierGroup { .. } = &obj.kind else {
                    return None;
                };
                if obj.owner == Side::Neutral {
                    return None;
                }
                let has_ships = obj
                    .groups
                    .get(&obj.owner)
                    .map(|s| s.into_iter().next().is_some())
                    .unwrap_or(false);
                if has_ships { None } else { Some((*oid, obj.owner)) }
            })
            .collect();
        for (oid, owner) in carriers {
            if let Err(e) = self.ensure_carrier_task_force(lua, idx, oid, owner) {
                error!("reconcile carrier {:?} task force failed: {:?}", oid, e);
            }
        }
        Ok(())
    }

    pub fn check_carrier_group_capture(
        &mut self,
        lua: MizLua,
        idx: &MizIndex,
        now: DateTime<Utc>,
    ) -> Result<Vec<(ObjectiveId, Side, Side)>> {
        // Capture time reuses campaign_events.capture_time_secs (0 = instant).
        // A missing campaign_events block still means the default 60s, not instant.
        let capture_secs = self
            .ephemeral
            .cfg
            .campaign_events
            .as_ref()
            .map_or(180, |c| c.capture_time_secs as i64);

        // --- Pass 1: collect which carriers have qualifying troops in zone ---
        // Map: carrier ObjectiveId → Vec<(capturing_side, Option<ucid>, group_id)>
        let mut in_zone: FxHashMap<
            ObjectiveId,
            Vec<(Side, Option<dcso3::net::Ucid>, GroupId)>,
        > = FxHashMap::default();

        for (oid, obj) in &self.persisted.objectives {
            let ObjectiveKind::CarrierGroup { .. } = &obj.kind else {
                continue;
            };
            // Carrier is only capturable when logi == 0 (dead in the water)
            if obj.logi > 0 {
                continue;
            }

            // Scan troops
            for gid in &self.persisted.troops {
                let group = group!(self, gid)?;
                if let DeployKind::Troop { spec, player, .. } = &group.origin {
                    if !spec.can_capture {
                        continue;
                    }
                    let in_range = group
                        .units
                        .into_iter()
                        .filter_map(|uid| self.persisted.units.get(uid))
                        .any(|u| obj.zone.contains(u.pos));
                    if in_range {
                        in_zone.entry(*oid).or_default().push((
                            group.side,
                            Some(*player),
                            *gid,
                        ));
                    }
                }
            }

            // Scan dismounts
            for gid in &self.persisted.dismounts {
                let group = group!(self, gid)?;
                if let DeployKind::Dismount { can_capture, .. } = &group.origin {
                    if !can_capture {
                        continue;
                    }
                    let in_range = group
                        .units
                        .into_iter()
                        .filter_map(|uid| self.persisted.units.get(uid))
                        .any(|u| obj.zone.contains(u.pos));
                    if in_range {
                        in_zone.entry(*oid).or_default().push((group.side, None, *gid));
                    }
                }
            }
        }

        // --- Pass 2: apply capture logic for each eligible carrier ---
        let mut actually_captured: Vec<(ObjectiveId, Side, Side)> = Vec::new();
        let mut in_zone_oids: FxHashSet<ObjectiveId> = FxHashSet::default();

        for (oid, groups) in in_zone {
            let (captor_side, _, _) =
                *groups.first().ok_or_else(|| anyhow!("empty group list"))?;

            // All troops must belong to the same side
            if !groups.iter().all(|(s, _, _)| *s == captor_side) {
                in_zone_oids.insert(oid);
                continue;
            }

            // Must be different from current owner
            let current_owner = objective!(self, oid)?.owner;
            if captor_side == current_owner {
                // Friendly troops — don't capture own carrier
                continue;
            }

            in_zone_oids.insert(oid);

            // --- Momentum timer ---
            if capture_secs > 0 {
                let is_new = !self.ephemeral.capture_progress.contains_key(&oid);
                let entry = self.ephemeral.capture_progress.entry(oid).or_insert((
                    captor_side,
                    now,
                    now,
                ));
                if entry.0 != captor_side {
                    *entry = (captor_side, now, now);
                } else {
                    entry.2 = now;
                }
                let elapsed = (now - entry.1).num_seconds();
                // Same empty-server protection as a base capture.
                let pop_mult = self.capture_time_mult(current_owner, captor_side);
                let capture_secs = (capture_secs as f64 * pop_mult).round() as i64;
                self.ephemeral.capture_total_secs.insert(oid, capture_secs);
                let remaining = capture_secs - elapsed;
                if is_new {
                    let obj_name = self
                        .persisted
                        .objectives
                        .get(&oid)
                        .map(|o| o.name.clone())
                        .unwrap_or_else(|| "carrier".into());
                    let enemy = captor_side.opposite();
                    self.ephemeral.msgs().panel_to_side(
                        15,
                        false,
                        captor_side,
                        format_compact!(
                            "Boarding {} ({} sec)",
                            obj_name,
                            remaining.max(0)
                        ),
                    );
                    self.ephemeral.msgs().panel_to_side(
                        15,
                        false,
                        enemy,
                        format_compact!(
                            "{} is being boarded! Eliminate enemy troops!",
                            obj_name
                        ),
                    );
                }
                if elapsed < capture_secs {
                    continue; // Not enough time yet
                }
                // Timer elapsed — fall through to capture
            }

            // --- Execute capture ---
            self.ephemeral.capture_progress.remove(&oid);

            let old_owner = self
                .flip_carrier_group_owner(lua, idx, now, oid, captor_side)
                .context("flipping carrier ownership on boarding capture")?;
            let obj_name = objective!(self, oid)?.name.clone();

            // Delete capturing troop groups and collect ucids for points
            let mut ucids: SmallVec<[dcso3::net::Ucid; 1]> = smallvec![];
            for (_, ucid, gid) in &groups {
                self.delete_group(gid).context("deleting boarding troops")?;
                if let Some(u) = ucid
                    && *u != dcso3::net::Ucid::default()
                    && !ucids.contains(u)
                {
                    ucids.push(*u);
                }
            }

            // Award capture points
            if let Some(capture) = self.ephemeral.cfg.points.as_ref().map(|p| p.capture)
                && !ucids.is_empty()
            {
                let shares = split_by_weight(capture as i32, &vec![1.; ucids.len()]);
                for (ucid, ppp) in ucids.iter().zip(shares) {
                    self.earn_points(ucid, ppp, &format!("for capturing {obj_name}"));
                }
            }

            self.ephemeral.stat(Stat::Capture {
                id: oid,
                side: captor_side,
                by: ucids.clone(),
            });
            self.story_capture(oid, old_owner, captor_side, &ucids, now);

            // Rebuild objective markup
            let obj = objective!(self, oid)?;
            self.ephemeral.create_objective_markup(&self.persisted, obj);
            self.ephemeral.dirty();

            actually_captured.push((oid, old_owner, captor_side));
            info!(
                "[CARRIER_CAPTURE] {} boarded and captured by {:?} from {:?}; warehouse aircraft transferred intact",
                obj_name, captor_side, old_owner
            );
        }

        // Clear capture_progress for carriers no longer being contested (with grace period)
        self.ephemeral.capture_progress.retain(|oid, entry| {
            in_zone_oids.contains(oid) || (now - entry.2).num_seconds() < 10
        });

        // --- Pass 3: keep a disabled carrier's ownership in sync with its
        // linked naval base, whichever order the two fall in ---
        // Direct boarding (above) handles "carrier already disabled, then
        // boarded." This handles both remaining orderings: the naval base
        // falls first while the carrier is still active (nothing to do
        // until logi hits 0, then this catches it the same tick), and the
        // naval base falls after the carrier's already disabled (this
        // catches it next tick since it re-checks current state every
        // tick, not just at the moment the naval base capture happens).
        let mut naval_synced: SmallVec<[(ObjectiveId, Side, Side); 4]> = smallvec![];
        for (cg_id, cg_obj) in &self.persisted.objectives {
            let ObjectiveKind::CarrierGroup { parent_naval_base: Some(nb_id), .. } =
                &cg_obj.kind
            else {
                continue;
            };
            if cg_obj.logi > 0 {
                continue; // still operational -- naval base capture alone doesn't take it
            }
            let Ok(nb_obj) = objective!(self, nb_id) else {
                continue;
            };
            if nb_obj.owner == Side::Neutral || nb_obj.owner == cg_obj.owner {
                continue;
            }
            naval_synced.push((*cg_id, cg_obj.owner, nb_obj.owner));
        }
        for (cg_id, old_owner, new_owner) in naval_synced {
            match self.flip_carrier_group_owner(lua, idx, now, cg_id, new_owner) {
                Ok(_) => {
                    let cg = objective!(self, cg_id)?;
                    let cg_name = cg.name.clone();
                    self.ephemeral.create_objective_markup(&self.persisted, cg);
                    self.ephemeral.stat(Stat::Capture {
                        id: cg_id,
                        side: new_owner,
                        by: smallvec![],
                    });
                    self.ephemeral.dirty();
                    info!(
                        "[CARRIER_CAPTURE] {} auto-captured by {:?} from {:?} \
                         (disabled and its naval base is enemy-owned)",
                        cg_name, new_owner, old_owner
                    );
                    actually_captured.push((cg_id, old_owner, new_owner));
                }
                Err(e) => error!(
                    "failed to sync carrier {:?} to its naval base's owner: {:?}",
                    cg_id, e
                ),
            }
        }

        Ok(actually_captured)
    }
}

/// The room a formation needs, its ships `out` metres from its middle: a
/// fifth again, so the escorts aren't on the beach.
fn ships_room(out: impl Iterator<Item = f64>) -> f64 {
    (out.fold(0., f64::max) * 1.2).max(crate::sea::SHIP_ROOM_M)
}

/// Where ship group `g`'s first living ship is, and the room they all need.
fn ships_at(
    persisted: &super::persisted::Persisted,
    g: &SpawnedGroup,
) -> Option<(Vector2, f64)> {
    let mut afloat =
        g.units.into_iter().filter_map(|u| persisted.units.get(u)).filter(|u| !u.dead);
    let lead = afloat.next()?;
    let room = ships_room(afloat.map(|u| (u.pos - lead.pos).norm()));
    Some((lead.pos, room))
}

/// `Db::carrier_course` for a group on its way into DCS.
pub(super) fn carrier_course(
    lua: MizLua,
    persisted: &super::persisted::Persisted,
    g: &SpawnedGroup,
    to: Vector2,
) -> Option<Vec<Vector2>> {
    let (from, room) = ships_at(persisted, g)?;
    crate::sea::route(lua, from, to, room)
}

/// A squad a player bought and carried in, as opposed to an AI assault
/// squad (the all-zero ucid) or a dismount from a destroyed vehicle. These
/// outlast a consolidation hold, see `Db::check_capture_hold`.
fn player_squad(origin: &DeployKind) -> bool {
    matches!(origin, DeployKind::Troop { player, .. } if *player != Ucid::default())
}

/// The side's "consolidated" line: `removed` AI squads were absorbed by the
/// garrison, `kept` player squads were released to be picked up again.
fn consolidated_msg(name: &str, removed: usize, kept: usize) -> CompactString {
    match (removed > 0, kept > 0) {
        (false, false) => format_compact!("{name} consolidated -- garrison moving in"),
        (true, false) => format_compact!(
            "{name} consolidated -- garrison moving in, assault troops stood down"
        ),
        (false, true) => format_compact!(
            "{name} consolidated -- garrison moving in; the player squads holding it can be \
             picked up again"
        ),
        (true, true) => format_compact!(
            "{name} consolidated -- garrison moving in, AI assault troops stood down; the \
             player squads holding it can be picked up again"
        ),
    }
}

/// Whether a squad with `alive` of its `total` soldiers left is a remnant
/// that no longer threatens a base: `pct`% of its strength or less. `pct` 0
/// never makes one.
fn squad_is_remnant(alive: usize, total: usize, pct: u8) -> bool {
    pct > 0 && total > 0 && alive * 100 <= total * pct as usize
}

/// How often `sweep_ghost_ships` looks for carrier ships the db has lost.
const GHOST_SHIP_SWEEP_SECS: i64 = 300;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum GhostShipStep {
    Keep,
    Watch,
    Remove,
}

/// What a ghost-ship sweep does with one carrier-template ship in DCS:
/// leave a tracked one, watch an untracked one the first time and remove it
/// the second.
fn ghost_ship_step(tracked: bool, seen_last_sweep: bool) -> GhostShipStep {
    match (tracked, seen_last_sweep) {
        (true, _) => GhostShipStep::Keep,
        (false, false) => GhostShipStep::Watch,
        (false, true) => GhostShipStep::Remove,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_squad_at_half_strength_or_less_stops_threatening() {
        // Zobrist's case: a 4-man squad down to 1 or 2 men
        assert!(squad_is_remnant(1, 4, 50));
        assert!(squad_is_remnant(2, 4, 50));
        // more than half left: still a threat
        assert!(!squad_is_remnant(3, 4, 50));
        assert!(!squad_is_remnant(4, 4, 50));
        // a lone soldier who was always alone is a whole squad
        assert!(!squad_is_remnant(1, 1, 50));
        assert!(squad_is_remnant(1, 2, 50));
        // 0 turns it off
        assert!(!squad_is_remnant(1, 10, 0));
        assert!(!squad_is_remnant(0, 0, 50));
    }

    /// A squad of `alive` living and `dead` dead soldiers of `side`, every
    /// one of them in the set the threat check reads.
    fn squad(
        db: &mut Db,
        side: Side,
        alive: usize,
        dead: usize,
        infantry: bool,
    ) -> Vec<UnitId> {
        let gid = GroupId::new();
        let tag = if infantry { UnitTag::Infantry } else { UnitTag::Armor };
        let mut units = crate::db::SetS::new();
        let mut out = vec![];
        for i in 0..alive + dead {
            let uid = UnitId::new();
            let name: String = format!("sq-{gid}-{i}").into();
            db.persisted.units.insert_cow(
                uid,
                SpawnedUnit {
                    name: name.clone(),
                    id: uid,
                    group: gid,
                    side,
                    typ: bfprotocols::cfg::Vehicle("Soldier M4".into()),
                    tags: bfprotocols::cfg::UnitTags(tag.into()),
                    template_name: name.clone(),
                    spawn_pos: Vector2::new(0., 0.),
                    spawn_heading: 0.,
                    spawn_position: dcso3::Position3::default(),
                    pos: Vector2::new(0., 0.),
                    heading: 0.,
                    position: dcso3::Position3::default(),
                    dead: i >= alive,
                    moved: None,
                    airborne_velocity: None,
                },
            );
            units.insert_cow(uid);
            db.ephemeral.units_potentially_close_to_enemies.insert(uid);
            out.push(uid);
        }
        let name: String = format!("sq-{gid}").into();
        db.persisted.groups.insert_cow(
            gid,
            SpawnedGroup {
                id: gid,
                name: name.clone(),
                template_name: name,
                side,
                kind: Some(dcso3::group::GroupCategory::Ground),
                class: ObjGroupClass::Other,
                origin: DeployKind::Objective { origin: ObjectiveId::from(1) },
                units,
                tags: bfprotocols::cfg::UnitTags(tag.into()),
                kills: 0,
            },
        );
        out
    }

    #[test]
    fn remnant_soldiers_are_left_out_of_the_threat() {
        let mut db = Db::default();
        let whole = squad(&mut db, Side::Red, 4, 0, true);
        let worn = squad(&mut db, Side::Red, 3, 1, true);
        let remnant = squad(&mut db, Side::Red, 2, 6, true);
        let tank = squad(&mut db, Side::Red, 1, 3, false);
        let r = db.threat_remnants();
        assert!(whole.iter().all(|u| !r.contains(u)));
        assert!(worn.iter().all(|u| !r.contains(u)));
        // the two living soldiers of an 8-man squad; the dead aren't listed
        assert_eq!(remnant.iter().filter(|u| r.contains(u)).count(), 2);
        // vehicles are never remnants
        assert!(tank.iter().all(|u| !r.contains(u)));
        // threat_remnant_pct 0: every soldier threatens again
        let mut cfg = (*db.ephemeral.cfg).clone();
        cfg.threat_remnant_pct = 0;
        db.ephemeral.cfg = Arc::new(cfg);
        assert!(db.threat_remnants().is_empty());
    }

    #[test]
    fn an_untracked_carrier_ship_goes_on_the_second_sweep() {
        // a ship the db holds alive: never touched
        assert_eq!(ghost_ship_step(true, false), GhostShipStep::Keep);
        assert_eq!(ghost_ship_step(true, true), GhostShipStep::Keep);
        // the db lost it (dead, or never registered): watched once, then
        // removed if it's still there five minutes later
        assert_eq!(ghost_ship_step(false, false), GhostShipStep::Watch);
        assert_eq!(ghost_ship_step(false, true), GhostShipStep::Remove);
    }

    fn troop_origin(player: Ucid) -> DeployKind {
        let spec = bfprotocols::cfg::Cfg::default()
            .troops
            .into_values()
            .flatten()
            .next()
            .expect("the default config has troops");
        DeployKind::Troop {
            player,
            origin: None,
            moved_by: None,
            spec,
            cost_fraction: 1.,
            jtac: None,
        }
    }

    #[test]
    fn only_player_squads_outlast_consolidation() {
        let ucid: Ucid = "0123456789abcdef0123456789abcdef".parse().unwrap();
        assert!(player_squad(&troop_origin(ucid)));
        // The all-zero ucid is an AI squad.
        assert!(!player_squad(&troop_origin(Ucid::default())));
        assert!(!player_squad(&DeployKind::Dismount {
            from_group: GroupId::from(7),
            can_capture: true,
        }));
    }

    #[test]
    fn consolidation_message_says_what_happened_to_the_squads() {
        assert_eq!(
            consolidated_msg("Senaki", 0, 0),
            "Senaki consolidated -- garrison moving in"
        );
        assert_eq!(
            consolidated_msg("Senaki", 2, 0),
            "Senaki consolidated -- garrison moving in, assault troops stood down"
        );
        assert!(consolidated_msg("Senaki", 0, 1).contains("can be picked up again"));
        assert!(
            consolidated_msg("Senaki", 1, 1).contains("AI assault troops stood down")
        );
    }

    #[test]
    fn a_formation_has_room_for_its_widest_ship() {
        assert_eq!(ships_room([500., 2_000., 100.].into_iter()), 2_400.);
        // a ship on her own still keeps off the shore
        assert_eq!(ships_room(std::iter::empty()), crate::sea::SHIP_ROOM_M);
    }

    #[test]
    fn round_over_names_the_winner() {
        assert_eq!(round_over_text(Side::Blue), "ROUND OVER: Blue has won the war!");
        assert_eq!(round_over_text(Side::Red), "ROUND OVER: Red has won the war!");
        assert!(round_over_text(Side::Neutral).contains("draw"));
    }

    #[test]
    fn countdown_announces_first_check_and_crossings_only() {
        assert!(countdown_announce_due(None, 3000));
        // No threshold between 3000 and 2990.
        assert!(!countdown_announce_due(Some(3000), 2990));
        // Crossing 30 minutes.
        assert!(countdown_announce_due(Some(1805), 1795));
        // Landing exactly on a mark counts once, not again on the next tick.
        assert!(countdown_announce_due(Some(305), 300));
        assert!(!countdown_announce_due(Some(300), 290));
        // Whole hours on a long countdown.
        assert!(countdown_announce_due(Some(7205), 7195));
        assert!(!countdown_announce_due(Some(7195), 7185));
        assert!(countdown_announce_due(Some(3601), 3599));
        // The last seconds.
        assert!(countdown_announce_due(Some(11), 9));
        assert!(!countdown_announce_due(Some(9), 8));
    }

    #[test]
    fn countdown_format() {
        assert_eq!(fmt_countdown(3900).as_str(), "1h 05m");
        assert_eq!(fmt_countdown(750).as_str(), "12m 30s");
        assert_eq!(fmt_countdown(45).as_str(), "45s");
        assert_eq!(fmt_countdown(-5).as_str(), "0s");
    }

    #[test]
    fn map_owned_counts_owned_objectives_only() {
        // Neutral no longer counts for anybody: 50 Blue + 45 Neutral used to
        // be a Blue win at 0.95.
        assert_eq!(map_owned_winner(50, 5, 100, 0.95), None);
        assert_eq!(map_owned_winner(95, 0, 100, 0.95), Some(Side::Blue));
        assert_eq!(map_owned_winner(3, 96, 100, 0.95), Some(Side::Red));
        // Both meet a low threshold: tie, nobody wins (Blue is no longer
        // favoured by being checked first).
        assert_eq!(map_owned_winner(50, 50, 100, 0.5), None);
        assert_eq!(map_owned_winner(0, 0, 0, 0.95), None);
    }

    #[test]
    fn rear_area_is_out_of_reach_of_every_enemy_held_objective() {
        let p = |x: f64| na::Point2::new(x, 0.);
        let held =
            [(Side::Blue, p(0.)), (Side::Blue, p(5_000.)), (Side::Red, p(60_000.))];
        let reach = 40_000f64.powi(2);
        // Blue's own bases don't count, Red's is 60 km out.
        assert!(in_rear_area(&held, Side::Blue, p(0.), reach));
        // 25 km from Red's base: front line.
        assert!(!in_rear_area(&held, Side::Blue, p(35_000.), reach));
        // Red's base sees Blue's at 55 km: rear for Red too, at this reach.
        assert!(in_rear_area(&held, Side::Red, p(60_000.), reach));
        assert!(!in_rear_area(&held, Side::Red, p(60_000.), 56_000f64.powi(2)));
    }
}
