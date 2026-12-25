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
    Db, Map, MapS, SetS,
    ephemeral::{Equipment, Production},
    objective::Objective,
    persisted::Persisted,
};
use crate::{Task, admin::WarehouseKind, group, maybe, objective, objective_mut};
use anyhow::{Context, Result, anyhow, bail};
use bfprotocols::{
    cfg::{
        ItemKind, MATERIEL_ITEM, ProductionScalingConfig, SupplyClass,
        UNLIMITED_CAPACITY, UnitTag, Vehicle, classify_item, is_model_only_item,
    },
    db::group::GroupId,
    db::objective::{ObjectiveId, ObjectiveKind},
    perf::{Perf, PerfInner},
    stats::Stat,
};
use chrono::{Duration, prelude::*};
use compact_str::{CompactString, format_compact};
use dcso3::{
    LuaVec2, MizLua, String, Vector2,
    airbase::Airbase,
    coalition::Side,
    land::Land,
    object::DcsObject,
    perf::record_perf,
    warehouse::{self, LiquidType},
    world::World,
};
use fxhash::FxHashMap;
use log::{debug, error, info, warn};
use serde_derive::{Deserialize, Serialize};
use smallvec::{SmallVec, smallvec};
use std::{
    cmp::{max, min},
    collections::hash_map::Entry,
    mem,
    ops::{AddAssign, SubAssign},
    sync::Arc,
};
use tokio::sync::mpsc::UnboundedSender;

#[derive(Debug, Clone, Default)]
pub enum LogiStage {
    Complete {
        last_tick: DateTime<Utc>,
    },
    SyncFromWarehouses {
        objectives: SmallVec<[ObjectiveId; 128]>,
    },
    SyncToWarehouses {
        objectives: SmallVec<[ObjectiveId; 128]>,
    },
    ExecuteTransfers {
        transfers: Vec<Transfer>,
    },
    // Transports are polled every step, independently of the stage machine
    // (see `Db::manage_transports`), not in stages of their own.
    #[default]
    Init,
}

/// Which kind of transport a ledger entry / route id belongs to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TransportKind {
    Convoy,
    Air,
    Sea,
    Helo,
}

/// How a transport's trip ended, which decides where its cargo goes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TransportEnd {
    /// Arrived: the destination gets the load.
    Delivered,
    /// Destroyed en route: the load is gone.
    Lost,
    /// Can never arrive (timed out, destination gone): back to the origin.
    Returned,
}

#[derive(Debug, Clone, Copy, Default, Serialize, Deserialize)]
pub struct Inventory {
    pub stored: u32,
    pub capacity: u32,
    /// Net change the campaign model has made to `stored` (production,
    /// transfers, deliveries, repair draws -- everything that goes through
    /// the methods below) that the DCS warehouse hasn't been told about yet.
    ///
    /// The model and DCS both move stock between syncs: DCS when ground crews
    /// rearm and refuel, the model when supply arrives. Pushing the model
    /// wholesale reverted everything DCS had spent since the last read, and
    /// reading DCS wholesale threw away every delivery since the last push.
    /// `reconcile_warehouse` applies this delta on top of a fresh DCS read
    /// instead, so neither side's changes are lost.
    #[serde(skip)]
    pub(super) unsynced: i64,
    /// Whether this entry has been reconciled with its DCS warehouse since
    /// the last mission load / capture / re-init. Until it has, the model is
    /// authoritative and gets pushed as-is (the old SyncTo behaviour).
    #[serde(skip)]
    pub(super) dcs_known: bool,
}

impl Inventory {
    pub fn percent(&self) -> Option<u8> {
        if self.capacity == 0 {
            None
        } else {
            let stored: f32 = self.stored as f32;
            let capacity: f32 = self.capacity as f32;
            Some(min(100, ((stored / capacity) * 100.) as u32) as u8)
        }
    }

    fn note_change(&mut self, before: u32) {
        self.unsynced = self.unsynced.saturating_add(self.stored as i64 - before as i64);
    }

    pub fn reduce(&mut self, percent: f32) -> u32 {
        if self.stored == 0 {
            0
        } else {
            let before = self.stored;
            let taken = min(self.stored, max(1, (self.stored as f32 * percent) as u32));
            self.stored -= taken;
            self.note_change(before);
            taken
        }
    }

    /// Add up to `amount`, never past capacity. Returns how much fit.
    pub fn credit(&mut self, amount: u32) -> u32 {
        let before = self.stored;
        let accepted = min(amount, self.capacity.saturating_sub(self.stored));
        self.stored += accepted;
        self.note_change(before);
        accepted
    }

    /// Take up to `amount`, never below zero. Returns how much was taken.
    /// This is a raw `stored -= amount` everywhere else in the file's history,
    /// and release builds have no overflow checks: one load sized bigger than
    /// the stock left a warehouse holding four billion of something.
    pub fn debit(&mut self, amount: u32) -> u32 {
        let before = self.stored;
        let taken = min(amount, self.stored);
        self.stored -= taken;
        self.note_change(before);
        taken
    }
}

impl AddAssign<u32> for Inventory {
    fn add_assign(&mut self, rhs: u32) {
        let before = self.stored;
        self.stored = min(self.stored.saturating_add(rhs), self.capacity);
        self.note_change(before);
    }
}

impl SubAssign<u32> for Inventory {
    fn sub_assign(&mut self, rhs: u32) {
        self.debit(rhs);
    }
}

/// The count to write into DCS when the model is authoritative for an entry.
/// Never above capacity, and never an obviously wrapped value -- a model
/// entry that underflowed somewhere used to be pushed straight into the DCS
/// warehouse, handing a base billions of a store.
fn push_value(inv: &Inventory) -> u32 {
    if inv.capacity > 0 {
        min(inv.stored, inv.capacity)
    } else if inv.stored > UNLIMITED_CAPACITY {
        0
    } else {
        inv.stored
    }
}

/// What an entry should hold once the model and the DCS warehouse (which
/// currently reports `dcs`) are reconciled: DCS's own count with the model's
/// unsynced changes applied on top, inside [0, capacity]. An entry DCS
/// hasn't been reconciled with yet is pushed from the model.
fn reconciled_stock(inv: &Inventory, dcs: u32) -> u32 {
    if inv.dcs_known {
        (dcs as i64).saturating_add(inv.unsynced).clamp(0, inv.capacity as i64) as u32
    } else {
        push_value(inv)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
enum TransferItem {
    Equipment(String),
    Liquid(LiquidType),
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Transfer {
    source: ObjectiveId,
    target: ObjectiveId,
    amount: u32,
    item: TransferItem,
}

impl Transfer {
    /// Units of the item this transfer moves.
    pub fn amount(&self) -> u32 {
        self.amount
    }

    fn with_amount(&self, amount: u32) -> Transfer {
        Transfer { amount, ..self.clone() }
    }

    /// Take up to `amount` of this transfer's item out of `oid`'s warehouse.
    /// Never wraps: a source holding less than the load gives what it has
    /// (this was a raw `stored -= amount`). Returns what was actually taken.
    fn take(
        &self,
        db: &mut Persisted,
        to_bg: &Option<UnboundedSender<Task>>,
        oid: ObjectiveId,
        amount: u32,
    ) -> Result<u32> {
        let obj = db
            .objectives
            .get_mut_cow(&oid)
            .ok_or_else(|| anyhow!("no such objective {:?}", oid))?;
        let id = obj.id;
        match &self.item {
            TransferItem::Equipment(name) => {
                let Some(inv) = obj.warehouse.equipment.get_mut_cow(name) else {
                    return Ok(0);
                };
                let taken = inv.debit(amount);
                if let Some(to_bg) = to_bg.as_ref() {
                    let _ = to_bg.send(Task::Stat(Stat::EquipmentInventory {
                        id,
                        item: name.clone(),
                        amount: inv.stored,
                    }));
                }
                Ok(taken)
            }
            TransferItem::Liquid(name) => {
                let Some(inv) = obj.warehouse.liquids.get_mut_cow(name) else {
                    return Ok(0);
                };
                let taken = inv.debit(amount);
                if let Some(to_bg) = to_bg.as_ref() {
                    let _ = to_bg.send(Task::Stat(Stat::LiquidInventory {
                        id,
                        item: *name,
                        amount: inv.stored,
                    }));
                }
                Ok(taken)
            }
        }
    }

    /// Put up to `amount` of this transfer's item into `oid`'s warehouse,
    /// through the capacity clamp (the old credit was a raw `stored +=` that
    /// skipped it). `init_capacity` sizes an entry the objective doesn't
    /// stock yet. Returns what fit.
    fn give(
        &self,
        db: &mut Persisted,
        to_bg: &Option<UnboundedSender<Task>>,
        oid: ObjectiveId,
        amount: u32,
        init_capacity: u32,
    ) -> Result<u32> {
        let obj = db
            .objectives
            .get_mut_cow(&oid)
            .ok_or_else(|| anyhow!("no such objective {:?}", oid))?;
        let id = obj.id;
        match &self.item {
            TransferItem::Equipment(name) => {
                let inv = obj.warehouse.equipment.get_or_default_cow(name.clone());
                if inv.capacity == 0 {
                    inv.capacity = init_capacity;
                }
                let accepted = inv.credit(amount);
                if let Some(to_bg) = to_bg.as_ref() {
                    let _ = to_bg.send(Task::Stat(Stat::EquipmentInventory {
                        id,
                        item: name.clone(),
                        amount: inv.stored,
                    }));
                }
                Ok(accepted)
            }
            TransferItem::Liquid(name) => {
                let inv = obj.warehouse.liquids.get_or_default_cow(*name);
                if inv.capacity == 0 {
                    inv.capacity = init_capacity;
                }
                let accepted = inv.credit(amount);
                if let Some(to_bg) = to_bg.as_ref() {
                    let _ = to_bg.send(Task::Stat(Stat::LiquidInventory {
                        id,
                        item: *name,
                        amount: inv.stored,
                    }));
                }
                Ok(accepted)
            }
        }
    }
}

/// Cargo that has been debited from a source objective and handed to an
/// in-flight convoy / air route / sea route / helo, but has not been
/// delivered yet. It exists nowhere else while it is on the road: the
/// origin has already been debited and the destination is credited only on
/// arrival. A load that is shot up is simply gone; one that can never arrive
/// (timed out, destination changed hands, mission restarted) goes back to
/// the origin.
///
/// The route structs themselves live in ephemeral state, because their DCS
/// groups die with the mission -- so without this ledger every server
/// restart silently destroyed whatever happened to be on the road at the
/// time. `reconcile_pending_cargo` refunds anything still outstanding at
/// load.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PendingCargo {
    /// Objective the cargo was taken out of.
    pub origin: ObjectiveId,
    /// Objective it is on its way to.
    pub destination: ObjectiveId,
    /// The transfers credited to `destination` if it arrives, sized to what
    /// was actually taken out of `origin`.
    pub transfers: Vec<Transfer>,
    /// When it left. Also drives the in-transit timeout.
    pub departed: DateTime<Utc>,
    /// Side that owns the load, so a delivery to (or refund into) a base
    /// that changed hands meanwhile doesn't gift it to the enemy.
    #[serde(default)]
    pub side: Option<Side>,
    /// The transport's group, so a restart can clean it out of the save
    /// (these groups are never respawned, they just accumulated).
    #[serde(default)]
    pub group: Option<GroupId>,
    /// Set on loads escrowed as "debit at departure, credit on arrival".
    /// Entries written before that change had ALREADY been credited to the
    /// destination when they left (the escrow ran the full transfer and the
    /// arrival ran it again), so refunding one at load would mint it a
    /// second time; `reconcile_pending_cargo` just drops those.
    #[serde(default)]
    pub credit_on_arrival: bool,
}

// ============================================================================
// CONVOY SYSTEM
// ============================================================================

/// Unique convoy identifier
pub type ConvoyId = CompactString;

/// What type of supplies the convoy carries
#[derive(Debug, Clone, Copy, Serialize, Deserialize, PartialEq, Eq)]
pub enum ConvoyCargoType {
    Fuel,
    Weapons,
    /// Auto-dispatched convoy carrying a mix of whatever the hub has available.
    Mixed,
}

/// The route a ground convoy drives from `from` to `to`: along the road
/// network when DCS can find a path (decimated to sparse "On Road" points),
/// straight across country when it can't. `label` names the convoy in the
/// log.
pub(crate) fn road_route(
    land: &dcso3::land::Land,
    from: Vector2,
    to: Vector2,
    speed_mps: f64,
    label: &str,
) -> Result<Vec<dcso3::controller::MissionPoint>> {
    use dcso3::LuaVec2;
    use dcso3::controller::{
        ActionTyp, AltType, MissionPoint, PointType, Task, VehicleFormation,
    };
    let origin_alt = land.get_height(LuaVec2(from))?;
    let dest_alt = land.get_height(LuaVec2(to))?;

    // Build route using road pathfinding when available
    let mut route_points = Vec::new();

    // Start point
    route_points.push(MissionPoint {
        action: Some(ActionTyp::Ground(VehicleFormation::OnRoad)),
        airdrome_id: None,
        helipad: None,
        typ: PointType::TurningPoint,
        link_unit: None,
        pos: LuaVec2(from),
        alt: origin_alt,
        alt_typ: Some(AltType::BARO),
        time_re_fu_ar: None,
        eta: Some(dcso3::Time(0.)),
        eta_locked: Some(true),
        speed: speed_mps,
        speed_locked: Some(true),
        name: None,
        task: Box::new(Task::ComboTask(vec![])),
    });

    // Try to find road path for intermediate waypoints
    match land.find_path_on_roads(dcso3::land::RoadType::Road, LuaVec2(from), LuaVec2(to))
    {
        Ok(path) => {
            // DCS's findPathOnRoads returns the raw road polyline -- often
            // thousands of vertices. A route that big chokes the group AI
            // (it just sits at the origin). Decimate to a waypoint roughly
            // every 3 km (and hard-cap the count); "On Road" formation makes
            // DCS follow the actual road between the sparse points anyway.
            const MIN_SPACING_M: f64 = 3000.0;
            const MAX_WAYPOINTS: usize = 60;
            let pts: Vec<LuaVec2> = path.into_iter().filter_map(|wp| wp.ok()).collect();
            let mut last_kept: Option<LuaVec2> = None;
            let mut wp_count = 0;
            for (i, wp) in pts.iter().enumerate() {
                let far_enough = last_kept
                    .map(|lk| na::distance(&lk.0.into(), &wp.0.into()) >= MIN_SPACING_M)
                    .unwrap_or(true);
                // always keep the last polyline point so we actually reach
                // the road exit nearest the destination
                let is_last = i + 1 == pts.len();
                if (far_enough || is_last) && wp_count < MAX_WAYPOINTS {
                    let alt = land.get_height(*wp).unwrap_or(0.0);
                    route_points.push(MissionPoint {
                        action: Some(ActionTyp::Ground(VehicleFormation::OnRoad)),
                        airdrome_id: None,
                        helipad: None,
                        typ: PointType::TurningPoint,
                        link_unit: None,
                        pos: *wp,
                        alt,
                        alt_typ: Some(AltType::BARO),
                        time_re_fu_ar: None,
                        eta: None,
                        eta_locked: None,
                        speed: speed_mps,
                        speed_locked: None,
                        name: None,
                        task: Box::new(Task::ComboTask(vec![])),
                    });
                    last_kept = Some(*wp);
                    wp_count += 1;
                }
            }
            if wp_count > 0 {
                info!(
                    "{} using road path: {} raw pts -> {} waypoints",
                    label,
                    pts.len(),
                    wp_count
                );
            }
        }
        Err(e) => {
            // Was debug, so the log never said why a convoy crawled
            // cross-country and timed out.
            warn!(
                "{}: no road path ({}), driving a straight line cross-country",
                label, e
            );
        }
    }

    // Destination point (always added as final waypoint)
    route_points.push(MissionPoint {
        action: Some(ActionTyp::Ground(VehicleFormation::OnRoad)),
        airdrome_id: None,
        helipad: None,
        typ: PointType::TurningPoint,
        link_unit: None,
        pos: LuaVec2(to),
        alt: dest_alt,
        alt_typ: Some(AltType::BARO),
        time_re_fu_ar: None,
        eta: None,
        eta_locked: None,
        speed: speed_mps,
        speed_locked: None,
        name: None,
        task: Box::new(Task::ComboTask(vec![])),
    });
    Ok(route_points)
}

/// A convoy whose lead truck has moved less than this...
const STALL_MOVE_M: f64 = 150.;
/// ...for this long is stuck, not slow.
const STALL_SECS: i64 = 300;
/// Re-routes before a stuck convoy is sent home: the first on a fresh road
/// route, the second straight across country around whatever blocks the road.
/// How long a road a convoy got stuck on stays closed to convoys.
const IMPASSABLE_ROAD_HOURS: i64 = 3;
const MAX_REROUTES: u8 = 2;
/// A convoy that stalls this close to its destination has reached the end of
/// the road there; count it as delivered.
const STALL_ARRIVED_M: f64 = 1500.;

/// Whether a convoy at `pos` has stalled: it has not moved `STALL_MOVE_M`
/// from `anchor` in `STALL_SECS`. Real progress moves the anchor.
fn convoy_stalled(
    anchor: &mut Option<Vector2>,
    moved_at: &mut Option<DateTime<Utc>>,
    pos: Vector2,
    now: DateTime<Utc>,
) -> bool {
    convoy_stalled_for(anchor, moved_at, pos, now, STALL_SECS)
}

/// A ship that hasn't moved `STALL_MOVE_M` in this long is aground. Longer
/// than a road convoy's: ships are slow to get under way.
const SEA_STALL_SECS: i64 = 600;
/// A ship stuck this close to its anchorage unloads there.
const SEA_STALL_ARRIVED_M: f64 = 3_000.;

/// What becomes of a ship stuck `left` metres from its anchorage.
fn sea_stall_end(left: f64) -> TransportEnd {
    if left <= SEA_STALL_ARRIVED_M {
        TransportEnd::Delivered
    } else {
        TransportEnd::Returned
    }
}

/// `convoy_stalled` with its own quiet time.
fn convoy_stalled_for(
    anchor: &mut Option<Vector2>,
    moved_at: &mut Option<DateTime<Utc>>,
    pos: Vector2,
    now: DateTime<Utc>,
    secs: i64,
) -> bool {
    let from = *anchor.get_or_insert(pos);
    let since = *moved_at.get_or_insert(now);
    if (pos - from).norm() >= STALL_MOVE_M {
        *anchor = Some(pos);
        *moved_at = Some(now);
        false
    } else {
        now - since >= Duration::seconds(secs)
    }
}

/// Drive the last leg of a convoy route off the road. An "On Road" final
/// waypoint snaps to the road point nearest the objective, so when the
/// objective's centre is further than `delivery_distance` from any road the
/// convoy parked there, stopped, until the transit timeout recalled it.
fn off_road_last_leg(route: &mut [dcso3::controller::MissionPoint]) {
    use dcso3::controller::{ActionTyp, VehicleFormation};
    if let Some(last) = route.last_mut() {
        last.action = Some(ActionTyp::Ground(VehicleFormation::OffRoad));
    }
}

/// Supply convoys never disperse under fire -- DCS scatters the column off the
/// road and resuming is broken, the trucks often never find the road again --
/// and run alarm state green so a spotted enemy doesn't halt the column.
fn set_convoy_ai(group: &dcso3::group::Group) -> Result<()> {
    use dcso3::controller::{AiOption, AlarmState, GroundOption};
    let con = group.get_controller()?;
    con.set_option(AiOption::Ground(GroundOption::DisperseOnAttack(0)))?;
    con.set_option(AiOption::Ground(GroundOption::AlarmState(AlarmState::Green)))?;
    Ok(())
}

/// Give a stuck convoy a fresh route from where its lead truck is. Re-issuing
/// the route is what gets a DCS column moving again after it wedged (a halt it
/// never resumed from, a wreck on the road); `cross_country` drives it straight
/// at the destination instead, around a blockage the road route would hit again.
fn reroute_convoy(
    lua: MizLua,
    group_name: &str,
    from: Vector2,
    to: Vector2,
    speed_mps: f64,
    cross_country: bool,
    pairs: &FxHashMap<dcso3::String, dcso3::String>,
    label: &str,
) -> Result<()> {
    use dcso3::controller::{ActionTyp, Task, VehicleFormation};
    let group = dcso3::group::Group::get_by_name(lua, group_name)?;
    let land = dcso3::land::Land::singleton(lua)?;
    let mut route = road_route(&land, from, to, speed_mps, label)?;
    if cross_country {
        let (first, last) = (route[0].clone(), route[route.len() - 1].clone());
        route = vec![first, last];
        for p in route.iter_mut() {
            p.action = Some(ActionTyp::Ground(VehicleFormation::OffRoad));
        }
    }
    off_road_last_leg(&mut route);
    set_convoy_ai(&group)?;
    // re-hitch in case the new task drops the trailers; with none this is 0
    if attach_trailers(&group, route.clone(), pairs)? == 0 {
        group
            .get_controller()?
            .set_task(Task::Mission { airborne: Some(false), route })?;
    }
    Ok(())
}

/// Hitch each tractor in `group` to the nearest free trailer it can tow
/// (`pairs`: tractor type -> trailer type), by putting the `AttachTrailer`
/// tasks on the first waypoint of `route` and re-issuing the route. Returns
/// how many were hitched; with none, the group keeps the route it spawned
/// with.
pub(crate) fn attach_trailers(
    group: &dcso3::group::Group,
    mut route: Vec<dcso3::controller::MissionPoint>,
    pairs: &FxHashMap<dcso3::String, dcso3::String>,
) -> Result<usize> {
    use dcso3::controller::Task;
    if pairs.is_empty() || route.is_empty() {
        return Ok(0);
    }
    let units: Vec<(dcso3::env::miz::UnitId, dcso3::String, Vector2)> = group
        .get_units()?
        .into_iter()
        .filter_map(|u| u.ok())
        .filter_map(|u| {
            let p = u.get_point().ok()?;
            Some((u.id().ok()?, u.get_type_name().ok()?, Vector2::new(p.x, p.z)))
        })
        .collect();
    let mut taken = vec![false; units.len()];
    let mut tasks = vec![];
    for (i, (tractor, typ, pos)) in units.iter().enumerate() {
        let Some(trailer_typ) = pairs.get(typ) else { continue };
        let nearest = units
            .iter()
            .enumerate()
            .filter(|(j, (_, t, _))| *j != i && !taken[*j] && t == trailer_typ)
            .min_by(|(_, (_, _, a)), (_, (_, _, b))| {
                (a - pos).norm().total_cmp(&(b - pos).norm())
            })
            .map(|(j, _)| j);
        if let Some(j) = nearest {
            taken[j] = true;
            tasks.push(Task::AttachTrailer {
                tractor: *tractor,
                trailer: units[j].0,
                on_start_mission: true,
            });
        }
    }
    if tasks.is_empty() {
        return Ok(0);
    }
    let n = tasks.len();
    *route[0].task = Task::ComboTask(tasks);
    group.get_controller()?.set_task(Task::Mission { airborne: Some(false), route })?;
    Ok(n)
}

impl ConvoyCargoType {
    pub fn as_str(&self) -> &'static str {
        match self {
            ConvoyCargoType::Fuel => "fuel",
            ConvoyCargoType::Weapons => "weapons",
            ConvoyCargoType::Mixed => "mixed supplies",
        }
    }
}

/// Current state of a supply convoy
#[derive(Debug, Clone, Copy, Serialize, Deserialize, PartialEq, Eq)]
pub enum ConvoyState {
    /// Convoy is in transit to destination
    InTransit,
    /// Convoy successfully reached destination and delivered supplies
    Delivered,
    /// Convoy was destroyed en route, supplies lost
    Destroyed,
}

/// A supply convoy transporting goods between objectives
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SupplyConvoy {
    /// Unique convoy identifier
    pub id: ConvoyId,
    /// DCS group ID for the truck group
    pub group_id: bfprotocols::db::group::GroupId,
    /// Source logistics hub
    pub origin: ObjectiveId,
    /// Destination objective
    pub destination: ObjectiveId,
    /// What supplies are being transported
    pub cargo_type: ConvoyCargoType,
    /// The actual transfers this convoy will execute (can be multiple items)
    pub transfers: Vec<Transfer>,
    /// When convoy spawned
    pub spawn_time: DateTime<Utc>,
    /// Current state
    pub state: ConvoyState,
    /// Side
    pub side: Side,
    /// Last known position (for tracking)
    pub last_pos: Vector2,
    /// When we last checked the convoy status
    pub last_check: DateTime<Utc>,
    /// Road distance of the planned route (metres) and its speed, so the
    /// transit timeout can scale with the trip. A flat `max_transit_minutes`
    /// recalled long road convoys that were still driving (Sept 24: two Red
    /// convoys on a 19-waypoint route timed out at 90 minutes).
    #[serde(default)]
    pub route_m: f64,
    #[serde(default)]
    pub speed_mps: f64,
    /// Stall watchdog: where the lead truck was when it last made real
    /// progress, when that was, and how often the convoy has been re-routed.
    #[serde(default)]
    pub progress_pos: Option<Vector2>,
    #[serde(default)]
    pub moved_at: Option<DateTime<Utc>>,
    #[serde(default)]
    pub reroutes: u8,
    /// Transport AI options applied (see `set_convoy_ai`). Not persisted, so
    /// they are re-applied to a convoy carried over a restart.
    #[serde(skip)]
    pub ai_set: bool,
}

impl SupplyConvoy {
    /// How long this convoy gets before it counts as wedged: the configured
    /// limit, or twice the time the planned route takes at convoy speed plus
    /// 15 minutes, whichever is longer.
    pub fn max_transit(&self, configured: Duration) -> Duration {
        if configured <= Duration::zero() || self.speed_mps <= 0. || self.route_m <= 0. {
            return configured;
        }
        let expected =
            Duration::seconds((self.route_m / self.speed_mps * 2.) as i64 + 15 * 60);
        max(configured, expected)
    }

    /// Check if convoy is still alive by checking if group exists in DCS
    pub fn check_status(&mut self, lua: MizLua, group_name: &str) -> ConvoyState {
        use dcso3::group::Group;

        match Group::get_by_name(lua, group_name) {
            Ok(group) => {
                match group.get_units() {
                    Ok(units) => {
                        if units.is_empty() {
                            // No units left - destroyed
                            self.state = ConvoyState::Destroyed;
                            ConvoyState::Destroyed
                        } else {
                            // Update last known position
                            if let Ok(unit) = units.get(1)
                                && let Ok(pos) = unit.get_point()
                            {
                                self.last_pos = Vector2::new(pos.x, pos.z);
                            }
                            self.state
                        }
                    }
                    Err(_) => {
                        // Can't get units - assume destroyed
                        self.state = ConvoyState::Destroyed;
                        ConvoyState::Destroyed
                    }
                }
            }
            Err(_) => {
                // Group doesn't exist anymore - destroyed
                self.state = ConvoyState::Destroyed;
                ConvoyState::Destroyed
            }
        }
    }

    /// Check if convoy has reached destination
    pub fn check_delivery(
        &mut self,
        destination_pos: Vector2,
        delivery_distance: f64,
    ) -> bool {
        let dist = (self.last_pos - destination_pos).norm();
        if dist <= delivery_distance {
            self.state = ConvoyState::Delivered;
            true
        } else {
            false
        }
    }
}

/// Unique identifier for air and sea logistics routes
pub type LogiRouteId = CompactString;

/// Current state of an air or sea logistics route
#[derive(Debug, Clone, Copy, Serialize, Deserialize, PartialEq, Eq)]
pub enum LogiRouteState {
    InTransit,
    Delivered,
    Destroyed,
}

/// An AI cargo aircraft flying supplies from a logistics hub to a destination objective
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AirLogisticsRoute {
    pub id: LogiRouteId,
    pub group_id: bfprotocols::db::group::GroupId,
    pub origin: ObjectiveId,
    pub destination: ObjectiveId,
    pub cargo_type: ConvoyCargoType,
    pub transfers: Vec<Transfer>,
    pub spawn_time: DateTime<Utc>,
    pub state: LogiRouteState,
    pub side: Side,
    pub last_pos: Vector2,
    pub last_check: DateTime<Utc>,
}

impl AirLogisticsRoute {
    pub fn check_status(&mut self, lua: MizLua, group_name: &str) -> LogiRouteState {
        use dcso3::group::Group;
        match Group::get_by_name(lua, group_name) {
            Ok(group) => match group.get_units() {
                Ok(units) => {
                    if units.is_empty() {
                        self.state = LogiRouteState::Destroyed;
                        LogiRouteState::Destroyed
                    } else {
                        if let Ok(unit) = units.get(1)
                            && let Ok(pos) = unit.get_point()
                        {
                            self.last_pos = Vector2::new(pos.x, pos.z);
                        }
                        self.state
                    }
                }
                Err(_) => {
                    self.state = LogiRouteState::Destroyed;
                    LogiRouteState::Destroyed
                }
            },
            Err(_) => {
                self.state = LogiRouteState::Destroyed;
                LogiRouteState::Destroyed
            }
        }
    }

    pub fn check_delivery(
        &mut self,
        destination_pos: Vector2,
        delivery_distance: f64,
    ) -> bool {
        let dist = (self.last_pos - destination_pos).norm();
        if dist <= delivery_distance {
            self.state = LogiRouteState::Delivered;
            true
        } else {
            false
        }
    }
}

/// An AI ship transporting supplies from a naval base to a carrier group
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SeaLogisticsRoute {
    pub id: LogiRouteId,
    pub group_id: bfprotocols::db::group::GroupId,
    pub origin: ObjectiveId,
    pub destination: ObjectiveId,
    pub cargo_type: ConvoyCargoType,
    pub transfers: Vec<Transfer>,
    pub spawn_time: DateTime<Utc>,
    pub state: LogiRouteState,
    pub side: Side,
    pub last_pos: Vector2,
    pub last_check: DateTime<Utc>,
    /// The sea lane it sails, in open water, ending at the anchorage it
    /// unloads at. Empty for a run to a carrier, which unloads at the
    /// carrier.
    #[serde(default)]
    pub path: Vec<Vector2>,
    /// Where the lead ship last made real progress, and when (see
    /// `convoy_stalled`): a ship run aground is called off instead of
    /// sitting there until `max_transit_minutes`.
    #[serde(default)]
    pub stall_anchor: Option<Vector2>,
    #[serde(default)]
    pub stall_since: Option<DateTime<Utc>>,
}

impl SeaLogisticsRoute {
    pub fn check_status(&mut self, lua: MizLua, group_name: &str) -> LogiRouteState {
        use dcso3::group::Group;
        match Group::get_by_name(lua, group_name) {
            Ok(group) => match group.get_units() {
                Ok(units) => {
                    if units.is_empty() {
                        self.state = LogiRouteState::Destroyed;
                        LogiRouteState::Destroyed
                    } else {
                        if let Ok(unit) = units.get(1)
                            && let Ok(pos) = unit.get_point()
                        {
                            self.last_pos = Vector2::new(pos.x, pos.z);
                        }
                        self.state
                    }
                }
                Err(_) => {
                    self.state = LogiRouteState::Destroyed;
                    LogiRouteState::Destroyed
                }
            },
            Err(_) => {
                self.state = LogiRouteState::Destroyed;
                LogiRouteState::Destroyed
            }
        }
    }

    pub fn check_delivery(
        &mut self,
        destination_pos: Vector2,
        delivery_distance: f64,
    ) -> bool {
        let dist = (self.last_pos - destination_pos).norm();
        if dist <= delivery_distance {
            self.state = LogiRouteState::Delivered;
            true
        } else {
            false
        }
    }
}

/// Unique identifier for an AI helo mission (troop insertion / resource
/// delivery).
pub type HeloMissionId = CompactString;

/// Current state of an AI helo mission.
#[derive(Debug, Clone, Copy, Serialize, Deserialize, PartialEq, Eq)]
pub enum HeloMissionState {
    InTransit,
    Delivered,
    Destroyed,
}

/// What an AI helo mission does once it has landed at its destination.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum HeloMissionKind {
    /// Deploy a fresh troop group of the configured type (same spawn path as
    /// the Paratrooper action) once the helo is down.
    TroopInsertion,
    /// Transfer a pre-computed batch of warehouse supply to the destination
    /// once the helo is down.
    ResourceDelivery { transfers: Vec<Transfer> },
    /// Fly to `pos`, set up a Fat Cow around the helo once it is down and
    /// stay with it until `until`, then pack it up and fly home. Run by
    /// `fat_cow::tick_fat_cow_missions`, not `tick_helo_missions`.
    FatCow {
        /// The action that called it, for its `limit`.
        action: String,
        deployable: String,
        pos: Vector2,
        duration_secs: i64,
        /// The FARP, once it is set up.
        farp: Option<ObjectiveId>,
        until: Option<DateTime<Utc>>,
        /// Packed up and on its way home.
        returning: bool,
    },
}

/// Where a helo mission flown to a map point, rather than to an objective,
/// goes and how long it sits there.
pub(super) struct HeloTo {
    pub(super) pos: Vector2,
    pub(super) name: String,
    /// How long it may stay on the ground there, in seconds.
    pub(super) stay_secs: u32,
    /// Fly this template instead of the side's `helo_insertion` one.
    pub(super) template: Option<String>,
}

/// An F10-callable AI helicopter mission: cold-starts from a friendly
/// airbase, flies to and actually lands at the destination, then either
/// deploys troops or hands off supply before despawning. See
/// `Db::call_helo_troop_insertion` / `Db::call_helo_resource_delivery`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HeloMission {
    pub id: HeloMissionId,
    pub group_id: bfprotocols::db::group::GroupId,
    pub kind: HeloMissionKind,
    pub origin: ObjectiveId,
    pub destination: ObjectiveId,
    pub side: Side,
    pub player: dcso3::net::Ucid,
    /// Points charged for the mission when it was called, refunded to
    /// `player` if the helicopter is lost before it delivers.
    pub cost: i32,
    pub spawn_time: DateTime<Utc>,
    pub state: HeloMissionState,
    pub last_pos: Vector2,
    pub last_check: DateTime<Utc>,
    /// Give up past this: the helo sat down somewhere the poll never counts
    /// as delivered, or is orbiting. Without it a stuck mission stayed "in
    /// transit" until the restart, with no troops, no refund and no word.
    #[serde(default)]
    pub deadline: Option<DateTime<Utc>>,
    /// Where it was put on the ground, to tell "never moved" from "taxied
    /// but never lifted" when it doesn't get airborne.
    #[serde(default)]
    pub launch_pos: Option<Vector2>,
    /// First poll that saw it in the air. `None` past the startup limit
    /// means it never got off the ground at all, which is its own failure
    /// with its own message -- not "never made it down" 20 minutes later.
    #[serde(default)]
    pub airborne_at: Option<DateTime<Utc>>,
    /// Fuel fraction (0..1) on the last poll while it was still on the
    /// ground. Zero is the one cause we can name outright: a template with
    /// no fuel in it starts nothing.
    #[serde(default)]
    pub ground_fuel: Option<f32>,
    /// Since when it has hung in a low hover inside the destination zone
    /// without touching down (see `hover_delivery`).
    #[serde(skip)]
    pub low_hover_since: Option<DateTime<Utc>>,
}

/// Lowest a hovering helo counts as down at its destination, metres above
/// the ground, and slowest, metres a second.
const HOVER_DELIVERY_AGL_M: f64 = 15.;
const HOVER_DELIVERY_SPEED_MPS: f64 = 3.;
/// How long such a hover has to last.
const HOVER_DELIVERY_SECS: i64 = 45;

/// Whether a helo `agl` metres up moving at `speed` inside its destination
/// zone has hovered there long enough to count as delivered, tracking when
/// that hover began in `since`. The AI often won't put a helicopter down at
/// a tight spot (a field FARP, a clearing in the trees) and hangs there
/// instead, a few metres up, until it gives up and flies home: what it
/// carries is handed over from the hover, as a sling load or a fast rope
/// would be.
fn hover_delivery(
    since: &mut Option<DateTime<Utc>>,
    agl: f64,
    speed: f64,
    now: DateTime<Utc>,
) -> bool {
    if agl > HOVER_DELIVERY_AGL_M || speed > HOVER_DELIVERY_SPEED_MPS {
        *since = None;
        return false;
    }
    let t = *since.get_or_insert(now);
    now - t >= chrono::Duration::seconds(HOVER_DELIVERY_SECS)
}

/// How long a helo mission may sit on the ground at its launch field before
/// it is called off. An AI cold start runs a few minutes and a Mi-8's is
/// among the longest; a hot start should be off the ground in one.
const HELO_COLD_STARTUP_LIMIT_SECS: i64 = 15 * 60;
const HELO_HOT_STARTUP_LIMIT_SECS: i64 = 5 * 60;

impl HeloMission {
    /// Why a helo that never got airborne didn't, for the player and the log.
    fn never_launched_reason(&self, limit_mins: i64) -> CompactString {
        let moved = self.launch_pos.map(|p| (self.last_pos - p).norm()).unwrap_or(0.);
        match self.ground_fuel {
            Some(f) if f <= 0. => format_compact!(
                "it spawned with empty tanks (its aircraft template has no fuel) and could not start up"
            ),
            _ if moved > 50. => format_compact!(
                "it taxied {moved:.0}m but never lifted off in {limit_mins} min"
            ),
            _ => format_compact!("it never started up and moved off in {limit_mins} min"),
        }
    }

    /// Poll the DCS group: track its position, detect destruction, and
    /// detect "landed and delivered" -- on the ground (`in_air() == false`)
    /// AND within `landing_radius` of `destination_pos`. Distance alone
    /// isn't enough; a helo passing low over the point at cruise speed on
    /// its way somewhere else shouldn't count.
    pub fn poll(
        &mut self,
        lua: MizLua,
        now: DateTime<Utc>,
        group_name: &str,
        destination_pos: Vector2,
        landing_radius: f64,
    ) -> HeloMissionState {
        use dcso3::group::Group;
        match Group::get_by_name(lua, group_name) {
            Ok(group) => match group.get_units() {
                Ok(units) if !units.is_empty() => {
                    if let Ok(unit) = units.get(1) {
                        if let Ok(pos) = unit.get_point() {
                            self.last_pos = Vector2::new(pos.x, pos.z);
                        }
                        // Unknown in-air state is treated as airborne -- never
                        // declare a delivery we aren't sure actually landed.
                        let in_air = unit.in_air().unwrap_or(true);
                        // Only a definite yes counts as having launched; the
                        // unknown-means-airborne default above is about not
                        // faking a delivery, not about proving it flew.
                        if unit.in_air().unwrap_or(false) {
                            self.airborne_at.get_or_insert(now);
                        } else if self.airborne_at.is_none() {
                            self.ground_fuel = unit.get_fuel().ok();
                        }
                        let dist = (self.last_pos - destination_pos).norm();
                        if !in_air {
                            if dist <= landing_radius {
                                self.state = HeloMissionState::Delivered;
                            }
                        } else if dist <= landing_radius
                            && self.airborne_at.is_some()
                            && let (Ok(p), Ok(v), Ok(land)) = (
                                unit.get_point(),
                                unit.get_velocity(),
                                dcso3::land::Land::singleton(lua),
                            )
                        {
                            let ground = land
                                .get_height(dcso3::LuaVec2(Vector2::new(p.x, p.z)))
                                .unwrap_or(p.y);
                            let speed = Vector2::new(v.x, v.z).norm();
                            if hover_delivery(
                                &mut self.low_hover_since,
                                p.y - ground,
                                speed,
                                now,
                            ) {
                                info!(
                                    "[HELO_MISSION] {} hovering {:.0}m up {:.0}m from its destination \
                                     for {}s without landing, delivering from the hover",
                                    self.id,
                                    p.y - ground,
                                    dist,
                                    HOVER_DELIVERY_SECS
                                );
                                self.state = HeloMissionState::Delivered;
                            }
                        } else {
                            self.low_hover_since = None;
                        }
                    }
                    self.state
                }
                _ => {
                    self.state = HeloMissionState::Destroyed;
                    HeloMissionState::Destroyed
                }
            },
            Err(_) => {
                self.state = HeloMissionState::Destroyed;
                HeloMissionState::Destroyed
            }
        }
    }
}

/// A terrain-aware flight plan for an AI helo mission.
///
/// DCS flies the straight line between two waypoints at an interpolated
/// altitude, so the original two-waypoint route -- take off, then a single
/// `Land` point at the objective, both at a fixed cruise altitude -- walked
/// into the first ridge taller than that altitude and the mission was lost
/// en route. The planner samples the terrain and hands back enough waypoints
/// that every leg is flown above the ground underneath it.
pub(super) struct HeloRoutePlan {
    /// Altitude for waypoint 0. Only matters if the ground-start rewrite in
    /// `ephemeral::spawn_group` can't resolve the launch field and the flight
    /// air-starts after all.
    pub(super) departure_alt: f64,
    /// Cruise waypoints between the origin and the final approach, as
    /// (position, BARO altitude in metres). Neither the origin nor the
    /// destination is included.
    pub(super) cruise: SmallVec<[(Vector2, f64); 16]>,
    /// Where to roll out on final, and at what altitude, before the `Land`
    /// waypoint at the objective itself.
    pub(super) approach: (Vector2, f64),
    /// Highest terrain anywhere under the planned track.
    pub(super) peak_terrain: f64,
    /// Set when the planner had to route around high ground rather than fly
    /// straight at the objective.
    pub(super) detoured: bool,
    /// Set when even the best track needs the helo higher than
    /// `max_altitude_m`. The route still climbs over -- flying under a ridge
    /// isn't an option -- but the airframe may not make it.
    pub(super) above_ceiling: bool,
}

/// Highest terrain on the straight line `a`..`b`, sampled at roughly `step`
/// metres and never more than `max_samples` times. The cap matters: the
/// planner runs entirely inside the frame a player calls the mission, and a
/// 150km leg at a fine step would be hundreds of `land.getHeight` calls on
/// its own.
fn leg_peak_terrain(
    land: &dcso3::land::Land,
    a: Vector2,
    b: Vector2,
    step: f64,
    max_samples: usize,
) -> f64 {
    use dcso3::LuaVec2;
    let delta = b - a;
    let d = delta.norm();
    let n = if d <= 1.0 { 1 } else { ((d / step).ceil() as usize).clamp(1, max_samples) };
    let mut peak = f64::MIN;
    for i in 0..=n {
        let p = a + delta * (i as f64 / n as f64);
        peak = peak.max(land.get_height(LuaVec2(p)).unwrap_or(0.));
    }
    peak
}

/// Choose the ground track for a helo mission.
///
/// Normally this is the direct line: a helicopter that climbs and descends
/// with the ground under it gets there by the shortest, most predictable
/// track, and `plan_helo_route`'s altitude profile is what keeps it off the
/// rocks. Only with `lateral_avoidance` on, and only when the direct line
/// carries terrain the helo can't comfortably out-climb, does this search a
/// fan of single-dogleg detours -- a perpendicular offset applied at a few
/// points along the line -- for a track through lower ground, i.e. a valley
/// or the shoulder of a ridge instead of its summit. Nearest-first, so the
/// smallest detour that clears wins, and offsets are capped at a third of the
/// route length so avoiding terrain never doubles the flight time.
fn plan_helo_ground_track(
    land: &dcso3::land::Land,
    origin: Vector2,
    dest: Vector2,
    climbable: f64,
    lateral_avoidance: bool,
) -> (SmallVec<[Vector2; 3]>, f64) {
    const SEARCH_STEP: f64 = 1000.;
    const SEARCH_SAMPLES: usize = 80;
    let direct = leg_peak_terrain(land, origin, dest, SEARCH_STEP, SEARCH_SAMPLES);
    let mut best: (SmallVec<[Vector2; 3]>, f64) = (smallvec![origin, dest], direct);
    let delta = dest - origin;
    let len = delta.norm();
    if !lateral_avoidance || direct <= climbable || len < 1. {
        return best;
    }
    let perp = Vector2::new(-delta.y, delta.x) / len;
    let max_offset = (len / 3.).min(40_000.);
    for frac_offset in [0.2, 0.4, 0.7, 1.0] {
        let offset = max_offset * frac_offset;
        if offset < 2_000. {
            continue;
        }
        for along in [0.5, 0.35, 0.65] {
            for sign in [1., -1.] {
                let mid = origin + delta * along + perp * (offset * sign);
                let peak =
                    leg_peak_terrain(land, origin, mid, SEARCH_STEP, SEARCH_SAMPLES).max(
                        leg_peak_terrain(land, mid, dest, SEARCH_STEP, SEARCH_SAMPLES),
                    );
                if peak < best.1 {
                    best = (smallvec![origin, mid, dest], peak);
                }
                if best.1 <= climbable {
                    return best;
                }
            }
        }
    }
    best
}

/// Plan the whole flight: pick a ground track (straight at the objective
/// unless `lateral_avoidance` says otherwise), then give it an altitude
/// profile that climbs and descends with the ground under it.
///
/// Segments get the highest terrain beneath them, and a waypoint's altitude
/// is the higher of the two segments meeting there plus `terrain_clearance_m`.
/// Since DCS interpolates altitude linearly and both ends of a segment sit at
/// or above that segment's own peak, the line actually flown clears the
/// ground everywhere along it, not merely at the waypoints. Runs of similar
/// terrain are merged, so flat country produces a couple of waypoints and
/// rolling ground produces a waypoint per contour step -- the helo climbs for
/// the ridge and comes back down the far side rather than staying at the
/// height of the highest thing on the route.
///
/// A last pass decides *when* those climbs happen. DCS interpolates altitude
/// across a whole leg, so a ridge at the end of a long flat run would have the
/// helo climbing gently from the moment it took off. Instead each climb is
/// given only the distance it actually needs at a helicopter's climb rate and
/// the leg is flown low until then, and each descent starts promptly once the
/// ground has dropped away rather than gliding down the whole leg.
///
/// With `threats` (see `helo_route`), the ground track is the one the threat
/// planner chose instead, and wherever it runs near a known threat -- and on
/// the final approach -- the profile hugs the ground at `noe_agl_m` instead
/// of `terrain_clearance_m`, cut finer so it can.
pub(super) fn plan_helo_route(
    land: &dcso3::land::Land,
    origin: Vector2,
    dest: Vector2,
    cfg: &bfprotocols::cfg::HeloInsertionCfg,
    threats: Option<&super::helo_route::ProfileHint>,
) -> HeloRoutePlan {
    // Terrain difference within a run that isn't worth a waypoint. This is
    // what sets how closely the profile tracks the ground: every rise or
    // fall bigger than this gets its own climb or descent.
    const MERGE_TOLERANCE: f64 = 100.;
    // However flat it is, put a waypoint in at least this often, so the AI
    // has a route to follow rather than one enormous leg.
    const MAX_MERGED_RUN: f64 = 20_000.;
    // Finest the whole route is ever cut into, keeping the sample count
    // bounded on a long mission. Merging collapses the flat stretches again,
    // so this bounds the sampling, not the waypoint count.
    const MAX_SEGMENTS: usize = 100;
    // What a loaded logistics helicopter will actually manage, used to decide
    // how far out a climb has to begin. Too generous and it climbs early --
    // the thing this exists to stop; too mean and it arrives at the ridge
    // still below it.
    const CLIMB_RATE_MPS: f64 = 6.0;
    const DESCENT_RATE_MPS: f64 = 8.0;
    // The same two, for the stretches flown nap-of-the-earth: every rise
    // worth a tree line gets its own waypoint, and no run is long enough to
    // hide a hill in.
    const NOE_MERGE_TOLERANCE: f64 = 25.;
    const NOE_MAX_RUN: f64 = 3_000.;

    let clearance = cfg.terrain_clearance_m.max(0.);
    let climbable = (cfg.max_altitude_m - clearance).max(0.);
    let (track, direct_peak) = match threats {
        // Already routed around the threats; its peak comes from the finer
        // segment sampling below rather than another pass along every leg.
        Some(h) => (h.track.iter().copied().collect(), f64::MIN),
        None => {
            plan_helo_ground_track(land, origin, dest, climbable, cfg.lateral_avoidance)
        }
    };
    let detoured = threats.is_none() && track.len() > 2;

    // Cut the track into segments: at every track vertex, and at most
    // `step` metres apart within a leg.
    let total_len: f64 = track.windows(2).map(|w| (w[1] - w[0]).norm()).sum();
    let step = cfg.waypoint_spacing_m.max(total_len / MAX_SEGMENTS as f64).max(500.);
    // Legs near a threat are cut finer: a segment's altitude is set by the
    // highest ground anywhere under it, so a 2.5km one can't hug anything.
    let noe_step = (total_len / 200.).max(800.);
    // (position, is a vertex of the ground track)
    let mut bounds: SmallVec<[(Vector2, bool); 64]> = smallvec![(origin, true)];
    for w in track.windows(2) {
        let (a, b) = (w[0], w[1]);
        let d = (b - a).norm();
        let leg_step = match threats {
            Some(h) if h.leg_is_noe(a, b) => step.min(noe_step),
            _ => step,
        };
        let n = ((d / leg_step).ceil() as usize).max(1);
        for i in 1..=n {
            let p = a + (b - a) * (i as f64 / n as f64);
            bounds.push((p, i == n));
        }
    }

    // Whether each segment is flown nap-of-the-earth. All false without
    // threats, which leaves the profile exactly as it always was.
    let noe: SmallVec<[bool; 64]> = bounds
        .windows(2)
        .map(|w| threats.is_some_and(|h| h.is_noe((w[0].0 + w[1].0) / 2.)))
        .collect();

    // Highest terrain under each segment, sampled finer than the segment
    // itself so a narrow ridge between two waypoints still registers. A
    // finer NOE segment is sampled proportionally finer.
    let peaks: SmallVec<[f64; 64]> = bounds
        .windows(2)
        .zip(noe.iter())
        .map(|(w, noe)| {
            let sample =
                if *noe { ((w[1].0 - w[0].0).norm() / 8.).max(50.) } else { step / 8. };
            leg_peak_terrain(land, w[0].0, w[1].0, sample, 16)
        })
        .collect();
    let peak_terrain = if threats.is_some() {
        peaks.iter().copied().fold(f64::MIN, f64::max)
    } else {
        direct_peak
    };

    // Merge consecutive segments of similar height, breaking at track
    // vertices, at `MAX_MERGED_RUN`, and wherever the route goes in or out
    // of NOE. Each run records the bound index it ends at, the highest
    // terrain anywhere in it, and whether it is flown NOE.
    let mut runs: SmallVec<[(usize, f64, bool); 16]> = smallvec![];
    let mut run_peak = f64::MIN;
    let mut run_start = 0usize;
    for (i, peak) in peaks.iter().copied().enumerate() {
        run_peak = run_peak.max(peak);
        let run_len = (bounds[i + 1].0 - bounds[run_start].0).norm();
        let (tolerance, max_run) = if noe[i] {
            (NOE_MERGE_TOLERANCE, NOE_MAX_RUN)
        } else {
            (MERGE_TOLERANCE, MAX_MERGED_RUN)
        };
        let next_differs = peaks
            .get(i + 1)
            .map(|n| (n - run_peak).abs() > tolerance || noe[i + 1] != noe[i])
            .unwrap_or(true);
        if bounds[i + 1].1 || next_differs || run_len >= max_run {
            runs.push((i + 1, run_peak, noe[i]));
            run_start = i + 1;
            run_peak = f64::MIN;
        }
    }

    let floor = cfg.altitude_m;
    let noe_agl = threats.map(|h| h.noe_agl_m).unwrap_or(0.);
    // What one run needs at both its ends: NOE hugs the ground under it and
    // ignores the cruise floor, everything else keeps the full clearance.
    let need = |peak: f64, noe: bool| {
        if noe { peak + noe_agl } else { (peak + clearance).max(floor) }
    };
    let alt_for = |a: (f64, bool), b: (f64, bool)| need(a.0, a.1).max(need(b.0, b.1));

    // Every airborne waypoint, origin included: the origin sits at what its
    // own first run needs, not at what the rest of the route needs, so the
    // departure isn't already a climb toward a mountain 40km away.
    let first = runs.first().map(|r| (r.1, r.2)).unwrap_or((peak_terrain, false));
    let mut nodes: SmallVec<[(Vector2, f64); 24]> =
        smallvec![(origin, alt_for(first, first))];
    for (n, (end, peak, run_noe)) in runs.iter().copied().enumerate() {
        // The last run ends at the destination, which gets the approach and
        // the `Land` waypoint instead of a cruise point.
        if n + 1 == runs.len() {
            break;
        }
        nodes.push((
            bounds[end].0,
            alt_for((peak, run_noe), (runs[n + 1].1, runs[n + 1].2)),
        ));
    }

    // Roll out on final short of the objective so the descent to the ground
    // is a normal approach rather than a dive off the last cruise waypoint.
    // With known threats about, the final approach is always flown low.
    let last_peak = runs.last().map(|r| r.1).unwrap_or(peak_terrain);
    let approach_noe = threats.is_some();
    let inbound = match nodes.last() {
        Some((p, _)) => dest - *p,
        None => dest - origin,
    };
    let inbound_len = inbound.norm();
    let approach_pos = if inbound_len > 1. {
        dest - inbound * ((inbound_len * 0.25).min(2_500.) / inbound_len)
    } else {
        dest
    };
    let approach_peak =
        leg_peak_terrain(land, approach_pos, dest, 250., 16).max(last_peak);
    let approach_need = (approach_peak, approach_noe);
    nodes.push((approach_pos, alt_for(approach_need, approach_need)));

    // Place the climbs and descents. Both inserted points sit at the *lower*
    // of the leg's two altitudes, which is still at or above that leg's own
    // terrain peak plus clearance, so holding low costs none of the clearance
    // the profile was built to guarantee.
    let speed_mps = (cfg.speed_kph / 3.6).max(10.);
    let mut timed: SmallVec<[(Vector2, f64); 32]> = smallvec![];
    for w in nodes.windows(2) {
        let ((pa, aa), (pb, ab)) = (w[0], w[1]);
        timed.push((pa, aa));
        let d = (pb - pa).norm();
        if d < 1. {
            continue;
        }
        let climb = ab - aa;
        if climb.abs() < 1. {
            continue;
        }
        // Distance the height change actually needs at a helicopter's rate.
        // If the leg is barely longer than that there's nothing to gain by
        // splitting it.
        let rate = if climb > 0. { CLIMB_RATE_MPS } else { DESCENT_RATE_MPS };
        let need = climb.abs() / rate * speed_mps;
        if d > need * 1.2 {
            // Climbing: hold low and start up only where it is needed.
            // Descending: get down first, then run in level.
            let along = if climb > 0. { d - need } else { need };
            timed.push((pa + (pb - pa) / d * along, aa.min(ab)));
        }
    }
    if let Some(last) = nodes.last() {
        timed.push(*last);
    }

    let departure_alt = timed.first().map(|(_, a)| *a).unwrap_or(floor);
    let approach =
        timed.pop().unwrap_or((approach_pos, alt_for(approach_need, approach_need)));
    let cruise: SmallVec<[(Vector2, f64); 16]> = timed.into_iter().skip(1).collect();

    HeloRoutePlan {
        departure_alt,
        cruise,
        approach,
        peak_terrain,
        detoured,
        above_ceiling: peak_terrain > climbable,
    }
}

struct Needed<'a> {
    oid: &'a ObjectiveId,
    obj: &'a Objective,
    demanded: u32,
    allocated: u32,
}

/// What a packed-up Fat Cow had left, carried on its crates so unpacking
/// them somewhere else puts back that rather than a fresh load.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct FatCowStock {
    pub jet_fuel: u32,
    pub weapons: FxHashMap<String, u32>,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Warehouse {
    pub(super) base_equipment: Map<String, Inventory>,
    pub(super) equipment: Map<String, Inventory>,
    pub(super) liquids: MapS<LiquidType, Inventory>,
    pub(super) supplier: Option<ObjectiveId>,
    pub(super) destination: SetS<ObjectiveId>,
    #[serde(default)]
    pub(super) damaged: bool,
}

impl Warehouse {
    pub fn equipment(&self) -> &Map<String, Inventory> {
        &self.equipment
    }

    pub fn liquids(&self) -> &MapS<LiquidType, Inventory> {
        &self.liquids
    }

    /// The hub feeding this objective. `setup_supply_lines` maintains this
    /// and re-homes it as the front moves.
    pub fn supplier(&self) -> Option<ObjectiveId> {
        self.supplier
    }

    /// The objectives this one feeds -- the other half of the supply forest.
    pub fn destinations(&self) -> impl Iterator<Item = ObjectiveId> + '_ {
        self.destination.into_iter().copied()
    }

    pub fn is_damaged(&self) -> bool {
        self.damaged
    }
}

/// Whether an enemy objective physically sits on the leg between two points,
/// i.e. the supply route is cut. Public wrapper over the internal check so
/// the admin/RPC layer can report per-edge status without duplicating it.
pub fn route_is_interdicted(
    persisted: &super::persisted::Persisted,
    side: Side,
    from: Vector2,
    to: Vector2,
) -> bool {
    route_interdicted(persisted, side, from, to, 0.0)
}

/// Airframe entries sit as plain type-name keys in the same equipment map as
/// weapons/vehicles ("weapons."/"vehicles."/"Fortifications." prefixed), so
/// this is the established way (already used by the supply-transfer
/// exemption logic) to tell them apart within that shared map.
pub(super) fn is_airframe_item(name: &str) -> bool {
    !is_model_only_item(name)
        && !name.starts_with("weapons.")
        && !name.starts_with("vehicles.")
        && !name.starts_with("Fortifications.")
}

/// Push the model into the DCS warehouse as-is. Only for callers that have
/// just read the warehouse themselves (`Db::sync_warehouse_to_objective`)
/// and changed the model in between; the logistics tick itself goes through
/// `reconcile_warehouse`, which doesn't clobber what DCS spent meanwhile.
pub(super) fn sync_obj_to_warehouse(
    obj: &Objective,
    warehouse: &warehouse::Warehouse,
) -> Result<()> {
    let mut perf = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf.inner);
    for (item, inv) in &obj.warehouse.equipment {
        // Model-only commodities (materiel) have no DCS resource-map entry.
        // Pushing them would at best be ignored and at worst error, and the
        // read-back would zero them.
        if is_model_only_item(item.as_str()) {
            continue;
        }
        perf.logistics_items.insert((item.clone(), obj.id));
        if item.as_str() == "AJS37"
            || item.as_str() == "C-130J-30"
            || item.as_str().starts_with("CH-47F")
        {
            debug!(
                "[WAREHOUSE_SYNC] pushing obj={} owner={:?} {item}=stored:{}",
                obj.name, obj.owner, inv.stored
            );
        }
        let value = push_value(inv);
        if value != inv.stored {
            warn!(
                "[WAREHOUSE_SYNC] {} {item}: model holds {} against capacity {}, pushing {value}",
                obj.name, inv.stored, inv.capacity
            );
        }
        warehouse.set_item(item.clone(), value).context("setting item")?
    }
    for (name, inv) in &obj.warehouse.liquids {
        warehouse.set_liquid_amount(*name, push_value(inv)).context("setting liquid")?
    }
    Ok(())
}

/// After a raw `sync_obj_to_warehouse`, the model and DCS agree on every
/// entry: record that, so the next reconcile doesn't apply the changes that
/// push already carried a second time.
pub(crate) fn mark_pushed(obj: &mut Objective) {
    for (name, inv) in obj.warehouse.equipment.iter_mut_cow() {
        if is_model_only_item(name.as_str()) {
            continue;
        }
        inv.stored = push_value(inv);
        inv.unsynced = 0;
        inv.dcs_known = true;
    }
    for (_, inv) in obj.warehouse.liquids.iter_mut_cow() {
        inv.stored = push_value(inv);
        inv.unsynced = 0;
        inv.dcs_known = true;
    }
}

/// Like sync_obj_to_warehouse but also zeros out items that are in the resource map
/// but not in the objective's warehouse. This is needed for carriers and other objectives
/// that spawn with default DCS warehouse contents that may include items not in the
/// production config.
pub(super) fn sync_obj_to_warehouse_with_zeroing(
    obj: &Objective,
    warehouse: &warehouse::Warehouse,
    resource_map: &warehouse::ResourceMap,
) -> Result<()> {
    // First, zero out all items from the resource map that are NOT in the objective's warehouse
    resource_map.for_each(|name, _| {
        if obj.warehouse.equipment.get(&name).is_none() {
            warehouse
                .set_item(name, 0)
                .context("zeroing item not in objective warehouse")?;
        }
        Ok(())
    })?;
    // Then set the items that ARE in the objective's warehouse
    sync_obj_to_warehouse(obj, warehouse)
}

/// Bring one objective's model and its DCS warehouse into agreement.
///
/// Both sides move stock between syncs -- DCS when ground crews rearm,
/// refuel and hand out airframes, the model when production, transfers and
/// deliveries land -- so neither can simply overwrite the other. For every
/// entry this reads DCS fresh, applies the model's unsynced changes on top
/// (see `Inventory::unsynced`), clamps to capacity, and writes back only the
/// entries whose DCS count actually has to change. The old SyncFrom/SyncTo
/// pair instead read everything, then some time later wrote the whole model
/// back, reverting every rearm made in between (and, while it waited on
/// transports, that could be an hour and a half of them).
///
/// Read-back is never above the objective's own capacity: anything DCS
/// manufactures on its own between two ticks (a nonzero OperatingLevel_*, a
/// mission-editor default, a rearm that credited more than it took) used to
/// be absorbed verbatim, and stock drifted upward forever.
///
/// With `zero_foreign_airframes`, an airframe DCS has on the ramp that the
/// model doesn't carry at all is zeroed -- land bases spawn with whatever
/// roster the .miz gave them, routinely including the other coalition's
/// jets. That only looks at what the warehouse actually holds rather than
/// setting every airframe in the resource map to zero on every sync.
fn reconcile_warehouse(
    obj: &mut Objective,
    warehouse: &warehouse::Warehouse,
    zero_foreign_airframes: bool,
) -> Result<()> {
    let mut perf = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf.inner);
    if zero_foreign_airframes {
        let mut foreign: SmallVec<[String; 8]> = smallvec![];
        match warehouse.get_inventory(None).and_then(|i| i.aircraft()) {
            Ok(aircraft) => aircraft.for_each(|name, n| {
                if n > 0
                    && is_airframe_item(name.as_str())
                    && obj.warehouse.equipment.get(&name).is_none()
                {
                    foreign.push(name);
                }
                Ok(())
            })?,
            Err(e) => {
                debug!("[WAREHOUSE_SYNC] {}: no aircraft inventory: {e:?}", obj.name)
            }
        }
        for name in foreign {
            warehouse
                .set_item(name, 0)
                .context("zeroing foreign airframe not in objective warehouse")?;
        }
    }
    for (name, inv) in obj.warehouse.equipment.iter_mut_cow() {
        // DCS knows nothing about model-only commodities, so asking it for a
        // count would just wipe them on every logistics tick.
        if is_model_only_item(name.as_str()) {
            continue;
        }
        perf.logistics_items.insert((name.clone(), obj.id));
        let dcs = warehouse.get_item_count(name.clone())?;
        let value = reconciled_stock(inv, dcs);
        if value != dcs {
            warehouse.set_item(name.clone(), value).context("setting item")?;
        }
        inv.stored = value;
        inv.unsynced = 0;
        inv.dcs_known = true;
    }
    for (name, inv) in obj.warehouse.liquids.iter_mut_cow() {
        let dcs = warehouse.get_liquid_amount(*name)?;
        let value = reconciled_stock(inv, dcs);
        if value != dcs {
            warehouse.set_liquid_amount(*name, value).context("setting liquid")?;
        }
        inv.stored = value;
        inv.unsynced = 0;
        inv.dcs_known = true;
    }
    Ok(())
}

/// What one supply-crate delivery moves: the classes the crate carries and
/// how much of each item. Built by `Db::supply_crate_load` from the crate's
/// name; `everything` is the admin/action transfer, which moves it all.
#[derive(Debug, Clone)]
pub(crate) struct Carries {
    classes: SmallVec<[SupplyClass; 4]>,
    /// Percent of each item, in place of `supply_transfer_size`.
    pub(crate) size: Option<u8>,
    /// "air-to-air missiles", for messages.
    pub(crate) label: std::string::String,
}

impl Carries {
    pub(crate) fn everything() -> Self {
        Self::of(&[SupplyClass::Everything], None)
    }

    pub(crate) fn of(classes: &[SupplyClass], size: Option<u8>) -> Self {
        let v: Vec<&str> = classes.iter().map(|c| c.label()).collect();
        let label = match v.as_slice() {
            [] => "nothing".into(),
            [one] => (*one).into(),
            [rest @ .., last] => format!("{} and {last}", rest.join(", ")),
        };
        Carries { classes: classes.iter().copied().collect(), size, label }
    }

    /// Does it carry any liquid?
    pub(crate) fn fuel(&self) -> bool {
        self.classes.iter().any(|c| c.carries(ItemKind::Fuel))
    }

    /// Does it carry this equipment item? `ws3` is `Ephemeral::missile_ws3`.
    pub(crate) fn item(&self, ws3: &FxHashMap<String, i64>, name: &str) -> bool {
        let kind = classify_item(name, false, ws3.get(name).copied());
        self.classes.iter().any(|c| c.carries(kind))
    }
}

impl Db {
    /// The load a base-supply crate named `name` carries for `side`, or None
    /// if it isn't one. The old fuel crate carries fuel and the old weapons
    /// crate everything but fuel -- what their names always said, and what
    /// the C-130 already did with them.
    pub(crate) fn supply_crate_load(&self, side: Side, name: &str) -> Option<Carries> {
        let w = self.ephemeral.cfg.warehouse.as_ref()?;
        if let Some(sc) = w
            .supply_crates
            .get(&side)
            .and_then(|l| l.iter().find(|s| s.crate_def.name.as_str() == name))
        {
            return Some(Carries::of(&sc.carries, sc.transfer_size));
        }
        if w.supply_transfer_fuel_crate
            .get(&side)
            .is_some_and(|c| c.name.as_str() == name)
        {
            return Some(Carries::of(&[SupplyClass::Fuel], None));
        }
        if w.supply_transfer_weapons_crate
            .get(&side)
            .is_some_and(|c| c.name.as_str() == name)
        {
            return Some(Carries::of(&[SupplyClass::Equipment], None));
        }
        None
    }
}

/// Write every weapon in the DCS warehouse resource map to the log, once per
/// mission load, with its wsType. Warehouse items (Fat Cow stock, supply
/// sources) are named by these strings, and there is no other way to look
/// them up -- gun ammunition (`weapons.shells.*`) and door guns / gun pods
/// (`weapons.gunmounts.*`) are not declared anywhere readable in the DCS
/// install. Aircraft and vehicles are left out; they are listed elsewhere.
///
/// Returns wsType level 3 of every missile (`weapons.missiles.*`), which the
/// split supply crates use to tell air-to-air from air-to-ground.
fn log_resource_map(lua: MizLua) -> Result<FxHashMap<String, i64>> {
    let map =
        warehouse::Warehouse::get_resource_map(lua).context("getting resource map")?;
    let mut weapons: Vec<(String, [i64; 4])> = vec![];
    map.for_each(|name, typ| {
        if typ.category()?.is_weapon() {
            weapons.push((name, typ.levels()?));
        }
        Ok(())
    })?;
    weapons.sort();
    info!("[RESOURCE_MAP] {} weapon items in the warehouse resource map", weapons.len());
    let mut missiles = FxHashMap::default();
    for (name, [a, b, c, d]) in &weapons {
        info!("[RESOURCE_MAP] {name} wsType={{{a},{b},{c},{d}}}");
        if name.starts_with("weapons.missiles.") {
            missiles.insert(name.clone(), *c);
        }
    }
    Ok(missiles)
}

fn get_supplier(lua: MizLua, template: String) -> Result<warehouse::Warehouse> {
    Airbase::get_by_name(lua, template.clone())
        .with_context(|| format_compact!("getting airbase {}", template))?
        .get_warehouse()
        .context("getting warehouse")
}

/// The route of a ship group sailing `path` at `speed_kph`: the first point
/// is where it is (or starts), the rest are sailed in order.
pub(crate) fn ship_route(
    path: &[Vector2],
    speed_kph: f64,
) -> Vec<dcso3::controller::MissionPoint> {
    use dcso3::controller::{
        ActionTyp, AltType, MissionPoint, PointType, Task, VehicleFormation,
    };
    let speed = speed_kph / 3.6;
    path.iter()
        .enumerate()
        .map(|(i, p)| MissionPoint {
            action: Some(ActionTyp::Ground(VehicleFormation::Vee)),
            airdrome_id: None,
            helipad: None,
            typ: PointType::TurningPoint,
            link_unit: None,
            pos: LuaVec2(*p),
            alt: 0.,
            alt_typ: Some(AltType::BARO),
            time_re_fu_ar: None,
            eta: (i == 0).then_some(dcso3::Time(0.)),
            eta_locked: (i == 0).then_some(true),
            speed,
            speed_locked: (i == 0).then_some(true),
            name: None,
            task: Box::new(Task::ComboTask(vec![])),
        })
        .collect()
}

/// `lane` as ships `reach` metres from their group's centre can sail it
/// (see `plan_sea_path`), with a warning naming `what` for every change.
fn water_path(lua: MizLua, lane: &[Vector2], reach: f64, what: &str) -> Vec<Vector2> {
    let Ok(land) = Land::singleton(lua) else {
        return lane.to_vec();
    };
    let water = |p: Vector2| {
        matches!(land.get_surface_type(LuaVec2(p)), Ok(dcso3::land::SurfaceType::Water))
    };
    plan_sea_path(&snap_to_water(lane, water, what), reach, &water, what)
}

/// Least clearance from the shore a ship route keeps, even for a single
/// ship. DCS ships steam straight at their waypoint and don't steer round
/// land: a lane that skims the coast, or a point moved just off the beach,
/// put convoys aground.
const SEA_SHORE_CLEARANCE_M: f64 = 500.;
/// How far a route checks along a leg between samples.
const SEA_LEG_STEP_M: f64 = 400.;
/// Most detour points added to one lane.
const SEA_MAX_DETOURS: usize = 8;

/// Open water at `p` with room round it (`room`, see `formation_room`).
fn sea_clear(p: Vector2, room: &[Vector2], water: &impl Fn(Vector2) -> bool) -> bool {
    water(p) && room.iter().all(|o| water(p + o * 1.2))
}

/// Where the leg `a`-`b` first comes too close to land for `room`, checked
/// every `SEA_LEG_STEP_M` after `a`, or `None` if it is clear all the way.
fn leg_aground(
    a: Vector2,
    b: Vector2,
    room: &[Vector2],
    water: &impl Fn(Vector2) -> bool,
) -> Option<Vector2> {
    let len = (b - a).norm();
    if len < 1. {
        return None;
    }
    let dir = (b - a) / len;
    let mut d = SEA_LEG_STEP_M.min(len);
    loop {
        let p = a + dir * d;
        if !sea_clear(p, room, water) {
            return Some(p);
        }
        if d >= len {
            return None;
        }
        d = (d + SEA_LEG_STEP_M).min(len);
    }
}

/// A sea lane ships can actually sail. Every point after the first is moved
/// out to where the whole formation (`reach` metres round its centre, at
/// least `SEA_SHORE_CLEARANCE_M`) has open water; the first is the ship
/// start's (`ship_start`). A leg that runs over a headland or along the
/// beach gets a detour point offshore, abeam of where it hits, on the side
/// that clears it. A leg no detour within 20 km fixes is left as it is,
/// with a warning.
fn plan_sea_path(
    lane: &[Vector2],
    reach: f64,
    water: &impl Fn(Vector2) -> bool,
    what: &str,
) -> Vec<Vector2> {
    let room = formation_room(reach.max(SEA_SHORE_CLEARANCE_M));
    let mut pts: Vec<Vector2> = lane
        .iter()
        .enumerate()
        .map(|(i, p)| {
            if i == 0 || sea_clear(*p, &room, water) {
                return *p;
            }
            match super::objective::sea_spot(*p, &room, water) {
                Some(q) => {
                    warn!(
                        "[SEA_LANE] {what}: ({:.0}, {:.0}) is too close to land, sailing via ({:.0}, {:.0})",
                        p.x, p.y, q.x, q.y
                    );
                    q
                }
                None => *p,
            }
        })
        .collect();
    let mut detours = 0;
    let mut i = 0;
    while i + 1 < pts.len() {
        let (a, b) = (pts[i], pts[i + 1]);
        let Some(hit) = leg_aground(a, b, &room, water) else {
            i += 1;
            continue;
        };
        if detours >= SEA_MAX_DETOURS {
            warn!(
                "[SEA_LANE] {what}: the leg to ({:.0}, {:.0}) runs aground at ({:.0}, {:.0}); out of detours",
                b.x, b.y, hit.x, hit.y
            );
            i += 1;
            continue;
        }
        let dir = (b - a).normalize();
        let abeam = Vector2::new(-dir.y, dir.x);
        // Abeam of the grounding, nearest first, either side: one that
        // reaches both ends cleanly is best; else one the run to it clears,
        // and the rest of the leg is looked at again from there.
        let mut partial = None;
        let mut full = None;
        'search: for k in 1..=10 {
            let off = k as f64 * 2_000.;
            for q in [hit + abeam * off, hit - abeam * off] {
                if !sea_clear(q, &room, water)
                    || leg_aground(a, q, &room, water).is_some()
                {
                    continue;
                }
                if leg_aground(q, b, &room, water).is_none() {
                    full = Some(q);
                    break 'search;
                }
                partial.get_or_insert(q);
            }
        }
        match full.or(partial) {
            Some(q) => {
                warn!(
                    "[SEA_LANE] {what}: the leg to ({:.0}, {:.0}) runs aground at ({:.0}, {:.0}), sailing round via ({:.0}, {:.0})",
                    b.x, b.y, hit.x, hit.y, q.x, q.y
                );
                pts.insert(i + 1, q);
                detours += 1;
                i += 1;
            }
            None => {
                warn!(
                    "[SEA_LANE] {what}: the leg to ({:.0}, {:.0}) runs aground at ({:.0}, {:.0}) and no detour within 20 km clears it",
                    b.x, b.y, hit.x, hit.y
                );
                i += 1;
            }
        }
    }
    pts
}

fn snap_to_water(
    lane: &[Vector2],
    water: impl Fn(Vector2) -> bool,
    what: &str,
) -> Vec<Vector2> {
    lane.iter()
        .map(|p| {
            if water(*p) {
                return *p;
            }
            match super::objective::sea_spot(*p, &[], &water) {
                Some(q) => {
                    warn!(
                        "[SEA_LANE] {what}: ({:.0}, {:.0}) is on land, sailing via ({:.0}, {:.0})",
                        p.x, p.y, q.x, q.y
                    );
                    q
                }
                None => *p,
            }
        })
        .collect()
}

/// Eight points `reach` metres out around a formation's centre: whichever
/// way the formation is turned, its ships stay inside them.
fn formation_room(reach: f64) -> SmallVec<[Vector2; 8]> {
    if reach <= 0. {
        return smallvec![];
    }
    (0..8)
        .map(|i| {
            let a = i as f64 * std::f64::consts::TAU / 8.;
            Vector2::new(a.cos(), a.sin()) * reach
        })
        .collect()
}

/// `p` if open water there has room for a formation (`room`, see
/// `formation_room`), else the nearest spot that does (see `sea_spot`).
fn put_to_sea(
    p: Vector2,
    room: &[Vector2],
    water: impl Fn(Vector2) -> bool,
) -> Option<Vector2> {
    if water(p) && room.iter().all(|o| water(p + o * 1.2)) {
        return Some(p);
    }
    super::objective::sea_spot(p, room, water)
}

/// How far ship group `template`'s ships sit from its centre, where AtPos
/// puts it.
fn template_reach(
    spctx: &crate::spawnctx::SpawnCtx,
    idx: &dcso3::env::miz::MizIndex,
    side: Side,
    template: &str,
) -> f64 {
    spctx
        .get_template_ref(idx, dcso3::env::miz::GroupKind::Any, side, template)
        .and_then(|t| {
            let ps: SmallVec<[Vector2; 8]> = t
                .group
                .units()?
                .into_iter()
                .filter_map(|u| u.ok().and_then(|u| u.pos().ok()))
                .collect();
            let c = dcso3::centroid2d(ps.iter().copied());
            Ok(ps.iter().map(|q| (q - c).norm()).fold(0., f64::max))
        })
        .unwrap_or(0.)
}

/// Where ship group `template` puts to sea near `p` (see `put_to_sea`). A
/// naval base's own position is usually ashore, and a convoy started there
/// failed with "you can't spawn this unit on land".
fn ship_start(
    lua: MizLua,
    spctx: &crate::spawnctx::SpawnCtx,
    idx: &dcso3::env::miz::MizIndex,
    side: Side,
    template: &str,
    p: Vector2,
    what: &str,
) -> Vector2 {
    let Ok(land) = Land::singleton(lua) else {
        return p;
    };
    let water = |q: Vector2| {
        matches!(land.get_surface_type(LuaVec2(q)), Ok(dcso3::land::SurfaceType::Water))
    };
    let reach = template_reach(spctx, idx, side, template);
    match put_to_sea(p, &formation_room(reach), water) {
        Some(q) => q,
        None => {
            warn!(
                "[SEA_LANE] {what}: no open water with room for {template} within 30 km of \
                 ({:.0}, {:.0})",
                p.x, p.y
            );
            p
        }
    }
}

/// Shortest distance from `p` to the segment `a`-`b`. Used to decide whether
/// an enemy-held objective sits on the ground route between two friendly
/// ones, without having to sample the line.
fn distance_to_segment(p: Vector2, a: Vector2, b: Vector2) -> f64 {
    let ab = b - a;
    let len2 = ab.norm_squared();
    if len2 <= f64::EPSILON {
        return (p - a).norm();
    }
    let t = ((p - a).dot(&ab) / len2).clamp(0., 1.);
    (p - (a + ab * t)).norm()
}

/// Is the ground route between `from` and `to` interdicted for `side`?
///
/// True when any enemy-held objective that still has a functioning garrison
/// sits within its own zone radius plus `margin` of the straight line between
/// them. It is a coarse model of a front line, but it is the difference
/// between a supply network that can be cut and one where a depot behind
/// enemy lines keeps trucking fuel through it because it happens to be the
/// nearest one by ruler.
pub(super) fn route_interdicted(
    persisted: &super::persisted::Persisted,
    side: Side,
    from: Vector2,
    to: Vector2,
    margin: f64,
) -> bool {
    route_interdicted_inner(persisted, side, from, to, margin, false)
}

/// `route_interdicted` for a supply run into a base. A front-line base
/// almost always has an enemy objective within `margin` of it, and because
/// the segment test clamps to the endpoints that alone used to count as the
/// road being cut -- so every freshly captured base was airlift-only and,
/// with no air slot free, got nothing at all. An enemy whose belt covers the
/// destination itself only cuts the road if the road actually runs through
/// its zone; enemies further back along the route still use the full belt.
pub(super) fn delivery_route_interdicted(
    persisted: &super::persisted::Persisted,
    side: Side,
    from: Vector2,
    to: Vector2,
    margin: f64,
) -> bool {
    route_interdicted_inner(persisted, side, from, to, margin, true)
}

fn route_interdicted_inner(
    persisted: &super::persisted::Persisted,
    side: Side,
    from: Vector2,
    to: Vector2,
    margin: f64,
    lenient_at_destination: bool,
) -> bool {
    // A downed bridge (`Cfg::bridges`) on the leg cuts it for both sides.
    if super::bridges::route_crosses_down_bridge(persisted, from, to) {
        return true;
    }
    for (_, obj) in &persisted.objectives {
        if obj.owner == side || obj.owner == Side::Neutral {
            continue;
        }
        // A flattened base doesn't hold ground, and things that aren't on the
        // ground at all can't cut a road.
        if obj.logi == 0
            || matches!(
                obj.kind,
                ObjectiveKind::CarrierGroup { .. } | ObjectiveKind::SpecialSamSite
            )
        {
            continue;
        }
        let mut block = obj.zone.radius() + margin;
        if lenient_at_destination && (obj.zone.pos() - to).norm() <= block {
            block = obj.zone.radius();
        }
        if distance_to_segment(obj.zone.pos(), from, to) <= block {
            return true;
        }
    }
    false
}

/// Resolve a carrier deck airbase (named after its ship unit) to the
/// carrier objective it belongs to, via the ship unit -> group ->
/// `objectives_by_group` chain. Returns:
///   - `Ok(oid)` if the deck's group is that objective's LIVE task force
///     (the group registered under the current owner side)
///   - `Err(())` if the deck belongs to a carrier group that is NOT the
///     live task force (a reserve, or the losing side's ships that
///     haven't despawned) -- caller should skip the airbase entirely so a
///     reserve/stale deck can't steal the objective's warehouse slot
///   - `None` if the unit name doesn't resolve to any carrier group
///     (caller falls back to position matching)
fn carrier_deck_live_objective(
    persisted: &super::persisted::Persisted,
    unit_name: &str,
) -> Option<std::result::Result<ObjectiveId, ()>> {
    let gid = persisted.groups.into_iter().find_map(|(gid, g)| {
        let is_carrier = g.name.contains("CARRIER")
            && matches!(g.class, super::objective::ObjGroupClass::Naval);
        if !is_carrier {
            return None;
        }
        let has_unit = g
            .units
            .into_iter()
            .filter_map(|uid| persisted.units.get(uid))
            .any(|u| u.template_name.as_str() == unit_name);
        if has_unit { Some(*gid) } else { None }
    })?;
    let oid = *persisted.objectives_by_group.get(&gid)?;
    let obj = persisted.objectives.get(&oid)?;
    let is_live = obj
        .groups
        .get(&obj.owner)
        .map(|s| s.into_iter().any(|g| *g == gid))
        .unwrap_or(false);
    Some(if is_live { Ok(oid) } else { Err(()) })
}

/// The carrier-group objective whose LIVE task force is closest to `pos`.
/// Both carrier objectives can be owned by the same side (one captured)
/// and their 5km zones overlap once the carriers sail near the same naval
/// base, so attributing a carrier deck airbase / carrier slot by zone
/// containment or "first carrier objective owned by side" mis-assigns
/// then -- match the physical ship instead. Free fn (not a Db method) so
/// callers inside a self-mutating closure can borrow only `persisted`.
pub(super) fn nearest_carrier_objective(
    persisted: &super::persisted::Persisted,
    pos: Vector2,
) -> Option<ObjectiveId> {
    let mut best: Option<(ObjectiveId, f64)> = None;
    for (oid, obj) in &persisted.objectives {
        if !matches!(obj.kind, ObjectiveKind::CarrierGroup { .. }) {
            continue;
        }
        let Some(set) = obj.groups.get(&obj.owner) else {
            continue;
        };
        for gid in set {
            let Some(g) = persisted.groups.get(gid) else {
                continue;
            };
            let mut sum = Vector2::default();
            let mut n = 0u32;
            for uid in &g.units {
                if let Some(u) = persisted.units.get(uid) {
                    sum += u.pos;
                    n += 1;
                }
            }
            if n == 0 {
                continue;
            }
            let c = sum / n as f64;
            let d = na::distance_squared(&c.into(), &pos.into());
            if best.is_none_or(|(_, bd)| d < bd) {
                best = Some((*oid, d));
            }
        }
    }
    best.map(|(o, _)| o)
}

impl Db {
    fn init_resource_map(&mut self, lua: MizLua) -> Result<()> {
        let whcfg = match self.ephemeral.cfg.warehouse.as_ref() {
            None => return Ok(()),
            Some(w) => w,
        };
        if self.ephemeral.production_by_side.is_empty() {
            info!("[WAREHOUSE] Production data empty, initializing from resource map");
            let map = warehouse::Warehouse::get_resource_map(lua)
                .context("getting resource map")?;
            let mut warned_neutral = false;
            map.for_each(|name, typ| {
                for side in Side::ALL {
                    let template = match whcfg.supply_source.get(&side) {
                        Some(tmpl) => tmpl,
                        None => {
                            if !warned_neutral && side == dcso3::coalition::Side::Neutral {
                                // Expected -- Neutral has no production/supply by design.
                                debug!("[WAREHOUSE] No supply_source configured for Neutral side - skipping");
                                warned_neutral = true;
                            } else if side != dcso3::coalition::Side::Neutral {
                                warn!("[WAREHOUSE] No supply_source configured for side {:?} - warehouses will be empty!", side);
                            }
                            continue;
                        }
                    };
                    let w = get_supplier(lua, template.clone())
                        .with_context(|| format_compact!("getting supplier {template} for side {:?}. Make sure this airbase exists in the mission and has a warehouse configured!", side))?;
                    let production =
                        Arc::make_mut(self.ephemeral.production_by_side.entry(side).or_default());
                    let qty = w
                        .get_item_count(name.clone())
                        .with_context(|| format_compact!("getting {name} from the warehouse"))?;
                    if qty > 0 {
                        production
                            .equipment
                            .insert(name.clone(), Equipment { production: qty });
                        let category = typ.category().context("getting category")?;
                        if category.is_aircraft() {
                            let vehicle = Vehicle::from(name.clone());
                            self.ephemeral
                                .cfg
                                .check_vehicle_has_threat_distance(&vehicle)
                                .with_context(|| format_compact!("checking threat distance for aircraft {}", name))?;
                            self.ephemeral.cfg.check_vehicle_has_life_type(&vehicle)
                                .with_context(|| format_compact!("checking life type for aircraft {}", name))?;
                        }
                    }
                    for name in LiquidType::ALL {
                        let qty = w.get_liquid_amount(name).context("getting liquid amount")?;
                        if qty > 0 {
                            production.liquids.insert(name, qty);
                        }
                    }
                }
                Ok(())
            })
            .context("iterating resource map")?;
            // Backfill explicit zero entries: the loop above only inserts an
            // item when qty > 0, so an item that's deliberately 0 in one
            // side's supply source (e.g. an aircraft type that side isn't
            // meant to have) but nonzero for another side never became a
            // tracked entry for the excluded side at all. That meant nothing
            // ever called set_item(name, 0) to actually zero it out on that
            // side's warehouses -- whatever the built mission file already
            // had for it (from bftools/the base .miz) was silently left in
            // place forever. Explicitly tracking it as production=0 makes
            // the normal init/capture sync paths push a real zero.
            let all_managed: fxhash::FxHashSet<String> = self
                .ephemeral
                .production_by_side
                .values()
                .flat_map(|p| p.equipment.keys().cloned())
                .collect();
            for side in Side::ALL {
                let production = Arc::make_mut(
                    self.ephemeral.production_by_side.entry(side).or_default(),
                );
                for name in &all_managed {
                    if !production.equipment.contains_key(name) {
                        production
                            .equipment
                            .insert(name.clone(), Equipment { production: 0 });
                    }
                }
            }
            info!(
                "[WAREHOUSE] Resource map initialized. Sides with production: {:?}",
                self.ephemeral.production_by_side.keys().collect::<Vec<_>>()
            );
            for (side, production) in &self.ephemeral.production_by_side {
                for probe in ["AJS37", "C-130J-30", "CH-47Fbl1"] {
                    match production.equipment.get(probe) {
                        Some(equip) => debug!(
                            "[WAREHOUSE_PROBE] {side:?} {probe}: production={}",
                            equip.production
                        ),
                        None => debug!(
                            "[WAREHOUSE_PROBE] {side:?} {probe}: not tracked at all"
                        ),
                    }
                }
            }
        } else {
            info!(
                "[WAREHOUSE] Production data already exists, skipping resource map init"
            );
        }
        Ok(())
    }

    pub(super) fn init_farp_warehouse(&mut self, oid: &ObjectiveId) -> Result<()> {
        let whcfg = match self.ephemeral.cfg.warehouse.as_ref() {
            Some(cfg) => cfg,
            None => return Ok(()),
        };
        let obj = objective_mut!(self, oid)?;
        let production = match self.ephemeral.production_by_side.get(&obj.owner) {
            Some(q) => Arc::clone(q),
            None => return Ok(()),
        };
        for (name, equip) in &production.equipment {
            let is_airframe = is_airframe_item(name);
            let unlimited =
                if is_airframe { obj.unlimited_aircraft } else { obj.unlimited_supply };
            let inv = Inventory {
                stored: 0,
                capacity: whcfg.capacity_for_item(
                    &obj.name,
                    is_airframe,
                    unlimited,
                    false,
                    equip.production,
                ),
                ..Default::default()
            };
            obj.warehouse.equipment.insert_cow(name.clone(), inv);
        }
        for (name, qty) in &production.liquids {
            let inv = Inventory {
                stored: 0,
                capacity: whcfg.capacity_for(
                    &obj.name,
                    obj.unlimited_supply,
                    false,
                    *qty,
                ),
                ..Default::default()
            };
            obj.warehouse.liquids.insert_cow(*name, inv);
        }
        Ok(())
    }

    /// Move the first helicopters into a FARP players just built: up to
    /// `FARP_OPENING_HELOS` of each helicopter type its warehouse takes, out
    /// of what the hub supplying it holds. A new FARP used to open empty and
    /// wait on deliveries for its airframes, and those never came in
    /// practice: supply helicopters don't carry airframes, convoys get stuck,
    /// and a hub keeps its reserve. So the FARP sat in the dynamic-spawn
    /// list with nothing to fly from it. Returns how many moved.
    pub(super) fn stock_new_farp_helicopters(
        &mut self,
        oid: &ObjectiveId,
    ) -> Result<u32> {
        const FARP_OPENING_HELOS: u32 = 2;
        let obj = objective!(self, oid)?;
        if obj.fat_cow().is_some() {
            return Ok(0);
        }
        let Some(hub) = obj.warehouse.supplier else { return Ok(0) };
        let helos: SmallVec<[(String, u32); 16]> = obj
            .warehouse
            .equipment
            .into_iter()
            .filter(|(name, _)| {
                is_airframe_item(name.as_str())
                    && self
                        .ephemeral
                        .cfg
                        .unit_classification
                        .get(name.as_str())
                        .is_some_and(|t| t.contains(UnitTag::Helicopter))
            })
            .map(|(name, inv)| {
                let room = inv.capacity.saturating_sub(inv.stored);
                (name.clone(), room.min(FARP_OPENING_HELOS))
            })
            .filter(|(_, n)| *n > 0)
            .collect();
        let mut moved = 0;
        let mut what: SmallVec<[CompactString; 16]> = smallvec![];
        for (name, want) in helos {
            let taken = match objective_mut!(self, &hub)?
                .warehouse
                .equipment
                .get_mut_cow(&name)
            {
                Some(inv) => inv.debit(want),
                None => 0,
            };
            if taken == 0 {
                continue;
            }
            let got =
                match objective_mut!(self, oid)?.warehouse.equipment.get_mut_cow(&name) {
                    Some(inv) => inv.credit(taken),
                    None => 0,
                };
            // Anything the FARP couldn't take goes back where it came from.
            if got < taken
                && let Some(inv) =
                    objective_mut!(self, &hub)?.warehouse.equipment.get_mut_cow(&name)
            {
                inv.credit(taken - got);
            }
            if got > 0 {
                moved += got;
                what.push(format_compact!("{name} x{got}"));
            }
        }
        let (fname, hname) =
            (objective!(self, oid)?.name.clone(), objective!(self, &hub)?.name.clone());
        if moved > 0 {
            info!("[FARP] {fname} opens with {} from {hname}", what.join(", "));
        } else {
            info!(
                "[FARP] {fname}: {hname} had no helicopters to send, it waits on deliveries"
            );
        }
        Ok(moved)
    }

    /// Load a freshly built Fat Cow's warehouse with the stock it flew in
    /// with. It has no supply line, so this is all it will ever hold unless
    /// someone hauls supply transfer crates to it. Capacity is raised to fit
    /// the load so the reconcile doesn't clip it.
    pub(super) fn stock_fat_cow_warehouse(&mut self, oid: &ObjectiveId) -> Result<()> {
        let obj = objective_mut!(self, oid)?;
        let cfg = match obj.fat_cow() {
            Some(cfg) => cfg.clone(),
            None => return Ok(()),
        };
        for (name, qty) in &cfg.weapons {
            match obj.warehouse.equipment.get_mut_cow(name) {
                Some(inv) => {
                    inv.capacity = max(inv.capacity, *qty);
                    inv.credit(*qty);
                }
                // Only items the resource map / supply source knows about get
                // an entry, and DCS would reject anything else anyway.
                None => warn!(
                    "[FAT_COW] {}: {name} is not a tracked warehouse item, not stocked",
                    obj.name
                ),
            }
        }
        let fuel = obj.warehouse.liquids.get_or_default_cow(LiquidType::JetFuel);
        fuel.capacity = max(fuel.capacity, cfg.jet_fuel);
        fuel.credit(cfg.jet_fuel);
        info!(
            "[FAT_COW] {} stocked with {}kg jet fuel and {} weapon types",
            obj.name,
            cfg.jet_fuel,
            cfg.weapons.len()
        );
        Ok(())
    }

    /// Put back what a packed-up Fat Cow had left, in place of the fresh load
    /// `stock_fat_cow_warehouse` gave it.
    pub(super) fn set_fat_cow_stock(
        &mut self,
        oid: &ObjectiveId,
        stock: &FatCowStock,
    ) -> Result<()> {
        let obj = objective_mut!(self, oid)?;
        for (name, qty) in &stock.weapons {
            if let Some(inv) = obj.warehouse.equipment.get_mut_cow(name) {
                inv.capacity = max(inv.capacity, *qty);
                let held = inv.stored;
                inv.debit(held);
                inv.credit(*qty);
            }
        }
        let fuel = obj.warehouse.liquids.get_or_default_cow(LiquidType::JetFuel);
        fuel.capacity = max(fuel.capacity, stock.jet_fuel);
        let held = fuel.stored;
        fuel.debit(held);
        fuel.credit(stock.jet_fuel);
        info!(
            "[FAT_COW] {} rebuilt from packed crates with {}kg jet fuel",
            obj.name, stock.jet_fuel
        );
        Ok(())
    }

    /// What a Fat Cow has left, fresh from its DCS warehouse.
    pub(super) fn fat_cow_stock(
        &mut self,
        lua: MizLua,
        oid: ObjectiveId,
    ) -> Result<FatCowStock> {
        let cfg = objective!(self, oid)?
            .fat_cow()
            .cloned()
            .ok_or_else(|| anyhow!("not a fat cow"))?;
        let (obj, _) = self
            .sync_warehouse_to_objective(lua, oid)
            .context("reading fat cow stock")?;
        Ok(FatCowStock {
            jet_fuel: obj
                .warehouse
                .liquids
                .get(&LiquidType::JetFuel)
                .map(|i| i.stored)
                .unwrap_or(0),
            weapons: cfg
                .weapons
                .keys()
                .map(|name| {
                    let left =
                        obj.warehouse.equipment.get(name).map(|i| i.stored).unwrap_or(0);
                    (name.clone(), left)
                })
                .collect(),
        })
    }

    /// Empty a Fat Cow's DCS warehouse ahead of packing it up. The pad static
    /// stays in the mission after the objective is deleted, so it is emptied
    /// and handed to neutral here; otherwise its ground crew would go on
    /// rearming people from the leftovers.
    pub(super) fn close_fat_cow_warehouse(
        &mut self,
        lua: MizLua,
        oid: ObjectiveId,
    ) -> Result<()> {
        let (obj, warehouse) = self
            .sync_warehouse_to_objective(lua, oid)
            .context("closing fat cow warehouse")?;
        for (name, _) in &obj.warehouse.equipment {
            if !is_model_only_item(name.as_str()) {
                warehouse.set_item(name.clone(), 0).context("emptying fat cow")?;
            }
        }
        for (liq, _) in &obj.warehouse.liquids {
            warehouse.set_liquid_amount(*liq, 0).context("emptying fat cow")?;
        }
        let pad: String = match &obj.kind {
            ObjectiveKind::Farp { pad_template, mobile: true, .. } => {
                pad_template.clone()
            }
            ObjectiveKind::Farp { .. } => {
                crate::spawnctx::farp_pad_name(&obj.name, obj.id.inner()).into()
            }
            _ => bail!("not a farp"),
        };
        Airbase::get_by_name(lua, pad.clone())
            .with_context(|| format_compact!("getting airbase {pad}"))?
            .set_coalition(Side::Neutral)?;
        Ok(())
    }

    pub(super) fn init_warehouses(&mut self, lua: MizLua) -> Result<()> {
        match log_resource_map(lua) {
            Ok(missiles) => self.ephemeral.missile_ws3 = missiles,
            Err(e) => warn!("[RESOURCE_MAP] could not list the resource map: {e:?}"),
        }
        self.init_resource_map(lua).context("initializing resource map")?;
        self.check_sea_lanes(lua);
        let cfg = &self.ephemeral.cfg;
        info!(
            "[WAREHOUSE] Checking warehouse config: exists = {}",
            cfg.warehouse.is_some()
        );
        let whcfg = match cfg.warehouse.as_ref() {
            Some(cfg) => {
                info!(
                    "[WAREHOUSE] Warehouse config found: hub_max={}, airbase_max={}",
                    cfg.hub_max, cfg.airbase_max
                );
                cfg
            }
            None => {
                warn!(
                    "[WAREHOUSE] No warehouse config found - warehouses will not be initialized!"
                );
                return Ok(());
            }
        };
        info!("[WAREHOUSE] Starting warehouse initialization");
        for side in Side::ALL {
            let production = match self.ephemeral.production_by_side.get(&side) {
                None => {
                    warn!(
                        "[WAREHOUSE] No production data for side {:?} - warehouses will be empty for this side!",
                        side
                    );
                    continue;
                }
                Some(q) => Arc::clone(q),
            };
            info!(
                "[WAREHOUSE] Initializing warehouses for side {:?} with {} equipment types and {} liquid types",
                side,
                production.equipment.len(),
                production.liquids.len()
            );
            let mut initialized_count = 0;
            for (name, equip) in &production.equipment {
                let is_airframe = is_airframe_item(name);
                for (oid, obj) in self.persisted.objectives.iter_mut_cow() {
                    if obj.owner == side {
                        let is_carrier = self.persisted.carrier_groups.contains(oid);
                        // A carrier stocks only the aircraft physically in its
                        // deck warehouse (the naval roster bftools set), NOT
                        // the whole side's airframe production list -- otherwise
                        // a Kuznetsov "carries" 700+ types incl. Spitfires and
                        // land-only jets. Weapons/fuel still come from
                        // production (side-neutral). setup_warehouses_after_load
                        // reads the deck inventory into the model.
                        if is_carrier && is_airframe {
                            continue;
                        }
                        let hub =
                            self.persisted.logistics_hubs.contains(oid) || is_carrier;
                        let unlimited = if is_airframe {
                            obj.unlimited_aircraft
                        } else {
                            obj.unlimited_supply
                        };
                        let capacity = whcfg.capacity_for_item(
                            &obj.name,
                            is_airframe,
                            unlimited,
                            hub,
                            equip.production,
                        );
                        let inv =
                            obj.warehouse.equipment.get_or_default_cow(name.clone());
                        inv.capacity = capacity;
                        inv.stored = capacity;
                        if is_carrier {
                            initialized_count += 1;
                            debug!(
                                "[WAREHOUSE] Initialized carrier {} with equipment {} (capacity: {}, hub: {})",
                                obj.name, name, capacity, hub
                            );
                        }
                    }
                }
            }
            for (name, qty) in &production.liquids {
                for (oid, obj) in self.persisted.objectives.iter_mut_cow() {
                    if obj.owner == side {
                        let is_carrier = self.persisted.carrier_groups.contains(oid);
                        let hub =
                            self.persisted.logistics_hubs.contains(oid) || is_carrier;
                        let capacity = whcfg.capacity_for(
                            &obj.name,
                            obj.unlimited_supply,
                            hub,
                            *qty,
                        );
                        let inv = obj.warehouse.liquids.get_or_default_cow(*name);
                        inv.capacity = capacity;
                        inv.stored = capacity;
                        if is_carrier {
                            initialized_count += 1;
                        }
                    }
                }
            }
            info!(
                "[WAREHOUSE] Initialized {} carrier warehouse stock entries for side {:?}",
                initialized_count, side
            );
        }
        self.sync_materiel_capacity();
        self.ephemeral.dirty();
        Ok(())
    }

    pub fn reinit_objective_warehouse(&mut self, oid: ObjectiveId) -> Result<()> {
        let whcfg = match self.ephemeral.cfg.warehouse.as_ref() {
            Some(cfg) => cfg,
            None => return Ok(()),
        };

        let obj = objective!(self, oid)?;
        let side = obj.owner;
        // Match init_warehouses: carriers get hub-tier capacity even
        // though they're never in persisted.logistics_hubs, otherwise an
        // admin-triggered reinit demotes a carrier's warehouse to
        // airbase-tier capacity and its numbers stop matching what it had
        // at mission start.
        let is_carrier = self.persisted.carrier_groups.contains(&oid);
        let hub = self.persisted.logistics_hubs.contains(&oid) || is_carrier;

        let production = match self.ephemeral.production_by_side.get(&side) {
            None => {
                debug!(
                    "no production data for side {:?}, cannot reinit warehouse for objective {}",
                    side, oid
                );
                return Ok(());
            }
            Some(q) => Arc::clone(q),
        };

        let obj = objective_mut!(self, oid)?;

        // Initialize equipment inventory. A carrier gets weapons/fuel from
        // production but NOT airframes -- its aircraft come from the deck
        // warehouse (naval roster); see init_warehouses.
        for (name, equip) in &production.equipment {
            let is_airframe = is_airframe_item(name);
            if is_carrier && is_airframe {
                continue;
            }
            let unlimited =
                if is_airframe { obj.unlimited_aircraft } else { obj.unlimited_supply };
            let capacity = whcfg.capacity_for_item(
                &obj.name,
                is_airframe,
                unlimited,
                hub,
                equip.production,
            );
            let inv = obj.warehouse.equipment.get_or_default_cow(name.clone());
            inv.capacity = capacity;
            inv.stored = capacity;
            // a re-init is authoritative: push it, don't merge it with DCS
            inv.dcs_known = false;
            inv.unsynced = 0;
        }

        // Initialize liquids inventory
        for (name, qty) in &production.liquids {
            let capacity = whcfg.capacity_for(&obj.name, obj.unlimited_supply, hub, *qty);
            let inv = obj.warehouse.liquids.get_or_default_cow(*name);
            inv.capacity = capacity;
            inv.stored = capacity;
            inv.dcs_known = false;
            inv.unsynced = 0;
        }

        info!(
            "[WAREHOUSE] Re-initialized warehouse for objective {} with {:?} coalition aircraft",
            objective!(self, oid)?.name,
            side
        );
        self.ephemeral.dirty();
        Ok(())
    }

    pub(super) fn setup_warehouses_after_load(&mut self, lua: MizLua) -> Result<()> {
        self.init_resource_map(lua).context("initializing resource map")?;
        self.check_sea_lanes(lua);
        let whcfg = match self.ephemeral.cfg.warehouse.as_ref() {
            Some(cfg) => cfg,
            None => return Ok(()),
        };
        let map = warehouse::Warehouse::get_resource_map(lua)
            .context("getting resource map")?;
        let world = World::singleton(lua).context("getting world")?;
        let mut load_and_sync_airbases = || -> Result<()> {
            world
                .get_airbases()
                .context("getting airbases")?
                .for_each(|airbase| {
                    let airbase = airbase.context("getting airbase")?;
                    let name = airbase.as_object()?.get_name()?;
                    log::info!("setting up airbase {name}");

                    if !airbase.is_exist()? {
                        return Ok(()); // can happen when farps get recycled
                    }
                    // A garrison ship with a helicopter deck (a frigate in a
                    // port) is an airbase to DCS. It is not the objective's
                    // airfield, and a port zone holding it next to a real pad
                    // must not count as two airbases.
                    if name.starts_with("@synthetic:") {
                        return Ok(());
                    }
                    let pos3 = airbase.get_point().context("getting airbase position")?;
                    let pos = Vector2::new(pos3.x, pos3.z);
                    airbase
                        .auto_capture(false)
                        .context("setting airbase autocapture")?;
                    // A carrier deck airbase is named after its ship unit. Both
                    // carrier objectives can be owned by the same side with
                    // overlapping 5km zones (one captured, both near the same
                    // naval base), so zone containment attributes every deck to
                    // whichever carrier objective iterates first -- match the
                    // physical ship instead.
                    let is_carrier_deck =
                        name.starts_with("BCARRIER") || name.starts_with("RCARRIER");
                    let oid: Option<ObjectiveId> = if is_carrier_deck {
                        match carrier_deck_live_objective(&self.persisted, &name) {
                            // deck of a live carrier task force -> its objective
                            Some(Ok(oid)) => Some(oid),
                            // deck of a reserve / stale carrier group -> don't
                            // let it register (or steal) an objective warehouse
                            Some(Err(())) => {
                                log::info!(
                                    "skipping carrier deck {name} (not the live task force)"
                                );
                                return Ok(());
                            }
                            // unrecognised carrier unit -> fall back to position
                            None => nearest_carrier_objective(&self.persisted, pos),
                        }
                    } else {
                        None
                    }
                    .or_else(|| {
                        // Several objective zones can overlap one airfield -- a
                        // hidden SAM site or a command center placed on/next to
                        // the base. `find` would attach the airbase (and its
                        // warehouse, and its `airbase_by_oid` entry) to
                        // whichever iterates first, which then breaks CAP
                        // ground-start (it looks the airbase up by the
                        // Airbase-kind objective id and misses). Prefer an
                        // actual Airbase-kind objective when there's a choice.
                        let mut hit: Option<(&ObjectiveId, bool)> = None;
                        for (oid, obj) in &self.persisted.objectives {
                            if !obj.zone.contains(pos) {
                                continue;
                            }
                            let is_ab = matches!(obj.kind, ObjectiveKind::Airbase);
                            match hit {
                                None => hit = Some((oid, is_ab)),
                                Some((_, false)) if is_ab => hit = Some((oid, is_ab)),
                                _ => {}
                            }
                        }
                        hit.map(|(oid, _)| *oid)
                    })
                    .or_else(|| {
                        // An airfield whose reference point is outside its own
                        // objective's zone (a zone drawn round the runways of a
                        // field whose ATC point is out by the apron; H3, found
                        // by the load test on 9 November 2026) still belongs to
                        // the airbase objective of the same name, as long as no
                        // other airbase has taken it.
                        self.persisted
                            .objectives_by_name
                            .get(&name)
                            .copied()
                            .filter(|oid| {
                                self.persisted
                                    .objectives
                                    .get(oid)
                                    .is_some_and(|o| matches!(o.kind, ObjectiveKind::Airbase))
                                    && !self.ephemeral.airbase_by_oid.contains_key(oid)
                            })
                    });
                    let w = airbase
                        .get_warehouse()
                        .context("getting airbase warehouse")?;
                    let (oid, obj_owner, obj_name, is_carrier_group) = match oid.and_then(|oid| {
                        self.persisted.objectives.get(&oid).map(|o| {
                            (
                                oid,
                                o.owner,
                                o.name.clone(),
                                matches!(o.kind, ObjectiveKind::CarrierGroup { .. }),
                            )
                        })
                    }) {
                        Some(t) => {
                            airbase
                                .set_coalition(t.1)
                                .context("setting airbase owner")?;
                            t
                        }
                        None if !self.ephemeral.global_pad_templates.contains(&name) => {
                            map.for_each(|name, _| {
                                w.set_item(name, 0).context("zeroing item")?;
                                Ok(())
                            })?;
                            return Ok(());
                        }
                        None => {
                            // Carrier template groups (late-activated BCARRIER/RCARRIER groups)
                            // won't have an objective containing them, which is expected
                            if name.starts_with("BCARRIER") || name.starts_with("RCARRIER") {
                                log::info!("skipping carrier template group {name} (no matching objective zone)");
                            } else {
                                log::info!("airbase {name} has no objective");
                            }
                            return Ok(());
                        }
                    };
                    let _ = obj_owner;

                    match self.ephemeral.airbase_by_oid.entry(oid) {
                        Entry::Vacant(e) => {
                            e.insert(airbase.object_id().context("getting airbase object_id")?);

                            if is_carrier_group {
                                log::info!("[CARRIER_WAREHOUSE] Registering carrier warehouse for {} (objective: {})",
                                          name, obj_name);
                                // Pull in whatever aircraft are physically aboard
                                // this carrier that the model doesn't know about --
                                // a captured carrier keeps the previous owner's
                                // jets, and the mission designer may have loaded
                                // types that aren't in either side's production
                                // list. Without this the zeroing sync below wipes
                                // them and players get "no <type> in stock" for a
                                // jet that's sitting on the deck.
                                let mut aboard: Vec<(dcso3::String, u32)> = vec![];
                                if let Ok(inv) = w.get_inventory(None)
                                    && let Ok(ac) = inv.aircraft() {
                                        let _ = ac.for_each(|n, c| {
                                            if c > 0 {
                                                aboard.push((n, c));
                                            }
                                            Ok(())
                                        });
                                    }
                                // The carrier's deck warehouse is the ONLY
                                // source of truth for which aircraft it can
                                // operate (the naval roster). Drop any airframe
                                // in the model that isn't physically aboard --
                                // otherwise the whole side's airframe
                                // production list leaks onto the carrier (a
                                // Kuznetsov "carrying" 700+ types).
                                {
                                    let objm = objective_mut!(self, oid)?;
                                    let aboard_names: std::collections::HashSet<&str> =
                                        aboard.iter().map(|(n, _)| n.as_str()).collect();
                                    let stale: SmallVec<[String; 32]> = objm
                                        .warehouse
                                        .equipment
                                        .into_iter()
                                        .filter(|(n, _)| {
                                            is_airframe_item(n.as_str())
                                                && !aboard_names.contains(n.as_str())
                                        })
                                        .map(|(n, _)| n.clone())
                                        .collect();
                                    for n in stale {
                                        objm.warehouse.equipment.remove_cow(&n);
                                    }
                                    for (n, c) in &aboard {
                                        let cap = whcfg.capacity(true, (*c).max(1));
                                        // Seed the count from the deck only for a
                                        // type the model has never tracked here.
                                        // The deck warehouse is the .miz's static
                                        // roster, so topping an existing entry up
                                        // to it handed every carrier its full air
                                        // wing back on every restart, however
                                        // many had been lost.
                                        let fresh = objm.warehouse.equipment.get(n).is_none();
                                        let inv =
                                            objm.warehouse.equipment.get_or_default_cow(n.clone());
                                        inv.capacity = cap;
                                        if fresh {
                                            inv.stored = *c;
                                        }
                                    }
                                }
                                if !aboard.is_empty() {
                                    log::info!("[CARRIER_WAREHOUSE] {} carries {} aircraft type(s) aboard: {:?}",
                                              obj_name, aboard.len(),
                                              aboard.iter().map(|(n, c)| format_compact!("{n}={c}")).collect::<Vec<_>>());
                                }
                                let obj = objective!(self, oid)?;
                                sync_obj_to_warehouse_with_zeroing(obj, &w, &map)
                                    .context("syncing carrier warehouse with zeroing")?;
                            }
                        }
                        Entry::Occupied(_) => {
                            // For carrier groups, skip escort ships (additional airbases in the zone)
                            if is_carrier_group {
                                log::info!("[CARRIER_WAREHOUSE] Skipping escort ship {} in carrier group {} (warehouse already registered)",
                                          name, obj_name);
                                return Ok(());
                            }
                            bail!("multiple airbases inside the trigger zone of {}", obj_name)
                        }
                    }
                    Ok(())
                })
        };
        load_and_sync_airbases().context("loading and syncing airbases")?;
        let salvage_enabled = whcfg.captured_airframes.is_some();
        let mut adjust_warehouses_for_miz_changes = || -> Result<()> {
            for (oid, obj) in self.persisted.objectives.iter_mut_cow() {
                let mut del_eq: SmallVec<[String; 8]> = smallvec![];
                let mut del_l: SmallVec<[LiquidType; 4]> = smallvec![];
                if let Some(prod) = self.ephemeral.production_by_side.get(&obj.owner) {
                    // See capture_warehouse/reinit_objective_warehouse: carriers
                    // need the same hub-tier OR here, otherwise every mission
                    // load/resync re-shrinks a carrier's warehouse capacity down
                    // to airbase-tier.
                    let is_carrier = self.persisted.carrier_groups.contains(oid);
                    let hub = self.persisted.logistics_hubs.contains(oid) || is_carrier;
                    // A captured carrier keeps the previous owner's airframes so
                    // the new owner can operate them once repairs finish (see
                    // capture_warehouse's carrier branch + the CapturedNotReady
                    // gate in try_occupy_slot_deferred). Don't let this pass
                    // delete those "foreign" entries just because they're not in
                    // the current owner's production -- that left a captured
                    // carrier unable to slot its own retained jets ("Objective
                    // does not have any FA-18C_hornet in stock").
                    let other_prod = self
                        .ephemeral
                        .production_by_side
                        .get(&obj.owner.opposite())
                        .cloned();
                    for (name, inv) in &obj.warehouse.equipment {
                        // Materiel is a campaign commodity, not something the
                        // side "produces" in the resource-map sense, so it is
                        // never in `prod.equipment` -- don't prune it.
                        if is_model_only_item(name.as_str()) {
                            continue;
                        }
                        if !prod.equipment.contains_key(name) {
                            // On a carrier, never drop an airframe entry that
                            // actually has stock (a captured carrier's retained
                            // jets, or types the mission designer loaded aboard
                            // that aren't in either side's production list) or
                            // one that's in the opposite side's production.
                            let keep_carrier = is_carrier
                                && (is_airframe_item(name.as_str()) && inv.stored > 0
                                    || other_prod
                                        .as_ref()
                                        .map(|p| p.equipment.contains_key(name))
                                        .unwrap_or(false));
                            // Same reasoning on land: an airframe this side
                            // doesn't produce but still has stock of is the
                            // salvage from a capture (see capture_warehouse).
                            // Pruning it here would quietly delete the prize
                            // on the next mission load -- the base would show
                            // "does not have any F-16C_50 in stock" for jets
                            // it is visibly parked on.
                            let keep_salvage = !is_carrier
                                && salvage_enabled
                                && is_airframe_item(name.as_str())
                                && inv.stored > 0
                                && other_prod
                                    .as_ref()
                                    .map(|p| p.equipment.contains_key(name))
                                    .unwrap_or(false);
                            if !keep_carrier && !keep_salvage {
                                del_eq.push(name.clone());
                            }
                        }
                    }
                    for name in del_eq {
                        obj.warehouse.equipment.remove_cow(&name);
                    }
                    for (liq, _) in &obj.warehouse.liquids {
                        if !prod.liquids.contains_key(liq) {
                            del_l.push(*liq);
                        }
                    }
                    for liq in del_l {
                        obj.warehouse.liquids.remove_cow(&liq);
                    }
                    for (name, eqip) in &prod.equipment {
                        let is_airframe = is_airframe_item(name);
                        // don't seed the side's full airframe list onto a
                        // carrier -- its aircraft are the deck (naval) roster,
                        // already loaded by load_and_sync_airbases. Weapons/fuel
                        // still get topped up.
                        if is_carrier && is_airframe {
                            continue;
                        }
                        let unlimited = if is_airframe {
                            obj.unlimited_aircraft
                        } else {
                            obj.unlimited_supply
                        };
                        let capacity = whcfg.capacity_for_item(
                            &obj.name,
                            is_airframe,
                            unlimited,
                            hub,
                            eqip.production,
                        );
                        let inv =
                            obj.warehouse.equipment.get_or_default_cow(name.clone());
                        inv.capacity = capacity;
                    }
                    if is_carrier {
                        // Only refresh capacity on airframes the carrier
                        // ALREADY has (i.e. physically aboard) -- a captured
                        // carrier's retained foreign jets. Never create new
                        // airframe entries from the opposite side's roster.
                        if let Some(other_prod) = &other_prod {
                            let present: SmallVec<[String; 16]> = obj
                                .warehouse
                                .equipment
                                .into_iter()
                                .filter(|(n, _)| {
                                    is_airframe_item(n.as_str())
                                        && !prod.equipment.contains_key(*n)
                                        && other_prod.equipment.contains_key(*n)
                                })
                                .map(|(n, _)| n.clone())
                                .collect();
                            for name in present {
                                let p = other_prod
                                    .equipment
                                    .get(&name)
                                    .map(|e| e.production)
                                    .unwrap_or(1);
                                let cap = whcfg.capacity(true, p);
                                // Capacity only. This used to refill a retained
                                // jet to capacity whenever it read 0, which on
                                // every restart minted a fresh squadron of
                                // whatever the captors had flown to destruction
                                // since. The captor's one-off allotment is
                                // handed out at capture (capture_warehouse).
                                let inv =
                                    obj.warehouse.equipment.get_or_default_cow(name);
                                inv.capacity = cap;
                            }
                        }
                    }
                    for (name, prod) in &prod.liquids {
                        let capacity = whcfg.capacity_for(
                            &obj.name,
                            obj.unlimited_supply,
                            hub,
                            *prod,
                        );
                        let inv = obj.warehouse.liquids.get_or_default_cow(*name);
                        inv.capacity = capacity;
                    }
                }
                // Keep a Fat Cow's capacity big enough for the load it was
                // built with, or the reconcile clips it on every restart.
                if let Some(fc) = obj.fat_cow().cloned() {
                    for (name, qty) in &fc.weapons {
                        if let Some(inv) = obj.warehouse.equipment.get_mut_cow(name) {
                            inv.capacity = max(inv.capacity, *qty);
                        }
                    }
                    if let Some(inv) =
                        obj.warehouse.liquids.get_mut_cow(&LiquidType::JetFuel)
                    {
                        inv.capacity = max(inv.capacity, fc.jet_fuel);
                    }
                }
            }
            Ok(())
        };
        adjust_warehouses_for_miz_changes()
            .context("adjusting warehouses for miz changes")?;
        let mut missing = vec![];
        for (oid, obj) in &self.persisted.objectives {
            // Only objectives with DCS airbases need warehouse validation
            // CarrierGroups, Logistics hubs, NavalBases, and Factories don't have traditional airbases
            match obj.kind {
                ObjectiveKind::Airbase
                | ObjectiveKind::Farp { .. }
                | ObjectiveKind::Fob => {
                    if !self.ephemeral.airbase_by_oid.contains_key(oid) {
                        missing.push(obj.name.clone());
                    }
                }
                ObjectiveKind::CarrierGroup { .. }
                | ObjectiveKind::Logistics
                | ObjectiveKind::NavalBase
                | ObjectiveKind::Factory { .. }
                | ObjectiveKind::SpecialSamSite
                | ObjectiveKind::CommandCenter => {
                    // These objective types don't require airbase warehouses
                }
            }
        }
        if !missing.is_empty() {
            bail!("objectives missing a warehouse {:?}", missing)
        }
        // Anything still sitting in the in-flight ledger belonged to a
        // convoy/aircraft/ship from the previous mission run; those groups
        // are gone, so give the stock back before anything else touches the
        // warehouses.
        self.sync_materiel_capacity();
        self.reconcile_pending_cargo();
        self.update_supply_status().context("updating supply status")?;
        self.setup_supply_lines().context("setting up supply lines")?;
        Ok(())
    }

    pub fn admin_tick_now(&mut self) {
        match &mut self.ephemeral.logistics_stage {
            LogiStage::Init
            | LogiStage::SyncFromWarehouses { .. }
            | LogiStage::SyncToWarehouses { .. }
            | LogiStage::ExecuteTransfers { .. } => (),
            LogiStage::Complete { last_tick } => {
                *last_tick = DateTime::<Utc>::MIN_UTC;
            }
        }
    }

    pub fn admin_deliver_now(&mut self) {
        self.admin_tick_now();
        self.persisted.logistics_ticks_since_delivery = u32::MAX;
    }

    /// What `from` could hand to `to` right now: for every equipment item and
    /// liquid the source actually holds, the smaller of the destination's
    /// remaining headroom and `max_frac` of the source's stock. Mirrors what
    /// the scheduled hub distribution does, but for a single point-to-point
    /// load.
    ///
    /// Deliberately ignores the hub reserve: this builds emergency relief
    /// loads for a base that has been sitting supply-critical, and breaking
    /// into the reserve for exactly that is what the reserve is for. Routine
    /// scheduled distribution goes through the `releasable` path instead.
    fn build_transfers(
        &self,
        from: ObjectiveId,
        to: ObjectiveId,
        max_frac: f32,
    ) -> Vec<Transfer> {
        let (Some(src), Some(dst)) =
            (self.persisted.objectives.get(&from), self.persisted.objectives.get(&to))
        else {
            return vec![];
        };
        let mut out = vec![];
        let share = |stored: u32| -> u32 {
            if max_frac >= 1.0 {
                stored
            } else {
                max(1, (stored as f32 * max_frac) as u32)
            }
        };
        for (name, inv) in &src.warehouse.equipment {
            if inv.stored == 0 {
                continue;
            }
            let d = dst.get_equipment(name);
            let headroom = d.capacity.saturating_sub(d.stored);
            let amount = min(headroom, share(inv.stored));
            if amount > 0 {
                out.push(Transfer {
                    source: from,
                    target: to,
                    amount,
                    item: TransferItem::Equipment(name.clone()),
                });
            }
        }
        for (name, inv) in &src.warehouse.liquids {
            if inv.stored == 0 {
                continue;
            }
            let d = dst.get_liquids(name);
            let headroom = d.capacity.saturating_sub(d.stored);
            let amount = min(headroom, share(inv.stored));
            if amount > 0 {
                out.push(Transfer {
                    source: from,
                    target: to,
                    amount,
                    item: TransferItem::Liquid(*name),
                });
            }
        }
        out
    }

    /// Capacity to give `oid` for an item it doesn't stock yet, when a
    /// transfer of `amount` from `src` is about to land there: whatever the
    /// objective would be sized to for that item at init, if its side
    /// produces it. Only for an item the side doesn't produce does the
    /// source's capacity stand in -- and never an UNLIMITED one, which used to
    /// hand a forward FARP a million-unit warehouse for anything trucked in
    /// from an unlimited rear base.
    fn init_capacity_for(
        &self,
        oid: ObjectiveId,
        item: &TransferItem,
        src: ObjectiveId,
        amount: u32,
    ) -> u32 {
        let Some(obj) = self.persisted.objectives.get(&oid) else {
            return 0;
        };
        let src_cap = self
            .persisted
            .objectives
            .get(&src)
            .map(|o| match item {
                TransferItem::Equipment(name) => o.get_equipment(name).capacity,
                TransferItem::Liquid(name) => o.get_liquids(name).capacity,
            })
            .unwrap_or(0);
        let fallback =
            if src_cap == 0 || src_cap >= UNLIMITED_CAPACITY { amount } else { src_cap };
        let (Some(whcfg), Some(prod)) = (
            self.ephemeral.cfg.warehouse.as_ref(),
            self.ephemeral.production_by_side.get(&obj.owner),
        ) else {
            return fallback;
        };
        let hub = self.persisted.logistics_hubs.contains(&oid)
            || self.persisted.carrier_groups.contains(&oid);
        match item {
            TransferItem::Equipment(name) => match prod.equipment.get(name) {
                Some(e) if e.production > 0 => {
                    let is_airframe = is_airframe_item(name);
                    let unlimited = if is_airframe {
                        obj.unlimited_aircraft
                    } else {
                        obj.unlimited_supply
                    };
                    whcfg.capacity_for_item(
                        &obj.name,
                        is_airframe,
                        unlimited,
                        hub,
                        e.production,
                    )
                }
                _ => fallback,
            },
            TransferItem::Liquid(name) => match prod.liquids.get(name) {
                Some(qty) if *qty > 0 => {
                    whcfg.capacity_for(&obj.name, obj.unlimited_supply, hub, *qty)
                }
                _ => fallback,
            },
        }
    }

    /// Move a transfer from its source to its target in one step (hub
    /// distribution without transports, hub balancing, factory output,
    /// player supply transfers). Takes only what the source actually holds,
    /// credits through the target's capacity clamp, and puts back whatever
    /// didn't fit rather than destroying it. Returns what arrived.
    fn execute_transfer(&mut self, tr: &Transfer) -> Result<u32> {
        let taken =
            tr.take(&mut self.persisted, &self.ephemeral.to_bg, tr.source, tr.amount)?;
        if taken == 0 {
            return Ok(0);
        }
        let cap = self.init_capacity_for(tr.target, &tr.item, tr.source, taken);
        let accepted =
            tr.give(&mut self.persisted, &self.ephemeral.to_bg, tr.target, taken, cap)?;
        if accepted < taken {
            let back = taken - accepted;
            let cap = self.init_capacity_for(tr.source, &tr.item, tr.source, back);
            tr.give(&mut self.persisted, &self.ephemeral.to_bg, tr.source, back, cap)?;
        }
        self.ephemeral.dirty();
        Ok(accepted)
    }

    /// Hand a load to a transport: debit the origin (and only the origin --
    /// the destination is credited on arrival) and record the cargo in the
    /// persisted ledger under `id`. Call this only once the transport has
    /// actually spawned -- see the dispatch sites, which used to debit first
    /// and silently destroy the stock whenever the spawn turned out to be a
    /// no-op (no truck/aircraft template for the side).
    ///
    /// This used to run the whole transfer, debit AND credit, at departure,
    /// and then the arrival ran it again: every delivered load was debited
    /// twice and credited twice, and a convoy shot to pieces on the road had
    /// already delivered, so interdicting one achieved nothing.
    ///
    /// Returns the load actually taken, which is what will be delivered: a
    /// transfer is trimmed to what the origin holds, never wrapped past zero.
    fn escrow_cargo(
        &mut self,
        id: &str,
        origin: ObjectiveId,
        destination: ObjectiveId,
        side: Side,
        group: Option<GroupId>,
        transfers: &[Transfer],
        now: DateTime<Utc>,
    ) -> Vec<Transfer> {
        let mut loaded: Vec<Transfer> = Vec::with_capacity(transfers.len());
        for tr in transfers {
            match tr.take(
                &mut self.persisted,
                &self.ephemeral.to_bg,
                tr.source,
                tr.amount,
            ) {
                Ok(0) => (),
                Ok(n) => loaded.push(tr.with_amount(n)),
                Err(e) => error!("[LOGI_CARGO] loading cargo for {id}: {e:?}"),
            }
        }
        if loaded.is_empty() {
            return loaded;
        }
        let (from, to) = (
            self.persisted
                .objectives
                .get(&origin)
                .map(|o| o.name.clone())
                .unwrap_or_default(),
            self.persisted
                .objectives
                .get(&destination)
                .map(|o| o.name.clone())
                .unwrap_or_default(),
        );
        let planned: u32 =
            transfers.iter().map(|t| t.amount).fold(0, u32::saturating_add);
        let units: u32 = loaded.iter().map(|t| t.amount).fold(0, u32::saturating_add);
        info!(
            "[LOGI_CARGO] {id} loaded at {from} for {to}: {} item type(s), {units} unit(s) total{} \
             (now held in the in-flight ledger, {} load(s) outstanding)",
            loaded.len(),
            if units < planned {
                format_compact!(", {planned} planned but the origin was short")
            } else {
                CompactString::default()
            },
            self.persisted.pending_cargo.len() + 1
        );
        debug!("[LOGI_CARGO] {id} manifest: {loaded:?}");
        self.persisted.pending_cargo.insert_cow(
            CompactString::from(id),
            PendingCargo {
                origin,
                destination,
                transfers: loaded.clone(),
                departed: now,
                side: Some(side),
                group,
                credit_on_arrival: true,
            },
        );
        self.ephemeral.dirty();
        loaded
    }

    /// Escrow a just-spawned transport's load and point the route record at
    /// what was actually loaded. A transport whose origin turned out to have
    /// nothing left for it is stood down rather than sent off empty.
    fn load_transport(
        &mut self,
        kind: TransportKind,
        id: &str,
        origin: ObjectiveId,
        destination: ObjectiveId,
        transfers: &[Transfer],
        now: DateTime<Utc>,
    ) -> bool {
        let found = match kind {
            TransportKind::Convoy => {
                self.ephemeral.active_convoys.get(id).map(|c| (c.side, c.group_id))
            }
            TransportKind::Air => {
                self.ephemeral.active_air_routes.get(id).map(|r| (r.side, r.group_id))
            }
            TransportKind::Sea => {
                self.ephemeral.active_sea_routes.get(id).map(|r| (r.side, r.group_id))
            }
            TransportKind::Helo => {
                self.ephemeral.active_helo_missions.get(id).map(|m| (m.side, m.group_id))
            }
        };
        let Some((side, group)) = found else {
            return false;
        };
        let loaded =
            self.escrow_cargo(id, origin, destination, side, Some(group), transfers, now);
        if loaded.is_empty() {
            warn!(
                "[LOGI_CARGO] {id}: the origin had nothing left to load, standing the transport down"
            );
            match kind {
                TransportKind::Convoy => {
                    self.ephemeral.active_convoys.remove(id);
                }
                TransportKind::Air => {
                    self.ephemeral.active_air_routes.remove(id);
                }
                TransportKind::Sea => {
                    self.ephemeral.active_sea_routes.remove(id);
                }
                TransportKind::Helo => {
                    self.ephemeral.active_helo_missions.remove(id);
                }
            }
            self.drop_transport_group(group);
            return false;
        }
        match kind {
            TransportKind::Convoy => {
                if let Some(c) = self.ephemeral.active_convoys.get_mut(id) {
                    c.transfers = loaded;
                }
            }
            TransportKind::Air => {
                if let Some(r) = self.ephemeral.active_air_routes.get_mut(id) {
                    r.transfers = loaded;
                }
            }
            TransportKind::Sea => {
                if let Some(r) = self.ephemeral.active_sea_routes.get_mut(id) {
                    r.transfers = loaded;
                }
            }
            TransportKind::Helo => {
                if let Some(m) = self.ephemeral.active_helo_missions.get_mut(id) {
                    m.kind = HeloMissionKind::ResourceDelivery { transfers: loaded };
                }
            }
        }
        true
    }

    /// Load a transport that lives outside the campaign db (a supply train):
    /// a batch of `origin`'s surplus, up to `per_item_cap` of each item and
    /// what `destination` has room for, taken out of `origin` now and held
    /// in the in-flight ledger under `id` until `deliver_unmanaged_cargo`,
    /// `lose_unmanaged_cargo` or `refund_unmanaged_cargo`. A restart refunds
    /// it like any other load. Returns what was loaded (empty = nothing to
    /// carry).
    pub(crate) fn load_unmanaged_cargo(
        &mut self,
        id: &str,
        origin: ObjectiveId,
        destination: ObjectiveId,
        side: Side,
        per_item_cap: u32,
        now: DateTime<Utc>,
    ) -> Result<Vec<Transfer>> {
        let transfers =
            self.build_helo_supply_transfer(origin, destination, per_item_cap)?;
        Ok(self.escrow_cargo(id, origin, destination, side, None, &transfers, now))
    }

    pub(crate) fn deliver_unmanaged_cargo(&mut self, id: &str, side: Side) {
        self.deliver_cargo(id, side)
    }

    pub(crate) fn lose_unmanaged_cargo(&mut self, id: &str) {
        self.lose_cargo(id)
    }

    pub(crate) fn refund_unmanaged_cargo(&mut self, id: &str) {
        self.refund_cargo(id)
    }

    /// Remove a finished transport's group from the campaign (and DCS), if it
    /// is still there. A transport that ended any way other than a clean
    /// delivery used to be left in the save forever.
    fn drop_transport_group(&mut self, gid: GroupId) {
        if self.persisted.groups.get(&gid).is_some()
            && let Err(e) = self.delete_group(&gid)
        {
            warn!("failed to remove logistics transport group {gid}: {e:?}");
        }
    }

    /// Put `transfers` back into `origin`, unless it has changed hands since
    /// the load left (`side` is the load's owner; unknown for pre-ledger
    /// saves). Capped at capacity like any credit. Returns units returned.
    fn return_to_origin(
        &mut self,
        id: &str,
        origin: ObjectiveId,
        side: Option<Side>,
        transfers: &[Transfer],
    ) -> u32 {
        let owned = self
            .persisted
            .objectives
            .get(&origin)
            .map(|o| side.is_none_or(|s| o.owner == s))
            .unwrap_or(false);
        let name = self
            .persisted
            .objectives
            .get(&origin)
            .map(|o| o.name.clone())
            .unwrap_or_default();
        if !owned {
            let units: u32 =
                transfers.iter().map(|t| t.amount).fold(0, u32::saturating_add);
            info!(
                "[LOGI_CARGO] {id}: origin {name} is no longer ours either, {units} unit(s) lost"
            );
            return 0;
        }
        let mut returned = 0u32;
        for tr in transfers {
            let cap = self.init_capacity_for(origin, &tr.item, origin, tr.amount);
            match tr.give(
                &mut self.persisted,
                &self.ephemeral.to_bg,
                origin,
                tr.amount,
                cap,
            ) {
                Ok(n) => returned = returned.saturating_add(n),
                Err(e) => error!("[LOGI_CARGO] returning cargo for {id}: {e:?}"),
            }
        }
        self.ephemeral.dirty();
        returned
    }

    /// The load arrived: credit the destination and drop the ledger entry.
    /// A destination that changed hands while the load was on its way doesn't
    /// get it -- it goes back to the origin. Anything that no longer fits
    /// (the base was topped up meanwhile) goes back too.
    fn deliver_cargo(&mut self, id: &str, side: Side) {
        let key = CompactString::from(id);
        let Some(p) = self.persisted.pending_cargo.get(&key).cloned() else {
            warn!("[LOGI_CARGO] {id} arrived with no ledger entry, nothing to deliver");
            return;
        };
        self.persisted.pending_cargo.remove_cow(&key);
        self.ephemeral.dirty();
        if !p.credit_on_arrival {
            // Written by the old escrow, which already credited the
            // destination when the load left.
            debug!(
                "[LOGI_CARGO] {id} arrived (pre-change load, already credited at departure)"
            );
            return;
        }
        let dest = self
            .persisted
            .objectives
            .get(&p.destination)
            .map(|o| (o.owner, o.name.clone()));
        let dest_name = match dest {
            Some((owner, name)) if owner == side => name,
            other => {
                let name = other.map(|(_, n)| n).unwrap_or_default();
                let back = self.return_to_origin(id, p.origin, Some(side), &p.transfers);
                info!(
                    "[LOGI_CARGO] {id} reached {name} but it has changed hands, {back} unit(s) \
                     returned to the origin"
                );
                return;
            }
        };
        let mut units = 0u32;
        let mut overflow: Vec<Transfer> = vec![];
        for tr in &p.transfers {
            let cap =
                self.init_capacity_for(p.destination, &tr.item, p.origin, tr.amount);
            match tr.give(
                &mut self.persisted,
                &self.ephemeral.to_bg,
                p.destination,
                tr.amount,
                cap,
            ) {
                Ok(n) => {
                    units = units.saturating_add(n);
                    if n < tr.amount {
                        overflow.push(tr.with_amount(tr.amount - n));
                    }
                }
                Err(e) => error!("[LOGI_CARGO] delivering cargo for {id}: {e:?}"),
            }
        }
        let back = if overflow.is_empty() {
            0
        } else {
            self.return_to_origin(id, p.origin, Some(side), &overflow)
        };
        info!(
            "[LOGI_CARGO] {id} delivered {units} unit(s) to {dest_name} after {} min{}",
            (self.ephemeral.now() - p.departed).num_minutes(),
            if overflow.is_empty() {
                CompactString::default()
            } else {
                format_compact!(
                    ", {back} unit(s) that no longer fit went back to the origin"
                )
            }
        );
    }

    /// The transport was destroyed (or vanished) with the load aboard: the
    /// cargo is gone. That is what makes cutting a supply line worth doing.
    fn lose_cargo(&mut self, id: &str) {
        let key = CompactString::from(id);
        if let Some(p) = self.persisted.pending_cargo.get(&key).cloned() {
            let units: u32 =
                p.transfers.iter().map(|t| t.amount).fold(0, u32::saturating_add);
            info!(
                "[LOGI_CARGO] {id} lost with its transport after {} min, {units} unit(s) destroyed",
                (self.ephemeral.now() - p.departed).num_minutes()
            );
            self.persisted.pending_cargo.remove_cow(&key);
            self.ephemeral.dirty();
        } else {
            debug!("[LOGI_CARGO] {id} lost with no ledger entry");
        }
    }

    /// The load can never arrive (transport wedged and timed out, mission
    /// reloaded out from under it): put the stock back in the origin
    /// warehouse and drop the ledger entry.
    fn refund_cargo(&mut self, id: &str) {
        let key = CompactString::from(id);
        let Some(pending) = self.persisted.pending_cargo.get(&key).cloned() else {
            debug!("[LOGI_CARGO] {id} had nothing to refund");
            return;
        };
        self.persisted.pending_cargo.remove_cow(&key);
        self.ephemeral.dirty();
        if !pending.credit_on_arrival {
            // The old escrow credited the destination at departure, so the
            // destination already holds this load; handing it back to the
            // origin as well would mint it.
            info!(
                "[LOGI_CARGO] {id} dropped from the ledger without a refund (pre-change load, \
                 the destination was already credited when it left)"
            );
            return;
        }
        let back =
            self.return_to_origin(id, pending.origin, pending.side, &pending.transfers);
        info!(
            "[LOGI_CARGO] {id} refunded to {}: {back} unit(s) returned after {} min in transit",
            self.persisted
                .objectives
                .get(&pending.origin)
                .map(|o| o.name.clone())
                .unwrap_or_default(),
            (self.ephemeral.now() - pending.departed).num_minutes()
        );
    }

    /// Called once at mission load. Every ledger entry that survived into a
    /// new mission belongs to a transport that no longer exists, so its
    /// cargo goes back to the origin warehouse and its group comes out of the
    /// save. Without this, each restart permanently deleted whatever was in
    /// transit -- a steady, invisible drain on both coalitions' supply.
    pub(super) fn reconcile_pending_cargo(&mut self) {
        let outstanding: Vec<(CompactString, Option<GroupId>)> = self
            .persisted
            .pending_cargo
            .into_iter()
            .map(|(id, p)| (id.clone(), p.group))
            .collect();
        if !outstanding.is_empty() {
            info!(
                "[WAREHOUSE] refunding {} in-flight cargo load(s) orphaned by the mission restart",
                outstanding.len()
            );
        }
        for (id, group) in outstanding {
            if let Some(gid) = group {
                self.drop_transport_group(gid);
            }
            self.refund_cargo(&id);
        }
        self.sweep_orphan_transport_groups();
    }

    /// Transport groups (convoys, cargo flights, supply ships, AI helos) are
    /// tracked in ephemeral state only, but their group records live in the
    /// save and are never respawned. Every one that was on the road at a
    /// restart -- and, before `drop_transport_group`, every one that was
    /// destroyed -- stayed in the save forever. Only called at load, when no
    /// transport can legitimately exist yet.
    fn sweep_orphan_transport_groups(&mut self) {
        use crate::db::group::DeployKind;
        let mut templates: SmallVec<[&str; 16]> = smallvec![];
        if let Some(w) = self.ephemeral.cfg.warehouse.as_ref() {
            if let Some(c) = w.convoy.as_ref() {
                templates.extend(c.truck_template.values().map(|t| t.as_str()));
                templates.extend(c.fuel_template.values().map(|t| t.as_str()));
            }
            if let Some(a) = w.air_logistics.as_ref() {
                templates.extend(a.aircraft_template.values().map(|t| t.as_str()));
            }
            if let Some(s) = w.sea_logistics.as_ref() {
                templates.extend(s.ship_template.values().map(|t| t.as_str()));
            }
        }
        if let Some(h) = self.ephemeral.cfg.helo_insertion.as_ref() {
            templates.extend(h.aircraft_template.values().map(|t| t.as_str()));
        }
        if templates.is_empty() {
            return;
        }
        let orphans: SmallVec<[GroupId; 16]> = self
            .persisted
            .groups
            .into_iter()
            .filter(|(gid, g)| {
                matches!(g.origin, DeployKind::Objective { .. })
                    && self.persisted.objectives_by_group.get(*gid).is_none()
                    && templates.contains(&g.template_name.as_str())
            })
            .map(|(gid, _)| *gid)
            .collect();
        drop(templates);
        if orphans.is_empty() {
            return;
        }
        for gid in &orphans {
            if let Err(e) = self.delete_group(gid) {
                warn!("[WAREHOUSE] could not drop orphaned transport group {gid}: {e:?}");
            }
        }
        info!(
            "[WAREHOUSE] dropped {} logistics transport group(s) left in the save by earlier missions",
            orphans.len()
        );
    }

    /// Objectives with a DCS warehouse, i.e. the ones the sync stages visit.
    fn warehouse_objectives(&self) -> SmallVec<[ObjectiveId; 128]> {
        self.persisted
            .objectives
            .into_iter()
            .filter(|(id, obj)| {
                !obj.kind.is_special_sam_site()
                    && self.ephemeral.airbase_by_oid.contains_key(id)
            })
            .map(|(id, _)| *id)
            .collect()
    }

    /// Objectives without a DCS warehouse (most hubs, factories) are never
    /// reconciled, so nothing ever put their model back inside capacity --
    /// a count that had wrapped stayed wrapped for the rest of the campaign.
    fn clamp_unsynced_warehouses(&mut self) {
        let offenders: SmallVec<[ObjectiveId; 16]> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(id, obj)| {
                !self.ephemeral.airbase_by_oid.contains_key(id)
                    && (obj
                        .warehouse
                        .equipment
                        .into_iter()
                        .any(|(_, i)| push_value(i) != i.stored)
                        || obj
                            .warehouse
                            .liquids
                            .into_iter()
                            .any(|(_, i)| push_value(i) != i.stored))
            })
            .map(|(id, _)| *id)
            .collect();
        for oid in offenders {
            let Some(obj) = self.persisted.objectives.get_mut_cow(&oid) else {
                continue;
            };
            for (name, inv) in obj.warehouse.equipment.iter_mut_cow() {
                let v = push_value(inv);
                if v != inv.stored {
                    warn!(
                        "[WAREHOUSE] {} {name}: held {} against capacity {}, clamped to {v}",
                        obj.name, inv.stored, inv.capacity
                    );
                    inv.stored = v;
                }
            }
            for (name, inv) in obj.warehouse.liquids.iter_mut_cow() {
                let v = push_value(inv);
                if v != inv.stored {
                    warn!(
                        "[WAREHOUSE] {} {name:?}: held {} against capacity {}, clamped to {v}",
                        obj.name, inv.stored, inv.capacity
                    );
                    inv.stored = v;
                }
            }
            self.ephemeral.dirty();
        }
    }

    pub fn logistics_step(
        &mut self,
        lua: MizLua,
        perf: &mut PerfInner,
        ts: DateTime<Utc>,
    ) -> Result<()> {
        if let Some(wcfg) = self.ephemeral.cfg.warehouse.as_ref() {
            let freq = Duration::minutes(wcfg.tick as i64);
            let ticks_per_delivery = wcfg.ticks_per_delivery;
            let start_ts = Utc::now();
            // Every step, whatever stage the pass is in: a transport arriving
            // mid-pass is credited as unsynced model change and reconciled into
            // DCS by whichever sync reaches its destination next.
            self.manage_transports(lua, perf, ts);
            match &mut self.ephemeral.logistics_stage {
                LogiStage::Init => {
                    let objectives = self.warehouse_objectives();
                    self.ephemeral.logistics_stage =
                        LogiStage::SyncToWarehouses { objectives }
                }
                LogiStage::Complete { last_tick } if ts - *last_tick >= freq => {
                    self.clamp_unsynced_warehouses();
                    let objectives = self.warehouse_objectives();
                    self.ephemeral.logistics_stage =
                        LogiStage::SyncFromWarehouses { objectives };
                }
                LogiStage::Complete { last_tick: _ } => (),
                LogiStage::SyncFromWarehouses { objectives } => match objectives.pop() {
                    Some(oid) => {
                        // This queue was snapshotted when the stage began and drains
                        // slowly (one objective per tick); by the time a given entry
                        // is reached its airbase registration may legitimately be
                        // gone (owner change, pad respawn, objective destroyed) --
                        // that's an expected race against the slow drain, not a real
                        // failure, so skip quietly instead of erroring every time.
                        if self.ephemeral.airbase_by_oid.contains_key(&oid)
                            && !self.ephemeral.airbase_gone_recently(&oid, ts)
                        {
                            let start_ts = Utc::now();
                            if let Err(e) = self.sync_warehouse_to_objective(lua, oid) {
                                if self.ephemeral.airbase_gone.contains_key(&oid) {
                                    debug!(
                                        "failed to sync objective {oid} from warehouse {:?}",
                                        e
                                    )
                                } else {
                                    error!(
                                        "failed to sync objective {oid} from warehouse {:?}",
                                        e
                                    )
                                }
                            }
                            record_perf(&mut perf.logistics_sync_from, start_ts);
                        }
                        // Supply critical alert check
                        let threshold = self.ephemeral.cfg.supply_alert_threshold;
                        if threshold > 0
                            && let Some(obj) = self.persisted.objectives.get(&oid)
                        {
                            // Driven off the same three numbers the
                            // objective's own F10 label shows. This used to
                            // fire if ANY single warehouse entry was under
                            // the threshold -- including airframes and item
                            // types whose production weight is near zero, so
                            // they barely move the mean. A base could
                            // therefore carry a red "LOW SUPPLY < 25%"
                            // marker while its label right next to it read
                            // "Supply: 100", which is exactly what players
                            // reported at Gaziantep. The two can no longer
                            // disagree.
                            // dcso3 re-exports its own String into this module.
                            let mut short: Vec<std::string::String> = Vec::new();
                            if obj.supply < threshold {
                                short.push(format!("munitions {}%", obj.supply));
                            }
                            if obj.fuel < threshold {
                                short.push(format!("fuel {}%", obj.fuel));
                            }
                            if obj.aircraft < threshold {
                                short.push(format!("aircraft {}%", obj.aircraft));
                            }
                            let is_low = !short.is_empty();
                            let side = obj.owner;
                            let name = obj.name.clone();
                            if is_low {
                                let newly_warned =
                                    !self.ephemeral.supply_warned.contains_key(&oid);
                                self.ephemeral.supply_warned.entry(oid).or_insert(ts);
                                if newly_warned {
                                    let pos = obj.zone.pos();
                                    let detail = short.join(" / ");
                                    let (ml, msgs) = self.ephemeral.map_layer_and_msgs();
                                    ml.on_supply_critical(
                                        oid, pos, side, &name, &detail, msgs,
                                    );
                                }
                            } else {
                                self.ephemeral.supply_warned.remove(&oid);
                                let (ml, msgs) = self.ephemeral.map_layer_and_msgs();
                                ml.on_supply_recovered(&oid, msgs);
                            }
                        }
                    }
                    None => {
                        let sts = Utc::now();
                        let transfers = if self.persisted.logistics_ticks_since_delivery
                            >= ticks_per_delivery
                        {
                            self.persisted.logistics_ticks_since_delivery = 0;
                            let v = match self.deliver_production(lua, ts) {
                                Ok(v) => v,
                                Err(e) => {
                                    error!("failed to deliver production {:?}", e);
                                    vec![]
                                }
                            };
                            record_perf(&mut perf.logistics_deliver, sts);
                            v
                        } else {
                            self.persisted.logistics_ticks_since_delivery = self
                                .persisted
                                .logistics_ticks_since_delivery
                                .saturating_add(1);
                            let v = match self
                                .deliver_supplies_from_logistics_hubs(lua, ts)
                            {
                                Ok(v) => v,
                                Err(e) => {
                                    error!(
                                        "failed to deliver supplies from hubs {:?}",
                                        e
                                    );
                                    vec![]
                                }
                            };
                            record_perf(&mut perf.logistics_distribute, sts);
                            v
                        };
                        self.ephemeral.logistics_stage =
                            LogiStage::ExecuteTransfers { transfers };
                    }
                },
                LogiStage::ExecuteTransfers { transfers } if transfers.is_empty() => {
                    let st = Utc::now();
                    self.auto_dispatch_relief(lua, ts);
                    self.balance_logistics_hubs()?;
                    // Straight on to the sync. Transports are polled on their own
                    // (manage_transports) instead of holding the pass open until
                    // the last one arrives.
                    let objectives = self.warehouse_objectives();
                    self.ephemeral.logistics_stage =
                        LogiStage::SyncToWarehouses { objectives };
                    record_perf(&mut perf.logistics_transfer, st);
                }
                LogiStage::ExecuteTransfers { transfers } => {
                    let st = Utc::now();
                    let mut batch = mem::take(transfers);
                    while let Some(tr) = batch.pop() {
                        if let Err(e) = self.execute_transfer(&tr) {
                            error!("executing transfer {:?} {e:?}", tr)
                        }
                        if Utc::now() - st > Duration::milliseconds(6) {
                            break;
                        }
                    }
                    // Whatever didn't fit in this step's time slice waits for the
                    // next one.
                    if let LogiStage::ExecuteTransfers { transfers } =
                        &mut self.ephemeral.logistics_stage
                    {
                        transfers.extend(batch);
                    }
                    record_perf(&mut perf.logistics_transfer, st);
                }
                LogiStage::SyncToWarehouses { objectives } => match objectives.pop() {
                    None => {
                        self.ephemeral.logistics_stage =
                            LogiStage::Complete { last_tick: ts }
                    }
                    Some(oid) => {
                        // See the matching comment in SyncFromWarehouses above: this
                        // queue drains slowly and an entry's airbase registration can
                        // legitimately disappear before it's reached.
                        if self.ephemeral.airbase_by_oid.contains_key(&oid)
                            && !self.ephemeral.airbase_gone_recently(&oid, ts)
                        {
                            let start_ts = Utc::now();
                            if let Err(e) = self.sync_objective_to_warehouse(lua, oid) {
                                if self.ephemeral.airbase_gone.contains_key(&oid) {
                                    debug!(
                                        "failed to sync objective {oid} to warehouse {:?}",
                                        e
                                    )
                                } else {
                                    error!(
                                        "failed to sync objective {oid} to warehouse {:?}",
                                        e
                                    )
                                }
                            }
                            record_perf(&mut perf.logistics_sync_to, start_ts);
                        }
                    }
                },
            }
            record_perf(&mut perf.logistics, start_ts);
        }
        Ok(())
    }

    /// Relief for a base that has sat supply-critical past
    /// `supply_auto_convoy_delay_secs`: a load from its hub, by road, or by
    /// air if the road is cut. Goes through the same transport caps as the
    /// scheduled dispatch -- it used to spawn a convoy for every warned base
    /// regardless of `max_concurrent_convoys`, straight through enemy
    /// territory, and never considered an airlift.
    fn auto_dispatch_relief(&mut self, lua: MizLua, ts: DateTime<Utc>) {
        let auto_delay_secs = self.ephemeral.cfg.supply_auto_convoy_delay_secs;
        let threshold = self.ephemeral.cfg.supply_alert_threshold as u32;
        let Some(whcfg) = self.ephemeral.cfg.warehouse.as_ref() else {
            return;
        };
        let convoy_max = whcfg
            .convoy
            .as_ref()
            .filter(|c| c.enabled)
            .map(|c| c.max_concurrent_convoys as usize);
        let air_max = whcfg
            .air_logistics
            .as_ref()
            .filter(|a| a.enabled)
            .map(|a| a.max_concurrent_routes as usize);
        let (front_line_routing, route_margin) =
            (whcfg.front_line_routing, whcfg.route_block_margin_m);
        let Some(convoy_max) = convoy_max else {
            return;
        };
        if auto_delay_secs == 0 {
            return;
        }
        let auto_delay = chrono::Duration::seconds(auto_delay_secs as i64);
        // Collect objectives that have been warned long enough and still need supply
        let auto_dispatch: Vec<ObjectiveId> = self
            .ephemeral
            .supply_warned
            .iter()
            .filter(|(_, warned_at)| ts - **warned_at >= auto_delay)
            .filter_map(|(oid, _)| {
                self.persisted.objectives.get(oid).and_then(|obj| {
                    let still_low =
                        obj.warehouse.equipment.into_iter().any(|(_, inv)| {
                            inv.capacity > 0
                                && inv
                                    .percent()
                                    .map(|p| (p as u32) < threshold)
                                    .unwrap_or(false)
                        });
                    // Only dispatch if nothing is already heading to this objective
                    let already_en_route = self
                        .ephemeral
                        .active_convoys
                        .values()
                        .any(|c| c.destination == *oid)
                        || self
                            .ephemeral
                            .active_air_routes
                            .values()
                            .any(|r| r.destination == *oid);
                    if still_low && !already_en_route { Some(*oid) } else { None }
                })
            })
            .collect();

        for dest_oid in auto_dispatch {
            // Find the logistics hub that serves this objective
            let hub_oid = self
                .persisted
                .logistics_hubs
                .into_iter()
                .filter(|lid| {
                    let logi = self.persisted.objectives.get(*lid);
                    let dest = self.persisted.objectives.get(&dest_oid);
                    match (logi, dest) {
                        (Some(l), Some(d)) => {
                            l.owner == d.owner
                                && l.warehouse.destination.contains(&dest_oid)
                        }
                        _ => false,
                    }
                })
                .copied()
                .next();
            let Some(hub) = hub_oid else {
                continue;
            };
            let (Some(hub_obj), Some(dest_obj)) = (
                self.persisted.objectives.get(&hub),
                self.persisted.objectives.get(&dest_oid),
            ) else {
                continue;
            };
            let side = dest_obj.owner;
            let dest_name = dest_obj.name.clone();
            let road_cut = front_line_routing
                && delivery_route_interdicted(
                    &self.persisted,
                    side,
                    hub_obj.zone.pos(),
                    dest_obj.zone.pos(),
                    route_margin,
                );
            let convoys_out =
                self.ephemeral.active_convoys.values().filter(|c| c.side == side).count();
            let air_out = self
                .ephemeral
                .active_air_routes
                .values()
                .filter(|r| r.side == side)
                .count();
            let kind = if !road_cut && convoys_out < convoy_max {
                TransportKind::Convoy
            } else if road_cut && air_max.is_some_and(|m| air_out < m) {
                TransportKind::Air
            } else {
                debug!(
                    "AUTO-DISPATCH: no relief for {dest_name} (road cut {road_cut}, convoys \
                     {convoys_out}/{convoy_max}, air {air_out}/{air_max:?})"
                );
                continue;
            };
            // Work out what the hub can actually send. This used to pass an
            // empty transfer list, so the relief convoy drove the length of
            // the map and delivered precisely nothing.
            let load = self.build_transfers(hub, dest_oid, 1.0);
            if load.is_empty() {
                debug!(
                    "AUTO-DISPATCH: nothing to send to {} (hub empty or destination full)",
                    dest_name
                );
                continue;
            }
            let spawned = match kind {
                TransportKind::Air => self.spawn_air_logistics_route(
                    lua,
                    hub,
                    dest_oid,
                    ConvoyCargoType::Mixed,
                    load.clone(),
                    ts,
                ),
                _ => self.spawn_supply_convoy(
                    lua,
                    hub,
                    dest_oid,
                    ConvoyCargoType::Mixed,
                    load.clone(),
                    ts,
                ),
            };
            match spawned {
                Ok(Some(id)) => {
                    if self.load_transport(kind, &id, hub, dest_oid, &load, ts) {
                        self.ephemeral.last_dispatch_to.insert(dest_oid, ts);
                        info!(
                            "AUTO-DISPATCH: supply {} → {} ({} item(s))",
                            if kind == TransportKind::Air { "flight" } else { "convoy" },
                            dest_name,
                            load.len()
                        );
                        self.ephemeral.supply_warned.insert(dest_oid, ts);
                    }
                }
                Ok(None) => (),
                Err(e) => {
                    error!("auto relief dispatch to {} failed: {e:?}", dest_name);
                }
            }
        }
    }

    /// The theatre HQ's resupply (`crate::hq`): the relief run
    /// `auto_dispatch_relief` sends on its own, but to `dest` now -- from the
    /// hub that serves it, by road, or by air where the road is cut. Ok is
    /// the transport's id and what kind of transport it is.
    pub(crate) fn hq_dispatch_supply(
        &mut self,
        lua: MizLua,
        side: Side,
        dest: ObjectiveId,
        ts: DateTime<Utc>,
    ) -> Result<(CompactString, &'static str)> {
        let whcfg = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .ok_or_else(|| anyhow!("the warehouse system is off"))?;
        let convoy_max = whcfg
            .convoy
            .as_ref()
            .filter(|c| c.enabled)
            .map(|c| c.max_concurrent_convoys as usize)
            .ok_or_else(|| anyhow!("convoys are off"))?;
        let air_max = whcfg
            .air_logistics
            .as_ref()
            .filter(|a| a.enabled)
            .map(|a| a.max_concurrent_routes as usize);
        let (front_line_routing, route_margin) =
            (whcfg.front_line_routing, whcfg.route_block_margin_m);
        let dest_obj = objective!(self, &dest)?;
        if dest_obj.owner != side {
            bail!("{} is not ours", dest_obj.name);
        }
        let dest_name = dest_obj.name.clone();
        let dest_pos = dest_obj.zone.pos();
        let hub = self
            .persisted
            .logistics_hubs
            .into_iter()
            .filter(|lid| {
                self.persisted.objectives.get(*lid).is_some_and(|l| {
                    l.owner == side && l.warehouse.destination.contains(&dest)
                })
            })
            .copied()
            .next()
            .ok_or_else(|| anyhow!("no logistics hub of ours serves {dest_name}"))?;
        let hub_pos = objective!(self, &hub)?.zone.pos();
        let road_cut = front_line_routing
            && delivery_route_interdicted(
                &self.persisted,
                side,
                hub_pos,
                dest_pos,
                route_margin,
            );
        let convoys_out =
            self.ephemeral.active_convoys.values().filter(|c| c.side == side).count();
        let air_out =
            self.ephemeral.active_air_routes.values().filter(|r| r.side == side).count();
        let kind = if !road_cut && convoys_out < convoy_max {
            TransportKind::Convoy
        } else if road_cut && air_max.is_some_and(|m| air_out < m) {
            TransportKind::Air
        } else {
            bail!(
                "no transport free for {dest_name} (road cut {road_cut}, convoys {convoys_out}/{convoy_max}, cargo flights {air_out}/{air_max:?})"
            )
        };
        let load = self.build_transfers(hub, dest, 1.0);
        if load.is_empty() {
            bail!(
                "nothing to send to {dest_name}: the hub is empty or {dest_name} is full"
            );
        }
        let spawned = match kind {
            TransportKind::Air => self.spawn_air_logistics_route(
                lua,
                hub,
                dest,
                ConvoyCargoType::Mixed,
                load.clone(),
                ts,
            ),
            _ => self.spawn_supply_convoy(
                lua,
                hub,
                dest,
                ConvoyCargoType::Mixed,
                load.clone(),
                ts,
            ),
        }?;
        let id = spawned.ok_or_else(|| anyhow!("the transport would not spawn"))?;
        if !self.load_transport(kind, &id, hub, dest, &load, ts) {
            bail!("the hub had nothing left to load");
        }
        self.ephemeral.last_dispatch_to.insert(dest, ts);
        let how =
            if kind == TransportKind::Air { "cargo flight" } else { "supply convoy" };
        info!("HQ DISPATCH: {how} {id} -> {dest_name} ({} item(s))", load.len());
        Ok((id, how))
    }

    /// Settle a transport that has ended, however it ended, and take its
    /// group out of the campaign.
    fn finish_transport(
        &mut self,
        id: &str,
        side: Side,
        gid: GroupId,
        end: TransportEnd,
    ) {
        self.ephemeral.note_transport_outcome(id, end == TransportEnd::Delivered);
        match end {
            TransportEnd::Delivered => self.deliver_cargo(id, side),
            TransportEnd::Lost => self.lose_cargo(id),
            TransportEnd::Returned => self.refund_cargo(id),
        }
        self.drop_transport_group(gid);
    }

    /// The ramp watch is removing `gid` because it never left its field: if
    /// that is a cargo flight, end its route with the load handed back (and
    /// the group removed). False when `gid` flies no air route.
    pub(super) fn return_stuck_air_route(&mut self, gid: GroupId) -> bool {
        let Some((id, side)) = self
            .ephemeral
            .active_air_routes
            .iter()
            .find(|(_, r)| r.group_id == gid)
            .map(|(id, r)| (id.clone(), r.side))
        else {
            return false;
        };
        info!("Air route {id} never got off its hub, returning its load");
        self.ephemeral.active_air_routes.remove(&id);
        self.finish_transport(&id, side, gid, TransportEnd::Returned);
        true
    }

    /// Poll every in-flight convoy, cargo flight and supply ship.
    fn manage_transports(
        &mut self,
        lua: MizLua,
        perf: &mut PerfInner,
        ts: DateTime<Utc>,
    ) {
        if !self.ephemeral.active_convoys.is_empty() {
            let st = Utc::now();
            self.manage_convoys(lua, ts);
            record_perf(&mut perf.logistics_convoy, st);
        }
        if !self.ephemeral.active_air_routes.is_empty() {
            let st = Utc::now();
            self.manage_air_routes(lua, ts);
            record_perf(&mut perf.logistics_air_routes, st);
        }
        if !self.ephemeral.active_sea_routes.is_empty() {
            let st = Utc::now();
            self.manage_sea_routes(lua, ts);
            record_perf(&mut perf.logistics_sea_routes, st);
        }
    }

    fn manage_convoys(&mut self, lua: MizLua, ts: DateTime<Utc>) {
        let st = Utc::now();
        let Some((delivery_distance, check_interval_secs, max_transit, trailer_pairs)) =
            self.ephemeral.cfg.warehouse.as_ref().and_then(|w| w.convoy.as_ref()).map(
                |c| {
                    (
                        c.delivery_distance,
                        c.check_interval_secs,
                        Duration::minutes(c.max_transit_minutes as i64),
                        c.trailer_pairs.clone(),
                    )
                },
            )
        else {
            // Convoy config gone (edited out mid-mission): nothing can track
            // these any more, so bring every load home. This used to have no
            // branch at all and the stage machine sat waiting on convoys forever.
            let orphaned: Vec<(ConvoyId, Side, GroupId)> = self
                .ephemeral
                .active_convoys
                .drain()
                .map(|(id, c)| (id, c.side, c.group_id))
                .collect();
            for (id, side, gid) in orphaned {
                self.finish_transport(&id, side, gid, TransportEnd::Returned);
            }
            return;
        };
        let mut finished: Vec<(ConvoyId, Side, GroupId, TransportEnd)> = Vec::new();
        for convoy_id in self.ephemeral.active_convoys.keys().cloned().collect::<Vec<_>>()
        {
            if let Some(convoy) = self.ephemeral.active_convoys.get_mut(&convoy_id) {
                let (side, gid) = (convoy.side, convoy.group_id);
                // A convoy that has been on the road far longer than the trip
                // could take is wedged on terrain -- DCS ground pathing does
                // this routinely. Turn it back rather than leaving it parked
                // forever holding cargo that can never arrive.
                if max_transit > Duration::zero()
                    && ts - convoy.spawn_time > convoy.max_transit(max_transit)
                {
                    warn!("Convoy {convoy_id} timed out in transit, returning its load");
                    finished.push((convoy_id.clone(), side, gid, TransportEnd::Returned));
                    continue;
                }
                // Check if enough time has passed since last check
                if (ts - convoy.last_check).num_seconds() < check_interval_secs as i64 {
                    continue;
                }
                convoy.last_check = ts;

                let group_name = match group!(self, &convoy.group_id) {
                    Ok(g) => g.name.clone(),
                    Err(_) => {
                        warn!("Convoy {} group not found in database", convoy.id);
                        convoy.state = ConvoyState::Destroyed;
                        finished.push((convoy_id.clone(), side, gid, TransportEnd::Lost));
                        continue;
                    }
                };

                match convoy.check_status(lua, &group_name) {
                    ConvoyState::InTransit => {
                        let dest_obj = match self
                            .persisted
                            .objectives
                            .get(&convoy.destination)
                        {
                            Some(o) => o,
                            None => {
                                warn!(
                                    "Convoy {} destination {:?} no longer exists, returning its load",
                                    convoy.id, convoy.destination
                                );
                                finished.push((
                                    convoy_id.clone(),
                                    side,
                                    gid,
                                    TransportEnd::Returned,
                                ));
                                continue;
                            }
                        };
                        'transit: {
                            if convoy.check_delivery(dest_obj.pos(), delivery_distance) {
                                info!(
                                    "Convoy {} delivered to {}",
                                    convoy.id, dest_obj.name
                                );
                                // Despawned by finish_transport -- without that they
                                // park at the destination forever and every
                                // well-supplied base ends up ringed with dead convoys.
                                finished.push((
                                    convoy_id.clone(),
                                    side,
                                    gid,
                                    TransportEnd::Delivered,
                                ));
                                break 'transit;
                            }
                            if !convoy.ai_set {
                                match dcso3::group::Group::get_by_name(lua, &group_name)
                                    .and_then(|g| set_convoy_ai(&g))
                                {
                                    Ok(()) => convoy.ai_set = true,
                                    Err(e) => warn!(
                                        "Convoy {}: could not set its AI options: {e:?}",
                                        convoy.id
                                    ),
                                }
                            }
                            // DCS ground columns wedge: a halt they never resume
                            // from, a wreck or a bridge on the road, an "On Road"
                            // leg that ends short of the base. Waiting out the
                            // transit timeout left the cargo parked for hours.
                            let pos = convoy.last_pos;
                            if !convoy_stalled(
                                &mut convoy.progress_pos,
                                &mut convoy.moved_at,
                                pos,
                                ts,
                            ) {
                                break 'transit;
                            }
                            let dest_pos = dest_obj.pos();
                            let dist = (pos - dest_pos).norm();
                            if dist <= (delivery_distance * 3.).max(STALL_ARRIVED_M) {
                                info!(
                                    "Convoy {} stopped {:.0} m short of {} where its road ends, delivered",
                                    convoy.id, dist, dest_obj.name
                                );
                                convoy.state = ConvoyState::Delivered;
                                finished.push((
                                    convoy_id.clone(),
                                    side,
                                    gid,
                                    TransportEnd::Delivered,
                                ));
                            } else if convoy.reroutes < MAX_REROUTES {
                                convoy.reroutes += 1;
                                let cross_country = convoy.reroutes > 1;
                                // give the new route its own stall window
                                convoy.moved_at = Some(ts);
                                let label = format_compact!(
                                    "Convoy {} re-route {}",
                                    convoy.id,
                                    convoy.reroutes
                                );
                                match reroute_convoy(
                                    lua,
                                    &group_name,
                                    pos,
                                    dest_pos,
                                    convoy.speed_mps.max(1.),
                                    cross_country,
                                    &trailer_pairs,
                                    &label,
                                ) {
                                    Ok(()) => info!(
                                        "Convoy {} stuck {:.1} km from {}, re-routed {}",
                                        convoy.id,
                                        dist / 1000.,
                                        dest_obj.name,
                                        if cross_country {
                                            "cross-country"
                                        } else {
                                            "by road"
                                        }
                                    ),
                                    Err(e) => warn!(
                                        "Convoy {} stuck, re-route failed: {e:?}",
                                        convoy.id
                                    ),
                                }
                            } else {
                                warn!(
                                    "Convoy {} stuck {:.1} km from {} after {} re-routes, returning its load",
                                    convoy.id,
                                    dist / 1000.,
                                    dest_obj.name,
                                    convoy.reroutes
                                );
                                // Same hub, same base, same spot every 45 min
                                // (a river, a broken bridge): stop sending
                                // trucks down a road DCS can't drive for a while.
                                self.ephemeral.impassable_roads.insert(
                                    (convoy.origin, convoy.destination),
                                    ts + Duration::hours(IMPASSABLE_ROAD_HOURS),
                                );
                                finished.push((
                                    convoy_id.clone(),
                                    side,
                                    gid,
                                    TransportEnd::Returned,
                                ));
                            }
                        }
                    }
                    ConvoyState::Destroyed => {
                        // Convoy destroyed - supplies lost
                        let origin_obj = self.persisted.objectives.get(&convoy.origin);
                        let dest_obj = self.persisted.objectives.get(&convoy.destination);
                        info!(
                            "Convoy {} destroyed en route from {} to {}",
                            convoy.id,
                            origin_obj.map(|o| o.name.as_str()).unwrap_or("Unknown"),
                            dest_obj.map(|o| o.name.as_str()).unwrap_or("Unknown")
                        );
                        finished.push((convoy_id.clone(), side, gid, TransportEnd::Lost));
                    }
                    ConvoyState::Delivered => {}
                }
            }

            // Stop after processing for too long
            if Utc::now() - st > Duration::milliseconds(6) {
                break;
            }
        }
        for (id, side, gid, end) in finished {
            self.ephemeral.active_convoys.remove(&id);
            if end == TransportEnd::Lost {
                self.story_convoy_lost(side, gid, ts);
            }
            self.finish_transport(&id, side, gid, end);
        }
    }

    fn manage_air_routes(&mut self, lua: MizLua, ts: DateTime<Utc>) {
        let st = Utc::now();
        let Some((delivery_distance, check_interval_secs, max_transit)) = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.air_logistics.as_ref())
            .map(|c| {
                (
                    c.delivery_distance,
                    c.check_interval_secs,
                    Duration::minutes(c.max_transit_minutes as i64),
                )
            })
        else {
            // Air logistics disabled/unconfigured -- bring every load home.
            let orphaned: Vec<(LogiRouteId, Side, GroupId)> = self
                .ephemeral
                .active_air_routes
                .drain()
                .map(|(id, r)| (id, r.side, r.group_id))
                .collect();
            for (id, side, gid) in orphaned {
                self.finish_transport(&id, side, gid, TransportEnd::Returned);
            }
            return;
        };
        let mut finished: Vec<(LogiRouteId, Side, GroupId, TransportEnd)> = Vec::new();
        for route_id in
            self.ephemeral.active_air_routes.keys().cloned().collect::<Vec<_>>()
        {
            if let Some(route) = self.ephemeral.active_air_routes.get_mut(&route_id) {
                let (side, gid) = (route.side, route.group_id);
                // Airborne far longer than the leg can possibly take: the
                // flight is stuck holding or orbiting. Recall it and give the
                // load back.
                if max_transit > Duration::zero() && ts - route.spawn_time > max_transit {
                    warn!(
                        "Air route {route_id} timed out in transit, returning its load"
                    );
                    finished.push((route_id.clone(), side, gid, TransportEnd::Returned));
                    continue;
                }
                if (ts - route.last_check).num_seconds() < check_interval_secs as i64 {
                    continue;
                }
                route.last_check = ts;

                let group_name = match group!(self, &route.group_id) {
                    Ok(g) => g.name.clone(),
                    Err(_) => {
                        warn!("Air route {} group not found in database", route.id);
                        route.state = LogiRouteState::Destroyed;
                        finished.push((route_id.clone(), side, gid, TransportEnd::Lost));
                        continue;
                    }
                };

                match route.check_status(lua, &group_name) {
                    LogiRouteState::InTransit => {
                        let dest_pos = match self
                            .persisted
                            .objectives
                            .get(&route.destination)
                        {
                            Some(o) => o.pos(),
                            None => {
                                warn!(
                                    "Air route {} destination no longer exists, returning its load",
                                    route.id
                                );
                                finished.push((
                                    route_id.clone(),
                                    side,
                                    gid,
                                    TransportEnd::Returned,
                                ));
                                continue;
                            }
                        };
                        if route.check_delivery(dest_pos, delivery_distance) {
                            let dest_name = self
                                .persisted
                                .objectives
                                .get(&route.destination)
                                .map(|o| o.name.clone())
                                .unwrap_or_default();
                            info!("Air route {} delivered to {}", route.id, dest_name);
                            if let Some(to_bg) = &self.ephemeral.to_bg {
                                let _ = to_bg.send(Task::Stat(Stat::AirRouteDelivered {
                                    from: route.origin,
                                    to: route.destination,
                                    side: route.side,
                                }));
                            }
                            // Despawned by finish_transport -- otherwise it
                            // loiters at the destination and they pile up.
                            finished.push((
                                route_id.clone(),
                                side,
                                gid,
                                TransportEnd::Delivered,
                            ));
                        }
                    }
                    LogiRouteState::Destroyed => {
                        // Gone within minutes, still at its hub, and not one
                        // of its units died: DCS deleted it at spawn because
                        // the airframe didn't fit where it was parked. Nothing
                        // shot it down, so the load goes back, and that hub
                        // air-starts this airframe from now on.
                        let refused = group!(self, &route.group_id).ok().and_then(|g| {
                            let none_dead = g.units.into_iter().all(|uid| {
                                self.persisted.units.get(uid).is_none_or(|u| !u.dead)
                            });
                            let at_hub =
                                self.persisted.objectives.get(&route.origin).is_some_and(
                                    |o| (route.last_pos - o.pos()).norm() < 5_000.,
                                );
                            (none_dead
                                && at_hub
                                && ts - route.spawn_time < Duration::minutes(3))
                            .then(|| g.template_name.clone())
                        });
                        if let Some(template) = refused {
                            warn!(
                                "Air route {} vanished at its hub {}s after spawning with no unit lost -- DCS had no room to park {template} there; returning its load, and that hub air-starts it from now on",
                                route.id,
                                (ts - route.spawn_time).num_seconds()
                            );
                            self.ephemeral.ramp_rejected.insert((route.origin, template));
                            finished.push((
                                route_id.clone(),
                                side,
                                gid,
                                TransportEnd::Returned,
                            ));
                            continue;
                        }
                        info!("Air route {} destroyed en route", route.id);
                        if let Some(to_bg) = &self.ephemeral.to_bg {
                            let _ = to_bg.send(Task::Stat(Stat::AirRouteDestroyed {
                                from: route.origin,
                                to: route.destination,
                                side: route.side,
                            }));
                        }
                        finished.push((route_id.clone(), side, gid, TransportEnd::Lost));
                    }
                    LogiRouteState::Delivered => {}
                }
            }

            if Utc::now() - st > Duration::milliseconds(6) {
                break;
            }
        }
        for (id, side, gid, end) in finished {
            self.ephemeral.active_air_routes.remove(&id);
            if end == TransportEnd::Lost {
                self.story_route_destroyed(side, &format!("air:{id}"), None, ts);
            }
            self.finish_transport(&id, side, gid, end);
        }
    }

    fn manage_sea_routes(&mut self, lua: MizLua, ts: DateTime<Utc>) {
        let st = Utc::now();
        let Some((delivery_distance, check_interval_secs, max_transit)) = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.sea_logistics.as_ref())
            .map(|c| {
                (
                    c.delivery_distance,
                    c.check_interval_secs,
                    Duration::minutes(c.max_transit_minutes as i64),
                )
            })
        else {
            let orphaned: Vec<(LogiRouteId, Side, GroupId)> = self
                .ephemeral
                .active_sea_routes
                .drain()
                .map(|(id, r)| (id, r.side, r.group_id))
                .collect();
            for (id, side, gid) in orphaned {
                self.finish_transport(&id, side, gid, TransportEnd::Returned);
            }
            return;
        };
        let mut finished: Vec<(LogiRouteId, Side, GroupId, TransportEnd)> = Vec::new();
        for route_id in
            self.ephemeral.active_sea_routes.keys().cloned().collect::<Vec<_>>()
        {
            if let Some(route) = self.ephemeral.active_sea_routes.get_mut(&route_id) {
                let (side, gid) = (route.side, route.group_id);
                if max_transit > Duration::zero() && ts - route.spawn_time > max_transit {
                    warn!(
                        "Sea route {route_id} timed out in transit, returning its load"
                    );
                    finished.push((route_id.clone(), side, gid, TransportEnd::Returned));
                    continue;
                }
                if (ts - route.last_check).num_seconds() < check_interval_secs as i64 {
                    continue;
                }
                route.last_check = ts;

                let group_name = match group!(self, &route.group_id) {
                    Ok(g) => g.name.clone(),
                    Err(_) => {
                        warn!("Sea route {} group not found in database", route.id);
                        route.state = LogiRouteState::Destroyed;
                        finished.push((route_id.clone(), side, gid, TransportEnd::Lost));
                        continue;
                    }
                };

                match route.check_status(lua, &group_name) {
                    LogiRouteState::InTransit => {
                        let dest_pos = match self
                            .persisted
                            .objectives
                            .get(&route.destination)
                        {
                            Some(o) => o.pos(),
                            None => {
                                warn!(
                                    "Sea route {} destination no longer exists, returning its load",
                                    route.id
                                );
                                finished.push((
                                    route_id.clone(),
                                    side,
                                    gid,
                                    TransportEnd::Returned,
                                ));
                                continue;
                            }
                        };
                        let unload_at = route.path.last().copied().unwrap_or(dest_pos);
                        let stalled = convoy_stalled_for(
                            &mut route.stall_anchor,
                            &mut route.stall_since,
                            route.last_pos,
                            ts,
                            SEA_STALL_SECS,
                        );
                        let left = (route.last_pos - unload_at).norm();
                        if stalled && left > delivery_distance {
                            // Aground (or wedged against another ship) short
                            // of the anchorage. Close enough to unload counts
                            // as there; otherwise the load goes home now, not
                            // after max_transit_minutes.
                            let end = sea_stall_end(left);
                            warn!(
                                "[SEA_LANE] sea route {} stuck {:.1} km short of its anchorage at ({:.0}, {:.0}), {}",
                                route.id,
                                left / 1000.,
                                route.last_pos.x,
                                route.last_pos.y,
                                if end == TransportEnd::Delivered {
                                    "close enough, unloading"
                                } else {
                                    "returning its load"
                                }
                            );
                            finished.push((route_id.clone(), side, gid, end));
                            continue;
                        }
                        if route.check_delivery(unload_at, delivery_distance) {
                            let dest_name = self
                                .persisted
                                .objectives
                                .get(&route.destination)
                                .map(|o| o.name.clone())
                                .unwrap_or_default();
                            info!("Sea route {} delivered to {}", route.id, dest_name);
                            if let Some(to_bg) = &self.ephemeral.to_bg {
                                let _ = to_bg.send(Task::Stat(Stat::SeaRouteDelivered {
                                    from: route.origin,
                                    to: route.destination,
                                    side: route.side,
                                }));
                            }
                            finished.push((
                                route_id.clone(),
                                side,
                                gid,
                                TransportEnd::Delivered,
                            ));
                        }
                    }
                    LogiRouteState::Destroyed => {
                        info!("Sea route {} destroyed en route", route.id);
                        if let Some(to_bg) = &self.ephemeral.to_bg {
                            let _ = to_bg.send(Task::Stat(Stat::SeaRouteDestroyed {
                                from: route.origin,
                                to: route.destination,
                                side: route.side,
                            }));
                        }
                        finished.push((route_id.clone(), side, gid, TransportEnd::Lost));
                    }
                    LogiRouteState::Delivered => {}
                }
            }

            if Utc::now() - st > Duration::milliseconds(6) {
                break;
            }
        }
        for (id, side, gid, end) in finished {
            self.ephemeral.active_sea_routes.remove(&id);
            if end == TransportEnd::Lost {
                self.story_route_destroyed(side, &format!("sea:{id}"), None, ts);
            }
            self.finish_transport(&id, side, gid, end);
        }
    }

    pub(super) fn capture_warehouse(
        &mut self,
        lua: MizLua,
        oid: ObjectiveId,
    ) -> Result<()> {
        let whcfg = match self.ephemeral.cfg.warehouse.as_ref() {
            Some(cfg) => cfg,
            None => return Ok(()),
        };
        let obj = objective_mut!(self, oid)?;
        let other_production =
            match self.ephemeral.production_by_side.get(&obj.owner.opposite()) {
                Some(q) => Arc::clone(q),
                None => Arc::new(Production::default()),
            };
        let production = match self.ephemeral.production_by_side.get(&obj.owner) {
            Some(q) => Arc::clone(q),
            None => return Ok(()),
        };
        let salvage = whcfg.captured_airframes.clone();
        let stock_pct = min(whcfg.capture_airframe_stock_percent, 100);
        let map = warehouse::Warehouse::get_resource_map(lua)
            .context("getting resource map")?;
        let is_carrier = matches!(obj.kind, ObjectiveKind::CarrierGroup { .. });
        // Carriers aren't ObjectiveKind::Logistics so is_hub() alone says
        // false, but init_warehouses gives them hub-tier capacity at
        // mission start (self.persisted.logistics_hubs.contains(&oid) ||
        // is_carrier) -- without the same OR here, every capture silently
        // downgraded a carrier's warehouse to airbase-tier capacity,
        // diverging from its own mission-start numbers and from land-base
        // hub numbers.
        let hub = obj.kind.is_hub() || is_carrier;
        map.for_each(|name, _| {
            let is_airframe = is_airframe_item(name.as_str());
            // A carrier's aircraft roster is its deck (naval) warehouse, not
            // the captor's whole airframe production list. On capture the
            // physical deck warehouse is untouched; a reload re-reads it into
            // the model. So here: refresh capacity on airframes the carrier
            // ALREADY has, never add new ones.
            if is_carrier && is_airframe {
                if let Some(inv) = obj.warehouse.equipment.get_mut_cow(&name) {
                    let p = production
                        .equipment
                        .get(&name)
                        .or_else(|| other_production.equipment.get(&name))
                        .map(|e| e.production)
                        .unwrap_or(1);
                    inv.capacity = whcfg.capacity(true, p);
                    if inv.stored == 0 {
                        inv.stored = inv.capacity;
                    }
                }
                return Ok(());
            }
            match production.equipment.get(&name) {
                Some(equip) => {
                    // Airframes of a type the captors also fly are the
                    // previous owner's jets still parked here (this runs
                    // after the owner flip but before anything touches the
                    // model, so `stored` is still their count). They get
                    // the same treatment as any other captured airframe:
                    // salvage a fraction if captured_airframes is on,
                    // otherwise they're destroyed with the base.
                    let salvaged = if is_airframe {
                        let prev = obj.warehouse.equipment.get(&name).map(|i| i.stored).unwrap_or(0);
                        match salvage.as_ref() {
                            Some(sc) if !sc.exclude.contains(name.as_str()) => sc.salvaged(prev),
                            Some(_) | None => 0,
                        }
                    } else {
                        0
                    };
                    let inv = obj.warehouse.equipment.get_or_default_cow(name.clone());
                    let unlimited = if is_airframe { obj.unlimited_aircraft } else { obj.unlimited_supply };
                    let capacity = whcfg.capacity_for_item(&obj.name, is_airframe, unlimited, hub, equip.production);
                    inv.capacity = capacity;
                    // Also (re)stock consumables, not just resize -- this only
                    // ran on capacity before, so a freshly-captured base never
                    // got its magazine filled with the new owner's stock until
                    // whatever it already had happened to reach the new
                    // capacity through normal resupply.
                    //
                    // NOT airframes: filling every airframe type the captor
                    // produces to capacity conjured a full air wing at every
                    // captured field. The captor's own jets arrive through
                    // normal resupply like anywhere else -- apart from a
                    // configurable starting fraction (capture_airframe_stock_percent)
                    // so a frontline base isn't an empty ramp until a
                    // transport gets through.
                    inv.stored = if is_airframe {
                        // u64: capacity may be UNLIMITED_CAPACITY
                        let starting = (capacity as u64 * stock_pct as u64).div_ceil(100) as u32;
                        min(max(salvaged, starting), capacity)
                    } else {
                        capacity
                    };
                    if name.as_str() == "AJS37" || name.as_str() == "C-130J-30" || name.as_str().starts_with("CH-47F") {
                        info!("[WAREHOUSE_CAPTURE] {:?} obj={} {name}: production={} capacity={capacity}",
                              obj.owner, obj.name, equip.production);
                    }
                }
                None => {
                    if let Some(equip) = other_production.equipment.get(&name) {
                        if is_carrier {
                            let inv = obj.warehouse.equipment.get_or_default_cow(name);
                            // captured carrier: keep the previous owner's aircraft available
                            // with hub capacity so the new owner can operate them
                            let cap = whcfg.capacity(true, equip.production);
                            inv.capacity = cap;
                            // a retained foreign jet with 0 stock can never be
                            // slotted -- give the captor a usable load (the
                            // CapturedNotReady gate still holds it until
                            // repairs finish).
                            if inv.stored == 0 {
                                inv.stored = cap;
                            }
                        } else {
                            // A land base changes hands with the losing side's
                            // aircraft still parked on it. Salvage a fraction
                            // of what was actually there (this runs after the
                            // owner flip but before anything touches the
                            // model, so `stored` is still the previous owner's
                            // count) and let the captors fly it.
                            //
                            // capacity == the salvaged count on purpose: it is
                            // the model's ceiling, so the read-back clamp in
                            // reconcile_warehouse can't let DCS inflate it,
                            // and nothing refills it -- every resupply path
                            // iterates the *source's* production, which by
                            // definition doesn't contain this type. Captured
                            // jets are a finite prize that drains to nothing.
                            let salvaged = match salvage.as_ref() {
                                Some(sc) if is_airframe && !sc.exclude.contains(name.as_str()) => {
                                    sc.salvaged(obj
                                        .warehouse
                                        .equipment
                                        .get(&name)
                                        .map(|i| i.stored)
                                        .unwrap_or(0))
                                }
                                Some(_) | None => 0,
                            };
                            if salvaged > 0 {
                                let inv = obj.warehouse.equipment.get_or_default_cow(name.clone());
                                inv.stored = salvaged;
                                inv.capacity = salvaged;
                                info!(
                                    "[WAREHOUSE_CAPTURE] {:?} obj={} salvaged {salvaged} {name} from the previous owner",
                                    obj.owner, obj.name
                                );
                            } else if obj.warehouse.equipment.get(&name).is_some() {
                                let inv = obj.warehouse.equipment.get_or_default_cow(name);
                                inv.stored = 0;
                                inv.capacity = 0;
                            }
                        }
                    }
                }
            }
            Ok(())
        })?;
        for name in LiquidType::ALL {
            match production.liquids.get(&name) {
                Some(qty) => {
                    let inv = obj.warehouse.liquids.get_or_default_cow(name);
                    inv.capacity =
                        whcfg.capacity_for(&obj.name, obj.unlimited_supply, hub, *qty);
                }
                None => {
                    if other_production.liquids.contains_key(&name) {
                        let inv = obj.warehouse.liquids.get_or_default_cow(name);
                        // liquids are side-neutral (fuel/ammo) so always preserve
                        // capacity on carriers; zero out on regular objectives
                        if !is_carrier {
                            inv.stored = 0;
                            inv.capacity = 0;
                        }
                    }
                }
            }
        }
        // The model was just rewritten wholesale for the new owner, so it is
        // authoritative: the next sync pushes it as-is instead of merging it
        // with what the previous owner's DCS warehouse holds.
        for (_, inv) in obj.warehouse.equipment.iter_mut_cow() {
            inv.dcs_known = false;
            inv.unsynced = 0;
        }
        for (_, inv) in obj.warehouse.liquids.iter_mut_cow() {
            inv.dcs_known = false;
            inv.unsynced = 0;
        }
        Ok(())
    }

    /// Nearest same-owner logistics hub for `obj`, regardless of whether
    /// `obj` is LOGISTICS_DETACHED -- detached objectives still need a
    /// supplier hub assigned (and added to that hub's destination list) so
    /// they're considered for delivery at all. deliver_supplies_from_logistics_hubs
    /// is what decides convoy vs. instant vs. air transport based on the
    /// detached flag; excluding detached objectives here instead would mean
    /// they never get any supplier and so never receive any delivery, not
    /// even a convoy.
    pub(super) fn compute_supplier(
        &self,
        obj: &Objective,
    ) -> Result<Option<ObjectiveId>> {
        let (front_line_routing, margin) = match self.ephemeral.cfg.warehouse.as_ref() {
            Some(w) => (w.front_line_routing, w.route_block_margin_m),
            None => (false, 0.),
        };
        // Rank candidates by (route cut, distance): a hub further back that
        // can actually get a convoy through beats a nearer one on the wrong
        // side of the front. Only if every hub is cut off do we fall back to
        // the nearest, and that base then relies on airlift.
        let mut best: Option<(bool, f64, ObjectiveId)> = None;
        for id in &self.persisted.logistics_hubs {
            let logi = objective!(self, id)?;
            if logi.owner != obj.owner {
                continue;
            }
            let dist =
                na::distance_squared(&obj.zone.pos().into(), &logi.zone.pos().into());
            let cut = front_line_routing
                && delivery_route_interdicted(
                    &self.persisted,
                    obj.owner,
                    logi.zone.pos(),
                    obj.zone.pos(),
                    margin,
                );
            let candidate = (cut, dist, *id);
            match best {
                None => best = Some(candidate),
                Some((bcut, bdist, _)) => {
                    if (cut, dist) < (bcut, bdist) {
                        best = Some(candidate);
                    }
                }
            }
        }
        match best {
            Some((true, _, id)) => {
                // Picked anyway, because every hub is behind the front, so
                // this base is airlift-only until the ground situation
                // changes. Debug rather than info: setup_supply_lines re-runs
                // on every capture, so during an offensive this would repeat
                // for every cut-off base every few minutes. The per-tick
                // [LOGI_DISPATCH] CUT OFF line is the one that matters.
                debug!(
                    "[LOGI_ROUTE] {} has no hub with a clear ground route -- nearest is {} and the \
                     road is cut, so it depends on airlift",
                    obj.name,
                    self.persisted
                        .objectives
                        .get(&id)
                        .map(|o| o.name.as_str())
                        .unwrap_or("?")
                );
            }
            Some((false, dist, id)) => debug!(
                "[LOGI_ROUTE] {} <- {} ({:.0} km, route clear)",
                obj.name,
                self.persisted
                    .objectives
                    .get(&id)
                    .map(|o| o.name.as_str())
                    .unwrap_or("?"),
                dist.sqrt() / 1000.
            ),
            None => debug!("[LOGI_ROUTE] {} has no friendly hub at all", obj.name),
        }
        Ok(best.map(|(_, _, id)| id))
    }

    pub fn setup_supply_lines(&mut self) -> Result<()> {
        let mut suppliers: SmallVec<[(ObjectiveId, Option<ObjectiveId>); 64]> =
            smallvec![];
        for (oid, obj) in &self.persisted.objectives {
            match obj.kind {
                ObjectiveKind::Logistics | ObjectiveKind::Factory { .. } => (),
                // A naval base is a hub for its carrier group but it is also a
                // destination in its own right -- carrier repair and respawn
                // are paid for out of its materiel stock, and nothing was ever
                // routed there, so that stock could only ever be zero.
                ObjectiveKind::NavalBase
                | ObjectiveKind::Airbase
                | ObjectiveKind::Farp { .. }
                | ObjectiveKind::Fob => {
                    // A Fat Cow lives on what it flew in with.
                    let hub = if obj.fat_cow().is_some() {
                        None
                    } else {
                        self.compute_supplier(obj)?
                    };
                    suppliers.push((*oid, hub));
                }
                ObjectiveKind::CarrierGroup { .. }
                | ObjectiveKind::SpecialSamSite
                | ObjectiveKind::CommandCenter => (),
            }
        }
        let mut current: FxHashMap<ObjectiveId, SetS<ObjectiveId>> = FxHashMap::default();
        for oid in &self.persisted.logistics_hubs {
            let obj = objective_mut!(self, oid)?;
            current.insert(*oid, mem::take(&mut obj.warehouse.destination));
        }
        for (oid, supplier) in suppliers {
            let obj = objective_mut!(self, oid)?;
            let previous = obj.warehouse.supplier;
            obj.warehouse.supplier = supplier;
            if let Some(id) = supplier {
                objective_mut!(self, id)?.warehouse.destination.insert_cow(oid);
            }
            // A base's supply line moving is a strategic event -- the front
            // shifted, or its depot was taken -- so it belongs in the log at
            // info, not buried in a per-tick dump.
            if previous != supplier {
                let name = |o: Option<ObjectiveId>| {
                    o.and_then(|id| self.persisted.objectives.get(&id))
                        .map(|o| o.name.to_string())
                        .unwrap_or_else(|| String::from("none").to_string())
                };
                info!(
                    "[LOGI_ROUTE] {} re-homed: supplier {} -> {}",
                    objective!(self, oid)?.name,
                    name(previous),
                    name(supplier)
                );
            }
        }

        // Naval Base -> Carrier Group connections, rebuilt every pass like the
        // hubs' above. They used to only ever be added, and a carrier was
        // linked to a naval base once, at mission start: a naval base that
        // changed hands kept supplying the carrier it had before, and the map
        // drew a Blue naval base feeding the Red carrier group.
        let carriers: SmallVec<[(ObjectiveId, Side, Vector2); 8]> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(_, o)| matches!(o.kind, ObjectiveKind::CarrierGroup { .. }))
            .map(|(id, o)| (*id, o.owner, o.zone.pos()))
            .collect();
        let mut naval_bases: SmallVec<[ObjectiveId; 8]> = smallvec![];
        for nb in &self.persisted.naval_bases {
            naval_bases.push(*nb);
        }
        for nb_id in &naval_bases {
            let nb = objective_mut!(self, nb_id)?;
            let mut dest = nb.warehouse.destination.clone();
            for (cg_id, _, _) in &carriers {
                dest.remove_cow(cg_id);
            }
            let before = mem::replace(&mut nb.warehouse.destination, dest);
            current.insert(*nb_id, before);
        }

        // Each carrier is supplied by its side's nearest naval base, if it has one.
        let mut cg_connections: SmallVec<[(ObjectiveId, ObjectiveId); 8]> = smallvec![];
        for (cg_id, owner, pos) in &carriers {
            let nearest = naval_bases
                .iter()
                .filter_map(|nb| self.persisted.objectives.get(nb).map(|o| (*nb, o)))
                .filter(|(_, o)| o.owner == *owner)
                .min_by(|(_, a), (_, b)| {
                    na::distance_squared(&a.zone.pos().into(), &(*pos).into()).total_cmp(
                        &na::distance_squared(&b.zone.pos().into(), &(*pos).into()),
                    )
                })
                .map(|(id, _)| id);
            let nb_name = nearest
                .and_then(|nb| self.persisted.objectives.get(&nb))
                .map(|o| o.name.clone());
            let cg = objective_mut!(self, cg_id)?;
            if let ObjectiveKind::CarrierGroup { parent_naval_base, .. } = &mut cg.kind
                && *parent_naval_base != nearest
            {
                *parent_naval_base = nearest;
                match &nb_name {
                    Some(n) => info!(
                        "[LOGI_ROUTE] carrier group {} now supplied by naval base {n}",
                        cg.name
                    ),
                    None => info!(
                        "[LOGI_ROUTE] carrier group {} has no friendly naval base",
                        cg.name
                    ),
                }
            }
            cg.warehouse.supplier = nearest;
            if let Some(nb) = nearest {
                cg_connections.push((*cg_id, nb));
            }
        }

        // Now mutate with collected IDs
        for (cg_id, nb_id) in cg_connections {
            if let Some(nb) = self.persisted.objectives.get_mut_cow(&nb_id) {
                nb.warehouse.destination.insert_cow(cg_id);
            }
            if let Some(cg) = self.persisted.objectives.get_mut_cow(&cg_id) {
                cg.warehouse.supplier = Some(nb_id);
            }
        }

        for (oid, current) in current {
            let obj = objective!(self, oid)?;
            if obj.warehouse.destination != current {
                self.ephemeral.create_objective_markup(&self.persisted, obj)
            }
        }
        Ok(())
    }

    /// A side's territory score: every objective it holds, weighted by what
    /// kind of objective it is and scaled by that objective's logistics
    /// health. A base that has been bombed flat contributes almost nothing
    /// even while the side still nominally owns it.
    fn territory_score(&self, side: Side, cfg: &ProductionScalingConfig) -> f64 {
        let mut score = 0.;
        for (_, obj) in &self.persisted.objectives {
            if obj.owner != side {
                continue;
            }
            let weight = match obj.kind {
                ObjectiveKind::Logistics => cfg.logistics_weight,
                ObjectiveKind::Factory { .. } => cfg.factory_weight,
                ObjectiveKind::CommandCenter => cfg.command_center_weight,
                // A Fat Cow is a couple of trucks on a field, not territory;
                // counting it would let a side buy production with them.
                ObjectiveKind::Farp { .. } if obj.fat_cow().is_some() => 0.,
                ObjectiveKind::Airbase
                | ObjectiveKind::Farp { .. }
                | ObjectiveKind::Fob
                | ObjectiveKind::NavalBase => cfg.airbase_weight,
                ObjectiveKind::CarrierGroup { .. } | ObjectiveKind::SpecialSamSite => 0.,
            };
            if weight > 0. {
                score += weight * (obj.logi as f64 / 100.);
            }
        }
        score
    }

    /// What fraction of nominal production a side is actually managing right
    /// now, as the ratio of its current territory score to the score it
    /// started the campaign with, clamped to the configured floor and
    /// ceiling. Returns 1.0 when scaling is off, which is exactly the old
    /// fixed-constant behaviour.
    fn production_output_frac(&mut self, side: Side) -> f64 {
        let cfg = match self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.production_scaling.as_ref())
        {
            Some(c) if c.enabled => c.clone(),
            _ => return 1.0,
        };
        let score = self.territory_score(side, &cfg);
        // Baseline is whatever the side held the first time this ran, i.e.
        // mission start for a fresh campaign. Persisted so a restart doesn't
        // silently re-baseline a side onto whatever it happens to hold now
        // and hand it back full production after losing half the map.
        let baseline = match self.persisted.production_baseline.get(&side) {
            Some(b) if *b > 0. => *b,
            _ => {
                if score <= 0. {
                    return cfg.floor_percent as f64 / 100.;
                }
                self.persisted.production_baseline.insert_cow(side, score);
                self.ephemeral.dirty();
                score
            }
        };
        let floor = cfg.floor_percent as f64 / 100.;
        let ceiling = (cfg.ceiling_percent as f64 / 100.).max(floor);
        (score / baseline).clamp(floor, ceiling)
    }

    pub fn deliver_production(
        &mut self,
        lua: MizLua,
        now: DateTime<Utc>,
    ) -> Result<Vec<Transfer>> {
        if self.ephemeral.cfg.warehouse.is_none() {
            return Ok(vec![]);
        }
        self.setup_supply_lines().context("setting up supply lines")?;
        let materiel_production = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.materiel.as_ref())
            .filter(|m| m.enabled)
            .map(|m| m.hub_production)
            .unwrap_or(0);
        for side in Side::ALL {
            let production = match self.ephemeral.production_by_side.get(&side) {
                Some(e) => Arc::clone(e),
                None => continue,
            };
            let scale = self.production_output_frac(side);
            if scale < 0.999 || scale > 1.001 {
                info!(
                    "[WAREHOUSE] {side:?} production running at {:.0}% of nominal",
                    scale * 100.
                );
            }
            let hubs: SmallVec<[ObjectiveId; 16]> =
                self.persisted.logistics_hubs.into_iter().copied().collect();
            // what story events (`Cfg::story`) have done to this side's output
            let story = self.story_production(side);
            for oid in hubs {
                let logi = objective_mut!(self, &oid)?;
                if logi.owner != side {
                    continue;
                }
                // A hub that has been bombed off the map doesn't receive a
                // full delivery. Previously a flattened logistics hub kept
                // taking in production at 100% -- there was no point striking
                // one beyond denying the capture.
                let intake = scale * (logi.logi as f64 / 100.);
                if intake <= 0. {
                    continue;
                }
                let portion = |qty: u32, m: f64| -> u32 {
                    (qty as f64 * intake * m).round() as u32
                };
                let materiel_before = logi
                    .warehouse
                    .equipment
                    .get(MATERIEL_ITEM)
                    .map(|inv| inv.stored)
                    .unwrap_or(0);
                for (name, inv) in logi.warehouse.equipment.iter_mut_cow() {
                    if name.as_str() == MATERIEL_ITEM {
                        *inv += portion(materiel_production, story.equipment);
                    } else if let Some(eq) = production.equipment.get(name) {
                        *inv += portion(eq.production, story.equipment);
                    }
                }
                for (name, inv) in logi.warehouse.liquids.iter_mut_cow() {
                    if let Some(pr) = production.liquids.get(name) {
                        *inv += portion(*pr, story.fuel);
                    }
                }
                let materiel_after = logi
                    .warehouse
                    .equipment
                    .get(MATERIEL_ITEM)
                    .map(|inv| inv.stored)
                    .unwrap_or(0);
                info!(
                    "[WAREHOUSE] delivery to hub {} ({:?}): intake {:.0}% of nominal \
                     (production scale {:.0}%, hub logi {}%), materiel {materiel_before} -> {materiel_after} / {}",
                    logi.name,
                    side,
                    intake * 100.,
                    scale * 100.,
                    logi.logi,
                    logi.warehouse
                        .equipment
                        .get(MATERIEL_ITEM)
                        .map(|inv| inv.capacity)
                        .unwrap_or(0)
                );
            }
        }
        self.ephemeral.dirty();
        self.deliver_supplies_from_logistics_hubs(lua, now)
            .context("delivering supplies from logistics hubs")
    }

    /// Make sure every objective has a materiel stockpile sized to its role.
    /// Cheap and idempotent, so it's safe to call after init, after a load and
    /// after every capture.
    pub(super) fn sync_materiel_capacity(&mut self) {
        let Some(m) = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.materiel.as_ref())
            .filter(|m| m.enabled)
            .cloned()
        else {
            return;
        };
        let hub_cap = m.hub_production * m.hub_capacity;
        let base_cap = m.hub_production * m.airbase_capacity;
        let (mut sized, mut seeded, mut clamped) = (0u32, 0u32, 0u32);
        for (oid, obj) in self.persisted.objectives.iter_mut_cow() {
            let is_hub = obj.kind.is_hub()
                || matches!(
                    obj.kind,
                    ObjectiveKind::NavalBase | ObjectiveKind::Factory { .. }
                );
            let _ = oid;
            let capacity = if obj.unlimited_supply {
                bfprotocols::cfg::UNLIMITED_CAPACITY
            } else if is_hub {
                hub_cap
            } else {
                base_cap
            };
            let inv = obj
                .warehouse
                .equipment
                .get_or_default_cow(dcso3::String::from(MATERIEL_ITEM));
            let fresh = inv.capacity == 0;
            inv.capacity = capacity;
            // A brand new stockpile starts full, the same way every other
            // warehouse entry does at init; an existing one just gets resized.
            if fresh {
                inv.stored = capacity;
                seeded += 1;
            } else if inv.stored > capacity {
                inv.stored = capacity;
                clamped += 1;
            }
            sized += 1;
        }
        info!(
            "[MATERIEL] sized {sized} stockpile(s) (hub {hub_cap} / base {base_cap} units): \
             {seeded} newly seeded full, {clamped} clamped down to the new capacity"
        );
        self.ephemeral.dirty();
    }

    pub fn sync_vehicle_at_obj(
        &mut self,
        lua: MizLua,
        oid: ObjectiveId,
        typ: Vehicle,
    ) -> Result<()> {
        let obj = objective_mut!(self, oid)?;
        let id = maybe!(self.ephemeral.airbase_by_oid, oid, "airbase")?;
        let wh = Airbase::get_instance(lua, id)
            .context("getting airbase")?
            .get_warehouse()
            .context("getting warehouse")?;
        if let Some(inv) = obj.warehouse.equipment.get_mut_cow(&typ.0) {
            // DCS's count plus whatever the model has credited that the next
            // reconcile hasn't pushed yet -- a bare read here would hide an
            // arrived delivery until then.
            let dcs = wh.get_item_count(typ.0).context("getting item")?;
            inv.stored = (dcs as i64)
                .saturating_add(inv.unsynced)
                .clamp(0, u32::MAX as i64) as u32;
            self.ephemeral.dirty();
        }
        Ok(())
    }

    /// Spawn a supply convoy from origin to destination
    fn spawn_supply_convoy(
        &mut self,
        lua: MizLua,
        origin: ObjectiveId,
        destination: ObjectiveId,
        cargo_type: ConvoyCargoType,
        transfers: Vec<Transfer>,
        now: DateTime<Utc>,
    ) -> Result<Option<CompactString>> {
        let cfg = match &self.ephemeral.cfg.warehouse {
            Some(w) => w,
            None => return Ok(None),
        };

        let convoy_cfg = match &cfg.convoy {
            Some(c) if c.enabled => c,
            _ => return Ok(None),
        };

        let origin_obj = objective!(self, &origin)?;
        let dest_obj = objective!(self, &destination)?;
        let side = origin_obj.owner;
        let origin_pos = origin_obj.pos();
        let dest_pos = dest_obj.pos();
        let origin_name = origin_obj.name.clone();
        let dest_name = dest_obj.name.clone();

        // Get truck template for this side and clone values we'll need
        // A fuel run goes in the side's fuel template (tractor-trailer
        // refuelers) when there is one.
        let template_for_side = match cargo_type {
            ConvoyCargoType::Fuel => convoy_cfg
                .fuel_template
                .get(&side)
                .or_else(|| convoy_cfg.truck_template.get(&side)),
            _ => convoy_cfg.truck_template.get(&side),
        };
        let trailer_pairs = convoy_cfg.trailer_pairs.clone();
        let (truck_template, mut speed_kph, trucks_per_convoy) = match template_for_side {
            Some(t) => (t.clone(), convoy_cfg.speed_kph, convoy_cfg.trucks_per_convoy),
            None => {
                warn!(
                    "No truck template configured for side {:?}, skipping convoy spawn",
                    side
                );
                return Ok(None);
            }
        };

        // Apply weather effects to convoy speed if configured
        if let Some(weather_cfg) = self.ephemeral.cfg.weather_effects.as_ref() {
            // Use the most restrictive weather multiplier that's below 1.0
            // (storm < snow < rain). The config author sets which apply.
            let multiplier = weather_cfg
                .thunderstorm_speed_multiplier
                .min(weather_cfg.snow_speed_multiplier)
                .min(weather_cfg.rain_speed_multiplier);
            if multiplier < 1.0 {
                info!("Applying weather speed multiplier {:.2} to convoy", multiplier);
                speed_kph *= multiplier;
            }
        }

        // Generate unique convoy ID
        let convoy_id = format_compact!(
            "CONVOY_{}_{}_{}",
            side.to_str(),
            self.ephemeral.convoy_counter,
            now.timestamp()
        );
        self.ephemeral.convoy_counter += 1;

        // Calculate heading from origin to destination
        let delta = dest_pos - origin_pos;
        let heading = delta.y.atan2(delta.x);

        // Spawn trucks using existing group spawn infrastructure
        use crate::db::group::DeployKind;
        use crate::spawnctx::{SpawnCtx, SpawnLoc};
        use dcso3::env::miz::Miz;
        use dcso3::land::Land;
        use enumflags2::BitFlags;

        let spawn_ctx = SpawnCtx::new(lua).context("convoy: spawn ctx")?;
        let miz = Miz::singleton(lua).context("convoy: miz singleton")?;
        let idx = miz.index().context("convoy: miz index")?;
        let land = Land::singleton(lua).context("convoy: land singleton")?;

        // Use add_group to spawn the convoy
        let group_id = self
            .add_group(
                &spawn_ctx,
                &idx,
                side,
                SpawnLoc::AtPos {
                    pos: origin_pos,
                    // a real direction so the trucks aren't all stacked on the
                    // origin point (a zero vector left them piled up)
                    offset_direction: {
                        let d = dest_pos - origin_pos;
                        let n = d.norm();
                        if n > 1.0 { d / n } else { Vector2::new(1.0, 0.0) }
                    },
                    group_heading: heading,
                },
                &truck_template,
                DeployKind::Objective { origin },
                BitFlags::empty(),
            )
            .with_context(|| {
                format_compact!(
                    "convoy: add_group template '{truck_template}' side {side:?} {origin_name} -> {dest_name}"
                )
            })?;

        // The group is only queued for spawn at this point -- it does not exist
        // in DCS yet, so we cannot fetch it with Group::get_by_name. Instead we
        // build the road route here and hand it to spawn_group, which bakes the
        // route into the group at actual spawn time (same pattern as
        // add_and_spawn_ai_air).
        let speed_mps = speed_kph / 3.6;
        let mut route_points = road_route(
            &land,
            origin_pos,
            dest_pos,
            speed_mps,
            &format_compact!("Convoy {convoy_id} {origin_name} -> {dest_name}"),
        )?;
        off_road_last_leg(&mut route_points);

        let route_m: f64 =
            route_points.windows(2).map(|w| (w[1].pos.0 - w[0].pos.0).norm()).sum();

        // Spawn the queued group now, with the road route baked in.
        let route_for_trailers = route_points.clone();
        let spawned = {
            let mut perf = Perf::get_mut();
            let perf = Arc::make_mut(&mut perf.inner);
            self.ephemeral
                .spawn_group(
                    perf,
                    &self.persisted,
                    &idx,
                    &spawn_ctx,
                    group!(self, group_id)?,
                    route_points,
                )
                .with_context(|| {
                    format_compact!("convoy: spawn_group '{truck_template}' {origin_name} -> {dest_name}")
                })?
        };
        // Tractor-trailers: now that the units exist with their real ids,
        // hitch every tractor to its trailer before it drives off.
        let mut ai_set = false;
        if let Some(crate::spawnctx::Spawned::Group(g)) = spawned {
            match attach_trailers(&g, route_for_trailers, &trailer_pairs) {
                Ok(0) => (),
                Ok(n) => info!("Convoy {convoy_id}: {n} trailer(s) hitched"),
                Err(e) => {
                    warn!("Convoy {convoy_id}: could not hitch its trailers: {e:?}")
                }
            }
            match set_convoy_ai(&g) {
                Ok(()) => ai_set = true,
                Err(e) => {
                    warn!("Convoy {convoy_id}: could not set its AI options: {e:?}")
                }
            }
        }

        // Create convoy tracking struct
        let convoy = SupplyConvoy {
            id: convoy_id.clone(),
            group_id,
            origin,
            destination,
            cargo_type,
            transfers,
            spawn_time: now,
            state: ConvoyState::InTransit,
            side,
            last_pos: origin_pos,
            last_check: now,
            route_m,
            speed_mps,
            progress_pos: None,
            moved_at: None,
            reroutes: 0,
            ai_set,
        };

        // Add to tracking
        self.ephemeral.active_convoys.insert(convoy_id.clone(), convoy);
        self.ephemeral.last_convoy_spawn.insert(side, now);

        // Log spawn
        info!(
            "Spawned {} convoy {} from {} to {} with {} trucks",
            cargo_type.as_str(),
            convoy_id,
            origin_name,
            dest_name,
            trucks_per_convoy
        );

        Ok(Some(convoy_id))
    }

    /// Spawn an AI cargo aircraft to deliver supplies from a logistics hub to a destination
    fn spawn_air_logistics_route(
        &mut self,
        lua: MizLua,
        origin: ObjectiveId,
        destination: ObjectiveId,
        cargo_type: ConvoyCargoType,
        transfers: Vec<Transfer>,
        now: DateTime<Utc>,
    ) -> Result<Option<CompactString>> {
        let cfg = match &self.ephemeral.cfg.warehouse {
            Some(w) => w,
            None => return Ok(None),
        };

        let air_cfg = match &cfg.air_logistics {
            Some(c) if c.enabled => c,
            _ => return Ok(None),
        };

        let origin_obj = objective!(self, &origin)?;
        let dest_obj = objective!(self, &destination)?;
        let side = origin_obj.owner;
        let origin_pos = origin_obj.pos();
        let dest_pos = dest_obj.pos();
        let origin_name = origin_obj.name.clone();
        let dest_name = dest_obj.name.clone();

        let (aircraft_template, altitude_m, speed_kph) = match air_cfg
            .aircraft_template
            .get(&side)
        {
            Some(t) => (t.clone(), air_cfg.altitude_m, air_cfg.speed_kph),
            None => {
                warn!(
                    "No aircraft template configured for side {:?}, skipping air route spawn",
                    side
                );
                return Ok(None);
            }
        };

        let route_id = format_compact!(
            "AIR_{}_{}_{}",
            side.to_str(),
            self.ephemeral.air_route_counter,
            now.timestamp()
        );
        self.ephemeral.air_route_counter += 1;

        let delta = dest_pos - origin_pos;
        let heading = delta.y.atan2(delta.x);
        let speed_mps = speed_kph / 3.6;

        use crate::db::group::DeployKind;
        use crate::spawnctx::{SpawnCtx, SpawnLoc};
        use dcso3::LuaVec2;
        use dcso3::controller::{
            ActionTyp, AltType, MissionPoint, PointType, Task, TurnMethod,
        };
        use dcso3::env::miz::Miz;

        let spawn_ctx = SpawnCtx::new(lua)?;
        let miz = Miz::singleton(lua)?;
        let idx = miz.index()?;

        // Cargo flights start cold on the origin field's ramp and fly the
        // route for real, rather than materialising at altitude over the hub.
        // `DeployKind::Objective { origin }` + the `ColdStart` tag is what
        // makes `ephemeral::spawn_group` rewrite waypoint 0 into a parking
        // start at the resolved origin airbase -- the same mechanism the helo
        // insertion missions and reactive CAP use, with the cold variants of
        // the takeoff point type and action. If the origin has no resolvable
        // airbase the rewrite leaves WP0 alone and the flight air-starts,
        // which is the old behaviour and still delivers.
        //
        // Placed in the air, a few km off the hub at cruise height: a parking
        // start moves the units onto their spots whatever is recorded here,
        // and an air start then begins somewhere of its own. They used to all
        // sit on the hub's centre at ground level, so two flights air-starting
        // in the same pass (a hub with no DCS airbase) flew into each other.
        let (start_pos, start_alt) = {
            use rand::Rng;
            let mut rng = rand::thread_rng();
            let a: f64 = rng.gen_range(0. ..std::f64::consts::TAU);
            let r: f64 = rng.gen_range(1_500. ..4_000.);
            (
                origin_pos + Vector2::new(a.cos(), a.sin()) * r,
                altitude_m + rng.gen_range(0. ..600.),
            )
        };
        let group_id = self.add_group(
            &spawn_ctx,
            &idx,
            side,
            SpawnLoc::InAir {
                pos: start_pos,
                heading,
                altitude: start_alt,
                speed: speed_mps,
            },
            &aircraft_template,
            DeployKind::Objective { origin },
            bfprotocols::cfg::UnitTag::ColdStart.into(),
        )?;

        let route_points = vec![
            MissionPoint {
                action: Some(ActionTyp::Air(TurnMethod::FlyOverPoint)),
                airdrome_id: None,
                helipad: None,
                typ: PointType::TurningPoint,
                link_unit: None,
                pos: LuaVec2(start_pos),
                alt: start_alt,
                alt_typ: Some(AltType::BARO),
                time_re_fu_ar: None,
                eta: Some(dcso3::Time(0.)),
                eta_locked: Some(true),
                speed: speed_mps,
                speed_locked: Some(true),
                name: None,
                task: Box::new(Task::ComboTask(vec![])),
            },
            MissionPoint {
                action: Some(ActionTyp::Air(TurnMethod::FlyOverPoint)),
                airdrome_id: None,
                helipad: None,
                typ: PointType::TurningPoint,
                link_unit: None,
                pos: LuaVec2(dest_pos),
                alt: altitude_m,
                alt_typ: Some(AltType::BARO),
                time_re_fu_ar: None,
                eta: None,
                eta_locked: None,
                speed: speed_mps,
                speed_locked: None,
                name: None,
                task: Box::new(Task::ComboTask(vec![])),
            },
        ];

        {
            let mut perf = Perf::get_mut();
            let perf = Arc::make_mut(&mut perf.inner);
            self.ephemeral.spawn_group(
                perf,
                &self.persisted,
                &idx,
                &spawn_ctx,
                group!(self, group_id)?,
                route_points,
            )?;
        }

        let route = AirLogisticsRoute {
            id: route_id.clone(),
            group_id,
            origin,
            destination,
            cargo_type,
            transfers,
            spawn_time: now,
            state: LogiRouteState::InTransit,
            side,
            last_pos: origin_pos,
            last_check: now,
        };

        self.ephemeral.active_air_routes.insert(route_id.clone(), route);
        self.ephemeral.last_air_route_spawn.insert(side, now);

        info!(
            "Spawned {} air logistics route {} from {} to {}",
            cargo_type.as_str(),
            route_id,
            origin_name,
            dest_name
        );

        Ok(Some(route_id))
    }

    /// Nearest objective owned by `side` that can actually launch a
    /// ground-starting flight, for use as a helo mission's launch point.
    /// `exclude` skips the destination itself -- ferrying troops onto a base's
    /// own runway makes no sense.
    ///
    /// `is_airbase()` alone is not enough: it is a static check on the
    /// objective's kind, and an Airbase-kind objective whose live DCS airbase
    /// doesn't resolve gives `spawn_group` nothing to build a parking start
    /// from, so the helo air-starts. Candidates are checked nearest-first
    /// against the same resolver the spawn path uses, so the field we pick is
    /// one that will really put the helo on the ramp.
    /// The closest friendly field a helo mission can launch from. Deliberately
    /// does NOT require a live DCS airbase: most FOBs have no airbase or FARP
    /// pad object at all, and demanding one walked past every nearby field to
    /// launch from one 150km away. A helicopter with no pad to park on starts
    /// from open ground instead (`ephemeral::spawn_group`'s `TakeOffGroundHot`
    /// fallback), so the only thing that matters here is that we own the place
    /// and it's the kind of place helicopters operate out of. Carrier decks are
    /// left out: their deck airbase moves with the ship.
    pub(super) fn nearest_helo_launch_field(
        &self,
        lua: MizLua,
        side: Side,
        near: Vector2,
        exclude: Option<ObjectiveId>,
    ) -> Option<ObjectiveId> {
        let mut candidates: Vec<(&ObjectiveId, f64)> = self
            .persisted
            .objectives
            .into_iter()
            .filter(|(oid, o)| {
                o.owner() == side
                    && matches!(
                        o.kind,
                        ObjectiveKind::Airbase
                            | ObjectiveKind::Farp { .. }
                            | ObjectiveKind::Fob
                    )
                    && exclude.map(|e| **oid != e).unwrap_or(true)
            })
            .map(|(oid, o)| (oid, na::distance_squared(&o.pos().into(), &near.into())))
            .collect();
        candidates.sort_by(|(_, a), (_, b)| {
            a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal)
        });
        let (oid, d2) = candidates.first()?;
        let pad = self.ephemeral.resolve_airbase(lua, &self.persisted, oid).is_some();
        info!(
            "[HELO_MISSION] launch field {} ({:.0}km from the target, {}) chosen from {} friendly field(s)",
            self.persisted.objectives.get(oid).map(|o| o.name.as_str()).unwrap_or("?"),
            d2.sqrt() / 1000.,
            if pad { "has a DCS airbase" } else { "no DCS airbase, open-ground start" },
            candidates.len()
        );
        Some(**oid)
    }

    /// A batch of whatever surplus supply `origin`'s warehouse has on hand,
    /// capped per item, for a resource-delivery helo mission to carry.
    fn build_helo_supply_transfer(
        &self,
        origin: ObjectiveId,
        destination: ObjectiveId,
        per_item_cap: u32,
    ) -> Result<Vec<Transfer>> {
        let origin_obj = objective!(self, &origin)?;
        let dest_obj = objective!(self, &destination)?;
        let mut transfers = Vec::new();
        // Only what the destination has room for (the credit on landing is
        // capped at capacity, so anything past that would just be thrown
        // away), and never airframes -- a supply helo doesn't sling jets.
        for (name, inv) in origin_obj.warehouse().equipment() {
            let d = dest_obj.get_equipment(name);
            let amount =
                inv.stored.min(per_item_cap).min(d.capacity.saturating_sub(d.stored));
            if amount > 0 && !is_airframe_item(name.as_str()) {
                transfers.push(Transfer {
                    source: origin,
                    target: destination,
                    amount,
                    item: TransferItem::Equipment(name.clone()),
                });
            }
        }
        for (name, inv) in origin_obj.warehouse().liquids() {
            let d = dest_obj.get_liquids(name);
            let amount =
                inv.stored.min(per_item_cap).min(d.capacity.saturating_sub(d.stored));
            if amount > 0 {
                transfers.push(Transfer {
                    source: origin,
                    target: destination,
                    amount,
                    item: TransferItem::Liquid(*name),
                });
            }
        }
        Ok(transfers)
    }

    /// Spawn the AI helicopter for a helo mission: cold-starts from `origin`
    /// (same `TakeOffParkingHot` mechanism as reactive CAP -- see the
    /// `UnitTag::HotStart` handling in `ephemeral::spawn_group`) and flies to
    /// a real landing at `destination`. Uses `helo_insertion.aircraft_template`
    /// -- deliberately its own field, separate from
    /// `warehouse.air_logistics.aircraft_template` (fixed-wing cargo planes
    /// between hubs; these missions land at arbitrary objectives in the
    /// open, not just airfields, so they need a real helicopter).
    /// A spot near `center` at least `HELO_CLEARANCE_M` from every unit and
    /// static the campaign knows about there, spawned or not -- a field's
    /// garrison is despawned while it is quiet and comes back the moment it is
    /// contested, so its absence right now proves nothing. Rings outward from
    /// the centre, eight bearings each; the centre itself if nothing is near.
    pub(super) fn clear_helo_spot(&self, center: Vector2) -> Vector2 {
        const HELO_CLEARANCE_M: f64 = 45.;
        const SEARCH_M: f64 = 450.;
        let near: SmallVec<[Vector2; 64]> = self
            .persisted
            .units
            .into_iter()
            .map(|(_, u)| u.pos)
            .filter(|p| (p - center).norm() <= SEARCH_M + HELO_CLEARANCE_M)
            .collect();
        let clear = |c: Vector2| near.iter().all(|p| (p - c).norm() >= HELO_CLEARANCE_M);
        if clear(center) {
            return center;
        }
        let mut r = 60.;
        while r <= SEARCH_M {
            for k in 0..8 {
                let a = k as f64 * std::f64::consts::FRAC_PI_4;
                let c = center + Vector2::new(a.cos(), a.sin()) * r;
                if clear(c) {
                    return c;
                }
            }
            r += 60.;
        }
        center
    }

    /// `to` sends it to a map point instead of `destination`, which is then
    /// only recorded.
    pub(super) fn spawn_helo_mission(
        &mut self,
        lua: MizLua,
        origin: ObjectiveId,
        destination: ObjectiveId,
        player: dcso3::net::Ucid,
        cost: i32,
        kind: HeloMissionKind,
        now: DateTime<Utc>,
        to: Option<HeloTo>,
    ) -> Result<HeloMissionId> {
        let helo_cfg = self
            .ephemeral
            .cfg
            .helo_insertion
            .clone()
            .ok_or_else(|| anyhow!("AI helo missions are not enabled"))?;

        let origin_obj = objective!(self, &origin)?;
        let side = origin_obj.owner();
        let origin_pos = origin_obj.pos();
        let origin_name = origin_obj.name.clone();
        let (dest_pos, dest_name) = match &to {
            Some(to) => (to.pos, to.name.clone()),
            None => {
                let dest_obj = objective!(self, &destination)?;
                (dest_obj.pos(), dest_obj.name.clone())
            }
        };

        let template = to
            .as_ref()
            .and_then(|t| t.template.clone())
            .or_else(|| helo_cfg.aircraft_template.get(&side).cloned());
        let (aircraft_template, altitude_m, speed_kph) = match template {
            Some(t) => (t, helo_cfg.altitude_m, helo_cfg.speed_kph),
            None => bail!(
                "no helo_insertion.aircraft_template configured for side {:?}",
                side
            ),
        };

        let mission_id: HeloMissionId = format_compact!(
            "HELO_{}_{}_{}",
            side.to_str(),
            self.ephemeral.helo_mission_counter,
            now.timestamp()
        );
        self.ephemeral.helo_mission_counter += 1;

        let delta = dest_pos - origin_pos;
        let heading = delta.y.atan2(delta.x);
        let speed_mps = speed_kph / 3.6;

        use crate::db::group::DeployKind;
        use crate::spawnctx::{SpawnCtx, SpawnLoc};
        use bfprotocols::cfg::UnitTag;
        use dcso3::LuaVec2;
        use dcso3::controller::{
            ActionTyp, AltType, MissionPoint, PointType, Task, TurnMethod,
        };
        use dcso3::env::miz::Miz;

        let spawn_ctx = SpawnCtx::new(lua)?;
        let miz = Miz::singleton(lua)?;
        let idx = miz.index()?;

        // Most FOBs have no pad, so the helo starts on open ground at the
        // field -- and it used to start exactly at the zone centre, which is
        // where the garrison stands whenever the field is awake (contested).
        // DCS answered by blowing the helo up a second after it appeared.
        let launch_pos = self.clear_helo_spot(origin_pos);
        if launch_pos != origin_pos {
            info!(
                "[HELO_MISSION] {} launch spot at {} moved {:.0}m off the zone centre to clear the units there",
                mission_id,
                origin_name,
                (launch_pos - origin_pos).norm()
            );
        }

        // `DeployKind::Objective { origin }` + the `HotStart` tag is what
        // makes `ephemeral::spawn_group` rewrite waypoint 0 into a real
        // parking start at the resolved origin airbase -- same path reactive
        // CAP uses. WP0 below is a placeholder the rewrite replaces; WP1 is
        // the only waypoint that matters as written, an actual Land at the
        // destination (not a "get within N metres while still flying" cruise
        // point like the auto-dispatch air logistics route uses).
        let group_id = self.add_group(
            &spawn_ctx,
            &idx,
            side,
            SpawnLoc::AtPosExact { pos: launch_pos, group_heading: heading },
            &aircraft_template,
            DeployKind::Objective { origin },
            // Either tag makes `ephemeral::spawn_group` rewrite waypoint 0
            // into a real start on the ground; they differ only in whether
            // the engines are already running when it gets there.
            if helo_cfg.cold_start {
                UnitTag::ColdStart.into()
            } else {
                UnitTag::HotStart.into()
            },
        )?;

        let land = dcso3::land::Land::singleton(lua)?;

        // Around the air defence this side knows about, low near it, down at
        // the safest spot in the zone (see `helo_route`). `None` with threat
        // avoidance off: the zone centre and the plain terrain route.
        let smart = match &to {
            Some(_) => None,
            None => self.plan_helo_threat_route(
                &land,
                side,
                origin_pos,
                &destination,
                &helo_cfg,
                &[],
            ),
        };
        // A FARP gets its own landing spot even with threat avoidance off:
        // the zone centre is the pad, ringed by the FARP's own tent, ammo
        // and fuel.
        let land_pos = smart
            .as_ref()
            .map(|s| s.land_pos)
            .or_else(|| match &to {
                Some(_) => None,
                None => self.farp_land_pos(&land, &destination),
            })
            .unwrap_or(dest_pos);

        // Terrain elevation at the destination: a Land waypoint's altitude is
        // the ground it lands on, not sea level.
        let dest_alt = land.get_height(LuaVec2(land_pos)).unwrap_or(0.0);

        // The transit leg used to be a single straight line at a fixed cruise
        // altitude, which is fine over the desert and fatal in the mountains:
        // the first ridge above `altitude_m` was flown into. Plan it against
        // the terrain instead -- around high ground where there's a way
        // around, over it where there isn't.
        let plan = plan_helo_route(
            &land,
            origin_pos,
            land_pos,
            &helo_cfg,
            smart.as_ref().and_then(|s| s.hint.as_ref()),
        );
        if plan.above_ceiling {
            warn!(
                "[HELO_MISSION] {} {} -> {}: no track under {:.0}m, highest terrain on the \
                 planned route is {:.0}m; the helo has to climb over it",
                mission_id,
                origin_name,
                dest_name,
                helo_cfg.max_altitude_m,
                plan.peak_terrain
            );
        }
        info!(
            "[HELO_MISSION] {} routed {} -> {} via {} cruise waypoint(s){}, peak terrain {:.0}m, \
             top of route {:.0}m",
            mission_id,
            origin_name,
            dest_name,
            plan.cruise.len(),
            if plan.detoured { " (detoured around high ground)" } else { "" },
            plan.peak_terrain,
            plan.cruise.iter().map(|(_, a)| *a).fold(plan.approach.1, f64::max)
        );

        let cruise_point = |pos: Vector2, alt: f64| MissionPoint {
            action: Some(ActionTyp::Air(TurnMethod::FlyOverPoint)),
            airdrome_id: None,
            helipad: None,
            typ: PointType::TurningPoint,
            link_unit: None,
            pos: LuaVec2(pos),
            alt,
            alt_typ: Some(AltType::BARO),
            time_re_fu_ar: None,
            eta: None,
            eta_locked: None,
            speed: speed_mps,
            speed_locked: None,
            name: None,
            task: Box::new(Task::ComboTask(vec![])),
        };

        // Only used if the ground-start rewrite can't resolve the launch
        // field; the planner has already set it to what the first leg needs.
        let departure_alt = plan.departure_alt.max(altitude_m);

        let mut route_points = Vec::with_capacity(plan.cruise.len() + 3);
        route_points.push(MissionPoint {
            // Overwritten by the HotStart rewrite in `spawn_group` when the
            // origin field resolves; a plain fly-over is the sane fallback
            // if it doesn't, since an action-less waypoint is one DCS may
            // decline to fly at all.
            action: Some(ActionTyp::Air(TurnMethod::FlyOverPoint)),
            airdrome_id: None,
            helipad: None,
            typ: PointType::TurningPoint,
            link_unit: None,
            pos: LuaVec2(launch_pos),
            alt: departure_alt,
            alt_typ: Some(AltType::BARO),
            time_re_fu_ar: None,
            eta: Some(dcso3::Time(0.)),
            eta_locked: Some(true),
            speed: speed_mps,
            speed_locked: Some(true),
            name: None,
            // The defensive AI options; the ground-start rewrite keeps them.
            task: Box::new(super::helo_route::defensive_task(&helo_cfg)),
        });
        for (pos, alt) in plan.cruise.iter().copied() {
            route_points.push(cruise_point(pos, alt));
        }
        route_points.push(cruise_point(plan.approach.0, plan.approach.1));
        route_points.push(MissionPoint {
            // A Land waypoint DCS will actually fly needs the same shape
            // the mission editor writes: action "Landing", the field
            // elevation as its altitude, and a real transit speed. Left as
            // action-less at zero speed the group spawns on the ramp with
            // a route it won't fly -- engines running, never lifts off.
            action: Some(ActionTyp::Air(TurnMethod::Landing)),
            airdrome_id: None,
            helipad: None,
            typ: PointType::Land,
            link_unit: None,
            pos: LuaVec2(land_pos),
            alt: dest_alt,
            alt_typ: Some(AltType::BARO),
            // Sit on the ground for up to 10 minutes -- plenty of margin
            // for the mission-poll tick (every ~10s) to see it landed and
            // apply the payoff before DCS would otherwise send it home.
            time_re_fu_ar: Some(to.as_ref().map(|t| t.stay_secs).unwrap_or(600) as _),
            eta: None,
            eta_locked: None,
            speed: speed_mps,
            speed_locked: None,
            name: None,
            task: Box::new(Task::ComboTask(vec![])),
        });

        {
            let mut perf = Perf::get_mut();
            let perf = Arc::make_mut(&mut perf.inner);
            self.ephemeral.spawn_group(
                perf,
                &self.persisted,
                &idx,
                &spawn_ctx,
                group!(self, group_id)?,
                route_points,
            )?;
        }

        // Startup, the flight at cruise speed with half again for the climbs
        // and the approach, and the 10 minutes it may sit on the ground.
        let flight_secs = (dest_pos - origin_pos).norm() / speed_mps.max(1.) * 1.5;
        let stay_secs = to.as_ref().map(|t| t.stay_secs as i64).unwrap_or(0);
        let deadline =
            now + chrono::Duration::seconds(flight_secs as i64 + 20 * 60 + stay_secs);
        let mission = HeloMission {
            id: mission_id.clone(),
            group_id,
            kind,
            origin,
            destination,
            side,
            player,
            cost,
            spawn_time: now,
            state: HeloMissionState::InTransit,
            last_pos: launch_pos,
            last_check: now,
            deadline: Some(deadline),
            launch_pos: Some(launch_pos),
            airborne_at: None,
            ground_fuel: None,
            low_hover_since: None,
        };
        info!(
            "[HELO_MISSION] {} dispatched from {} to {}",
            mission_id, origin_name, dest_name
        );
        self.ephemeral.active_helo_missions.insert(mission_id.clone(), mission);
        if let Some(smart) = smart {
            self.helo_route_dispatched(
                &mission_id,
                origin_pos,
                smart,
                &dest_name,
                speed_mps,
            );
        }
        Ok(mission_id)
    }

    /// F10-callable: send an AI helicopter to insert a fresh troop group at
    /// `destination`. Costs the troop's own `cost` plus
    /// `helo_insertion.troop_mission_cost`. Cold-starts from the nearest
    /// friendly airbase and only deploys the troops once actually landed.
    pub fn call_helo_troop_insertion(
        &mut self,
        lua: MizLua,
        side: Side,
        ucid: Option<dcso3::net::Ucid>,
        treasury_paid: bool,
        destination: ObjectiveId,
        now: DateTime<Utc>,
    ) -> Result<HeloMissionId> {
        let cfg = self
            .ephemeral
            .cfg
            .helo_insertion
            .clone()
            .ok_or_else(|| anyhow!("AI helo missions are not enabled"))?;
        let dest_obj = objective!(self, &destination)?;
        if dest_obj.owner() == side && !dest_obj.captureable() {
            bail!("{} is already yours and isn't under threat", dest_obj.name);
        }
        let efforts = self.capture_efforts_toward(side, destination);
        if !super::ground_insertion::effort_room(efforts, cfg.max_efforts_per_objective) {
            bail!(
                "{} already has {efforts} troop insertion(s) on the way, wait for one to land",
                dest_obj.name
            );
        }
        let dest_pos = dest_obj.pos();
        let origin = self
            .nearest_helo_launch_field(lua, side, dest_pos, Some(destination))
            .ok_or_else(|| {
                anyhow!("no friendly field able to launch the mission (a launch field has to be an airbase, FARP or FOB with a live DCS pad)")
            })?;
        let origin_obj = objective!(self, &origin)?;
        let range = na::distance(&origin_obj.pos().into(), &dest_pos.into());
        if range > cfg.max_range_m {
            bail!(
                "nearest friendly launch field ({}) is {:.0}km away, past the {:.0}km max range",
                origin_obj.name,
                range / 1000.,
                cfg.max_range_m / 1000.
            );
        }
        let troop_cfg = self
            .ephemeral
            .deployable_idx
            .get(&side)
            .ok_or_else(|| anyhow!("no troops configured for {:?}", side))?
            .squads_by_name
            .get(cfg.troop_name.as_str())
            .ok_or_else(|| {
                anyhow!(
                    "configured helo_insertion troop '{}' not found for {:?}",
                    cfg.troop_name,
                    side
                )
            })?
            .clone();
        // No player, or a commander ordering it from the HQ panel: the
        // treasury pays, and `ucid` (if any) only owns the squad.
        let total_cost = if ucid.is_some() && !treasury_paid {
            troop_cfg.cost as i32 + cfg.troop_mission_cost
        } else {
            0
        };
        let ucid_ = ucid.unwrap_or_default();
        let available = self.player(&ucid_).map(|p| p.points).unwrap_or(0);
        if ucid.is_some() && available < total_cost {
            bail!(
                "not enough points for a helo troop insertion ({total_cost} needed, {available} \
                 available)"
            );
        }
        let mission_id = self.spawn_helo_mission(
            lua,
            origin,
            destination,
            ucid_,
            total_cost,
            HeloMissionKind::TroopInsertion,
            now,
            None,
        )?;
        if total_cost > 0 {
            self.adjust_points(&ucid_, -total_cost, "AI helo troop insertion");
        }
        Ok(mission_id)
    }

    /// F10-callable: send an AI helicopter loaded with surplus supply from
    /// the nearest friendly hub to `destination`. Costs
    /// `helo_insertion.supply_mission_cost`.
    pub fn call_helo_resource_delivery(
        &mut self,
        lua: MizLua,
        side: Side,
        ucid: Option<dcso3::net::Ucid>,
        destination: ObjectiveId,
        now: DateTime<Utc>,
    ) -> Result<HeloMissionId> {
        let cfg = self
            .ephemeral
            .cfg
            .helo_insertion
            .clone()
            .ok_or_else(|| anyhow!("AI helo missions are not enabled"))?;
        let dest_obj = objective!(self, &destination)?;
        let dest_pos = dest_obj.pos();
        let origin = self
            .nearest_helo_launch_field(lua, side, dest_pos, Some(destination))
            .ok_or_else(|| {
                anyhow!("no friendly field able to launch the mission (a launch field has to be an airbase, FARP or FOB with a live DCS pad)")
            })?;
        let origin_obj = objective!(self, &origin)?;
        let range = na::distance(&origin_obj.pos().into(), &dest_pos.into());
        if range > cfg.max_range_m {
            bail!(
                "nearest friendly hub ({}) is {:.0}km away, past the {:.0}km max range",
                origin_obj.name,
                range / 1000.,
                cfg.max_range_m / 1000.
            );
        }
        let transfers = self.build_helo_supply_transfer(
            origin,
            destination,
            cfg.supply_amount_per_item,
        )?;
        if transfers.is_empty() {
            bail!(
                "{} has nothing on hand that {} has room for",
                origin_obj.name,
                dest_obj.name
            );
        }
        let cost = if ucid.is_some() { cfg.supply_mission_cost } else { 0 };
        let ucid_ = ucid.unwrap_or_default();
        let available = self.player(&ucid_).map(|p| p.points).unwrap_or(0);
        if ucid.is_some() && available < cost {
            bail!(
                "not enough points for a helo supply run ({} needed, {available} available)",
                cfg.supply_mission_cost
            );
        }
        let mission_id = self.spawn_helo_mission(
            lua,
            origin,
            destination,
            ucid_,
            cost,
            HeloMissionKind::ResourceDelivery { transfers: transfers.clone() },
            now,
            None,
        )?;
        // Load it now, like every other transport. The origin used to be
        // debited only on landing, from whatever it held by then, so a field
        // that had emptied meanwhile wrapped its count to four billion.
        if !self.load_transport(
            TransportKind::Helo,
            &mission_id,
            origin,
            destination,
            &transfers,
            now,
        ) {
            bail!("the launch field had nothing left to load");
        }
        if ucid.is_some() {
            self.adjust_points(&ucid_, -cost, "AI helo resource delivery");
        }
        Ok(mission_id)
    }

    /// Poll all active helo missions: despawn destroyed ones, and on landing
    /// apply the payoff (deploy troops / transfer supply) before despawning.
    /// Called once per slow tick from `lib.rs`, same cadence as convoys.
    pub fn tick_helo_missions(&mut self, lua: MizLua, now: DateTime<Utc>) -> Result<()> {
        let Some(cfg) = self.ephemeral.cfg.helo_insertion.clone() else {
            return Ok(());
        };
        let landing_radius = cfg.landing_radius_m;

        let mut completed: SmallVec<[HeloMissionId; 4]> = smallvec![];
        let mut despawn: SmallVec<[bfprotocols::db::group::GroupId; 4]> = smallvec![];
        // (player, points to hand back, what to tell them). A mission that
        // never delivers gives the points back -- the player paid for troops
        // on the ground or supply in the warehouse, and got neither.
        let mut refunds: SmallVec<[(dcso3::net::Ucid, i32, CompactString); 2]> =
            smallvec![];
        let mut delivered_msgs: SmallVec<[(dcso3::net::Ucid, CompactString); 2]> =
            smallvec![];
        #[allow(clippy::type_complexity)]
        let mut to_deploy_troops: SmallVec<
            [(
                Vector2,
                dcso3::String,
                Side,
                dcso3::net::Ucid,
                ObjectiveId,
                CompactString,
                f32,
            ); 2],
        > = smallvec![];
        // Where each supply run's cargo ends up (troop runs carry none).
        let mut cargo: SmallVec<[(HeloMissionId, Side, TransportEnd); 2]> = smallvec![];
        // Failed troop insertions, to go in by road instead of being refunded.
        let mut diverted: SmallVec<[super::ground_insertion::FailedInsertion; 2]> =
            smallvec![];
        use super::ground_insertion::refund_or_divert;

        for mission_id in
            self.ephemeral.active_helo_missions.keys().cloned().collect::<Vec<_>>()
        {
            let Some(mission) = self.ephemeral.active_helo_missions.get_mut(&mission_id)
            else {
                continue;
            };
            if matches!(mission.kind, HeloMissionKind::FatCow { .. }) {
                continue;
            }
            if (now - mission.last_check).num_seconds() < 10 {
                continue;
            }
            mission.last_check = now;

            let (player, cost) = (mission.player, mission.cost);
            let carries =
                matches!(mission.kind, HeloMissionKind::ResourceDelivery { .. });
            let side = mission.side;
            let group_name = match group!(self, &mission.group_id) {
                Ok(g) => g.name.clone(),
                Err(_) => {
                    warn!("[HELO_MISSION] {} group not found in database", mission_id);
                    refund_or_divert(
                        &mut refunds,
                        &mut diverted,
                        &mission_id,
                        mission,
                        format_compact!("helo mission lost"),
                    );
                    if carries {
                        cargo.push((mission_id.clone(), side, TransportEnd::Lost));
                    }
                    completed.push(mission_id.clone());
                    continue;
                }
            };
            let (dest_name, dest_pos, dest_radius) = match self
                .persisted
                .objectives
                .get(&mission.destination)
            {
                Some(o) => (o.name.clone(), o.pos(), o.zone.radius()),
                None => {
                    warn!("[HELO_MISSION] {} destination no longer exists", mission_id);
                    refunds.push((
                        player,
                        cost,
                        format_compact!("helo mission target lost"),
                    ));
                    if carries {
                        cargo.push((mission_id.clone(), side, TransportEnd::Returned));
                    }
                    despawn.push(mission.group_id);
                    completed.push(mission_id.clone());
                    continue;
                }
            };

            // The Land waypoint is the zone centre, but the AI puts down on the
            // nearest clear patch -- at a garrisoned base that is often more
            // than `landing_radius_m` out, and the helo then sat there, doors
            // open, never counted as delivered. Down anywhere in the zone counts.
            let delivery_radius = landing_radius.max(dest_radius);
            let origin_name = self
                .persisted
                .objectives
                .get(&mission.origin)
                .map(|o| o.name.clone())
                .unwrap_or_else(|| "its launch field".into());
            let startup_limit_secs = if cfg.cold_start {
                HELO_COLD_STARTUP_LIMIT_SECS
            } else {
                HELO_HOT_STARTUP_LIMIT_SECS
            };
            match mission.poll(lua, now, &group_name, dest_pos, delivery_radius) {
                HeloMissionState::InTransit => {
                    let age_secs = (now - mission.spawn_time).num_seconds();
                    // Empty tanks never fix themselves, so there's no point
                    // waiting out the startup limit for one.
                    let dry =
                        mission.ground_fuel.is_some_and(|f| f <= 0.) && age_secs > 30;
                    if mission.airborne_at.is_none()
                        && (dry || age_secs > startup_limit_secs)
                    {
                        // Stuck on the ground at the launch field. Waiting out
                        // the full flight deadline just made the player sit
                        // through 20+ minutes of nothing before a refund that
                        // didn't say what went wrong.
                        let why = mission.never_launched_reason(startup_limit_secs / 60);
                        warn!(
                            "[HELO_MISSION] {} ({}) never got airborne at {}: {}; fuel {:?}, \
                             {:.0}m from its launch spot",
                            mission_id,
                            cfg.aircraft_template
                                .get(&side)
                                .map(|t| t.as_str())
                                .unwrap_or("?"),
                            origin_name,
                            why,
                            mission.ground_fuel,
                            mission
                                .launch_pos
                                .map(|p| (mission.last_pos - p).norm())
                                .unwrap_or(0.)
                        );
                        refund_or_divert(
                            &mut refunds,
                            &mut diverted,
                            &mission_id,
                            mission,
                            format_compact!(
                                "your helo to {dest_name} never took off from {origin_name}: {why}, mission cancelled"
                            ),
                        );
                        if carries {
                            cargo.push((
                                mission_id.clone(),
                                side,
                                TransportEnd::Returned,
                            ));
                        }
                        despawn.push(mission.group_id);
                        completed.push(mission_id.clone());
                    } else if mission.deadline.is_some_and(|d| now > d) {
                        info!(
                            "[HELO_MISSION] {} timed out, last seen {:.0}m from {}",
                            mission_id,
                            (mission.last_pos - dest_pos).norm(),
                            dest_name
                        );
                        refund_or_divert(
                            &mut refunds,
                            &mut diverted,
                            &mission_id,
                            mission,
                            format_compact!(
                                "helo mission to {dest_name} never made it down, recalled"
                            ),
                        );
                        if carries {
                            cargo.push((
                                mission_id.clone(),
                                side,
                                TransportEnd::Returned,
                            ));
                        }
                        despawn.push(mission.group_id);
                        completed.push(mission_id.clone());
                    }
                }
                HeloMissionState::Destroyed => {
                    let airborne = mission.airborne_at.is_some();
                    info!(
                        "[HELO_MISSION] {} destroyed {}",
                        mission_id,
                        if airborne { "en route" } else { "before it took off" }
                    );
                    let why = if airborne {
                        format_compact!("helo mission to {dest_name} lost en route")
                    } else {
                        format_compact!(
                            "helo mission to {dest_name} lost on the ground at {origin_name} before it took off"
                        )
                    };
                    refund_or_divert(
                        &mut refunds,
                        &mut diverted,
                        &mission_id,
                        mission,
                        why,
                    );
                    if carries {
                        cargo.push((mission_id.clone(), side, TransportEnd::Lost));
                    }
                    // The DCS group is gone but the campaign's record of it
                    // was left behind forever.
                    despawn.push(mission.group_id);
                    completed.push(mission_id.clone());
                }
                HeloMissionState::Delivered => {
                    info!("[HELO_MISSION] {} landed and delivered", mission_id);
                    match &mission.kind {
                        HeloMissionKind::TroopInsertion => {
                            // Where the helo actually is, so the squad steps
                            // out of it -- unless it landed outside the zone,
                            // where troops can't capture anything.
                            let at =
                                match self.persisted.objectives.get(&mission.destination)
                                {
                                    Some(o) if o.zone.contains(mission.last_pos) => {
                                        mission.last_pos
                                    }
                                    _ => dest_pos,
                                };
                            // The "troops are on the ground" message waits for
                            // the spawn to actually succeed, below.
                            to_deploy_troops.push((
                                at,
                                cfg.troop_name.clone(),
                                mission.side,
                                mission.player,
                                mission.origin,
                                CompactString::from(dest_name.as_str()),
                                // treasury-paid missions cost the player 0
                                if mission.cost > 0 { 1. } else { 0. },
                            ));
                        }
                        // Run by fat_cow::tick_fat_cow_missions instead.
                        HeloMissionKind::FatCow { .. } => (),
                        HeloMissionKind::ResourceDelivery { .. } => {
                            // deliver_cargo re-checks the owner: a field that
                            // fell while the helo was inbound doesn't get the
                            // load, it goes back to the launch field.
                            let still_ours = self
                                .persisted
                                .objectives
                                .get(&mission.destination)
                                .is_some_and(|o| o.owner == side);
                            cargo.push((
                                mission_id.clone(),
                                side,
                                TransportEnd::Delivered,
                            ));
                            delivered_msgs.push((
                                player,
                                if still_ours {
                                    format_compact!("your helo delivered its supply run to {dest_name}")
                                } else {
                                    format_compact!(
                                        "your helo landed at {dest_name}, but it is no longer ours -- the supply went back"
                                    )
                                },
                            ));
                        }
                    }
                    despawn.push(mission.group_id);
                    completed.push(mission_id.clone());
                }
            }
        }

        for id in completed {
            if let Some(m) = self.ephemeral.active_helo_missions.remove(&id) {
                self.ephemeral
                    .note_transport_outcome(&id, m.state == HeloMissionState::Delivered);
            }
        }
        for (ucid, msg) in delivered_msgs {
            self.ephemeral.panel_to_player(&self.persisted, 15, &ucid, msg);
        }
        // Failed troop insertions go in by road (`ground_insertion`); only the
        // ones that can't join the refunds below.
        self.divert_to_road(lua, diverted, &mut refunds, now);
        // Always say it. The refund used to carry the only message, so a
        // free troop insertion (cost 0 on the live config) vanished without a
        // word and players were left thinking nothing had been dispatched.
        for (ucid, cost, why) in refunds {
            if cfg.refund_on_loss && cost > 0 {
                self.ephemeral.panel_to_player(
                    &self.persisted,
                    15,
                    &ucid,
                    format_compact!("{why}, refunding {cost} points"),
                );
                self.adjust_points(&ucid, cost, &why);
            } else {
                self.ephemeral.panel_to_player(&self.persisted, 15, &ucid, why);
            }
        }
        for gid in despawn {
            if let Err(e) = self.delete_group(&gid) {
                warn!("failed to despawn delivered helo mission group {gid}: {e:?}");
            }
        }
        if !to_deploy_troops.is_empty() {
            let miz = dcso3::env::miz::Miz::singleton(lua)?;
            let idx = miz.index()?;
            for (pos, troop, side, ucid, origin, dest_name, cost_fraction) in
                to_deploy_troops
            {
                let msg = match self.paratroops_to_point(
                    lua,
                    &idx,
                    pos,
                    troop,
                    side,
                    ucid,
                    origin,
                    cost_fraction,
                ) {
                    Ok(_) => format_compact!(
                        "your helo landed at {dest_name}, troops are on the ground -- keep them alive in the zone to capture it"
                    ),
                    Err(e) => {
                        warn!(
                            "[HELO_MISSION] troop insertion at {dest_name} failed to deploy: {e:?}"
                        );
                        format_compact!(
                            "your helo landed at {dest_name} but the troops could not be deployed: {e}"
                        )
                    }
                };
                self.ephemeral.panel_to_player(&self.persisted, 15, &ucid, msg);
            }
        }
        for (id, side, end) in cargo {
            match end {
                TransportEnd::Delivered => self.deliver_cargo(&id, side),
                TransportEnd::Lost => self.lose_cargo(&id),
                TransportEnd::Returned => self.refund_cargo(&id),
            }
        }
        // Re-route the ones still flying that need it (`helo_route`).
        self.tick_helo_routes(lua, now);
        Ok(())
    }

    /// Spawn an AI ship to deliver supplies from a naval base to a carrier group
    fn spawn_sea_logistics_route(
        &mut self,
        lua: MizLua,
        origin: ObjectiveId,
        destination: ObjectiveId,
        cargo_type: ConvoyCargoType,
        transfers: Vec<Transfer>,
        lane: Option<&[Vector2]>,
        now: DateTime<Utc>,
    ) -> Result<Option<CompactString>> {
        let cfg = match &self.ephemeral.cfg.warehouse {
            Some(w) => w,
            None => return Ok(None),
        };

        let sea_cfg = match &cfg.sea_logistics {
            Some(c) if c.enabled => c,
            _ => return Ok(None),
        };

        let origin_obj = objective!(self, &origin)?;
        let dest_obj = objective!(self, &destination)?;
        let side = origin_obj.owner;
        let origin_pos = origin_obj.pos();
        let dest_pos = dest_obj.pos();
        let origin_name = origin_obj.name.clone();
        let dest_name = dest_obj.name.clone();

        let (ship_template, speed_kph) = match sea_cfg.ship_template.get(&side) {
            Some(t) => (t.clone(), sea_cfg.speed_kph),
            None => {
                warn!(
                    "No ship template configured for side {:?}, skipping sea route spawn",
                    side
                );
                return Ok(None);
            }
        };

        let route_id = format_compact!(
            "SEA_{}_{}_{}",
            side.to_str(),
            self.ephemeral.sea_route_counter,
            now.timestamp()
        );
        self.ephemeral.sea_route_counter += 1;

        use crate::db::group::DeployKind;
        use crate::spawnctx::{SpawnCtx, SpawnLoc};
        use dcso3::LuaVec2;
        use dcso3::controller::{
            ActionTyp, AltType, MissionPoint, PointType, Task, VehicleFormation,
        };
        use dcso3::env::miz::Miz;
        use enumflags2::BitFlags;

        let spawn_ctx = SpawnCtx::new(lua)?;
        let miz = Miz::singleton(lua)?;
        let idx = miz.index()?;

        // A lane is sailed point by point, every point in open water; a run
        // to a carrier goes straight from the naval base. Either way the
        // ships put to sea where there is water for all of them: the naval
        // base itself is usually ashore.
        let what = format!("{origin_name} -> {dest_name}");
        let first = lane.and_then(|l| l.first().copied()).unwrap_or(origin_pos);
        let start = ship_start(lua, &spawn_ctx, &idx, side, &ship_template, first, &what);
        let reach = template_reach(&spawn_ctx, &idx, side, &ship_template);
        let path: Vec<Vector2> = match lane {
            Some(lane) if !lane.is_empty() => {
                let mut lane = lane.to_vec();
                lane[0] = start;
                water_path(lua, &lane, reach, &what)
            }
            _ => vec![],
        };
        let first_leg = match path.as_slice() {
            [_, b, ..] => *b - start,
            _ => dest_pos - start,
        };
        let heading = first_leg.y.atan2(first_leg.x);
        let speed_mps = speed_kph / 3.6;

        let group_id = self.add_group(
            &spawn_ctx,
            &idx,
            side,
            SpawnLoc::AtPos {
                pos: start,
                offset_direction: Vector2::new(0., 0.),
                group_heading: heading,
            },
            &ship_template,
            DeployKind::Objective { origin },
            BitFlags::empty(),
        )?;

        let point = |pos: Vector2, first: bool| MissionPoint {
            action: Some(ActionTyp::Ground(VehicleFormation::Vee)),
            airdrome_id: None,
            helipad: None,
            typ: PointType::TurningPoint,
            link_unit: None,
            pos: LuaVec2(pos),
            alt: 0.,
            alt_typ: Some(AltType::BARO),
            time_re_fu_ar: None,
            eta: first.then_some(dcso3::Time(0.)),
            eta_locked: first.then_some(true),
            speed: speed_mps,
            speed_locked: first.then_some(true),
            name: None,
            task: Box::new(Task::ComboTask(vec![])),
        };
        let route_points: Vec<MissionPoint> = if path.is_empty() {
            vec![point(start, true), point(dest_pos, false)]
        } else {
            path.iter().enumerate().map(|(i, p)| point(*p, i == 0)).collect()
        };

        let spawned = {
            let mut perf = Perf::get_mut();
            let perf = Arc::make_mut(&mut perf.inner);
            group!(self, group_id).and_then(|group| {
                self.ephemeral.spawn_group(
                    perf,
                    &self.persisted,
                    &idx,
                    &spawn_ctx,
                    group,
                    route_points,
                )
            })
        };
        if let Err(e) = spawned {
            // don't leave a ship group in the db that DCS never got
            if let Err(de) = self.delete_group(&group_id) {
                error!("{what}: could not remove an unspawned ship group: {de:?}");
            }
            return Err(e);
        }

        let route = SeaLogisticsRoute {
            id: route_id.clone(),
            group_id,
            origin,
            destination,
            cargo_type,
            transfers,
            spawn_time: now,
            state: LogiRouteState::InTransit,
            side,
            last_pos: start,
            last_check: now,
            path,
            stall_anchor: None,
            stall_since: None,
        };

        self.ephemeral.active_sea_routes.insert(route_id.clone(), route);
        self.ephemeral.last_sea_route_spawn.insert(side, now);

        info!(
            "Spawned {} sea logistics route {} from {} to {}",
            cargo_type.as_str(),
            route_id,
            origin_name,
            dest_name
        );

        Ok(Some(route_id))
    }

    /// Put ship group `template` to sea for `side` at the start of `path`
    /// (every point moved to open water first), sailing the path at
    /// `speed_kph`. Session scoped (`EventSpawn`): a restart drops it. Returns
    /// the group and the path it was given.
    pub(crate) fn spawn_ships_on_path(
        &mut self,
        lua: MizLua,
        idx: &dcso3::env::miz::MizIndex,
        side: Side,
        template: &str,
        origin: ObjectiveId,
        path: &[Vector2],
        speed_kph: f64,
        what: &str,
    ) -> Result<(GroupId, Vec<Vector2>)> {
        use crate::db::group::DeployKind;
        use crate::spawnctx::{SpawnCtx, SpawnLoc};
        use bfprotocols::cfg::UnitTag;
        if path.len() < 2 {
            bail!("{what}: a ship route needs two points")
        }
        let spctx = SpawnCtx::new(lua)?;
        let start = ship_start(lua, &spctx, idx, side, template, path[0], what);
        let mut path = path.to_vec();
        path[0] = start;
        let path =
            water_path(lua, &path, template_reach(&spctx, idx, side, template), what);
        let leg = path[1] - start;
        let gid = self.add_group(
            &spctx,
            idx,
            side,
            SpawnLoc::AtPos {
                pos: start,
                offset_direction: Vector2::new(0., 0.),
                group_heading: leg.y.atan2(leg.x),
            },
            template,
            DeployKind::Objective { origin },
            UnitTag::EventSpawn.into(),
        )?;
        let spawned = {
            let mut perf = Perf::get_mut();
            let perf = Arc::make_mut(&mut perf.inner);
            group!(self, gid).and_then(|group| {
                self.ephemeral.spawn_group(
                    perf,
                    &self.persisted,
                    idx,
                    &spctx,
                    group,
                    ship_route(&path, speed_kph),
                )
            })
        };
        if let Err(e) = spawned {
            if let Err(de) = self.delete_group(&gid) {
                error!("{what}: could not remove an unspawned ship group: {de:?}");
            }
            return Err(e);
        }
        Ok((gid, path))
    }

    /// The configured sea lanes that can sail right now, by (naval base,
    /// destination): the base is a naval base, and both ends belong to the
    /// same side. Paths are in DCS x/y metres.
    pub(super) fn live_sea_lanes(
        &self,
    ) -> FxHashMap<(ObjectiveId, ObjectiveId), Vec<Vector2>> {
        let mut out = FxHashMap::default();
        let Some(sea) =
            self.ephemeral.cfg.warehouse.as_ref().and_then(|w| w.sea_logistics.as_ref())
        else {
            return out;
        };
        let by_name = |name: &str| {
            self.persisted
                .objectives
                .into_iter()
                .find(|(_, o)| o.name.as_str() == name)
                .map(|(id, o)| (*id, o))
        };
        for lane in &sea.lanes {
            let (Some((from, nb)), Some((to, dest))) =
                (by_name(lane.from.as_str()), by_name(lane.to.as_str()))
            else {
                continue;
            };
            if nb.kind.is_naval_base()
                && nb.owner != Side::Neutral
                && dest.owner == nb.owner
            {
                out.insert(
                    (from, to),
                    lane.path.iter().map(|(x, y)| Vector2::new(*x, *y)).collect(),
                );
            }
        }
        out
    }

    /// Say at load what is wrong with the sea lanes, rather than leaving a
    /// convoy that never sails to be puzzled over.
    pub(super) fn check_sea_lanes(&self, lua: MizLua) {
        let Some(sea) =
            self.ephemeral.cfg.warehouse.as_ref().and_then(|w| w.sea_logistics.as_ref())
        else {
            return;
        };
        if sea.lanes.is_empty() {
            return;
        }
        let land = Land::singleton(lua).ok();
        for lane in &sea.lanes {
            let find = |name: &str| {
                self.persisted
                    .objectives
                    .into_iter()
                    .find(|(_, o)| o.name.as_str() == name)
            };
            match find(lane.from.as_str()) {
                None => warn!(
                    "[SEA_LANE] {} -> {}: there is no objective {}",
                    lane.from, lane.to, lane.from
                ),
                Some((_, o)) if !o.kind.is_naval_base() => warn!(
                    "[SEA_LANE] {} -> {}: {} is not a naval base, so nothing sails from it",
                    lane.from, lane.to, lane.from
                ),
                Some(_) => (),
            }
            if find(lane.to.as_str()).is_none() {
                warn!(
                    "[SEA_LANE] {} -> {}: there is no objective {}",
                    lane.from, lane.to, lane.to
                );
            }
            if let Some(land) = land.as_ref() {
                for (i, (x, y)) in lane.path.iter().enumerate() {
                    let wet = matches!(
                        land.get_surface_type(LuaVec2(Vector2::new(*x, *y))),
                        Ok(dcso3::land::SurfaceType::Water)
                    );
                    if !wet {
                        warn!(
                            "[SEA_LANE] {} -> {}: point {} ({x:.0}, {y:.0}) is not open water; \
                             convoys will be moved to the nearest water there",
                            lane.from,
                            lane.to,
                            i + 1
                        );
                    }
                }
            }
        }
        info!("[SEA_LANE] {} sea lanes configured", sea.lanes.len());
    }

    pub fn deliver_supplies_from_logistics_hubs(
        &mut self,
        lua: MizLua,
        now: DateTime<Utc>,
    ) -> Result<Vec<Transfer>> {
        self.update_supply_status().context("updating supply status")?;
        let mut transfers: Vec<Transfer> = vec![];

        // Check which transport modes are enabled
        let convoy_enabled = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.convoy.as_ref())
            .map(|c| c.enabled)
            .unwrap_or(false);

        let air_enabled = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.air_logistics.as_ref())
            .map(|a| a.enabled)
            .unwrap_or(false);

        let sea_enabled = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.sea_logistics.as_ref())
            .map(|s| s.enabled)
            .unwrap_or(false);

        // Collect hub IDs to avoid borrowing issues
        let hub_ids: SmallVec<[ObjectiveId; 16]> =
            self.persisted.logistics_hubs.into_iter().copied().collect();

        // Collect spawn info to execute after we're done with objective references
        struct RouteSpawnInfo {
            origin: ObjectiveId,
            destination: ObjectiveId,
            cargo_type: ConvoyCargoType,
            transfers: Vec<Transfer>,
        }
        let mut convoys_to_spawn: Vec<RouteSpawnInfo> = Vec::new();
        let mut air_routes_to_spawn: Vec<RouteSpawnInfo> = Vec::new();
        // What this pass has already promised out of each source's stock.
        // Every schedule below used to size its loads from the same
        // untouched snapshot of the hub, so the instant, road and air plans
        // (and every carrier a naval base serves) could each hand out the
        // whole releasable amount -- up to several times what the hub held,
        // which the old raw debit then wrapped round to four billion.
        let mut committed: FxHashMap<(ObjectiveId, TransferItem), u32> =
            FxHashMap::default();

        // ── Transport budget for this tick ────────────────────────────────
        // `max_concurrent_convoys`, the convoy `spawn_interval_ticks` and the
        // new per-destination cooldown are read here. They were configured
        // but never actually consulted, so dispatch was completely
        // unthrottled: every hub launched a fresh weapons convoy AND a fresh
        // fuel convoy to every destination that was even one round short, on
        // every tick. Air routes get the same treatment, as a budget that
        // decrements as we hand loads out rather than a per-hub snapshot.
        let tick_minutes =
            self.ephemeral.cfg.warehouse.as_ref().map(|w| w.tick).unwrap_or(10) as i64;
        let (convoy_max_concurrent, convoy_spawn_interval_ticks, convoy_cooldown_ticks) =
            match self.ephemeral.cfg.warehouse.as_ref().and_then(|w| w.convoy.as_ref()) {
                Some(c) => (
                    c.max_concurrent_convoys as usize,
                    c.spawn_interval_ticks as i64,
                    c.dispatch_cooldown_ticks as i64,
                ),
                None => (10, 2, 2),
            };
        let (air_supply_threshold, air_max_concurrent, air_spawn_interval_ticks) =
            match self
                .ephemeral
                .cfg
                .warehouse
                .as_ref()
                .and_then(|w| w.air_logistics.as_ref())
            {
                Some(a) => (
                    a.supply_threshold,
                    a.max_concurrent_routes as usize,
                    a.spawn_interval_ticks as i64,
                ),
                None => (50, 6, 3),
            };
        // A hub keeps an operational reserve rather than emptying itself into
        // the first convoy that asks. Without it one lost convoy leaves the
        // whole theatre dry until the next production delivery.
        let reserve_frac = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .map(|w| w.hub_reserve_percent.min(100) as f32 / 100.)
            .unwrap_or(0.);
        let releasable = move |inv: &Inventory| -> u32 {
            inv.stored.saturating_sub((inv.capacity as f32 * reserve_frac) as u32)
        };
        let (front_line_routing, route_margin) =
            match self.ephemeral.cfg.warehouse.as_ref() {
                Some(w) => (w.front_line_routing, w.route_block_margin_m),
                None => (false, 0.),
            };
        let dispatch_cooldown = Duration::minutes(tick_minutes * convoy_cooldown_ticks);
        let convoy_spawn_interval =
            Duration::minutes(tick_minutes * convoy_spawn_interval_ticks);
        let air_spawn_interval =
            Duration::minutes(tick_minutes * air_spawn_interval_ticks);
        let mut convoy_budget: FxHashMap<Side, usize> = FxHashMap::default();
        let mut air_budget: FxHashMap<Side, usize> = FxHashMap::default();
        for side in Side::ALL {
            let convoys_out =
                self.ephemeral.active_convoys.values().filter(|c| c.side == side).count();
            let side_ready = self
                .ephemeral
                .last_convoy_spawn
                .get(&side)
                .map(|t| now - *t >= convoy_spawn_interval)
                .unwrap_or(true);
            convoy_budget.insert(
                side,
                if convoy_enabled && side_ready {
                    convoy_max_concurrent.saturating_sub(convoys_out)
                } else {
                    0
                },
            );
            let air_out = self
                .ephemeral
                .active_air_routes
                .values()
                .filter(|r| r.side == side)
                .count();
            let air_ready = self
                .ephemeral
                .last_air_route_spawn
                .get(&side)
                .map(|t| now - *t >= air_spawn_interval)
                .unwrap_or(true);
            air_budget.insert(
                side,
                if air_enabled && air_ready {
                    air_max_concurrent.saturating_sub(air_out)
                } else {
                    0
                },
            );
        }

        for lid in hub_ids {
            let logi = objective!(self, &lid)?;
            let hub_side = logi.owner;
            // A hub nobody owns supplies nobody: there are no Neutral
            // transports, and every pass it tried an airlift that warned "No
            // aircraft template configured for side Neutral".
            if hub_side == Side::Neutral {
                continue;
            }

            // Split destinations into instant transfer, convoy, or air route
            let mut instant_needed: SmallVec<[Needed; 64]> = SmallVec::new();
            let mut convoy_needed: SmallVec<[Needed; 64]> = SmallVec::new();
            let mut air_needed: SmallVec<[Needed; 64]> = SmallVec::new();

            // Service the most starved destinations first, so a limited number
            // of transports goes where it actually matters instead of to
            // whichever objective happened to iterate first.
            let mut candidates: SmallVec<[(&ObjectiveId, &Objective, u8, bool); 64]> =
                SmallVec::new();
            // Why each destination did or didn't get a run this tick. The
            // dispatch rules are a stack of budgets, cooldowns and route
            // checks, and without this the only observable symptom of any of
            // them firing is a base that quietly never gets resupplied.
            let mut n_dest = 0usize;
            let mut n_full = 0usize;
            let mut n_detached = 0usize;
            let mut n_inbound = 0usize;
            let mut n_cooling = 0usize;
            let mut n_cut_nolift = 0usize;
            let mut n_no_transport = 0usize;
            for oid in logi.warehouse.destination.into_iter() {
                if let Some(obj) = self.persisted.objectives.get(oid) {
                    if logi.owner != obj.owner {
                        continue;
                    }
                    n_dest += 1;
                    if obj.supply >= 100 && obj.fuel >= 100 && obj.aircraft >= 100 {
                        n_full += 1;
                        continue;
                    }
                    // LOGISTICS_DETACHED = the objective is cut off from the
                    // automatic supply chain: no convoy, no air, no instant.
                    // Players resupply it by hand (Base Supply crates, C-130
                    // airdrop).
                    if obj.logistics_detached {
                        n_detached += 1;
                        continue;
                    }
                    // Don't stack a second load on a destination that already
                    // has one inbound, and leave a cooldown between runs so a
                    // base isn't served by a fresh convoy pair every tick.
                    let inbound = self
                        .ephemeral
                        .active_convoys
                        .values()
                        .any(|c| c.destination == *oid)
                        || self
                            .ephemeral
                            .active_air_routes
                            .values()
                            .any(|r| r.destination == *oid);
                    let cooling = self
                        .ephemeral
                        .last_dispatch_to
                        .get(oid)
                        .map(|t| now - *t < dispatch_cooldown)
                        .unwrap_or(false);
                    if inbound || cooling {
                        if inbound {
                            n_inbound += 1;
                        } else {
                            n_cooling += 1;
                        }
                        debug!(
                            "[LOGI_DISPATCH] {} -> {}: skipped ({})",
                            logi.name,
                            obj.name,
                            if inbound {
                                "load already inbound"
                            } else {
                                "in dispatch cooldown"
                            }
                        );
                        continue;
                    }
                    // Can a convoy physically get there? If enemy ground
                    // sits astride the route, the road is closed and the only
                    // way in is by air.
                    // Or did the last convoy on this road get stuck for good?
                    let impassable = self
                        .ephemeral
                        .impassable_roads
                        .get(&(lid, *oid))
                        .is_some_and(|until| now < *until);
                    if impassable {
                        debug!(
                            "[LOGI_DISPATCH] {} -> {}: road impassable (last convoy stuck)",
                            logi.name, obj.name
                        );
                    }
                    let road_cut = impassable
                        || front_line_routing
                            && delivery_route_interdicted(
                                &self.persisted,
                                obj.owner,
                                logi.zone.pos(),
                                obj.zone.pos(),
                                route_margin,
                            );
                    candidates.push((
                        oid,
                        obj,
                        min(obj.supply, min(obj.fuel, obj.aircraft)),
                        road_cut,
                    ));
                }
            }
            candidates.sort_by_key(|(_, _, worst, _)| *worst);

            for (oid, obj, worst, road_cut) in candidates {
                let needed = Needed { oid, obj, demanded: 0, allocated: 0 };
                // An airlift is the priority-relief mode: it goes to the
                // destinations that are genuinely starving, and it works over
                // ground the enemy holds. Everything else goes by road. These
                // used to be mutually exclusive -- with convoys enabled the
                // air branch was unreachable, so the cargo aircraft never
                // flew at all no matter how low a base got.
                let critical = worst < air_supply_threshold;
                let air_left = air_budget.get(&hub_side).copied().unwrap_or(0);
                let convoy_left = convoy_budget.get(&hub_side).copied().unwrap_or(0);
                if air_enabled && (critical || road_cut) && air_left > 0 {
                    air_budget.insert(hub_side, air_left - 1);
                    air_needed.push(needed);
                    debug!(
                        "[LOGI_DISPATCH] {} -> {}: AIR (worst {worst}%, critical={critical}, road_cut={road_cut}, {} slot(s) left)",
                        logi.name,
                        obj.name,
                        air_left - 1
                    );
                } else if convoy_enabled && !road_cut && convoy_left > 0 {
                    convoy_budget.insert(hub_side, convoy_left - 1);
                    convoy_needed.push(needed);
                    debug!(
                        "[LOGI_DISPATCH] {} -> {}: ROAD (worst {worst}%, {} slot(s) left)",
                        logi.name,
                        obj.name,
                        convoy_left - 1
                    );
                } else if road_cut {
                    n_cut_nolift += 1;
                    info!(
                        "[LOGI_DISPATCH] {} -> {}: CUT OFF -- enemy ground astride the route and no airlift slot free (worst {worst}%, air budget {air_left})",
                        logi.name, obj.name
                    );
                } else if !convoy_enabled && !air_enabled {
                    // No transport system at all: fall back to the original
                    // instant warehouse-to-warehouse transfer.
                    instant_needed.push(needed);
                } else {
                    n_no_transport += 1;
                    info!(
                        "[LOGI_DISPATCH] {} -> {}: WAITING -- every transport slot is busy (worst {worst}%, road {convoy_left}, air {air_left})",
                        logi.name, obj.name
                    );
                }
                // Otherwise every transport slot is busy -- the supplies stay
                // at the hub and wait for the next tick, which is the point of
                // having a finite transport fleet.
            }

            // One line per hub per tick: the whole dispatch decision, greppable
            // as [LOGI_DISPATCH]. Turn on debug for the per-destination detail.
            info!(
                "[LOGI_DISPATCH] {} ({:?}): {n_dest} destination(s) -- {} sent by road, {} by air, \
                 {} instant | skipped: {n_full} full, {n_detached} detached, {n_inbound} inbound, \
                 {n_cooling} cooling, {n_cut_nolift} cut off, {n_no_transport} no transport | \
                 budget left road {} air {}",
                logi.name,
                hub_side,
                convoy_needed.len(),
                air_needed.len(),
                instant_needed.len(),
                convoy_budget.get(&hub_side).copied().unwrap_or(0),
                air_budget.get(&hub_side).copied().unwrap_or(0),
            );

            let mut needed = instant_needed;
            macro_rules! schedule_transfers {
                ($typ:expr, $from:ident, $get:ident) => {
                    for (name, inv) in &logi.warehouse.$from {
                        if releasable(inv) == 0 {
                            continue;
                        }
                        needed.sort_by(|n0, n1| {
                            let i0 = n0.obj.$get(name);
                            let i1 = n1.obj.$get(name);
                            i0.stored.cmp(&i1.stored)
                        });
                        let mut total_demanded = 0;
                        for n in &mut needed {
                            let inv = n.obj.$get(name);
                            let demanded = if inv.stored <= inv.capacity {
                                inv.capacity - inv.stored
                            } else {
                                0
                            };
                            total_demanded += demanded;
                            n.demanded = demanded;
                            n.allocated = 0;
                        }
                        let key = (lid, $typ(name.clone()));
                        let avail = releasable(inv)
                            .saturating_sub(committed.get(&key).copied().unwrap_or(0));
                        let mut have = avail;
                        let mut total_filled = 0;
                        while have > 0 && total_filled < total_demanded {
                            for n in &mut needed {
                                if have == 0 {
                                    break;
                                }
                                let allocation = max(1, have >> 3);
                                let amount = min(allocation, n.demanded - n.allocated);
                                n.allocated += amount;
                                total_filled += amount;
                                have -= amount;
                            }
                        }
                        *committed.entry(key).or_default() += avail - have;
                        for n in &needed {
                            if n.allocated > 0 {
                                transfers.push(Transfer {
                                    source: lid,
                                    target: *n.oid,
                                    amount: n.allocated,
                                    item: $typ(name.clone()),
                                })
                            }
                        }
                    }
                };
            }
            schedule_transfers!(TransferItem::Equipment, equipment, get_equipment);
            schedule_transfers!(TransferItem::Liquid, liquids, get_liquids);

            // Now handle convoy-required destinations
            if !convoy_needed.is_empty() {
                // Group transfers by destination for convoy spawning
                // We'll create separate convoys for fuel and weapons
                let mut convoy_transfers_by_dest: FxHashMap<
                    ObjectiveId,
                    (Vec<Transfer>, Vec<Transfer>),
                > = FxHashMap::default();

                let mut needed = convoy_needed;
                // Schedule fuel transfers (for convoys)
                for (name, inv) in &logi.warehouse.liquids {
                    if releasable(inv) == 0 {
                        continue;
                    }
                    needed.sort_by(|n0, n1| {
                        let i0 = n0.obj.get_liquids(name);
                        let i1 = n1.obj.get_liquids(name);
                        i0.stored.cmp(&i1.stored)
                    });
                    let mut total_demanded = 0;
                    for n in &mut needed {
                        let inv = n.obj.get_liquids(name);
                        let demanded = inv.capacity.saturating_sub(inv.stored);
                        total_demanded += demanded;
                        n.demanded = demanded;
                        n.allocated = 0;
                    }
                    let key = (lid, TransferItem::Liquid(*name));
                    let avail = releasable(inv)
                        .saturating_sub(committed.get(&key).copied().unwrap_or(0));
                    let mut have = avail;
                    let mut total_filled = 0;
                    while have > 0 && total_filled < total_demanded {
                        for n in &mut needed {
                            if have == 0 {
                                break;
                            }
                            let allocation = max(1, have >> 3);
                            let amount = min(allocation, n.demanded - n.allocated);
                            n.allocated += amount;
                            total_filled += amount;
                            have -= amount;
                        }
                    }
                    *committed.entry(key).or_default() += avail - have;
                    for n in &needed {
                        if n.allocated > 0 {
                            let tr = Transfer {
                                source: lid,
                                target: *n.oid,
                                amount: n.allocated,
                                item: TransferItem::Liquid(*name),
                            };
                            convoy_transfers_by_dest
                                .entry(*n.oid)
                                .or_default()
                                .1
                                .push(tr);
                        }
                    }
                }

                // Schedule equipment transfers (for convoys)
                for (name, inv) in &logi.warehouse.equipment {
                    if releasable(inv) == 0 {
                        continue;
                    }
                    needed.sort_by(|n0, n1| {
                        let i0 = n0.obj.get_equipment(name);
                        let i1 = n1.obj.get_equipment(name);
                        i0.stored.cmp(&i1.stored)
                    });
                    let mut total_demanded = 0;
                    for n in &mut needed {
                        let inv = n.obj.get_equipment(name);
                        let demanded = inv.capacity.saturating_sub(inv.stored);
                        total_demanded += demanded;
                        n.demanded = demanded;
                        n.allocated = 0;
                    }
                    let key = (lid, TransferItem::Equipment(name.clone()));
                    let avail = releasable(inv)
                        .saturating_sub(committed.get(&key).copied().unwrap_or(0));
                    let mut have = avail;
                    let mut total_filled = 0;
                    while have > 0 && total_filled < total_demanded {
                        for n in &mut needed {
                            if have == 0 {
                                break;
                            }
                            let allocation = max(1, have >> 3);
                            let amount = min(allocation, n.demanded - n.allocated);
                            n.allocated += amount;
                            total_filled += amount;
                            have -= amount;
                        }
                    }
                    *committed.entry(key).or_default() += avail - have;
                    for n in &needed {
                        if n.allocated > 0 {
                            let tr = Transfer {
                                source: lid,
                                target: *n.oid,
                                amount: n.allocated,
                                item: TransferItem::Equipment(name.clone()),
                            };
                            convoy_transfers_by_dest
                                .entry(*n.oid)
                                .or_default()
                                .0
                                .push(tr);
                        }
                    }
                }

                // Collect convoy spawn info (don't spawn yet to avoid borrowing conflicts)
                // One convoy per destination. A separate weapons and fuel
                // convoy to the same base were both queued before either
                // existed, so the inbound check couldn't stop the second --
                // two convoys and two slots spent on one base while others
                // waited.
                for (dest_oid, (mut equipment_transfers, fuel_transfers)) in
                    convoy_transfers_by_dest
                {
                    let cargo_type =
                        match (equipment_transfers.is_empty(), fuel_transfers.is_empty())
                        {
                            (true, true) => continue,
                            (false, true) => ConvoyCargoType::Weapons,
                            (true, false) => ConvoyCargoType::Fuel,
                            (false, false) => ConvoyCargoType::Mixed,
                        };
                    equipment_transfers.extend(fuel_transfers);
                    convoys_to_spawn.push(RouteSpawnInfo {
                        origin: lid,
                        destination: dest_oid,
                        cargo_type,
                        transfers: equipment_transfers,
                    });
                }
            }

            // Schedule air logistics routes for air-eligible destinations
            if !air_needed.is_empty() {
                let mut air_transfers_by_dest: FxHashMap<
                    ObjectiveId,
                    (Vec<Transfer>, Vec<Transfer>),
                > = FxHashMap::default();

                let mut needed = air_needed;
                for (name, inv) in &logi.warehouse.liquids {
                    if releasable(inv) == 0 {
                        continue;
                    }
                    needed.sort_by(|n0, n1| {
                        n0.obj
                            .get_liquids(name)
                            .stored
                            .cmp(&n1.obj.get_liquids(name).stored)
                    });
                    let mut total_demanded = 0;
                    for n in &mut needed {
                        let inv = n.obj.get_liquids(name);
                        let demanded = inv.capacity.saturating_sub(inv.stored);
                        total_demanded += demanded;
                        n.demanded = demanded;
                        n.allocated = 0;
                    }
                    let key = (lid, TransferItem::Liquid(*name));
                    let avail = releasable(inv)
                        .saturating_sub(committed.get(&key).copied().unwrap_or(0));
                    let mut have = avail;
                    let mut total_filled = 0;
                    while have > 0 && total_filled < total_demanded {
                        for n in &mut needed {
                            if have == 0 {
                                break;
                            }
                            let allocation = max(1, have >> 3);
                            let amount = min(allocation, n.demanded - n.allocated);
                            n.allocated += amount;
                            total_filled += amount;
                            have -= amount;
                        }
                    }
                    *committed.entry(key).or_default() += avail - have;
                    for n in &needed {
                        if n.allocated > 0 {
                            air_transfers_by_dest.entry(*n.oid).or_default().1.push(
                                Transfer {
                                    source: lid,
                                    target: *n.oid,
                                    amount: n.allocated,
                                    item: TransferItem::Liquid(*name),
                                },
                            );
                        }
                    }
                }
                for (name, inv) in &logi.warehouse.equipment {
                    if releasable(inv) == 0 {
                        continue;
                    }
                    needed.sort_by(|n0, n1| {
                        n0.obj
                            .get_equipment(name)
                            .stored
                            .cmp(&n1.obj.get_equipment(name).stored)
                    });
                    let mut total_demanded = 0;
                    for n in &mut needed {
                        let inv = n.obj.get_equipment(name);
                        let demanded = inv.capacity.saturating_sub(inv.stored);
                        total_demanded += demanded;
                        n.demanded = demanded;
                        n.allocated = 0;
                    }
                    let key = (lid, TransferItem::Equipment(name.clone()));
                    let avail = releasable(inv)
                        .saturating_sub(committed.get(&key).copied().unwrap_or(0));
                    let mut have = avail;
                    let mut total_filled = 0;
                    while have > 0 && total_filled < total_demanded {
                        for n in &mut needed {
                            if have == 0 {
                                break;
                            }
                            let allocation = max(1, have >> 3);
                            let amount = min(allocation, n.demanded - n.allocated);
                            n.allocated += amount;
                            total_filled += amount;
                            have -= amount;
                        }
                    }
                    *committed.entry(key).or_default() += avail - have;
                    for n in &needed {
                        if n.allocated > 0 {
                            air_transfers_by_dest.entry(*n.oid).or_default().0.push(
                                Transfer {
                                    source: lid,
                                    target: *n.oid,
                                    amount: n.allocated,
                                    item: TransferItem::Equipment(name.clone()),
                                },
                            );
                        }
                    }
                }

                // One airlift per destination, same reasoning as convoys.
                for (dest_oid, (mut equipment_transfers, fuel_transfers)) in
                    air_transfers_by_dest
                {
                    let cargo_type =
                        match (equipment_transfers.is_empty(), fuel_transfers.is_empty())
                        {
                            (true, true) => continue,
                            (false, true) => ConvoyCargoType::Weapons,
                            (true, false) => ConvoyCargoType::Fuel,
                            (false, false) => ConvoyCargoType::Mixed,
                        };
                    equipment_transfers.extend(fuel_transfers);
                    air_routes_to_spawn.push(RouteSpawnInfo {
                        origin: lid,
                        destination: dest_oid,
                        cargo_type,
                        transfers: equipment_transfers,
                    });
                }
            }
        }

        // Spawn the collected convoys and air routes. The stock is debited
        // only once the transport has actually spawned -- doing it the other
        // way round meant a spawn that turned into a no-op (no truck or
        // aircraft template configured for that side) silently destroyed the
        // load. On success it goes into the persisted in-flight ledger so a
        // mission restart refunds it instead of deleting it.
        // The slot budget above is spent per destination, but a destination
        // can need both a weapons and a fuel convoy -- which used to put up
        // to twice `max_concurrent_convoys` on the road. Hold the hard cap
        // here, per transport actually spawned; a load that doesn't get a
        // slot stays at the hub for the next tick.
        for route_info in convoys_to_spawn {
            let side = objective!(self, &route_info.origin)?.owner;
            if self.ephemeral.active_convoys.values().filter(|c| c.side == side).count()
                >= convoy_max_concurrent
            {
                debug!(
                    "[LOGI_DISPATCH] {:?} convoy to {} held: {side:?} is at its convoy cap",
                    route_info.cargo_type, route_info.destination
                );
                continue;
            }
            match self.spawn_supply_convoy(
                lua,
                route_info.origin,
                route_info.destination,
                route_info.cargo_type,
                route_info.transfers.clone(),
                now,
            ) {
                Ok(Some(id)) => {
                    if self.load_transport(
                        TransportKind::Convoy,
                        &id,
                        route_info.origin,
                        route_info.destination,
                        &route_info.transfers,
                        now,
                    ) {
                        self.ephemeral
                            .last_dispatch_to
                            .insert(route_info.destination, now);
                    }
                }
                Ok(None) => (),
                Err(e) => {
                    error!("Failed to spawn {:?} convoy: {:?}", route_info.cargo_type, e)
                }
            }
        }

        for route_info in air_routes_to_spawn {
            let side = objective!(self, &route_info.origin)?.owner;
            if self
                .ephemeral
                .active_air_routes
                .values()
                .filter(|r| r.side == side)
                .count()
                >= air_max_concurrent
            {
                debug!(
                    "[LOGI_DISPATCH] {:?} airlift to {} held: {side:?} is at its air route cap",
                    route_info.cargo_type, route_info.destination
                );
                continue;
            }
            match self.spawn_air_logistics_route(
                lua,
                route_info.origin,
                route_info.destination,
                route_info.cargo_type,
                route_info.transfers.clone(),
                now,
            ) {
                Ok(Some(id)) => {
                    if self.load_transport(
                        TransportKind::Air,
                        &id,
                        route_info.origin,
                        route_info.destination,
                        &route_info.transfers,
                        now,
                    ) {
                        self.ephemeral
                            .last_dispatch_to
                            .insert(route_info.destination, now);
                    }
                }
                Ok(None) => (),
                Err(e) => error!(
                    "Failed to spawn {:?} air route: {:?}",
                    route_info.cargo_type, e
                ),
            }
        }

        // Dispatch sea logistics routes: NavalBase → CarrierGroup
        if sea_enabled {
            let sea_supply_threshold = self
                .ephemeral
                .cfg
                .warehouse
                .as_ref()
                .and_then(|w| w.sea_logistics.as_ref())
                .map(|s| s.supply_threshold)
                .unwrap_or(50);
            let sea_max_concurrent = self
                .ephemeral
                .cfg
                .warehouse
                .as_ref()
                .and_then(|w| w.sea_logistics.as_ref())
                .map(|s| s.max_concurrent_routes as usize)
                .unwrap_or(4);
            let sea_spawn_interval_ticks = self
                .ephemeral
                .cfg
                .warehouse
                .as_ref()
                .and_then(|w| w.sea_logistics.as_ref())
                .map(|s| s.spawn_interval_ticks)
                .unwrap_or(3);
            let tick_minutes =
                self.ephemeral.cfg.warehouse.as_ref().map(|w| w.tick).unwrap_or(10);

            // Collect naval base → carrier group candidate pairs
            // First pass: collect (nb_id, side, candidate_dest_ids) without nested borrow
            let naval_hubs: Vec<(ObjectiveId, Side, Vec<ObjectiveId>)> = self
                .persisted
                .objectives
                .into_iter()
                .filter_map(|(nb_id, nb_obj)| {
                    if !matches!(nb_obj.kind, ObjectiveKind::NavalBase) {
                        return None;
                    }
                    let side = nb_obj.owner;
                    if side == Side::Neutral {
                        return None;
                    }
                    let dest_ids: Vec<ObjectiveId> =
                        nb_obj.warehouse.destination.into_iter().copied().collect();
                    Some((*nb_id, side, dest_ids))
                })
                .collect();

            // Second pass: filter destinations to carrier groups below threshold
            let mut naval_pairs: Vec<(ObjectiveId, ObjectiveId, Side)> = Vec::new();
            // Sea lanes (naval convoys to coastal objectives) whose ends are
            // both still in one side's hands, by (naval base, destination).
            let lane_paths = self.live_sea_lanes();
            for (nb_id, side, dest_ids) in &naval_hubs {
                for dest_id in dest_ids {
                    let dest = match self.persisted.objectives.get(dest_id) {
                        Some(o) => o,
                        None => continue,
                    };
                    if !matches!(dest.kind, ObjectiveKind::CarrierGroup { .. }) {
                        continue;
                    }
                    if dest.owner != *side {
                        continue;
                    }
                    if dest.supply >= sea_supply_threshold
                        && dest.fuel >= sea_supply_threshold
                    {
                        continue;
                    }
                    naval_pairs.push((*nb_id, *dest_id, *side));
                }
            }
            for (nb_id, dest_id) in lane_paths.keys() {
                let (Some(nb), Some(dest)) = (
                    self.persisted.objectives.get(nb_id),
                    self.persisted.objectives.get(dest_id),
                ) else {
                    continue;
                };
                if dest.supply >= sea_supply_threshold
                    && dest.fuel >= sea_supply_threshold
                {
                    continue;
                }
                naval_pairs.push((*nb_id, *dest_id, nb.owner));
            }

            let mut sea_routes_to_spawn: Vec<RouteSpawnInfo> = Vec::new();
            // Routes planned this pass, per side. The active count and the
            // last-spawn time below don't change until the spawns at the end,
            // so checking them alone let every carrier pair through at once.
            let mut sea_planned: FxHashMap<Side, usize> = FxHashMap::default();
            for (nb_id, dest_id, side) in naval_pairs {
                let sea_active_count = self
                    .ephemeral
                    .active_sea_routes
                    .values()
                    .filter(|r| r.side == side)
                    .count();
                let planned = sea_planned.get(&side).copied().unwrap_or(0);
                let sea_last_spawn =
                    self.ephemeral.last_sea_route_spawn.get(&side).copied();
                let sea_spawn_interval = Duration::minutes(
                    tick_minutes as i64 * sea_spawn_interval_ticks as i64,
                );
                // One dispatch (a weapons + fuel pair) per side per interval,
                // as the interval intends, and never past the route cap.
                let can_spawn = planned == 0
                    && sea_active_count < sea_max_concurrent
                    && sea_last_spawn
                        .map(|t| now - t >= sea_spawn_interval)
                        .unwrap_or(true);
                if !can_spawn {
                    continue;
                }

                // Already have an active route for this pair?
                let already_active = self
                    .ephemeral
                    .active_sea_routes
                    .values()
                    .any(|r| r.origin == nb_id && r.destination == dest_id);
                if already_active {
                    continue;
                }

                let nb_obj = match self.persisted.objectives.get(&nb_id) {
                    Some(o) => o,
                    None => continue,
                };
                let dest_obj = match self.persisted.objectives.get(&dest_id) {
                    Some(o) => o,
                    None => continue,
                };

                // Build transfers
                let mut fuel_transfers: Vec<Transfer> = Vec::new();
                let mut equip_transfers: Vec<Transfer> = Vec::new();
                for (name, inv) in &nb_obj.warehouse.liquids {
                    let dest_inv = dest_obj.get_liquids(name);
                    let key = (nb_id, TransferItem::Liquid(*name));
                    let have = inv
                        .stored
                        .saturating_sub(committed.get(&key).copied().unwrap_or(0));
                    if have > 0 && dest_inv.stored < dest_inv.capacity {
                        let amount = min(have, dest_inv.capacity - dest_inv.stored);
                        *committed.entry(key).or_default() += amount;
                        fuel_transfers.push(Transfer {
                            source: nb_id,
                            target: dest_id,
                            amount,
                            item: TransferItem::Liquid(*name),
                        });
                    }
                }
                for (name, inv) in &nb_obj.warehouse.equipment {
                    let dest_inv = dest_obj.get_equipment(name);
                    let key = (nb_id, TransferItem::Equipment(name.clone()));
                    let have = inv
                        .stored
                        .saturating_sub(committed.get(&key).copied().unwrap_or(0));
                    if have > 0 && dest_inv.stored < dest_inv.capacity {
                        let amount = min(have, dest_inv.capacity - dest_inv.stored);
                        *committed.entry(key).or_default() += amount;
                        equip_transfers.push(Transfer {
                            source: nb_id,
                            target: dest_id,
                            amount,
                            item: TransferItem::Equipment(name.clone()),
                        });
                    }
                }

                let n_routes = usize::from(!equip_transfers.is_empty())
                    + usize::from(!fuel_transfers.is_empty());
                *sea_planned.entry(side).or_default() += n_routes;
                if !equip_transfers.is_empty() {
                    sea_routes_to_spawn.push(RouteSpawnInfo {
                        origin: nb_id,
                        destination: dest_id,
                        cargo_type: ConvoyCargoType::Weapons,
                        transfers: equip_transfers,
                    });
                }
                if !fuel_transfers.is_empty() {
                    sea_routes_to_spawn.push(RouteSpawnInfo {
                        origin: nb_id,
                        destination: dest_id,
                        cargo_type: ConvoyCargoType::Fuel,
                        transfers: fuel_transfers,
                    });
                }
            }

            for route_info in sea_routes_to_spawn {
                match self.spawn_sea_logistics_route(
                    lua,
                    route_info.origin,
                    route_info.destination,
                    route_info.cargo_type,
                    route_info.transfers.clone(),
                    lane_paths
                        .get(&(route_info.origin, route_info.destination))
                        .map(|p| p.as_slice()),
                    now,
                ) {
                    Ok(Some(id)) => {
                        if self.load_transport(
                            TransportKind::Sea,
                            &id,
                            route_info.origin,
                            route_info.destination,
                            &route_info.transfers,
                            now,
                        ) {
                            self.ephemeral
                                .last_dispatch_to
                                .insert(route_info.destination, now);
                        }
                    }
                    Ok(None) => (),
                    Err(e) => {
                        error!(
                            "Failed to spawn {:?} sea route: {:?}",
                            route_info.cargo_type, e
                        )
                    }
                }
            }
        }

        Ok(transfers)
    }

    pub fn run_factory_production(&mut self, now: DateTime<Utc>) -> Result<()> {
        let interval = match &self.ephemeral.cfg.factory {
            Some(c) => Duration::seconds(c.production_interval as i64),
            None => return Ok(()),
        };
        let materiel_enabled = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .and_then(|w| w.materiel.as_ref())
            .map(|m| m.enabled)
            .unwrap_or(false);
        // Which factories produced this cycle, and how much. Their output is
        // then trucked to the nearest friendly hub -- a factory used to pile
        // stock into its own warehouse where nothing could ever collect it,
        // so building or bombing one changed nothing at all.
        let mut produced: SmallVec<[(ObjectiveId, Side, u32); 8]> = smallvec![];
        // what story events (`Cfg::story`) have done to each side's output
        let story = [Side::Blue, Side::Red].map(|s| (s, self.story_production(s)));
        for (oid, obj) in self.persisted.objectives.iter_mut_cow() {
            let ObjectiveKind::Factory { production_rate, last_production_ts } =
                &mut obj.kind
            else {
                continue;
            };
            // Only produce if operational: health > 0, logi > 0, not neutral
            if obj.health == 0 || obj.logi == 0 || obj.owner == Side::Neutral {
                continue;
            }
            let should_produce =
                last_production_ts.map(|ts| now - ts >= interval).unwrap_or(true);
            if !should_produce {
                continue;
            }
            // A damaged factory runs at reduced output rather than either
            // full rate or nothing.
            let mult = story
                .iter()
                .find(|(s, _)| *s == obj.owner)
                .map(|(_, p)| p.equipment)
                .unwrap_or(1.);
            let qty = ((*production_rate as f64) * (obj.logi as f64 / 100.) * mult)
                .round() as u32;
            *last_production_ts = Some(now);
            if qty == 0 {
                continue;
            }
            let inv = obj
                .warehouse
                .equipment
                .get_or_default_cow(dcso3::String::from(MATERIEL_ITEM));
            if inv.capacity == 0 {
                inv.capacity = qty.saturating_mul(4);
            }
            *inv += qty;
            produced.push((*oid, obj.owner, qty));
        }
        if produced.is_empty() {
            return Ok(());
        }
        self.ephemeral.dirty();
        if !materiel_enabled {
            // Without the materiel commodity there is nowhere for factory
            // output to usefully go, so leave it in the factory (the old
            // behaviour) rather than shipping a commodity nothing spends.
            return Ok(());
        }
        for (fid, side, qty) in produced {
            let Some(hub) = self.nearest_hub_for(fid, side) else {
                continue;
            };
            // Only the materiel it just made moves -- a factory is also a
            // normal objective with a full warehouse, and shipping all of it
            // would strip the factory bare every cycle.
            let headroom = self
                .persisted
                .objectives
                .get(&hub)
                .and_then(|h| h.warehouse.equipment.get(MATERIEL_ITEM))
                .map(|inv| inv.capacity.saturating_sub(inv.stored))
                .unwrap_or(0);
            let amount = min(qty, headroom);
            if amount == 0 {
                continue;
            }
            let tr = Transfer {
                source: fid,
                target: hub,
                amount,
                item: TransferItem::Equipment(dcso3::String::from(MATERIEL_ITEM)),
            };
            let (fname, hname) = (
                self.persisted
                    .objectives
                    .get(&fid)
                    .map(|o| o.name.clone())
                    .unwrap_or_default(),
                self.persisted
                    .objectives
                    .get(&hub)
                    .map(|o| o.name.clone())
                    .unwrap_or_default(),
            );
            if let Err(e) = self.execute_transfer(&tr) {
                error!("[MATERIEL] moving factory output {fname} -> {hname}: {e:?}");
            } else {
                info!(
                    "[MATERIEL] factory {fname} produced {qty}, shipped {amount} to {hname} \
                     (hub headroom was {headroom})"
                );
            }
        }
        self.ephemeral.dirty();
        Ok(())
    }

    /// Nearest same-side logistics hub to `oid`, used to route factory output
    /// into the supply network.
    fn nearest_hub_for(&self, oid: ObjectiveId, side: Side) -> Option<ObjectiveId> {
        let pos = self.persisted.objectives.get(&oid)?.zone.pos();
        let mut best: Option<(ObjectiveId, f64)> = None;
        for hid in &self.persisted.logistics_hubs {
            let Some(hub) = self.persisted.objectives.get(hid) else {
                continue;
            };
            if hub.owner != side {
                continue;
            }
            let d = na::distance_squared(&pos.into(), &hub.zone.pos().into());
            if best.is_none_or(|(_, bd)| d < bd) {
                best = Some((*hid, d));
            }
        }
        best.map(|(id, _)| id)
    }

    /// Level stock across a side's hubs. It is an instant move, so it only
    /// runs between hubs that could plausibly reach each other: not across an
    /// interdicted route, not out of or into a hub that has been flattened
    /// (logi 0), and never draining a donor below its reserve. It used to do
    /// all three, teleporting stock straight through the front every tick.
    fn balance_logistics_hubs(&mut self) -> Result<()> {
        struct Needed<'a> {
            oid: &'a ObjectiveId,
            obj: &'a Objective,
            had: u32,
            have: u32,
            floor: u32,
        }
        let (reserve_frac, front_line_routing, route_margin) =
            match self.ephemeral.cfg.warehouse.as_ref() {
                Some(w) => (
                    w.hub_reserve_percent.min(100) as f32 / 100.,
                    w.front_line_routing,
                    w.route_block_margin_m,
                ),
                None => (0., false, 0.),
            };
        for side in Side::ALL {
            let mut transfers: Vec<Transfer> = vec![];
            macro_rules! schedule_transfers {
                ($typ:expr, $from:ident, $get:ident) => {{
                    let mut needed: SmallVec<[Needed; 16]> = self
                        .persisted
                        .logistics_hubs
                        .into_iter()
                        .filter_map(|lid| {
                            let obj = &self.persisted.objectives[lid];
                            if obj.owner != side || obj.logi == 0 {
                                None
                            } else {
                                Some(Needed { oid: lid, obj, had: 0, have: 0, floor: 0 })
                            }
                        })
                        .collect();
                    if needed.len() < 2 {
                        continue;
                    }
                    let items = needed[0].obj.warehouse.$from.clone();
                    for (name, _) in &items {
                        let mean = {
                            let sum: u32 = needed
                                .iter_mut()
                                .map(|n| {
                                    let inv = n.obj.$get(name);
                                    n.have = inv.stored;
                                    n.had = n.have;
                                    n.floor = (inv.capacity as f32 * reserve_frac) as u32;
                                    n.had
                                })
                                .fold(0u32, u32::saturating_add);
                            sum / needed.len() as u32
                        };
                        if mean >> 2 == 0 {
                            continue;
                        }
                        needed.sort_by(|n0, n1| n0.had.cmp(&n1.had));
                        for i in 0..needed.len() {
                            if needed[i].have.saturating_add(1) >= mean {
                                break;
                            }
                            // richest donor first, skipping any that are
                            // down to their floor or cut off from this hub
                            for take in (i + 1..needed.len()).rev() {
                                if needed[i].have.saturating_add(1) >= mean {
                                    break;
                                }
                                let floor = max(mean, needed[take].floor);
                                if needed[take].have <= floor {
                                    continue;
                                }
                                if front_line_routing
                                    && route_interdicted(
                                        &self.persisted,
                                        side,
                                        needed[take].obj.zone.pos(),
                                        needed[i].obj.zone.pos(),
                                        route_margin,
                                    )
                                {
                                    continue;
                                }
                                let need = mean - needed[i].have;
                                let available = needed[take].have - floor;
                                let xfer = min(need, available);
                                needed[i].have += xfer;
                                needed[take].have -= xfer;
                                transfers.push(Transfer {
                                    source: *needed[take].oid,
                                    target: *needed[i].oid,
                                    amount: xfer,
                                    item: $typ(name.clone()),
                                });
                            }
                        }
                    }
                }};
            }
            schedule_transfers!(TransferItem::Equipment, equipment, get_equipment);
            schedule_transfers!(TransferItem::Liquid, liquids, get_liquids);
            for tr in transfers.drain(..) {
                self.execute_transfer(&tr)
                    .with_context(|| format_compact!("executing transfer {:?}", tr))?;
            }
            self.ephemeral.dirty();
        }
        self.update_supply_status()?;
        Ok(())
    }

    /// Recompute every objective's readiness numbers.
    ///
    /// Each item is weighted by how much of it the side produces, which is a
    /// decent proxy for how fast it gets burned through. The old unweighted
    /// mean gave a rare store the same say as a chaff cartridge, so a base
    /// that was out of the only missile anyone actually flies with still read
    /// as comfortably supplied -- and that number is what drives convoy
    /// dispatch and the commander's target selection. Airframes are scored
    /// separately from munitions for the same reason: blended together, an
    /// empty ramp disappeared into a full magazine.
    pub(super) fn update_supply_status(&mut self) -> Result<()> {
        // Materiel has no production-map entry of its own, and it is the
        // commodity repairs and deployments are actually paid for in, so give
        // it a standing weight rather than letting it drop out of the average.
        const MATERIEL_WEIGHT: f64 = 1000.;
        for (_, obj) in self.persisted.objectives.iter_mut_cow() {
            let current_supply = obj.supply;
            let current_fuel = obj.fuel;
            let production = self.ephemeral.production_by_side.get(&obj.owner);
            let mut mun_sum = 0.;
            let mut mun_weight = 0.;
            let mut air_sum = 0.;
            let mut air_weight = 0.;
            for (name, inv) in &obj.warehouse.equipment {
                let Some(pct) = inv.percent() else { continue };
                let weight = if name.as_str() == MATERIEL_ITEM {
                    MATERIEL_WEIGHT
                } else {
                    production
                        .and_then(|p| p.equipment.get(name))
                        .map(|e| e.production as f64)
                        .unwrap_or(0.)
                };
                if weight <= 0. {
                    continue;
                }
                if is_airframe_item(name.as_str()) {
                    air_sum += weight * pct as f64;
                    air_weight += weight;
                } else {
                    mun_sum += weight * pct as f64;
                    mun_weight += weight;
                }
            }
            // Fuel is the scarcest liquid the side produces, not the average:
            // only jet fuel drains (aircraft burn it), so averaged with three
            // full liquids an airfield with none left still read ~70% -- green
            // on the F10 map, and below no alert, airlift or HQ resupply
            // threshold, so nothing ever relieved it.
            let mut fuel_min: Option<u8> = None;
            for (name, inv) in &obj.warehouse.liquids {
                let Some(pct) = inv.percent() else { continue };
                let weight = production
                    .and_then(|p| p.liquids.get(name))
                    .map(|q| *q as f64)
                    .unwrap_or(1.);
                if weight <= 0. {
                    continue;
                }
                fuel_min = Some(fuel_min.map_or(pct, |m| m.min(pct)));
            }
            let mean = |sum: f64, weight: f64| -> u8 {
                if weight <= 0. {
                    0
                } else {
                    (sum / weight).round().clamp(0., 100.) as u8
                }
            };
            obj.supply = mean(mun_sum, mun_weight);
            obj.fuel = fuel_min.unwrap_or(0).min(100);
            // A base with no airframe entries at all (a FOB, a logistics hub)
            // isn't short of aircraft -- it just doesn't operate any.
            obj.aircraft = if air_weight <= 0. { 100 } else { mean(air_sum, air_weight) };
            if current_supply != obj.supply || current_fuel != obj.fuel {
                self.ephemeral.stat(Stat::ObjectiveSupply {
                    id: obj.id,
                    supply: obj.supply,
                    fuel: obj.fuel,
                });
            }
        }
        self.ephemeral.dirty();
        Ok(())
    }

    /// The DCS airbase behind an objective's logistics, re-resolving a stale
    /// handle. `airbase_by_oid` holds the handle captured when the objective
    /// was registered, and it dies with the object it names -- a FARP pad
    /// static destroyed and put back, a carrier that went down -- after which
    /// every warehouse sync on that objective failed forever ("16912897 is an
    /// invalid airbase", Oct 3: four C-130 fuel crates retried it every tick,
    /// 4000 errors in three hours). Look the airbase up again by name -- the
    /// FARP's pad, else the objective's own name -- and keep the new handle.
    /// An objective that never had an airbase still has none.
    fn live_airbase(&mut self, lua: MizLua, oid: ObjectiveId) -> Result<Airbase> {
        let obj = objective!(self, oid)?;
        let stored = self
            .ephemeral
            .airbase_by_oid
            .get(&oid)
            .cloned()
            .ok_or_else(|| anyhow!("no logistics for objective {}", obj.name))?;
        if let Ok(ab) = Airbase::get_instance(lua, &stored)
            && ab.is_exist().unwrap_or(false)
        {
            return Ok(ab);
        }
        let name: String = match &obj.kind {
            ObjectiveKind::Farp { pad_template, mobile: true, .. } => {
                pad_template.clone()
            }
            ObjectiveKind::Farp { .. } => {
                crate::spawnctx::farp_pad_name(&obj.name, obj.id.inner()).into()
            }
            _ => obj.name.clone(),
        };
        let obj_name = obj.name.clone();
        let ab = match Airbase::get_by_name(lua, name.clone())
            .ok()
            .filter(|ab| ab.is_exist().unwrap_or(false))
        {
            Some(ab) => ab,
            None => {
                // A sunk carrier, most often. Say so once; the warehouse syncs
                // then leave it alone for a while (see `airbase_gone`) instead
                // of failing on every logistics pass.
                if self.ephemeral.airbase_gone.insert(oid, self.ephemeral.now()).is_none()
                {
                    warn!(
                        "{obj_name}: its airbase ({name}) no longer exists in DCS,                          warehouse sync paused until it is back"
                    );
                }
                bail!("the airbase behind {obj_name} ({name}) no longer exists in DCS")
            }
        };
        let id = ab.object_id().context("getting airbase object id")?;
        info!("{obj_name}: its airbase handle went stale, re-resolved {name}");
        self.ephemeral.airbase_by_oid.insert(oid, id);
        if self.ephemeral.airbase_gone.remove(&oid).is_some() {
            info!("{obj_name}: its airbase is back, warehouse sync resumed");
        }
        Ok(ab)
    }

    pub fn sync_warehouse_to_objective(
        &mut self,
        lua: MizLua,
        oid: ObjectiveId,
    ) -> Result<(&mut Objective, warehouse::Warehouse)> {
        let warehouse = self
            .live_airbase(lua, oid)
            .context("getting airbase")?
            .get_warehouse()
            .context("getting warehouse")?;
        let obj = objective_mut!(self, oid)?;
        reconcile_warehouse(obj, &warehouse, false)
            .context("syncing warehouse to objective")?;
        Ok((obj, warehouse))
    }

    /// `oid`'s DCS warehouse, synced into the model, or `None` for an
    /// objective that has no DCS airbase at all -- a naval base, most hubs, a
    /// factory -- whose stock lives in the model alone. The logistics tick
    /// already leaves those out of its warehouse sync (`warehouse_objectives`),
    /// but supply crates and the F10 transfer insisted on a live airbase, so
    /// nothing a player brought to or from a naval base ever arrived.
    pub(super) fn sync_warehouse_if_any(
        &mut self,
        lua: MizLua,
        oid: ObjectiveId,
    ) -> Result<Option<warehouse::Warehouse>> {
        objective!(self, oid)?;
        if !self.ephemeral.airbase_by_oid.contains_key(&oid) {
            return Ok(None);
        }
        self.sync_warehouse_to_objective(lua, oid).map(|(_, w)| Some(w))
    }

    /// Push `oid`'s model to the warehouse `sync_warehouse_if_any` returned
    /// for it, if it has one.
    pub(super) fn push_warehouse_if_any(
        &mut self,
        oid: ObjectiveId,
        wh: Option<&warehouse::Warehouse>,
    ) -> Result<()> {
        if let Some(wh) = wh {
            let obj = objective_mut!(self, oid)?;
            sync_obj_to_warehouse(obj, wh)?;
            mark_pushed(obj);
        }
        Ok(())
    }

    pub fn sync_objective_to_warehouse(
        &mut self,
        lua: MizLua,
        oid: ObjectiveId,
    ) -> Result<(&mut Objective, warehouse::Warehouse)> {
        let warehouse = self
            .live_airbase(lua, oid)
            .context("getting airbase")?
            .get_warehouse()
            .context("getting warehouse")?;
        let obj = objective_mut!(self, oid)?;
        reconcile_warehouse(obj, &warehouse, true)
            .context("syncing objective to warehouse")?;
        Ok((obj, warehouse))
    }

    /// Move `carries` from `from` to `to`. Returns how many item types moved;
    /// 0 means the source had none of that load to spare or the destination
    /// was already full of it.
    pub fn transfer_supplies(
        &mut self,
        lua: MizLua,
        from: ObjectiveId,
        to: ObjectiveId,
        carries: &Carries,
    ) -> Result<usize> {
        if from == to {
            bail!("you can't transfer supplies to the same objective")
        }
        let transfer_size_percent = match self.ephemeral.cfg.warehouse.as_ref() {
            Some(whcfg) => carries.size.unwrap_or(whcfg.supply_transfer_size),
            None => return Ok(0),
        };
        let size = transfer_size_percent as f32 / 100.;
        let ws3 = self.ephemeral.missile_ws3.clone();
        let side = objective!(self, from)?.owner;
        if side != objective!(self, to)?.owner {
            bail!("can't transfer supply from an enemy objective")
        }
        let mut transfers: SmallVec<[Transfer; 128]> = smallvec![];
        let from_wh =
            self.sync_warehouse_if_any(lua, from).context("syncing from objective")?;
        let to_wh =
            self.sync_warehouse_if_any(lua, to).context("syncing to objective")?;
        let from_obj = objective!(self, from)?;
        let to_obj = objective!(self, to)?;

        debug!(
            "[SUPPLY_TRANSFER] Starting transfer from {:?} to {:?}, size: {}%",
            from, to, transfer_size_percent
        );

        // Transfer all equipment EXCEPT airframes
        // Airframes don't have prefixes like "weapons.", "vehicles." - they're just aircraft type names
        let exempt_airframes = self
            .ephemeral
            .cfg
            .warehouse
            .as_ref()
            .map(|wh| &wh.exempt_airframes)
            .cloned()
            .unwrap_or_default();

        for (name, inv) in &from_obj.warehouse.equipment {
            // Skip airframes - they should never be transferred via supply crates.
            // Airframes don't have prefixes like "weapons." or "vehicles." --
            // they're just aircraft type names, which is also true of the
            // synthetic materiel item, so use the shared predicate rather than
            // repeating the prefix test and accidentally excluding materiel
            // from the one mechanic players have for moving it by hand.
            let is_airframe = is_airframe_item(name.as_str());

            if is_airframe || exempt_airframes.contains(name.as_str()) {
                debug!(
                    "[SUPPLY_TRANSFER] Skipping airframe: {} (stored: {})",
                    name, inv.stored
                );
                continue;
            }
            // Not part of this crate's load.
            if !carries.item(&ws3, name.as_str()) {
                continue;
            }

            // Transfer everything else (weapons, vehicles, deployables, etc.)
            if inv.stored > 0 {
                // Calculate how much the destination can accept
                let needed = match to_obj.warehouse.equipment.get(name) {
                    // If destination doesn't have this equipment type, use source capacity as template
                    None => {
                        let amount = max(1, (inv.stored as f32 * size) as u32);
                        debug!(
                            "[SUPPLY_TRANSFER] Transferring equipment (new): {} amount: {} (from stored: {}, dest has no capacity - will initialize)",
                            name, amount, inv.stored
                        );
                        transfers.push(Transfer {
                            amount,
                            source: from,
                            target: to,
                            item: TransferItem::Equipment(name.clone()),
                        });
                        continue;
                    }
                    Some(dest_inv) => {
                        // If destination has 0 capacity, initialize it from source
                        if dest_inv.capacity == 0 {
                            let amount = max(1, (inv.stored as f32 * size) as u32);
                            debug!(
                                "[SUPPLY_TRANSFER] Transferring equipment (init capacity): {} amount: {} (from stored: {}, dest capacity=0 - will initialize from source capacity={})",
                                name, amount, inv.stored, inv.capacity
                            );
                            transfers.push(Transfer {
                                amount,
                                source: from,
                                target: to,
                                item: TransferItem::Equipment(name.clone()),
                            });
                            continue;
                        }
                        // Normal case: destination has capacity
                        dest_inv.capacity.saturating_sub(dest_inv.stored)
                    }
                };
                let amount = min(needed, max(1, (inv.stored as f32 * size) as u32));
                if amount > 0 {
                    debug!(
                        "[SUPPLY_TRANSFER] Transferring equipment: {} amount: {} (from stored: {}, dest needed: {})",
                        name, amount, inv.stored, needed
                    );
                    transfers.push(Transfer {
                        amount,
                        source: from,
                        target: to,
                        item: TransferItem::Equipment(name.clone()),
                    });
                } else {
                    debug!(
                        "[SUPPLY_TRANSFER] Skipping {}: destination full or no need (from stored: {}, dest needed: {})",
                        name, inv.stored, needed
                    );
                }
            }
        }

        // Liquids, if the crate carries fuel
        let liquids =
            if carries.fuel() { Some(&from_obj.warehouse.liquids) } else { None };
        for (name, inv) in liquids.into_iter().flatten() {
            if inv.stored > 0 {
                let needed = match to_obj.warehouse.liquids.get(name) {
                    // If destination doesn't have this liquid type, transfer based on source inventory
                    None => inv.stored,
                    Some(dest_inv) => dest_inv.capacity.saturating_sub(dest_inv.stored),
                };
                let amount = min(needed, max(1, (inv.stored as f32 * size) as u32));
                if amount > 0 {
                    debug!(
                        "[SUPPLY_TRANSFER] Transferring liquid: {:?} amount: {} (from stored: {}, dest needed: {})",
                        name, amount, inv.stored, needed
                    );
                    transfers.push(Transfer {
                        amount,
                        source: from,
                        target: to,
                        item: TransferItem::Liquid(*name),
                    });
                }
            }
        }

        debug!("[SUPPLY_TRANSFER] Total transfers queued: {}", transfers.len());
        let moved = transfers.len();
        for tr in transfers {
            self.execute_transfer(&tr)?;
        }
        self.push_warehouse_if_any(from, from_wh.as_ref())?;
        self.push_warehouse_if_any(to, to_wh.as_ref())?;
        self.update_supply_status().context("updating supply status")?;
        self.ephemeral.dirty();
        Ok(moved)
    }

    /// Halt a factory's production for `pause` (a strike on it). Returns
    /// false if `oid` is not a factory.
    pub fn pause_factory(&mut self, oid: &ObjectiveId, pause: Duration) -> Result<bool> {
        let obj = objective_mut!(self, oid)?;
        let ObjectiveKind::Factory { last_production_ts, .. } = &mut obj.kind else {
            return Ok(false);
        };
        // Production runs when `now - last >= interval`, so a timestamp in
        // the future holds it off for `pause` on top of the normal cycle.
        *last_production_ts = Some(self.ephemeral.now() + pause);
        self.ephemeral.dirty();
        Ok(true)
    }

    pub fn admin_reduce_inventory(
        &mut self,
        lua: MizLua,
        oid: ObjectiveId,
        amount: u8,
    ) -> Result<()> {
        if amount > 100 {
            bail!("enter a percentage")
        }
        let percent = amount as f32 / 100.;
        let production =
            match self.ephemeral.production_by_side.get(&objective!(self, oid)?.owner) {
                Some(p) => Arc::clone(p),
                None => return Ok(()),
            };
        let (obj, warehouse) = self
            .sync_warehouse_to_objective(lua, oid)
            .with_context(|| format_compact!("syncing warehouses to {oid}"))?;
        for name in production.equipment.keys() {
            if let Some(inv) = obj.warehouse.equipment.get_mut_cow(name) {
                inv.reduce(percent);
            }
        }
        for liq in production.liquids.keys() {
            if let Some(inv) = obj.warehouse.liquids.get_mut_cow(liq) {
                inv.reduce(percent);
            }
        }
        sync_obj_to_warehouse(obj, &warehouse).context("syncing from warehouse")?;
        mark_pushed(obj);
        self.update_supply_status().context("updating supply status")?;
        self.ephemeral.dirty();
        Ok(())
    }

    /// Dump the whole logistics picture to the log on demand, so a problem
    /// can be diagnosed without waiting up to a full tick for the periodic
    /// lines to come round -- and without needing every one of them turned up
    /// to debug. Reachable from chat as `-logistics`.
    pub fn admin_log_logistics(&self) -> Result<()> {
        use std::fmt::Write;
        let whcfg = match self.ephemeral.cfg.warehouse.as_ref() {
            Some(w) => w,
            None => {
                warn!(
                    "[LOGI_REPORT] no warehouse config -- the logistics system is off entirely"
                );
                return Ok(());
            }
        };
        let mut msg = CompactString::new("logistics report\n");
        let _ = writeln!(
            msg,
            "tick {} min, delivery every {} tick(s), hub reserve {}%, front-line routing {}",
            whcfg.tick,
            whcfg.ticks_per_delivery,
            whcfg.hub_reserve_percent,
            whcfg.front_line_routing
        );
        let materiel = whcfg.materiel.as_ref().filter(|m| m.enabled);
        match materiel {
            Some(m) => {
                let _ = writeln!(
                    msg,
                    "materiel: {} per delivery, repair {} / deploy {} per use",
                    m.hub_production, m.repair_cost, m.deploy_cost
                );
            }
            None => {
                let _ = writeln!(
                    msg,
                    "materiel: disabled (repair/deploy use the legacy % draw)"
                );
            }
        }
        for side in Side::ALL {
            if side == Side::Neutral {
                continue;
            }
            let baseline = self.persisted.production_baseline.get(&side).copied();
            let _ = writeln!(
                msg,
                "-- {side:?}: convoys {}, air routes {}, sea routes {}, production baseline {}",
                self.ephemeral.active_convoys.values().filter(|c| c.side == side).count(),
                self.ephemeral
                    .active_air_routes
                    .values()
                    .filter(|r| r.side == side)
                    .count(),
                self.ephemeral
                    .active_sea_routes
                    .values()
                    .filter(|r| r.side == side)
                    .count(),
                baseline
                    .map(|b| format_compact!("{b:.1}"))
                    .unwrap_or_else(|| "unset".into()),
            );
        }
        for (oid, obj) in &self.persisted.objectives {
            if !self.persisted.logistics_hubs.contains(oid)
                && !matches!(
                    obj.kind,
                    ObjectiveKind::NavalBase | ObjectiveKind::Factory { .. }
                )
            {
                continue;
            }
            let mat = obj
                .warehouse
                .equipment
                .get(MATERIEL_ITEM)
                .map(|i| format_compact!("{}/{}", i.stored, i.capacity))
                .unwrap_or_else(|| "none".into());
            let _ = writeln!(
                msg,
                "hub {} ({:?}, {:?}): logi {}%, materiel {mat}, feeds {} destination(s)",
                obj.name,
                obj.owner,
                obj.kind,
                obj.logi,
                obj.warehouse.destination.into_iter().count()
            );
        }
        if self.persisted.pending_cargo.len() == 0 {
            let _ = writeln!(msg, "no cargo in flight");
        } else {
            for (id, p) in &self.persisted.pending_cargo {
                let units: u32 = p.transfers.iter().map(|t| t.amount).sum();
                let _ = writeln!(
                    msg,
                    "in flight {id}: {} -> {}, {units} unit(s), {} min out",
                    self.persisted
                        .objectives
                        .get(&p.origin)
                        .map(|o| o.name.as_str())
                        .unwrap_or("?"),
                    self.persisted
                        .objectives
                        .get(&p.destination)
                        .map(|o| o.name.as_str())
                        .unwrap_or("?"),
                    (self.ephemeral.now() - p.departed).num_minutes()
                );
            }
        }
        // Bases that are actually in trouble, which is what anyone running
        // this command is looking for.
        for (_, obj) in &self.persisted.objectives {
            if obj.owner == Side::Neutral || obj.kind.is_special_sam_site() {
                continue;
            }
            let worst = min(obj.supply, min(obj.fuel, obj.aircraft));
            if worst >= 50 {
                continue;
            }
            let _ = writeln!(
                msg,
                "LOW {}: munitions {}%, fuel {}%, aircraft {}%, supplier {}{}",
                obj.name,
                obj.supply,
                obj.fuel,
                obj.aircraft,
                obj.warehouse
                    .supplier
                    .and_then(|id| self.persisted.objectives.get(&id))
                    .map(|o| o.name.as_str())
                    .unwrap_or("NONE"),
                if obj.logistics_detached { " [DETACHED]" } else { "" }
            );
        }
        warn!("[LOGI_REPORT] {msg}");
        Ok(())
    }

    pub fn admin_log_inventory(
        &mut self,
        lua: MizLua,
        kind: WarehouseKind,
        oid: ObjectiveId,
    ) -> Result<()> {
        use std::fmt::Write;
        match kind {
            WarehouseKind::Dcs => {
                let abid = self
                    .ephemeral
                    .airbase_by_oid
                    .get(&oid)
                    .ok_or_else(|| anyhow!("no airbase for {oid}"))?;
                let wh = Airbase::get_instance(lua, abid)
                    .context("getting airbase")?
                    .get_warehouse()
                    .context("getting warehouse")?;
                let map = warehouse::Warehouse::get_resource_map(lua)
                    .context("getting resource map")?;
                let mut msg = CompactString::new("");
                map.for_each(|name, _| {
                    let qty = wh.get_item_count(name.clone()).with_context(|| {
                        format_compact!("getting {name} count from warehouse")
                    })?;
                    if qty > 0 {
                        writeln!(msg, "{name}, {qty}")?
                    }
                    Ok(())
                })?;
                for name in LiquidType::ALL {
                    let qty = wh.get_liquid_amount(name).with_context(|| {
                        format_compact!("getting liquid {:?} from warehouse", name)
                    })?;
                    if qty > 0 {
                        writeln!(msg, "{:?}, {qty}", name)?
                    }
                }
                warn!("{msg}")
            }
            WarehouseKind::Objective => {
                let obj = objective!(self, oid)?;
                let mut msg = CompactString::new("");
                for (name, inv) in &obj.warehouse.equipment {
                    writeln!(msg, "{name}, {}/{}", inv.stored, inv.capacity)?
                }
                for (name, inv) in &obj.warehouse.liquids {
                    writeln!(msg, "{:?}, {}/{}", name, inv.stored, inv.capacity)?
                }
                warn!("{msg}")
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_sea_lane_point_on_land_moves_to_open_water() {
        // Coast along x = 0: land for x < 0, sea beyond.
        let water = |p: Vector2| p.x > 0.;
        let lane = [Vector2::new(5_000., 0.), Vector2::new(-2_000., 10_000.)];
        let path = snap_to_water(&lane, water, "test");
        assert_eq!(path[0], lane[0], "a point at sea stays put");
        assert!(path[1].x > 0., "the one on land is moved offshore: {:?}", path[1]);
        assert!((path[1] - lane[1]).norm() <= 6_000., "and not far: {:?}", path[1]);
    }

    #[test]
    fn a_lane_over_a_headland_sails_round_it() {
        // Sea everywhere but a headland: land for -4 < y < 4 km, x < 10 km.
        let water = |p: Vector2| !(p.x < 10_000. && p.y.abs() < 4_000.);
        // straight across the headland from south to north
        let lane = [Vector2::new(0., -20_000.), Vector2::new(0., 20_000.)];
        let path = plan_sea_path(&lane, 300., &water, "test");
        assert!(path.len() > 2, "no detour: {path:?}");
        let room = formation_room(SEA_SHORE_CLEARANCE_M);
        for w in path.windows(2) {
            assert_eq!(leg_aground(w[0], w[1], &room, &water), None, "{path:?}");
        }
        assert_eq!(path.first(), lane.first());
        assert_eq!(path.last(), lane.last());
    }

    #[test]
    fn a_lane_point_skimming_the_beach_moves_out() {
        // Coast along x = 0, land for x < 0. The anchorage is 100 m off the
        // beach: in water, but a 400 m formation would be aground.
        let water = |p: Vector2| p.x > 0.;
        let lane = [Vector2::new(10_000., 0.), Vector2::new(100., 20_000.)];
        let path = plan_sea_path(&lane, 400., &water, "test");
        let end = *path.last().unwrap();
        assert!(end.x > 400. * 1.2, "anchorage still on the beach: {end:?}");
        // a lane well out at sea is left alone
        let open = [Vector2::new(10_000., 0.), Vector2::new(10_000., 30_000.)];
        assert_eq!(plan_sea_path(&open, 400., &water, "test"), open.to_vec());
    }

    #[test]
    fn a_ship_aground_is_called_off() {
        let t0 = Utc::now();
        let (mut anchor, mut since) = (None, None);
        let p = Vector2::new(0., 0.);
        assert!(!convoy_stalled_for(&mut anchor, &mut since, p, t0, SEA_STALL_SECS));
        // five minutes stopped is not yet aground for a ship
        let t5 = t0 + Duration::minutes(5);
        assert!(!convoy_stalled_for(&mut anchor, &mut since, p, t5, SEA_STALL_SECS));
        let t10 = t0 + Duration::minutes(10);
        assert!(convoy_stalled_for(&mut anchor, &mut since, p, t10, SEA_STALL_SECS));
        // stuck at the anchorage unloads; far short of it returns the load
        assert!(sea_stall_end(2_000.) == TransportEnd::Delivered);
        assert!(sea_stall_end(20_000.) == TransportEnd::Returned);
    }

    #[test]
    fn a_convoy_puts_to_sea_with_room_for_every_ship() {
        // Coast along x = 0: land for x < 0, sea beyond. The naval base is
        // ashore, as Mersin's is; the convoy's ships sit up to 800 m out.
        let water = |p: Vector2| p.x > 0.;
        let room = formation_room(800.);
        let base = Vector2::new(-1_000., 0.);
        let start = put_to_sea(base, &room, water).expect("open sea nearby");
        assert!(room.iter().all(|o| water(start + o)), "a ship ashore at {start:?}");
        // At sea already, with room: stays put.
        let off = Vector2::new(5_000., 0.);
        assert_eq!(put_to_sea(off, &room, water), Some(off));
        // In water but too close in for the escorts: moved out.
        let shore = Vector2::new(300., 0.);
        let p = put_to_sea(shore, &room, water).expect("open sea nearby");
        assert!(p.x > 800., "escorts would be on the beach at {p:?}");
        // A single ship needs only its own spot.
        assert!(formation_room(0.).is_empty());
    }

    #[test]
    fn convoy_stall_needs_five_quiet_minutes() {
        let t0 = Utc::now();
        let (mut anchor, mut moved) = (None, None);
        let p = Vector2::new(0., 0.);
        assert!(!convoy_stalled(&mut anchor, &mut moved, p, t0));
        // creeping inside the radius is not progress
        let creep = Vector2::new(50., 0.);
        assert!(!convoy_stalled(
            &mut anchor,
            &mut moved,
            creep,
            t0 + Duration::seconds(200)
        ));
        assert!(convoy_stalled(
            &mut anchor,
            &mut moved,
            creep,
            t0 + Duration::seconds(301)
        ));
        // real movement resets the clock
        let on = Vector2::new(400., 0.);
        assert!(!convoy_stalled(
            &mut anchor,
            &mut moved,
            on,
            t0 + Duration::seconds(310)
        ));
        assert!(!convoy_stalled(
            &mut anchor,
            &mut moved,
            on,
            t0 + Duration::seconds(600)
        ));
        assert!(convoy_stalled(&mut anchor, &mut moved, on, t0 + Duration::seconds(611)));
    }

    fn inv(stored: u32, capacity: u32) -> Inventory {
        Inventory { stored, capacity, ..Default::default() }
    }

    #[test]
    fn debit_never_wraps() {
        let mut i = inv(3, 10);
        assert_eq!(i.debit(5), 3);
        assert_eq!(i.stored, 0);
        i -= 7;
        assert_eq!(i.stored, 0);
        assert_eq!(i.unsynced, -3);
        let mut j = inv(0, 10);
        assert_eq!(j.reduce(0.5), 0);
        assert_eq!(j.stored, 0);
    }

    #[test]
    fn credit_respects_capacity() {
        let mut i = inv(90, 100);
        assert_eq!(i.credit(25), 10);
        assert_eq!(i.stored, 100);
        assert_eq!(i.unsynced, 10);
        i += u32::MAX;
        assert_eq!(i.stored, 100);
    }

    // Stock is conserved across source + in transit + destination: the load
    // leaves the source at departure and exists nowhere but the ledger until
    // it arrives, is lost, or is refunded.
    #[test]
    fn escrow_then_deliver_moves_the_load_once() {
        let (mut src, mut dst) = (inv(100, 100), inv(10, 100));
        let in_transit = src.debit(60);
        assert_eq!(src.stored + in_transit + dst.stored, 110);
        let arrived = dst.credit(in_transit);
        assert_eq!(arrived, 60);
        assert_eq!((src.stored, dst.stored), (40, 70));
        assert_eq!(src.stored + dst.stored, 110);
    }

    #[test]
    fn escrow_is_trimmed_to_what_the_source_holds() {
        let mut src = inv(30, 100);
        let in_transit = src.debit(50);
        assert_eq!((in_transit, src.stored), (30, 0));
    }

    #[test]
    fn refund_returns_to_the_source_only() {
        let (mut src, dst) = (inv(100, 100), inv(10, 100));
        let in_transit = src.debit(40);
        let back = src.credit(in_transit);
        assert_eq!(back, 40);
        assert_eq!((src.stored, dst.stored), (100, 10));
    }

    #[test]
    fn a_lost_load_is_gone_and_nothing_else() {
        let (mut src, dst) = (inv(100, 100), inv(10, 100));
        let _lost = src.debit(40);
        assert_eq!((src.stored, dst.stored), (60, 10));
    }

    #[test]
    fn overflow_on_arrival_goes_back() {
        let (mut src, mut dst) = (inv(100, 100), inv(10, 20));
        let in_transit = src.debit(30);
        let arrived = dst.credit(in_transit);
        let back = src.credit(in_transit - arrived);
        assert_eq!((arrived, back), (10, 20));
        assert_eq!(src.stored + dst.stored, 110);
    }

    #[test]
    fn reconcile_keeps_both_sides_changes() {
        // Model and DCS agreed on 50. A delivery lands in the model (+20)
        // while ground crews draw 5 in DCS: both survive the sync.
        let mut i = inv(50, 100);
        i.dcs_known = true;
        i.credit(20);
        assert_eq!(reconciled_stock(&i, 45), 65);
        // nothing changed in the model: DCS's own count stands
        let mut j = inv(50, 100);
        j.dcs_known = true;
        assert_eq!(reconciled_stock(&j, 43), 43);
    }

    #[test]
    fn reconcile_clamps_to_capacity() {
        let mut i = inv(90, 100);
        i.dcs_known = true;
        i.credit(10);
        assert_eq!(reconciled_stock(&i, 95), 100);
        let mut j = inv(10, 100);
        j.dcs_known = true;
        j.debit(10);
        assert_eq!(reconciled_stock(&j, 3), 0);
        // DCS inflating a count past capacity doesn't get absorbed
        let mut k = inv(10, 100);
        k.dcs_known = true;
        assert_eq!(reconciled_stock(&k, 5000), 100);
    }

    #[test]
    fn unknown_entries_push_the_model_but_never_a_wrapped_count() {
        let i = inv(40, 100);
        assert_eq!(reconciled_stock(&i, 7), 40);
        let wrapped = inv(u32::MAX - 2, 100);
        assert_eq!(reconciled_stock(&wrapped, 7), 100);
        let wrapped_no_cap = inv(u32::MAX - 2, 0);
        assert_eq!(push_value(&wrapped_no_cap), 0);
        assert_eq!(push_value(&inv(12, 0)), 12);
    }

    fn stuck_helo(fuel: Option<f32>, moved: f64) -> HeloMission {
        let now = Utc::now();
        HeloMission {
            id: "HELO_Blue_0_0".into(),
            group_id: bfprotocols::db::group::GroupId::from(1),
            kind: HeloMissionKind::TroopInsertion,
            origin: ObjectiveId::new(),
            destination: ObjectiveId::new(),
            side: Side::Blue,
            player: dcso3::net::Ucid::default(),
            cost: 50,
            spawn_time: now,
            state: HeloMissionState::InTransit,
            last_pos: Vector2::new(moved, 0.),
            last_check: now,
            deadline: None,
            launch_pos: Some(Vector2::new(0., 0.)),
            airborne_at: None,
            ground_fuel: fuel,
            low_hover_since: None,
        }
    }

    #[test]
    fn a_helo_hanging_low_over_a_farp_delivers() {
        let t0 = Utc::now();
        let s = |n: i64| t0 + chrono::Duration::seconds(n);
        let mut since = None;
        // 8 m up, barely moving, inside the zone: counts after 45 s
        assert!(!hover_delivery(&mut since, 8., 1., s(0)));
        assert!(!hover_delivery(&mut since, 8., 1., s(30)));
        assert!(hover_delivery(&mut since, 8., 1., s(50)));
        // climbing away or flying through resets it
        let mut since = None;
        assert!(!hover_delivery(&mut since, 8., 1., s(0)));
        assert!(!hover_delivery(&mut since, 60., 1., s(30)));
        assert!(!hover_delivery(&mut since, 8., 1., s(50)));
        assert!(!hover_delivery(&mut since, 8., 20., s(60)));
        assert!(since.is_none());
    }

    #[test]
    fn never_launched_reason_names_the_cause() {
        assert!(
            stuck_helo(Some(0.), 0.).never_launched_reason(15).contains("empty tanks")
        );
        assert!(
            stuck_helo(Some(0.8), 120.).never_launched_reason(15).contains("taxied 120m")
        );
        assert!(
            stuck_helo(Some(0.8), 5.)
                .never_launched_reason(15)
                .contains("never started up")
        );
        assert!(stuck_helo(None, 0.).never_launched_reason(5).contains("5 min"));
    }
}
