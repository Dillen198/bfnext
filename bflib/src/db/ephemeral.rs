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
    cargo::{C130Cargo, Cargo},
    ghosts::GhostTracker,
    ground_move::MoveMission,
    group::{DeployKind, SpawnedGroup, SpawnedUnit},
    intel::IntelDatabase,
    logistics::LogiStage,
    map_layer::MapLayer,
    markup::ObjectiveMarkup,
    objective::Objective,
    persisted::Persisted,
    recon::ReconSession,
};
use crate::{
    bg::Task,
    maybe,
    msgq::MsgQ,
    spawnctx::{Despawn, SpawnCtx, SpawnLoc, Spawned},
};
use anyhow::{Context, Result, anyhow, bail};
use bfprotocols::db::objective::ObjectiveKind;
use bfprotocols::{
    cfg::{
        Action, ActionKind, AiPlaneCfg, AwacsCfg, BomberCfg, Cfg, Crate, Deployable,
        DeployableCfg, DeployableKind, DeployableObjective, DroneCfg, ReinforceCfg,
        Troop, UnitTag, Vehicle, VictoryCondition, WarehouseConfig,
    },
    db::{
        group::{GroupId, UnitId},
        objective::ObjectiveId,
    },
    perf::PerfInner,
    stats::Stat,
};
use chrono::prelude::*;
use compact_str::{CompactString, format_compact};
use dcso3::{
    LuaVec2, MizLua, Position3, String, Vector2,
    airbase::{Airbase, ClassAirbase},
    centroid2d,
    coalition::Side,
    controller::{MissionPoint, PointType},
    country::Country,
    env::miz::{self, GroupKind, Miz, MizIndex},
    group::GroupCategory,
    net::{SlotId, Ucid},
    object::{ClassObject, DcsObject, DcsOid},
    perf::record_perf,
    static_object::ClassStatic,
    trigger::MarkId,
    unit::{ClassUnit, Unit},
    warehouse::LiquidType,
};
use fxhash::{FxBuildHasher, FxHashMap, FxHashSet};
use indexmap::{IndexMap, IndexSet};
use log::{debug, error, info, warn};
use mlua::prelude::*;
use smallvec::{SmallVec, smallvec};
use std::{
    cmp::max,
    collections::{BTreeMap, VecDeque, hash_map::Entry},
    mem,
    sync::Arc,
};
use tokio::sync::mpsc::UnboundedSender;

#[derive(Debug, Clone)]
pub struct SlotInfo {
    pub unit_name: String,
    pub typ: Vehicle,
    pub objective: ObjectiveId,
    pub ground_start: bool,
    pub miz_gid: miz::GroupId,
    pub side: Side,
}

/// Metadata for a group that was created from inline config rather than a .miz template.
/// Stored in Ephemeral so that spawn_group can build a synthetic Lua group table for DCS.
#[derive(Debug, Clone)]
pub(super) struct SyntheticGroupSpec {
    pub country: Country,
    pub category: GroupCategory,
}

#[derive(Debug, Clone, Default)]
pub(super) struct DeployableIndex {
    pub(super) deployables_by_name: FxHashMap<String, Deployable>,
    pub(super) deployables_by_crates: FxHashMap<String, String>,
    pub(super) deployables_by_repair: FxHashMap<String, String>,
    pub(super) crates_by_name: FxHashMap<String, Crate>,
    pub(super) squads_by_name: FxHashMap<String, Troop>,
    pub(super) pad_templates: FxHashMap<String, FxHashSet<String>>,
}

/// A neutral-coalition static object placed inside an objective zone that should
/// never appear destroyed. Tracked by its live DCS object id; when that object
/// dies, the static is respawned from its original template so it looks immortal.
#[derive(Debug, Clone)]
pub(super) struct ProtectedStatic {
    pub(super) template_name: String,
    pub(super) side: Side,
}

/// A real map-terrain building (DCS "Scenery" category) registered by
/// `scan_objective_scenery` as logistics-relevant for an objective. Tracked so
/// its destruction can be periodically detected (Scenery objects don't reliably
/// fire death events the way units/statics do) and folded into that
/// objective's `logi` rating. This state is intentionally NOT persisted --
/// it's rebuilt by a fresh scan on every mission load, matching the fact that
/// DCS's own terrain destruction doesn't survive a server restart either.
#[derive(Debug, Clone)]
pub(super) struct TrackedScenery {
    pub(super) objective: ObjectiveId,
    pub(super) label: String,
    /// Ground position of the building, kept so its map marker can be recreated
    /// for a new side when the objective is captured or re-spawned.
    pub(super) pos: Vector2,
    /// F10 map marker for this building. Present only while the parent objective
    /// is spawned (culled the same way units are) and the building is standing;
    /// `None` otherwise.
    pub(super) marker: Option<dcso3::trigger::MarkId>,
    /// Which side the current `marker` was drawn for, so a capture while the
    /// objective is still spawned can re-scope it.
    pub(super) marker_side: Option<Side>,
}

/// A start on the ground that `spawn_group` should build for a group whose
/// origin alone doesn't ask for one. Action aircraft are `DeployKind::Action`,
/// which the waypoint-0 rewrite never looks at, so the field they take off
/// from has to be handed over separately -- and only for the spawn that
/// launches them: the same group respawned mid-flight after a restart has to
/// come back in the air where it was, not on the ramp again.
#[derive(Debug, Clone, Copy)]
pub(super) struct LaunchRequest {
    pub(super) field: ObjectiveId,
    pub(super) cold: bool,
    /// May start from open ground at waypoint 0 when the field has no
    /// parking this airframe can use. Always true for helicopters; set for
    /// fixed wing only where the airframe launches without a runway (raid
    /// drones).
    pub(super) open_ground: bool,
}

/// The road (or cross-country) drive a queued ground group is to start on
/// the moment the spawn queue puts it into DCS. Kept free of Lua so it can
/// wait in the queue; `mission` turns it into waypoints at spawn time.
#[derive(Debug, Clone)]
pub(super) struct QueuedDrive {
    /// (point, on road). Point 0 is where the group starts.
    pub(super) points: Vec<(Vector2, bool)>,
    pub(super) speed_mps: f64,
}

impl QueuedDrive {
    fn mission(&self, lua: MizLua) -> Vec<MissionPoint> {
        use dcso3::controller::{ActionTyp, AltType, Task, VehicleFormation};
        let land = dcso3::land::Land::singleton(lua).ok();
        self.points
            .iter()
            .enumerate()
            .map(|(i, (pos, on_road))| {
                let first = i == 0;
                MissionPoint {
                    action: Some(ActionTyp::Ground(if *on_road {
                        VehicleFormation::OnRoad
                    } else {
                        VehicleFormation::OffRoad
                    })),
                    airdrome_id: None,
                    helipad: None,
                    typ: PointType::TurningPoint,
                    link_unit: None,
                    pos: LuaVec2(*pos),
                    alt: land
                        .as_ref()
                        .and_then(|l| l.get_height(LuaVec2(*pos)).ok())
                        .unwrap_or(0.),
                    alt_typ: Some(AltType::BARO),
                    time_re_fu_ar: None,
                    eta: first.then_some(dcso3::Time(0.)),
                    eta_locked: first.then_some(true),
                    speed: self.speed_mps,
                    speed_locked: first.then_some(true),
                    name: None,
                    task: Box::new(Task::ComboTask(vec![])),
                }
            })
            .collect()
    }
}

#[derive(Debug, Clone, Copy)]
pub(super) struct Equipment {
    pub(super) production: u32,
}

#[derive(Debug, Clone, Default)]
pub(super) struct Production {
    pub(super) equipment: FxHashMap<String, Equipment>,
    pub(super) liquids: FxHashMap<LiquidType, u32>,
}

#[derive(Debug)]
pub struct Ephemeral {
    /// Campaign time (`crate::clock`): what every campaign timer is
    /// measured on. Advanced by the engine's timers and on each event.
    pub clock: crate::clock::CampaignClock,
    pub(super) dirty: bool,
    pub cfg: Arc<Cfg>,
    pub(super) to_bg: Option<UnboundedSender<Task>>,
    pub(super) players_by_slot: IndexMap<SlotId, Ucid, FxBuildHasher>,
    /// Open sortie state, one entry per pilot per slot session. An entry means
    /// a `Stat::Takeoff` has gone out and the sortie is still open in bfdb; the
    /// value is when the pilot last touched down, or `None` while airborne.
    ///
    /// A sortie spans the whole slot session, not a single takeoff-to-landing
    /// leg: a pilot who lands to rearm and launches again is still flying the
    /// same sortie. Only the first takeoff of a session opens one (see
    /// `Db::takeoff`) and only the deslot that follows a landing closes it (see
    /// `Db::player_deslot`), so land-rearm-launch counts once instead of twice.
    pub(super) open_sorties: FxHashMap<Ucid, Option<DateTime<Utc>>>,
    /// Pilots whose `Stat::Deslot` already went out when they picked a new
    /// slot (see `Db::player_changing_slot`). DCS asks about the new slot
    /// before it pulls the pilot out of the old aircraft, so the deslot that
    /// follows would reach bfdb after the new `Stat::Slot` and wipe it. Set
    /// until the pilot is born into the new slot or picks another one.
    pub(super) deslot_sent: FxHashSet<Ucid>,
    pub(super) cargo: FxHashMap<SlotId, Cargo>,
    /// C-130 physical cargo tracking: crate_name -> C130Cargo (tracked by name because DCS changes object ID when loading/dropping)
    pub(super) c130_crates: FxHashMap<String, C130Cargo>,
    /// Queue for staggered crate spawning: (spawn_time, crate_data with index
    /// for positioning). anchor_point/anchor_dir/anchor_offset/carrier_link
    /// are resolved once when the whole batch is queued (not re-resolved per
    /// crate per tick) so that a moving carrier deck doesn't drag the grid
    /// reference out from under already-spawned crates in the same batch,
    /// which otherwise makes every later crate collapse back onto the first
    /// grid cell instead of spreading out.
    pub(super) c130_spawn_queue: BTreeMap<
        DateTime<Utc>,
        Vec<(
            Side,
            String,
            ObjectiveId,
            Ucid,
            String,
            Crate,
            usize,
            bool,
            Vector2,
            Vector2,
            f64,
            Option<String>,
        )>,
    >,
    /// Supply convoy tracking: convoy_id -> SupplyConvoy
    pub(super) active_convoys:
        FxHashMap<super::logistics::ConvoyId, super::logistics::SupplyConvoy>,
    /// Track last convoy spawn time per side to throttle spawning
    pub(super) last_convoy_spawn: FxHashMap<Side, DateTime<Utc>>,
    /// When a supply run was last dispatched to each objective, whatever the
    /// transport mode. Enforces `ConvoyConfig::dispatch_cooldown_ticks` so a
    /// destination isn't served by a fresh pair of convoys on every single
    /// logistics tick.
    pub(super) last_dispatch_to: FxHashMap<ObjectiveId, DateTime<Utc>>,
    /// (hub, destination) roads a convoy could not drive even after its
    /// re-routes, and until when the dispatcher treats them as cut.
    pub(super) impassable_roads: FxHashMap<(ObjectiveId, ObjectiveId), DateTime<Utc>>,
    /// (hub, destination): can trucks drive there at all? Asked of DCS once
    /// for each pair; the map's roads don't change.
    pub(super) drivable: FxHashMap<(ObjectiveId, ObjectiveId), bool>,
    /// Ship groups told to fire a naval strike: their cruise-missile count
    /// then, and when. A count that hasn't dropped by the next strike means
    /// DCS won't fire those missiles at land (anti-ship weapons reported in
    /// the cruise category) -- see `naval_no_land_attack`.
    pub(super) naval_strike_fired: FxHashMap<String, (u32, DateTime<Utc>)>,
    /// Ship groups found not to fire at land targets; skipped from then on.
    pub(super) naval_no_land_attack: FxHashSet<String>,
    /// Counter for generating unique convoy IDs
    pub(super) convoy_counter: u32,
    /// Air logistics route tracking: route_id -> AirLogisticsRoute
    pub(super) active_air_routes:
        FxHashMap<super::logistics::LogiRouteId, super::logistics::AirLogisticsRoute>,
    /// Track last air route spawn time per side to throttle spawning
    pub(super) last_air_route_spawn: FxHashMap<Side, DateTime<Utc>>,
    pub(crate) pending_achievements: Vec<String>,
    /// Counter for generating unique air route IDs
    pub(super) air_route_counter: u32,
    /// Sea logistics route tracking: route_id -> SeaLogisticsRoute
    pub(super) active_sea_routes:
        FxHashMap<super::logistics::LogiRouteId, super::logistics::SeaLogisticsRoute>,
    /// Track last sea route spawn time per side to throttle spawning
    pub(super) last_sea_route_spawn: FxHashMap<Side, DateTime<Utc>>,
    /// Counter for generating unique sea route IDs
    pub(super) sea_route_counter: u32,
    /// AI helo mission tracking (F10-callable troop insertion / resource
    /// delivery): mission_id -> HeloMission
    pub(super) active_helo_missions:
        FxHashMap<super::logistics::HeloMissionId, super::logistics::HeloMission>,
    /// Convoy / cargo flight / sea route / helo mission ids the theatre HQ
    /// launched and wants to hear the end of (`crate::hq`).
    pub(crate) hq_watch: FxHashSet<CompactString>,
    /// How each watched transport ended: true = delivered. The HQ drains it.
    pub(crate) hq_outcomes: FxHashMap<CompactString, bool>,
    /// Threat-aware routing state for those missions, see `helo_route`. Not
    /// persisted: a mission load drops the helos anyway.
    pub(super) helo_routes:
        FxHashMap<super::logistics::HeloMissionId, super::helo_route::HeloRouteState>,
    /// Counter for generating unique helo mission IDs
    pub(super) helo_mission_counter: u32,
    pub(super) deployable_idx: FxHashMap<Side, Arc<DeployableIndex>>,
    /// The F10 pin drawn for a deployed group, and the position it was drawn
    /// at. The position is what lets `mark_group_if_moved` skip a re-pin for a
    /// group that has crawled a few metres -- see the comment there.
    pub(super) group_marks: FxHashMap<GroupId, (MarkId, Vector2)>,
    objective_markup: FxHashMap<ObjectiveId, ObjectiveMarkup>,
    pub(super) object_id_by_uid: FxHashMap<UnitId, DcsOid<ClassUnit>>,
    pub(super) uid_by_object_id: FxHashMap<DcsOid<ClassUnit>, UnitId>,
    pub(super) object_id_by_slot: FxHashMap<SlotId, DcsOid<ClassUnit>>,
    pub(super) slot_by_object_id: FxHashMap<DcsOid<ClassUnit>, SlotId>,
    /// Combined Arms: the player driving one of our ground units, and the
    /// commander slot they drive it from. Set by `Db::player_entered_unit`,
    /// dropped when they leave it, it dies or they disconnect. The shot
    /// tracker credits what the unit kills to the driver.
    pub(super) ca_drivers: FxHashMap<DcsOid<ClassUnit>, (Ucid, SlotId)>,
    pub(super) object_id_by_gid: FxHashMap<GroupId, DcsOid<ClassObject>>,
    pub(super) gid_by_object_id: FxHashMap<DcsOid<ClassObject>, GroupId>,
    pub(super) uid_by_static: FxHashMap<DcsOid<ClassStatic>, UnitId>,
    /// Neutral decoration statics inside objective zones that get respawned in place
    /// whenever they're destroyed, so they behave as if immortal.
    pub(super) protected_statics: FxHashMap<DcsOid<ClassStatic>, ProtectedStatic>,
    /// Protected statics that died, and when to put each back
    /// (`Db::respawn_protected_static`, `Db::respawn_due_protected_statics`).
    pub(super) protected_respawns: Vec<(DateTime<Utc>, ProtectedStatic)>,
    /// Real map-terrain buildings registered as logistics-relevant, still standing.
    pub(super) tracked_scenery: FxHashMap<DcsOid<ClassObject>, TrackedScenery>,
    /// Round-robin queue for batched `is_exist()` polling of `tracked_scenery`
    /// (checking all of them every tick would be far too expensive).
    pub(super) scenery_check_queue: VecDeque<DcsOid<ClassObject>>,
    /// How many of an objective's originally-registered scenery buildings have
    /// been confirmed destroyed. Combined with `scenery_total_by_objective` to
    /// scale that objective's `logi` rating down as its infrastructure is lost.
    pub(super) scenery_destroyed_by_objective: FxHashMap<ObjectiveId, u32>,
    /// How many logistics-relevant scenery buildings were registered for an
    /// objective at scan time (the denominator for the ratio above).
    pub(super) scenery_total_by_objective: FxHashMap<ObjectiveId, u32>,
    /// The map objects of `Cfg::bridges`, found at mission load and polled
    /// for destruction (`crate::db::bridges`).
    pub(super) bridges: super::bridges::BridgeTracker,
    pub(super) slot_by_miz_gid: FxHashMap<miz::GroupId, SlotId>,
    pub(super) airbase_by_oid: FxHashMap<ObjectiveId, DcsOid<ClassAirbase>>,
    /// Objectives whose DCS airbase was found gone (a sunk carrier), and when.
    /// Their warehouse syncs are skipped for `AIRBASE_GONE_RETRY` at a time
    /// rather than failing every logistics pass.
    pub(super) airbase_gone: FxHashMap<ObjectiveId, DateTime<Utc>>,
    pub(super) slot_info: FxHashMap<SlotId, SlotInfo>,
    used_pad_templates: FxHashSet<String>,
    pub(super) global_pad_templates: FxHashSet<String>,
    force_to_spectators: BTreeMap<DateTime<Utc>, SmallVec<[Ucid; 1]>>,
    pub(super) units_able_to_move: IndexSet<UnitId, FxBuildHasher>,
    /// Ground groups driving to a Move order's point, and how far along
    /// (`super::ground_move`).
    pub(super) groups_with_move_missions: FxHashMap<GroupId, MoveMission>,
    /// When a unit of each ground group last fired or was hit
    /// (`Db::note_ground_fire`): the stall checks leave a group that is
    /// fighting alone.
    pub(super) ground_fire: FxHashMap<GroupId, DateTime<Utc>>,
    pub(super) units_potentially_close_to_enemies: FxHashSet<UnitId>,
    /// Objectives that have been targeted by artillery/missile strikes, keyed by
    /// ObjectiveId. Entries expire after ARTY_WAKE_SECS seconds and cause the
    /// objective's units to be (re)spawned so they are present to absorb fire.
    pub(crate) artillery_targeted: FxHashMap<ObjectiveId, DateTime<Utc>>,
    /// Objectives kept spawned until the given time because their own units
    /// have been sent into action (`modern_war::blockade`).
    pub(crate) on_alert: FxHashMap<ObjectiveId, DateTime<Utc>>,
    pub(super) production_by_side: FxHashMap<Side, Arc<Production>>,
    pub(super) actions_taken: FxHashMap<Side, FxHashMap<String, u32>>,
    /// Side -> action name -> when it was last used, for `Action::cooldown_secs`.
    pub(super) actions_last_used: FxHashMap<Side, FxHashMap<String, DateTime<Utc>>>,
    /// wsType level 3 of every missile in the DCS resource map, read once at
    /// load: it is what tells an air-to-air missile from an air-to-ground
    /// one for the split supply crates.
    pub(super) missile_ws3: FxHashMap<String, i64>,
    /// A player slot group in the .miz for each (side, aircraft type), for
    /// "a copy of my aircraft" wingmen: its loadout and paint come along.
    pub(crate) clone_templates: FxHashMap<(Side, String), String>,
    /// This session launched the round's nuclear strike flight: one
    /// from an earlier session was dropped by the restart.
    pub(crate) nuclear_launched: bool,
    /// Battery -> when it last fired a player-requested mission, for the
    /// per-battery `ArtilleryCfg::cooldown_secs`.
    pub(super) arty_last_fired: FxHashMap<GroupId, DateTime<Utc>>,
    /// Battery -> when a player last tasked it. The AI's own fire missions
    /// leave it alone for `ArtilleryCfg::player_claim_secs` (see
    /// `db::arty_claim`).
    pub(super) arty_player_claim: FxHashMap<GroupId, DateTime<Utc>>,
    pub(super) delayspawnq: BTreeMap<DateTime<Utc>, SmallVec<[GroupId; 8]>>,
    pub(super) awacs_stn: u32,
    /// Aircraft templates already reported for spawning with no fuel, so the
    /// warning is once per template rather than once per spawn.
    fuel_fixed_templates: FxHashSet<String>,
    pub(super) logistics_stage: LogiStage,
    spawnq: VecDeque<GroupId>,
    despawnq: VecDeque<(GroupId, Despawn)>,
    /// Shot down AI flights still falling or burning, by when to clear away
    /// whatever DCS has left of them. See `push_wreck`.
    wrecks: BTreeMap<DateTime<Utc>, SmallVec<[(GroupId, std::string::String); 2]>>,
    /// Groups that should be linked to a carrier unit when spawned.
    /// Maps GroupId to DCS unit ID of the carrier to link to.
    pub(super) carrier_linked_groups: FxHashMap<GroupId, String>,
    sync_warehouse: Vec<(ObjectiveId, Vehicle)>,
    pub(super) msgs: MsgQ,
    pub(super) victory: Option<(DateTime<Utc>, Side)>,
    /// Downed pilots that have already fired their approach flare (reset on restart)
    pub(super) csar_flared: FxHashSet<GroupId>,
    /// Downed pilots currently moving toward a helicopter: gid -> last move order time
    pub(super) csar_moving: FxHashMap<GroupId, DateTime<Utc>>,
    /// Objectives for which the "enemies spotted" threat alert has already been sent this session.
    /// Prevents the alert from repeating each time a threat appears/clears cycle repeats.
    pub(crate) threat_notified: FxHashSet<ObjectiveId>,
    /// Downed pilots for which the all-helicopter-pilots notification has already been sent
    pub(super) csar_notified: FxHashSet<GroupId>,
    /// Per-pilot last renotify broadcast time (bearing/distance reminder to helo pilots)
    pub(super) csar_last_renotify: FxHashMap<GroupId, DateTime<Utc>>,
    /// Per-pilot last smoke request time (for cooldown enforcement)
    pub(crate) csar_smoke_cooldown: FxHashMap<GroupId, DateTime<Utc>>,
    /// Set of objective IDs for which a "supply critical" alert has been broadcast,
    /// mapped to the time the alert first fired. Cleared when supply recovers.
    pub(super) supply_warned: FxHashMap<ObjectiveId, DateTime<Utc>>,
    /// Tracks when enemy troops first entered an objective zone (for capture momentum timer).
    /// Maps ObjectiveId -> (capturing Side, entry DateTime, last_seen DateTime).
    /// last_seen is updated each tick troops are in zone; cleared only after a grace period.
    pub(super) capture_progress:
        FxHashMap<ObjectiveId, (dcso3::coalition::Side, DateTime<Utc>, DateTime<Utc>)>,
    /// Last time an objective changed hands (captured or fell to Neutral). No
    /// fresh capture timer may start against it until `capture_cooldown_secs`
    /// have passed -- stops a base with capture-capable troops from both sides
    /// parked in the zone from flipping every capture-timer's length forever.
    pub(super) last_owner_change: FxHashMap<ObjectiveId, DateTime<Utc>>,
    /// Throttle for the "captureable but no capturing troops detected" diagnostic
    /// log in check_capture (one line per objective per 15s).
    /// When each objective's [CAPTURE_DIAG] was last logged, and what it said.
    pub(super) last_capture_debug:
        FxHashMap<ObjectiveId, (DateTime<Utc>, std::string::String)>,
    /// Last time treasury income was deposited (Smart Commander).
    pub(crate) last_treasury_income: DateTime<Utc>,
    /// The mission clock's hour (0-23), sampled each time kills are
    /// scored, for the night kill bonus. `None` until first read.
    pub(crate) mission_hour: Option<u8>,
    /// Last time objectives were funded (Smart Commander).
    pub(crate) last_objective_fund: DateTime<Utc>,
    /// Centralised F10 map drawing layer.
    pub(super) map_layer: MapLayer,
    /// Tasks posted in the last couple of minutes, waiting to be picked up
    /// by the next `query-gci` poll so the GCI voice can read them out.
    /// Pruned by `Db::tick_tasks`; this is a broadcast queue, not state --
    /// the board itself lives in `Persisted::tasks`.
    pub(crate) gci_tasks: Vec<(DateTime<Utc>, crate::db::tasks::Task)>,
    /// Registry of groups whose unit definitions came from inline config rather than a .miz template.
    /// Keyed by the group's template_name (which encodes the group's name prefix).
    /// Used by spawn_group to build synthetic Lua tables for DCS when there is no .miz template.
    pub(super) synthetic_templates: FxHashMap<String, SyntheticGroupSpec>,
    /// Mercy timer state: (arm_time, losing_side). Set when a side drops to trigger_count primary objectives.
    /// Mirrored into `Persisted::last_stand_state` on snapshot and restored on load.
    pub(crate) last_stand_state: Option<(DateTime<Utc>, Side)>,
    /// Seconds left on the last-stand / victory-reset countdowns at their
    /// previous check, so each is announced on threshold crossings rather
    /// than every tick (see objective::countdown_announce_due).
    pub(super) last_stand_countdown_last: Option<i64>,
    pub(super) victory_countdown_last: Option<i64>,
    /// DCS airbase coalition changes decided on paths with no Lua handle (a
    /// base dropping to Neutral). Applied by the next process_spawn_queue.
    pending_airbase_coalition: Vec<(ObjectiveId, Side)>,
    /// Consecutive failed spawn / despawn attempts per group, so a transient
    /// DCS failure is retried a few times instead of the group being dropped
    /// from the queue on the first error (see process_spawn_queue).
    spawn_failures: FxHashMap<GroupId, u8>,
    despawn_failures: FxHashMap<GroupId, u8>,
    /// Ground starts asked for by the caller that is about to spawn the
    /// group (see `LaunchRequest`). Consumed by that one `spawn_group`.
    pub(super) launch_requests: FxHashMap<GroupId, LaunchRequest>,
    /// Fixed-wing AI flights started on a parking spot, and when, until they
    /// are seen in the air (`Db::check_ramp_watch`).
    pub(super) ramp_watch: FxHashMap<GroupId, (DateTime<Utc>, Option<ObjectiveId>)>,
    /// Fields the ramp watch last removed a stuck flight from, and when.
    /// Whatever held that flight -- a cratered runway, a wreck on the
    /// taxiway -- holds the next one too: Adana sent one CAP after another
    /// to sit 15 min on its stand and be removed. For `RAMP_BLOCK_SECS`
    /// after that, fixed wing don't ground-start there (`ramp_blocked`); a
    /// flight seen leaving it opens it again.
    pub(super) ramp_blocked: FxHashMap<ObjectiveId, DateTime<Utc>>,
    /// Bomb hits on each airfield's runway, recent first counted
    /// (`Cfg::runway_damage`, `crate::runway`).
    pub(super) runway_hits: FxHashMap<ObjectiveId, Vec<DateTime<Utc>>>,
    /// Airfields whose runway is cratered, and until when.
    pub(super) runway_closed: FxHashMap<ObjectiveId, DateTime<Utc>>,
    /// Bases that just became threatened, and when: a minute later
    /// `Db::check_threatened_garrisons` makes sure their garrison is really
    /// in DCS (see there).
    pub(super) threat_spawn_check: FxHashMap<ObjectiveId, DateTime<Utc>>,
    /// When the contested bases' F10 icons last flashed.
    last_markup_flash: Option<DateTime<Utc>>,
    /// Station orders (AWACS/tanker/drone/fighter waypoints) given to a
    /// flight still on the ground: the new orbit point and who ordered it.
    /// Applied once the flight is airborne (`Db::flush_pending_air_stations`)
    /// -- a `set_task` on the ramp throws away its takeoff waypoint and the
    /// flight never leaves its stand.
    pub(super) pending_air_station: FxHashMap<GroupId, (Vector2, Option<Ucid>)>,
    /// Contributions `stat` saw since the last `Db::drain_contributions`
    /// (it only has `&self`, so they wait here).
    pub(super) contributions:
        std::cell::RefCell<Vec<(Ucid, super::player::Contribution)>>,
    /// (field, template) pairs DCS refused a parking start for: it deletes
    /// the group outright -- no crash, no dead event -- when the airframe
    /// doesn't fit the spot it was put on (a C-17 next to another, or on the
    /// field point with no spot at all). Flights of that template from that
    /// field air-start over it instead for the rest of the session.
    pub(super) ramp_rejected: FxHashSet<(ObjectiveId, String)>,
    /// Pilots past rookie mode in this or an earlier round, and the file
    /// that carries them across rounds (`bg::veterans_path`).
    pub(super) veterans: FxHashSet<Ucid>,
    pub(super) veterans_path: Option<std::path::PathBuf>,
    /// Each pilot's paid task zone (`db::tasking`).
    pub(super) tasked: FxHashMap<Ucid, super::tasking::TaskedZone>,
    /// F10 marks on the last infantry of a battered base, for the attacker
    /// (`Db::reveal_last_defenders`), and when they were placed.
    pub(super) last_defender_marks: FxHashMap<
        ObjectiveId,
        (smallvec::SmallVec<[dcso3::trigger::MarkId; 8]>, DateTime<Utc>),
    >,
    /// Drives for ground groups waiting in the spawn queue (see
    /// `QueuedDrive`). Dropped once the group is in DCS or given up on.
    pub(super) queued_drives: FxHashMap<GroupId, QueuedDrive>,
    /// Side announcements held back until players have had time to join
    /// after a mission load; see `queue_restart_notice`.
    restart_notices: Vec<(DateTime<Utc>, Side, CompactString)>,
    /// Last time an under-attack notification was sent per objective (for cooldown).
    pub(crate) last_under_attack_notif: FxHashMap<ObjectiveId, DateTime<Utc>>,
    /// How many repair crates are stacked on each carrier's in-progress
    /// repair. Divides the repair timer (see check_carrier_repairs). Not
    /// persisted -- a repair spanning a restart just reverts to base speed.
    pub(crate) carrier_repair_crates: FxHashMap<ObjectiveId, u32>,
    /// Carrier-template ships in DCS with no live db unit, seen on the last
    /// sweep (`sweep_ghost_ships`), and when that sweep ran.
    pub(super) ghost_ships: FxHashSet<DcsOid<ClassUnit>>,
    pub(super) ghost_ship_sweep: Option<DateTime<Utc>>,
    /// Carrier groups on their way somewhere, watched for stopping short
    /// (`tend_carriers`), and when that last looked.
    pub(super) carrier_lookouts: FxHashMap<ObjectiveId, crate::sea::Lookout>,
    pub(super) carriers_tended: Option<DateTime<Utc>>,
    /// When the last emergency repair crate landed at each objective, for
    /// its per-objective cooldown. Not persisted -- a restart clears it.
    pub(crate) emergency_repair_last: FxHashMap<ObjectiveId, DateTime<Utc>>,
    /// The capture timer each running capture actually needs, in seconds --
    /// split across the capturing squads and stretched by population scaling
    /// -- refreshed every capture tick so the F10 label and the Capture
    /// Advisor show the real figure, not the base `capture_time_secs`.
    pub(crate) capture_total_secs: FxHashMap<ObjectiveId, i64>,
    /// ELINT/SIGINT persistent intel database (populated when cfg.elint is Some).
    pub(crate) intel_db: IntelDatabase,
    /// When intel confidence was last decayed, so the decay runs in real
    /// seconds. It used to advance by one second per call from a tick that
    /// only fires every `slow_timed_events_freq` seconds, which stretched
    /// every configured half life by that factor -- a JTAC contact set to
    /// fade over an hour instead sat on the F10 map for most of a day, and
    /// the map filled up with everything anybody had ever seen.
    last_intel_decay: Option<DateTime<Utc>>,
    /// In-progress player "Recon Pass" sessions, keyed by pilot ucid.
    pub(crate) recon_sessions: FxHashMap<Ucid, ReconSession>,
    /// Per-pilot cooldown after a recon pass ends (completed or aborted).
    pub(crate) recon_cooldown: FxHashMap<Ucid, DateTime<Utc>>,
    /// F10 marks drawn from the dashboard's recon markup (bfdb `intel-marks`
    /// RPC), keyed by the source markup id. Not persisted -- redrawn on the
    /// next push after a restart.
    pub(crate) intel_map_marks:
        FxHashMap<std::string::String, SmallVec<[dcso3::trigger::MarkId; 4]>>,
    /// F10 marks drawn from the ATO (bfdb `ato-marks` RPC): flight routes in
    /// their window, CAP stations and kill boxes. Kept apart from the recon
    /// markup so each feed only removes its own marks.
    pub(crate) ato_map_marks:
        FxHashMap<std::string::String, SmallVec<[dcso3::trigger::MarkId; 4]>>,
    /// Ghost-unit reconciliation state (see `db::ghosts`). Session-scoped on
    /// purpose: every unit's DCS object is re-learned after a load anyway.
    pub(super) ghosts: GhostTracker,
}

/// Make sure the field a flight is about to start on the ground at has what
/// the flight takes off with: one airframe per unit, and the jet fuel in its
/// tanks.
///
/// Every field's warehouse is limited (bftools clears `unlimitedAircrafts`
/// and `unlimitedFuel`) and only carries the airframes the campaign tracks
/// there, so the airframes the AI flies -- drones, AWACS, tankers, logistics
/// helos and transports -- are normally at 0. DCS removes an AI flight that
/// starts from parking at a field with none of its airframe a few seconds
/// after it spawns: no death, no event. That was every red recon drone out of
/// Adana and every blue helo supply run out of Hatay. On a field with little
/// fuel it starts with near-empty tanks and never taxis, which is how the
/// [RAMP] watch kept finding AWACS and tankers on the ground 15 minutes later.
///
/// Only what is missing is added. DCS takes it out again as the flight
/// spawns, so the campaign's own stock at the field ends where it was.
fn stock_for_ground_start(
    wh: &dcso3::warehouse::Warehouse,
    group: &miz::Group,
    name: &str,
    field: &str,
) -> Result<()> {
    let mut airframes: SmallVec<[(dcso3::String, u32); 2]> = smallvec![];
    let mut fuel_kg = 0f64;
    let units = group.units()?;
    for i in 1..=units.len() {
        let unit = units.get(i as i64)?;
        let typ = unit.typ()?;
        match airframes.iter_mut().find(|(t, _)| *t == typ) {
            Some((_, n)) => *n += 1,
            None => airframes.push((typ, 1)),
        }
        // Kilograms, written as a number or a numeric string.
        if let Ok(payload) = unit.raw_get::<LuaTable>("payload") {
            fuel_kg += match payload.raw_get::<LuaValue>("fuel")? {
                LuaValue::Integer(i) => i as f64,
                LuaValue::Number(n) => n,
                LuaValue::String(s) => s
                    .to_str()
                    .ok()
                    .and_then(|s| s.trim().parse::<f64>().ok())
                    .unwrap_or(0.),
                _ => 0.,
            };
        }
    }
    let mut added: SmallVec<[CompactString; 3]> = smallvec![];
    for (typ, need) in airframes {
        let have = wh.get_item_count(typ.clone())?;
        if have < need {
            wh.add_item(typ.clone(), need - have)?;
            added.push(format_compact!("{} {typ} (had {have})", need - have));
        }
    }
    let need = fuel_kg.ceil().max(0.) as u32;
    let have = wh.get_liquid_amount(LiquidType::JetFuel)?;
    if have < need {
        wh.add_liquid(LiquidType::JetFuel, need - have)?;
        added.push(format_compact!("{} kg jet fuel (had {have})", need - have));
    }
    if !added.is_empty() {
        info!(
            "[GROUND_START] {name}: stocked {field}'s warehouse with {added:?} for the start"
        );
    }
    Ok(())
}

impl Default for Ephemeral {
    fn default() -> Self {
        Self {
            clock: crate::clock::CampaignClock::default(),
            dirty: false,
            cfg: Arc::new(Cfg::default()),
            to_bg: None,
            players_by_slot: IndexMap::default(),
            open_sorties: FxHashMap::default(),
            deslot_sent: FxHashSet::default(),
            cargo: FxHashMap::default(),
            c130_crates: FxHashMap::default(),
            c130_spawn_queue: BTreeMap::default(),
            active_convoys: FxHashMap::default(),
            last_convoy_spawn: FxHashMap::default(),
            last_dispatch_to: FxHashMap::default(),
            impassable_roads: FxHashMap::default(),
            drivable: FxHashMap::default(),
            naval_strike_fired: FxHashMap::default(),
            naval_no_land_attack: FxHashSet::default(),
            convoy_counter: 0,
            active_air_routes: FxHashMap::default(),
            last_air_route_spawn: FxHashMap::default(),
            pending_achievements: Vec::new(),
            air_route_counter: 0,
            active_sea_routes: FxHashMap::default(),
            last_sea_route_spawn: FxHashMap::default(),
            sea_route_counter: 0,
            active_helo_missions: FxHashMap::default(),
            hq_watch: FxHashSet::default(),
            hq_outcomes: FxHashMap::default(),
            helo_routes: FxHashMap::default(),
            helo_mission_counter: 0,
            deployable_idx: FxHashMap::default(),
            group_marks: FxHashMap::default(),
            objective_markup: FxHashMap::default(),
            object_id_by_uid: FxHashMap::default(),
            uid_by_object_id: FxHashMap::default(),
            object_id_by_slot: FxHashMap::default(),
            slot_by_object_id: FxHashMap::default(),
            ca_drivers: FxHashMap::default(),
            slot_by_miz_gid: FxHashMap::default(),
            object_id_by_gid: FxHashMap::default(),
            gid_by_object_id: FxHashMap::default(),
            uid_by_static: FxHashMap::default(),
            protected_statics: FxHashMap::default(),
            protected_respawns: Vec::new(),
            tracked_scenery: FxHashMap::default(),
            scenery_check_queue: VecDeque::default(),
            scenery_destroyed_by_objective: FxHashMap::default(),
            scenery_total_by_objective: FxHashMap::default(),
            bridges: Default::default(),
            airbase_by_oid: FxHashMap::default(),
            airbase_gone: FxHashMap::default(),
            slot_info: FxHashMap::default(),
            used_pad_templates: FxHashSet::default(),
            global_pad_templates: FxHashSet::default(),
            force_to_spectators: BTreeMap::default(),
            units_able_to_move: IndexSet::default(),
            groups_with_move_missions: FxHashMap::default(),
            ground_fire: FxHashMap::default(),
            units_potentially_close_to_enemies: FxHashSet::default(),
            artillery_targeted: FxHashMap::default(),
            on_alert: FxHashMap::default(),
            production_by_side: FxHashMap::default(),
            actions_taken: FxHashMap::default(),
            actions_last_used: FxHashMap::default(),
            missile_ws3: FxHashMap::default(),
            clone_templates: FxHashMap::default(),
            nuclear_launched: false,
            arty_last_fired: FxHashMap::default(),
            arty_player_claim: FxHashMap::default(),
            delayspawnq: BTreeMap::default(),
            awacs_stn: 0o77777,
            fuel_fixed_templates: FxHashSet::default(),
            spawnq: VecDeque::default(),
            despawnq: VecDeque::default(),
            wrecks: BTreeMap::default(),
            carrier_linked_groups: FxHashMap::default(),
            sync_warehouse: Vec::default(),
            msgs: MsgQ::default(),
            logistics_stage: LogiStage::default(),
            victory: None,
            csar_flared: FxHashSet::default(),
            csar_moving: FxHashMap::default(),
            threat_notified: FxHashSet::default(),
            csar_notified: FxHashSet::default(),
            csar_last_renotify: FxHashMap::default(),
            csar_smoke_cooldown: FxHashMap::default(),
            supply_warned: FxHashMap::default(),
            capture_progress: FxHashMap::default(),
            last_owner_change: FxHashMap::default(),
            last_capture_debug: FxHashMap::default(),
            last_treasury_income: DateTime::<Utc>::default(),
            mission_hour: None,
            last_objective_fund: DateTime::<Utc>::default(),
            map_layer: MapLayer::default(),
            gci_tasks: Vec::new(),
            synthetic_templates: FxHashMap::default(),
            last_stand_state: None,
            last_stand_countdown_last: None,
            victory_countdown_last: None,
            pending_airbase_coalition: Vec::new(),
            spawn_failures: FxHashMap::default(),
            despawn_failures: FxHashMap::default(),
            launch_requests: FxHashMap::default(),
            ramp_watch: FxHashMap::default(),
            ramp_blocked: FxHashMap::default(),
            runway_hits: FxHashMap::default(),
            runway_closed: FxHashMap::default(),
            threat_spawn_check: FxHashMap::default(),
            last_markup_flash: None,
            pending_air_station: FxHashMap::default(),
            contributions: Default::default(),
            ramp_rejected: FxHashSet::default(),
            veterans: FxHashSet::default(),
            veterans_path: None,
            tasked: FxHashMap::default(),
            last_defender_marks: FxHashMap::default(),
            queued_drives: FxHashMap::default(),
            restart_notices: Vec::new(),
            last_under_attack_notif: FxHashMap::default(),
            carrier_repair_crates: FxHashMap::default(),
            ghost_ships: FxHashSet::default(),
            ghost_ship_sweep: None,
            carrier_lookouts: FxHashMap::default(),
            carriers_tended: None,
            emergency_repair_last: FxHashMap::default(),
            capture_total_secs: FxHashMap::default(),
            intel_db: IntelDatabase::default(),
            last_intel_decay: None,
            recon_sessions: FxHashMap::default(),
            recon_cooldown: FxHashMap::default(),
            intel_map_marks: FxHashMap::default(),
            ato_map_marks: FxHashMap::default(),
            ghosts: GhostTracker::default(),
        }
    }
}

/// F10 objective labels are re-issued whenever any displayed field changes, so
/// a raw per-second countdown would rewrite every label on every tick -- a real
/// contributor to F10 draw lag once several bases are repairing at once.
/// Quantising the countdown means a label redraws a handful of times a minute
/// instead of sixty, at no cost to how useful the number is to a player.
const ETA_BUCKET_SECS: i64 = 15;

/// How long a field stays closed to fixed-wing ground starts after the ramp
/// watch removed a stuck flight from it (`Ephemeral::ramp_blocked`).
/// How long a gone airbase's warehouse syncs are skipped before one retry.
const AIRBASE_GONE_RETRY_MIN: i64 = 10;

pub(super) const RAMP_BLOCK_SECS: i64 = 30 * 60;

/// How long a shot down AI flight is left to DCS: enough to fall from high
/// altitude and burn for a while. See `Ephemeral::push_wreck`.
const WRECK_SECS: i64 = 180;

/// How long after dying or ejecting a pilot is moved to spectators, which
/// takes their aircraft out of the world.
const DEATH_SPECTATE_SECS: i64 = 20;

/// Whether an objective of this kind is meant to have a DCS airbase a flight
/// can start from: an airfield, a FARP or FOB pad, or a carrier deck. Hubs,
/// factories, ports, SAM sites and command centres are only trigger zones, so
/// a flight launched from one air-starts by design rather than by fault.
fn kind_has_dcs_airfield(kind: &ObjectiveKind) -> bool {
    match kind {
        ObjectiveKind::Airbase
        | ObjectiveKind::Fob
        | ObjectiveKind::Farp { .. }
        | ObjectiveKind::CarrierGroup { .. } => true,
        ObjectiveKind::Logistics
        | ObjectiveKind::NavalBase
        | ObjectiveKind::Factory { .. }
        | ObjectiveKind::SpecialSamSite
        | ObjectiveKind::CommandCenter => false,
    }
}

fn bucket_eta(secs: i64) -> i64 {
    if secs <= 0 {
        return 0;
    }
    ((secs + ETA_BUCKET_SECS - 1) / ETA_BUCKET_SECS) * ETA_BUCKET_SECS
}

fn bucket_pct(pct: u8) -> u8 {
    (pct / 5) * 5
}

/// Ground "vehicles" that are really fixed structures. DCS 2.9.30 crashes
/// the server outright (woCar::initObject via woCar::setColumn, a null read)
/// when one of these is unit 1 of a vehicle group: the column has no usable
/// leader. Further back in a column they are fine, which is how the missions
/// that work place them. The Vector Strike Modern logistics templates led
/// with an FPS-117 Dome and its neutral blocks were lone armed houses, and
/// the server could not load the mission at all.
const NO_LEAD_TYPES: &[&str] = &["FPS-117 Dome", "houseA_arm", "house1arm", "house2arm"];

enum Lead {
    /// Unit 1 is a vehicle that can lead a column.
    Ok,
    /// A fixed structure led; the units were reordered so a vehicle leads.
    Reordered,
    /// Every unit is a fixed structure, so nothing can lead the column.
    OnlyFixed,
}

/// Make sure no `NO_LEAD_TYPES` unit leads a vehicle group's `units` table:
/// move them behind the vehicles, keeping both sets in their original order.
/// Only renumbers the units table, so names, positions and ids are untouched.
fn keep_fixed_structures_out_of_lead(units: &LuaTable) -> Result<Lead> {
    let n = units.raw_len();
    if n == 0 {
        return Ok(Lead::Ok);
    }
    let mut all: Vec<LuaTable> =
        (1..=n).map(|i| units.raw_get(i)).collect::<LuaResult<_>>()?;
    let fixed = |t: &LuaTable| {
        t.raw_get::<std::string::String>("type")
            .map(|typ| NO_LEAD_TYPES.contains(&typ.as_str()))
            .unwrap_or(false)
    };
    if !fixed(&all[0]) {
        return Ok(Lead::Ok);
    }
    if all.iter().all(fixed) {
        return Ok(Lead::OnlyFixed);
    }
    all.sort_by_key(|t| fixed(t));
    for (i, t) in all.into_iter().enumerate() {
        units.raw_set(i + 1, t)?;
    }
    Ok(Lead::Reordered)
}

impl Ephemeral {
    /// Campaign time now, see `crate::clock`.
    pub fn now(&self) -> DateTime<Utc> {
        self.clock.now()
    }

    /// Where `side`'s convoys, cargo flights, supply ships and helo missions
    /// are headed.
    pub(crate) fn transport_destinations(
        &self,
        side: Side,
    ) -> impl Iterator<Item = ObjectiveId> + '_ {
        self.active_convoys
            .values()
            .filter(move |c| c.side == side)
            .map(|c| c.destination)
            .chain(
                self.active_air_routes
                    .values()
                    .filter(move |r| r.side == side)
                    .map(|r| r.destination),
            )
            .chain(
                self.active_sea_routes
                    .values()
                    .filter(move |r| r.side == side)
                    .map(|r| r.destination),
            )
            .chain(
                self.active_helo_missions
                    .values()
                    .filter(move |m| m.side == side)
                    .map(|m| m.destination),
            )
    }

    /// A transport has ended; if the theatre HQ is following it, tell it how.
    pub(super) fn note_transport_outcome(&mut self, id: &str, delivered: bool) {
        if self.hq_watch.remove(id) {
            self.hq_outcomes.insert(id.into(), delivered);
        }
    }

    /// Write the veterans list in the background.
    pub(super) fn save_veterans(&self) {
        if let Some(path) = &self.veterans_path {
            self.do_bg(Task::SaveVeterans(
                path.clone(),
                self.veterans.iter().copied().collect(),
            ));
        }
    }

    fn do_bg(&self, task: Task) {
        if let Some(to_bg) = &self.to_bg {
            match to_bg.send(task) {
                Ok(()) => (),
                Err(e) => log::error!("background thread is dead, task dropped: {e}"),
            }
        }
    }

    pub fn stat(&self, stat: Stat) {
        let c = super::player::Contribution::of(&stat);
        if !c.is_empty() {
            self.contributions.borrow_mut().extend(c);
        }
        self.do_bg(Task::Stat(stat))
    }

    pub fn get_slot_info(&self, slot: &SlotId) -> Option<&SlotInfo> {
        self.slot_info.get(slot)
    }

    /// The live DCS airbase an objective launches ground-starting flights
    /// from, or `None` if it can't provide one.
    ///
    /// Two steps, and both are needed: the load-time `airbase_by_oid`
    /// registration, then a name match against a live DCS airbase, because
    /// bflib names Airbase-kind objectives after the field and a zone overlap
    /// can leave `airbase_by_oid` keyed to a neighbouring SAM / command-center
    /// objective instead.
    ///
    /// Every caller that needs a parking start goes through here -- the spawn
    /// path that builds the start and the dispatch paths that pick a launch
    /// field -- so a field can't pass the dispatch check and then fail at
    /// spawn time, which just air-starts the flight.
    pub fn resolve_airbase(
        &self,
        lua: MizLua,
        persisted: &Persisted,
        oid: &ObjectiveId,
    ) -> Option<Airbase> {
        self.airbase_by_oid
            .get(oid)
            .and_then(|abid| Airbase::get_instance(lua, abid).ok())
            .filter(|ab| ab.is_exist().unwrap_or(false))
            .or_else(|| {
                persisted.objectives.get(oid).and_then(|o| {
                    Airbase::get_by_name(lua, dcso3::String::from(o.name.as_str()))
                        .ok()
                        .filter(|ab| ab.is_exist().unwrap_or(false))
                })
            })
    }

    /// Where on objective `oid`'s DCS airbase a flight would start, and how
    /// many free spots there this airframe can actually take -- the same
    /// resolver and the same spot filter `spawn_group` builds the parking
    /// start from, so a field that passes here really puts the flight on the
    /// ramp. `None` when no live airbase resolves at all.
    pub(super) fn usable_parking(
        &self,
        lua: MizLua,
        persisted: &Persisted,
        oid: &ObjectiveId,
        helicopter: bool,
        heavy: bool,
    ) -> Option<(Vector2, usize)> {
        let ab = self.resolve_airbase(lua, persisted, oid)?;
        let p = ab.get_point().ok()?;
        let n = ab
            .get_parking_spots(true)
            .map(|spots| {
                spots
                    .iter()
                    .filter(|s| s.usable_by(helicopter))
                    .filter(|s| {
                        !heavy || s.term_type == dcso3::airbase::term_type::OPEN_BIG
                    })
                    .count()
            })
            .unwrap_or(0);
        Some((Vector2::new(p.0.x, p.0.z), n))
    }

    /// Until when `oid`'s runway is closed by bomb damage, if it is now.
    pub(crate) fn runway_closed_until(&self, oid: &ObjectiveId) -> Option<DateTime<Utc>> {
        self.runway_closed.get(oid).copied().filter(|t| *t > self.now())
    }

    /// A bomb hit `oid`'s runway at `now`; `logi` is the field's logistics.
    /// Returns when it is closed until, if this hit closed it.
    pub(crate) fn note_runway_hit(
        &mut self,
        oid: ObjectiveId,
        now: DateTime<Utc>,
        logi: u8,
    ) -> Option<DateTime<Utc>> {
        let cfg = self.cfg.runway_damage.clone()?;
        if self.runway_closed_until(&oid).is_some() {
            return None;
        }
        let hits = self.runway_hits.entry(oid).or_default();
        if !crate::runway::record_hit(hits, now, &cfg) {
            return None;
        }
        hits.clear();
        let until = now + crate::runway::closed_for(&cfg, logi);
        self.runway_closed.insert(oid, until);
        Some(until)
    }

    /// Whether the ramp watch removed a stuck flight from `oid` within the
    /// last `RAMP_BLOCK_SECS` (see `ramp_blocked`).
    pub(super) fn ramp_blocked(&self, oid: &ObjectiveId) -> bool {
        self.ramp_blocked
            .get(oid)
            .is_some_and(|t| self.now() - *t < chrono::Duration::seconds(RAMP_BLOCK_SECS))
    }

    /// Once a second: flash the F10 icon of every base under attack
    /// (threatened) or being captured, and stop when it is clear.
    pub(super) fn flash_objective_markup(
        &mut self,
        persisted: &Persisted,
        now: DateTime<Utc>,
    ) {
        if self
            .last_markup_flash
            .is_some_and(|t| now - t < chrono::Duration::milliseconds(1000))
        {
            return;
        }
        self.last_markup_flash = Some(now);
        let capturing = &self.capture_progress;
        let msgs = &mut self.msgs;
        for (oid, mk) in self.objective_markup.iter_mut() {
            let Some(obj) = persisted.objectives.get(oid) else { continue };
            mk.set_flash(obj, obj.threatened || capturing.contains_key(oid), msgs);
        }
    }

    pub fn get_airbase_by_oid(&self, oid: &ObjectiveId) -> Option<&DcsOid<ClassAirbase>> {
        self.airbase_by_oid.get(oid)
    }

    /// Logistics-relevant scenery buildings (warehouses, depots, fuel, storage)
    /// still standing at `oid`, sorted by label for stable ordering (used by
    /// JTAC to cycle through them as designatable/callable targets).
    /// How many logistics buildings the scenery scan found at `oid`, standing
    /// or not (0 = the map has none there).
    pub fn scenery_total_at(&self, oid: &ObjectiveId) -> u32 {
        self.scenery_total_by_objective.get(oid).copied().unwrap_or(0)
    }

    pub fn scenery_at_objective(
        &self,
        oid: ObjectiveId,
    ) -> SmallVec<[(DcsOid<ClassObject>, CompactString); 8]> {
        let mut v: SmallVec<[(DcsOid<ClassObject>, CompactString); 8]> = self
            .tracked_scenery
            .iter()
            .filter(|(_, ts)| ts.objective == oid)
            .map(|(id, ts)| (id.clone(), CompactString::from(ts.label.as_str())))
            .collect();
        v.sort_by(|a, b| a.1.cmp(&b.1));
        v
    }

    /// Is this tracked logistics building still standing? Destroyed ones are
    /// dropped by `Db::check_scenery_buildings`.
    pub fn scenery_standing(&self, id: &DcsOid<ClassObject>) -> bool {
        self.tracked_scenery.contains_key(id)
    }

    pub fn get_slot_info_by_miz_gid(
        &self,
        gid: &miz::GroupId,
    ) -> Option<(SlotId, &SlotInfo)> {
        self.slot_by_miz_gid
            .get(gid)
            .and_then(|sl| self.slot_info.get(sl).map(|s| (*sl, s)))
    }

    /// Capture progress (0-100) for an objective currently being captured,
    /// or None if it isn't. capture_time_secs == 0 means instant capture --
    /// no meaningful bar to show there.
    fn capture_pct_for(&self, oid: &ObjectiveId) -> Option<u8> {
        let (_, start, _) = self.capture_progress.get(oid)?;
        // The capture tick records what this capture really needs (squads,
        // population scaling); before its first tick fall back to the base.
        // Missing campaign_events still means the default 180s, not instant.
        let total = match self.capture_total_secs.get(oid) {
            Some(t) => (*t).max(0) as u32,
            None => {
                self.cfg.campaign_events.as_ref().map_or(180, |c| c.capture_time_secs)
            }
        };
        if total == 0 {
            return None;
        }
        let elapsed = (self.now() - *start).num_seconds().max(0);
        Some(((elapsed as f64 / total as f64) * 100.0).clamp(0.0, 100.0) as u8)
    }

    /// Repair progress (0-100) and estimated seconds remaining for an
    /// objective currently mid-repair, or None if it isn't actively
    /// progressing toward a repair completion.
    ///
    /// Carriers have a single timed repair operation (repair_start_time +
    /// carrier.repair_time). Regular objectives repair a group each time
    /// `now - repair_clock_start()` reaches `repair_time / logi_fraction`
    /// (see `maybe_do_repairs`/`repair_objective`) -- the clock only moves
    /// when something actually changes (combat, crate delivery, scenery
    /// loss) or an enemy shows up, so during a quiet stretch this is just as
    /// much a clean countdown as the carrier's is.
    /// Consolidation progress for a base still in its post-capture hold, as
    /// (percent, seconds remaining), bucketed like `repair_pct_for`.
    fn hold_pct_for(&self, obj: &Objective) -> Option<(u8, i64)> {
        obj.capture_hold_pct(self.cfg.capture_consolidation_secs)
            .map(|(pct, secs)| (bucket_pct(pct), bucket_eta(secs)))
    }

    fn repair_pct_for(
        &self,
        persisted: &Persisted,
        obj: &Objective,
    ) -> Option<(u8, i64)> {
        if let ObjectiveKind::CarrierGroup { repair_start_time: Some(start), .. } =
            &obj.kind
        {
            let total =
                self.cfg.carrier.as_ref().map(|c| c.repair_time).unwrap_or(600) as f64;
            if total <= 0.0 {
                return None;
            }
            let elapsed = (self.now() - *start).num_seconds().max(0) as f64;
            let pct = ((elapsed / total) * 100.0).clamp(0.0, 100.0) as u8;
            return Some((
                bucket_pct(pct),
                bucket_eta((total - elapsed).max(0.0) as i64),
            ));
        }
        // Match maybe_do_repairs: a threatened / actively-contested objective
        // does not auto-repair, so don't show a phantom repair ETA. (A merely
        // capturable base does still repair -- burning supply -- so its ETA is
        // real and worth showing.)
        if obj.threatened || self.capture_progress.contains_key(&obj.id) {
            return None;
        }
        if obj.health < 100 && obj.logi > 0 {
            let speed = super::balance::repair_speed_mult(self, persisted, obj.owner);
            let total = super::balance::repair_pulse_secs(&self.cfg, obj, speed);
            if !total.is_finite() || total <= 0.0 {
                return None;
            }
            let elapsed =
                (self.now() - obj.repair_clock_start()).num_seconds().max(0) as f64;
            // A working repair resets last_change_ts each tick it fires, so a
            // real countdown never sits past `total`. If elapsed has run well
            // past it, the repair is blocked (contested, no revivable groups,
            // ...) -- show nothing rather than a frozen "100% (ETA 0s)".
            if elapsed >= total {
                return None;
            }
            let pct = ((elapsed / total) * 100.0).clamp(0.0, 100.0) as u8;
            return Some((
                bucket_pct(pct),
                bucket_eta((total - elapsed).max(0.0) as i64),
            ));
        }
        None
    }

    pub fn create_objective_markup(&mut self, persisted: &Persisted, obj: &Objective) {
        // Special SAM sites used to get no markup at all, on the grounds that
        // their position is classified -- but that hid them from the coalition
        // that owns them as well, so a side could not see its own SAM coverage.
        // They are drawn for their owner only now; see `draw_spec` in
        // `ObjectiveMarkup::new`.
        if let Some(mk) = self.objective_markup.remove(&obj.id) {
            mk.remove(&mut self.msgs);
        }
        let capture_pct = self.capture_pct_for(&obj.id);
        let repair_pct = self.repair_pct_for(persisted, obj);
        let hold_pct = self.hold_pct_for(obj);
        self.objective_markup.insert(
            obj.id,
            ObjectiveMarkup::new(
                &self.cfg,
                &mut self.msgs,
                obj,
                persisted,
                capture_pct,
                repair_pct,
                hold_pct,
            ),
        );
    }

    pub fn update_objective_markup(
        &mut self,
        persisted: &Persisted,
        obj: &Objective,
        moved: &[ObjectiveId],
    ) {
        let capture_pct = self.capture_pct_for(&obj.id);
        let repair_pct = self.repair_pct_for(persisted, obj);
        let hold_pct = self.hold_pct_for(obj);
        // Owner-only markup (carrier groups, special SAM sites) has its side
        // filter fixed when the marks are created, and `update` cannot change
        // it -- it only recolours and retexts existing MarkIds. So one that
        // changes hands has to be torn down and redrawn, or it stays visible to
        // the side that just lost it and invisible to the side that took it.
        if (matches!(obj.kind, ObjectiveKind::CarrierGroup { .. })
            || obj.kind.is_special_sam_site())
            && self
                .objective_markup
                .get(&obj.id)
                .map(|mk| mk.side != obj.owner)
                .unwrap_or(false)
            && let Some(mk) = self.objective_markup.remove(&obj.id)
        {
            mk.remove(&mut self.msgs);
        }
        match self.objective_markup.entry(obj.id) {
            Entry::Occupied(mut e) => e.get_mut().update(
                persisted,
                &mut self.msgs,
                obj,
                moved,
                capture_pct,
                repair_pct,
                hold_pct,
            ),
            Entry::Vacant(e) => {
                e.insert(ObjectiveMarkup::new(
                    &self.cfg,
                    &mut self.msgs,
                    obj,
                    persisted,
                    capture_pct,
                    repair_pct,
                    hold_pct,
                ));
            }
        }
    }

    pub fn remove_objective_markup(&mut self, oid: &ObjectiveId) {
        if let Some(mk) = self.objective_markup.remove(oid) {
            mk.remove(&mut self.msgs)
        }
    }

    /// Perform a full diff-based update of the F10 map layer.  Call this from
    /// the slow tick in lib.rs (every ~5 seconds).
    pub fn update_map_layer(&mut self, persisted: &Persisted, now: DateTime<Utc>) {
        let convoys = &self.active_convoys;
        let air = &self.active_air_routes;
        let sea = &self.active_sea_routes;
        let csar_capture_mins =
            self.cfg.csar.as_ref().map(|c| c.capture_timer).unwrap_or(0);
        self.map_layer.update_all(
            persisted,
            convoys,
            air,
            sea,
            csar_capture_mins,
            now,
            &mut self.msgs,
        );
    }

    /// Draw a fire-mission overlay on the F10 map.  Replaces the inline
    /// `circle_to_all` call in `db/actions.rs`.
    pub fn on_fire_mission(
        &mut self,
        gun_pos: dcso3::Vector2,
        target_pos: dcso3::Vector2,
        radius_m: f64,
        gun_count: u32,
        side: dcso3::coalition::Side,
        now: DateTime<Utc>,
    ) {
        self.map_layer.on_fire_mission(
            gun_pos,
            target_pos,
            radius_m,
            gun_count,
            side,
            now,
            &mut self.msgs,
        );
    }

    /// Remove all F10 map layer marks (e.g. on mission reset).
    pub fn remove_map_layer(&mut self) {
        self.map_layer.remove_all(&mut self.msgs);
        self.recon_sessions.clear();
    }

    pub fn tick_intel_decay(&mut self, now: DateTime<Utc>) {
        // The intel contact pipeline is shared by the ELINT/SIGINT system and
        // the player Recon Pass -- run decay/marks if either is configured.
        let elint_cfg = match self.cfg.elint.as_ref() {
            Some(c) => c.clone(),
            None if self.cfg.player_recon.is_some() => {
                bfprotocols::cfg::ElintConfig::default()
            }
            None => return,
        };
        // Real elapsed seconds, clamped: the first tick after load (or after
        // a long stall) must not delete the whole picture in one step.
        let dt = match self.last_intel_decay {
            Some(last) => {
                ((now - last).num_milliseconds() as f64 / 1000.).clamp(0., 120.)
            }
            None => 0.,
        };
        self.last_intel_decay = Some(now);
        let (updated, mut removed) = self.intel_db.tick_decay(&elint_cfg, now, dt);
        // Contacts the per-side cap evicted since the last pass still own
        // marks on the map; they come out here rather than being stranded.
        removed.append(&mut std::mem::take(&mut self.intel_db.orphaned_marks));
        for (shape, pin, ring) in removed {
            self.map_layer.remove_intel_contact_marks(shape, pin, ring, &mut self.msgs);
        }
        let ids = updated;
        for id in ids {
            if let Some(contact) = self.intel_db.contacts.get_mut(&id) {
                self.map_layer.update_intel_contact_mark(
                    contact,
                    &elint_cfg,
                    &mut self.msgs,
                );
            }
        }
    }

    pub fn on_recon_result(
        &mut self,
        target_pos: dcso3::Vector2,
        scan_radius_m: f64,
        unit_count: usize,
        side: dcso3::coalition::Side,
        now: DateTime<Utc>,
    ) {
        self.map_layer.on_recon_result(
            target_pos,
            scan_radius_m,
            unit_count,
            side,
            now,
            &mut self.msgs,
        );
    }

    pub fn on_objective_threatened(
        &mut self,
        obj_pos: dcso3::Vector2,
        side: dcso3::coalition::Side,
        obj_name: &str,
        now: DateTime<Utc>,
    ) {
        self.map_layer.on_objective_threatened(
            obj_pos,
            side,
            obj_name,
            now,
            &mut self.msgs,
        );
    }

    pub fn on_objective_under_attack(
        &mut self,
        obj_pos: dcso3::Vector2,
        side: dcso3::coalition::Side,
        obj_name: &str,
        ttl_secs: i64,
        now: DateTime<Utc>,
    ) {
        self.map_layer.on_objective_under_attack(
            obj_pos,
            side,
            obj_name,
            ttl_secs,
            now,
            &mut self.msgs,
        );
    }

    pub fn push_sync_warehouse(&mut self, oid: ObjectiveId, vehicle: Vehicle) {
        self.sync_warehouse.push((oid, vehicle));
    }

    pub fn warehouses_to_sync(&mut self) -> Vec<(ObjectiveId, Vehicle)> {
        mem::take(&mut self.sync_warehouse)
    }

    pub fn push_despawn(&mut self, gid: GroupId, ds: Despawn) {
        let mut queued_spawn = false;
        self.spawnq.retain(|sp_gid| {
            let qs = &gid == sp_gid;
            queued_spawn |= qs;
            !qs
        });
        let e = (gid, ds);
        if !queued_spawn && !self.despawnq.contains(&e) {
            self.despawnq.push_back(e)
        }
    }

    /// `push_despawn` for a group known to be live in DCS: a spawn still
    /// queued for it (a repair) is dropped, but the despawn goes ahead, where
    /// `push_despawn` would take the two to cancel out and leave the live
    /// group standing.
    pub fn push_despawn_live(&mut self, gid: GroupId, ds: Despawn) {
        self.spawnq.retain(|sp_gid| sp_gid != &gid);
        let e = (gid, ds);
        if !self.despawnq.contains(&e) {
            self.despawnq.push_back(e)
        }
    }

    /// The last aircraft of an AI flight was shot down, and its group is gone
    /// from the db. DCS keeps the falling aircraft, its fire and its wreck
    /// only as long as nobody destroys the group, and despawning it at once
    /// made the aircraft blink out of the sky the moment it was hit. Leave it
    /// alone and clear up after `WRECK_SECS`, for the airframe that never
    /// comes down (the crew ejected and it flies on).
    pub(super) fn push_wreck(&mut self, gid: GroupId, name: std::string::String) {
        let queued = self.spawnq.len();
        self.spawnq.retain(|sp_gid| sp_gid != &gid);
        if self.spawnq.len() != queued {
            return; // never made it into DCS
        }
        if let Some(id) = self.object_id_by_gid.remove(&gid) {
            self.gid_by_object_id.remove(&id);
        }
        let at = self.now() + chrono::Duration::seconds(WRECK_SECS);
        self.wrecks.entry(at).or_default().push((gid, name));
    }

    /// Queue the wrecks whose time is up for despawning.
    fn clear_wrecks(&mut self, now: DateTime<Utc>) {
        while let Some((at, _)) = self.wrecks.first_key_value() {
            if now < *at {
                break;
            }
            if let Some((_, wrecks)) = self.wrecks.pop_first() {
                for (gid, name) in wrecks {
                    self.push_despawn(gid, Despawn::GroupByName(name));
                }
            }
        }
    }

    pub fn push_spawn(&mut self, gid: GroupId) {
        let mut queued_despawn = false;
        self.despawnq.retain(|(ds_gid, _)| {
            let qs = &gid == ds_gid;
            queued_despawn |= qs;
            !qs
        });
        if !queued_despawn && !self.spawnq.contains(&gid) {
            self.spawnq.push_back(gid)
        }
    }

    pub fn spawnq_len(&self) -> usize {
        self.spawnq.len()
    }

    /// Every group with a spawn, delayed spawn or despawn still queued: in
    /// between states, so not yet expected to match what DCS has.
    pub(super) fn spawn_pending_gids(&self) -> FxHashSet<GroupId> {
        let mut s: FxHashSet<GroupId> = self.spawnq.iter().copied().collect();
        s.extend(self.despawnq.iter().map(|(gid, _)| *gid));
        s.extend(self.delayspawnq.values().flat_map(|gids| gids.iter().copied()));
        s
    }

    pub fn process_spawn_queue(
        &mut self,
        perf: &mut PerfInner,
        persisted: &Persisted,
        now: DateTime<Utc>,
        idx: &MizIndex,
        spctx: &SpawnCtx,
    ) -> Result<()> {
        let mut delayed: SmallVec<[GroupId; 16]> = smallvec![];
        while let Some((at, gids)) = self.delayspawnq.first_key_value() {
            if now < *at {
                break;
            } else {
                for gid in gids {
                    delayed.push(*gid);
                }
                let at = *at;
                self.delayspawnq.remove(&at);
            }
        }
        for gid in delayed {
            self.push_spawn(gid)
        }
        self.clear_wrecks(now);
        // Both ride this pass because it is the per-tick hook that has a Lua
        // handle and runs whether or not anything is queued.
        self.apply_airbase_coalitions(spctx.lua());
        self.flush_restart_notices(now);
        // A failed spawn or despawn used to be popped and dropped by the `?`:
        // the spawn left a group in the db that never existed in DCS (a ghost
        // that still counted toward health and capture), the despawn left a
        // live DCS group the db no longer tracked. Both are retried a few
        // times from the back of their queue first, then given up on loudly.
        const MAX_ATTEMPTS: u8 = 3;
        let st = Utc::now();
        let dlen = self.despawnq.len();
        for _ in 0..if dlen > 0 { max(1, dlen >> 4) } else { 0 } {
            if let Some((gid, despawn)) = self.despawnq.pop_front() {
                // Always clean up gid tracking (delete_group may have already
                // removed the group from persisted, but object_id_by_gid still
                // needs cleanup)
                if let Some(id) = self.object_id_by_gid.remove(&gid) {
                    self.gid_by_object_id.remove(&id);
                }
                if let Some(group) = persisted.groups.get(&gid) {
                    for uid in &group.units {
                        self.units_able_to_move.swap_remove(uid);
                        self.units_potentially_close_to_enemies.remove(uid);
                        if let Some(id) = self.object_id_by_uid.remove(uid) {
                            self.uid_by_object_id.remove(&id);
                        }
                    }
                }
                match spctx.despawn(perf, despawn.clone()) {
                    Ok(()) => {
                        self.despawn_failures.remove(&gid);
                    }
                    Err(e) => {
                        let n = self.despawn_failures.entry(gid).or_default();
                        *n = n.saturating_add(1);
                        if *n < MAX_ATTEMPTS {
                            warn!(
                                "despawn of {gid} failed (attempt {n}), retrying: {e:?}"
                            );
                            self.despawnq.push_back((gid, despawn));
                        } else {
                            error!("despawn of {gid} failed {n} times, giving up: {e:?}");
                            self.despawn_failures.remove(&gid);
                        }
                    }
                }
            }
        }
        // Spawns get their own budget on every tick. This used to be an
        // `else` of the despawn branch, so a steady trickle of despawns (unit
        // culling, convoys arriving) could hold every queued spawn back for as
        // long as it kept coming.
        //
        // `slen >> 4` is a queue-depth budget, and on its own it is a
        // frame-time hazard: a mass spawn makes it ten groups, and one
        // `Coalition.addGroup` measured 534ms at the 99.9th on the live
        // server -- ten of those in a single DCS frame is a multi-second
        // freeze for everyone on the server. DCS's cost per group is not
        // something bflib can lower, but how many of them land in one
        // frame is. Stop at a frame's worth and take the rest next tick;
        // at 1Hz a deep queue still drains in seconds. Always at least
        // one, so the queue cannot stall however slow a single spawn is.
        const SPAWN_BUDGET: chrono::Duration = chrono::Duration::milliseconds(15);
        let slen = self.spawnq.len();
        for i in 0..if slen > 0 { max(1, slen >> 4) } else { 0 } {
            if i > 0 && Utc::now() - st > SPAWN_BUDGET {
                break;
            }
            let Some(gid) = self.spawnq.pop_front() else { break };
            // Deleted while it sat in the queue: nothing to spawn.
            let Some(group) = persisted.groups.get(&gid) else {
                self.spawn_failures.remove(&gid);
                self.queued_drives.remove(&gid);
                continue;
            };
            let mission = match self.queued_drives.get(&gid) {
                Some(drive) => drive.mission(spctx.lua()),
                None => vec![],
            };
            match self.spawn_group(perf, persisted, idx, spctx, group, mission) {
                Ok(_) => {
                    self.spawn_failures.remove(&gid);
                    self.queued_drives.remove(&gid);
                }
                Err(e) => {
                    let n = self.spawn_failures.entry(gid).or_default();
                    *n = n.saturating_add(1);
                    if *n < MAX_ATTEMPTS {
                        warn!("spawn of {gid} failed (attempt {n}), retrying: {e:?}");
                        self.spawnq.push_back(gid);
                    } else {
                        error!(
                            "spawn of {gid} ({}) failed {n} times, giving up -- it stays in \
                             the db unspawned until something queues it again: {e:?}",
                            group.name
                        );
                        self.spawn_failures.remove(&gid);
                        self.queued_drives.remove(&gid);
                    }
                }
            }
        }
        Ok(())
    }

    /// Hand an objective's DCS airfield to `side` on the next spawn-queue
    /// pass. For paths that change ownership without a Lua handle; see
    /// `Db::finish_neutralisation`.
    pub(super) fn queue_airbase_coalition(&mut self, oid: ObjectiveId, side: Side) {
        self.pending_airbase_coalition.retain(|(o, _)| *o != oid);
        self.pending_airbase_coalition.push((oid, side));
    }

    fn apply_airbase_coalitions(&mut self, lua: MizLua) {
        for (oid, side) in mem::take(&mut self.pending_airbase_coalition) {
            // Not every objective has an airfield (zone-only FOBs, command
            // centers); that is normal, not an error.
            let Some(abid) = self.airbase_by_oid.get(&oid) else { continue };
            if let Err(e) = Airbase::get_instance(lua, abid)
                .context("getting airbase")
                .and_then(|ab| ab.set_coalition(side).context("setting coalition"))
            {
                error!("could not hand the airfield at {oid} to {side:?}: {e:?}");
            }
        }
    }

    /// Announce `msg` to `side` once, `delay` after now. For news decided
    /// during a mission load, when nobody is connected yet to see a panel.
    pub(super) fn queue_restart_notice(
        &mut self,
        delay: chrono::Duration,
        side: Side,
        msg: CompactString,
    ) {
        self.restart_notices.push((self.now() + delay, side, msg));
    }

    /// Deliver the restart notices that have come due.
    pub(super) fn flush_restart_notices(&mut self, now: DateTime<Utc>) {
        if self.restart_notices.is_empty() {
            return;
        }
        let (due, rest): (Vec<_>, Vec<_>) = mem::take(&mut self.restart_notices)
            .into_iter()
            .partition(|(at, _, _)| *at <= now);
        self.restart_notices = rest;
        for (_, side, msg) in due {
            self.msgs.panel_to_side(30, false, side, msg);
        }
    }

    pub fn take_pad_template(&mut self, side: Side, name: &String) -> Option<String> {
        self.deployable_idx.get(&side).and_then(|idx| {
            if let Some(templates) = idx.pad_templates.get(name) {
                for pad in templates {
                    if self.used_pad_templates.insert(pad.clone()) {
                        return Some(pad.clone());
                    }
                }
            }
            None
        })
    }

    pub fn return_pad_template(&mut self, pad: &str) {
        self.used_pad_templates.remove(pad);
    }

    pub fn set_pad_template_used(&mut self, pad: String) {
        self.used_pad_templates.insert(pad);
    }

    pub fn msgs(&mut self) -> &mut MsgQ {
        &mut self.msgs
    }

    /// Read-only access, for the cockpit panel's message feed.
    pub fn msgs_ref(&self) -> &MsgQ {
        &self.msgs
    }

    pub fn map_layer_and_msgs(&mut self) -> (&mut MapLayer, &mut MsgQ) {
        (&mut self.map_layer, &mut self.msgs)
    }

    #[allow(clippy::type_complexity)]
    pub fn intel_marks_and_msgs(
        &mut self,
    ) -> (
        &mut FxHashMap<std::string::String, SmallVec<[dcso3::trigger::MarkId; 4]>>,
        &mut MsgQ,
    ) {
        (&mut self.intel_map_marks, &mut self.msgs)
    }

    pub fn ato_marks_and_msgs(
        &mut self,
    ) -> (
        &mut FxHashMap<std::string::String, SmallVec<[dcso3::trigger::MarkId; 4]>>,
        &mut MsgQ,
    ) {
        (&mut self.ato_map_marks, &mut self.msgs)
    }

    pub fn get_uid_by_object_id(&self, id: &DcsOid<ClassUnit>) -> Option<&UnitId> {
        self.uid_by_object_id.get(id)
    }

    pub fn get_object_id_by_uid(&self, id: &UnitId) -> Option<&DcsOid<ClassUnit>> {
        self.object_id_by_uid.get(id)
    }

    pub fn get_slot_by_object_id(&self, id: &DcsOid<ClassUnit>) -> Option<&SlotId> {
        self.slot_by_object_id.get(id)
    }

    /// True while `oid`'s airbase was found gone less than
    /// `AIRBASE_GONE_RETRY` ago; after that one sync tries it again.
    pub(super) fn airbase_gone_recently(
        &self,
        oid: &ObjectiveId,
        now: DateTime<Utc>,
    ) -> bool {
        self.airbase_gone
            .get(oid)
            .is_some_and(|t| now - *t < chrono::Duration::minutes(AIRBASE_GONE_RETRY_MIN))
    }

    /// The Combined Arms player driving `id`, and their commander slot.
    pub fn ca_driver(&self, id: &DcsOid<ClassUnit>) -> Option<&(Ucid, SlotId)> {
        self.ca_drivers.get(id)
    }

    pub fn get_object_id_by_slot(&self, id: &SlotId) -> Option<&DcsOid<ClassUnit>> {
        self.object_id_by_slot.get(id)
    }

    pub fn logistics_stage(&self) -> &LogiStage {
        &self.logistics_stage
    }

    fn index_deployables_for_side(
        &mut self,
        miz: &Miz,
        mizidx: &MizIndex,
        side: Side,
        repair_crate: Crate,
        whcfg: &Option<WarehouseConfig>,
        points: bool,
        deployables: &[Deployable],
    ) -> Result<()> {
        let idx = Arc::make_mut(self.deployable_idx.entry(side).or_default());
        idx.crates_by_name.insert(repair_crate.name.clone(), repair_crate);
        if let Some(whcfg) = whcfg.as_ref() {
            // Register fuel transfer crate
            if let Some(fuel_cr) = whcfg.supply_transfer_fuel_crate.get(&side) {
                match idx.crates_by_name.entry(fuel_cr.name.clone()) {
                    Entry::Occupied(_) => {
                        bail!("multiple {} crates for side {side}", fuel_cr.name)
                    }
                    Entry::Vacant(e) => {
                        e.insert(fuel_cr.clone());
                    }
                }
            }
            // Register the split supply crates
            for sc in whcfg.supply_crates.get(&side).into_iter().flatten() {
                match idx.crates_by_name.entry(sc.crate_def.name.clone()) {
                    Entry::Occupied(_) => {
                        bail!("multiple {} crates for side {side}", sc.crate_def.name)
                    }
                    Entry::Vacant(e) => {
                        e.insert(sc.crate_def.clone());
                    }
                }
            }
            // Register weapons transfer crate
            if let Some(weapons_cr) = whcfg.supply_transfer_weapons_crate.get(&side) {
                match idx.crates_by_name.entry(weapons_cr.name.clone()) {
                    Entry::Occupied(_) => {
                        bail!("multiple {} crates for side {side}", weapons_cr.name)
                    }
                    Entry::Vacant(e) => {
                        e.insert(weapons_cr.clone());
                    }
                }
            }
        }
        for dep in deployables.iter() {
            if let DeployableKind::Group { template } = &dep.kind {
                miz.get_group_by_name(mizidx, GroupKind::Any, side, template)?
                    .ok_or_else(|| {
                        anyhow!("missing deployable template {:?} {:?}", side, dep)
                    })?;
            }
            if !points && dep.cost > 0 {
                bail!("the points system is disabled, but {:?} costs points", dep.path)
            }
            let name = match dep.path.last() {
                None => bail!("deployable with empty path {:?}", dep),
                Some(name) => name,
            };
            match idx.deployables_by_name.entry(name.clone()) {
                Entry::Occupied(_) => bail!("deployable with duplicate name {name}"),
                Entry::Vacant(e) => e.insert(dep.clone()),
            };
            if let Some(rep) = dep.repair_crate.as_ref() {
                match idx.deployables_by_repair.entry(rep.name.clone()) {
                    Entry::Occupied(_) => {
                        bail!(
                            "multiple deployables use the same repair crate {}",
                            rep.name
                        )
                    }
                    Entry::Vacant(e) => {
                        if idx.deployables_by_crates.contains_key(&rep.name) {
                            bail!(
                                "deployable {} uses repair crate of {}",
                                idx.deployables_by_crates[&rep.name],
                                name
                            )
                        }
                        e.insert(name.clone())
                    }
                };
            }
            for cr in dep.crates.iter() {
                match idx.deployables_by_crates.entry(cr.name.clone()) {
                    Entry::Occupied(_) => {
                        bail!("multiple deployables use crate {}", cr.name)
                    }
                    Entry::Vacant(e) => {
                        if idx.deployables_by_repair.contains_key(&cr.name) {
                            bail!(
                                "deployable repair {} uses crate of {}",
                                idx.deployables_by_repair[&cr.name],
                                name
                            )
                        }
                        e.insert(name.clone())
                    }
                };
            }
            for c in dep.crates.iter().chain(dep.repair_crate.iter()) {
                match idx.crates_by_name.entry(c.name.clone()) {
                    Entry::Occupied(_) => bail!("duplicate crate name {}", c.name),
                    Entry::Vacant(e) => e.insert(c.clone()),
                };
            }
            if let DeployableKind::Objective(DeployableObjective {
                pad_templates,
                defenses_template,
                ammo_template,
                fuel_template,
                barracks_template,
                fat_cow,
            }) = &dep.kind
            {
                // A Fat Cow spawns the layout fat_cow::inject_templates wrote
                // into the mission, not the configured part templates.
                let parts: Vec<String> = match fat_cow {
                    None => defenses_template
                        .iter()
                        .chain(ammo_template.iter())
                        .chain(fuel_template.iter())
                        .chain(barracks_template.iter())
                        .cloned()
                        .collect(),
                    Some(_) => super::fat_cow::part_templates(side)?,
                };
                let mut names = FxHashSet::default();
                for name in parts.iter().chain(pad_templates.iter()) {
                    miz.get_group_by_name(mizidx, GroupKind::Any, side, name)?
                        .ok_or_else(|| {
                            anyhow!("missing farp template {:?} {:?}", side, name)
                        })?;
                    if !names.insert(name) {
                        bail!(
                            "deployables with logistics must use unique templates for each part {name} is reused"
                        )
                    }
                }
                for pad in pad_templates {
                    if !idx
                        .pad_templates
                        .entry(name.clone())
                        .or_default()
                        .insert(pad.clone())
                    {
                        bail!("{:?} has a duplicate pad template {pad}", dep)
                    }
                    if !self.global_pad_templates.insert(pad.clone()) {
                        bail!(
                            "pad template names must be globally unique {pad} is used more than once"
                        )
                    }
                    let gifo = miz
                        .get_group_by_name(mizidx, GroupKind::Any, side, pad)?
                        .ok_or_else(|| {
                            anyhow!("missing pad template {:?} {:?}", side, pad)
                        })?;
                    for unit in gifo.group.units()? {
                        let unit = unit?;
                        let uname = unit.name()?;
                        if &uname != pad {
                            bail!(
                                "pad template groups and units must be named the same thing {uname} != {pad}"
                            )
                        }
                    }
                }
                if dep.limit as usize > pad_templates.len() {
                    bail!(
                        "{:?} does not have enough pad templates {} are required {} are provided",
                        dep,
                        dep.limit,
                        pad_templates.len()
                    )
                }
            }
        }
        Ok(())
    }

    pub fn dirty(&mut self) {
        self.dirty = true
    }

    pub(super) fn take_dirty(&mut self) -> bool {
        let cur = self.dirty;
        self.dirty = false;
        cur
    }

    pub fn slot_instance_unit(&self, lua: MizLua, slot: &SlotId) -> Result<Unit> {
        self.object_id_by_slot
            .get(slot)
            .ok_or_else(|| anyhow!("unit {:?} not currently in the mission", slot))
            .and_then(|id| Unit::get_instance(lua, id))
    }

    pub fn slot_instance_pos(&self, lua: MizLua, slot: &SlotId) -> Result<Position3> {
        self.slot_instance_unit(lua, slot)?.get_position()
    }

    pub fn players_to_force_to_spectators(
        &mut self,
        now: DateTime<Utc>,
    ) -> BTreeMap<DateTime<Utc>, SmallVec<[Ucid; 1]>> {
        let keep = self.force_to_spectators.split_off(&now);
        mem::replace(&mut self.force_to_spectators, keep)
    }

    pub fn cancel_force_to_spectators(&mut self, ucid: &Ucid) {
        info!("canceling force to spectators for {ucid}");
        self.force_to_spectators.retain(|_, ids| {
            ids.retain(|pucid| pucid != ucid);
            !ids.is_empty()
        })
    }

    pub fn force_player_to_spectators(&mut self, ucid: &Ucid) {
        self.force_to_spectators.entry(self.now()).or_default().push(*ucid)
    }

    pub fn force_player_to_spectators_at(&mut self, ucid: &Ucid, ts: DateTime<Utc>) {
        self.force_to_spectators.entry(ts).or_default().push(*ucid)
    }

    pub(super) fn player_deslot(
        &mut self,
        per: &Persisted,
        slot: &SlotId,
        expected_ucid: Option<Ucid>,
        spectators_after: chrono::Duration,
    ) -> Option<(UnitId, Ucid)> {
        if let Some(ucid) = self.players_by_slot.swap_remove(slot) {
            if let Some(expected_ucid) = expected_ucid
                && expected_ucid != ucid
            {
                error!(
                    "players_by_slot ucid mismatch {expected_ucid} vs {ucid} in slot {slot}"
                )
            }
            info!("deslotting player {ucid}");
            if let Some(player) = per.players.get(&ucid)
                && !player.changing_slots
                && !player.jtac_or_spectators
            {
                info!("queuing force player {ucid} to spectators");
                let at = self.now() + spectators_after;
                self.force_player_to_spectators_at(&ucid, at);
            }
            self.cargo.remove(slot);
            if let Some(id) = self.object_id_by_slot.remove(slot) {
                self.slot_by_object_id.remove(&id);
                if let Some(uid) = self.uid_by_object_id.remove(&id) {
                    self.object_id_by_uid.remove(&uid);
                    self.units_able_to_move.swap_remove(&uid);
                    return Some((uid, ucid));
                }
            }
            // Benign: the player left / died before the slot ever finished
            // instancing (ramp death, quick disconnect), or the unit mapping
            // was already torn down by an earlier event. The caller handles
            // None. Not worth an ERROR every time it happens.
            debug!(
                "deslot {slot} {ucid}: no unit id (never instanced or already cleaned)"
            );
        }
        None
    }

    pub(super) fn unit_dead(
        &mut self,
        per: &Persisted,
        id: &DcsOid<ClassUnit>,
    ) -> Option<(UnitId, Option<Ucid>)> {
        self.ca_drivers.remove(id);
        let (uid, ucid) = match self.slot_by_object_id.remove(id) {
            // Moving the pilot to spectators takes their aircraft out of the
            // world, so let it fall first. Picking a slot in the meantime
            // cancels the move (`cancel_force_to_spectators`).
            Some(slot) => match self.player_deslot(
                per,
                &slot,
                None,
                chrono::Duration::seconds(DEATH_SPECTATE_SECS),
            ) {
                Some((uid, ucid)) => (uid, Some(ucid)),
                None => return None,
            },
            None => match self.uid_by_object_id.remove(id) {
                Some(uid) => {
                    self.object_id_by_uid.remove(&uid);
                    (uid, None)
                }
                None => {
                    // routine: the Hit/Kill handler already removed it, and the
                    // Dead / UnitLost / PilotDead events that follow land here
                    debug!("no uid for object id {:?}", id);
                    return None;
                }
            },
        };
        self.units_potentially_close_to_enemies.remove(&uid);
        self.units_able_to_move.swap_remove(&uid);
        Some((uid, ucid))
    }

    pub fn player_in_slot(&self, slot: &SlotId) -> Option<&Ucid> {
        self.players_by_slot.get(slot)
    }

    pub fn player_in_unit(&self, id: &DcsOid<ClassUnit>) -> Option<&Ucid> {
        self.slot_by_object_id.get(id).and_then(|slot| self.players_by_slot.get(slot))
    }

    pub fn panel_to_player<S: Into<String>>(
        &mut self,
        persisted: &Persisted,
        duration: i64,
        ucid: &Ucid,
        msg: S,
    ) {
        if let Some(player) = persisted.players.get(ucid)
            && let Some(ifo) =
                player.current_slot.as_ref().and_then(|(s, _)| self.slot_info.get(s))
        {
            let miz_id = ifo.miz_gid;
            self.msgs().panel_to_group(duration, false, miz_id, msg);
        }
    }

    pub(super) fn set_cfg(
        &mut self,
        miz: &Miz,
        mizidx: &MizIndex,
        mut cfg: Arc<Cfg>,
        to_bg: UnboundedSender<Task>,
    ) -> Result<()> {
        self.to_bg = Some(to_bg);
        let check_unit_classification = || -> Result<()> {
            let mut not_classified = FxHashSet::default();
            for side in Side::ALL {
                let coa = miz.coalition(side)?;
                for country in coa.countries()? {
                    let country = country?;
                    for group in country
                        .planes()?
                        .into_iter()
                        .chain(country.helicopters()?)
                        .chain(country.vehicles()?)
                        .chain(country.ships()?)
                        .chain(country.statics()?)
                    {
                        let group = group?;
                        for unit in group.units()? {
                            let typ = unit?.typ()?;
                            if !cfg.unit_classification.contains_key(typ.as_str()) {
                                not_classified.insert(typ);
                            }
                        }
                    }
                }
            }
            for g in cfg.garrison_layouts.iter().flat_map(|gl| gl.groups.iter()) {
                for u in g.red_units.iter().chain(g.blue_units.iter()) {
                    if !cfg.unit_classification.contains_key(u.typ.as_str()) {
                        not_classified.insert(u.typ.as_str().into());
                    }
                }
            }
            if not_classified.is_empty() {
                Ok(())
            } else {
                bail!("unit types not classified {:?}", not_classified)
            }
        };
        check_unit_classification()?;
        if let Some(VictoryCondition::MapOwned { fraction }) =
            cfg.auto_reset.map(|vc| vc.condition)
            && (fraction > 1. || fraction < 0.)
        {
            bail!("auto_reset fraction must be between 0 and 1")
        }
        for (side, template) in cfg.crate_template.iter() {
            miz.get_group_by_name(mizidx, GroupKind::Any, *side, template)?
                .ok_or_else(|| anyhow!("missing crate template {:?} {template}", side))?;
        }
        let points = cfg.points.is_some();
        for (side, deployables) in cfg.deployables.iter() {
            let repair_crate =
                maybe!(cfg.repair_crate, side, "side repair crate")?.clone();
            self.index_deployables_for_side(
                miz,
                mizidx,
                *side,
                repair_crate,
                &cfg.warehouse,
                points,
                deployables,
            )?
        }
        for (side, troops) in cfg.troops.iter() {
            let idx = Arc::make_mut(self.deployable_idx.entry(*side).or_default());
            for troop in troops {
                miz.get_group_by_name(mizidx, GroupKind::Any, *side, &troop.template)?
                    .ok_or_else(|| {
                        anyhow!("missing troop template {:?} {:?}", side, troop.name)
                    })?;
                if !points && troop.cost > 0 {
                    bail!(
                        "the points system is disabled but {} troops cost points",
                        troop.name
                    )
                }
                match idx.squads_by_name.entry(troop.name.clone()) {
                    Entry::Occupied(_) => bail!("duplicate squad name {}", troop.name),
                    Entry::Vacant(e) => e.insert(troop.clone()),
                };
            }
        }
        // One broken action (its template renamed or gone from the miz, its
        // deployable dropped from the cfg) used to refuse the whole mission
        // with "THE MISSION CANNOT START". It isn't worth the server: log it
        // and drop that action, so the rest of the campaign runs.
        let check_action = |side: &Side, act: &Action| -> Result<()> {
            if !points && (act.cost > 0 || act.penalty.unwrap_or(0) > 0) {
                bail!("the points system is disabled but {act:?} costs points")
            }
            match &act.kind {
                ActionKind::Awacs(AwacsCfg {
                    plane: AiPlaneCfg { template, .. },
                    ..
                })
                | ActionKind::Strike(bfprotocols::cfg::StrikeCfg {
                    plane: AiPlaneCfg { template, .. },
                    ..
                })
                | ActionKind::Bomber(BomberCfg {
                    plane: AiPlaneCfg { template, .. },
                    ..
                })
                | ActionKind::CruiseMissileSpawn(AiPlaneCfg { template, .. })
                | ActionKind::Tanker(AiPlaneCfg { template, .. })
                | ActionKind::Drone(DroneCfg {
                    plane: AiPlaneCfg { template, .. },
                    ..
                })
                | ActionKind::Fighters(AiPlaneCfg { template, .. })
                | ActionKind::Attackers(AiPlaneCfg { template, .. })
                | ActionKind::LogisticsRepair(AiPlaneCfg { template, .. })
                | ActionKind::LogisticsTransfer(AiPlaneCfg { template, .. })
                | ActionKind::Reinforce(ReinforceCfg { template, .. }) => {
                    miz.get_group_by_name(mizidx, GroupKind::Any, *side, template.as_str())?
                        .ok_or_else(|| anyhow!("missing template for action {act:?}"))?;
                }
                ActionKind::Deployable(DeployableCfg { name, plane }) => {
                    if let Some(AiPlaneCfg { template, .. }) = plane {
                        miz.get_group_by_name(
                            mizidx,
                            GroupKind::Any,
                            *side,
                            template.as_str(),
                        )?
                        .ok_or_else(|| anyhow!("missing template for action {act:?}"))?;
                    }
                    self.deployable_idx
                        .get(side)
                        .and_then(|idx| idx.deployables_by_name.get(name))
                        .ok_or_else(|| anyhow!("missing deployable for action {act:?}"))?;
                }
                ActionKind::Paratrooper(DeployableCfg {
                    name,
                    plane: Some(AiPlaneCfg { template, .. }),
                }) => {
                    miz.get_group_by_name(mizidx, GroupKind::Any, *side, template.as_str())?
                        .ok_or_else(|| anyhow!("missing template for action {act:?}"))?;
                    self.deployable_idx
                        .get(side)
                        .and_then(|idx| idx.squads_by_name.get(name))
                        .ok_or_else(|| anyhow!("missing troop for action {act:?}"))?;
                }
                ActionKind::Paratrooper(DeployableCfg { name, plane: None }) => {
                    bail!("patroop mission {name} does not include an ai plane config")
                }
                ActionKind::AwacsWaypoint
                | ActionKind::TankerWaypoint
                | ActionKind::DroneWaypoint
                | ActionKind::CruiseMissileWaypoint
                | ActionKind::FighersWaypoint
                | ActionKind::AttackersWaypoint
                | ActionKind::Sead(_)
                | ActionKind::SeadWaypoint
                | ActionKind::Move(_)
                | ActionKind::Rtb
                | ActionKind::Nuke(_)
                | ActionKind::CarrierWaypoint
                | ActionKind::CarrierRepair
                | ActionKind::CarrierRespawn
                // Artillery uses existing Armor/Mr/Lr groups; no template validation needed.
                | ActionKind::Artillery(_)
                | ActionKind::NavalCruiseMissileStrike(_)
                // The tasking board draws F10 marks, it spawns nothing,
                // so there is no template to validate.
                | ActionKind::AddTask(_)
                | ActionKind::RemoveTask(_)
                | ActionKind::Recon(_)
                | ActionKind::FatCow(_) => (),
            }
            Ok(())
        };
        let mut broken: SmallVec<[(Side, String); 4]> = smallvec![];
        for (side, actions) in &cfg.actions {
            for (name, act) in actions {
                if let Err(e) = check_action(side, act) {
                    error!(
                        "{side:?} action {name} is disabled, fix the cfg or the miz: {e:?}"
                    );
                    broken.push((*side, name.clone()));
                }
            }
        }
        if !broken.is_empty() {
            let cfg = Arc::make_mut(&mut cfg);
            for (side, name) in broken {
                if let Some(actions) = cfg.actions.get_mut(&side) {
                    actions.shift_remove(&name);
                }
            }
        }
        self.cfg = cfg;
        Ok(())
    }

    /// Give an aircraft template unit its full internal fuel if its payload
    /// says it has none. DCS reads `payload.fuel` as kilograms in the tank,
    /// so 0 is not "the airframe's default", it is empty: a cold start sits
    /// on the ramp for good with its engines off, and an air start falls out
    /// of the sky. Templates end up like that when a build script swaps the
    /// airframe and resets the payload -- the RGW2008 BHELO_LOGI Mi-8, whose
    /// helo missions never left the ground, is how this was found. Only an
    /// empty or missing load is touched; a deliberately light one is kept.
    fn ensure_launch_fuel(
        &mut self,
        lua: MizLua,
        template_name: &String,
        unit: &miz::Unit,
    ) -> Result<()> {
        let Ok(payload) = unit.raw_get::<LuaTable>("payload") else {
            return Ok(());
        };
        // The mission editor writes it as a number or a numeric string
        // depending on the airframe; both mean kilograms.
        let fuel = match payload.raw_get::<LuaValue>("fuel")? {
            LuaValue::Integer(i) => Some(i as f64),
            LuaValue::Number(n) => Some(n),
            LuaValue::String(s) => {
                s.to_str().ok().and_then(|s| s.trim().parse::<f64>().ok())
            }
            _ => None,
        };
        if fuel.is_some_and(|f| f > 0.) {
            return Ok(());
        }
        let typ = unit.typ()?;
        // The harvested unit db first; the mission sandbox's own
        // `Unit.getDescByName` if the harvest didn't run or doesn't know it.
        let max_kg = crate::unitdb::get()
            .get(typ.as_str())
            .and_then(|u| u.max_fuel_kg)
            .or_else(|| {
                use dcso3::LuaEnv as _;
                let class: LuaTable = lua.inner().globals().raw_get("Unit").ok()?;
                let f: LuaFunction = class.get("getDescByName").ok()?;
                let desc: LuaTable = f.call(typ.as_str()).ok()?;
                desc.raw_get::<f64>("fuelMassMax").ok()
            })
            .filter(|kg| *kg > 0.);
        let first = self.fuel_fixed_templates.insert(template_name.clone());
        match max_kg {
            Some(kg) => {
                payload.raw_set("fuel", kg)?;
                if first {
                    warn!(
                        "[SPAWN] template {template_name} ({typ}) has {} internal fuel in the .miz -- \
                         spawning it with a full {kg:.0}kg instead; fix the template's payload",
                        match fuel {
                            Some(_) => "zero",
                            None => "no",
                        }
                    );
                }
            }
            None => {
                if first {
                    warn!(
                        "[SPAWN] template {template_name} ({typ}) has no internal fuel in the .miz and \
                         DCS doesn't say how much it holds -- it will spawn empty and never fly; \
                         fix the template's payload"
                    );
                }
            }
        }
        Ok(())
    }

    pub(super) fn spawn_group(
        &mut self,
        perf: &mut PerfInner,
        persisted: &Persisted,
        idx: &MizIndex,
        spctx: &SpawnCtx,
        group: &SpawnedGroup,
        mission: Vec<MissionPoint>,
    ) -> Result<Option<Spawned>> {
        let ts = self.now();

        // Check if this is a carrier group defined in config, or falls back to prefix matching
        // For carrier groups, spawn via coalition.addGroup() with positions set to the saved
        // state so the carrier appears directly at its last known location.
        let carrier_cfg = self.cfg.carrier.as_ref().and_then(|c| {
            c.groups.iter().find(|g| g.template.as_str() == group.template_name.as_str())
        });

        let is_carrier_group = carrier_cfg.is_some()
            || group.template_name.starts_with("BCARRIER")
            || group.template_name.starts_with("RCARRIER")
            || group.template_name.starts_with("NCARRIER");

        if is_carrier_group {
            let display_name = carrier_cfg
                .map(|c| c.display_name.clone())
                .unwrap_or_else(|| group.template_name.clone());
            info!(
                "[CARRIER_SPAWN] Activating carrier group {} (template: {}, display: {})",
                group.name, group.template_name, display_name
            );

            // Build map of template_name -> persisted unit data for position lookup
            let by_tname: FxHashMap<&str, &SpawnedUnit> = group
                .units
                .into_iter()
                .filter_map(|uid| {
                    persisted.units.get(uid).and_then(|u| {
                        if u.dead { None } else { Some((u.template_name.as_str(), u)) }
                    })
                })
                .collect();

            // Deep-clone the template so we can modify positions without touching the
            // original miz data, then spawn via coalition.addGroup() which reads directly
            // from the Lua table — so the carrier spawns at the saved positions.
            let miz_template = spctx
                .get_template(
                    idx,
                    GroupKind::Any,
                    group.side,
                    group.template_name.as_str(),
                )
                .with_context(|| {
                    format_compact!(
                        "getting carrier miz template {}",
                        group.template_name
                    )
                })?;

            // Must disable lateActivation in the clone so coalition.addGroup() spawns it immediately.
            miz_template.group.set("lateActivation", false)?;

            // Leave the sunk ships out. addGroup spawns every unit in the
            // table, and one the db holds dead came back at its miz position
            // with no db record ("not matched to any persisted unit"): a
            // ship that shoots, but that no radar picture, map or order can
            // see, and that no capture or despawn ever touches again.
            {
                let units: mlua::Table = miz_template.group.raw_get("units")?;
                let mut all: Vec<(std::string::String, mlua::Table)> = vec![];
                for u in units.clone().sequence_values::<mlua::Table>() {
                    let u = u?;
                    let name: std::string::String = u.raw_get("name")?;
                    all.push((name, u));
                }
                let keep =
                    live_template_units(all.iter().map(|(n, _)| n.as_str()), |n| {
                        by_tname.contains_key(n)
                    });
                if keep.len() < all.len() {
                    for i in 1..=all.len() {
                        units.raw_set(i, mlua::Value::Nil)?;
                    }
                    for (slot, i) in keep.iter().enumerate() {
                        units.raw_set(slot + 1, all[*i].1.clone())?;
                    }
                    info!(
                        "[CARRIER_SPAWN] {} spawning {} of {} ships, the rest are sunk",
                        group.template_name,
                        keep.len(),
                        all.len()
                    );
                }
                if keep.is_empty() {
                    info!(
                        "[CARRIER_SPAWN] {} has no ship afloat, nothing to spawn",
                        group.template_name
                    );
                    return Ok(None);
                }
            }

            // Where each ship spawns: where it was saved, but no escort ahead
            // of the lead (see `sea::astern`).
            let stations: FxHashMap<std::string::String, Vector2> = {
                let units =
                    miz_template.group.units().context("getting carrier miz units")?;
                let mut names = vec![];
                let mut saved = vec![];
                let mut heading = 0.;
                for i in 1..=(units.len() as i64) {
                    let Ok(unit) = units.get(i) else { continue };
                    let name = unit.name()?;
                    let Some(su) = by_tname.get(name.as_str()) else { continue };
                    if saved.is_empty() {
                        heading = su.heading;
                    }
                    names.push(name.to_string());
                    saved.push(su.pos);
                }
                let at = crate::sea::astern_of(spctx.lua(), heading, &saved);
                names.into_iter().zip(at).collect()
            };

            // Set each unit's position in the cloned template to that position.
            // Also update the group centroid and route waypoints to prevent circling.
            {
                let units =
                    miz_template.group.units().context("getting carrier miz units")?;
                let mut centroid_x = 0.0f64;
                let mut centroid_y = 0.0f64;
                let mut count = 0u32;
                for i in 1..=(units.len() as i64) {
                    if let Ok(unit) = units.get(i) {
                        let unit_name = unit.name()?;
                        if let Some(su) = by_tname.get(unit_name.as_str()) {
                            let dist = na::distance(&su.pos.into(), &su.spawn_pos.into());
                            info!(
                                "[CARRIER_SPAWN] Setting unit '{}' position: ({:.0}, {:.0}) -> ({:.0}, {:.0}), dist={:.0}m",
                                unit_name,
                                su.spawn_pos.x,
                                su.spawn_pos.y,
                                su.pos.x,
                                su.pos.y,
                                dist
                            );
                            let pos = stations
                                .get(unit_name.as_str())
                                .copied()
                                .unwrap_or(su.pos);
                            unit.set_pos(pos)?;
                            unit.set_heading(su.heading)?;
                            centroid_x += pos.x;
                            centroid_y += pos.y;
                            count += 1;
                        }
                    }
                }

                if count > 0 {
                    let cx = centroid_x / count as f64;
                    let cy = centroid_y / count as f64;
                    miz_template.group.set_pos(Vector2::new(cx, cy))?;
                    info!("[CARRIER_SPAWN] Set group position to ({:.0}, {:.0})", cx, cy);

                    // Override all route waypoints to the carrier's saved position so DCS
                    // doesn't send it circling to old ME waypoints before StopRoute takes effect.
                    if let Ok(route) = miz_template.group.raw_get::<mlua::Table>("route")
                        && let Ok(points) = route.raw_get::<mlua::Table>("points")
                    {
                        let num_points = points.raw_len();
                        for i in 1..=(num_points as i64) {
                            if let Ok(point) = points.raw_get::<mlua::Table>(i) {
                                point.raw_set("x", cx)?;
                                point.raw_set("y", cy)?;
                            }
                        }
                        info!(
                            "[CARRIER_SPAWN] Set all {} route waypoints to ({:.0}, {:.0})",
                            num_points, cx, cy
                        );
                    }
                }
            }

            // Spawn via coalition.addGroup() — the carrier appears directly at the saved positions.
            let dcs_group = match spctx.spawn(miz_template).with_context(|| {
                format_compact!("spawning carrier group {}", group.template_name)
            })? {
                Spawned::Group(g) => g,
                other => bail!(
                    "[CARRIER_SPAWN] Expected Group from carrier spawn of {}, got {:?}",
                    group.template_name,
                    other
                ),
            };
            let oid = dcs_group.object_id()?.erased();
            self.object_id_by_gid.insert(group.id, oid.clone());
            self.gid_by_object_id.insert(oid, group.id);

            // Manually register each unit's DCS object ID mappings.
            // DCS does NOT fire S_EVENT_BIRTH for coalition.addGroup(), so we must do this here.
            info!(
                "[CARRIER_SPAWN] Registering units from activated group {} ({} persisted units)",
                group.template_name,
                group.units.len()
            );
            let mut needs_repositioning = false;
            match dcs_group.get_units() {
                Ok(dcs_units) => {
                    for dcs_unit_res in dcs_units {
                        let dcs_unit = match dcs_unit_res {
                            Ok(u) => u,
                            Err(e) => {
                                error!(
                                    "[CARRIER_SPAWN] Failed to get DCS unit from sequence: {:?}",
                                    e
                                );
                                continue;
                            }
                        };
                        match dcs_unit.get_name() {
                            Ok(dcs_unit_name) => {
                                // Log actual DCS position after activation to verify position fix
                                match dcs_unit.get_ground_position() {
                                    Ok(pos) => info!(
                                        "[CARRIER_SPAWN] DCS unit '{}' activated at position ({:.0}, {:.0})",
                                        dcs_unit_name, pos.0.x, pos.0.y
                                    ),
                                    Err(e) => info!(
                                        "[CARRIER_SPAWN] Could not read position for '{}': {:?}",
                                        dcs_unit_name, e
                                    ),
                                }
                                let uid_match = group.units.into_iter().find_map(|uid| {
                                    persisted.units.get(uid).and_then(|u| {
                                        if !u.dead
                                            && u.template_name.as_str()
                                                == dcs_unit_name.as_str()
                                        {
                                            Some((*uid, u))
                                        } else {
                                            None
                                        }
                                    })
                                });
                                if let Some((uid, unit)) = uid_match {
                                    match dcs_unit.object_id() {
                                        Ok(unit_oid) => {
                                            info!(
                                                "[CARRIER_SPAWN] Registering carrier unit '{}' (uid={:?}) with DCS object_id {:?}",
                                                unit.name, uid, unit_oid
                                            );
                                            self.uid_by_object_id
                                                .insert(unit_oid.clone(), uid);
                                            self.object_id_by_uid
                                                .insert(uid, unit_oid.clone());
                                            self.units_potentially_close_to_enemies
                                                .insert(uid);
                                            if unit.tags.contains(UnitTag::Driveable)
                                                || unit.tags.contains(UnitTag::Boat)
                                            {
                                                self.units_able_to_move.insert(uid);
                                                info!(
                                                    "[CARRIER_SPAWN] Added carrier unit '{}' to units_able_to_move",
                                                    unit.name
                                                );
                                            }
                                            // Verify unit spawned at the expected position.
                                            // With coalition.addGroup() this should always be correct,
                                            // but setPosition is attempted as a fallback if not.
                                            match dcs_unit.get_ground_position() {
                                                Ok(actual) => {
                                                    let expected = stations
                                                        .get(unit.template_name.as_str())
                                                        .copied()
                                                        .unwrap_or(unit.pos);
                                                    let dist = na::distance(
                                                        &na::Point2::new(
                                                            actual.0.x, actual.0.y,
                                                        ),
                                                        &na::Point2::new(
                                                            expected.x, expected.y,
                                                        ),
                                                    );
                                                    info!(
                                                        "[CARRIER_TELEPORT] Unit '{}': actual=({:.0},{:.0}) expected=({:.0},{:.0}) dist={:.0}m",
                                                        unit.name,
                                                        actual.0.x,
                                                        actual.0.y,
                                                        expected.x,
                                                        expected.y,
                                                        dist
                                                    );
                                                    if dist > 100.0 {
                                                        needs_repositioning = true;
                                                        info!(
                                                            "[CARRIER_TELEPORT] Teleporting '{}' {:.0}m to persisted position ({:.0},{:.0})",
                                                            unit.name,
                                                            dist,
                                                            expected.x,
                                                            expected.y
                                                        );
                                                        match dcs_unit.as_object() {
                                                            Ok(obj) => {
                                                                if let Err(e) = obj
                                                                    .set_position(
                                                                        unit.position,
                                                                    )
                                                                {
                                                                    error!(
                                                                        "[CARRIER_TELEPORT] Failed to teleport '{}': {:?}",
                                                                        unit.name, e
                                                                    );
                                                                } else {
                                                                    match dcs_unit.get_ground_position() {
                                                                        Ok(after) => info!("[CARRIER_TELEPORT] '{}' now at ({:.0},{:.0}) after teleport",
                                                                                          unit.name, after.0.x, after.0.y),
                                                                        Err(e) => warn!("[CARRIER_TELEPORT] Could not verify position after teleport for '{}': {:?}",
                                                                                       unit.name, e),
                                                                    }
                                                                }
                                                            }
                                                            Err(e) => error!(
                                                                "[CARRIER_TELEPORT] Failed to get Object for '{}': {:?}",
                                                                unit.name, e
                                                            ),
                                                        }
                                                    } else {
                                                        info!(
                                                            "[CARRIER_TELEPORT] '{}' already at correct position (dist={:.0}m), no teleport needed",
                                                            unit.name, dist
                                                        );
                                                    }
                                                }
                                                Err(e) => warn!(
                                                    "[CARRIER_TELEPORT] Could not read position for '{}' to check teleport: {:?}",
                                                    unit.name, e
                                                ),
                                            }
                                        }
                                        Err(e) => {
                                            error!(
                                                "[CARRIER_SPAWN] Failed to get object_id for '{}': {:?}",
                                                dcs_unit_name, e
                                            );
                                        }
                                    }
                                } else {
                                    info!(
                                        "[CARRIER_SPAWN] DCS unit '{}' not matched to any persisted unit",
                                        dcs_unit_name
                                    );
                                }
                            }
                            Err(e) => {
                                error!(
                                    "[CARRIER_SPAWN] Failed to get name for DCS unit: {:?}",
                                    e
                                );
                            }
                        }
                    }
                    info!(
                        "[CARRIER_SPAWN] Carrier unit registration complete for {} - units_able_to_move has {} entries",
                        group.name,
                        self.units_able_to_move.len()
                    );
                }
                Err(e) => {
                    error!(
                        "[CARRIER_SPAWN] Failed to get units from activated carrier group {}: {:?}",
                        group.template_name, e
                    );
                }
            }

            // Immediately stop the carrier from following its mission editor route.
            // Without this, the carrier will circle through ME waypoints after activation.
            let controller = dcs_group
                .get_controller()
                .context("getting carrier controller after activation")?;
            controller
                .set_command(dcso3::controller::Command::StopRoute(true))
                .context("issuing StopRoute to carrier")?;
            controller.reset_task().context("resetting carrier tasks")?;
            info!(
                "[CARRIER_SPAWN] Issued StopRoute and resetTask for {} to prevent circling",
                group.template_name
            );

            // If carrier had a commanded waypoint destination, issue movement command
            // to continue traveling there (starting from the correct activated position).
            let waypoint_pos = persisted
                .objectives_by_group
                .get(&group.id)
                .and_then(|oid| {
                    info!(
                        "[CARRIER_SPAWN] Group {} is linked to objective {:?}",
                        group.template_name, oid
                    );
                    persisted.objectives.get(oid)
                })
                .and_then(|obj| match &obj.kind {
                    ObjectiveKind::CarrierGroup { waypoint, .. } => {
                        info!(
                            "[CARRIER_SPAWN] Objective is CarrierGroup, waypoint={:?}",
                            waypoint
                        );
                        waypoint.as_ref().map(|wp| *wp)
                    }
                    other => {
                        info!(
                            "[CARRIER_SPAWN] Objective is not CarrierGroup: {:?}",
                            mem::discriminant(other)
                        );
                        None
                    }
                });

            // round land, not straight at it
            let course = waypoint_pos.and_then(|to| {
                let course =
                    super::objective::carrier_course(spctx.lua(), persisted, group, to);
                if course.is_none() {
                    warn!(
                        "[CARRIER_SPAWN] {} has no way by sea to ({:.0}, {:.0}), it stays put",
                        group.template_name, to.x, to.y
                    );
                }
                Some((to, course?))
            });
            if let Some((target, course)) = course {
                let speed = if needs_repositioning {
                    self.cfg
                        .carrier
                        .as_ref()
                        .map(|c| c.spawn_repositioning_speed)
                        .unwrap_or(100.0)
                } else {
                    self.cfg.carrier.as_ref().map(|c| c.movement_speed).unwrap_or(5.0)
                };
                info!(
                    "[CARRIER_SPAWN] Commanding carrier {} to continue to waypoint ({:.0}, {:.0}) at speed {:.1}{}",
                    group.template_name,
                    target.x,
                    target.y,
                    speed,
                    if needs_repositioning { " (repositioning speed)" } else { "" }
                );
                // Re-enable route following and set the new destination
                controller
                    .set_command(dcso3::controller::Command::StopRoute(false))
                    .context("re-enabling carrier route")?;
                controller
                    .set_task(crate::sea::sail_task(&course, speed))
                    .context("setting carrier waypoint restore task")?;
                info!(
                    "[CARRIER_SPAWN] Waypoint task set successfully for {}",
                    group.template_name
                );
            } else {
                info!(
                    "[CARRIER_SPAWN] Carrier {} activated at saved position with StopRoute, no active waypoint",
                    group.template_name
                );
            }

            // Carrier auto-navaids (TACAN / ICLS / ACLS / Link-4) are lit by
            // the periodic sweep in `maybe_reallocate_navaids`, not here: DCS
            // only registers the carrier deck as an airbase a beat after the
            // group spawns, so this path can't reliably resolve it.

            record_perf(&mut perf.spawn, ts);
            return Ok(Some(Spawned::Group(dcs_group)));
        }

        // Collect alive units and their positions.
        let mut points: SmallVec<[Vector2; 16]> = smallvec![];
        let alive_units: Vec<&SpawnedUnit> = group
            .units
            .into_iter()
            .filter_map(|uid| {
                persisted.units.get(uid).and_then(|u| {
                    points.push(u.pos);
                    if u.dead { None } else { Some(u) }
                })
            })
            .collect();

        // Check whether this is a synthetic (inline-config) group.  If so, build a Lua
        // group table from scratch instead of cloning a .miz template.
        // Filled in by the CAP / hot-start branch below when a real parking
        // start is built. DCS only honours a `TakeOffParking*` waypoint 0 if
        // the units it applies to are actually sitting at the field: the whole
        // group table has to agree (group x/y, unit x/y/alt, unit `parking`),
        // or DCS quietly discards the ground start and spawns the flight
        // airborne over the waypoint instead.
        let mut parking_plan: Vec<dcso3::airbase::ParkingSpot> = vec![];
        // Where to put units we couldn't get a dedicated spot for: the field
        // itself, with any template parking assignment cleared so DCS picks.
        let mut parking_fallback: Option<(Vector2, f64)> = None;
        let mut parking_anchor: Option<Vector2> = None;
        // The warehouse of the field a parking start is built at, and its
        // name, so `stock_for_ground_start` can make sure it holds the
        // airframes and fuel the flight takes off with.
        let mut start_warehouse: Option<(
            dcso3::warehouse::Warehouse,
            std::string::String,
        )> = None;
        let (template, alive) = if let Some(spec) =
            self.synthetic_templates.get(group.template_name.as_str()).cloned()
        {
            if alive_units.is_empty() {
                record_perf(&mut perf.spawn, ts);
                return Ok(None);
            }
            use dcso3::LuaEnv as _;
            let lua_inner = spctx.lua().inner();
            let units_tbl = lua_inner.create_table()?;
            for (i, su) in alive_units.iter().enumerate() {
                let unit_tbl = lua_inner.create_table()?;
                unit_tbl.raw_set("type", su.typ.0.as_str())?;
                unit_tbl.raw_set("name", su.name.as_str())?;
                unit_tbl.raw_set("x", su.pos.x)?;
                unit_tbl.raw_set("y", su.pos.y)?;
                unit_tbl.raw_set("heading", su.heading)?;
                unit_tbl.raw_set("psi", -su.heading)?;
                unit_tbl.raw_set("skill", "High")?;
                unit_tbl.raw_set("playerCanDrive", false)?;
                unit_tbl.raw_set("coldAtStart", false)?;
                if let Some(livery) = self.cfg.ground_liveries.get(su.typ.0.as_str()) {
                    unit_tbl.raw_set("livery_id", livery.as_str())?;
                }
                units_tbl.raw_set(i + 1, unit_tbl)?;
            }
            let point = centroid2d(points.iter().copied());
            let wp_tbl = lua_inner.create_table()?;
            wp_tbl.raw_set("x", point.x)?;
            wp_tbl.raw_set("y", point.y)?;
            wp_tbl.raw_set("alt", 0.0f64)?;
            wp_tbl.raw_set("type", "Turning Point")?;
            wp_tbl.raw_set("action", "Off Road")?;
            wp_tbl.raw_set("speed", 0.0f64)?;
            wp_tbl.raw_set("speed_locked", true)?;
            let combo_params = lua_inner.create_table()?;
            combo_params.raw_set("tasks", lua_inner.create_table()?)?;
            let combo_tbl = lua_inner.create_table()?;
            combo_tbl.raw_set("id", "ComboTask")?;
            combo_tbl.raw_set("params", combo_params)?;
            wp_tbl.raw_set("task", combo_tbl)?;
            let wps_tbl = lua_inner.create_table()?;
            wps_tbl.raw_set(1, wp_tbl)?;
            let route_tbl = lua_inner.create_table()?;
            route_tbl.raw_set("points", wps_tbl)?;
            let group_tbl = lua_inner.create_table()?;
            group_tbl.raw_set("name", group.name.as_str())?;
            group_tbl.raw_set("groupId", 0i64)?;
            group_tbl.raw_set("x", point.x)?;
            group_tbl.raw_set("y", point.y)?;
            group_tbl.raw_set("lateActivation", false)?;
            group_tbl.raw_set("hidden", false)?;
            group_tbl.raw_set("visible", true)?;
            group_tbl.raw_set("uncontrolled", false)?;
            group_tbl.raw_set("task", "Ground Nothing")?;
            group_tbl.raw_set("route", route_tbl)?;
            group_tbl.raw_set("units", units_tbl)?;
            let miz_group =
                miz::Group::from_lua(LuaValue::Table(group_tbl), lua_inner)
                    .map_err(|e| anyhow!("building synthetic group table: {e}"))?;
            use dcso3::env::miz::GroupInfo;
            let template = GroupInfo {
                side: group.side,
                country: spec.country,
                category: match spec.category {
                    GroupCategory::Ground | GroupCategory::Train => {
                        dcso3::env::miz::GroupKind::Vehicle
                    }
                    GroupCategory::Ship => dcso3::env::miz::GroupKind::Ship,
                    GroupCategory::Airplane | GroupCategory::Helicopter => {
                        dcso3::env::miz::GroupKind::Plane
                    }
                },
                group: miz_group,
            };
            (template, true)
        } else {
            let template = spctx
                .get_template(
                    idx,
                    GroupKind::Any,
                    group.side,
                    group.template_name.as_str(),
                )
                .with_context(|| {
                    format_compact!("getting template {}", group.template_name)
                })?;
            template.group.set("lateActivation", false)?;
            // A player slot used as a template (a wingman copy of the
            // player's aircraft) must spawn as an AI flight, not a slot.
            template.group.raw_remove("dynSpawnTemplate")?;
            template.group.set("hidden", false)?;
            template.group.set("visible", true)?;
            template.group.set_name(group.name.clone())?;
            let group_clone = template.group.clone();
            // A plain vehicle group placed in the ME can come through with no
            // `route` table at all -- give it an empty one rather than blowing
            // up ("expected a table, got Nil"). The points we set below (or the
            // caller's `mission`) then land somewhere valid.
            let route = match group_clone.route() {
                Ok(r) => r,
                Err(_) => {
                    use dcso3::LuaEnv as _;
                    let inner = spctx.lua().inner();
                    let r = inner.create_table()?;
                    r.raw_set("points", inner.create_table()?)?;
                    group_clone.raw_set("route", r)?;
                    group_clone.route().context("getting route")?
                }
            };
            let mut points: Vec<dcso3::controller::MissionPoint> = if !mission.is_empty()
            {
                mission
            } else {
                route
                    .points()
                    .ok()
                    .map(|seq| seq.into_iter().filter_map(|p| p.ok()).collect())
                    .unwrap_or_default()
            };

            // Taken whether or not it is used: it belongs to this one spawn.
            let launch_req = self.launch_requests.remove(&group.id);
            if group.tags.contains(UnitTag::CAP)
                || group.tags.contains(UnitTag::HotStart)
                || group.tags.contains(UnitTag::ColdStart)
                || launch_req.is_some()
            {
                // Engines off on the ramp instead of turning. Everything else
                // about the start -- parking spot selection, airdromeId, field
                // elevation, locked zero speed/ETA -- is identical; DCS picks
                // cold vs hot purely from the waypoint type/action pair, and
                // getting only one of the two right air-starts the flight.
                let cold = group.tags.contains(UnitTag::ColdStart)
                    || launch_req.map(|r| r.cold).unwrap_or(false);
                // The field this flight takes off from: the one its caller
                // asked for, else the objective it belongs to.
                let launch_oid = launch_req.map(|r| r.field).or(match &group.origin {
                    DeployKind::Objective { origin } => Some(*origin),
                    _ => None,
                });
                // Resolve the origin airbase FIRST -- we need its id AND its
                // position to build a valid parking start. A `TakeOffParkingHot`
                // waypoint with no airdromeId (or one whose x/y/alt point
                // nowhere near the field) makes DCS air-start the flight, which
                // is exactly the bug we're fighting. If we can't resolve the
                // base, leave WP0 alone (ugly air start, but survivable) and
                // let `enforce_cap_ground_start` scrap the event.
                let airbase = launch_oid
                    .as_ref()
                    .and_then(|oid| self.resolve_airbase(spctx.lua(), persisted, oid));
                // DCS ATC never clears an AI flight to taxi from a field it
                // thinks is the other side's: the flight starts up and sits
                // on its stand for good. At startup every field is still the
                // .miz's owner until `setup_warehouses_after_load` -- which
                // runs after the actions respawn -- so a captured field's
                // relaunched AWACS or tanker sat there, was "still at its
                // field" at the next restart, and was relaunched into the
                // same trap. Hand the field over first.
                if let (Some(ab), Some(obj)) = (
                    airbase.as_ref(),
                    launch_oid.as_ref().and_then(|oid| persisted.objectives.get(oid)),
                ) {
                    let dcs_side = ab.as_object().and_then(|o| o.get_coalition());
                    if obj.owner == group.side
                        && dcs_side.as_ref().ok() != Some(&group.side)
                    {
                        info!(
                            "[GROUND_START] {} DCS has {} as {:?}, handing it to {:?} before the start",
                            group.name, obj.name, dcs_side, group.side
                        );
                        if let Err(e) = ab.set_coalition(group.side) {
                            warn!(
                                "[GROUND_START] could not hand {} to {:?}: {e:?}",
                                obj.name, group.side
                            );
                        }
                    }
                }
                let helicopter = template.category == GroupKind::Helicopter;
                let heavy =
                    alive_units.iter().any(|u| super::Db::needs_big_spot(u.typ.as_str()));
                // Too big for any stand DCS offers on these maps: no taxi
                // route exists, and DCS's own ATC crashed the server printing
                // its "No path found for 'B-1B'" warning (twice on 27 Oct,
                // Ramat David and Haifa). They air-start over the field.
                let no_taxi = !helicopter
                    && alive_units
                        .iter()
                        .any(|u| super::Db::too_big_to_taxi(u.typ.as_str()));
                // Whether this airframe may lift off from open ground when the
                // field gives it no spot to park on.
                let open_ground =
                    helicopter || launch_req.map(|r| r.open_ground).unwrap_or(false);
                // Set when we fall back to starting a helicopter on open
                // ground; the group-table fixups below key off it the same way
                // they key off a parking start.
                let mut ground_start = false;
                // Set when a fixed-wing flight's field has nothing it can park
                // on and it air-starts over the field instead.
                let mut air_fallback = false;
                let ab_start = airbase.as_ref().and_then(|ab| {
                    let id = ab.get_id().ok()?;
                    let p = ab.get_point().ok()?;
                    // A FARP or a carrier deck is an Airbase too, but DCS
                    // resolves it through `helipadId` + `linkUnit`; feeding its
                    // id to `airdromeId` finds no airdrome, and the flight
                    // spawns wrong. `getDesc().category` is not reliable for a
                    // FARP -- an HL## FOB came back as Airdrome and put a helo
                    // in the ground -- so what the campaign says this objective
                    // is wins, and DCS's answer is only the fallback.
                    let kind = launch_oid
                        .as_ref()
                        .and_then(|oid| persisted.objectives.get(oid))
                        .map(|o| o.kind.clone());
                    let cat = match kind {
                        Some(ObjectiveKind::Farp { .. }) | Some(ObjectiveKind::Fob) => {
                            dcso3::airbase::AirbaseCategory::Helipad
                        }
                        Some(ObjectiveKind::CarrierGroup { .. }) => {
                            dcso3::airbase::AirbaseCategory::Ship
                        }
                        _ => ab
                            .get_category()
                            .unwrap_or(dcso3::airbase::AirbaseCategory::Airdrome),
                    };
                    Some((id, p, cat))
                });

                // Build the parking plan. `getParking(true)` is DCS's own
                // free-spot list; a spot is only a legal start if it can take
                // an aircraft at all (`TO_AC`) and its terminal type matches
                // the airframe -- fixed wing want shelters / open medium /
                // open big, helicopters want pads / open ramp, and the runway
                // "spots" are not parking. Nearest-to-runway first so a flight
                // isn't strung across the whole field.
                if no_taxi {
                    info!(
                        "[GROUND_START] {} is too big to taxi at this field's stands -- air-starting over it",
                        group.name
                    );
                } else if let (Some(ab), Some((_, p, ab_cat))) =
                    (airbase.as_ref(), ab_start.as_ref())
                {
                    let want = alive_units.len().max(1);
                    match ab.get_parking_spots(true) {
                        Ok(spots) => {
                            let total = spots.len();
                            let (mut usable, rejected): (
                                Vec<dcso3::airbase::ParkingSpot>,
                                Vec<dcso3::airbase::ParkingSpot>,
                            ) = spots.into_iter().partition(|s| {
                                // A heavy on a fighter's spot is a wreck on
                                // the taxiway: large open stands only.
                                s.usable_by(helicopter)
                                    && (!heavy
                                        || s.term_type
                                            == dcso3::airbase::term_type::OPEN_BIG)
                            });
                            usable.sort_by(|a, b| {
                                a.preference(helicopter)
                                    .cmp(&b.preference(helicopter))
                                    .then_with(|| {
                                        a.dist_to_rw
                                            .partial_cmp(&b.dist_to_rw)
                                            .unwrap_or(std::cmp::Ordering::Equal)
                                    })
                            });
                            usable.truncate(want);
                            if usable.len() < want {
                                // Say *why* nothing matched: spots another
                                // aircraft is taking off from or landing on
                                // (`TO_AC`), and the terminal types of the
                                // rest, which this airframe can't use.
                                let mut occupied = 0usize;
                                let mut by_type: FxHashMap<i64, usize> =
                                    FxHashMap::default();
                                for sp in &rejected {
                                    if sp.occupied() {
                                        occupied += 1;
                                    }
                                    *by_type.entry(sp.term_type).or_default() += 1;
                                }
                                let mut types: Vec<(i64, usize)> =
                                    by_type.into_iter().collect();
                                types.sort_by_key(|(t, _)| *t);
                                // Only worth a warning where nothing else
                                // catches it: a helicopter lifts off from open
                                // ground, fixed wing at a pad air-starts.
                                let level = if helicopter
                                    || *ab_cat
                                        != dcso3::airbase::AirbaseCategory::Airdrome
                                {
                                    log::Level::Info
                                } else {
                                    log::Level::Warn
                                };
                                log::log!(
                                    level,
                                    "[GROUND_START] {} wanted {want} parking spots, only {} of {total} free spots are usable by this airframe \
                                     (helicopter={helicopter}; rejected: {occupied} occupied by a departing/arriving aircraft (TO_AC=true), \
                                     Term_Type counts {types:?}) -- {}",
                                    group.name,
                                    usable.len(),
                                    if helicopter && usable.is_empty() {
                                        "a helicopter starts from open ground instead"
                                    } else if usable.is_empty() && launch_req.is_some() {
                                        "the launch is refused"
                                    } else if usable.is_empty() {
                                        // DCS deletes a fixed-wing flight it has
                                        // no spot for, so it never gets the field.
                                        "fixed wing air-starts over the field instead"
                                    } else {
                                        "the rest go on the field for DCS to assign"
                                    }
                                );
                            }
                            parking_plan = usable;
                        }
                        Err(e) => warn!(
                            "[GROUND_START] {} could not read parking at its origin field ({e:?}) -- placing on the field and letting DCS assign spots",
                            group.name
                        ),
                    }
                    parking_fallback = Some((Vector2::new(p.0.x, p.0.z), p.0.y));
                    parking_anchor = Some(match parking_plan.first() {
                        Some(spot) => Vector2::new(spot.pos.0.x, spot.pos.0.z),
                        None => Vector2::new(p.0.x, p.0.z),
                    });
                }

                if points.is_empty() {
                    warn!(
                        "[GROUND_START] {} template has no route waypoints -- cannot rewrite a parking start, so this flight will air-start (a CAP is then scrapped by enforce_cap_ground_start)",
                        group.name
                    );
                }
                if let Some(first) = points.first_mut() {
                    match (&ab_start, parking_anchor) {
                        // A resolvable field is not on its own enough to park
                        // at. FARPs and FOBs routinely report zero *usable*
                        // spots, and a `TakeOffParking*` waypoint pointing at a
                        // helipad we never got a spot on is one DCS answers by
                        // air-starting the flight -- which is how these helo
                        // missions ended up spawning airborne. A helicopter
                        // does not need the pad, so send it to the open-ground
                        // start below instead; fixed wing has no such option
                        // and still has to try the field.
                        // Fixed wing at a pad or a ship needs a spot it can
                        // use: parked on a helipad (or a FARP DCS reports as a
                        // ship) with none, a C-17 sits on it for good -- the
                        // air logistics flights that all "timed out in
                        // transit". It air-starts over the field below.
                        // A fixed-wing flight with no spot of its own is not
                        // "assigned one by DCS": DCS deletes the group on the
                        // spot, which is how every C-17 put on a full field
                        // vanished seconds after spawning, cargo and all. Same
                        // for a template this field already refused, and for
                        // fixed wing at a field the ramp watch just had to
                        // clear a stuck flight from.
                        (Some((abid, p, cat)), Some(anchor))
                            if (!open_ground || !parking_plan.is_empty())
                                && (helicopter || !parking_plan.is_empty())
                                && !launch_oid.is_some_and(|o| {
                                    self.ramp_rejected
                                        .contains(&(o, group.template_name.clone()))
                                        || (!helicopter
                                            && (self.ramp_blocked(&o)
                                                || self
                                                    .runway_closed_until(&o)
                                                    .is_some()))
                                }) =>
                        {
                            // The exact shape DCS itself uses when it spawns a
                            // ground-starting flight at runtime (see
                            // Scripts/GeneratedTasks/modules/one_plane_attack_*.lua):
                            // TakeOffParkingHot + "From Parking Area Hot",
                            // airdromeId, a waypoint sitting on the field at
                            // field elevation BARO, and zero locked speed with
                            // a zero locked ETA. Leave any of those out and DCS
                            // falls back to an air start.
                            first.typ = if cold {
                                dcso3::controller::PointType::TakeOffParking
                            } else {
                                dcso3::controller::PointType::TakeOffParkingHot
                            };
                            first.action =
                                Some(dcso3::controller::ActionTyp::Air(if cold {
                                    dcso3::controller::TurnMethod::FromParkingArea
                                } else {
                                    dcso3::controller::TurnMethod::FromParkingAreaHot
                                }));
                            // FARP/helipad airbases hand back getPoint() with
                            // y = 0. A parking start at 0m BARO under hundreds
                            // of metres of terrain spawns the flight inside the
                            // ground, which is how the first HL## helo mission
                            // died 15 seconds after dispatch. A carrier deck is
                            // genuinely just above the sea, so leave it alone.
                            let mut elev = p.0.y;
                            if elev <= 0.0
                                && *cat != dcso3::airbase::AirbaseCategory::Ship
                                && let Ok(h) = dcso3::land::Land::singleton(spctx.lua())
                                    .and_then(|l| l.get_height(LuaVec2(anchor)))
                            {
                                elev = h;
                            }
                            first.pos = LuaVec2(anchor);
                            first.alt = elev;
                            first.alt_typ = Some(dcso3::controller::AltType::BARO);
                            match cat {
                                dcso3::airbase::AirbaseCategory::Airdrome => {
                                    first.airdrome_id = Some(*abid);
                                    first.helipad = None;
                                    first.link_unit = None;
                                }
                                dcso3::airbase::AirbaseCategory::Helipad
                                | dcso3::airbase::AirbaseCategory::Ship => {
                                    first.airdrome_id = None;
                                    first.helipad = Some(*abid);
                                    first.link_unit =
                                        Some(dcso3::env::miz::UnitId::from(abid.inner()));
                                }
                            }
                            first.speed = 0.0;
                            first.speed_locked = Some(true);
                            first.eta = Some(dcso3::Time(0.));
                            first.eta_locked = Some(true);
                            if !helicopter {
                                self.ramp_watch
                                    .insert(group.id, (self.now(), launch_oid));
                            }
                            start_warehouse = airbase.as_ref().and_then(|ab| {
                                let field = launch_oid
                                    .and_then(|o| persisted.objectives.get(&o))
                                    .map(|o| o.name.to_string())
                                    .unwrap_or_else(|| format!("{abid:?}"));
                                ab.get_warehouse().ok().map(|wh| (wh, field))
                            });
                            info!(
                                "[GROUND_START] {} ground-starting from {cat:?} id {:?} at ({:.0},{:.0}) elev {:.0}, {} assigned parking spot(s)",
                                group.name,
                                abid,
                                anchor.x,
                                anchor.y,
                                elev,
                                parking_plan.len()
                            );
                        }
                        _ if open_ground => {
                            // Most FOBs have no DCS airbase or FARP pad at all,
                            // so there is nothing to park at -- but a helicopter
                            // does not need one. "From Ground Area Hot" starts
                            // it on the open ground where the campaign put it,
                            // rotors turning, which is the whole reason a helo
                            // mission can launch from a field a jet could not.
                            let alt = dcso3::land::Land::singleton(spctx.lua())
                                .and_then(|l| l.get_height(first.pos))
                                .unwrap_or(0.0);
                            first.typ = if cold {
                                dcso3::controller::PointType::TakeOffGround
                            } else {
                                dcso3::controller::PointType::TakeOffGroundHot
                            };
                            first.action =
                                Some(dcso3::controller::ActionTyp::Air(if cold {
                                    dcso3::controller::TurnMethod::FromGroundArea
                                } else {
                                    dcso3::controller::TurnMethod::FromGroundAreaHot
                                }));
                            first.airdrome_id = None;
                            first.helipad = None;
                            first.link_unit = None;
                            first.alt = alt;
                            first.alt_typ = Some(dcso3::controller::AltType::BARO);
                            first.speed = 0.0;
                            first.speed_locked = Some(true);
                            first.eta = Some(dcso3::Time(0.));
                            first.eta_locked = Some(true);
                            ground_start = true;
                            // Two different ways to get here, and the log
                            // used to call both "no resolvable airbase": a
                            // field DCS has no airbase for at all, and one it
                            // does but with no free spot this helo can take.
                            info!(
                                "[GROUND_START] {} {} -- starting {} from open ground at ({:.0},{:.0}) elev {alt:.0}",
                                group.name,
                                match &ab_start {
                                    Some((abid, _, cat)) => format_compact!(
                                        "got no usable parking at {cat:?} id {abid:?} for {:?}",
                                        group.origin
                                    ),
                                    None => format_compact!(
                                        "has no resolvable airbase for {:?}",
                                        group.origin
                                    ),
                                },
                                if cold { "cold" } else { "hot" },
                                first.pos.x,
                                first.pos.y
                            );
                        }
                        // The caller asked for a takeoff from a field that has
                        // nothing to take off from. Every runtime aircraft is
                        // meant to come off a friendly field, so refuse the
                        // spawn rather than let DCS put it in the air over
                        // the field -- the caller refunds or picks another.
                        _ if launch_req.is_some() && !no_taxi => bail!(
                            "{} cannot start on the ground at {:?}: no DCS airbase with \
                             parking resolves there",
                            group.name,
                            launch_oid
                        ),
                        (Some((abid, _, cat)), _) if !helicopter => {
                            info!(
                                "[GROUND_START] {} is fixed wing and {cat:?} id {abid:?} has no spot it can use -- air-starting over the field",
                                group.name
                            );
                            // Nothing in the group table may claim the field.
                            air_fallback = true;
                        }
                        // An action whose spawn location *is* an air start
                        // asked for this. Reporting it as a failure to find an
                        // airbase reads like a broken drone every mission
                        // start, when nothing is wrong: the template has no
                        // field because it was never meant to use one.
                        _ if matches!(
                            &group.origin,
                            DeployKind::Action { loc: SpawnLoc::InAir { .. }, .. }
                        ) =>
                        {
                            info!(
                                "[GROUND_START] {} starts in the air, as its action specifies",
                                group.name
                            )
                        }
                        // A logistics hub, factory or port has no runway and
                        // no pad, so an air cargo flight dispatched from one
                        // air-starts near it by design (`spawn_air_route`)
                        // and still delivers. That is not a missing airbase
                        // and used to raise a warning on every dispatch.
                        _ if ab_start.is_none()
                            && !group.tags.contains(UnitTag::CAP)
                            && launch_oid
                                .and_then(|o| persisted.objectives.get(&o))
                                .is_some_and(|o| !kind_has_dcs_airfield(&o.kind)) =>
                        {
                            info!(
                                "[GROUND_START] {} starts in the air near its origin {:?}: that objective has no airfield or pad",
                                group.name, group.origin
                            )
                        }
                        _ => warn!(
                            "[GROUND_START] {} has no resolvable airbase for {:?} -- leaving template waypoint 0, so this flight will air-start (a CAP is then scrapped by enforce_cap_ground_start)",
                            group.name, group.origin
                        ),
                    }

                    if ground_start || air_fallback {
                        // Starting on open ground, not at the field -- so the
                        // rest of the group table has to stop claiming the
                        // field too. Units left sitting on the parking
                        // fallback while waypoint 0 is out at the objective is
                        // precisely the disagreement DCS resolves by
                        // air-starting the flight.
                        parking_plan.clear();
                        parking_fallback = None;
                        parking_anchor = None;
                    }

                    if group.tags.contains(UnitTag::CAP) {
                        let opts = vec![
                            dcso3::controller::Task::WrappedOption(dcso3::controller::AiOption::Air(dcso3::controller::AirOption::Roe(dcso3::controller::AirRoe::WeaponFree))),
                            dcso3::controller::Task::WrappedOption(dcso3::controller::AiOption::Air(dcso3::controller::AirOption::RadarUsing(dcso3::controller::AirRadarUsing::ForContinuousSearch))),
                            dcso3::controller::Task::WrappedOption(dcso3::controller::AiOption::Air(dcso3::controller::AirOption::ReactionOnThreat(dcso3::controller::AirReactionToThreat::AllowAbortMission))),
                            dcso3::controller::Task::WrappedOption(dcso3::controller::AiOption::Air(dcso3::controller::AirOption::Silence(false))),
                            *first.task.clone()
                        ];
                        *first.task = dcso3::controller::Task::ComboTask(opts);
                    }
                }

                if points.is_empty() {
                    // No waypoint 0 to turn into a parking start, so the rest
                    // of the group table must not claim one either -- units
                    // pinned to parking spots under a route that never says
                    // "take off from parking" spawns worse than the plain
                    // template does.
                    parking_plan.clear();
                    parking_fallback = None;
                    parking_anchor = None;
                    ground_start = false;
                }

                if parking_anchor.is_some() || ground_start {
                    // An `uncontrolled` flight parks and never starts its
                    // engines, and a non-zero `start_time` makes DCS hold the
                    // group as a scheduled spawn instead of putting it on the
                    // ramp now.
                    template.group.raw_set("uncontrolled", false)?;
                    template.group.raw_set("start_time", 0)?;
                }
            }

            if parking_anchor.is_none() {
                // Waypoint 0 only round-trips its field binding now that the
                // `airdromeId` key is spelled the way DCS spells it. Everywhere
                // we are NOT deliberately building a parking start, drop the
                // template's own binding the way the old misspelling did:
                // bflib places these groups where the campaign says, and a
                // stale airdromeId would drag the spawn back to whatever field
                // the mission editor parked the template at.
                if let Some(first) = points.first_mut() {
                    first.airdrome_id = None;
                    first.helipad = None;
                }
            }
            // An aircraft starting in the air (no parking start, waypoint 0 a
            // plain turning point) flies off at its unit table's `speed`,
            // which is whatever the template was saved with -- zero for a
            // group parked on the ramp in the ME. Give it waypoint 0's speed
            // instead, so it doesn't appear near the stall. (A ground start
            // has a TakeOff* waypoint 0, so it never matches.)
            let air_start_speed = if parking_anchor.is_none()
                && matches!(template.category, GroupKind::Plane | GroupKind::Helicopter)
            {
                points
                    .first()
                    .filter(|p| p.typ == PointType::TurningPoint && p.speed > 0.)
                    .map(|p| p.speed)
            } else {
                None
            };
            if !points.is_empty() {
                route.set_points(points).context("setting points")?;
            }
            if parking_anchor.is_some() {
                // `formation_template` is part of every waypoint DCS writes and
                // it has no MissionPoint field, so stamp it on the raw table.
                // An absent one is not fatal on its own, but a parking start is
                // exactly where DCS is fussiest about a well-formed waypoint.
                if let Ok(pts) = route.raw_get::<LuaTable>("points")
                    && let Ok(wp0) = pts.raw_get::<LuaTable>(1)
                {
                    let _ = wp0.raw_set("formation_template", "");
                }
            }
            let by_tname: FxHashMap<&str, &SpawnedUnit> =
                alive_units.iter().map(|u| (u.template_name.as_str(), *u)).collect();
            let alive = {
                let units = template.group.units().context("getting units")?;
                let mut i = 1;
                while i as usize <= units.len() {
                    let unit = units.get(i)?;
                    match by_tname.get(unit.name()?.as_str()) {
                        None => units.remove(i)?,
                        Some(su) => {
                            if su.tags.contains(UnitTag::AWACS) {
                                let stn = String::from(format_compact!(
                                    "{:005o}",
                                    self.awacs_stn
                                ));
                                if let Ok(props) =
                                    unit.raw_get::<LuaTable>("AddPropAircraft")
                                {
                                    self.awacs_stn -= 1;
                                    props.raw_set("STN_L16", stn)?;
                                }
                            }
                            unit.raw_remove("unitId")?;
                            if let Ok(skill) = unit.raw_get::<String>("skill")
                                && matches!(skill.as_str(), "Client" | "Player")
                            {
                                unit.raw_set("skill", "Excellent")?;
                            }
                            if matches!(
                                template.category,
                                GroupKind::Plane | GroupKind::Helicopter
                            ) && let Some(skill) = self.cfg.ai_air_skill
                            {
                                unit.raw_set("skill", skill.as_str())?;
                            }
                            if matches!(
                                template.category,
                                GroupKind::Plane | GroupKind::Helicopter
                            ) {
                                // Never worth losing the spawn over.
                                if let Err(e) = self.ensure_launch_fuel(
                                    spctx.lua(),
                                    &group.template_name,
                                    &unit,
                                ) {
                                    warn!(
                                        "[SPAWN] {} could not check its template's fuel load: {e:?}",
                                        group.name
                                    );
                                }
                            }
                            // A parking start is a property of the whole group
                            // table, not just waypoint 0: DCS wants each unit
                            // physically on its spot, at field elevation BARO,
                            // with `parking` naming the spot. Units left at
                            // their persisted position out over the objective
                            // are what makes DCS throw the ground start away
                            // and spawn the flight in the air.
                            match parking_plan.get(i as usize - 1) {
                                Some(spot) => {
                                    unit.set_pos(Vector2::new(
                                        spot.pos.0.x,
                                        spot.pos.0.z,
                                    ))?;
                                    unit.set_alt(spot.pos.0.y)?;
                                    unit.set_alt_type("BARO")?;
                                    unit.set_parking(spot.term_index)?;
                                }
                                None => match parking_fallback {
                                    Some((pos, elev)) => {
                                        // Ground start with no spot of our own
                                        // -- sit on the field and let DCS place
                                        // us. Any parking id inherited from the
                                        // template points at another airfield.
                                        unit.clear_parking()?;
                                        unit.set_pos(pos)?;
                                        unit.set_alt(elev)?;
                                        unit.set_alt_type("BARO")?;
                                    }
                                    None => {
                                        unit.set_pos(su.pos)?;
                                        unit.set_alt(su.position.p.y)?;
                                        if let Some(speed) = air_start_speed {
                                            // A parked template's spot
                                            // belongs to an airfield this
                                            // flight is nowhere near.
                                            unit.clear_parking()?;
                                            unit.raw_set("speed", speed)?;
                                        }
                                    }
                                },
                            }
                            unit.set_heading(su.heading)?;
                            unit.set_name(su.name.clone())?;
                            i += 1;
                        }
                    }
                }
                let lead = if matches!(template.category, GroupKind::Vehicle) {
                    keep_fixed_structures_out_of_lead(&template.group.raw_get("units")?)?
                } else {
                    Lead::Ok
                };
                match lead {
                    Lead::Ok => (),
                    Lead::Reordered => info!(
                        "[SPAWN] {}: moved a fixed structure out of the lead, DCS crashes \
                         creating a column it leads",
                        group.name
                    ),
                    Lead::OnlyFixed => warn!(
                        "[SPAWN] {} not spawned: its only surviving units are fixed structures, \
                         and DCS crashes creating a column one of them leads",
                        group.name
                    ),
                }
                !units.is_empty() && !matches!(lead, Lead::OnlyFixed)
            };
            (template, alive)
        };
        if !alive {
            record_perf(&mut perf.spawn, ts);
            Ok(None)
        } else {
            // For a parking start the group's own x/y has to be the lead
            // unit's spot. The centroid of the persisted unit positions is
            // wherever the flight was notionally created (out over the
            // objective) and disagrees with waypoint 0, which DCS resolves by
            // air-starting.
            let point = match parking_anchor {
                Some(anchor) => anchor,
                None => centroid2d(points.iter().copied()),
            };
            template.group.set_pos(point)?;
            /*
            let radius = points
                .iter()
                .map(|p: &Vector2| na::distance_squared(&(*p).into(), &point.into()))
                .fold(0., |acc, d| if d > acc { d } else { acc });
            let radius = radius.sqrt();
            spctx.remove_junk(point, radius * 1.10).with_context(|| {
                format_compact!("removing junk before spawn of {}", group.template_name)
            })?;
            */
            // Check if this group should be linked to a carrier
            // First, re-establish carrier link for crates that originated from carrier objectives
            // (this link is lost on save/load since carrier_linked_groups is ephemeral)
            if !self.carrier_linked_groups.contains_key(&group.id)
                && let DeployKind::Crate { origin, .. } = &group.origin
            {
                // Check if the origin objective is a carrier group
                if let Some(obj) = persisted.objectives.get(origin)
                    && let ObjectiveKind::CarrierGroup { carrier_template, .. } =
                        &obj.kind
                    && !carrier_template.is_empty()
                {
                    // carrier_template is the GROUP template name (e.g., "RCARRIER").
                    // Unit template_names are mission editor names (e.g., "Kurznetsov"),
                    // which don't necessarily start with the group name.
                    // Match by GROUP membership instead: find groups matching carrier_template,
                    // then look at their units.
                    'carrier_search: for (_, cg) in &persisted.groups {
                        if cg.template_name.starts_with(carrier_template.as_str())
                            && cg.side == group.side
                        {
                            for uid in cg.units.into_iter() {
                                if let Some(cu) = persisted.units.get(uid)
                                    && !cu.dead
                                {
                                    if Unit::get_by_name(spctx.lua(), &cu.template_name)
                                        .is_ok()
                                    {
                                        info!(
                                            "[CARRIER_LINK] Re-establishing link for crate {:?} to carrier '{}'",
                                            group.id, cu.template_name
                                        );
                                        self.carrier_linked_groups
                                            .insert(group.id, cu.template_name.clone());
                                        break 'carrier_search;
                                    }
                                    if Unit::get_by_name(spctx.lua(), &cu.name).is_ok() {
                                        info!(
                                            "[CARRIER_LINK] Re-establishing link for crate {:?} to carrier '{}' (bflib name)",
                                            group.id, cu.name
                                        );
                                        self.carrier_linked_groups
                                            .insert(group.id, cu.name.clone());
                                        break 'carrier_search;
                                    }
                                }
                            }
                        }
                    }
                }
            }
            // Crates spawn from one shared template per side (crate_template /
            // c130_cargo_template / helo_cargo_template); per-crate weight
            // override is applied to the cloned template's single unit here,
            // right before spawn. Both the C-130 and helicopters load crates
            // into an internal cargo bay (not a DCS sling-load hook), so the
            // weight override applies uniformly to all crate templates.
            //
            // The `dcs_type` reskin is C-130-only: helo_cargo_template
            // (RCRATE_HELO/BCRATE_HELO) already IS the correct helicopter
            // crate model per side -- reskinning it to a crate's configured
            // dcs_type (meant for the C-130 pallet model) replaced that model
            // with one whose baked-in default mass ignored our weight
            // override, which is why helo crates always showed the same
            // weight regardless of config.
            if let DeployKind::Crate { spec, .. } = &group.origin {
                let is_helo_template = self
                    .cfg
                    .helo_cargo_template
                    .values()
                    .any(|t| t.as_str() == group.template_name.as_str());
                match template.group.units() {
                    Ok(units) => match units.get(1) {
                        Ok(unit) => {
                            if !is_helo_template
                                && let Some(dcs_type) = spec.dcs_type.clone()
                            {
                                unit.set_typ(dcs_type)?;
                            }
                            unit.set_mass(spec.weight)?;
                            info!(
                                "[CRATE_MASS] set mass={}kg on template {} (unit type after override: {:?}) for crate {}",
                                spec.weight,
                                group.template_name,
                                unit.typ(),
                                spec.name
                            );
                        }
                        Err(e) => warn!(
                            "[CRATE_MASS] template {} has no unit at index 1, cannot set mass={}kg: {e:?}",
                            group.template_name, spec.weight
                        ),
                    },
                    Err(e) => warn!(
                        "[CRATE_MASS] template {} has no units() table, cannot set mass={}kg: {e:?}",
                        group.template_name, spec.weight
                    ),
                }
            }
            if let (Some((wh, field)), Some(_)) =
                (start_warehouse.as_ref(), parking_anchor)
                && let Err(e) =
                    stock_for_ground_start(wh, &template.group, &group.name, field)
            {
                warn!(
                    "[GROUND_START] {} could not stock {field}'s warehouse for its start: {e:?}",
                    group.name
                );
            }
            let carrier_link_id = self.carrier_linked_groups.remove(&group.id);
            let spawned =
                spctx.spawn_with_link(template, carrier_link_id).with_context(|| {
                    format_compact!("spawning template {}", group.template_name)
                })?;
            match &spawned {
                Spawned::Static(oid) => {
                    self.object_id_by_gid.insert(group.id, oid.clone());
                    self.gid_by_object_id.insert(oid.clone(), group.id);
                }
                Spawned::Group(g) => {
                    let oid = g.object_id()?.erased();
                    self.object_id_by_gid.insert(group.id, oid.clone());
                    self.gid_by_object_id.insert(oid, group.id);
                    let gci = match &group.origin {
                        DeployKind::Deployed { spec, .. } => spec.gci.as_ref(),
                        _ => None,
                    };
                    if let Some(gci) = gci
                        && let Some(unit) =
                            g.get_units()?.into_iter().filter_map(|u| u.ok()).next()
                    {
                        let controller = unit
                            .get_controller()
                            .context("getting GCI unit controller")?;
                        controller
                            .set_command(dcso3::controller::Command::ActivateGci {
                                unit: unit.id()?,
                                // centred on the station
                                center: Vector2::new(0., 0.),
                                channel: gci.channel,
                                radius: gci.radius,
                            })
                            .context("activating GCI station")?;
                    }
                    // Player-deployed air defence comes up hot. DCS spawns a
                    // ground group in AlarmState::Auto, in which a lone
                    // launcher / short-range SAM with no external cueing often
                    // never powers its radar on -- the player unpacks a SAM
                    // and it just sits there dark. Force AlarmState::Red so it
                    // searches and engages immediately; IADN EMCON explicitly
                    // skips player-deployed groups (see ewr.rs) so this isn't
                    // overridden on the next tick. Best effort -- never abort
                    // a spawn.
                    if let DeployKind::Deployed { .. } = &group.origin
                        && (group.tags.contains(UnitTag::SAM)
                            || group.tags.contains(UnitTag::AAA))
                        && let Ok(con) = g.get_controller()
                        && let Err(e) =
                            con.set_option(dcso3::controller::AiOption::Ground(
                                dcso3::controller::GroundOption::AlarmState(
                                    dcso3::controller::AlarmState::Red,
                                ),
                            ))
                    {
                        warn!(
                            "failed to set AlarmState::Red on deployed AD group {}: {e:?}",
                            group.name
                        );
                    }
                    // (Re)light this objective's auto-navaid if this group is its
                    // designated beacon host. Best effort -- never abort a spawn.
                    if self.cfg.navaids.enabled
                        && let DeployKind::Objective { origin } = &group.origin
                        && let Some(navs) = persisted.navaids.get(origin)
                    {
                        for nav in navs {
                            if nav.host_gid == Some(group.id)
                                && let Err(e) = crate::navaids::activate_on_group(g, nav)
                            {
                                warn!(
                                    "navaid activation failed for objective {origin:?}: {e:?}"
                                );
                            }
                        }
                    }
                }
            }
            record_perf(&mut perf.spawn, ts);
            Ok(Some(spawned))
        }
    }
}

#[cfg(test)]
mod airfield_kind_tests {
    use super::*;

    /// Air cargo dispatched from a hub air-starts on purpose; only an
    /// objective that should have a field is worth a warning when none
    /// resolves (the IL-76/C-17 logistics flights warned on every dispatch).
    #[test]
    fn hubs_have_no_field_airbases_do() {
        assert!(!kind_has_dcs_airfield(&ObjectiveKind::Logistics));
        assert!(!kind_has_dcs_airfield(&ObjectiveKind::NavalBase));
        assert!(!kind_has_dcs_airfield(&ObjectiveKind::CommandCenter));
        assert!(kind_has_dcs_airfield(&ObjectiveKind::Airbase));
        assert!(kind_has_dcs_airfield(&ObjectiveKind::Fob));
    }
}

#[cfg(test)]
mod death_tests {
    use super::*;
    use chrono::Duration;

    #[test]
    fn a_wreck_is_left_alone_then_cleared() {
        let mut e = Ephemeral::default();
        let t0 = e.now();
        let gid = GroupId::from(7);
        e.push_wreck(gid, "Bandit".into());
        e.clear_wrecks(t0 + Duration::seconds(WRECK_SECS - 5));
        assert!(e.despawnq.is_empty(), "still falling");
        e.clear_wrecks(e.now() + Duration::seconds(WRECK_SECS + 1));
        assert_eq!(e.despawnq, [(gid, Despawn::GroupByName("Bandit".into()))]);
        assert!(e.wrecks.is_empty());
    }

    #[test]
    fn a_flight_lost_before_it_spawned_leaves_no_wreck() {
        let mut e = Ephemeral::default();
        let gid = GroupId::from(7);
        e.push_spawn(gid);
        e.push_wreck(gid, "Bandit".into());
        assert!(e.spawnq.is_empty() && e.wrecks.is_empty());
    }
}

#[cfg(test)]
mod clock_tests {
    use super::*;
    use chrono::{Duration, TimeZone};

    /// A campaign timer measured on the campaign clock: a pause, however
    /// long on the wall clock, doesn't run it down.
    #[test]
    fn ramp_block_survives_a_pause() {
        let mut e = Ephemeral::default();
        let t0 = Utc.with_ymd_and_hms(2026, 10, 27, 12, 0, 0).unwrap();
        e.clock.start(t0, 0.);
        let oid = ObjectiveId::from(1);
        e.ramp_blocked.insert(oid, e.now());
        // 29 minutes of play
        e.clock.advance(29. * 60.);
        assert!(e.ramp_blocked(&oid));
        // the server stands paused for hours: model time doesn't move, and
        // the first tick after it reads the same model time
        e.clock.advance(29. * 60.);
        assert!(e.ramp_blocked(&oid), "the pause did not count");
        // two more minutes of play and it is over
        e.clock.advance(31. * 60.);
        assert!(!e.ramp_blocked(&oid));
        assert_eq!(e.now(), t0 + Duration::minutes(31));
    }
}

/// Which units of a carrier template to spawn, by index: the ones `alive`
/// says the db holds afloat.
fn live_template_units<'a>(
    names: impl IntoIterator<Item = &'a str>,
    alive: impl Fn(&str) -> bool,
) -> Vec<usize> {
    names.into_iter().enumerate().filter(|(_, n)| alive(n)).map(|(i, _)| i).collect()
}

#[cfg(test)]
mod carrier_spawn_tests {
    use super::*;

    /// Zobrist's Black Sea Fleet: three of five ships sunk. Only the two
    /// afloat go back into DCS, the sunk ones don't return as untracked
    /// ghosts.
    #[test]
    fn sunk_ships_stay_out_of_a_respawned_task_force() {
        let names = ["MOSCOW", "REZKY", "REZKY-2", "ALBATROS", "ELNYA"];
        let afloat = ["MOSCOW", "ALBATROS"];
        let keep = live_template_units(names, |n| afloat.contains(&n));
        assert_eq!(keep, vec![0, 3]);
        // all sunk: nothing to spawn
        assert!(live_template_units(names, |_| false).is_empty());
        // none sunk: the whole template
        assert_eq!(live_template_units(names, |_| true).len(), 5);
    }
}
