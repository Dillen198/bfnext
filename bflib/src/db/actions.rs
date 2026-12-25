use super::{Db, MapM, objective::Objective};
use crate::{
    admin,
    db::{
        cargo::Oldest,
        ephemeral::LaunchRequest,
        group::{DeployKind, LaunchField, is_launch_kind},
        tasks::TaskId,
    },
    group, group_mut,
    jtac::{JtId, Jtacs, aim_and_fire_route, group_facing},
    objective,
    spawnctx::{SpawnCtx, SpawnLoc},
    unit_mut,
};
use anyhow::{Context, Ok, Result, anyhow, bail};
use bfprotocols::{
    cfg::{
        Action, ActionGeoLimit, ActionKind, AiPlaneCfg, AiPlaneKind, ArtilleryCfg,
        AwacsCfg, BomberCfg, DeployableCfg, DeployableKind, DroneCfg, LimitEnforceTyp,
        MATERIEL_ITEM, MoveCfg, NavalCruiseMissileCfg, NukeCfg, ReconCfg, ReinforceCfg,
        RemoveTaskCfg, TaskCfg, TaskTarget, UnitTag,
    },
    db::{
        group::{GroupId, UnitId},
        objective::{ObjectiveId, ObjectiveKind},
    },
    perf::PerfInner,
    stats::{EnId, Stat},
};
use chrono::{Duration, prelude::*};
use compact_str::format_compact;
use dcso3::{
    LuaVec2, LuaVec3, MizLua, String, Vector2, Vector3,
    attribute::Attribute,
    centroid2d, change_heading,
    coalition::Side,
    controller::{
        ActionTyp, AiOption, AltType, BeaconSystem, BeaconType, Command, GroundRoe,
        MissionPoint, NavalOption, OrbitPattern, PointType, TacanBand, Task, TurnMethod,
    },
    env::miz::MizIndex,
    group::Group,
    land::Land,
    net::Ucid,
    object::DcsObject,
    pointing_towards2,
    trigger::{MarkId, Modulation, Trigger},
    unit::Unit,
    world::World,
};
use enumflags2::BitFlags;
use fxhash::FxHashSet;
use log::{error, info, warn};
use rand::{Rng, thread_rng};
use smallvec::{SmallVec, smallvec};
use std::{cmp::max, vec};

/// A bomber flight launches at least this far from its target when any field
/// that far has room (else from 10 km, like every other flight).
const BOMBER_REAR_LAUNCH_M: f64 = 100_000.;

/// Build the task that activates a TACAN beacon for an AI aircraft, if the
/// action's config asked for one. Falls back to the first 3 alphanumeric
/// characters of the action's name (uppercased) as the morse callsign when
/// `tacan_callsign` isn't set. `frequency` is a placeholder within the
/// TACAN L-band -- DCS derives the actual beacon frequency from `channel`
/// and `mode_channel` when both are present.
fn tacan_beacon_task(pl: &AiPlaneCfg, name: &str, system: BeaconSystem) -> Option<Task> {
    let channel = pl.tacan_channel?;
    let band = pl.tacan_band.clone().unwrap_or(TacanBand::Y);
    let callsign = pl.tacan_callsign.clone().unwrap_or_else(|| {
        name.chars()
            .filter(|c| c.is_ascii_alphanumeric())
            .take(3)
            .collect::<std::string::String>()
            .to_uppercase()
            .into()
    });
    Some(Task::WrappedCommand(Command::ActivateBeacon {
        typ: BeaconType::TACAN,
        system,
        name: None,
        callsign,
        frequency: 1_088_000_000,
        channel: Some(channel as i64),
        mode_channel: Some(band),
        aa: Some(true),
        bearing: Some(true),
    }))
}

/// Build the task that sets an AI aircraft's DCS callsign, if the action's
/// config asked for one. `callsign_id` is DCS's own numeric callsign-family
/// id (the same one in the Mission Editor's group "Callsign" dropdown for
/// that aircraft category) -- we don't map friendly names to ids ourselves
/// since the valid set differs by aircraft category and has changed across
/// DCS versions.
fn callsign_command_task(pl: &AiPlaneCfg) -> Option<Task> {
    let callname = pl.callsign_id?;
    let number = pl.callsign_number.unwrap_or(1);
    Some(Task::WrappedCommand(Command::SetCallsign { callname, number }))
}

#[derive(Debug, Clone)]
pub struct WithPos<T> {
    pub cfg: T,
    pub pos: Vector2,
}

#[derive(Debug, Clone)]
pub struct WithObj<T> {
    pub cfg: T,
    pub oid: ObjectiveId,
}

#[derive(Debug, Clone)]
pub struct WithFromTo<T> {
    pub cfg: T,
    pub from: ObjectiveId,
    pub to: ObjectiveId,
}

#[derive(Debug, Clone)]
pub struct WithPosAndGroup<T> {
    pub cfg: T,
    pub pos: Vector2,
    pub group: GroupId,
}

#[derive(Debug, Clone)]
pub struct WithJtac<T> {
    pub cfg: T,
    pub jtac: JtId,
}

/// Where a tasking board entry is being posted: at one of the player's map
/// marks, or against an objective.
#[derive(Debug, Clone)]
pub enum TaskAt {
    Pos(Vector2),
    Obj(ObjectiveId),
}

#[derive(Debug, Clone)]
pub struct AddTaskArgs {
    pub cfg: TaskCfg,
    /// Task type name from the config, e.g. "CAP".
    pub kind: String,
    pub at: TaskAt,
}

#[derive(Debug, Clone)]
pub struct WithTask<T> {
    pub cfg: T,
    pub task: TaskId,
}

#[derive(Debug, Clone)]
pub enum ActionArgs {
    Tanker(WithPos<AiPlaneCfg>),
    Awacs(WithPos<AwacsCfg>),
    Bomber(WithJtac<BomberCfg>),
    CruiseMissileSpawn(WithPos<AiPlaneCfg>),
    Fighters(WithPos<AiPlaneCfg>),
    FightersWaypoint(WithPosAndGroup<()>),
    Attackers(WithPos<AiPlaneCfg>),
    AttackersWaypoint(WithPosAndGroup<()>),
    Sead(WithPos<AiPlaneCfg>),
    SeadWaypoint(WithPosAndGroup<()>),
    Drone(WithPos<DroneCfg>),
    DroneWaypoint(WithPosAndGroup<()>),
    Nuke(WithPos<NukeCfg>),
    TankerWaypoint(WithPosAndGroup<()>),
    AwacsWaypoint(WithPosAndGroup<()>),
    CruiseMissileWaypoint(WithPosAndGroup<()>),
    Paratrooper(WithPos<DeployableCfg>),
    Deployable(WithPos<DeployableCfg>),
    LogisticsRepair(WithObj<AiPlaneCfg>),
    LogisticsTransfer(WithFromTo<AiPlaneCfg>),
    Move(WithPosAndGroup<MoveCfg>),
    Rtb(WithPosAndGroup<()>),
    CarrierWaypoint(WithPosAndGroup<()>),
    CarrierRepair(WithObj<()>),
    CarrierRespawn(WithObj<()>),
    NavalCruiseMissileStrike(WithObj<NavalCruiseMissileCfg>),
    Strike(WithPos<bfprotocols::cfg::StrikeCfg>),
    /// Player-triggered indirect fire support (artillery / armor barrage at a map-mark position).
    Artillery(WithPos<ArtilleryCfg>),
    /// Player-triggered reconnaissance flight over a map-mark position.
    Recon(WithPos<ReconCfg>),
    /// Post a task to the coalition tasking board.
    AddTask(AddTaskArgs),
    /// Take a task back off the coalition tasking board.
    RemoveTask(WithTask<RemoveTaskCfg>),
    /// Send a reinforcement convoy to a friendly objective.
    Reinforce(WithObj<ReinforceCfg>),
    /// Fly an AI Fat Cow to a map-mark position.
    FatCow(WithPos<bfprotocols::cfg::FatCowActionCfg>),
}

impl ActionArgs {
    pub fn parse(
        db: &mut Db,
        action: &ActionKind,
        lua: MizLua,
        side: Side,
        s: &str,
    ) -> Result<Self> {
        fn get_key_pos(
            db: &mut Db,
            lua: MizLua,
            side: Side,
            key: &str,
        ) -> Result<Vector2> {
            let mut found: SmallVec<[(MarkId, Vector2); 4]> = smallvec![];
            for mk in World::singleton(lua)?.get_mark_panels()? {
                let mk = mk?;
                if mk.side.is_match(&side) && mk.text.as_str().trim() == key.trim() {
                    let pos = Vector2::new(mk.pos.0.x, mk.pos.0.z);
                    found.push((mk.id, pos));
                }
            }
            if found.is_empty() {
                Err(anyhow!("key {key} was not found"))
            } else if found.len() > 1 {
                Err(anyhow!(
                    "key {key} was found {} times, make sure to choose a unique key",
                    found.len()
                ))
            } else {
                db.ephemeral.msgs().delete_mark(found[0].0);
                Ok(found[0].1)
            }
        }
        fn get_closest_base(
            db: &mut Db,
            lua: MizLua,
            side: Side,
            key: &str,
        ) -> Result<Vector2> {
            let mut found: SmallVec<[(MarkId, Vector2); 4]> = smallvec![];
            for mk in World::singleton(lua)?.get_mark_panels()? {
                let mk = mk?;
                if mk.side.is_match(&side) && mk.text.as_str().trim() == key.trim() {
                    let pos = Vector2::new(mk.pos.0.x, mk.pos.0.z);
                    found.push((mk.id, pos));
                }
            }
            if found.is_empty() {
                Err(anyhow!("key {key} was not found"))
            } else if found.len() > 1 {
                Err(anyhow!(
                    "key {key} was found {} times, make sure to choose a unique key",
                    found.len()
                ))
            } else {
                db.ephemeral.msgs().delete_mark(found[0].0);
                let key_pos = found[0].1;
                let mut min_dist = f64::MAX;
                {
                    let mut closest_base = None;
                    for (_id, obj) in db.objectives() {
                        if obj.is_airbase() {
                            let obj_pos = obj.zone.pos();
                            let dist =
                                na::distance_squared(&obj_pos.into(), &key_pos.into());
                            if dist < min_dist {
                                min_dist = dist;
                                closest_base = Some(obj);
                            };
                        }
                    }
                    match closest_base {
                        Some(o) => Ok(o.zone.pos()),
                        None => bail!("no bases to rtb!"),
                    }
                }
            }
        }
        fn pos_group<T>(
            db: &mut Db,
            lua: MizLua,
            side: Side,
            c: T,
            s: &str,
        ) -> Result<WithPosAndGroup<T>> {
            match s.split_once(" ") {
                None => Err(anyhow!("expected <gid> <key>")),
                Some((gid, key)) => Ok(WithPosAndGroup {
                    cfg: c,
                    pos: get_key_pos(db, lua, side, key)?,
                    group: gid.parse()?,
                }),
            }
        }
        fn pos_closest_base<T>(
            db: &mut Db,
            lua: MizLua,
            side: Side,
            c: T,
            s: &str,
        ) -> Result<WithPosAndGroup<T>> {
            match s.split_once(" ") {
                None => Err(anyhow!("expected <gid> <key>")),
                Some((gid, key)) => Ok(WithPosAndGroup {
                    cfg: c,
                    pos: get_closest_base(db, lua, side, key)?,
                    group: gid.parse()?,
                }),
            }
        }
        fn pos<T>(
            db: &mut Db,
            lua: MizLua,
            side: Side,
            cfg: T,
            s: &str,
        ) -> Result<WithPos<T>> {
            let pos = get_key_pos(db, lua, side, s)?;
            Ok(WithPos { cfg, pos })
        }
        fn jtac<T>(cfg: T, s: &str) -> Result<WithJtac<T>> {
            Ok(WithJtac { cfg, jtac: s.parse()? })
        }
        fn obj<T>(db: &Db, cfg: T, s: &str) -> Result<WithObj<T>> {
            Ok(WithObj { cfg, oid: admin::get_airbase(db, s)? })
        }
        fn from_to<T>(db: &Db, cfg: T, s: &str) -> Result<WithFromTo<T>> {
            match s.split_once(" ") {
                None => Err(anyhow!("expected two objectives <from> <to>")),
                Some((from, to)) => Ok(WithFromTo {
                    cfg,
                    from: admin::get_airbase(db, from).context("getting from airbase")?,
                    to: admin::get_airbase(db, to).context("getting to airbase")?,
                }),
            }
        }
        match action.clone() {
            ActionKind::Tanker(c) => Ok(Self::Tanker(pos(db, lua, side, c, s)?)),
            ActionKind::Awacs(c) => Ok(Self::Awacs(pos(db, lua, side, c, s)?)),
            ActionKind::Fighters(c) => Ok(Self::Fighters(pos(db, lua, side, c, s)?)),
            ActionKind::FighersWaypoint => {
                Ok(Self::FightersWaypoint(pos_group(db, lua, side, (), s)?))
            }
            ActionKind::Attackers(c) => Ok(Self::Attackers(pos(db, lua, side, c, s)?)),
            ActionKind::AttackersWaypoint => {
                Ok(Self::AttackersWaypoint(pos_group(db, lua, side, (), s)?))
            }
            ActionKind::Sead(c) => Ok(Self::Sead(pos(db, lua, side, c, s)?)),
            ActionKind::SeadWaypoint => {
                Ok(Self::SeadWaypoint(pos_group(db, lua, side, (), s)?))
            }
            ActionKind::Drone(c) => Ok(Self::Drone(pos(db, lua, side, c, s)?)),
            ActionKind::DroneWaypoint => {
                Ok(Self::DroneWaypoint(pos_group(db, lua, side, (), s)?))
            }
            ActionKind::Nuke(c) => Ok(Self::Nuke(pos(db, lua, side, c, s)?)),
            ActionKind::Paratrooper(c) => {
                Ok(Self::Paratrooper(pos(db, lua, side, c, s)?))
            }
            ActionKind::Deployable(c) => Ok(Self::Deployable(pos(db, lua, side, c, s)?)),
            ActionKind::FatCow(c) => Ok(Self::FatCow(pos(db, lua, side, c, s)?)),
            ActionKind::LogisticsRepair(c) => Ok(Self::LogisticsRepair(obj(db, c, s)?)),
            ActionKind::LogisticsTransfer(c) => {
                Ok(Self::LogisticsTransfer(from_to(db, c, s)?))
            }
            ActionKind::AwacsWaypoint => {
                Ok(Self::AwacsWaypoint(pos_group(db, lua, side, (), s)?))
            }
            ActionKind::TankerWaypoint => {
                Ok(Self::TankerWaypoint(pos_group(db, lua, side, (), s)?))
            }
            ActionKind::Bomber(c) => Ok(Self::Bomber(jtac(c, s)?)),
            ActionKind::Strike(c) => Ok(Self::Strike(pos(db, lua, side, c, s)?)),
            ActionKind::Move(c) => Ok(Self::Move(pos_group(db, lua, side, c, s)?)),
            ActionKind::CruiseMissileSpawn(c) => {
                Ok(Self::CruiseMissileSpawn(pos(db, lua, side, c, s)?))
            }
            ActionKind::Rtb => Ok(Self::Rtb(pos_closest_base(db, lua, side, (), s)?)),
            ActionKind::CruiseMissileWaypoint => {
                Ok(Self::CruiseMissileWaypoint(pos_group(db, lua, side, (), s)?))
            }
            ActionKind::CarrierWaypoint => {
                Ok(Self::CarrierWaypoint(pos_group(db, lua, side, (), s)?))
            }
            ActionKind::CarrierRepair => Ok(Self::CarrierRepair(obj(db, (), s)?)),
            ActionKind::CarrierRespawn => Ok(Self::CarrierRespawn(obj(db, (), s)?)),
            ActionKind::NavalCruiseMissileStrike(c) => {
                Ok(Self::NavalCruiseMissileStrike(obj(db, c, s)?))
            }
            ActionKind::Artillery(c) => Ok(Self::Artillery(pos(db, lua, side, c, s)?)),
            ActionKind::Recon(c) => Ok(Self::Recon(pos(db, lua, side, c, s)?)),
            ActionKind::AddTask(c) => match s.split_once(" ") {
                None => Err(anyhow!("expected <task type> <key|objective>")),
                Some((kind, rest)) => {
                    // Position tasks take a map mark key, objective tasks
                    // take an objective name -- which one is decided by the
                    // task type, not by the player.
                    let typ = c
                        .types
                        .iter()
                        .find(|t| t.name.eq_ignore_ascii_case(kind))
                        .ok_or_else(|| anyhow!("no such task type {kind}"))?;
                    let at = match typ.target {
                        TaskTarget::Position => {
                            TaskAt::Pos(get_key_pos(db, lua, side, rest)?)
                        }
                        TaskTarget::CaptureObjective
                        | TaskTarget::SupplyObjective { .. } => {
                            TaskAt::Obj(admin::get_airbase(db, rest)?)
                        }
                    };
                    Ok(Self::AddTask(AddTaskArgs {
                        kind: kind.into(),
                        cfg: c.clone(),
                        at,
                    }))
                }
            },
            ActionKind::RemoveTask(c) => {
                Ok(Self::RemoveTask(WithTask { cfg: c, task: s.trim().parse()? }))
            }
            ActionKind::Reinforce(c) => Ok(Self::Reinforce(obj(db, c, s)?)),
        }
    }

    fn pos(&self) -> Option<Vector2> {
        match self {
            Self::Attackers(c) => Some(c.pos),
            Self::AttackersWaypoint(c) => Some(c.pos),
            Self::Sead(c) => Some(c.pos),
            Self::SeadWaypoint(c) => Some(c.pos),
            Self::Awacs(c) => Some(c.pos),
            Self::AwacsWaypoint(c) => Some(c.pos),
            Self::CruiseMissileSpawn(c) => Some(c.pos),
            Self::CruiseMissileWaypoint(c) => Some(c.pos),
            Self::Bomber(_) => None,
            Self::Strike(c) => Some(c.pos),
            Self::Rtb(c) => Some(c.pos),
            Self::Deployable(c) => Some(c.pos),
            Self::FatCow(c) => Some(c.pos),
            Self::Drone(c) => Some(c.pos),
            Self::DroneWaypoint(c) => Some(c.pos),
            Self::Fighters(c) => Some(c.pos),
            Self::FightersWaypoint(c) => Some(c.pos),
            Self::LogisticsRepair(_) => None,
            Self::LogisticsTransfer(_) => None,
            Self::Move(c) => Some(c.pos),
            Self::Nuke(c) => Some(c.pos),
            Self::Paratrooper(c) => Some(c.pos),
            Self::Tanker(c) => Some(c.pos),
            Self::TankerWaypoint(c) => Some(c.pos),
            Self::CarrierWaypoint(c) => Some(c.pos),
            Self::CarrierRepair(_) => None,
            Self::CarrierRespawn(_) => None,
            Self::NavalCruiseMissileStrike(_) => None,
            Self::Artillery(c) => Some(c.pos),
            Self::Recon(c) => Some(c.pos),
            Self::AddTask(c) => match &c.at {
                TaskAt::Pos(pos) => Some(*pos),
                TaskAt::Obj(_) => None,
            },
            Self::RemoveTask(_) => None,
            Self::Reinforce(_) => None,
        }
    }
}

#[derive(Debug, Clone)]
pub struct ActionCmd {
    pub name: String,
    pub action: Action,
    pub args: ActionArgs,
}

impl ActionCmd {
    pub fn parse(db: &mut Db, lua: MizLua, side: Side, s: &str) -> Result<Self> {
        let (name, action, args) = Self::split_name(db, side, s)?;
        let args = ActionArgs::parse(db, &action.kind, lua, side, args)?;
        Ok(Self { name, action, args })
    }

    /// Find which configured action `s` starts with. Action names contain
    /// spaces ("JTAC Drone"), so splitting at the first space could never
    /// match them -- `-action JTAC Drone M1` answered `no such action JTAC`.
    /// The longest name that prefixes the command wins, case-insensitively,
    /// and the quotes and `:` players copy out of `-action help`'s
    /// `JTAC Drone: <key>` line are tolerated.
    fn split_name<'a>(
        db: &Db,
        side: Side,
        s: &'a str,
    ) -> Result<(String, Action, &'a str)> {
        let s = s.trim().trim_matches('"').trim();
        let actions = db
            .ephemeral
            .cfg
            .actions
            .get(&side)
            .ok_or_else(|| anyhow!("your side has no actions"))?;
        let found = actions
            .iter()
            .filter(|(name, _)| {
                s.len() >= name.len()
                    && s.is_char_boundary(name.len())
                    && s[..name.len()].eq_ignore_ascii_case(name)
                    && s[name.len()..]
                        .chars()
                        .next()
                        .is_none_or(|c| c.is_whitespace() || c == ':' || c == '"')
            })
            .max_by_key(|(name, _)| name.len());
        match found {
            None => {
                let first = s.split_whitespace().next().unwrap_or("");
                bail!("no such action {first}, -action help lists them")
            }
            Some((name, action)) => {
                let args = s[name.len()..]
                    .trim_start_matches(|c: char| {
                        c.is_whitespace() || c == ':' || c == '"'
                    })
                    .trim_end_matches('"')
                    .trim();
                Ok((name.clone(), action.clone(), args))
            }
        }
    }
}

// setup the awacs race track 90 degrees offset from the heading
// to the nearest enemy objective
fn racetrack_dist_and_heading(
    obj: &MapM<ObjectiveId, Objective>,
    pos: Vector2,
    enemy: Side,
) -> (f64, f64) {
    match Db::objective_near_point(obj, pos, |o| o.owner == enemy) {
        None => (9999999., 0.),
        Some((dist, hd, _)) => (dist, change_heading(hd, std::f64::consts::FRAC_PI_2)),
    }
}

/// Cost of the next nuke. The config documents a geometric discount -- each
/// nuke used divides the price by `cost_scale` again (1000, 250, 62, ... for
/// a scale of 4) -- but this used to divide by `nukes_used * cost_scale`,
/// which is linear (1000, 250, 125, 83, ...). Never below 1 point.
fn nuke_cost(base: u32, cost_scale: u8, nukes_used: u32) -> u32 {
    let div = (cost_scale as u32).max(1).checked_pow(nukes_used).unwrap_or(u32::MAX);
    max(1, base / div)
}

/// What a Move of `dist` meters costs when the action charges `unit_cost`
/// per `step` meters. Partial steps round UP and every move is at least one
/// step: rounding down made any hop shorter than one step free, so a group
/// could be walked anywhere for nothing in a string of short moves. Shared
/// with the Actions menu so the quoted price is the charged price.
pub(crate) fn move_cost(dist: f64, step: u32, unit_cost: u32) -> u32 {
    if unit_cost == 0 {
        return 0;
    }
    let steps = (dist / step.max(1) as f64).ceil().max(1.);
    // f64 -> u32 saturates, and the product must not wrap in release builds.
    (steps as u32).saturating_mul(unit_cost)
}

/// Does starting this action put a new AI group on the map? Those are the
/// actions whose `limit` is a cap on how many a side has up at once (see
/// `start_action`).
fn action_spawns_group(kind: &ActionKind) -> bool {
    match kind {
        ActionKind::Tanker(_)
        | ActionKind::Awacs(_)
        | ActionKind::Bomber(_)
        | ActionKind::Strike(_)
        | ActionKind::CruiseMissileSpawn(_)
        | ActionKind::Fighters(_)
        | ActionKind::Attackers(_)
        | ActionKind::Sead(_)
        | ActionKind::Drone(_)
        | ActionKind::Recon(_)
        | ActionKind::Paratrooper(_)
        | ActionKind::LogisticsRepair(_)
        | ActionKind::LogisticsTransfer(_)
        | ActionKind::Reinforce(_) => true,
        ActionKind::Deployable(d) => d.plane.is_some(),
        ActionKind::CruiseMissileWaypoint
        | ActionKind::Nuke(_)
        | ActionKind::FighersWaypoint
        | ActionKind::AttackersWaypoint
        | ActionKind::SeadWaypoint
        | ActionKind::DroneWaypoint
        | ActionKind::TankerWaypoint
        | ActionKind::AwacsWaypoint
        | ActionKind::Move(_)
        | ActionKind::Rtb
        | ActionKind::CarrierWaypoint
        | ActionKind::CarrierRepair
        | ActionKind::CarrierRespawn
        | ActionKind::NavalCruiseMissileStrike(_)
        | ActionKind::Artillery(_)
        | ActionKind::AddTask(_)
        | ActionKind::RemoveTask(_)
        // Its helicopter is a helo mission, not an action group; its limit
        // is counted from those (see start_action_inner).
        | ActionKind::FatCow(_) => false,
    }
}

/// Can a waypoint-style action (`waypoint`) be applied to an action group
/// that was spawned as `group`? The mission builders enforce the same pairing
/// and refuse anything else; the Actions menu uses this to only list the
/// groups an entry can actually move.
pub(crate) fn waypoint_accepts(waypoint: &ActionKind, group: &ActionKind) -> bool {
    match (waypoint, group) {
        (ActionKind::AttackersWaypoint, ActionKind::Attackers(_))
        | (ActionKind::SeadWaypoint, ActionKind::Sead(_))
        | (ActionKind::AwacsWaypoint, ActionKind::Awacs(_))
        | (ActionKind::CruiseMissileWaypoint, ActionKind::CruiseMissileSpawn(_))
        | (ActionKind::FighersWaypoint, ActionKind::Fighters(_))
        | (ActionKind::TankerWaypoint, ActionKind::Tanker(_))
        | (ActionKind::DroneWaypoint, ActionKind::Drone(_)) => true,
        // Everything `ai_rtb_mission` knows how to fly home. A group already
        // on its way home has kind Rtb and is not listed again.
        (
            ActionKind::Rtb,
            ActionKind::Tanker(_)
            | ActionKind::Awacs(_)
            | ActionKind::Bomber(_)
            | ActionKind::Strike(_)
            | ActionKind::CruiseMissileSpawn(_)
            | ActionKind::Drone(_)
            | ActionKind::Recon(_)
            | ActionKind::Sead(_)
            | ActionKind::Fighters(_)
            | ActionKind::Attackers(_),
        ) => true,
        _ => false,
    }
}

fn group_position(lua: MizLua, name: &str) -> Result<Vector2> {
    let pos = Group::get_by_name(lua, name)
        .context("getting group")?
        .get_unit(1)
        .context("getting unit")?
        .get_point()?;
    Ok(Vector2::new(pos.x, pos.z))
}

/// One thing a strike attacks; `Db::strike_mission` turns each into a DCS
/// attack task.
#[derive(Debug, Clone, Copy)]
enum StrikeAim {
    Bomb(Vector2),
    MapObject(Vector2),
    Group(dcso3::env::miz::GroupId),
    Runway(dcso3::airbase::RunwayId),
    Carpet(Vector2),
}

/// How far short of its target a SEAD flight holds. It used to orbit over the
/// target itself, i.e. on top of the SAM it was sent to kill.
const SEAD_STANDOFF_M: f64 = 40_000.;

/// Air defences this close to the ordered point are the flight's target.
const SEAD_TARGET_RADIUS_M: f64 = 15_000.;

/// Where a SEAD flight coming from `from` holds to work on `target`: on the
/// line it arrives along, `SEAD_STANDOFF_M` short. One that is already closer
/// goes back out along the same line.
fn sead_hold(from: Vector2, target: Vector2) -> Vector2 {
    let away = from - target;
    let dist = away.norm();
    let dir = if dist < 1. { Vector2::new(1., 0.) } else { away / dist };
    target + dir * SEAD_STANDOFF_M
}

fn group_airborne(lua: MizLua, name: &str) -> bool {
    Group::get_by_name(lua, name)
        .and_then(|g| g.get_unit(1))
        .and_then(|u| u.in_air())
        .unwrap_or(false)
}

/// AI combat flights may break off and go home when a threat engages them
/// (13 November 2026): with only "evade fire" they pressed on into SAM
/// coverage like kamikazes and, at Excellent skill, dodged most of what was
/// fired. SEAD flights keep "evade fire": the SAMs are their job.
fn threat_abort() -> Task {
    Task::WrappedOption(AiOption::Air(dcso3::controller::AirOption::ReactionOnThreat(
        dcso3::controller::AirReactionToThreat::AllowAbortMission,
    )))
}

impl Db {
    /// Launch one of `side`'s configured Fighters / Attackers / SEAD actions
    /// on the engine's own account, for air_life's AI packages. It flies the
    /// same template and mission a player's purchase would, but no player is
    /// charged or credited, and the group carries `name` rather than the
    /// action's own name, so it never occupies one of the side's `limit`
    /// slots that players buy from. Tagged `EventSpawn`: a restart drops it
    /// instead of respawning it with no tracker left to send it home.
    pub fn spawn_auto_package(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        name: String,
        action: Action,
        target: Vector2,
    ) -> Result<GroupId> {
        let plane = match &action.kind {
            ActionKind::Fighters(p) | ActionKind::Attackers(p) | ActionKind::Sead(p) => {
                p.clone()
            }
            _ => bail!("{name} is not a Fighters, Attackers or SEAD action"),
        };
        let kind = action.kind.clone();
        self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &None,
            name,
            action,
            0.,
            &WithPos { cfg: plane, pos: target },
            None,
            UnitTag::EventSpawn.into(),
            move |db, group, pos| {
                let args = WithPosAndGroup { cfg: (), pos: target, group };
                match kind {
                    ActionKind::Fighters(_) => {
                        db.ai_fighters_mission(side, None, pos, args)
                    }
                    ActionKind::Attackers(_) => {
                        db.ai_attackers_mission(side, None, pos, args)
                    }
                    _ => db.ai_sead_mission(side, None, pos, args),
                }
            },
        )
    }

    pub fn start_action(
        &mut self,
        lua: MizLua,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        jtacs: &Jtacs,
        side: Side,
        ucid: Option<Ucid>,
        cmd: ActionCmd,
    ) -> Result<()> {
        self.start_action_inner(lua, perf, spctx, idx, jtacs, side, ucid, false, cmd)
    }

    /// Start an action the side's treasury has already paid for (a command
    /// panel order). `owner` is the commander who gave it: a group it puts
    /// on the map is theirs -- they can -delete what it delivers and get the
    /// credit for it -- but they are charged nothing and refunded nothing
    /// (paid_by records them with 0 paid, and what it drops gets
    /// cost_fraction 0). Orders to existing groups (waypoints, RTB) carry no
    /// owner, so they don't hand the flight to whoever retasked it.
    #[allow(clippy::too_many_arguments)]
    pub fn start_treasury_action(
        &mut self,
        lua: MizLua,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        jtacs: &Jtacs,
        side: Side,
        owner: Option<Ucid>,
        cmd: ActionCmd,
    ) -> Result<()> {
        let owner = owner.filter(|_| action_spawns_group(&cmd.action.kind));
        self.start_action_inner(lua, perf, spctx, idx, jtacs, side, owner, true, cmd)
    }

    #[allow(clippy::too_many_arguments)]
    fn start_action_inner(
        &mut self,
        lua: MizLua,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        jtacs: &Jtacs,
        side: Side,
        ucid: Option<Ucid>,
        treasury_paid: bool,
        cmd: ActionCmd,
    ) -> Result<()> {
        let cost = match &cmd.action.kind {
            ActionKind::Nuke(nc) => {
                nuke_cost(cmd.action.cost, nc.cost_scale, self.persisted.nukes_used)
            }
            ActionKind::Paratrooper(p) => {
                let sq = self
                    .ephemeral
                    .deployable_idx
                    .get(&side)
                    .and_then(|idx| idx.squads_by_name.get(&p.name))
                    .ok_or_else(|| anyhow!("missin squad"))?;
                sq.cost + cmd.action.cost
            }
            ActionKind::Deployable(d) => {
                let dp = self
                    .ephemeral
                    .deployable_idx
                    .get(&side)
                    .and_then(|idx| idx.deployables_by_name.get(&d.name))
                    .ok_or_else(|| anyhow!("missing deployable"))?;
                dp.cost + cmd.action.cost
            }
            ActionKind::Move(_) => match &cmd.args {
                ActionArgs::Move(a) => {
                    let pos = self.group_center(&a.group)?;
                    let dist = na::distance(&pos.into(), &a.pos.into());
                    let group = group!(self, a.group)?;
                    let step = match &group.origin {
                        DeployKind::Deployed { .. } => a.cfg.deployable,
                        DeployKind::Objective { origin } => {
                            let obj = objective!(self, origin)?;
                            match obj.kind {
                                ObjectiveKind::Farp { mobile: true, .. } => {
                                    a.cfg.deployable
                                }
                                _ => bail!("can't move this unit type"),
                            }
                        }
                        DeployKind::Troop { .. } => a.cfg.troop,
                        _ => bail!("can't move this unit type"),
                    };
                    move_cost(dist, step, cmd.action.cost)
                }
                _ => cmd.action.cost,
            },
            _ => cmd.action.cost,
        };
        // The war-effort bar's tier-2 perk: cheaper actions for the side
        // pushing it.
        let cost = (cost as f64 * self.persisted.war_effort.action_cost_factor(side))
            .round() as u32;
        // the treasury already paid; the owner is charged nothing
        let cost = if treasury_paid { 0 } else { cost };
        if let Some(ucid) = ucid.as_ref() {
            if !treasury_paid && !self.ephemeral.cfg.rules.actions.check(ucid) {
                bail!("you are not authorized for actions")
            }
            match self.persisted.players.get(ucid) {
                None => bail!("unknown player {ucid}"),
                Some(player) => {
                    if cost > 0 && player.points < cost as i32 {
                        bail!(
                            "{}: this action costs {} points and you have {} points",
                            player.name,
                            cost,
                            player.points
                        )
                    }
                    if side != player.side {
                        bail!(
                            "mismatched action side {side} vs player side {}",
                            player.side
                        )
                    }
                }
            }
        }
        // `limit` caps how many of an action a side may have up at once (that
        // is how the wiki documents it). For actions that put a group on the
        // map, count the side's live groups from that action: that survives a
        // restart and frees a slot the moment a group dies, lands or is
        // deleted. The old ephemeral counter never went down while the server
        // was up and reset to zero on every restart, so it was neither a
        // concurrency cap nor a real budget. Actions with no group of their
        // own (nuke, waypoints, carrier orders, fires, tasks) have nothing to
        // count, so for those it remains a per-server-session budget.
        if let Some(limit) = cmd.action.limit {
            let n = if let ActionKind::FatCow(_) = &cmd.action.kind {
                self.ai_fat_cows_out(side, &cmd.name)
            } else if action_spawns_group(&cmd.action.kind) {
                self.persisted
                    .actions
                    .into_iter()
                    .filter_map(|gid| self.persisted.groups.get(gid))
                    .filter(|g| {
                        g.side == side
                            && matches!(&g.origin, DeployKind::Action { name, .. } if *name == cmd.name)
                    })
                    .count() as u32
            } else {
                self.ephemeral
                    .actions_taken
                    .get(&side)
                    .and_then(|m| m.get(&cmd.name))
                    .copied()
                    .unwrap_or(0)
            };
            if n >= limit {
                bail!("{side} is out of {} actions", cmd.name)
            }
        }
        if let Some(wait) = cmd.action.cooldown_secs
            && let Some(last) =
                self.ephemeral.actions_last_used.get(&side).and_then(|m| m.get(&cmd.name))
        {
            let left = wait as i64 - (self.ephemeral.now() - *last).num_seconds();
            if left > 0 {
                bail!(
                    "{} is on cooldown for {side}: available again in {} min",
                    cmd.name,
                    (left + 59) / 60
                )
            }
        }
        match cmd.action.geo_limit {
            ActionGeoLimit::Unlimited => (),
            ActionGeoLimit::NearFriendlyObjective { max } => {
                if let Some(pos) = cmd.args.pos()
                    && let Some((dist, _, _)) =
                        Db::objective_near_point(&self.persisted.objectives, pos, |obj| {
                            obj.owner == side
                        })
                    && dist > max as f64
                {
                    bail!(
                        "this action point is {dist} meters but can only be targeted within {max} meters of a friendly objective"
                    )
                }
            }
        }
        let name = cmd.name.clone();
        let spawns_group = action_spawns_group(&cmd.action.kind);
        let gid = match cmd.args {
            ActionArgs::Awacs(args) => self
                .awacs(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling awacs")?,
            ActionArgs::AwacsWaypoint(args) => {
                self.move_awacs(spctx, side, ucid, args).context("moving awacs")?
            }
            ActionArgs::Strike(args) => self
                .strike(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling strike")?,
            ActionArgs::Bomber(args) => self
                .bomber_strike(
                    perf, jtacs, spctx, idx, side, ucid, name, cmd.action, args,
                )
                .context("calling bomber strike")?,
            ActionArgs::CruiseMissileWaypoint(args) => self
                .move_cruise_missile(spctx, side, ucid, args)
                .context("moving tanker")?,
            ActionArgs::CruiseMissileSpawn(args) => self
                .cruise_missile(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling cruise missile bomber")?,
            ActionArgs::FatCow(args) => {
                self.call_ai_fat_cow(
                    lua,
                    side,
                    ucid,
                    &name,
                    cost,
                    &args.cfg,
                    args.pos,
                    self.ephemeral.now(),
                )
                .context("calling the fat cow")?;
                None
            }
            ActionArgs::Deployable(args) => self
                .ai_deploy(
                    lua,
                    perf,
                    spctx,
                    idx,
                    side,
                    ucid,
                    name,
                    cmd.action,
                    args,
                    if treasury_paid { 0. } else { 1. },
                )
                .context("calling ai deployment")?,
            ActionArgs::Fighters(args) => self
                .ai_fighters(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling ai fighters")?,
            ActionArgs::FightersWaypoint(args) => self
                .move_ai_fighters(spctx, side, ucid, args)
                .context("moving ai fighters")?,
            ActionArgs::Attackers(args) => {
                self.ai_attackers(perf, spctx, idx, side, ucid, name, cmd.action, args)?
            }
            ActionArgs::AttackersWaypoint(args) => {
                self.move_ai_attackers(spctx, side, ucid, args)?
            }
            ActionArgs::Sead(args) => {
                self.ai_sead(perf, spctx, idx, side, ucid, name, cmd.action, args)?
            }
            ActionArgs::SeadWaypoint(args) => {
                self.move_ai_sead(spctx, side, ucid, args)?
            }
            ActionArgs::Rtb(args) => {
                self.rtb(spctx, side, args).context("rtbing unit")?
            }
            ActionArgs::CarrierWaypoint(args) => self
                .carrier_waypoint(lua, side, args)
                .context("setting carrier waypoint")?,
            ActionArgs::CarrierRepair(args) => {
                self.carrier_repair(side, args).context("repairing carrier")?
            }
            ActionArgs::CarrierRespawn(args) => self
                .carrier_respawn(lua, spctx, idx, side, args)
                .context("respawning carrier")?,
            ActionArgs::NavalCruiseMissileStrike(args) => self
                .naval_cruise_missile_strike(lua, side, args)
                .context("naval cruise missile strike")?,
            ActionArgs::Drone(args) => self
                .drone(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling drone")?,
            ActionArgs::DroneWaypoint(args) => {
                self.move_drone(spctx, side, ucid, args).context("moving drone")?
            }
            ActionArgs::LogisticsRepair(args) => self
                .ai_logistics_repair(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling ai logi repair")?,
            ActionArgs::LogisticsTransfer(args) => self
                .ai_logistics_transfer(
                    perf, spctx, idx, side, ucid, name, cmd.action, args,
                )
                .context("calling ai log transfer")?,
            ActionArgs::Reinforce(args) => self
                .reinforce(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling reinforcements")?,
            ActionArgs::Nuke(args) => self.nuke(spctx, args).context("calling nuke")?,
            ActionArgs::Paratrooper(args) => self
                .paratroops(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling paratroops")?,
            ActionArgs::Tanker(args) => self
                .tanker(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling tanker")?,
            ActionArgs::TankerWaypoint(args) => {
                self.move_tanker(spctx, side, ucid, args).context("moving tanker")?
            }
            ActionArgs::Move(args) => match &ucid {
                None => bail!("ucid is required for move"),
                Some(ucid) => self
                    .move_group(spctx, side, ucid, cmd.action.penalty.unwrap_or(0), args)
                    .context("moving unit")?,
            },
            ActionArgs::Artillery(args) => self
                // An action with no player is the HQ's own.
                .artillery_strike(lua, side, ucid, ucid.is_none(), args)
                .context("calling artillery fire support")?,
            ActionArgs::Recon(args) => self
                .recon_flight(perf, spctx, idx, side, ucid, name, cmd.action, args)
                .context("calling recon flight")?,
            ActionArgs::AddTask(args) => {
                match args.at {
                    TaskAt::Pos(pos) => self
                        .add_task(
                            &args.cfg,
                            side,
                            ucid,
                            args.kind.as_str(),
                            pos,
                            self.ephemeral.now(),
                        )
                        .context("posting task")?,
                    TaskAt::Obj(oid) => self
                        .add_objective_task(
                            &args.cfg,
                            side,
                            ucid,
                            args.kind.as_str(),
                            oid,
                            self.ephemeral.now(),
                        )
                        .context("posting objective task")?,
                };
                None
            }
            ActionArgs::RemoveTask(args) => {
                self.remove_task(&args.cfg, side, ucid, &args.task)
                    .context("removing task")?;
                None
            }
        };
        if let Some(ucid) = ucid.as_ref() {
            // Remember who paid for a new group and how much. `player` on the
            // group is the *responsible party*, which a later waypoint order
            // can hand to someone else, so it can't say who to refund. Only
            // for groups this action created -- Rtb and the cruise missile
            // waypoint return the gid of an existing group.
            if spawns_group
                && let Some(gid) = gid.as_ref()
                && let Some(group) = self.persisted.groups.get_mut_cow(gid)
                && let DeployKind::Action { paid_by, .. } = &mut group.origin
            {
                *paid_by = Some((*ucid, cost));
                self.ephemeral.dirty();
            }
            self.ephemeral.stat(Stat::Action {
                by: *ucid,
                action: cmd.name.clone(),
                gid,
            });
            if cost > 0 {
                self.adjust_points(
                    ucid,
                    -(cost as i32),
                    &format!("perform action {}", cmd.name),
                );
            }
        }
        *self
            .ephemeral
            .actions_taken
            .entry(side)
            .or_default()
            .entry(cmd.name.clone())
            .or_default() += 1;
        let now = self.ephemeral.now();
        self.ephemeral
            .actions_last_used
            .entry(side)
            .or_default()
            .insert(cmd.name.clone(), now);
        Ok(())
    }

    pub(super) fn respawn_action(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        gid: GroupId,
    ) -> Result<()> {
        // Action aircraft start on the ground now, so a restart can catch one
        // still on its field -- taxiing, or holding short. Respawned where it
        // was, "in the air" at ground level, it would hit the ground at speed.
        // Within this distance of its own field (still friendly) it starts
        // up and takes off again instead; anything further out is airborne
        // and comes back in the air as before.
        const RELAUNCH_RADIUS_M: f64 = 4_000.;
        let relaunch = (|| {
            let group = self.persisted.groups.get(&gid)?;
            let DeployKind::Action {
                loc: SpawnLoc::InAir { .. }, origin: Some(oid), ..
            } = &group.origin
            else {
                return None;
            };
            let field = self.persisted.objectives.get(oid)?;
            let here = self.group_center(&gid).ok()?;
            if field.owner != group.side
                || (field.zone.pos() - here).norm() > RELAUNCH_RADIUS_M
            {
                return None;
            }
            let rotary = group.tags.contains(UnitTag::Helicopter);
            let heavy = group
                .units
                .into_iter()
                .filter_map(|u| self.persisted.units.get(u))
                .any(|u| Self::needs_big_spot(u.typ.as_str()));
            self.launch_spot(spctx.lua(), oid, rotary, heavy)?;
            Some(*oid)
        })();
        if let Some(field) = relaunch {
            info!(
                "[LAUNCH] {gid:?} was still at its field at the restart, it takes off again"
            );
            self.ephemeral
                .launch_requests
                .insert(gid, LaunchRequest { field, cold: false, open_ground: false });
        }
        let res = self.respawn_action_inner(perf, spctx, idx, gid);
        // Consumed by the spawn if there was one; an expired or dropped
        // action never spawns, so don't leave it behind.
        self.ephemeral.launch_requests.remove(&gid);
        res
    }

    fn respawn_action_inner(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        gid: GroupId,
    ) -> Result<()> {
        let now = self.ephemeral.now();
        let spawn_pos = self.group_center(&gid)?;
        let group = group!(self, gid)?;
        let side = group.side;
        if let DeployKind::Action { loc, player, spec, time, .. } = &group.origin
            && let SpawnLoc::InAir { pos, .. } = loc
        {
            let args = WithPosAndGroup { pos: *pos, group: gid, cfg: () };
            macro_rules! delete_expired {
                ($ai:expr) => {
                    if let Some(d) = $ai.duration {
                        if now - *time > Duration::hours(d as i64) {
                            self.delete_group(&gid)?;
                            return Ok(());
                        }
                    }
                };
            }
            if let ActionKind::Awacs(ai) = &spec.kind {
                delete_expired!(ai.plane);
                let player = *player;
                let mission = self
                    .awacs_mission(side, player, spawn_pos, args)
                    .context("generating awacs mission")?;
                let group = group!(self, gid)?;
                self.ephemeral.spawn_group(
                    perf,
                    &self.persisted,
                    idx,
                    spctx,
                    group,
                    mission,
                )?;
                return Ok(());
            }
            if let ActionKind::Tanker(ai) = &spec.kind {
                delete_expired!(ai);
                let player = *player;
                let mission = self
                    .tanker_mission(side, player, spawn_pos, args)
                    .context("generate tanker mission")?;
                let group = group!(self, gid)?;
                self.ephemeral.spawn_group(
                    perf,
                    &self.persisted,
                    idx,
                    spctx,
                    group,
                    mission,
                )?;
                return Ok(());
            }
            if let ActionKind::CruiseMissileSpawn(ai) = &spec.kind {
                delete_expired!(ai);
                let player = *player;
                let mission = self
                    .cruise_missile_mission(side, player, spawn_pos, args)
                    .context("generate alcm mission")?;
                let group = group!(self, gid)?;
                self.ephemeral.spawn_group(
                    perf,
                    &self.persisted,
                    idx,
                    spctx,
                    group,
                    mission,
                )?;
                return Ok(());
            }
            if let ActionKind::Drone(ai) = &spec.kind {
                delete_expired!(ai.plane);
                let player = *player;
                let mission = self
                    .drone_mission(side, player, spawn_pos, args)
                    .context("generate drone mission")?;
                let group = group!(self, gid)?;
                self.ephemeral.spawn_group(
                    perf,
                    &self.persisted,
                    idx,
                    spctx,
                    group,
                    mission,
                )?;
                return Ok(());
            }
            if let ActionKind::Fighters(ai) = &spec.kind {
                delete_expired!(ai);
                let player = *player;
                let mission = self
                    .ai_fighters_mission(side, player, spawn_pos, args)
                    .context("generate fighters mission")?;
                let group = group!(self, gid)?;
                self.ephemeral.spawn_group(
                    perf,
                    &self.persisted,
                    idx,
                    spctx,
                    group,
                    mission,
                )?;
                return Ok(());
            }
            if let ActionKind::Attackers(ai) = &spec.kind {
                delete_expired!(ai);
                let player = *player;
                let mission = self
                    .ai_attackers_mission(side, player, spawn_pos, args)
                    .context("generate ai attackers mission")?;
                let group = group!(self, gid)?;
                self.ephemeral.spawn_group(
                    perf,
                    &self.persisted,
                    idx,
                    spctx,
                    group,
                    mission,
                )?;
                return Ok(());
            }
            if let ActionKind::Sead(ai) = &spec.kind {
                delete_expired!(ai);
                let player = *player;
                let mission = self
                    .ai_sead_mission(side, player, spawn_pos, args)
                    .context("generate ai sead mission")?;
                let group = group!(self, gid)?;
                self.ephemeral.spawn_group(
                    perf,
                    &self.persisted,
                    idx,
                    spctx,
                    group,
                    mission,
                )?;
                return Ok(());
            }
        }
        // A reinforcement convoy still on the road picks the trip back up
        // from where it was. If that fails it is refunded like the rest.
        if matches!(
            &group!(self, gid)?.origin,
            DeployKind::Action {
                spec: Action { kind: ActionKind::Reinforce(_), .. },
                destination: Some(_),
                ..
            }
        ) {
            match self.respawn_reinforcements(perf, spctx, idx, gid) {
                Err(e) => warn!(
                    "could not put reinforcement convoy {gid:?} back on the road: {e:?}"
                ),
                _ => return Ok(()),
            }
        }
        // Everything else is dropped rather than respawned -- a bomber, a
        // paradrop or deployable delivery, or a logistics run can't pick its
        // flight back up mid-route. Those used to vanish with the player's
        // points. If the group still had its delivery ahead of it (destination
        // not yet reached) the action never did anything, so give the payer
        // the whole price back. One that already delivered and was only flying
        // home got what it paid for.
        let refund = match &group!(self, gid)?.origin {
            DeployKind::Action {
                spec,
                destination: Some(_),
                paid_by,
                player,
                name,
                ..
            } if matches!(
                spec.kind,
                ActionKind::Bomber(_)
                    | ActionKind::Strike(_)
                    | ActionKind::Paratrooper(_)
                    | ActionKind::Deployable(_)
                    | ActionKind::LogisticsRepair(_)
                    | ActionKind::LogisticsTransfer(_)
                    | ActionKind::Reinforce(_)
            ) =>
            {
                // Saves from before paid_by only know the flat action cost.
                paid_by
                    .or_else(|| player.map(|p| (p, spec.cost)))
                    .map(|(ucid, amount)| (ucid, amount, name.clone()))
            }
            _ => None,
        };
        self.delete_group(&gid)?;
        if let Some((ucid, amount, name)) = refund
            && amount > 0
        {
            self.adjust_points(
                &ucid,
                amount.min(i32::MAX as u32) as i32,
                &format!("refund for {name} {gid}, cancelled by a server restart before it delivered"),
            );
        }
        Ok(())
    }

    fn drone_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        spawn_point: Vector2,
        args: WithPosAndGroup<()>,
    ) -> Result<Vec<MissionPoint>> {
        self.ai_loiter_point_mission(
            side,
            ucid,
            args,
            OrbitPattern::Circle,
            spawn_point,
            |k| matches!(k, ActionKind::Drone(_)),
            || Task::ComboTask(vec![]),
            std::vec::Vec::new,
        )
    }

    fn move_drone(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        ucid: Option<Ucid>,
        args: WithPosAndGroup<()>,
    ) -> Result<Option<GroupId>> {
        let gid = args.group;
        let group = group!(self, gid)?;
        let pos = group_position(spctx.lua(), &group.name).context("getting pos")?;
        let station = args.pos;
        let mission = self
            .drone_mission(side, ucid, pos, args)
            .context("generate drone mission")?;
        self.set_station_mission(spctx, gid, station, ucid, mission)
            .context("setting ai mission")?;
        Ok(None)
    }

    fn drone(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<DroneCfg>,
    ) -> Result<Option<GroupId>> {
        Ok(Some(self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &WithPos { pos: args.pos, cfg: args.cfg.plane },
            None,
            UnitTag::HotStart.into(),
            move |db, gid, pos| {
                db.drone_mission(
                    side,
                    ucid,
                    pos,
                    WithPosAndGroup { group: gid, pos: args.pos, cfg: () },
                )
            },
        )?))
    }

    fn recon_flight(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<ReconCfg>,
    ) -> Result<Option<GroupId>> {
        use crate::db::intel::IntelSource;
        let target_pos = args.pos;
        let scan_radius = args.cfg.scan_radius_m;
        let ucid_for_report = ucid;
        let gid = self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &WithPos { pos: args.pos, cfg: args.cfg.plane },
            None,
            BitFlags::empty(),
            move |db, gid, spawn_pos| {
                db.recon_mission(
                    side,
                    ucid_for_report,
                    spawn_pos,
                    WithPosAndGroup { group: gid, pos: target_pos, cfg: () },
                )
            },
        )?;
        // Scan + cluster + feed the intel database (no LOS gate for the AI
        // recon flight -- it is assumed to have a working sensor). Only once
        // the flight is actually up: this used to run inside the mission
        // builder, ahead of a spawn that always failed, so the intel was
        // handed out and the action then errored before it was charged --
        // free, unlimited recon.
        self.apply_recon_scan(
            target_pos,
            scan_radius,
            side,
            IntelSource::ReconFlight,
            None,
            true,
            self.ephemeral.now(),
        );
        Ok(Some(gid))
    }

    /// The recon flight orbits its target like a drone. It needs its own
    /// builder because `drone_mission` only accepts Drone groups -- borrowing
    /// it made every recon spawn fail "not compatible with the selected
    /// group".
    fn recon_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        spawn_point: Vector2,
        args: WithPosAndGroup<()>,
    ) -> Result<Vec<MissionPoint>> {
        self.ai_loiter_point_mission(
            side,
            ucid,
            args,
            OrbitPattern::Circle,
            spawn_point,
            |k| matches!(k, ActionKind::Recon(_)),
            || Task::ComboTask(vec![]),
            std::vec::Vec::new,
        )
    }

    fn ai_fighters_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        spawn_pos: Vector2,
        args: WithPosAndGroup<()>,
    ) -> Result<Vec<MissionPoint>> {
        let (freq, tacan, callsign) = match &group!(self, args.group)?.origin {
            DeployKind::Action { spec, name, .. } => match &spec.kind {
                ActionKind::Fighters(pl) => (
                    pl.freq,
                    tacan_beacon_task(pl, name.as_ref(), BeaconSystem::TACAN),
                    callsign_command_task(pl),
                ),
                _ => (None, None, None),
            },
            _ => (None, None, None),
        };
        // Aircraft only (13 November 2026): DCS AI sees a helicopter even
        // sitting landed in a valley, so fighters hunting helicopters put an
        // AMRAAM into a Ka-50 that had not taken off. Helicopters are left to
        // SAMs, guns, attack helicopters and players.
        let main_task = Task::EngageTargets {
            target_types: vec![
                Attribute::Fighters,
                Attribute::MultiroleFighters,
                Attribute::BattleAirplanes,
                Attribute::Battleplanes,
            ],
            max_dist: Some(30_000.),
            priority: None,
        };
        let init_task = Task::ComboTask({
            let mut tasks = vec![
                Task::WrappedCommand(Command::SetUnlimitedFuel(true)),
                threat_abort(),
            ];
            if let Some(f) = freq {
                tasks.push(Task::WrappedCommand(Command::SetFrequency {
                    frequency: f,
                    modulation: Modulation::AM,
                    power: 25,
                }));
            }
            if let Some(t) = tacan {
                tasks.push(t);
            }
            if let Some(t) = callsign {
                tasks.push(t);
            }
            tasks.push(main_task.clone());
            tasks
        });
        self.ai_loiter_point_mission(
            side,
            ucid,
            args,
            OrbitPattern::Circle,
            spawn_pos,
            |k| matches!(k, ActionKind::Fighters(_)),
            move || init_task.clone(),
            move || vec![main_task.clone()],
        )
    }

    fn move_ai_fighters(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        ucid: Option<Ucid>,
        args: WithPosAndGroup<()>,
    ) -> Result<Option<GroupId>> {
        let gid = args.group;
        let group = group!(self, gid)?;
        let pos = group_position(spctx.lua(), &group.name)?;
        let station = args.pos;
        let mission = self
            .ai_fighters_mission(side, ucid, pos, args)
            .context("generate fighters mission")?;
        self.set_station_mission(spctx, gid, station, ucid, mission)
            .context("setting fighters mission")?;
        Ok(None)
    }

    fn ai_fighters(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<AiPlaneCfg>,
    ) -> Result<Option<GroupId>> {
        Ok(Some(self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &args,
            None,
            BitFlags::empty(),
            move |db, gid, pos| {
                db.ai_fighters_mission(
                    side,
                    ucid,
                    pos,
                    WithPosAndGroup { cfg: (), pos: args.pos, group: gid },
                )
            },
        )?))
    }

    fn ai_attackers_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        spawn_pos: Vector2,
        args: WithPosAndGroup<()>,
    ) -> Result<Vec<MissionPoint>> {
        let (freq, tacan, callsign) = match &group!(self, args.group)?.origin {
            DeployKind::Action { spec, name, .. } => match &spec.kind {
                ActionKind::Attackers(pl) => (
                    pl.freq,
                    tacan_beacon_task(pl, name.as_ref(), BeaconSystem::TACAN),
                    callsign_command_task(pl),
                ),
                _ => (None, None, None),
            },
            _ => (None, None, None),
        };
        let main_task = Task::EngageTargets {
            target_types: vec![
                Attribute::Fighters,
                Attribute::MultiroleFighters,
                Attribute::BattleAirplanes,
                Attribute::Battleplanes,
                Attribute::Helicopters,
                Attribute::AttackHelicopters,
                Attribute::GroundUnits,
                Attribute::GroundVehicles,
                Attribute::ArmedGroundUnits,
            ],
            max_dist: Some(15_000.),
            priority: None,
        };
        let init_task = Task::ComboTask({
            let mut tasks = vec![
                Task::WrappedCommand(Command::SetUnlimitedFuel(true)),
                threat_abort(),
            ];
            if let Some(f) = freq {
                tasks.push(Task::WrappedCommand(Command::SetFrequency {
                    frequency: f,
                    modulation: Modulation::AM,
                    power: 25,
                }));
            }
            if let Some(t) = tacan {
                tasks.push(t);
            }
            if let Some(t) = callsign {
                tasks.push(t);
            }
            tasks.push(main_task.clone());
            tasks
        });
        self.ai_loiter_point_mission(
            side,
            ucid,
            args,
            OrbitPattern::Circle,
            spawn_pos,
            |k| matches!(k, ActionKind::Attackers(_)),
            move || init_task.clone(),
            move || vec![main_task.clone()],
        )
    }

    fn ai_sead_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        spawn_pos: Vector2,
        args: WithPosAndGroup<()>,
    ) -> Result<Vec<MissionPoint>> {
        let (freq, tacan, callsign) = match &group!(self, args.group)?.origin {
            DeployKind::Action { spec, name, .. } => match &spec.kind {
                ActionKind::Sead(pl) => (
                    pl.freq,
                    tacan_beacon_task(pl, name.as_ref(), BeaconSystem::TACAN),
                    callsign_command_task(pl),
                ),
                _ => (None, None, None),
            },
            _ => (None, None, None),
        };
        let target = args.pos;
        let hold = sead_hold(spawn_pos, target);
        let target_types = vec![
            // Radar-guided SAM systems
            Attribute::SAM_SR,             // SAM Search Radar
            Attribute::SAM_TR,             // SAM Tracking Radar
            Attribute::SAM_LL,             // SAM Launcher
            Attribute::SAM_CC,             // SAM Command Center
            Attribute::SR_SAM,             // Short Range SAM
            Attribute::MR_SAM,             // Medium Range SAM
            Attribute::LR_SAM,             // Long Range SAM
            Attribute::SAMElements,        // SAM elements
            Attribute::SAM,                // General SAM
            Attribute::SAMRelated,         // SAM related
            Attribute::AirDefence,         // Air Defence
            Attribute::ArmedAirDefence,    // Armed Air Defence
            Attribute::AirDefenceVehicles, // Air Defence vehicles
            // EWR (Early Warning Radar) systems
            Attribute::EWR, // Early Warning Radar
            // Static and Mobile AAA that might have radar
            Attribute::StaticAAA, // Static AAA
            Attribute::MobileAAA, // Mobile AAA
        ];
        // The air defences at the target, from however far out the flight's
        // weapons reach: `EngageTargets` counts from the flight's own route,
        // which now ends short of them.
        let at_target = Task::EngageTargetsInZone {
            point: LuaVec2(target),
            zone_radius: SEAD_TARGET_RADIUS_M,
            target_types: target_types.clone(),
            priority: Some(0),
        };
        // And whatever turns up close to the way there.
        let en_route = Task::EngageTargets {
            target_types,
            max_dist: Some(15_000.), // Same range as Attackers
            priority: Some(1),
        };
        let init_task = Task::ComboTask({
            let mut tasks = vec![Task::WrappedCommand(Command::SetUnlimitedFuel(true))];
            if let Some(f) = freq {
                tasks.push(Task::WrappedCommand(Command::SetFrequency {
                    frequency: f,
                    modulation: Modulation::AM,
                    power: 25,
                }));
            }
            if let Some(t) = tacan {
                tasks.push(t);
            }
            if let Some(t) = callsign {
                tasks.push(t);
            }
            tasks.push(at_target.clone());
            tasks.push(en_route.clone());
            tasks
        });
        // The group keeps the target as its station (a restart or a held
        // order rebuilds the mission from it); only the orbit moves.
        let mut mission = self.ai_loiter_point_mission(
            side,
            ucid,
            args,
            OrbitPattern::Circle,
            spawn_pos,
            |k| matches!(k, ActionKind::Sead(_)),
            move || init_task.clone(),
            std::vec::Vec::new,
        )?;
        if let Some(wpt) = mission.last_mut() {
            wpt.pos = LuaVec2(hold);
            *wpt.task = Task::ComboTask(vec![
                Task::Orbit {
                    pattern: OrbitPattern::Circle,
                    point: Some(LuaVec2(hold)),
                    point2: None,
                    speed: Some(wpt.speed),
                    altitude: Some(wpt.alt),
                },
                at_target,
                en_route,
            ]);
        }
        Ok(mission)
    }

    fn move_ai_attackers(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        ucid: Option<Ucid>,
        args: WithPosAndGroup<()>,
    ) -> Result<Option<GroupId>> {
        let gid = args.group;
        let group = group!(self, gid)?;
        let pos = group_position(spctx.lua(), &group.name)?;
        let station = args.pos;
        let mission = self
            .ai_attackers_mission(side, ucid, pos, args)
            .context("generate attackers mission")?;
        self.set_station_mission(spctx, gid, station, ucid, mission)
            .context("setting ai mission")?;
        Ok(None)
    }

    fn move_ai_sead(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        ucid: Option<Ucid>,
        args: WithPosAndGroup<()>,
    ) -> Result<Option<GroupId>> {
        let gid = args.group;
        let group = group!(self, gid)?;
        let pos = group_position(spctx.lua(), &group.name)?;
        let station = args.pos;
        let mission = self
            .ai_sead_mission(side, ucid, pos, args)
            .context("generate sead mission")?;
        self.set_station_mission(spctx, gid, station, ucid, mission)
            .context("setting ai mission")?;
        Ok(None)
    }

    fn ai_attackers(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<AiPlaneCfg>,
    ) -> Result<Option<GroupId>> {
        Ok(Some(self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &args,
            None,
            BitFlags::empty(),
            move |db, group, pos| {
                db.ai_attackers_mission(
                    side,
                    ucid,
                    pos,
                    WithPosAndGroup { cfg: (), pos: args.pos, group },
                )
            },
        )?))
    }

    fn ai_sead(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<AiPlaneCfg>,
    ) -> Result<Option<GroupId>> {
        Ok(Some(self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &args,
            None,
            BitFlags::empty(),
            move |db, group, pos| {
                db.ai_sead_mission(
                    side,
                    ucid,
                    pos,
                    WithPosAndGroup { cfg: (), pos: args.pos, group },
                )
            },
        )?))
    }

    fn move_group(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        ucid: &Ucid,
        penalty: u32,
        args: WithPosAndGroup<MoveCfg>,
    ) -> Result<Option<GroupId>> {
        let pos = self.group_center(&args.group)?;
        let group = group_mut!(self, args.group)?;
        if group.side != side {
            bail!("can't move an enemy unit")
        }
        // Only units in DCS: a dead one put back here has no object to read
        // and was warned about on every position pass.
        for uid in &group.units {
            if self.ephemeral.object_id_by_uid.contains_key(uid) {
                self.ephemeral.units_able_to_move.insert(*uid);
            }
        }
        if penalty > 0 {
            match &mut group.origin {
                DeployKind::Deployed { player, moved_by, .. }
                | DeployKind::Troop { player, moved_by, .. }
                    if ucid != player =>
                {
                    *moved_by = Some((*ucid, penalty))
                }
                DeployKind::Action { .. }
                | DeployKind::Crate { .. }
                | DeployKind::Objective { .. }
                | DeployKind::ObjectiveDeprecated
                | DeployKind::Troop { .. }
                | DeployKind::Deployed { .. }
                | DeployKind::DownedPilot { .. }
                | DeployKind::Dismount { .. } => (),
            }
        }
        // The route, a leg at a time, and the watch on it: `ground_move`.
        let now = self.ephemeral.now();
        self.start_move(spctx.lua(), args.group, pos, args.pos, now)?;
        Ok(None)
    }

    fn rtb(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        mut args: WithPosAndGroup<()>,
    ) -> Result<Option<GroupId>> {
        let gid = args.group;
        // Nothing else checked the side: `-action <rtb> <gid>` could send the
        // other team's tanker or AWACS home.
        if group!(self, gid)?.side != side {
            bail!("can't rtb the other team's aircraft")
        }
        let mission = self
            .ai_rtb_mission(side, &mut args, || Task::ComboTask(vec![]))
            .context("generate rtb mission")?;
        self.set_ai_mission(spctx, gid, mission)?;
        Ok(Some(gid))
    }

    fn carrier_waypoint(
        &mut self,
        lua: MizLua,
        side: Side,
        args: WithPosAndGroup<()>,
    ) -> Result<Option<GroupId>> {
        info!(
            "[CARRIER_WAYPOINT] Received waypoint command for group {:?} to position {:?}",
            args.group, args.pos
        );

        // Find carrier objective by group ID. Only our own task forces: this
        // used to match any carrier holding the gid, so a player could steer
        // the enemy carrier.
        let mut carrier_info: Option<(ObjectiveId, dcso3::String)> = None;
        for (id, obj) in &self.persisted.objectives {
            if let ObjectiveKind::CarrierGroup { carrier_template: template, .. } =
                &obj.kind
            {
                if obj.owner != side {
                    continue;
                }
                info!(
                    "[CARRIER_WAYPOINT] Checking carrier group {} with template {}",
                    obj.name, template
                );
                info!(
                    "[CARRIER_WAYPOINT] Objective owner: {:?}, all groups: {:?}",
                    obj.owner, obj.groups
                );
                if !template.is_empty()
                    && let Some(groups) = obj.groups.get(&obj.owner)
                {
                    info!("[CARRIER_WAYPOINT] Carrier has groups: {:?}", groups);
                    if groups.contains(&args.group) {
                        info!(
                            "[CARRIER_WAYPOINT] MATCH! Found carrier group for {:?}",
                            args.group
                        );
                        carrier_info = Some((*id, template.clone()));
                        break;
                    }
                }
            }
        }

        if let Some((obj_id, template)) = carrier_info {
            // DCS ships steam straight at the waypoint and don't steer round
            // land: a course across a headland ran the task force into the
            // coast, where it sat for good. Refuse it and say where.
            let lead = self.persisted.groups.get(&args.group).and_then(|g| {
                g.units
                    .into_iter()
                    .filter_map(|u| self.persisted.units.get(u))
                    .find(|u| !u.dead)
                    .map(|u| u.pos)
            });
            if let Some(from) = lead {
                let land = Land::singleton(lua)?;
                let water = |p: Vector2| {
                    matches!(
                        land.get_surface_type(LuaVec2(p)),
                        std::result::Result::Ok(dcso3::land::SurfaceType::Water)
                    )
                };
                if let Some(p) = super::objective::land_on_sea_path(from, args.pos, water)
                {
                    let out_km = (p - from).norm() / 1000.;
                    warn!(
                        "[CARRIER_WAYPOINT] refused: the course from ({:.0}, {:.0}) to \
                         ({:.0}, {:.0}) leaves open water {out_km:.1} km out at ({:.0}, {:.0})",
                        from.x, from.y, args.pos.x, args.pos.y, p.x, p.y
                    );
                    bail!(
                        "the carrier group can't steer round land: that course leaves open water \
                         about {out_km:.0} km out. Pick a point with open sea all the way, or \
                         move it in legs"
                    )
                }
            }
            info!(
                "[CARRIER_WAYPOINT] Setting waypoint for carrier template: {}",
                template
            );
            // Update waypoint in database
            if let Some(obj) = self.persisted.objectives.get_mut_cow(&obj_id)
                && let ObjectiveKind::CarrierGroup { waypoint, .. } = &mut obj.kind
            {
                *waypoint = Some(args.pos);
            }

            // Command carrier group to move
            // When using Group.activate(), the unit keeps its original name (e.g. "BCARRIER-1")
            // Try to get the group directly by the template name first (for activated groups),
            // then fall back to getting unit by name (for spawned groups)
            let speed = self
                .ephemeral
                .cfg
                .carrier
                .as_ref()
                .map(|c| c.movement_speed)
                .unwrap_or(5.0);

            // First try to get group directly by template name (works for activated carriers)
            let group_result = Group::get_by_name(lua, &template).or_else(|_| {
                // Fall back to getting unit then group (works for spawned carriers)
                Unit::get_by_name(lua, &template).and_then(|u| u.get_group())
            });

            match group_result {
                Result::Ok(dcs_group) => {
                    // Ensure carrier units are registered for position tracking.
                    // The spawn-time registration may not have worked (e.g. units not ready
                    // immediately after Group.activate()), so register them now.
                    if let Some(group) = self.persisted.groups.get(&args.group) {
                        match dcs_group.get_units() {
                            Result::Ok(dcs_units) => {
                                for dcs_unit_res in dcs_units {
                                    let dcs_unit = match dcs_unit_res {
                                        Result::Ok(u) => u,
                                        Result::Err(_) => continue,
                                    };
                                    let dcs_unit_name = match dcs_unit.get_name() {
                                        Result::Ok(n) => n,
                                        Result::Err(_) => continue,
                                    };
                                    let uid_match =
                                        group.units.into_iter().find_map(|uid| {
                                            self.persisted.units.get(uid).and_then(|u| {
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
                                    if let Some((uid, unit)) = uid_match
                                        && let Result::Ok(unit_oid) = dcs_unit.object_id()
                                    {
                                        if !self
                                            .ephemeral
                                            .object_id_by_uid
                                            .contains_key(&uid)
                                        {
                                            info!(
                                                "[CARRIER_WAYPOINT] Registering carrier unit '{}' (uid={:?}) with object_id {:?}",
                                                unit.name, uid, unit_oid
                                            );
                                            self.ephemeral
                                                .uid_by_object_id
                                                .insert(unit_oid.clone(), uid);
                                            self.ephemeral
                                                .object_id_by_uid
                                                .insert(uid, unit_oid);
                                        }
                                        self.ephemeral.units_able_to_move.insert(uid);
                                        self.ephemeral
                                            .units_potentially_close_to_enemies
                                            .insert(uid);
                                    }
                                }
                            }
                            Result::Err(_) => {
                                // Fallback: just add to units_able_to_move without object_id registration
                                for uid in &group.units {
                                    self.ephemeral.units_able_to_move.insert(*uid);
                                }
                            }
                        }
                    }

                    info!(
                        "[CARRIER_WAYPOINT] Found group {}, commanding move to {:?} at speed {}",
                        template, args.pos, speed
                    );
                    let controller = dcs_group.get_controller()?;
                    controller.set_task(Task::Mission {
                        route: vec![MissionPoint {
                            action: None,
                            airdrome_id: None,
                            helipad: None,
                            typ: PointType::TurningPoint,
                            time_re_fu_ar: None,
                            link_unit: None,
                            pos: LuaVec2(args.pos),
                            alt: 0.,
                            alt_typ: None,
                            speed,
                            speed_locked: None,
                            eta: None,
                            eta_locked: None,
                            name: Some(dcso3::String::from("waypoint")),
                            task: Box::new(Task::ComboTask(vec![])),
                        }],
                        airborne: Some(false),
                    })?;
                    info!(
                        "[CARRIER_WAYPOINT] Successfully set waypoint task for carrier group"
                    );
                }
                Result::Err(e) => {
                    error!(
                        "[CARRIER_WAYPOINT] Failed to get group {}: {:?}",
                        template, e
                    );
                }
            }
        } else {
            bail!("{} is not one of your carrier groups", args.group)
        }
        Ok(None)
    }

    /// Checks shared by carrier repair and respawn: the task force and the
    /// naval base whose materiel pays for the work must both be ours. Neither
    /// was checked, so a player could spend the enemy's naval stores on the
    /// enemy's carrier.
    fn own_carrier_and_base(&self, side: Side, oid: &ObjectiveId) -> Result<ObjectiveId> {
        let cg = objective!(self, oid)?;
        let nb_id = match &cg.kind {
            ObjectiveKind::CarrierGroup { parent_naval_base: Some(nb_id), .. } => *nb_id,
            _ => bail!("Objective is not a carrier group"),
        };
        if cg.owner != side {
            bail!("{} is not one of your carrier groups", cg.name)
        }
        let nb = objective!(self, nb_id)?;
        if nb.owner != side {
            bail!("{} is not in friendly hands, it can't supply the carrier", nb.name)
        }
        Ok(nb_id)
    }

    /// Respawn the task force's ships that are actually gone. The shared
    /// `resurrect_carrier_groups` queues a respawn for every group, which
    /// for a repair re-spawned ships that were still afloat.
    ///
    /// With `from_base` (a respawn of a sunk task force) the replacement
    /// ships don't rise where the old ones went down: they put to sea off
    /// the naval base that paid for them and sail back out to that station.
    /// A repair (`None`) refloats a living task force's lost escorts in
    /// formation where they were.
    fn respawn_dead_carrier_groups(
        &mut self,
        oid: ObjectiveId,
        from_base: Option<MizLua>,
    ) -> Result<()> {
        let obj = objective!(self, &oid)?;
        let owner = obj.owner;
        let gids: SmallVec<[GroupId; 4]> = obj
            .groups
            .get(&obj.owner)
            .into_iter()
            .flat_map(|s| s.into_iter().copied())
            .collect();
        if let Some(lua) = from_base {
            let dead: SmallVec<[(UnitId, Vector2); 16]> = gids
                .iter()
                .filter_map(|gid| self.persisted.groups.get(gid))
                .flat_map(|g| g.units.into_iter())
                .filter_map(|uid| self.persisted.units.get(uid).map(|u| (*uid, u)))
                .filter(|(_, u)| u.dead)
                .map(|(uid, u)| (uid, u.pos))
                .collect();
            if !dead.is_empty() {
                let station = centroid2d(dead.iter().map(|(_, p)| *p));
                let offsets: SmallVec<[Vector2; 16]> =
                    dead.iter().map(|(_, p)| *p - station).collect();
                match self.carrier_departure_point(lua, &oid, owner, station, &offsets) {
                    Some((start, base)) => {
                        let delta = start - station;
                        for (uid, _) in &dead {
                            let unit = unit_mut!(self, *uid)?;
                            unit.pos += delta;
                            unit.position.p.x += delta.x;
                            unit.position.p.z += delta.y;
                        }
                        if let Some(obj) = self.persisted.objectives.get_mut_cow(&oid)
                            && let ObjectiveKind::CarrierGroup { waypoint, .. } =
                                &mut obj.kind
                            && waypoint.is_none()
                        {
                            *waypoint = Some(station);
                        }
                        info!(
                            "[CARRIER_RESPAWN] {oid:?} replacement task force puts to sea off {base}, \
                             {:.0} km from its station",
                            delta.norm() / 1000.
                        );
                    }
                    None => warn!(
                        "[CARRIER_RESPAWN] {owner:?} has no naval base with open water to send \
                         {oid:?}'s replacement ships from -- they reappear on station"
                    ),
                }
            }
        }
        for gid in gids {
            let uids: SmallVec<[_; 16]> =
                group!(self, gid)?.units.into_iter().copied().collect();
            let mut any_dead = false;
            for uid in uids {
                let unit = unit_mut!(self, uid)?;
                if unit.dead {
                    unit.dead = false;
                    any_dead = true;
                }
            }
            if any_dead {
                self.ephemeral.push_spawn(gid);
            }
        }
        self.ephemeral.dirty();
        Ok(())
    }

    fn carrier_is_damaged(&self, oid: &ObjectiveId) -> Result<bool> {
        let cg = objective!(self, oid)?;
        if cg.health < 100 || cg.warehouse.damaged {
            return Ok(true);
        }
        Ok(cg
            .groups
            .get(&cg.owner)
            .into_iter()
            .flat_map(|s| s.into_iter())
            .filter_map(|gid| self.persisted.groups.get(gid))
            .flat_map(|g| g.units.into_iter())
            .filter_map(|uid| self.persisted.units.get(uid))
            .any(|u| u.dead))
    }

    fn carrier_repair(
        &mut self,
        side: Side,
        args: WithObj<()>,
    ) -> Result<Option<GroupId>> {
        let nb_id = self.own_carrier_and_base(side, &args.oid)?;
        // A repair on a healthy task force spent 5000 materiel and respawned
        // every ship for nothing. A sunk one is a respawn, which costs more;
        // letting repair raise it would make the respawn price moot.
        if objective!(self, &args.oid)?.health == 0 {
            bail!("the carrier is destroyed, it needs a respawn not a repair")
        }
        if !self.carrier_is_damaged(&args.oid)? {
            bail!("the carrier is not damaged")
        }
        let repair_cost =
            self.ephemeral.cfg.carrier.as_ref().map(|c| c.repair_cost).unwrap_or(5000);
        let available = objective!(self, nb_id)?
            .warehouse
            .equipment
            .get(MATERIEL_ITEM)
            .map(|inv| inv.stored)
            .unwrap_or(0);

        if available >= repair_cost {
            // Now mutate
            if let Some(nb_mut) = self.persisted.objectives.get_mut_cow(&nb_id)
                && let Some(inv) = nb_mut.warehouse.equipment.get_mut_cow(MATERIEL_ITEM)
            {
                inv.stored -= repair_cost;
            }
            if let Some(cg_mut) = self.persisted.objectives.get_mut_cow(&args.oid) {
                cg_mut.warehouse.damaged = false;
                cg_mut.health = 100;
            }
            // Actually bring the lost ships back, not just the health number.
            self.respawn_dead_carrier_groups(args.oid, None)?;
        } else {
            bail!(
                "Not enough supplies at Naval Base to repair carrier (need {}, have {})",
                repair_cost,
                available
            );
        }
        Ok(None)
    }

    fn carrier_respawn(
        &mut self,
        lua: MizLua,
        _spctx: &SpawnCtx,
        _idx: &MizIndex,
        side: Side,
        args: WithObj<()>,
    ) -> Result<Option<GroupId>> {
        self.own_carrier_and_base(side, &args.oid)?;
        // First collect all needed info without borrowing
        let (nb_id, respawn_cost, available, health) = {
            let cg = objective!(self, &args.oid)?;
            match &cg.kind {
                ObjectiveKind::CarrierGroup {
                    parent_naval_base: Some(nb_id), ..
                } => {
                    let respawn_cost = self
                        .ephemeral
                        .cfg
                        .carrier
                        .as_ref()
                        .map(|c| c.respawn_cost)
                        .unwrap_or(15000);
                    let nb = objective!(self, nb_id)?;
                    let available = nb
                        .warehouse
                        .equipment
                        .get(MATERIEL_ITEM)
                        .map(|inv| inv.stored)
                        .unwrap_or(0);
                    (*nb_id, respawn_cost, available, cg.health)
                }
                _ => bail!("Objective is not a carrier group"),
            }
        };

        if health > 0 {
            bail!("Carrier is not destroyed (health: {}%)", health);
        }

        if available >= respawn_cost {
            // Now mutate
            if let Some(nb_mut) = self.persisted.objectives.get_mut_cow(&nb_id)
                && let Some(inv) = nb_mut.warehouse.equipment.get_mut_cow(MATERIEL_ITEM)
            {
                inv.stored -= respawn_cost;
            }
            if let Some(cg_mut) = self.persisted.objectives.get_mut_cow(&args.oid) {
                cg_mut.health = 100;
                cg_mut.warehouse.damaged = false;
            }
            // Respawn the actual ships -- previously this action only reset
            // the health number and the task force stayed sunk.
            self.respawn_dead_carrier_groups(args.oid, Some(lua))?;
        } else {
            bail!(
                "Not enough supplies at Naval Base to respawn carrier (need {}, have {})",
                respawn_cost,
                available
            );
        }
        Ok(None)
    }

    /// A carrier task force fires land-attack cruise missiles at an enemy
    /// objective, for real: the ships that carry them launch them in DCS.
    ///
    /// It used to give the carrier's own group a `Bombing` task -- an
    /// aircraft task ships ignore -- after counting whatever the first armed
    /// ship carried first (usually its SAMs), so no ship ever launched
    /// (Oct 8). Now every group of the task force is searched for cruise
    /// missiles (DCS missileCategory 5: Tomahawks on a Ticonderoga or an
    /// Arleigh Burke), and the group with enough of them gets a
    /// `FireAtPoint` with weapon type cruise missile. A side whose ships
    /// carry none -- in DCS the Red fleet's missiles are all anti-ship --
    /// is told so, rather than paying for a strike that can't happen.
    fn naval_cruise_missile_strike(
        &mut self,
        lua: MizLua,
        side: Side,
        args: WithObj<NavalCruiseMissileCfg>,
    ) -> Result<Option<GroupId>> {
        const CRUISE: u8 = 5;
        const CRUISE_FLAG: u64 = 2097152;
        let (target_pos, target_name) = {
            let target_obj = objective!(self, &args.oid)?;
            if target_obj.owner == side {
                bail!("Cannot strike a friendly objective");
            }
            (target_obj.zone.pos(), target_obj.name.clone())
        };
        let want = args.cfg.missiles_per_strike.max(1) as u32;
        // Task forces in range, nearest first.
        let mut forces: Vec<(ObjectiveId, f64)> = self
            .persisted
            .carrier_groups
            .into_iter()
            .filter_map(|cg_id| {
                let cg = self.persisted.objectives.get(cg_id)?;
                (cg.owner == side && cg.health > 0).then(|| {
                    (*cg_id, na::distance(&cg.zone.pos().into(), &target_pos.into()))
                })
            })
            .filter(|(_, d)| *d <= args.cfg.max_range as f64)
            .collect();
        if forces.is_empty() {
            bail!("No friendly carrier group in range");
        }
        forces.sort_by(|a, b| a.1.total_cmp(&b.1));
        let mut seen_any = 0u32;
        for (cg_id, dist) in forces {
            let names: Vec<String> = {
                let cg = objective!(self, &cg_id)?;
                let mut names: Vec<String> = cg
                    .groups
                    .get(&side)
                    .into_iter()
                    .flat_map(|gs| gs.into_iter())
                    .filter_map(|gid| self.persisted.groups.get(gid))
                    .map(|g| g.name.clone())
                    .collect();
                if let ObjectiveKind::CarrierGroup { carrier_template, .. } = &cg.kind
                    && !names.iter().any(|n| n == carrier_template)
                {
                    names.push(carrier_template.clone());
                }
                names
            };
            for name in names {
                let std::result::Result::Ok(dcs_group) = Group::get_by_name(lua, &name)
                    .or_else(|_| {
                        Unit::get_by_name(lua, &name).and_then(|u| u.get_group())
                    })
                else {
                    continue;
                };
                let mut cruise = 0u32;
                for unit in dcs_group.get_units()? {
                    let std::result::Result::Ok(unit) = unit else { continue };
                    let std::result::Result::Ok(ammo) = unit.get_ammo() else { continue };
                    for a in ammo {
                        let std::result::Result::Ok(a) = a else { continue };
                        if a.missile_category().ok().flatten() == Some(CRUISE) {
                            cruise += a.count().unwrap_or(0);
                        }
                    }
                }
                // Told to fire last time and still holding the same count: DCS
                // isn't firing these at land (anti-ship missiles that report
                // as cruise missiles). Red's ships "fired" 157 times a night
                // with 48 left every time. Don't count or task them again.
                let now = self.ephemeral.now();
                if let Some((before, at)) =
                    self.ephemeral.naval_strike_fired.get(&name).copied()
                    && cruise >= before
                    && now - at >= chrono::Duration::minutes(3)
                {
                    warn!(
                        "Naval cruise missile strike: {name} was told to fire {} min ago and still has {cruise} cruise missiles -- its missiles don't engage land targets, leaving it out of naval strikes",
                        (now - at).num_minutes()
                    );
                    self.ephemeral.naval_strike_fired.remove(&name);
                    self.ephemeral.naval_no_land_attack.insert(name.clone());
                }
                if self.ephemeral.naval_no_land_attack.contains(&name) {
                    continue;
                }
                seen_any += cruise;
                if cruise < want {
                    continue;
                }
                let task = Task::FireAtPoint {
                    point: LuaVec2(target_pos),
                    radius: Some(100.),
                    expend_qty: Some(want as i64),
                    weapon_type: Some(CRUISE_FLAG),
                    altitude: None,
                    altitude_type: None,
                    counter_battery_radius: None,
                };
                let con = dcs_group.get_controller()?;
                // Carrier groups keep their .miz template's ROE, and a ship on
                // weapon hold or return fire takes this task and never
                // launches. The commander's own ship orders set it the same way.
                con.set_option(AiOption::Naval(NavalOption::Roe(GroundRoe::WeaponFree)))?;
                con.push_task(task)?;
                self.ephemeral.naval_strike_fired.insert(name.clone(), (cruise, now));
                info!(
                    "Naval cruise missile strike: {name} of carrier group {cg_id:?} launching {want} of its {cruise} cruise missiles at {target_name} ({:.0} km)",
                    dist / 1000.
                );
                return Ok(None);
            }
        }
        if seen_any == 0 {
            bail!(
                "None of our ships in range carries land-attack cruise missiles (a Ticonderoga or an Arleigh Burke does)"
            );
        }
        bail!(
            "Our ships in range have only {seen_any} cruise missiles between them, not {want} on one ship group"
        )
    }

    fn tanker_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        spawn_pos: Vector2,
        args: WithPosAndGroup<()>,
    ) -> Result<Vec<MissionPoint>> {
        let (freq, tacan, callsign) = match &group!(self, args.group)?.origin {
            DeployKind::Action { spec, name, .. } => match &spec.kind {
                ActionKind::Tanker(pl) => (
                    pl.freq,
                    tacan_beacon_task(pl, name.as_ref(), BeaconSystem::TACANTanker),
                    callsign_command_task(pl),
                ),
                _ => (None, None, None),
            },
            _ => (None, None, None),
        };
        self.ai_loiter_point_mission(
            side,
            ucid,
            args,
            OrbitPattern::RaceTrack,
            spawn_pos,
            |k| matches!(k, ActionKind::Tanker(_)),
            move || {
                let mut tasks = vec![
                    Task::Tanker,
                    Task::WrappedCommand(Command::SetUnlimitedFuel(true)),
                    Task::WrappedCommand(Command::SetFrequency {
                        frequency: freq.unwrap_or(264000000),
                        modulation: Modulation::AM,
                        power: 25,
                    }),
                ];
                if let Some(t) = tacan.clone() {
                    tasks.push(t);
                }
                if let Some(t) = callsign.clone() {
                    tasks.push(t);
                }
                Task::ComboTask(tasks)
            },
            || vec![Task::Tanker],
        )
    }

    fn move_tanker(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        ucid: Option<Ucid>,
        args: WithPosAndGroup<()>,
    ) -> Result<Option<GroupId>> {
        let gid = args.group;
        let group = group!(self, gid)?;
        let pos = group_position(spctx.lua(), &group.name)?;
        let station = args.pos;
        let mission = self
            .tanker_mission(side, ucid, pos, args)
            .context("generate tanker mission")?;
        self.set_station_mission(spctx, gid, station, ucid, mission)?;
        Ok(None)
    }

    fn tanker(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<AiPlaneCfg>,
    ) -> Result<Option<GroupId>> {
        Ok(Some(self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &args,
            None,
            BitFlags::empty(),
            move |db, gid, pos| {
                db.tanker_mission(
                    side,
                    ucid,
                    pos,
                    WithPosAndGroup { cfg: (), pos: args.pos, group: gid },
                )
            },
        )?))
    }

    fn move_cruise_missile(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        ucid: Option<Ucid>,
        args: WithPosAndGroup<()>,
    ) -> Result<Option<GroupId>> {
        let gid = args.group;
        let group = group!(self, gid)?;
        let pos = group_position(spctx.lua(), &group.name)?;
        let station = args.pos;
        let mission = self
            .cruise_missile_mission(side, ucid, pos, args)
            .context("generating CruiseMissile mission")?;
        self.set_station_mission(spctx, gid, station, ucid, mission)
            .context("setting ai mission")?;
        Ok(Some(gid))
    }

    fn cruise_missile(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<AiPlaneCfg>,
    ) -> Result<Option<GroupId>> {
        let gid = self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &args,
            None,
            BitFlags::empty(),
            move |db, gid, pos| {
                db.cruise_missile_mission(
                    side,
                    ucid,
                    pos,
                    WithPosAndGroup { cfg: (), pos: args.pos, group: gid },
                )
            },
        )?;
        self.persisted.actions.insert_cow(gid);
        Ok(Some(gid))
    }

    fn paratroops(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<DeployableCfg>,
    ) -> Result<Option<GroupId>> {
        Ok(Some(
            self.add_and_spawn_ai_air(
                perf,
                spctx,
                idx,
                side,
                &ucid,
                name,
                action,
                0.,
                &WithPos {
                    pos: args.pos,
                    cfg: args
                        .cfg
                        .plane
                        .clone()
                        .ok_or_else(|| anyhow!("paratrooper missing plane config"))?,
                },
                Some(args.pos),
                BitFlags::empty(),
                |db, gid, pos| {
                    db.ai_point_to_point_mission(gid, pos, || Task::ComboTask(vec![]))
                },
            )?,
        ))
    }

    fn nuke(
        &mut self,
        spctx: &SpawnCtx,
        args: WithPos<NukeCfg>,
    ) -> Result<Option<GroupId>> {
        let land = Land::singleton(spctx.lua())?;
        let act = Trigger::singleton(spctx.lua())?.action()?;
        let alt = land.get_height(LuaVec2(args.pos))? + 500.;
        let pos = Vector3::new(args.pos.x, alt, args.pos.y);
        act.explosion(LuaVec3(pos), args.cfg.power as f32)?;
        self.persisted.nukes_used += 1;
        self.ephemeral.dirty();
        Ok(None)
    }

    fn ai_logistics_transfer(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithFromTo<AiPlaneCfg>,
    ) -> Result<Option<GroupId>> {
        if args.from == args.to {
            bail!("a transfer needs two different objectives")
        }
        let from = objective!(self, args.from)?.zone.pos();
        let to = objective!(self, args.to)?.zone.pos();
        // The cargo comes out of `from`, so that is where the flight takes
        // off. It used to launch from the nearest field more than 10 km from
        // `from` -- which can never be `from` itself -- and the transfer was
        // then taken from wherever that was.
        Ok(Some(self.add_and_spawn_ai_air_from(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &WithPos { cfg: args.cfg.clone(), pos: from },
            Some(to),
            BitFlags::empty(),
            Some(args.from),
            |db, gid, pos| {
                db.ai_point_to_point_mission(gid, pos, || Task::ComboTask(vec![]))
            },
        )?))
    }

    fn ai_logistics_repair(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithObj<AiPlaneCfg>,
    ) -> Result<Option<GroupId>> {
        let pos = objective!(self, args.oid)?.zone.pos();
        Ok(Some(self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &WithPos { pos, cfg: args.cfg.clone() },
            Some(pos),
            BitFlags::empty(),
            |db, gid, pos| {
                db.ai_point_to_point_mission(gid, pos, || Task::ComboTask(vec![]))
            },
        )?))
    }

    fn ai_deploy(
        &mut self,
        lua: MizLua,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<DeployableCfg>,
        // what the owner paid of it: 0 when the treasury did
        cost_fraction: f32,
    ) -> Result<Option<GroupId>> {
        match args.cfg.plane.as_ref() {
            Some(plane) => Ok(Some(self.add_and_spawn_ai_air(
                perf,
                spctx,
                idx,
                side,
                &ucid,
                name,
                action,
                0.,
                &WithPos { cfg: plane.clone(), pos: args.pos },
                Some(args.pos),
                BitFlags::empty(),
                |db, gid, pos| {
                    db.ai_point_to_point_mission(gid, pos, || Task::ComboTask(vec![]))
                },
            )?)),
            None => {
                self.deployable_to_point(
                    lua,
                    idx,
                    args.pos,
                    args.cfg.name,
                    side,
                    ucid.unwrap_or_default(),
                    cost_fraction,
                )?;
                Ok(None)
            }
        }
    }

    /// Out to the destination and back home. `launch` is the spot on the
    /// field the flight starts at: waypoint 0 sits there so `spawn_group`
    /// can turn it into the takeoff without losing the leg to the target.
    fn ai_point_to_point_mission(
        &mut self,
        gid: GroupId,
        launch: Vector2,
        task: impl Fn() -> Task + 'static,
    ) -> Result<Vec<MissionPoint>> {
        let group = group!(self, gid)?;
        let (src, tgt, alt, alt_typ, speed) = match &group.origin {
            DeployKind::Action {
                spec, destination: Some(tgt), rtb: Some(src), ..
            } => match &spec.kind {
                ActionKind::Bomber(b) => (
                    *src,
                    *tgt,
                    b.plane.altitude,
                    b.plane.altitude_typ.clone(),
                    b.plane.speed,
                ),
                ActionKind::LogisticsRepair(p)
                | ActionKind::LogisticsTransfer(p)
                | ActionKind::Paratrooper(DeployableCfg { name: _, plane: Some(p) })
                | ActionKind::Deployable(DeployableCfg { name: _, plane: Some(p) }) => {
                    (*src, *tgt, p.altitude, p.altitude_typ.clone(), p.speed)
                }
                _ => bail!("expected a point to point action"),
            },
            _ => bail!("expected action group with rtb and destination"),
        };
        macro_rules! wpt {
            ($name:expr, $pos:expr) => {
                MissionPoint {
                    action: Some(ActionTyp::Air(TurnMethod::FlyOverPoint)),
                    typ: PointType::TurningPoint,
                    airdrome_id: None,
                    helipad: None,
                    time_re_fu_ar: None,
                    link_unit: None,
                    pos: LuaVec2($pos),
                    alt,
                    alt_typ: Some(alt_typ.clone()),
                    speed,
                    eta: None,
                    speed_locked: None,
                    eta_locked: None,
                    name: Some($name.into()),
                    task: Box::new(task()),
                }
            };
        }
        Ok(vec![wpt!("takeoff", launch), wpt!("tgt", tgt), wpt!("rtb", src)])
    }

    fn ai_rtb_mission(
        &mut self,
        side: Side,
        args: &mut WithPosAndGroup<()>,
        task: impl Fn() -> Task + 'static,
    ) -> Result<Vec<MissionPoint>> {
        let gid = args.group;
        let group = group!(self, gid)?;
        let mut min_dist = f64::MAX;
        let rtb_pos = {
            let mut closest_base = None;
            // Home is a friendly field -- the nearest airbase of any owner
            // could send the flight to land on the enemy.
            for (_id, obj) in self.objectives() {
                if obj.is_airbase() && obj.owner == side {
                    let obj_pos = obj.zone.pos();
                    let dist = na::distance_squared(&obj_pos.into(), &args.pos.into());
                    if dist < min_dist {
                        min_dist = dist;
                        closest_base = Some(obj);
                    };
                }
            }
            match closest_base {
                Some(o) => o.zone.pos(),
                None => bail!("no bases to rtb!"),
            }
        };

        let (alt, alt_typ, speed) = match &group.origin {
            DeployKind::Action {
                marks: _,
                loc: _,
                player: _,
                name: _,
                spec,
                time: _,
                destination: _,
                rtb: _,
                origin: _,
                ammo: _,
                jtac: _,
                paid_by: _,
                carried: _,
            } => match &spec.kind {
                ActionKind::Tanker(ai_plane_cfg) => (
                    ai_plane_cfg.altitude,
                    ai_plane_cfg.altitude_typ.clone(),
                    ai_plane_cfg.speed,
                ),
                ActionKind::Awacs(awacs_cfg) => (
                    awacs_cfg.plane.altitude,
                    awacs_cfg.plane.altitude_typ.clone(),
                    awacs_cfg.plane.speed,
                ),
                ActionKind::Bomber(bomber_cfg) => (
                    bomber_cfg.plane.altitude,
                    bomber_cfg.plane.altitude_typ.clone(),
                    bomber_cfg.plane.speed,
                ),
                ActionKind::Strike(s) => {
                    (s.plane.altitude, s.plane.altitude_typ.clone(), s.plane.speed)
                }
                ActionKind::CruiseMissileSpawn(ai_plane_cfg) => (
                    ai_plane_cfg.altitude,
                    ai_plane_cfg.altitude_typ.clone(),
                    ai_plane_cfg.speed,
                ),
                ActionKind::Drone(drone_cfg) => (
                    drone_cfg.plane.altitude,
                    drone_cfg.plane.altitude_typ.clone(),
                    drone_cfg.plane.speed,
                ),
                ActionKind::Recon(recon_cfg) => (
                    recon_cfg.plane.altitude,
                    recon_cfg.plane.altitude_typ.clone(),
                    recon_cfg.plane.speed,
                ),
                ActionKind::Sead(ai_plane_cfg) => (
                    ai_plane_cfg.altitude,
                    ai_plane_cfg.altitude_typ.clone(),
                    ai_plane_cfg.speed,
                ),
                ActionKind::Fighters(ai_plane_cfg) => (
                    ai_plane_cfg.altitude,
                    ai_plane_cfg.altitude_typ.clone(),
                    ai_plane_cfg.speed,
                ),
                ActionKind::Attackers(ai_plane_cfg) => (
                    ai_plane_cfg.altitude,
                    ai_plane_cfg.altitude_typ.clone(),
                    ai_plane_cfg.speed,
                ),
                _ => bail!("not a valid type"),
            },
            _ => bail!("not the right action kind"),
        };

        let group = group_mut!(self, gid)?;

        match &mut group.origin {
            DeployKind::Action { marks, rtb, spec, .. } => {
                *rtb = Some(rtb_pos);
                spec.kind = ActionKind::Rtb;
                for id in marks.iter() {
                    self.ephemeral.msgs().delete_mark(*id);
                }
            }
            _ => bail!("only works with some action deployed groups."),
        }

        Ok(vec![MissionPoint {
            action: Some(ActionTyp::Air(TurnMethod::FlyOverPoint)),
            typ: PointType::TurningPoint,
            airdrome_id: None,
            helipad: None,
            time_re_fu_ar: None,
            link_unit: None,
            pos: LuaVec2(rtb_pos),
            alt,
            alt_typ: Some(alt_typ.clone()),
            speed,
            eta: None,
            speed_locked: None,
            eta_locked: None,
            name: Some("rtb".to_owned().into()),
            task: Box::new(task()),
        }])
    }

    fn bomber_strike(
        &mut self,
        perf: &mut PerfInner,
        jtacs: &Jtacs,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithJtac<BomberCfg>,
    ) -> Result<Option<GroupId>> {
        let jt = jtacs.get(&args.jtac)?;
        // The menu only lists friendly JTACs, but `-action <bomber> <jtac>`
        // takes any id. An enemy JTAC's target is one of our own units and
        // its position is exactly what fog of war hides -- the bomber would
        // fly straight to it and mark it on our map.
        if jt.side() != side {
            bail!("{} is not one of your JTACs", args.jtac)
        }
        let tgt = jt
            .target()
            .as_ref()
            .map(|t| Vector2::new(t.pos.x, t.pos.z))
            .unwrap_or(jt.location().pos);
        Ok(Some(self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &WithPos { cfg: args.cfg.plane, pos: tgt },
            Some(tgt),
            BitFlags::empty(),
            |db, gid, pos| {
                db.ai_point_to_point_mission(gid, pos, || Task::ComboTask(vec![]))
            },
        )?))
    }

    /// The `Strike` actions: a flight off a friendly field that attacks with
    /// its own weapons -- DCS does the damage, so the kill, scenery and
    /// logistics bookkeeping pay out as for a player's bombs.
    fn strike(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<bfprotocols::cfg::StrikeCfg>,
    ) -> Result<Option<GroupId>> {
        let cfg = args.cfg.clone();
        let (target, aims, what) = self.strike_aims(spctx.lua(), side, &cfg, args.pos)?;
        info!(
            "strike: {side:?} {} on {what}: {} aim point(s)",
            cfg.mission.label(),
            aims.len()
        );
        Ok(Some(self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &WithPos { cfg: cfg.plane.clone(), pos: target },
            Some(target),
            BitFlags::empty(),
            move |db, gid, launch| db.strike_mission(gid, launch, target, &cfg, aims),
        )?))
    }

    /// Where a strike goes and what it hits there: (target point, aim
    /// points, a name for the log).
    fn strike_aims(
        &self,
        lua: MizLua,
        side: Side,
        cfg: &bfprotocols::cfg::StrikeCfg,
        pos: Vector2,
    ) -> Result<(Vector2, Vec<StrikeAim>, std::string::String)> {
        use bfprotocols::cfg::StrikeMission as M;
        let enemy = side.opposite();
        let attacks = cfg.attacks.clamp(1, 8) as usize;
        let near_enemy_objective = |radius: f64| {
            Self::objective_near_point(&self.persisted.objectives, pos, |o| {
                o.owner == enemy
            })
            .filter(|(d, _, _)| *d <= radius)
            .map(|(_, _, o)| o)
        };
        let group_id =
            |name: &str| Group::get_by_name(lua, name).and_then(|g| g.id()).ok();
        match cfg.mission {
            M::Precision => {
                let obj = near_enemy_objective(8_000.)
                    .ok_or_else(|| anyhow!("pick an enemy objective to strike"))?;
                let mut buildings: Vec<Vector2> = self
                    .ephemeral
                    .tracked_scenery
                    .values()
                    .filter(|s| s.objective == obj.id)
                    .map(|s| s.pos)
                    .collect();
                let c = obj.pos();
                buildings.sort_by(|a, b| (a - c).norm().total_cmp(&(b - c).norm()));
                buildings.truncate(attacks);
                let aims = if buildings.is_empty() {
                    vec![StrikeAim::Bomb(c)]
                } else {
                    buildings.into_iter().map(StrikeAim::MapObject).collect()
                };
                Ok((c, aims, obj.name.to_string()))
            }
            M::Runway => {
                let obj = near_enemy_objective(8_000.)
                    .filter(|o| matches!(o.kind, ObjectiveKind::Airbase))
                    .ok_or_else(|| {
                        anyhow!("pick an enemy airbase for a runway attack")
                    })?;
                let runways: Vec<StrikeAim> = self
                    .ephemeral
                    .resolve_airbase(lua, &self.persisted, &obj.id)
                    .and_then(|ab| ab.get_runways().ok())
                    .map(|rs| {
                        rs.into_iter()
                            .filter_map(|r| r.ok())
                            .filter_map(|r| r.id().ok())
                            .take(attacks)
                            .map(StrikeAim::Runway)
                            .collect()
                    })
                    .unwrap_or_default();
                let aims = if runways.is_empty() {
                    vec![StrikeAim::Bomb(obj.pos())]
                } else {
                    runways
                };
                Ok((obj.pos(), aims, obj.name.to_string()))
            }
            M::AntiShip => {
                let obj = near_enemy_objective(40_000.)
                    .filter(|o| o.kind.is_carrier_group())
                    .ok_or_else(|| {
                        anyhow!("pick an enemy carrier group for an anti-ship strike")
                    })?;
                let mut names: Vec<std::string::String> = obj
                    .groups
                    .get(&enemy)
                    .into_iter()
                    .flat_map(|gs| gs.into_iter())
                    .filter_map(|gid| self.persisted.groups.get(gid))
                    .map(|g| g.name.to_string())
                    .collect();
                if let ObjectiveKind::CarrierGroup { carrier_template, .. } = &obj.kind {
                    names.push(carrier_template.to_string());
                }
                let mut aims: Vec<StrikeAim> = vec![];
                for n in names {
                    if let Some(id) = group_id(&n)
                        && !aims
                            .iter()
                            .any(|a| matches!(a, StrikeAim::Group(g) if *g == id))
                    {
                        aims.push(StrikeAim::Group(id));
                    }
                }
                aims.truncate(attacks);
                if aims.is_empty() {
                    bail!("{} has no ships in the water to attack", obj.name)
                }
                // The ships move: aim the route at where the group is now.
                Ok((obj.pos(), aims, obj.name.to_string()))
            }
            M::Interdiction => {
                const RADIUS: f64 = 15_000.;
                let mut best: Option<(f64, std::string::String, Vector2)> = None;
                for (gid, g) in &self.persisted.groups {
                    if g.side != enemy
                        || g.kind != Some(dcso3::group::GroupCategory::Ground)
                    {
                        continue;
                    }
                    let alive = g
                        .units
                        .into_iter()
                        .any(|u| self.persisted.units.get(u).is_some_and(|u| !u.dead));
                    if !alive {
                        continue;
                    }
                    let std::result::Result::Ok(c) = self.group_center(gid) else {
                        continue;
                    };
                    let d = (c - pos).norm();
                    if d <= RADIUS && best.as_ref().is_none_or(|(bd, _, _)| d < *bd) {
                        best = Some((d, g.name.to_string(), c));
                    }
                }
                let (_, name, c) = best.ok_or_else(|| {
                    anyhow!(
                        "no enemy convoy or column within {:.0} km of the mark",
                        RADIUS / 1000.
                    )
                })?;
                let id = group_id(&name)
                    .ok_or_else(|| anyhow!("{name} is not in DCS right now"))?;
                Ok((c, vec![StrikeAim::Group(id)], name))
            }
            M::Carpet => {
                Ok((pos, vec![StrikeAim::Carpet(pos)], "the marked point".into()))
            }
        }
    }

    /// Takeoff, an initial point 20 km short of the target where the attack
    /// task starts (weapons held until then, so a stealth jet stays quiet),
    /// the target, and home.
    fn strike_mission(
        &mut self,
        gid: GroupId,
        launch: Vector2,
        target: Vector2,
        cfg: &bfprotocols::cfg::StrikeCfg,
        aims: Vec<StrikeAim>,
    ) -> Result<Vec<MissionPoint>> {
        use bfprotocols::cfg::StrikeMission as M;
        use dcso3::controller::{AirOption, AirRoe, AttackParams, WeaponExpend};
        let group = group!(self, gid)?;
        let home = match &group.origin {
            DeployKind::Action { rtb: Some(h), .. } => *h,
            _ => launch,
        };
        let (alt, alt_typ, speed) =
            (cfg.plane.altitude, cfg.plane.altitude_typ.clone(), cfg.plane.speed);
        let away = launch - target;
        let ip = if away.norm() > 25_000. {
            target + away.normalize() * 20_000.
        } else {
            target + away * 0.5
        };
        // DCS weapon flags: 14 guided bombs, 2147485694 any bomb, 65536
        // anti-ship missiles; None lets the AI pick.
        let weapons = cfg.weapon_type.or(match cfg.mission {
            M::Precision => Some(14),
            M::Runway | M::Carpet => Some(2_147_485_694),
            M::AntiShip => Some(65_536),
            M::Interdiction => None,
        });
        let mission = cfg.mission;
        let expend = move || match mission {
            M::Precision => WeaponExpend::Two,
            M::AntiShip | M::Interdiction => WeaponExpend::Half,
            M::Runway | M::Carpet => WeaponExpend::All,
        };
        let params = || AttackParams {
            weapon_type: weapons,
            expend: Some(expend()),
            direction: None,
            altitude: None,
            attack_qty_limit: None,
            altitude_enabled: None,
            direction_enabled: None,
            point: None,
            attack_qty: Some(1),
            group_attack: Some(true),
            x: None,
            y: None,
        };
        let carpet = cfg.carpet_length_m.max(200.);
        let attack_tasks = move || -> Vec<Task> {
            let mut v = vec![Task::WrappedOption(AiOption::Air(AirOption::Roe(
                AirRoe::WeaponFree,
            )))];
            for a in &aims {
                v.push(match a {
                    StrikeAim::Bomb(p) => {
                        Task::Bombing { point: LuaVec2(*p), params: params() }
                    }
                    StrikeAim::MapObject(p) => {
                        Task::AttackMapObject { point: LuaVec2(*p), params: params() }
                    }
                    StrikeAim::Group(g) => {
                        Task::AttackGroup { group: *g, params: params() }
                    }
                    StrikeAim::Runway(r) => {
                        Task::BombRunway { runway: *r, params: params() }
                    }
                    StrikeAim::Carpet(p) => Task::CarpetBombing {
                        point: LuaVec2(*p),
                        carpet_length: carpet,
                        params: params(),
                    },
                });
            }
            v
        };
        let wpt = |name: &str, pos: Vector2, task: Task| MissionPoint {
            action: Some(ActionTyp::Air(TurnMethod::FlyOverPoint)),
            typ: PointType::TurningPoint,
            airdrome_id: None,
            helipad: None,
            time_re_fu_ar: None,
            link_unit: None,
            pos: LuaVec2(pos),
            alt,
            alt_typ: Some(alt_typ.clone()),
            speed,
            eta: None,
            speed_locked: None,
            eta_locked: None,
            name: Some(name.into()),
            task: Box::new(task),
        };
        let quiet = Task::ComboTask(vec![
            Task::WrappedOption(AiOption::Air(AirOption::Roe(AirRoe::WeaponHold))),
            threat_abort(),
        ]);
        Ok(vec![
            wpt("takeoff", launch, quiet),
            wpt("ip", ip, Task::ComboTask(attack_tasks())),
            wpt("tgt", target, Task::ComboTask(vec![])),
            wpt("rtb", home, Task::ComboTask(vec![])),
        ])
    }

    fn add_and_spawn_ai_air(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: &Option<Ucid>,
        name: String,
        action: Action,
        heading: f64,
        args: &WithPos<AiPlaneCfg>,
        destination: Option<Vector2>,
        tags: BitFlags<UnitTag>,
        gen_mission: impl FnOnce(&mut Db, GroupId, Vector2) -> Result<Vec<MissionPoint>>
        + 'static,
    ) -> Result<GroupId> {
        self.add_and_spawn_ai_air_from(
            perf,
            spctx,
            idx,
            side,
            ucid,
            name,
            action,
            heading,
            args,
            destination,
            tags,
            None,
            gen_mission,
        )
    }

    /// Put an action's aircraft on the ground at a friendly field, engines
    /// running, and have it take off and fly the mission `gen_mission` builds.
    /// `gen_mission` gets the spot on the field the flight starts at, and its
    /// waypoint 0 must be there: `spawn_group` turns that waypoint into the
    /// takeoff and keeps its task (the init task of a loiter mission).
    ///
    /// The field is `depart` if given -- it has to be friendly and able to
    /// launch the airframe (fixed wing: an airfield with free parking; a
    /// helicopter: any objective but a carrier deck). Otherwise it is
    /// the nearest friendly field more than 10 km from the target that can
    /// launch it: fixed wing need free parking at a live DCS airbase, and a
    /// field without it is passed over for the next one out. With nowhere to
    /// take off from the action is refused -- it is never air-started -- and
    /// `start_action` charges nothing for a refused action.
    ///
    /// With `ai_air_stock` the field also has to hold the flight's airframes:
    /// the nearest one that does is used, and once the flight is in DCS they
    /// are taken out of its stock (`db::air_stock`).
    fn add_and_spawn_ai_air_from(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: &Option<Ucid>,
        name: String,
        action: Action,
        heading: f64,
        args: &WithPos<AiPlaneCfg>,
        destination: Option<Vector2>,
        tags: BitFlags<UnitTag>,
        depart: Option<ObjectiveId>,
        gen_mission: impl FnOnce(&mut Db, GroupId, Vector2) -> Result<Vec<MissionPoint>>
        + 'static,
    ) -> Result<GroupId> {
        let rotary = matches!(args.cfg.kind, AiPlaneKind::Helicopter);
        // Bombers, tankers, AWACS and transports need a large stand to start
        // from; a field with only fighter spots is passed over for them.
        let heavy = !rotary
            && matches!(
                action.kind,
                ActionKind::Awacs(_)
                    | ActionKind::Tanker(_)
                    | ActionKind::Bomber(_)
                    | ActionKind::Strike(bfprotocols::cfg::StrikeCfg {
                        mission: bfprotocols::cfg::StrikeMission::Carpet,
                        ..
                    })
                    | ActionKind::CruiseMissileSpawn(_)
                    | ActionKind::LogisticsTransfer(_)
                    | ActionKind::LogisticsRepair(_)
                    | ActionKind::Paratrooper(_)
                    | ActionKind::Deployable(_)
            );
        // What the flight takes out of stock (`ai_air_stock`), if anything.
        // A template the mission lacks fails in `add_group` below as before.
        let need =
            match self.ephemeral.cfg.ai_air_stock.as_ref().is_some_and(|a| a.enabled) {
                false => None,
                true => self
                    .air_stock_template(spctx, idx, side, args.cfg.template.as_str())
                    .ok()
                    .and_then(|types| {
                        self.air_stock_need(
                            name.as_str(),
                            args.cfg.template.as_str(),
                            &types,
                        )
                    }),
            };
        let field = match depart {
            Some(oid) => {
                let obj = objective!(self, oid)?;
                let extra = self.ephemeral.cfg.extra_fixed_wing_objectives.contains(&obj.name);
                if obj.owner != side {
                    bail!("{} is not in friendly hands", obj.name)
                }
                // The cargo is sitting at this objective, so a helicopter
                // lifts it from wherever that is (open ground if it has no
                // pad); only a moving carrier deck is out. A fixed-wing
                // flight still needs a field it can park and take off at.
                let usable = if rotary {
                    !obj.kind.is_carrier_group()
                } else {
                    is_launch_kind(&obj.kind, rotary, extra)
                };
                if !usable {
                    bail!(
                        "{} is not a field {} can fly from",
                        obj.name,
                        if rotary { "a helicopter" } else { "a fixed-wing flight" }
                    )
                }
                if let Some(need) = need.as_ref()
                    && !self.air_stock_field_ok(&oid, need)
                {
                    bail!(
                        "{} does not hold {} to launch this flight",
                        obj.name,
                        super::air_stock::describe(need)
                    )
                }
                let name = String::from(obj.name.as_str());
                let pos = self.launch_spot(spctx.lua(), &oid, rotary, heavy).ok_or_else(|| {
                    anyhow!("{name} has no free parking to launch this flight from")
                })?;
                LaunchField { oid, name, pos }
            }
            None => {
                let pick = |min_dist_m: f64| {
                    self.pick_launch_field_where(
                        spctx.lua(),
                        side,
                        args.pos,
                        rotary,
                        heavy,
                        min_dist_m,
                        |oid| need.as_ref().is_none_or(|n| self.air_stock_field_ok(oid, n)),
                    )
                };
                // A heavy bomber (the B-1B air-starts: no stand fits it) came
                // out of the nearest field to its target, so it appeared at
                // altitude right over the front and struck before anyone could
                // get airborne. It comes from the rear when it can.
                if matches!(action.kind, ActionKind::Bomber(_)) {
                    pick(BOMBER_REAR_LAUNCH_M).or_else(|| pick(10_000.))
                } else {
                    pick(10_000.)
                }
            }
            .ok_or_else(|| match need.as_ref() {
                    None => anyhow!(
                        "no friendly {} more than 10 km from the target has room to launch \
                         this flight",
                        if rotary { "airbase, FARP or FOB" } else { "airfield" }
                    ),
                    Some(need) => anyhow!(
                        "no friendly {} more than 10 km from the target holds {} with room to \
                         launch this flight",
                        if rotary { "airbase, FARP or FOB" } else { "airfield" },
                        super::air_stock::describe(need)
                    ),
                })?,
        };
        let home = objective!(self, field.oid)?.zone.pos();
        let pos = field.pos;
        // Only bookkeeping now: the loiter missions keep their current orbit
        // point in it and a restart respawns the flight where it is, in the
        // air. Where the units actually start is the field, below.
        let sloc = SpawnLoc::InAir {
            pos,
            heading,
            altitude: args.cfg.altitude,
            speed: args.cfg.speed,
        };
        let origin = DeployKind::Action {
            marks: FxHashSet::default(),
            loc: sloc.clone(),
            player: *ucid,
            name,
            spec: action,
            time: self.ephemeral.now(),
            destination,
            // The field itself, not the spot on it: a logistics transfer
            // takes its cargo from the objective nearest this point.
            rtb: Some(home),
            origin: Some(field.oid),
            ammo: 0,
            jtac: None,
            // Filled in by start_action once the spawn has succeeded.
            paid_by: None,
            carried: 0,
        };
        // A helicopter may lift off from open ground right where its units
        // are put, so they go on the ground at the spot. A fixed-wing flight
        // is moved onto its parking spots by the spawn whatever is recorded
        // here, so keep the air placement: it skips the land/water check a
        // spread-out formation could fail at a coastal field.
        let placement = if rotary {
            SpawnLoc::AtPosExact { pos, group_heading: heading }
        } else {
            sloc
        };
        let gid = self
            .add_group(
                spctx,
                idx,
                side,
                placement,
                &args.cfg.template,
                origin,
                tags | UnitTag::Driveable,
            )
            .context("creating group")?;
        info!("[LAUNCH] {gid:?} ({}) starting up at {}", args.cfg.template, field.name);
        let spawned = gen_mission(self, gid, pos)
            .context("generating mission for new unit")
            .and_then(|mission| {
                self.ephemeral.launch_requests.insert(
                    gid,
                    LaunchRequest { field: field.oid, cold: false, open_ground: false },
                );
                self.ephemeral
                    .spawn_group(
                        perf,
                        &self.persisted,
                        idx,
                        spctx,
                        group!(self, gid)?,
                        mission,
                    )
                    .context("spawning group")
            });
        // The group is already in the db. If it never made it into DCS it
        // must not stay there: the caller errors out without charging, and a
        // leftover would sit in `actions` as a phantom -- counted against the
        // action's limit and "respawned" on the next restart.
        if let Err(e) = spawned {
            self.ephemeral.launch_requests.remove(&gid);
            if let Err(de) = self.delete_group(&gid) {
                error!("could not remove unspawned action group {gid:?}: {de:?}");
            }
            return Err(e);
        }
        if let Some(need) = need.as_ref() {
            self.air_stock_draw(gid, side, field.oid, need);
        }
        Ok(gid)
    }

    fn awacs_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        spawn_pos: Vector2,
        args: WithPosAndGroup<()>,
    ) -> Result<Vec<MissionPoint>> {
        let group = group!(self, args.group)?;
        let (freq, tacan, callsign) = match &group.origin {
            DeployKind::Action { spec, name, .. } => match &spec.kind {
                ActionKind::Awacs(aw) => (
                    aw.plane.freq,
                    tacan_beacon_task(&aw.plane, name.as_ref(), BeaconSystem::TACAN),
                    callsign_command_task(&aw.plane),
                ),
                _ => (None, None, None),
            },
            _ => (None, None, None),
        };
        let init_task = if group.tags.contains(UnitTag::Link16) {
            let mut tasks = vec![
                Task::AWACS,
                Task::WrappedCommand(Command::SetUnlimitedFuel(true)),
                Task::WrappedCommand(Command::SetFrequency {
                    frequency: freq.unwrap_or(264000000),
                    modulation: Modulation::AM,
                    power: 25,
                }),
                Task::WrappedCommand(Command::EPLRS {
                    enable: true,
                    group: Some(dcso3::env::miz::GroupId::from(1)),
                }),
            ];
            if let Some(t) = tacan.clone() {
                tasks.push(t);
            }
            if let Some(t) = callsign.clone() {
                tasks.push(t);
            }
            Task::ComboTask(tasks)
        } else {
            let mut tasks = vec![
                Task::AWACS,
                Task::WrappedCommand(Command::SetFrequency {
                    frequency: freq.unwrap_or(125000000),
                    modulation: Modulation::AM,
                    power: 25,
                }),
                Task::WrappedCommand(Command::SetUnlimitedFuel(true)),
            ];
            if let Some(t) = tacan {
                tasks.push(t);
            }
            if let Some(t) = callsign {
                tasks.push(t);
            }
            Task::ComboTask(tasks)
        };
        let main_task = vec![Task::AWACS];
        self.ai_loiter_point_mission(
            side,
            ucid,
            args,
            OrbitPattern::RaceTrack,
            spawn_pos,
            |k| matches!(k, ActionKind::Awacs(_)),
            move || init_task.clone(),
            move || main_task.clone(),
        )
    }

    fn move_awacs(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        ucid: Option<Ucid>,
        args: WithPosAndGroup<()>,
    ) -> Result<Option<GroupId>> {
        let gid = args.group;
        let group = group!(self, gid)?;
        let pos = group_position(spctx.lua(), &group.name)?;
        let station = args.pos;
        let mission = self
            .awacs_mission(side, ucid, pos, args)
            .context("generating awacs mission")?;
        self.set_station_mission(spctx, gid, station, ucid, mission)
            .context("setting ai mission")?;
        Ok(None)
    }

    fn awacs(
        &mut self,
        perf: &mut PerfInner,
        spctx: &SpawnCtx,
        idx: &MizIndex,
        side: Side,
        ucid: Option<Ucid>,
        name: String,
        action: Action,
        args: WithPos<AwacsCfg>,
    ) -> Result<Option<GroupId>> {
        Ok(Some(self.add_and_spawn_ai_air(
            perf,
            spctx,
            idx,
            side,
            &ucid,
            name,
            action,
            0.,
            &WithPos { cfg: args.cfg.plane, pos: args.pos },
            None,
            UnitTag::AWACS.into(),
            move |db, gid, pos| {
                db.awacs_mission(
                    side,
                    ucid,
                    pos,
                    WithPosAndGroup { cfg: (), pos: args.pos, group: gid },
                )
            },
        )?))
    }

    fn ai_loiter_point_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        args: WithPosAndGroup<()>,
        pattern: OrbitPattern,
        spawn_point: Vector2,
        validator: impl Fn(&ActionKind) -> bool,
        init_task: impl Fn() -> Task + 'static,
        main_task: impl Fn() -> Vec<Task> + 'static,
    ) -> Result<Vec<MissionPoint>> {
        let enemy = side.opposite();
        let heading = match pattern {
            OrbitPattern::Circle => 0.,
            OrbitPattern::RaceTrack => {
                racetrack_dist_and_heading(&self.persisted.objectives, args.pos, enemy).1
            }
            OrbitPattern::Custom(x) => bail!("invalid orbit pattern {x}"),
        };
        let group = group_mut!(self, args.group)?;
        if group.side != side {
            bail!("can't move the other team's awacs")
        }
        let (altitude, alt_typ, speed, marks, player) = match &mut group.origin {
            DeployKind::Action { marks, spec, loc, player, .. } => {
                if !validator(&spec.kind) {
                    bail!("this move action is not compatible with the selected group")
                }
                match &mut spec.kind {
                    ActionKind::Awacs(AwacsCfg { plane: a, .. })
                    | ActionKind::Tanker(a)
                    | ActionKind::Drone(DroneCfg { plane: a, .. })
                    | ActionKind::Recon(ReconCfg { plane: a, .. })
                    | ActionKind::CruiseMissileSpawn(a)
                    | ActionKind::Fighters(a)
                    | ActionKind::Attackers(a)
                    | ActionKind::Sead(a) => {
                        match loc {
                            SpawnLoc::InAir { pos: oldpos, .. } => {
                                let dir = *oldpos - args.pos;
                                let step = dir.magnitude() / 4.;
                                let dir = dir.normalize();
                                let (old_dist, _) = racetrack_dist_and_heading(
                                    &self.persisted.objectives,
                                    *oldpos,
                                    enemy,
                                );
                                for i in 1..4 {
                                    let pos = *oldpos + dir * (step * i as f64);
                                    let (dist, _) = racetrack_dist_and_heading(
                                        &self.persisted.objectives,
                                        pos,
                                        enemy,
                                    );
                                    if old_dist < dist && dist - old_dist >= 500. {
                                        *player = ucid;
                                    }
                                }
                                *oldpos = args.pos;
                                for id in marks.drain() {
                                    self.ephemeral.msgs().delete_mark(id)
                                }
                            }
                            SpawnLoc::AtPos { .. }
                            | SpawnLoc::AtPosExact { .. }
                            | SpawnLoc::AtPosWithCenter { .. }
                            | SpawnLoc::AtPosWithComponents { .. }
                            | SpawnLoc::AtTrigger { .. } => {
                                bail!("race tracker not spawning in air")
                            }
                        }
                        (a.altitude, a.altitude_typ.clone(), a.speed, marks, player)
                    }
                    ActionKind::AttackersWaypoint
                    | ActionKind::SeadWaypoint
                    | ActionKind::AwacsWaypoint
                    | ActionKind::DroneWaypoint
                    | ActionKind::CruiseMissileWaypoint
                    | ActionKind::TankerWaypoint
                    | ActionKind::FighersWaypoint
                    | ActionKind::Move(_)
                    | ActionKind::Rtb
                    | ActionKind::Deployable(_)
                    | ActionKind::FatCow(_)
                    | ActionKind::Paratrooper(_)
                    | ActionKind::Bomber(_)
                    | ActionKind::Nuke(_)
                    | ActionKind::LogisticsRepair(_)
                    | ActionKind::LogisticsTransfer(_)
                    | ActionKind::CarrierWaypoint
                    | ActionKind::CarrierRepair
                    | ActionKind::CarrierRespawn
                    | ActionKind::Artillery(_)
                    | ActionKind::AddTask(_)
                    | ActionKind::RemoveTask(_)
                    | ActionKind::Reinforce(_)
                    | ActionKind::Strike(_)
                    | ActionKind::NavalCruiseMissileStrike(_) => {
                        bail!("not a race tracker")
                    }
                }
            }
            DeployKind::Crate { .. }
            | DeployKind::Deployed { .. }
            | DeployKind::Objective { .. }
            | DeployKind::ObjectiveDeprecated
            | DeployKind::Troop { .. }
            | DeployKind::DownedPilot { .. }
            | DeployKind::Dismount { .. } => bail!("not a race tracker"),
        };
        let responsible = player
            .as_ref()
            .and_then(|u| self.persisted.players.get(u))
            .map(|p| p.name.clone())
            .unwrap_or(String::from(""));
        let (point1, point2) = match pattern {
            OrbitPattern::Circle => {
                marks.insert(self.ephemeral.msgs().mark_to_side(
                    side,
                    args.pos,
                    true,
                    format_compact!(
                        "{} orbit point 1\nresponsible party: {}",
                        args.group,
                        responsible
                    ),
                ));
                (args.pos, None)
            }
            OrbitPattern::RaceTrack => {
                let point1 = args.pos
                    + pointing_towards2(change_heading(heading, -std::f64::consts::PI))
                        * 30_000.;
                let point2 = args.pos + pointing_towards2(heading) * 30_000.;
                marks.insert(self.ephemeral.msgs().mark_to_side(
                    side,
                    point1,
                    true,
                    format_compact!(
                        "{} race point 1\nresponsible party: {}",
                        args.group,
                        responsible
                    ),
                ));
                marks.insert(self.ephemeral.msgs().mark_to_side(
                    side,
                    point2,
                    true,
                    format_compact!(
                        "{} race point 2\nresponsible party: {}",
                        args.group,
                        responsible
                    ),
                ));
                (point1, Some(point2))
            }
            OrbitPattern::Custom(x) => bail!("invalid orbit pattern {x}"),
        };
        self.ephemeral.dirty();
        macro_rules! wpt {
            ($name:expr, $pos:expr, $task:expr) => {
                MissionPoint {
                    action: Some(ActionTyp::Air(TurnMethod::FlyOverPoint)),
                    typ: PointType::TurningPoint,
                    airdrome_id: None,
                    helipad: None,
                    time_re_fu_ar: None,
                    link_unit: None,
                    pos: LuaVec2($pos),
                    alt: altitude,
                    alt_typ: Some(alt_typ.clone()),
                    speed,
                    eta: None,
                    speed_locked: None,
                    eta_locked: None,
                    name: Some($name.into()),
                    task: Box::new($task),
                }
            };
        }
        match &pattern {
            OrbitPattern::Circle => {
                let mut tlist = vec![Task::Orbit {
                    pattern: OrbitPattern::Circle,
                    point: Some(LuaVec2(point1)),
                    point2: None,
                    speed: Some(speed),
                    altitude: Some(altitude),
                }];
                for t in main_task() {
                    tlist.push(t);
                }
                Ok(vec![
                    wpt!("ip", spawn_point, init_task()),
                    wpt!("orbit", point1, Task::ComboTask(tlist)),
                ])
            }
            OrbitPattern::RaceTrack => {
                let pt2 = point2.ok_or_else(|| anyhow!("racetrack requires point2"))?;
                let mut tlist = vec![Task::Orbit {
                    pattern: OrbitPattern::RaceTrack,
                    point: Some(LuaVec2(point1)),
                    point2: Some(LuaVec2(pt2)),
                    speed: Some(speed),
                    altitude: Some(altitude),
                }];
                for t in main_task() {
                    tlist.push(t);
                }
                Ok(vec![
                    wpt!("ip", spawn_point, init_task()),
                    wpt!("point1", point1, Task::ComboTask(tlist.clone())),
                    wpt!("point2", pt2, Task::ComboTask(tlist)),
                ])
            }
            OrbitPattern::Custom(x) => bail!("invalid orbit pattern {x}"),
        }
    }

    fn cruise_missile_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        spawn_pos: Vector2,
        args: WithPosAndGroup<()>,
    ) -> Result<Vec<MissionPoint>> {
        let group = group!(self, args.group)?;
        let (freq, tacan, callsign) = match &group.origin {
            DeployKind::Action { spec, name, .. } => match &spec.kind {
                ActionKind::CruiseMissileSpawn(pl) => (
                    pl.freq,
                    tacan_beacon_task(pl, name.as_ref(), BeaconSystem::TACAN),
                    callsign_command_task(pl),
                ),
                _ => (None, None, None),
            },
            _ => (None, None, None),
        };
        let mut init_tasks = vec![Task::WrappedCommand(Command::SetUnlimitedFuel(true))];
        if let Some(f) = freq {
            init_tasks.push(Task::WrappedCommand(Command::SetFrequency {
                frequency: f,
                modulation: Modulation::AM,
                power: 25,
            }));
        }
        if group.tags.contains(UnitTag::Link16) {
            init_tasks.push(Task::WrappedCommand(Command::EPLRS {
                enable: true,
                group: Some(dcso3::env::miz::GroupId::from(1)),
            }));
        }
        if let Some(t) = tacan {
            init_tasks.push(t);
        }
        if let Some(t) = callsign {
            init_tasks.push(t);
        }
        let init_task = Task::ComboTask(init_tasks);
        self.ai_loiter_point_mission(
            side,
            ucid,
            args,
            OrbitPattern::Circle,
            spawn_pos,
            |k| matches!(k, ActionKind::CruiseMissileSpawn(_)),
            move || init_task.clone(),
            std::vec::Vec::new,
        )
    }

    /// Give a re-stationed flight its new mission: now if it is in the air,
    /// once it is (`flush_pending_air_stations`) if it is still on the
    /// ground. A `set_task` on the ramp replaces the takeoff waypoint with a
    /// turning point on its own stand, and the flight never taxis -- which is
    /// what a commander's Station order on a freshly bought AWACS did.
    fn set_station_mission(
        &mut self,
        spctx: &SpawnCtx,
        gid: GroupId,
        station: Vector2,
        ucid: Option<Ucid>,
        mission: Vec<MissionPoint>,
    ) -> Result<()> {
        let name = group!(self, gid)?.name.clone();
        if group_airborne(spctx.lua(), &name) {
            self.ephemeral.pending_air_station.remove(&gid);
            return self.set_ai_mission(spctx, gid, mission);
        }
        info!(
            "{name} is still on the ground -- its new station is given once it is airborne"
        );
        self.ephemeral.pending_air_station.insert(gid, (station, ucid));
        Ok(())
    }

    /// Move one of the side's AI flights (an AWACS or tanker the HQ keeps) to
    /// a new orbit at `station`, as a Station order would: now if it is in
    /// the air, once it is airborne if it is still starting up. It stays
    /// whoever's it was.
    pub(crate) fn restation_air(
        &mut self,
        spctx: &SpawnCtx,
        gid: GroupId,
        station: Vector2,
    ) -> Result<()> {
        let group = group!(self, gid)?;
        let (side, name) = (group.side, group.name.clone());
        let ucid = match &group.origin {
            DeployKind::Action { player, .. } => *player,
            _ => bail!("{name} is not an AI flight"),
        };
        let pos = group_position(spctx.lua(), &name)?;
        let args = WithPosAndGroup { cfg: (), pos: station, group: gid };
        let mission = self.station_mission(side, ucid, pos, args)?;
        self.set_station_mission(spctx, gid, station, ucid, mission)
    }

    /// The station mission for whichever kind of AI flight `args.group` is.
    fn station_mission(
        &mut self,
        side: Side,
        ucid: Option<Ucid>,
        spawn_pos: Vector2,
        args: WithPosAndGroup<()>,
    ) -> Result<Vec<MissionPoint>> {
        let kind = match &group!(self, args.group)?.origin {
            DeployKind::Action { spec, .. } => spec.kind.clone(),
            _ => bail!("not an AI flight"),
        };
        match kind {
            ActionKind::Awacs(_) => self.awacs_mission(side, ucid, spawn_pos, args),
            ActionKind::Tanker(_) => self.tanker_mission(side, ucid, spawn_pos, args),
            ActionKind::Drone(_) => self.drone_mission(side, ucid, spawn_pos, args),
            ActionKind::Fighters(_) => {
                self.ai_fighters_mission(side, ucid, spawn_pos, args)
            }
            ActionKind::Attackers(_) => {
                self.ai_attackers_mission(side, ucid, spawn_pos, args)
            }
            ActionKind::Sead(_) => self.ai_sead_mission(side, ucid, spawn_pos, args),
            ActionKind::CruiseMissileSpawn(_) => {
                self.cruise_missile_mission(side, ucid, spawn_pos, args)
            }
            _ => bail!("this flight can't be given a station"),
        }
    }

    /// Station orders held while their flight was on the ground (see
    /// `set_station_mission`), given as soon as it is up.
    pub(crate) fn flush_pending_air_stations(&mut self, lua: MizLua) {
        if self.ephemeral.pending_air_station.is_empty() {
            return;
        }
        let pending: Vec<(GroupId, Vector2, Option<Ucid>)> = self
            .ephemeral
            .pending_air_station
            .iter()
            .map(|(gid, (pos, ucid))| (*gid, *pos, *ucid))
            .collect();
        let spctx = match SpawnCtx::new(lua) {
            std::result::Result::Ok(s) => s,
            Err(e) => {
                error!("flush_pending_air_stations: spawn ctx: {e:?}");
                return;
            }
        };
        for (gid, station, ucid) in pending {
            let Some(group) = self.persisted.groups.get(&gid) else {
                self.ephemeral.pending_air_station.remove(&gid);
                continue;
            };
            let (name, side) = (group.name.clone(), group.side);
            if !group_airborne(lua, &name) {
                continue;
            }
            self.ephemeral.pending_air_station.remove(&gid);
            let args = WithPosAndGroup { cfg: (), pos: station, group: gid };
            let res = group_position(lua, &name)
                .and_then(|pos| self.station_mission(side, ucid, pos, args))
                .and_then(|mission| self.set_ai_mission(&spctx, gid, mission));
            match res {
                Err(e) => {
                    warn!("{name} is airborne but its held station order failed: {e:?}")
                }
                _ => info!(
                    "{name} is airborne, flying to the station it was given on the ground"
                ),
            }
        }
    }

    fn set_ai_mission(
        &mut self,
        spctx: &SpawnCtx,
        gid: GroupId,
        mission: Vec<MissionPoint>,
    ) -> Result<()> {
        let group = group!(self, gid)?;
        let group = Group::get_by_name(spctx.lua(), &group.name)?;
        let con = group.get_controller().context("getting controller")?;
        con.set_task(Task::Mission { airborne: Some(true), route: mission.clone() })?;
        con.set_task(Task::Mission { airborne: Some(true), route: mission })
            .context("setting mission")
    }

    fn bomb_targets(
        &self,
        lua: MizLua,
        side: Side,
        jtacs: &Jtacs,
        cfg: &BomberCfg,
        target: Vector2,
    ) -> Result<()> {
        let mut rng = thread_rng();
        let land = Land::singleton(lua)?;
        let act = Trigger::singleton(lua)?.action()?;
        // Every friendly JTAC within 15 km lends its contacts, but a contact
        // only counts once (two JTACs seeing one tank used to spend two of the
        // run's targets on it), and with `strike_radius_m` only those within
        // that much of the aim point: without it a run reached each JTAC's
        // whole spotting range, ~30 km, and cleared several bases at once.
        let radius = cfg.strike_radius_m.map(|r| r as f64);
        let mut hit: FxHashSet<EnId> = FxHashSet::default();
        for (id, ct) in jtacs.contacts_near_point(side, target, 15_000.) {
            if hit.len() >= cfg.targets as usize {
                break;
            }
            let at = Vector2::new(ct.pos.x, ct.pos.z);
            if radius.is_some_and(|r| (at - target).magnitude() > r) || !hit.insert(*id) {
                continue;
            }
            // a miss in any direction (the old offset only ever fell north-east)
            let a = rng.gen_range(0. ..std::f64::consts::TAU);
            let mag = rng.gen_range(0. ..cfg.accuracy.max(1) as f64);
            let pos = at + Vector2::new(a.cos(), a.sin()) * mag;
            let alt = land.get_height(LuaVec2(pos))?;
            let pos = Vector3::new(pos.x, alt, pos.y);
            act.explosion(LuaVec3(pos), cfg.power as f32)?
        }
        Ok(())
    }

    fn repair_target(
        &mut self,
        target: Vector2,
        ucid: Option<Ucid>,
        side: Side,
    ) -> Result<()> {
        let (dist, _, obj) =
            Self::objective_near_point(&self.persisted.objectives, target, |o| {
                o.owner == side
            })
            .ok_or_else(|| anyhow!("no friendly objective near drop off point"))?;
        if dist > 5_000. {
            bail!("no friendly objective near drop off point")
        }
        let oid = obj.id;
        if let Some(ucid) = ucid {
            self.ephemeral.stat(Stat::Repair { id: oid, by: ucid });
        }
        self.repair_one_logi_step(side, self.ephemeral.now(), oid)?;
        Ok(())
    }

    fn transfer_to_target(
        &mut self,
        lua: MizLua,
        src: Vector2,
        target: Vector2,
        ucid: Option<Ucid>,
        side: Side,
    ) -> Result<()> {
        let (dist, _, src) =
            Self::objective_near_point(&self.persisted.objectives, src, |o| {
                o.owner == side
            })
            .ok_or_else(|| anyhow!("no friendly objective near source point"))?;
        if dist > 5_000. {
            bail!("no friendly objective near source point")
        }
        let (dist, _, tgt) =
            Self::objective_near_point(&self.persisted.objectives, target, |o| {
                o.owner == side
            })
            .ok_or_else(|| anyhow!("no friendly objective near target point"))?;
        if dist > 5_000. {
            bail!("no friendly objective near target point")
        }
        let src = src.id;
        let tgt = tgt.id;
        if let Some(ucid) = ucid {
            self.ephemeral.stat(Stat::SupplyTransfer { from: src, to: tgt, by: ucid });
        }
        let all = super::logistics::Carries::everything();
        self.transfer_supplies(lua, src, tgt, &all).map(|_| ())
    }

    fn deployable_to_point(
        &mut self,
        lua: MizLua,
        idx: &MizIndex,
        pos: Vector2,
        dep: String,
        side: Side,
        ucid: Ucid,
        cost_fraction: f32,
    ) -> Result<()> {
        let spec = self
            .ephemeral
            .deployable_idx
            .get(&side)
            .ok_or_else(|| anyhow!("no such deployable {dep} for {side}"))?
            .deployables_by_name
            .get(dep.as_str())
            .ok_or_else(|| anyhow!("no such deployable {dep} for {side}"))?
            .clone();
        let (n, oldest) = self.number_deployed(side, &dep)?;
        if n >= spec.limit as usize {
            match spec.limit_enforce {
                LimitEnforceTyp::DenyCrate => {
                    bail!("the max number of {:?} are already deployed", dep)
                }
                LimitEnforceTyp::DeleteOldest => match oldest {
                    Some(Oldest::Group(gid)) => self.delete_group(&gid)?,
                    Some(Oldest::Objective(oid)) => self.delete_objective(&oid)?,
                    None => (),
                },
            }
        }
        let spctx = SpawnCtx::new(lua)?;
        if let Err(e) = spctx.remove_scenery(pos, 50.) {
            warn!("could not clear scenery at deploy point: {e:?}");
        }
        let spawnloc = SpawnLoc::AtPos {
            pos,
            offset_direction: Vector2::new(1., 0.),
            group_heading: 0.,
        };
        match &spec.kind {
            DeployableKind::Objective(parts) => {
                let oid = self.add_farp(lua, &spctx, idx, side, pos, &spec, parts)?;
                self.ephemeral.stat(Stat::DeployFarp {
                    by: ucid,
                    oid,
                    deployable: spec
                        .path
                        .last()
                        .ok_or_else(|| anyhow!("deployable has empty path"))?
                        .clone(),
                });
                Ok(())
            }
            DeployableKind::Group { template } => {
                let origin = DeployKind::Deployed {
                    player: ucid,
                    moved_by: None,
                    spec: spec.clone(),
                    cost_fraction,
                    origin: None,
                    jtac: None,
                    ordered: false,
                };
                let gid = self.add_and_queue_group(
                    &spctx,
                    idx,
                    side,
                    spawnloc,
                    template,
                    origin,
                    BitFlags::empty(),
                    None,
                )?;
                self.ephemeral.stat(Stat::DeployGroup {
                    gid,
                    deployable: dep,
                    by: ucid,
                    aircraft: None,
                    method: None,
                });
                Ok(())
            }
        }
    }

    /// `pub(super)` (not private) -- also called from `db::logistics` for the
    /// AI helo troop-insertion mission, which spawns the same troop group
    /// once the helo has landed instead of air-dropping it.
    pub(super) fn paratroops_to_point(
        &mut self,
        lua: MizLua,
        idx: &MizIndex,
        pos: Vector2,
        troop: String,
        side: Side,
        ucid: Ucid,
        origin: ObjectiveId,
        // share of the squad the player paid for (0 when the treasury did),
        // which is what a -delete refunds them
        cost_fraction: f32,
    ) -> Result<()> {
        let troop_cfg = self
            .ephemeral
            .deployable_idx
            .get(&side)
            .ok_or_else(|| anyhow!("no such troop {troop} for {side}"))?
            .squads_by_name
            .get(troop.as_str())
            .ok_or_else(|| anyhow!("no such troop {troop} for {side}"))?
            .clone();
        let spawnpos = SpawnLoc::AtPos {
            pos,
            offset_direction: Vector2::new(1., 0.),
            group_heading: 0.,
        };
        let dk = DeployKind::Troop {
            player: ucid,
            moved_by: None,
            spec: troop_cfg.clone(),
            origin: Some(origin),
            cost_fraction,
            jtac: None,
        };
        let spctx = SpawnCtx::new(lua)?;
        let (n, oldest) = self.number_troops_deployed(side, troop_cfg.name.as_str())?;
        let to_delete = if n < troop_cfg.limit as usize {
            None
        } else {
            match troop_cfg.limit_enforce {
                LimitEnforceTyp::DeleteOldest => oldest,
                LimitEnforceTyp::DenyCrate => {
                    bail!(
                        "the maximum number of {} troops are already deployed",
                        troop_cfg.name
                    )
                }
            }
        };
        if let Some(gid) = to_delete {
            self.delete_group(&gid)?
        }
        let gid = self.add_and_queue_group(
            &spctx,
            idx,
            side,
            spawnpos,
            &troop_cfg.template,
            dk,
            BitFlags::empty(),
            None,
        )?;
        self.ephemeral.stat(Stat::DeployTroop { troop, by: ucid, gid });
        Ok(())
    }

    pub fn advance_actions(
        &mut self,
        lua: MizLua,
        idx: &MizIndex,
        jtacs: &Jtacs,
        now: DateTime<Utc>,
    ) -> Result<()> {
        let mut to_delete: SmallVec<[GroupId; 4]> = smallvec![];
        let mut to_bomb: SmallVec<[(BomberCfg, Vector2, Side); 2]> = smallvec![];
        let mut to_repair: SmallVec<[(Vector2, Option<Ucid>, Side); 2]> = smallvec![];
        let mut to_transfer: SmallVec<[(Vector2, Vector2, Option<Ucid>, Side); 2]> =
            smallvec![];
        // the last field is the owner's cost_fraction: 0 for a treasury-paid order
        let mut to_deploy: SmallVec<[(Vector2, String, Side, Ucid, f32); 2]> =
            smallvec![];
        let mut to_paratroop: SmallVec<
            [(Vector2, String, Side, Ucid, ObjectiveId, f32); 2],
        > = smallvec![];
        // (payer, points, group name) for flights that made it home after an
        // RTB order. Applied after the pass, through adjust_points.
        let mut to_refund: SmallVec<[(Ucid, i32, String); 2]> = smallvec![];
        // Reinforcement convoys, settled after the pass (see reinforce.rs).
        let mut reinforcements: SmallVec<[GroupId; 2]> = smallvec![];
        // Nothing in this pass may `?` out: it runs over every action group on
        // the server, and one bad group used to abort it for all of them --
        // after `destination.take()` had already consumed a delivery, so that
        // drop was simply lost. A unit that has gone missing just doesn't
        // count as arrived.
        macro_rules! at_dest {
            ($group:expr, $dest:expr, $radius:expr) => {{
                let r2 = f64::powi($radius, 2);
                $group
                    .units
                    .into_iter()
                    .filter_map(|uid| self.persisted.units.get(uid))
                    .any(|unit| {
                        na::distance_squared(&unit.pos.into(), &$dest.into()) <= r2
                    })
            }};
        }

        for gid in &self.persisted.actions {
            let Some(group) = self.persisted.groups.get_mut_cow(gid) else {
                error!("advance_actions: action group {gid:?} is missing");
                continue;
            };

            if let DeployKind::Action {
                spec,
                time,
                destination,
                rtb,
                player,
                origin,
                paid_by,
                ..
            } = &mut group.origin
            {
                let cost_fraction =
                    if matches!(*paid_by, Some((_, 0))) { 0. } else { 1. };
                match &spec.kind {
                    ActionKind::Awacs(AwacsCfg { plane: ai, .. })
                    | ActionKind::Fighters(ai)
                    | ActionKind::Attackers(ai)
                    | ActionKind::CruiseMissileSpawn(ai)
                    | ActionKind::Drone(DroneCfg { plane: ai, .. })
                    | ActionKind::Recon(ReconCfg { plane: ai, .. })
                    | ActionKind::Tanker(ai) => {
                        if let Some(d) = ai.duration
                            && now - *time > Duration::hours(d as i64)
                        {
                            to_delete.push(*gid);
                        }
                    }
                    ActionKind::Sead(ai) => {
                        // Check duration first
                        if let Some(d) = ai.duration
                            && now - *time > Duration::hours(d as i64)
                        {
                            to_delete.push(*gid);
                            continue;
                        }
                        // SEAD groups now require manual RTB - no automatic RTB based on ammunition
                    }
                    // DCS does a strike's damage; the flight only has to
                    // get there and come home.
                    ActionKind::Strike(_) => {
                        if let Some(target) = *destination
                            && at_dest!(group, target, 10_000.)
                        {
                            destination.take();
                        }
                        if destination.is_none()
                            && let Some(target) = *rtb
                            && at_dest!(group, target, 10_000.)
                        {
                            to_delete.push(*gid);
                        }
                    }
                    ActionKind::Bomber(b) => {
                        if let Some(target) = *destination
                            && at_dest!(group, target, 10_000.)
                        {
                            destination.take();
                            to_bomb.push((b.clone(), target, group.side));
                        }
                        if destination.is_none()
                            && let Some(target) = *rtb
                            && at_dest!(group, target, 10_000.)
                        {
                            to_delete.push(*gid);
                        }
                    }
                    ActionKind::Rtb => {
                        if let Some(target) = *rtb
                            && at_dest!(group, target, 10_000.)
                        {
                            to_delete.push(*gid);
                            // Back to whoever paid for the flight. `player`
                            // is the responsible party, which is whoever
                            // last gave it a waypoint -- the refund used to
                            // go to them, and straight into their points
                            // without a stat or a reason.
                            let refund = (spec.cost as f64 * 0.25).ceil() as i32;
                            // paid_by with 0 paid: the treasury bought it
                            let payer = match *paid_by {
                                Some((u, paid)) => (paid > 0).then_some(u),
                                None => *player,
                            };
                            if let Some(ucid) = payer
                                && refund > 0
                            {
                                to_refund.push((ucid, refund, group.name.clone()));
                            }
                        }
                    }
                    ActionKind::LogisticsRepair(_) => {
                        if let Some(target) = *destination
                            && at_dest!(group, target, 800.)
                        {
                            destination.take();
                            to_repair.push((target, *player, group.side));
                            to_delete.push(group.id);
                        }
                    }
                    ActionKind::LogisticsTransfer(_) => {
                        if let Some(target) = *destination
                            && at_dest!(group, target, 800.)
                        {
                            destination.take();
                            if let Some(rtb) = *rtb {
                                to_transfer.push((rtb, target, *player, group.side));
                                to_delete.push(group.id);
                            }
                        }
                    }
                    ActionKind::Paratrooper(t) => {
                        if let Some(target) = *destination
                            && at_dest!(group, target, 800.)
                        {
                            destination.take();
                            match (*player, *origin) {
                                (Some(ucid), Some(origin)) => to_paratroop.push((
                                    target,
                                    t.name.clone(),
                                    group.side,
                                    ucid,
                                    origin,
                                    cost_fraction,
                                )),
                                // Nothing can deploy these troops. Say so
                                // once and let the flight go home, instead
                                // of failing the whole pass every tick.
                                (ucid, origin) => error!(
                                    "advance_actions: paratroop group {gid:?} can't drop, \
                                         needs a ucid ({ucid:?}) and an origin ({origin:?})"
                                ),
                            }
                        }
                        if destination.is_none()
                            && let Some(target) = *rtb
                            && at_dest!(group, target, 800.)
                        {
                            to_delete.push(*gid);
                        }
                    }
                    ActionKind::Deployable(d) => {
                        if let Some(target) = *destination
                            && at_dest!(group, target, 800.)
                        {
                            destination.take();
                            match *player {
                                Some(ucid) => to_deploy.push((
                                    target,
                                    d.name.clone(),
                                    group.side,
                                    ucid,
                                    cost_fraction,
                                )),
                                None => error!(
                                    "advance_actions: deployable group {gid:?} can't deploy without a ucid"
                                ),
                            }
                        }
                        if destination.is_none()
                            && let Some(target) = *rtb
                            && at_dest!(group, target, 800.)
                        {
                            to_delete.push(*gid);
                        }
                    }
                    ActionKind::Reinforce(_) => reinforcements.push(*gid),
                    ActionKind::Move(_)
                    | ActionKind::AwacsWaypoint
                    | ActionKind::FighersWaypoint
                    | ActionKind::AttackersWaypoint
                    | ActionKind::SeadWaypoint
                    | ActionKind::CruiseMissileWaypoint
                    | ActionKind::TankerWaypoint
                    | ActionKind::DroneWaypoint
                    | ActionKind::Nuke(_)
                    | ActionKind::CarrierWaypoint
                    | ActionKind::CarrierRepair
                    | ActionKind::CarrierRespawn
                    | ActionKind::Artillery(_)
                    | ActionKind::AddTask(_)
                    | ActionKind::FatCow(_)
                    | ActionKind::RemoveTask(_)
                    | ActionKind::NavalCruiseMissileStrike(_) => {
                        error!("advance_actions: {gid:?} should not be a group")
                    }
                }
            }
        }

        // Retire finished Move orders. This used to sit in the loop above,
        // under an `ActionKind::Move` arm no group ever reaches -- a move
        // creates no action group -- so it never ran and the map grew by one
        // entry per move for the life of the server.
        self.tend_moves(lua, now);
        self.ephemeral.groups_with_move_missions.retain(|gid, m| {
            match self.persisted.groups.get(gid) {
                None => false,
                Some(group) => {
                    let pos = centroid2d(
                        group
                            .units
                            .into_iter()
                            .filter_map(|uid| self.persisted.units.get(uid))
                            .filter(|u| !u.dead)
                            .map(|u| u.pos),
                    );
                    if (pos - m.dest).magnitude() > super::ground_move::ARRIVED_M {
                        true
                    } else {
                        for uid in &group.units {
                            match self.persisted.units.get(uid) {
                                None => {
                                    self.ephemeral.units_able_to_move.swap_remove(uid);
                                }
                                Some(unit) => {
                                    // troops/dismounts stay tracked (see unit_born)
                                    if !unit.tags.contains(UnitTag::Driveable)
                                        && !unit.tags.contains(UnitTag::Boat)
                                        && !self.persisted.troops.contains(gid)
                                        && !self.persisted.dismounts.contains(gid)
                                        && !matches!(
                                            group.origin,
                                            DeployKind::Deployed { .. }
                                                | DeployKind::Troop { .. }
                                        )
                                    {
                                        self.ephemeral
                                            .units_able_to_move
                                            .swap_remove(uid);
                                    }
                                }
                            }
                        }
                        false
                    }
                }
            }
        });

        for gid in to_delete {
            if let Err(e) = self.delete_group(&gid) {
                error!("delete action group failed {e:?}")
            }
        }
        for (ucid, amount, name) in to_refund {
            if let Some(p) = self.persisted.players.get(&ucid) {
                let (side, pname) = (p.side, p.name.clone());
                self.ephemeral.msgs().panel_to_side(
                    5,
                    false,
                    side,
                    format_compact!(
                        "{pname}'s {name} has RTB'd. points refunded: {amount}"
                    ),
                );
            }
            self.adjust_points(&ucid, amount, &format!("rtb refund for {name}"));
        }
        self.advance_reinforcements(&reinforcements, now);
        for (cfg, target, side) in to_bomb {
            if let Err(e) = self.bomb_targets(lua, side, jtacs, &cfg, target) {
                error!("bomb targets failed {e:?}")
            }
        }
        for (target, ucid, side) in to_repair {
            if let Err(e) = self.repair_target(target, ucid, side) {
                self.ephemeral.msgs().panel_to_side(
                    10,
                    false,
                    side,
                    format_compact!("repair mission failed {e:?}"),
                );
            }
        }
        for (src, target, ucid, side) in to_transfer {
            if let Err(e) = self.transfer_to_target(lua, src, target, ucid, side) {
                self.ephemeral.msgs().panel_to_side(
                    10,
                    false,
                    side,
                    format_compact!("transfer mission failed {e:?}"),
                );
            }
        }
        for (dst, troop, side, ucid, origin, cost_fraction) in to_paratroop {
            if let Err(e) = self.paratroops_to_point(
                lua,
                idx,
                dst,
                troop,
                side,
                ucid,
                origin,
                cost_fraction,
            ) {
                self.ephemeral.panel_to_player(
                    &self.persisted,
                    10,
                    &ucid,
                    format_compact!("paratroop mission failed {e:?}"),
                )
            }
        }
        for (dst, dep, side, ucid, cost_fraction) in to_deploy {
            if let Err(e) =
                self.deployable_to_point(lua, idx, dst, dep, side, ucid, cost_fraction)
            {
                self.ephemeral.panel_to_player(
                    &self.persisted,
                    10,
                    &ucid,
                    format_compact!("deploy mission failed {e:?}"),
                )
            }
        }
        Ok(())
    }

    /// Player-requested indirect fire support. Finds nearby friendly Armor/Mr/Lr
    /// groups within `cfg.max_range_m` and issues `Task::FireAtPoint` toward
    /// `args.pos`. Up to `cfg.max_groups` groups fire simultaneously.
    /// What moving a player's deployed group or troops to `pos` costs this
    /// side, by the server's own Move action: its price per step of
    /// distance. None if the server has no Move action (nobody may move
    /// them) or the group isn't one that moves.
    pub(crate) fn move_price(
        &self,
        side: Side,
        gid: &GroupId,
        pos: Vector2,
    ) -> Result<Option<u32>> {
        let group = group!(self, gid)?;
        let Some(action) = self
            .ephemeral
            .cfg
            .actions
            .get(&side)
            .and_then(|a| a.values().find(|a| matches!(a.kind, ActionKind::Move(_))))
        else {
            return Ok(None);
        };
        let ActionKind::Move(mc) = &action.kind else { return Ok(None) };
        let step = match &group.origin {
            DeployKind::Deployed { .. } => mc.deployable,
            DeployKind::Troop { .. } => mc.troop,
            _ => return Ok(None),
        };
        let from = self.group_center(gid)?;
        Ok(Some(move_cost(na::distance(&from.into(), &pos.into()), step, action.cost)))
    }

    /// A commander's Move: drive one of `side`'s deployed groups or troops to
    /// `pos` -- the same route a player's Move gives it, without charging a
    /// player (the caller charges the side).
    pub(crate) fn command_move_group(
        &mut self,
        spctx: &SpawnCtx,
        side: Side,
        gid: GroupId,
        pos: Vector2,
    ) -> Result<()> {
        let group = group!(self, gid)?;
        if group.side != side {
            bail!("that isn't ours")
        }
        let owner = match &group.origin {
            DeployKind::Deployed { player, .. } | DeployKind::Troop { player, .. } => {
                *player
            }
            _ => bail!("only deployed units and troops can be moved"),
        };
        self.move_group(
            spctx,
            side,
            &owner,
            0,
            WithPosAndGroup { cfg: MoveCfg { troop: 1, deployable: 1 }, pos, group: gid },
        )?;
        Ok(())
    }

    /// Where `gid` is headed now, and a few words on why, for the command
    /// map: a ground group's move order, an AI flight's orbit point (the
    /// loiter missions keep it in `loc`, and a Station order moves it), the
    /// station it flies to once airborne, the field it is returning to, or the
    /// target it was sent at.
    pub(crate) fn current_waypoint(
        &self,
        gid: &GroupId,
    ) -> Option<(Vector2, &'static str)> {
        if let Some(m) = self.ephemeral.groups_with_move_missions.get(gid) {
            return Some((m.dest, "Moving to waypoint"));
        }
        if let Some((p, _)) = self.ephemeral.pending_air_station.get(gid) {
            return Some((*p, "Taking off for station"));
        }
        let DeployKind::Action { spec, loc, destination, rtb, .. } =
            &self.persisted.groups.get(gid)?.origin
        else {
            return None;
        };
        match &spec.kind {
            ActionKind::Rtb => rtb.map(|p| (p, "Returning to base")),
            ActionKind::Awacs(_)
            | ActionKind::Tanker(_)
            | ActionKind::Drone(_)
            | ActionKind::Recon(_)
            | ActionKind::CruiseMissileSpawn(_)
            | ActionKind::Fighters(_)
            | ActionKind::Attackers(_)
            | ActionKind::Sead(_) => {
                let SpawnLoc::InAir { pos, .. } = loc else { return None };
                // SEAD works from a hold short of its station
                let reach = match &spec.kind {
                    ActionKind::Sead(_) => SEAD_STANDOFF_M + 15_000.,
                    _ => 15_000.,
                };
                let near =
                    self.group_center(gid).is_ok_and(|c| (c - *pos).magnitude() <= reach);
                Some((*pos, if near { "On station" } else { "Flying to station" }))
            }
            // Delivered (`advance_actions` takes the destination): on the
            // way home to the field it came from.
            _ => destination
                .map(|p| (p, "Inbound to target"))
                .or_else(|| rtb.map(|p| (p, "Returning to base"))),
        }
    }

    /// The longest reach of `gid`'s live guns and launchers, if it has any.
    pub(crate) fn battery_range(&self, gid: &GroupId) -> Option<f64> {
        let group = self.persisted.groups.get(gid)?;
        group
            .units
            .into_iter()
            .filter_map(|uid| self.persisted.units.get(uid))
            .filter(|u| {
                !u.dead
                    && crate::unitdb::fires_indirect(
                        &u.typ.0,
                        u.tags.0,
                        self.ephemeral
                            .cfg
                            .artillery
                            .as_ref()
                            .is_some_and(|c| c.units.contains_key(u.typ.0.as_str())),
                    )
            })
            // (max, min): the reach is the first.
            .map(|u| {
                crate::unitdb::artillery_range(
                    self.ephemeral.cfg.artillery.as_ref(),
                    &u.typ.0,
                )
                .0
            })
            .filter(|max| *max > 0.)
            .reduce(f64::max)
    }

    /// A commander's Fire: one battery of `side`'s fires on `target`. It has
    /// to be in range and reloaded (`ArtilleryCfg::cooldown_secs`, the same
    /// clock the Request Fires menu runs on).
    pub(crate) fn command_fire(
        &mut self,
        lua: MizLua,
        side: Side,
        gid: GroupId,
        target: Vector2,
    ) -> Result<compact_str::CompactString> {
        let cfg = self
            .ephemeral
            .cfg
            .artillery
            .clone()
            .ok_or_else(|| anyhow!("artillery isn't enabled on this server"))?;
        let group = group!(self, gid)?;
        if group.side != side {
            bail!("that battery isn't ours")
        }
        let name = group.name.clone();
        let range =
            self.battery_range(&gid).ok_or_else(|| anyhow!("{name} has no guns left"))?;
        let center = self.group_center(&gid)?;
        let d = na::distance(&center.into(), &target.into());
        if d > range {
            bail!(
                "{name} reaches {:.1} km; that is {:.1} km away",
                range / 1000.,
                d / 1000.
            )
        }
        let now = self.ephemeral.now();
        let cooldown = Duration::seconds(cfg.cooldown_secs as i64);
        if let Some(t) = self.ephemeral.arty_last_fired.get(&gid)
            && now - *t < cooldown
        {
            bail!(
                "{name} is reloading: ready in {} s",
                (cooldown - (now - *t)).num_seconds().max(1)
            )
        }
        let land = Land::singleton(lua)?;
        let alt = land.get_height(LuaVec2(target)).unwrap_or(0.);
        let fire_task = Task::FireAtPoint {
            point: LuaVec2(target),
            radius: Some(cfg.radius_m),
            expend_qty: None,
            weapon_type: None,
            altitude: Some(alt),
            altitude_type: Some(AltType::BARO),
            counter_battery_radius: cfg.shoot_and_scoot_m,
        };
        let dcs_group = Group::get_by_name(lua, name.as_str())
            .with_context(|| format_compact!("{name} is not in DCS right now"))?;
        let task =
            aim_and_fire_route(center, target, group_facing(self, &gid), fire_task);
        dcs_group.get_controller()?.set_task(task)?;
        self.ephemeral.arty_last_fired.insert(gid, now);
        self.claim_battery_for_player(gid, "commander's order");
        info!("command: {side:?} battery {name} firing at {target:?}");
        Ok(format_compact!("{name} firing, {:.1} km", d / 1000.))
    }

    pub(crate) fn artillery_strike(
        &mut self,
        lua: MizLua,
        side: Side,
        _ucid: Option<Ucid>,
        ai: bool,
        args: WithPos<ArtilleryCfg>,
    ) -> Result<Option<GroupId>> {
        let cfg = args.cfg.clone();
        let target_pos = args.pos;
        // `ai`: no player behind it, the HQ or the ground war calling for
        // fire. Those leave players' batteries alone (see `db::arty_claim`).
        let rules = self.ai_arty_rules(&cfg);
        if ai && !rules.enabled {
            bail!("AI fire missions are off (artillery.ai_fire_missions)");
        }

        let land = Land::singleton(lua)?;
        let alt = land.get_height(LuaVec2(target_pos)).unwrap_or(0.);
        // Fire missions cost nothing from the global Request Fires menu and
        // had no limit, so one player could keep every gun on the map firing
        // without pause. Each battery now needs `cooldown_secs` between
        // missions; one still reloading is passed over for the next in range.
        let now = self.ephemeral.now();
        let cooldown = Duration::seconds(cfg.cooldown_secs as i64);
        self.ephemeral.arty_last_fired.retain(|_, t| now - *t < cooldown);
        self.expire_battery_claims(rules, now);

        // Collect groups with alive Artillery/Launcher units within their configured range.
        // Works for ground artillery, missile launchers, and naval units — any unit type
        // listed in cfg.units or tagged Artillery/Launcher uses its configured range.
        let mut candidates: Vec<(GroupId, f64)> = Vec::new();
        let mut too_close = false;
        let mut reloading = false;
        let mut held: SmallVec<[(GroupId, super::arty_claim::AiHold); 4]> = smallvec![];
        {
            let group_ids: Vec<GroupId> = self
                .persisted
                .groups_by_side
                .get(&side)
                .map(|s| s.into_iter().copied().collect())
                .unwrap_or_default();

            for gid in group_ids {
                let group = match self.persisted.groups.get(&gid) {
                    Some(g) => g,
                    None => continue,
                };
                // Find the best (longest) range from alive Artillery/Launcher units in this group.
                let best_range = group
                    .units
                    .into_iter()
                    .filter_map(|uid| self.persisted.units.get(uid))
                    .filter(|u| {
                        !u.dead
                            && crate::unitdb::fires_indirect(
                                u.typ.as_str(),
                                u.tags.0,
                                cfg.units.contains_key(u.typ.as_str()),
                            )
                    })
                    .map(|u| crate::unitdb::artillery_range(Some(&cfg), u.typ.as_str()))
                    .max_by(|a, b| {
                        a.0.partial_cmp(&b.0).unwrap_or(std::cmp::Ordering::Equal)
                    });

                let (max_range, min_range) = match best_range {
                    None => continue, // no alive artillery/launcher units in this group
                    Some(r) => r,
                };
                let center = self.group_center(&gid).unwrap_or_default();
                let dist = na::distance(&center.into(), &target_pos.into());
                if min_range > 0.0 && dist < min_range {
                    too_close = true;
                } else if dist <= max_range {
                    if let Some(why) =
                        ai.then(|| self.ai_battery_hold(rules, &gid, now)).flatten()
                    {
                        held.push((gid, why));
                    } else if self.ephemeral.arty_last_fired.contains_key(&gid) {
                        reloading = true;
                    } else {
                        candidates.push((gid, dist));
                    }
                }
            }
        }

        if !held.is_empty() {
            info!(
                "artillery_strike: {side:?} AI fire mission at {target_pos:?} passed over {} player batteries: {held:?}",
                held.len()
            );
        }
        if candidates.is_empty() {
            if !held.is_empty() && !reloading && !too_close {
                bail!(
                    "every battery in range belongs to players or is on a player mission"
                );
            }
            if reloading {
                bail!(
                    "every battery in range fired within the last {}s, try again shortly",
                    cfg.cooldown_secs
                );
            }
            if too_close {
                bail!("target is too close for available artillery");
            }
            bail!("no friendly artillery/missiles in range of that position");
        }

        // Sort by distance (closest first) and cap at max_groups.
        candidates
            .sort_by(|a, b| a.1.partial_cmp(&b.1).unwrap_or(std::cmp::Ordering::Equal));
        candidates.truncate(cfg.max_groups);

        let fire_task = Task::FireAtPoint {
            point: LuaVec2(target_pos),
            radius: Some(cfg.radius_m),
            expend_qty: None,
            weapon_type: None,
            altitude: Some(alt),
            altitude_type: Some(AltType::BARO),
            counter_battery_radius: cfg.shoot_and_scoot_m,
        };

        let mut fired = 0u32;
        for (gid, _) in &candidates {
            let group_name = match self.persisted.groups.get(gid) {
                Some(g) => g.name.clone(),
                None => continue,
            };
            let dcs_group = match Group::get_by_name(lua, group_name.as_str()) {
                std::result::Result::Ok(g) => g,
                std::result::Result::Err(_) => continue,
            };
            let controller = match dcs_group.get_controller() {
                std::result::Result::Ok(c) => c,
                std::result::Result::Err(e) => {
                    error!("artillery_strike: get_controller {group_name}: {e}");
                    continue;
                }
            };
            let center = self.group_center(gid).unwrap_or(target_pos);
            let aim_task = aim_and_fire_route(
                center,
                target_pos,
                group_facing(self, gid),
                fire_task.clone(),
            );
            match controller.set_task(aim_task) {
                std::result::Result::Err(e) => {
                    error!("artillery_strike: set_task {group_name}: {e}");
                }
                std::result::Result::Ok(()) => {
                    info!(
                        "artillery_strike: ordered {:?} group {} to fire at {:?} ({})",
                        side,
                        group_name,
                        target_pos,
                        if ai { "AI" } else { "player" }
                    );
                    if !ai {
                        self.claim_battery_for_player(*gid, "Request Fires");
                    }
                    if cfg.cooldown_secs > 0 {
                        self.ephemeral.arty_last_fired.insert(*gid, now);
                    }
                    fired += 1;
                }
            }
        }

        if fired == 0 {
            bail!("all artillery groups are unavailable or out of range right now");
        }

        // Place a temporary F10 overlay: trajectory line + impact circle + label.
        // Gun centroid is the average position of the firing candidates.
        let gun_pos = {
            let sum = candidates.iter().fold(Vector2::zeros(), |acc, (gid, _)| {
                acc + self.group_center(gid).unwrap_or_default()
            });
            sum / candidates.len() as f64
        };
        self.ephemeral.on_fire_mission(
            gun_pos,
            target_pos,
            cfg.radius_m.max(500.),
            fired,
            side,
            now,
        );

        // Wake up any culled objective whose zone contains the target position so its
        // units are present in DCS to absorb the incoming fire.  We search for the
        // objective (owned by the enemy side) that either contains target_pos directly
        // or is closest to it within a generous 3 km fallback radius.
        {
            let fallback_sq = 3000.0_f64.powi(2);
            let mut best: Option<(ObjectiveId, f64)> = None;
            for (oid, obj) in &self.persisted.objectives {
                if obj.owner == side {
                    continue;
                }
                let d = if obj.zone.contains(target_pos) {
                    0.0_f64
                } else {
                    let d =
                        na::distance_squared(&obj.zone.pos().into(), &target_pos.into());
                    if d > fallback_sq {
                        continue;
                    }
                    d
                };
                if best.as_ref().map(|(_, bd)| d < *bd).unwrap_or(true) {
                    best = Some((*oid, d));
                }
            }
            if let Some((oid, _)) = best {
                self.ephemeral.artillery_targeted.insert(oid, now);
                info!(
                    "artillery_strike: marking objective {:?} as targeted for respawn",
                    oid
                );
            }
        }

        Ok(None)
    }

    /// Where to aim a fire mission on objective `oid`: the spot with the most
    /// of its owner's surviving ground units and buildings within `radius_m`.
    /// The HQ used to fire at the objective's centre, which on most bases is
    /// open ground, so the shells landed among nothing. `None` when nothing
    /// of the owner's is left standing there.
    pub(crate) fn artillery_aim(
        &self,
        oid: &ObjectiveId,
        radius_m: f64,
    ) -> Option<Vector2> {
        let o = self.persisted.objectives.get(oid)?;
        let gids = o.groups.get(&o.owner)?;
        let points: SmallVec<[Vector2; 64]> = gids
            .into_iter()
            .filter_map(|gid| self.persisted.groups.get(gid))
            .filter(|g| {
                !matches!(
                    g.kind,
                    Some(
                        dcso3::group::GroupCategory::Airplane
                            | dcso3::group::GroupCategory::Helicopter
                    )
                )
            })
            .flat_map(|g| g.units.into_iter())
            .filter_map(|uid| self.persisted.units.get(uid))
            .filter(|u| !u.dead)
            .map(|u| u.pos)
            .collect();
        densest_point(&points, radius_m)
    }
}

/// The centre of the most `points` any one circle of `radius` (at least
/// 100 m) can hold, centred on one of them; ties go to the earlier point.
fn densest_point(points: &[Vector2], radius: f64) -> Option<Vector2> {
    let r2 = radius.max(100.).powi(2);
    let near =
        |c: Vector2| points.iter().copied().filter(move |p| (p - c).norm_squared() <= r2);
    let best = points.iter().fold(None::<(usize, Vector2)>, |best, c| {
        let n = near(*c).count();
        match best {
            Some((m, _)) if m >= n => best,
            _ => Some((n, *c)),
        }
    })?;
    Some(centroid2d(near(best.1)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use bfprotocols::cfg::Cfg;

    #[test]
    fn artillery_aims_where_the_units_are() {
        // Three vehicles bunched 2 km east of the centre, one alone north.
        let pts = [
            Vector2::new(2000., 0.),
            Vector2::new(2050., 30.),
            Vector2::new(1980., -40.),
            Vector2::new(0., 1500.),
        ];
        let aim = densest_point(&pts, 200.).unwrap();
        assert!((aim - Vector2::new(2010., -3.333)).norm() < 1., "{aim:?}");
        assert!(densest_point(&[], 200.).is_none());
        // One unit: aim straight at it.
        assert_eq!(densest_point(&pts[3..], 200.), Some(Vector2::new(0., 1500.)));
    }
    use std::sync::Arc;

    /// A Db whose config has these Blue actions, all copies of one action
    /// from the example config (only the names matter here).
    fn db_with_actions(names: &[&str]) -> Db {
        let mut cfg = Cfg::default();
        let proto = cfg
            .actions
            .values()
            .flat_map(|a| a.values())
            .next()
            .expect("the example config has actions")
            .clone();
        cfg.actions.remove(&Side::Red);
        let blue = cfg.actions.entry(Side::Blue).or_default();
        blue.clear();
        for n in names {
            blue.insert((*n).into(), proto.clone());
        }
        let mut db = Db::default();
        db.ephemeral.cfg = Arc::new(cfg);
        db
    }

    #[test]
    fn split_name_takes_the_longest_matching_action() {
        let db = db_with_actions(&["JTAC", "JTAC Drone", "Tanker"]);
        let (name, _, args) =
            ActionCmd::split_name(&db, Side::Blue, "JTAC Drone M1").unwrap();
        assert_eq!((name.as_str(), args), ("JTAC Drone", "M1"));
        let (name, _, args) = ActionCmd::split_name(&db, Side::Blue, "jtac M1").unwrap();
        assert_eq!((name.as_str(), args), ("JTAC", "M1"));
        // what players paste from `-action help`: quotes and a colon
        let (name, _, args) =
            ActionCmd::split_name(&db, Side::Blue, "\"JTAC Drone\": M2").unwrap();
        assert_eq!((name.as_str(), args), ("JTAC Drone", "M2"));
        // a prefix of a longer word is not a match
        assert!(ActionCmd::split_name(&db, Side::Blue, "Tankers M1").is_err());
        // no actions for a side at all
        assert!(ActionCmd::split_name(&db, Side::Red, "Tanker M1").is_err());
    }

    #[test]
    fn split_name_never_slices_inside_a_character() {
        let db = db_with_actions(&["Tanker"]);
        // "Tanké" is 6 characters but 7 bytes; byte 6 is inside the é
        assert!(ActionCmd::split_name(&db, Side::Blue, "Tanké M1").is_err());
    }

    #[test]
    fn only_group_actions_count_against_the_group_limit() {
        for kind in [
            ActionKind::Rtb,
            ActionKind::CarrierRepair,
            ActionKind::CarrierRespawn,
            ActionKind::CarrierWaypoint,
            ActionKind::TankerWaypoint,
            ActionKind::FighersWaypoint,
        ] {
            assert!(!action_spawns_group(&kind), "{kind:?}");
        }
        let cfg = Cfg::default();
        for (side, actions) in &cfg.actions {
            for (name, a) in actions {
                let spawns = action_spawns_group(&a.kind);
                match &a.kind {
                    ActionKind::Tanker(_)
                    | ActionKind::Awacs(_)
                    | ActionKind::Fighters(_) => {
                        assert!(spawns, "{side:?} {name}")
                    }
                    ActionKind::Move(_)
                    | ActionKind::Nuke(_)
                    | ActionKind::Artillery(_) => {
                        assert!(!spawns, "{side:?} {name}")
                    }
                    _ => (),
                }
            }
        }
    }

    #[test]
    fn nuke_cost_is_geometric() {
        // The NukeCfg doc example: scale 4, base 1000.
        assert_eq!(nuke_cost(1000, 4, 0), 1000);
        assert_eq!(nuke_cost(1000, 4, 1), 250);
        assert_eq!(nuke_cost(1000, 4, 2), 62);
        assert_eq!(nuke_cost(1000, 4, 3), 15);
        assert_eq!(nuke_cost(1000, 4, 100), 1);
        // A scale of 0 or 1 never discounts.
        assert_eq!(nuke_cost(1000, 0, 5), 1000);
        assert_eq!(nuke_cost(1000, 1, 5), 1000);
    }

    #[test]
    fn move_cost_rounds_up_and_is_never_free() {
        assert_eq!(move_cost(0., 1000, 10), 10);
        assert_eq!(move_cost(1., 1000, 10), 10);
        assert_eq!(move_cost(1000., 1000, 10), 10);
        assert_eq!(move_cost(1001., 1000, 10), 20);
        assert_eq!(move_cost(5500., 1000, 10), 60);
        assert_eq!(move_cost(5500., 1000, 0), 0);
        assert_eq!(move_cost(5500., 0, 10), 55_000);
        assert_eq!(move_cost(1e12, 1, u32::MAX), u32::MAX);
    }

    #[test]
    fn sead_holds_short_of_the_sam_on_its_own_side() {
        let sam = Vector2::new(100_000., 50_000.);
        // From 200 km south: 40 km south of the site, not over it.
        let hold = sead_hold(Vector2::new(-100_000., 50_000.), sam);
        assert!((hold - Vector2::new(60_000., 50_000.)).norm() < 1., "{hold:?}");
        // Already inside the hold (sent on to a site it is next to): back out.
        let hold = sead_hold(Vector2::new(100_000., 60_000.), sam);
        assert!((hold - Vector2::new(100_000., 90_000.)).norm() < 1., "{hold:?}");
        // Right on top of it still gives a real point.
        let hold = sead_hold(sam, sam);
        assert!(((hold - sam).norm() - SEAD_STANDOFF_M).abs() < 1.);
    }

    #[test]
    fn waypoints_only_accept_their_own_kind() {
        let plane = AiPlaneCfg {
            kind: AiPlaneKind::FixedWing,
            duration: None,
            template: "T".into(),
            altitude: 1000.,
            altitude_typ: AltType::BARO,
            speed: 100.,
            freq: None,
            tacan_channel: None,
            tacan_band: None,
            tacan_callsign: None,
            callsign_id: None,
            callsign_number: None,
        };
        let tanker = ActionKind::Tanker(plane.clone());
        let fighters = ActionKind::Fighters(plane);
        assert!(waypoint_accepts(&ActionKind::TankerWaypoint, &tanker));
        assert!(!waypoint_accepts(&ActionKind::TankerWaypoint, &fighters));
        assert!(waypoint_accepts(&ActionKind::FighersWaypoint, &fighters));
        assert!(waypoint_accepts(&ActionKind::Rtb, &tanker));
        assert!(!waypoint_accepts(&ActionKind::Rtb, &ActionKind::Rtb));
        assert!(!waypoint_accepts(&ActionKind::CarrierWaypoint, &tanker));
    }
}
