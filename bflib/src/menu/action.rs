use super::{ArgPent, ArgQuad, ArgTriple, Pager};
use crate::{
    Context,
    db::{
        actions::{
            ActionArgs, ActionCmd, AddTaskArgs, TaskAt, WithObj, WithPos,
            WithPosAndGroup, WithTask, move_cost, waypoint_accepts,
        },
        group::DeployKind,
        tasks::TaskId,
    },
    menu::{jtac::call_bomber, objectives},
    spawnctx::SpawnCtx,
};
use anyhow::{Context as ErrContext, Result, anyhow, bail};
use bfprotocols::{
    cfg::{Action, ActionGeoLimit, ActionKind, TaskCfg, TaskTarget, UnitTag},
    db::{group::GroupId as DbGid, objective::ObjectiveId},
    perf::{Perf, PerfInner},
};
use compact_str::{CompactString, format_compact};
use dcso3::{
    LuaVec3, MizLua, String, Vector2, Vector3,
    coalition::Side,
    env::miz::GroupId,
    mission_commands::{GroupCommandItem, GroupSubMenu, MissionCommands},
    net::{SlotId, Ucid},
    object::DcsObject,
    trigger::MarkId,
    world::World,
};
use fxhash::FxHashMap;
use log::info;
use std::sync::Arc;

fn run_action(
    ctx: &mut Context,
    perf: &mut PerfInner,
    lua: MizLua,
    side: Side,
    slot: SlotId,
    ucid: Ucid,
    mark: Option<MarkId>,
    cmd: ActionCmd,
) -> Result<()> {
    let spctx = SpawnCtx::new(lua)?;
    ctx.db.start_action(lua, perf, &spctx, &ctx.idx, &ctx.jtac, side, Some(ucid), cmd)?;
    if let Some(mark) = mark {
        ctx.db.ephemeral.msgs().delete_mark(mark);
    }
    init_action_menu_for_slot(ctx, lua, &slot, &ucid)
}

/// The arguments of an action aimed at map position `pos`, or None if the
/// action isn't a position action. Shared with the load test (loadtest.rs),
/// so simulated players buy actions exactly as the F10 menu does.
pub(crate) fn pos_action_args(kind: &ActionKind, pos: Vector2) -> Option<ActionArgs> {
    Some(match kind {
        ActionKind::Attackers(cfg) => {
            ActionArgs::Attackers(WithPos { cfg: cfg.clone(), pos })
        }
        ActionKind::Sead(cfg) => ActionArgs::Sead(WithPos { cfg: cfg.clone(), pos }),
        ActionKind::Awacs(cfg) => ActionArgs::Awacs(WithPos { cfg: cfg.clone(), pos }),
        ActionKind::CruiseMissileSpawn(cfg) => {
            ActionArgs::CruiseMissileSpawn(WithPos { cfg: cfg.clone(), pos })
        }
        ActionKind::FatCow(cfg) => ActionArgs::FatCow(WithPos { cfg: cfg.clone(), pos }),
        ActionKind::Deployable(cfg) => {
            ActionArgs::Deployable(WithPos { cfg: cfg.clone(), pos })
        }
        ActionKind::Drone(cfg) => ActionArgs::Drone(WithPos { cfg: cfg.clone(), pos }),
        ActionKind::Fighters(cfg) => {
            ActionArgs::Fighters(WithPos { cfg: cfg.clone(), pos })
        }
        ActionKind::Tanker(cfg) => ActionArgs::Tanker(WithPos { cfg: cfg.clone(), pos }),
        ActionKind::Paratrooper(cfg) => {
            ActionArgs::Paratrooper(WithPos { cfg: cfg.clone(), pos })
        }
        ActionKind::Nuke(cfg) => ActionArgs::Nuke(WithPos { cfg: cfg.clone(), pos }),
        ActionKind::Artillery(cfg) => {
            ActionArgs::Artillery(WithPos { cfg: cfg.clone(), pos })
        }
        ActionKind::Recon(cfg) => ActionArgs::Recon(WithPos { cfg: cfg.clone(), pos }),
        ActionKind::Strike(cfg) => ActionArgs::Strike(WithPos { cfg: cfg.clone(), pos }),
        ActionKind::Bomber(_)
        | ActionKind::AddTask(_)
        | ActionKind::RemoveTask(_)
        | ActionKind::LogisticsTransfer(_)
        | ActionKind::LogisticsRepair(_)
        | ActionKind::Move(_)
        | ActionKind::Rtb
        | ActionKind::TankerWaypoint
        | ActionKind::CruiseMissileWaypoint
        | ActionKind::AwacsWaypoint
        | ActionKind::FighersWaypoint
        | ActionKind::DroneWaypoint
        | ActionKind::AttackersWaypoint
        | ActionKind::SeadWaypoint
        | ActionKind::CarrierWaypoint
        | ActionKind::CarrierRepair
        | ActionKind::CarrierRespawn
        | ActionKind::Reinforce(_)
        | ActionKind::NavalCruiseMissileStrike(_) => return None,
    })
}

fn do_pos_action(
    ctx: &mut Context,
    perf: &mut PerfInner,
    lua: MizLua,
    side: Side,
    slot: SlotId,
    ucid: Ucid,
    name: String,
    pos: LuaVec3,
    mark: MarkId,
    action: Action,
) -> Result<()> {
    let pos = Vector2::new(pos.0.x, pos.0.z);
    let Some(args) = pos_action_args(&action.kind, pos) else {
        bail!("invalid action type for this menu item")
    };
    let cmd = ActionCmd { name, action, args };
    run_action(ctx, perf, lua, side, slot, ucid, Some(mark), cmd)
}

fn side_slot_action(
    ctx: &mut Context,
    ucid: &Ucid,
    name: &str,
) -> Result<(Side, SlotId, Action)> {
    let player = ctx.db.player(ucid).ok_or_else(|| anyhow!("no such player"))?;
    let side = player.side;
    let slot = player
        .current_slot
        .as_ref()
        .map(|(slot, _)| *slot)
        .ok_or_else(|| anyhow!("missing slot"))?;
    let action = ctx
        .db
        .ephemeral
        .cfg
        .actions
        .get(&side)
        .ok_or_else(|| anyhow!("missions actions for {side}"))?
        .get(name)
        .ok_or_else(|| anyhow!("missing action {}", name))?
        .clone();
    Ok((side, slot, action))
}

fn run_pos_action(
    lua: MizLua,
    arg: ArgQuad<Ucid, String, LuaVec3, MarkId>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mut perf_guard = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf_guard.inner);
    let (side, slot, action) = side_slot_action(ctx, &arg.fst, &arg.snd)?;
    match do_pos_action(
        ctx,
        perf,
        lua,
        side,
        slot,
        arg.fst,
        arg.snd.clone(),
        arg.trd,
        arg.fth,
        action,
    ) {
        Ok(()) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("action {} started", arg.snd),
        ),
        Err(e) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("could not start {}, {e:?}", arg.snd),
        ),
    }
    Ok(())
}

fn do_pos_group_action(
    ctx: &mut Context,
    perf: &mut PerfInner,
    lua: MizLua,
    side: Side,
    slot: SlotId,
    ucid: Ucid,
    name: String,
    pos: LuaVec3,
    group: DbGid,
    mark: MarkId,
    action: Action,
) -> Result<()> {
    let pos = Vector2::new(pos.0.x, pos.0.z);
    let args = match &action.kind {
        ActionKind::TankerWaypoint => {
            ActionArgs::TankerWaypoint(WithPosAndGroup { cfg: (), pos, group })
        }
        ActionKind::AwacsWaypoint => {
            ActionArgs::AwacsWaypoint(WithPosAndGroup { cfg: (), pos, group })
        }
        ActionKind::CruiseMissileWaypoint => {
            ActionArgs::CruiseMissileWaypoint(WithPosAndGroup { cfg: (), pos, group })
        }
        ActionKind::FighersWaypoint => {
            ActionArgs::FightersWaypoint(WithPosAndGroup { cfg: (), pos, group })
        }
        ActionKind::DroneWaypoint => {
            ActionArgs::DroneWaypoint(WithPosAndGroup { cfg: (), pos, group })
        }
        ActionKind::AttackersWaypoint => {
            ActionArgs::AttackersWaypoint(WithPosAndGroup { cfg: (), pos, group })
        }
        ActionKind::SeadWaypoint => {
            ActionArgs::SeadWaypoint(WithPosAndGroup { cfg: (), pos, group })
        }
        ActionKind::Move(cfg) => {
            ActionArgs::Move(WithPosAndGroup { cfg: cfg.clone(), pos, group })
        }
        ActionKind::Rtb => ActionArgs::Rtb(WithPosAndGroup { cfg: (), pos, group }),
        ActionKind::CarrierWaypoint => {
            ActionArgs::CarrierWaypoint(WithPosAndGroup { cfg: (), pos, group })
        }
        ActionKind::Attackers(_)
        | ActionKind::AddTask(_)
        | ActionKind::RemoveTask(_)
        | ActionKind::Sead(_)
        | ActionKind::Awacs(_)
        | ActionKind::Deployable(_)
        | ActionKind::FatCow(_)
        | ActionKind::CruiseMissileSpawn(_)
        | ActionKind::Drone(_)
        | ActionKind::Fighters(_)
        | ActionKind::Tanker(_)
        | ActionKind::Paratrooper(_)
        | ActionKind::Nuke(_)
        | ActionKind::Bomber(_)
        | ActionKind::LogisticsTransfer(_)
        | ActionKind::LogisticsRepair(_)
        | ActionKind::CarrierRepair
        | ActionKind::CarrierRespawn
        | ActionKind::Artillery(_)
        | ActionKind::Recon(_)
        | ActionKind::Reinforce(_)
        | ActionKind::Strike(_)
        | ActionKind::NavalCruiseMissileStrike(_) => {
            bail!("invalid action type for this menu item")
        }
    };
    let cmd = ActionCmd { name, action, args };
    run_action(ctx, perf, lua, side, slot, ucid, Some(mark), cmd)
}

fn run_pos_group_action(
    lua: MizLua,
    arg: ArgPent<Ucid, String, LuaVec3, DbGid, MarkId>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mut perf_guard = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf_guard.inner);
    let (side, slot, action) = side_slot_action(ctx, &arg.fst, &arg.snd)?;
    match do_pos_group_action(
        ctx,
        perf,
        lua,
        side,
        slot,
        arg.fst,
        arg.snd.clone(),
        arg.trd,
        arg.fth,
        arg.pnt,
        action,
    ) {
        Ok(()) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("action {} started for {}", arg.snd, arg.fth),
        ),
        Err(e) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("could not start {} for {}, {e:?}", arg.snd, arg.fth),
        ),
    }
    Ok(())
}

fn do_objective_action(
    ctx: &mut Context,
    perf: &mut PerfInner,
    lua: MizLua,
    side: Side,
    slot: SlotId,
    ucid: Ucid,
    name: String,
    oid: ObjectiveId,
    action: Action,
) -> Result<()> {
    let args = match &action.kind {
        ActionKind::LogisticsRepair(cfg) => {
            ActionArgs::LogisticsRepair(WithObj { cfg: cfg.clone(), oid })
        }
        ActionKind::Reinforce(cfg) => {
            ActionArgs::Reinforce(WithObj { cfg: cfg.clone(), oid })
        }
        ActionKind::TankerWaypoint
        | ActionKind::AddTask(_)
        | ActionKind::RemoveTask(_)
        | ActionKind::AwacsWaypoint
        | ActionKind::CruiseMissileWaypoint
        | ActionKind::FighersWaypoint
        | ActionKind::DroneWaypoint
        | ActionKind::AttackersWaypoint
        | ActionKind::Attackers(_)
        | ActionKind::Sead(_)
        | ActionKind::Awacs(_)
        | ActionKind::CruiseMissileSpawn(_)
        | ActionKind::Deployable(_)
        | ActionKind::FatCow(_)
        | ActionKind::Drone(_)
        | ActionKind::Fighters(_)
        | ActionKind::Tanker(_)
        | ActionKind::Paratrooper(_)
        | ActionKind::Nuke(_)
        | ActionKind::Bomber(_)
        | ActionKind::LogisticsTransfer(_)
        | ActionKind::Rtb
        | ActionKind::Move(_)
        | ActionKind::SeadWaypoint
        | ActionKind::CarrierWaypoint
        | ActionKind::CarrierRepair
        | ActionKind::CarrierRespawn
        | ActionKind::Artillery(_)
        | ActionKind::Recon(_)
        | ActionKind::Strike(_)
        | ActionKind::NavalCruiseMissileStrike(_) => {
            bail!("invalid action type for this menu item")
        }
    };
    let cmd = ActionCmd { name, action, args };
    run_action(ctx, perf, lua, side, slot, ucid, None, cmd)
}

fn run_objective_action(
    lua: MizLua,
    arg: ArgTriple<Ucid, String, ObjectiveId>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mut perf_guard = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf_guard.inner);
    let (side, slot, action) = side_slot_action(ctx, &arg.fst, &arg.snd)?;
    match do_objective_action(
        ctx,
        perf,
        lua,
        side,
        slot,
        arg.fst,
        arg.snd.clone(),
        arg.trd,
        action,
    ) {
        Ok(()) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("action {} started", arg.snd),
        ),
        Err(e) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("could not start {}, {e:?}", arg.snd),
        ),
    }
    Ok(())
}

fn do_enemy_objective_action(
    ctx: &mut Context,
    perf: &mut PerfInner,
    lua: MizLua,
    side: Side,
    slot: SlotId,
    ucid: Ucid,
    name: String,
    oid: ObjectiveId,
    action: Action,
) -> Result<()> {
    let args = match &action.kind {
        ActionKind::NavalCruiseMissileStrike(cfg) => {
            ActionArgs::NavalCruiseMissileStrike(WithObj { cfg: cfg.clone(), oid })
        }
        ActionKind::Strike(cfg) if cfg.mission.targets_objective() => {
            let pos = ctx.db.objective(&oid)?.pos();
            ActionArgs::Strike(WithPos { cfg: cfg.clone(), pos })
        }
        _ => bail!("invalid action type for enemy objective menu item"),
    };
    let cmd = ActionCmd { name, action, args };
    run_action(ctx, perf, lua, side, slot, ucid, None, cmd)
}

fn run_enemy_objective_action(
    lua: MizLua,
    arg: ArgTriple<Ucid, String, ObjectiveId>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mut perf_guard = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf_guard.inner);
    let (side, slot, action) = side_slot_action(ctx, &arg.fst, &arg.snd)?;
    match do_enemy_objective_action(
        ctx,
        perf,
        lua,
        side,
        slot,
        arg.fst,
        arg.snd.clone(),
        arg.trd,
        action,
    ) {
        Ok(()) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("action {} started", arg.snd),
        ),
        Err(e) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("could not start {}, {e:?}", arg.snd),
        ),
    }
    Ok(())
}

fn do_add_task(
    ctx: &mut Context,
    perf: &mut PerfInner,
    lua: MizLua,
    side: Side,
    slot: SlotId,
    ucid: Ucid,
    name: String,
    kind: String,
    pos: LuaVec3,
    mark: MarkId,
    action: Action,
) -> Result<()> {
    let args = match &action.kind {
        ActionKind::AddTask(cfg) => ActionArgs::AddTask(AddTaskArgs {
            cfg: cfg.clone(),
            kind,
            at: TaskAt::Pos(Vector2::new(pos.0.x, pos.0.z)),
        }),
        _ => bail!("invalid action type for this menu item"),
    };
    let cmd = ActionCmd { name, action, args };
    run_action(ctx, perf, lua, side, slot, ucid, Some(mark), cmd)
}

/// Post an objective task (CAPTURE / SUPPLY). There is no map mark to
/// consume -- the objective is the target.
fn do_add_objective_task(
    ctx: &mut Context,
    perf: &mut PerfInner,
    lua: MizLua,
    side: Side,
    slot: SlotId,
    ucid: Ucid,
    name: String,
    kind: String,
    oid: ObjectiveId,
    action: Action,
) -> Result<()> {
    let args = match &action.kind {
        ActionKind::AddTask(cfg) => ActionArgs::AddTask(AddTaskArgs {
            cfg: cfg.clone(),
            kind,
            at: TaskAt::Obj(oid),
        }),
        _ => bail!("invalid action type for this menu item"),
    };
    let cmd = ActionCmd { name, action, args };
    run_action(ctx, perf, lua, side, slot, ucid, None, cmd)
}

fn run_add_objective_task(
    lua: MizLua,
    arg: ArgQuad<Ucid, String, String, ObjectiveId>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mut perf_guard = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf_guard.inner);
    let (side, slot, action) = side_slot_action(ctx, &arg.fst, &arg.snd)?;
    match do_add_objective_task(
        ctx,
        perf,
        lua,
        side,
        slot,
        arg.fst,
        arg.snd.clone(),
        arg.trd.clone(),
        arg.fth,
        action,
    ) {
        Ok(()) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("{} task posted", arg.trd),
        ),
        Err(e) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("could not post {} task, {e:?}", arg.trd),
        ),
    }
    Ok(())
}

fn run_add_task(
    lua: MizLua,
    arg: ArgPent<Ucid, String, LuaVec3, MarkId, String>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mut perf_guard = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf_guard.inner);
    let (side, slot, action) = side_slot_action(ctx, &arg.fst, &arg.snd)?;
    match do_add_task(
        ctx,
        perf,
        lua,
        side,
        slot,
        arg.fst,
        arg.snd.clone(),
        arg.pnt.clone(),
        arg.trd,
        arg.fth,
        action,
    ) {
        Ok(()) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("{} task posted", arg.pnt),
        ),
        Err(e) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("could not post {} task, {e:?}", arg.pnt),
        ),
    }
    Ok(())
}

fn do_remove_task(
    ctx: &mut Context,
    perf: &mut PerfInner,
    lua: MizLua,
    side: Side,
    slot: SlotId,
    ucid: Ucid,
    name: String,
    task: TaskId,
    action: Action,
) -> Result<()> {
    let args = match &action.kind {
        ActionKind::RemoveTask(cfg) => {
            ActionArgs::RemoveTask(WithTask { cfg: cfg.clone(), task })
        }
        _ => bail!("invalid action type for this menu item"),
    };
    let cmd = ActionCmd { name, action, args };
    run_action(ctx, perf, lua, side, slot, ucid, None, cmd)
}

fn run_remove_task(lua: MizLua, arg: ArgTriple<Ucid, String, TaskId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mut perf_guard = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf_guard.inner);
    let (side, slot, action) = side_slot_action(ctx, &arg.fst, &arg.snd)?;
    match do_remove_task(
        ctx,
        perf,
        lua,
        side,
        slot,
        arg.fst,
        arg.snd.clone(),
        arg.trd,
        action,
    ) {
        Ok(()) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("task {} removed", arg.trd),
        ),
        Err(e) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("could not remove task {}, {e:?}", arg.trd),
        ),
    }
    Ok(())
}

fn run_global_artillery(
    lua: MizLua,
    arg: ArgQuad<Ucid, SlotId, LuaVec3, MarkId>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mut perf_guard = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf_guard.inner);
    let cfg = match ctx.db.ephemeral.cfg.artillery.clone() {
        Some(c) => c,
        None => return Ok(()),
    };
    let player = match ctx.db.player(&arg.fst) {
        Some(p) => p,
        None => return Ok(()),
    };
    let side = player.side;
    let pos = Vector2::new(arg.trd.0.x, arg.trd.0.z);
    let spctx = SpawnCtx::new(lua)?;
    let action = Action {
        cost: 0,
        penalty: None,
        limit: None,
        cooldown_secs: None,
        geo_limit: ActionGeoLimit::Unlimited,
        kind: ActionKind::Artillery(cfg.clone()),
    };
    let args = ActionArgs::Artillery(WithPos { cfg, pos });
    let cmd = ActionCmd { name: "request-fires".into(), action, args };
    match ctx.db.start_action(
        lua,
        perf,
        &spctx,
        &ctx.idx,
        &ctx.jtac,
        side,
        Some(arg.fst),
        cmd,
    ) {
        Ok(_) => {
            ctx.db.ephemeral.msgs().delete_mark(arg.fth);
            ctx.db.ephemeral.panel_to_player(
                &ctx.db.persisted,
                10,
                &arg.fst,
                compact_str::format_compact!("fire mission requested"),
            )
        }
        Err(e) => ctx.db.ephemeral.panel_to_player(
            &ctx.db.persisted,
            10,
            &arg.fst,
            format_compact!("request fires failed: {e:?}"),
        ),
    }
    Ok(())
}

fn side_has_artillery(ctx: &Context, side: Side) -> bool {
    ctx.db
        .persisted
        .groups_by_side
        .get(&side)
        .map(|gids| {
            gids.into_iter().any(|gid| {
                ctx.db
                    .persisted
                    .groups
                    .get(gid)
                    .map(|g| {
                        g.units.into_iter().any(|uid| {
                            ctx.db
                                .persisted
                                .units
                                .get(uid)
                                .map(|u| {
                                    !u.dead
                                        && (u.tags.0.contains(UnitTag::Artillery)
                                            || u.tags.0.contains(UnitTag::Launcher))
                                })
                                .unwrap_or(false)
                        })
                    })
                    .unwrap_or(false)
            })
        })
        .unwrap_or(false)
}

/// The Actions menu's title for its "Refresh" entry.
pub(crate) const REFRESH_ACTIONS: &str = "Refresh this menu";

/// "Refresh this menu": build the Actions menu again where it is. It is
/// built once, when it is opened, so its mark list, the bearings and ranges
/// on it, and the JTACs and guns it offers went stale until the player
/// dropped a new mark.
fn refresh_action_menu(lua: MizLua, arg: ArgTriple<Ucid, GroupId, SlotId>) -> Result<()> {
    let mc = MissionCommands::singleton(lua)?;
    mc.remove_submenu_for_group(arg.snd, GroupSubMenu::from(vec!["Actions".into()]))?;
    add_action_menu(lua, arg)
}

fn add_action_menu(lua: MizLua, arg: ArgTriple<Ucid, GroupId, SlotId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mc = MissionCommands::singleton(lua)?;
    let world = World::singleton(lua)?;
    mc.remove_command_for_group(arg.snd, vec!["Actions>>".into()].into())?;
    let root = mc.add_submenu_for_group(arg.snd, "Actions".into(), None)?;
    let player = ctx.db.player(&arg.fst).ok_or_else(|| anyhow!("unknown player"))?;
    let actions = ctx
        .db
        .ephemeral
        .cfg
        .actions
        .get(&player.side)
        .ok_or_else(|| anyhow!("no actions for {}", player.side))?;
    struct Mk {
        id: MarkId,
        pos: Vector3,
        /// The mark's text, or "Mark N" for a blank one.
        name: String,
        /// `name` plus bearing/range from the player, for menu entries.
        label: String,
    }
    // Collect this player's own F10 map marks. Named marks (<=24 chars) are keyed
    // by text; a text that appears more than once is dropped as ambiguous. Blank
    // marks (the common case -- players usually don't type anything) are each
    // given a synthetic "Mark N" label so they stay usable instead of colliding
    // on the empty string and vanishing.
    let mut named: FxHashMap<String, (MarkId, Vector3, usize)> = FxHashMap::default();
    let mut blank: Vec<(MarkId, Vector3)> = Vec::new();
    // Where the player is now -- the marks' initiator is their own unit.
    let mut me: Option<Vector3> = None;
    for mk in world.get_mark_panels()? {
        let mk = mk?;
        let Some(unit) = mk.initiator.as_ref() else { continue };
        let id = unit.object_id()?;
        let Some(ucid) = ctx.db.player_in_unit(false, &id) else { continue };
        if ucid != arg.fst {
            continue;
        }
        if me.is_none() {
            me = unit.get_point().ok().map(|p| p.0);
        }
        let text = mk.text.trim();
        if text.is_empty() {
            blank.push((mk.id, mk.pos.0));
        } else if text.len() <= 24 {
            let e =
                named.entry(String::from(text)).or_insert_with(|| (mk.id, mk.pos.0, 0));
            e.2 += 1;
        }
    }
    // Blank marks used to be numbered and then listed in hash order, so
    // "Mark 1" was whichever dot the hash put first and the numbers shuffled
    // between menu opens. Order everything nearest first (named marks break
    // ties alphabetically, blanks keep the order DCS reports them in), number
    // the blanks in that order, and put bearing/range from the player in every
    // entry so one dot can be told from another without the F10 map.
    let dist = |pos: &Vector3| {
        me.map(|me| ((pos.x - me.x).powi(2) + (pos.z - me.z).powi(2)).sqrt())
            .unwrap_or(0.)
    };
    let mut ordered: Vec<(Option<String>, MarkId, Vector3)> = named
        .into_iter()
        .filter(|(_, (_, _, n))| *n == 1)
        .map(|(text, (id, pos, _))| (Some(text), id, pos))
        .collect();
    ordered.sort_by(|a, b| a.0.cmp(&b.0));
    ordered.extend(blank.into_iter().map(|(id, pos)| (None, id, pos)));
    ordered.sort_by(|a, b| dist(&a.2).total_cmp(&dist(&b.2)));
    let mut n_blank = 0;
    let marks: Vec<Mk> = ordered
        .into_iter()
        .map(|(text, id, pos)| {
            let name = text.unwrap_or_else(|| {
                n_blank += 1;
                String::from(format_compact!("Mark {n_blank}"))
            });
            let label = match me {
                None => name.clone(),
                Some(me) => {
                    // DCS map x is north, z is east. True bearing, "045/12km".
                    let brg =
                        (pos.z - me.z).atan2(pos.x - me.x).to_degrees().rem_euclid(360.);
                    String::from(format_compact!(
                        "{name} {:03}/{:.0}km",
                        (brg.round() as u32) % 360,
                        dist(&pos) / 1000.
                    ))
                }
            };
            Mk { id, pos, name, label }
        })
        .collect();
    // Mark lists page like every other list in this menu -- a player who has
    // dropped a dozen marks would otherwise get a menu level DCS silently
    // truncates.
    let add_pos = |root: GroupSubMenu, name: String| -> Result<()> {
        let mut p = Pager::new(arg.snd, root);
        for mk in &marks {
            p.command(
                &mc,
                mk.label.clone(),
                run_pos_action,
                ArgQuad {
                    fst: arg.fst,
                    snd: name.clone(),
                    trd: LuaVec3(mk.pos),
                    fth: mk.id,
                },
            )?;
        }
        Ok(())
    };
    // `price` is Some only for the Move action, whose real cost is per
    // kilometre travelled, not the flat number in the menu title. It carries
    // (troop step, deployable step, cost per step) so each destination can be
    // priced against the group that would make the trip.
    //
    // `waypoint` is the action kind for the aircraft/carrier waypoint and RTB
    // entries (None for Move). Each lists only the groups that order can
    // actually be given to -- every action group and every carrier used to
    // be listed under every entry, and picking a mismatched one just failed.
    let add_pos_group = |root: GroupSubMenu,
                         name: String,
                         waypoint: Option<&ActionKind>,
                         price: Option<(u32, u32, u32)>|
     -> Result<()> {
        let action = waypoint.is_some();
        let carrier = matches!(waypoint, Some(ActionKind::CarrierWaypoint));
        // Collect our own carrier group IDs for CarrierWaypoint by checking
        // objectives_by_group to see which groups belong to carrier objectives
        let mut carrier_group_ids: Vec<DbGid> = Vec::new();
        if carrier {
            info!(
                "[ACTION_MENU] Collecting carrier groups for action '{}'. Total carrier objectives: {}",
                name,
                ctx.db.persisted.carrier_groups.len()
            );
            for (gid, oid) in ctx.db.persisted.objectives_by_group.into_iter() {
                if ctx.db.persisted.carrier_groups.contains(oid)
                    && ctx
                        .db
                        .objective(oid)
                        .map(|o| o.owner == player.side)
                        .unwrap_or(false)
                {
                    carrier_group_ids.push(*gid);
                    info!(
                        "[ACTION_MENU] Added carrier group {:?} from objective {:?} for action '{}'",
                        gid, oid, name
                    );
                }
            }
            info!(
                "[ACTION_MENU] Found {} carrier groups total for action '{}'",
                carrier_group_ids.len(),
                name
            );
        }

        let iter: Box<dyn Iterator<Item = &DbGid>> = if carrier {
            Box::new(carrier_group_ids.iter())
        } else if action {
            Box::new(ctx.db.persisted.actions.into_iter())
        } else {
            Box::new(
                ctx.db.persisted.deployed.into_iter().chain(&ctx.db.persisted.troops),
            )
        };
        // Every friendly deployed group and troop is listed here, not just the
        // caller's, so on a busy server a player had to page through five or
        // six screens to reach a squad they had just dropped (reported in-game
        // by blueshack112). Collect first, put the caller's own groups at the
        // front, and emit after -- someone else's group is still reachable,
        // just behind yours.
        let mut entries = Vec::new();
        for gid in iter {
            let group = ctx.db.group(gid)?;
            if group.side != player.side {
                continue;
            }
            let mine = match &group.origin {
                DeployKind::Deployed { player: owner, .. }
                | DeployKind::Troop { player: owner, .. } => *owner == arg.fst,
                _ => false,
            };
            let key = match &group.origin {
                DeployKind::Action { name, spec, .. } => match waypoint {
                    Some(wp) if waypoint_accepts(wp, &spec.kind) => Some(name.clone()),
                    _ => None,
                },
                DeployKind::Deployed { spec, .. } => {
                    if !action {
                        Some(spec.path.last().unwrap().clone())
                    } else {
                        None
                    }
                }
                DeployKind::Troop { spec, .. } => {
                    if !action {
                        Some(format_compact!("{} Troop", spec.name).into())
                    } else {
                        None
                    }
                }
                DeployKind::Objective { .. } | DeployKind::ObjectiveDeprecated
                    if action =>
                {
                    // Check if this is a carrier group for CarrierWaypoint action
                    if let Some(origin_id) = ctx.db.persisted.objectives_by_group.get(gid)
                    {
                        if let Ok(obj) = ctx.db.objective(origin_id) {
                            // Check if this objective is a carrier group
                            if ctx.db.persisted.carrier_groups.contains(origin_id) {
                                Some(format_compact!("{} Carrier", obj.name).into())
                            } else {
                                None
                            }
                        } else {
                            None
                        }
                    } else {
                        None
                    }
                }
                DeployKind::Crate { .. }
                | DeployKind::Objective { .. }
                | DeployKind::ObjectiveDeprecated
                | DeployKind::DownedPilot { .. }
                | DeployKind::Dismount { .. } => None,
            };
            // Only a group that actually gets an entry claims a slot --
            // counting the skipped ones used to open a "Next>>" page early.
            if let Some(key) = key {
                let is_troop = matches!(group.origin, DeployKind::Troop { .. });
                entries.push((*gid, key, mine, is_troop));
            }
        }
        // Stable, so within "mine" and "everyone else" the original order is
        // untouched. Yours are marked so the list stays readable once both are
        // on the same page.
        entries.sort_by_key(|(_, _, mine, _)| !*mine);
        let mut p = Pager::new(arg.snd, root);
        for (gid, key, mine, is_troop) in entries {
            let label = if mine {
                format_compact!("* {gid}({key})")
            } else {
                format_compact!("{gid}({key})")
            };
            let groot = p.submenu(&mc, label.into())?;
            let mut gp = Pager::new(arg.snd, groot);
            // A move is charged per step of distance, so the same menu entry can
            // cost ten points or three thousand depending on which mark it is.
            // Marks are unlabelled dots in this list ("Mark 1", "Mark 2", ...),
            // so without the range and the price next to them a player has no way
            // to tell the near one from the one on the far side of the map --
            // reported in game after a squad relocation quietly cost 3300 points.
            let quote = price.and_then(|(troop_step, dep_step, unit_cost)| {
                let step = if is_troop { troop_step } else { dep_step };
                let from = ctx.db.group_center(&gid).ok()?;
                Some((from, step.max(1), unit_cost))
            });
            for mk in &marks {
                let text = match quote {
                    None => mk.label.clone(),
                    Some((from, step, unit_cost)) => {
                        let to = Vector2::new(mk.pos.x, mk.pos.z);
                        let dist = (to - from).norm();
                        // Same arithmetic the charge itself uses, so the number
                        // on the menu is the number that leaves your account.
                        let cost = move_cost(dist, step, unit_cost);
                        String::from(format_compact!(
                            "{} {:.0}km ({cost} pts)",
                            mk.name,
                            dist / 1000.
                        ))
                    }
                };
                gp.command(
                    &mc,
                    text,
                    run_pos_group_action,
                    ArgPent {
                        fst: arg.fst,
                        snd: name.clone(),
                        trd: LuaVec3(mk.pos),
                        fth: gid,
                        pnt: mk.id,
                    },
                )?;
            }
        }
        Ok(())
    };
    let add_objective = |root: GroupSubMenu, name: String| -> Result<()> {
        let mut p = Pager::new(arg.snd, root);
        for (oid, obj) in ctx.db.objectives() {
            if obj.owner == player.side {
                p.command(
                    &mc,
                    obj.name.clone(),
                    run_objective_action,
                    ArgTriple { fst: arg.fst, snd: name.clone(), trd: *oid },
                )?;
            }
        }
        Ok(())
    };
    // Reinforce: the friendly objectives that have lost garrison groups a
    // convoy could rebuild, with how many. `Actions>>` rebuilds this menu
    // every time it is opened, so the counts are current.
    let add_reinforce_objective = |root: GroupSubMenu, name: String| -> Result<()> {
        let mut p = Pager::new(arg.snd, root);
        for (oid, obj) in ctx.db.objectives() {
            if obj.owner != player.side {
                continue;
            }
            let down = ctx.db.reinforce_candidates(oid).map_or(0, |c| c.len());
            if down > 0 {
                p.command(
                    &mc,
                    String::from(format_compact!("{} ({down} down)", obj.name)),
                    run_objective_action,
                    ArgTriple { fst: arg.fst, snd: name.clone(), trd: *oid },
                )?;
            }
        }
        Ok(())
    };
    let add_enemy_objective = |root: GroupSubMenu, name: String| -> Result<()> {
        let mut p = Pager::new(arg.snd, root);
        for (oid, obj) in ctx.db.objectives() {
            if obj.owner != player.side
                && obj.owner != Side::Neutral
                && crate::db::markup::objective_visible_to(obj, player.side)
            {
                p.command(
                    &mc,
                    obj.name.clone(),
                    run_enemy_objective_action,
                    ArgTriple { fst: arg.fst, snd: name.clone(), trd: *oid },
                )?;
            }
        }
        Ok(())
    };
    // The tasking board. "Add Task" fans out to the configured task types
    // (CAP / CAS / LOGISTICS / CAPTURE / SUPPLY / ...). A Position task then
    // lists this player's own map marks; an objective task lists the
    // objectives it can sensibly be posted against -- enemy held ones to
    // capture, friendly ones to resupply. Both lists page at 8 entries,
    // since DCS only shows about ten items per menu level.
    let add_task_types = |root: GroupSubMenu,
                          name: String,
                          cfg: &TaskCfg|
     -> Result<()> {
        let mut p = Pager::new(arg.snd, root);
        for typ in &cfg.types {
            match typ.target {
                TaskTarget::Position => {
                    let tr = p.submenu(&mc, typ.name.clone())?;
                    let mut tp = Pager::new(arg.snd, tr);
                    for mk in &marks {
                        tp.command(
                            &mc,
                            mk.label.clone(),
                            run_add_task,
                            ArgPent {
                                fst: arg.fst,
                                snd: name.clone(),
                                trd: LuaVec3(mk.pos),
                                fth: mk.id,
                                pnt: typ.name.clone(),
                            },
                        )?;
                    }
                }
                TaskTarget::CaptureObjective | TaskTarget::SupplyObjective { .. } => {
                    let capture = matches!(typ.target, TaskTarget::CaptureObjective);
                    let mut objs: Vec<(ObjectiveId, CompactString)> = ctx
                        .db
                        .objectives()
                        .filter(|(_, obj)| {
                            if capture {
                                obj.owner != player.side
                                    && obj.owner != Side::Neutral
                                    && crate::db::markup::objective_visible_to(
                                        obj,
                                        player.side,
                                    )
                            } else {
                                obj.owner == player.side
                            }
                        })
                        .map(|(oid, obj)| (*oid, CompactString::from(obj.name.as_str())))
                        .collect();
                    objs.sort_by(|a, b| a.1.cmp(&b.1));
                    // Reuse the objectives menu's chunked base tree so a
                    // 40 base map doesn't overflow one menu level.
                    let page = p.page(&mc)?;
                    objectives::add_base_list(
                        &mc,
                        arg.snd,
                        &page,
                        typ.name.as_str(),
                        objs,
                        run_add_objective_task,
                        |oid| ArgQuad {
                            fst: arg.fst,
                            snd: name.clone(),
                            trd: typ.name.clone(),
                            fth: oid,
                        },
                    )?;
                }
            }
        }
        Ok(())
    };
    // "Remove Task" lists the tasks currently on this player's coalition
    // board -- there is nothing to pick on the map, the task already has a
    // position. Objective tasks normally take themselves off the board when
    // the coalition finishes the job, so this is for cancelling.
    let add_open_tasks = |root: GroupSubMenu, name: String| -> Result<()> {
        let mut p = Pager::new(arg.snd, root);
        let tasks: Vec<(TaskId, String)> = ctx
            .db
            .tasks(player.side)
            .map(|t| (t.id, String::from(t.label().as_str())))
            .collect();
        for (id, label) in tasks {
            p.command(
                &mc,
                label,
                run_remove_task,
                ArgTriple { fst: arg.fst, snd: name.clone(), trd: id },
            )?;
        }
        Ok(())
    };
    // Bomber missions target whatever a JTAC is tracking, so the menu item
    // expands into a list of friendly JTACs to direct the strike.
    let add_bomber_jtacs = |root: GroupSubMenu, name: String| -> Result<()> {
        let mut p = Pager::new(arg.snd, root);
        for jtac in ctx.jtac.jtacs() {
            if jtac.side() != player.side {
                continue;
            }
            let label = match jtac.callsign() {
                Some(cs) => format_compact!("{cs}"),
                None => format_compact!("{}", jtac.gid()),
            };
            let jt_root = p.submenu(&mc, label.into())?;
            mc.add_command_for_group(
                arg.snd,
                "Yes, do it!".into(),
                Some(jt_root.clone()),
                call_bomber,
                ArgTriple { fst: jtac.gid(), snd: arg.fst, trd: name.clone() },
            )?;
        }
        Ok(())
    };
    let mut p = Pager::new(arg.snd, root);
    p.command(
        &mc,
        REFRESH_ACTIONS.into(),
        refresh_action_menu,
        ArgTriple { fst: arg.fst, snd: arg.snd, trd: arg.trd },
    )?;
    for (name, action) in actions {
        let title = if action.cost > 0 {
            String::from(format_compact!("{name}({} pts)", action.cost))
        } else {
            name.clone()
        };
        match &action.kind {
            // Adds no entry, so it must not consume one -- counting it here
            // used to push a "Next>>" page open several slots early.
            ActionKind::LogisticsTransfer(_) => continue,
            ActionKind::Bomber(_) => {
                let root = p.submenu(&mc, title)?;
                add_bomber_jtacs(root.clone(), name.clone())?
            }
            ActionKind::AttackersWaypoint
            | ActionKind::SeadWaypoint
            | ActionKind::AwacsWaypoint
            | ActionKind::Rtb
            | ActionKind::CruiseMissileWaypoint
            | ActionKind::FighersWaypoint
            | ActionKind::TankerWaypoint
            | ActionKind::DroneWaypoint
            | ActionKind::CarrierWaypoint => {
                let root = p.submenu(&mc, title)?;
                add_pos_group(root.clone(), name.clone(), Some(&action.kind), None)?
            }
            ActionKind::Move(cfg) => {
                // The flat "(N pts)" title lies for a move -- N buys one step of
                // distance, not the whole trip. Say so on the tin, and price each
                // destination individually inside.
                let title = if action.cost > 0 {
                    String::from(format_compact!("{name}({} pts/km)", action.cost))
                } else {
                    name.clone()
                };
                let root = p.submenu(&mc, title)?;
                add_pos_group(
                    root.clone(),
                    name.clone(),
                    None,
                    Some((cfg.troop, cfg.deployable, action.cost)),
                )?
            }
            ActionKind::Attackers(_)
            | ActionKind::Sead(_)
            | ActionKind::Awacs(_)
            | ActionKind::Deployable(_)
            | ActionKind::FatCow(_)
            | ActionKind::CruiseMissileSpawn(_)
            | ActionKind::Drone(_)
            | ActionKind::Fighters(_)
            | ActionKind::Tanker(_)
            | ActionKind::Paratrooper(_)
            | ActionKind::Nuke(_)
            | ActionKind::Artillery(_)
            | ActionKind::Recon(_) => {
                let root = p.submenu(&mc, title)?;
                add_pos(root.clone(), name.clone())?
            }
            ActionKind::CarrierRepair | ActionKind::CarrierRespawn => {
                let _root = p.submenu(&mc, title)?;
                // Carrier repair/respawn actions handled via objective-based menus
            }
            ActionKind::LogisticsRepair(_) => {
                let root = p.submenu(&mc, title)?;
                add_objective(root.clone(), name.clone())?
            }
            ActionKind::Reinforce(_) => {
                let root = p.submenu(&mc, title)?;
                add_reinforce_objective(root.clone(), name.clone())?
            }
            ActionKind::NavalCruiseMissileStrike(_) => {
                let root = p.submenu(&mc, title)?;
                add_enemy_objective(root.clone(), name.clone())?
            }
            ActionKind::Strike(cfg) => {
                let root = p.submenu(&mc, title)?;
                if cfg.mission.targets_objective() {
                    add_enemy_objective(root.clone(), name.clone())?
                } else {
                    add_pos(root.clone(), name.clone())?
                }
            }
            ActionKind::AddTask(cfg) => {
                let root = p.submenu(&mc, title)?;
                add_task_types(root.clone(), name.clone(), cfg)?
            }
            ActionKind::RemoveTask(_) => {
                let root = p.submenu(&mc, title)?;
                add_open_tasks(root.clone(), name.clone())?
            }
        }
    }
    // Global artillery system: auto-append "Request Fires" if cfg.artillery is set
    // and the player's side has alive artillery groups — no per-unit action config needed.
    if ctx.db.ephemeral.cfg.artillery.is_some() && side_has_artillery(ctx, player.side) {
        let arty_root = p.submenu(&mc, String::from("Request Fires"))?;
        let mut ap = Pager::new(arg.snd, arty_root);
        for mk in &marks {
            ap.command(
                &mc,
                mk.label.clone(),
                run_global_artillery,
                ArgQuad { fst: arg.fst, snd: arg.trd, trd: LuaVec3(mk.pos), fth: mk.id },
            )?;
        }
    }
    // AI helo missions are player-triggered dispatches like every other action,
    // so they live here rather than in the Objectives report menu.
    if ctx.db.ephemeral.cfg.helo_insertion.is_some() {
        let page = p.page(&mc)?;
        objectives::add_helo_mission_menu(&mc, ctx, lua, arg.snd, &page, player.side)?;
    }
    ctx.subscribed_action_menus.insert(arg.trd);
    Ok(())
}

pub(crate) fn init_action_menu_for_slot(
    ctx: &mut Context,
    lua: MizLua,
    slot: &SlotId,
    ucid: &Ucid,
) -> Result<()> {
    let mc = MissionCommands::singleton(lua)?;
    let si = ctx.db.ephemeral.get_slot_info(slot).context("getting slot info")?;
    ctx.subscribed_action_menus.remove(slot);
    mc.remove_command_for_group(
        si.miz_gid,
        GroupCommandItem::from(vec!["Actions>>".into()]),
    )?;
    mc.remove_submenu_for_group(si.miz_gid, GroupSubMenu::from(vec!["Actions".into()]))?;
    mc.add_command_for_group(
        si.miz_gid,
        "Actions>>".into(),
        None,
        add_action_menu,
        ArgTriple { fst: *ucid, snd: si.miz_gid, trd: *slot },
    )?;
    Ok(())
}
