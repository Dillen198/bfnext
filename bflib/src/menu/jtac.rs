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

use super::{ArgPent, ArgQuad, ArgTriple, ArgTuple, Pager};
use crate::{
    Context,
    db::{
        Db,
        actions::{ActionArgs, ActionCmd, WithJtac},
        group::DeployKind,
    },
    jtac::{JTAC_FOCUS_RADIUS_M, JtId, Jtac, Jtacs},
    msgq::MsgTyp,
    spawnctx::SpawnCtx,
};
use anyhow::{Context as ErrContext, Result, anyhow, bail};
use bfprotocols::{
    cfg::{ActionKind, UnitTag, Vehicle},
    db::{group::GroupId as DbGid, objective::ObjectiveId},
    perf::Perf,
    stats::EnId,
};
use compact_str::format_compact;
use dcso3::{
    MizLua, String, Vector2,
    coalition::Side,
    env::miz::GroupId,
    mission_commands::{GroupCommandItem, GroupSubMenu, MissionCommands},
    net::{SlotId, Ucid},
    object::DcsObject,
    world::World,
};
use enumflags2::{BitFlag, BitFlags};
use log::error;
use smallvec::{SmallVec, smallvec};
use std::sync::Arc;

/// The groups that should hear about a JTAC: whoever asked (`requester`),
/// plus every player on its side who pinned it or has its location expanded
/// in their JTAC menu. Every JTAC setting change, callout and error used to
/// be a panel to the whole coalition.
fn jtac_audience(
    ctx: &Context,
    jtid: &JtId,
    side: Side,
    oid: ObjectiveId,
    requester: Option<&Ucid>,
) -> SmallVec<[GroupId; 8]> {
    let mut groups: SmallVec<[GroupId; 8]> = smallvec![];
    let mut add = |slot: &SlotId| {
        if let Some(ifo) = ctx.db.ephemeral.get_slot_info(slot)
            && !groups.contains(&ifo.miz_gid)
        {
            groups.push(ifo.miz_gid)
        }
    };
    if let Some((slot, _)) = requester
        .and_then(|ucid| ctx.db.player(ucid))
        .and_then(|p| p.current_slot.as_ref())
    {
        add(slot)
    }
    for (slot, subd) in &ctx.subscribed_jtac_menus {
        if !(subd.pinned.contains(jtid) || subd.subscribed_objectives.contains(&oid)) {
            continue;
        }
        let on_side = ctx
            .db
            .ephemeral
            .player_in_slot(slot)
            .and_then(|ucid| ctx.db.player(ucid))
            .is_some_and(|p| p.side == side);
        if on_side {
            add(slot)
        }
    }
    groups
}

/// Whether `ucid` is sitting in an aircraft slot, i.e. has a group a panel
/// can be sent to.
fn has_group(ctx: &Context, ucid: &Ucid) -> bool {
    ctx.db.player(ucid).is_some_and(|p| {
        !p.jtac_or_spectators
            && p.current_slot
                .as_ref()
                .is_some_and(|(s, _)| ctx.db.ephemeral.get_slot_info(s).is_some())
    })
}

/// Tell one player something. A pilot gets a panel on their group. A
/// Combined Arms commander has no group, and `panel_to_player` silently
/// dropped every JTAC answer to them -- so a commander driving a JTAC from
/// chat never heard back. They get it in chat, a line at a time.
pub(crate) fn tell(
    ctx: &mut Context,
    duration: i64,
    ucid: &Ucid,
    msg: impl Into<String>,
) {
    let msg: String = msg.into();
    if has_group(ctx, ucid) {
        ctx.db.ephemeral.panel_to_player(&ctx.db.persisted, duration, ucid, msg)
    } else if let Some(id) = ctx.connected.id_by_ucid.get(ucid).copied() {
        for line in msg.lines().filter(|l| !l.trim().is_empty()) {
            ctx.db.ephemeral.msgs().send(MsgTyp::Chat(Some(id)), line)
        }
    }
}

/// Panel `msg` to a JTAC's audience, see `jtac_audience`.
fn notify(
    ctx: &mut Context,
    jtid: JtId,
    side: Side,
    oid: ObjectiveId,
    requester: Option<&Ucid>,
    msg: impl Into<String>,
) {
    let msg: String = msg.into();
    for gid in jtac_audience(ctx, &jtid, side, oid, requester) {
        ctx.db.ephemeral.msgs().panel_to_group(10, false, gid, msg.clone())
    }
    // the audience is groups, which a commander doesn't have
    if let Some(ucid) = requester
        && !has_group(ctx, ucid)
    {
        tell(ctx, 10, ucid, msg)
    }
}

/// Panel `msg` to the audience of the JTAC `jtid`, whoever that is now.
fn notify_jtac(ctx: &mut Context, jtid: JtId, requester: &Ucid, msg: impl Into<String>) {
    match ctx.jtac.get(&jtid) {
        Ok(jt) => {
            let (side, oid) = (jt.side(), jt.location().oid);
            notify(ctx, jtid, side, oid, Some(requester), msg)
        }
        // gone in the meantime -- the requester still gets the answer
        Err(_) => tell(ctx, 10, requester, msg),
    }
}

/// Deliver the callouts `Jtacs` queued (targets acquired, lost, destroyed)
/// to the players following each JTAC.
pub(crate) fn flush_jtac_notices(ctx: &mut Context) {
    for n in ctx.jtac.take_notices() {
        notify(ctx, n.jtid, n.side, n.oid, None, n.text)
    }
}

pub(crate) fn jtac_nine_line(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_nine_line_in(lua, &mut entered, arg)
}

/// `jtac_nine_line` for a caller that already holds the campaign state.
pub(crate) fn jtac_nine_line_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTuple<Ucid, JtId>,
) -> Result<()> {
    let jtac = ctx
        .jtac
        .get(&arg.snd)
        .with_context(|| format_compact!("get jtac {}", arg.snd))?;
    match jtac.nine_line(&ctx.db, lua) {
        Ok(msg) => tell(ctx, 15, &arg.fst, msg),
        Err(e) => tell(ctx, 10, &arg.fst, format_compact!("9-line unavailable: {e}")),
    }
    Ok(())
}

/// The radio a JTAC group answers on in DCS's own comms menu -- where an AI
/// drone on a FAC task reads out target coordinates -- taken from its
/// mission template. None for groups that have none (ground JTACs).
fn jtac_radio(
    lua: MizLua,
    ctx: &Context,
    gid: &DbGid,
) -> Option<compact_str::CompactString> {
    let group = ctx.db.persisted.groups.get(gid)?;
    let miz = dcso3::env::miz::Miz::singleton(lua).ok()?;
    let t = miz
        .get_group_by_name(
            &ctx.idx,
            dcso3::env::miz::GroupKind::Any,
            group.side,
            group.template_name.as_str(),
        )
        .ok()??;
    // A group without a radio has no `frequency` key; that reads as an error.
    let mhz = t.group.frequency().ok().filter(|f| *f > 0.)?;
    let modulation = match t.group.modulation().unwrap_or(0) {
        1 => "FM",
        _ => "AM",
    };
    Some(format_compact!("{mhz:.3} MHz {modulation}"))
}

pub fn jtac_status(lua: MizLua, arg: ArgTuple<Option<Ucid>, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_status_in(lua, &mut entered, arg)
}

/// `jtac_status` for a caller that already holds the campaign state.
pub(crate) fn jtac_status_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTuple<Option<Ucid>, JtId>,
) -> Result<()> {
    let jtac = ctx
        .jtac
        .get(&arg.snd)
        .with_context(|| format_compact!("get jtac {}", arg.snd))?;
    let mut msg = jtac
        .status(&ctx.db, ctx.jtac.location_by_code())
        .context("generate jtac status")?;
    // Discord, Sept 28: a Reaper on its own frequency reads coordinates over
    // the DCS comms menu, but nothing told pilots which frequency to tune.
    if let JtId::Group(gid) = &arg.snd
        && let Some(radio) = jtac_radio(lua, ctx, gid)
    {
        msg.push_str(&format_compact!(
            "
Radio: {radio} (comms menu for coordinates)"
        ));
    }
    let side = jtac.side();
    // If a specific player requested status and there's a target, drop a group-visible mark
    if let Some(ucid) = &arg.fst {
        // Extract mark info before any mutable borrow
        // Not for a commander: their `current_slot` can still name the
        // aircraft they left, and the pin would land on that group.
        let mark_info =
            jtac.target().as_ref().filter(|_| has_group(ctx, ucid)).and_then(|target| {
                let player = ctx.db.persisted.players.get(ucid)?;
                let miz_gid = player
                    .current_slot
                    .as_ref()
                    .and_then(|(s, _)| ctx.db.ephemeral.get_slot_info(s))
                    .map(|ifo| ifo.miz_gid)?;
                let tgt_pos = Vector2::new(target.pos.x, target.pos.z);
                let mark_text = format_compact!("JTAC {} — {}", arg.snd, target.typ);
                Some((miz_gid, tgt_pos, mark_text, target.id))
            });
        if let Some((miz_gid, tgt_pos, mark_text, tgt_id)) = mark_info {
            // One status pin per group, replaced on the next click. Each
            // click used to leave another permanent read-only pin behind.
            let id =
                ctx.db.ephemeral.msgs().mark_to_group(miz_gid, tgt_pos, true, mark_text);
            if let Some(old) =
                ctx.jtac.replace_status_mark(miz_gid, id, arg.snd, tgt_id, tgt_pos)
            {
                ctx.db.ephemeral.msgs().delete_mark(old);
            }
        }
        tell(ctx, 10, ucid, msg);
    } else {
        ctx.db.ephemeral.msgs().panel_to_side(10, false, side, msg);
    }
    Ok(())
}

/// The lone entry of an empty Artillery / ALCM submenu. These used to run
/// `jtac_status`, so clicking the "nothing here" line dropped a status pin.
fn jtac_no_fire_support(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    tell(
        ctx,
        10,
        &arg.fst,
        format_compact!(
            "JTAC {}: no friendly artillery or ALCM shooters are in range of it. The menu refreshes when some are.",
            arg.snd
        ),
    );
    Ok(())
}

fn change_info(jtac: &Jtac, db: &Db, ucid: &Ucid) -> (String, String) {
    let near = db
        .objective(&jtac.location().oid)
        .map(|o| o.name.clone())
        .unwrap_or("unknown".into());
    let name = db.player(ucid).map(|p| p.name.clone()).unwrap_or("unknown".into());
    (near, name)
}

fn get_jtac_mut<'a>(jtacs: &'a mut Jtacs, id: &JtId) -> Result<&'a mut Jtac> {
    jtacs.get_mut(id).with_context(|| format_compact!("get jtac {}", id))
}

fn get_jtac<'a>(jtacs: &'a Jtacs, id: &JtId) -> Result<&'a Jtac> {
    jtacs.get(id).with_context(|| format_compact!("get jtac {}", id))
}

fn jtac_msg_auto_shift(db: &Db, jtid: JtId, jtac: &Jtac, ucid: &Ucid) -> String {
    let (near, name) = change_info(jtac, db, ucid);
    String::from(format_compact!(
        "AUTO SHIFT NOW {}\nfor jtac {} near {}\nchanged by {}",
        jtac.autoshift(),
        jtid,
        near,
        name
    ))
}

pub fn jtac_toggle_auto_shift(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_toggle_auto_shift_in(lua, &mut entered, arg)
}

/// `jtac_toggle_auto_shift` for a caller that already holds the campaign state.
pub(crate) fn jtac_toggle_auto_shift_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTuple<Ucid, JtId>,
) -> Result<()> {
    let jtac = get_jtac_mut(&mut ctx.jtac, &arg.snd)?;
    jtac.toggle_auto_shift(&mut ctx.db, lua)
        .with_context(|| format_compact!("toggle auto shift {}", arg.snd))?;
    let msg = jtac_msg_auto_shift(&ctx.db, arg.snd, jtac, &arg.fst);
    let msg = match jtac.no_target_reason(&ctx.db) {
        Some(why) => String::from(format_compact!("{msg}\n{why}")),
        None => msg,
    };
    notify_jtac(ctx, arg.snd, &arg.fst, msg);
    Ok(())
}

pub fn jtac_toggle_ir_pointer(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_toggle_ir_pointer_in(lua, &mut entered, arg)
}

/// `jtac_toggle_ir_pointer` for a caller that already holds the campaign state.
pub(crate) fn jtac_toggle_ir_pointer_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTuple<Ucid, JtId>,
) -> Result<()> {
    let jtac = get_jtac_mut(&mut ctx.jtac, &arg.snd)?;
    jtac.toggle_ir_pointer(&mut ctx.db, lua).context("toggling ir pointer")?;
    let (near, name) = change_info(jtac, &ctx.db, &arg.fst);
    let msg = format_compact!(
        "IR POINTER NOW {}\nfor jtac {} near {}\nchanged by {}",
        jtac.ir_pointer(),
        arg.snd,
        near,
        name
    );
    notify_jtac(ctx, arg.snd, &arg.fst, msg);
    Ok(())
}

pub fn jtac_smoke_target(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_smoke_target_in(lua, &mut entered, arg)
}

/// `jtac_smoke_target` for a caller that already holds the campaign state.
pub(crate) fn jtac_smoke_target_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTuple<Ucid, JtId>,
) -> Result<()> {
    let now = ctx.now();
    let jtac = get_jtac_mut(&mut ctx.jtac, &arg.snd)?;
    let (near, name) = change_info(jtac, &ctx.db, &arg.fst);
    match jtac.smoke_target(lua, now).context("smoking jtac target") {
        // a cooldown or no target is the requester's business alone
        Err(e) => tell(
            ctx,
            10,
            &arg.fst,
            format_compact!("COULD NOT SMOKE TARGET\njtac {}\n{e:#}", arg.snd),
        ),
        Ok(()) => {
            // The code goes in every time: a JTAC that isn't the side's first
            // lases on its own code, not 1688, and a pilot still set to 1688
            // sees the smoke but never finds the spot.
            let msg = format_compact!(
                "SMOKE DEPLOYED ON TARGET\njtac {} near {}\nlaser code {}\nrequested by {}",
                arg.snd,
                near,
                jtac.code(),
                name
            );
            notify_jtac(ctx, arg.snd, &arg.fst, msg)
        }
    }
    Ok(())
}

fn jtac_msg_shift(db: &Db, jtid: JtId, jtac: &Jtac, ucid: &Ucid) -> String {
    let (near, name) = change_info(jtac, db, ucid);
    let target =
        jtac.target().as_ref().map(|t| t.typ.clone()).unwrap_or("no target".into());
    String::from(format_compact!(
        "JTAC SHIFTED NOW TARGETING {}\nauto shift is now disabled\njtac {} near {}\nrequested by {}",
        target,
        jtid,
        near,
        name
    ))
}

pub fn jtac_shift(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_shift_in(lua, &mut entered, arg)
}

/// `jtac_shift` for a caller that already holds the campaign state.
pub(crate) fn jtac_shift_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTuple<Ucid, JtId>,
) -> Result<()> {
    let jtac = get_jtac_mut(&mut ctx.jtac, &arg.snd)?;
    jtac.shift(&mut ctx.db, lua).context("shifting jtac target")?;
    // Nothing in laser range to shift to. This used to announce "JTAC
    // SHIFTED NOW TARGETING no target, auto shift is now disabled" to
    // everyone following the JTAC -- while nothing had changed at all.
    if jtac.target().is_none() {
        let why = jtac
            .no_target_reason(&ctx.db)
            .unwrap_or_else(|| format_compact!("no target: it sees no enemies"));
        tell(
            ctx,
            10,
            &arg.fst,
            format_compact!("JTAC {}: nothing to shift to\n{why}", arg.snd),
        );
        return Ok(());
    }
    let msg = jtac_msg_shift(&ctx.db, arg.snd, jtac, &arg.fst);
    notify_jtac(ctx, arg.snd, &arg.fst, msg);
    Ok(())
}

/// Lase the one contact the player picked from the cockpit panel's target
/// list (`-jtac <id> lase <key>`), announced the way a shift is.
pub(crate) fn jtac_lase_in(
    lua: MizLua,
    ctx: &mut Context,
    ucid: &Ucid,
    jtid: JtId,
    target: &EnId,
) -> Result<()> {
    let jtac = get_jtac_mut(&mut ctx.jtac, &jtid)?;
    if let Err(e) = jtac.designate(&mut ctx.db, lua, target) {
        tell(ctx, 10, ucid, format_compact!("JTAC {jtid}: {e}"));
        return Ok(());
    }
    let msg = jtac_msg_shift(&ctx.db, jtid, jtac, ucid);
    notify_jtac(ctx, jtid, ucid, msg);
    Ok(())
}

pub fn jtac_designate_building(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_designate_building_in(lua, &mut entered, arg)
}

/// `jtac_designate_building` for a caller that already holds the campaign state.
pub(crate) fn jtac_designate_building_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTuple<Ucid, JtId>,
) -> Result<()> {
    let jtac = get_jtac_mut(&mut ctx.jtac, &arg.snd)?;
    let side = jtac.side();
    let oid = jtac.location().oid;
    match jtac.designate_building(&mut ctx.db, lua).context("designating building")? {
        Some(msg) => notify(ctx, arg.snd, side, oid, Some(&arg.fst), msg),
        None => {
            // Name the place. The JTAC works the objective nearest to IT, which
            // is not always the base the player is looking at, and "none left
            // standing" read as a lie at a base that had never been hit --
            // most objectives simply have no logistics building on the map.
            let name =
                ctx.db.objective(&oid).map(|o| o.name()).unwrap_or("this location");
            let total = ctx.db.ephemeral.scenery_total_at(&oid);
            let msg = if total == 0 {
                format_compact!(
                    "JTAC {}: {name} has no logistics buildings on the map to lase (it is the objective nearest the JTAC)",
                    arg.snd
                )
            } else {
                format_compact!(
                    "JTAC {}: all {total} logistics buildings at {name} are destroyed",
                    arg.snd
                )
            };
            tell(ctx, 10, &arg.fst, msg);
        }
    }
    Ok(())
}

/// Where the player's most recently placed F10 map mark is, if they have one.
/// Marks are matched to the player through the unit that placed them, the
/// same way the Actions menu lists "your" marks.
pub(crate) fn latest_player_mark(
    ctx: &Context,
    lua: MizLua,
    ucid: &Ucid,
) -> Result<Option<Vector2>> {
    let mut best: Option<(f64, Vector2)> = None;
    for mk in World::singleton(lua)?.get_mark_panels()? {
        let mk = mk?;
        let Some(unit) = mk.initiator.as_ref() else { continue };
        let id = unit.object_id()?;
        if ctx.db.player_in_unit(false, &id).as_ref() != Some(ucid) {
            continue;
        }
        if best.is_none_or(|(t, _)| mk.time.0 >= t) {
            best = Some((mk.time.0, Vector2::new(mk.pos.0.x, mk.pos.0.z)));
        }
    }
    Ok(best.map(|(_, p)| p))
}

/// Point a JTAC at `pos` (or release it with `None`) and tell the side.
pub fn jtac_set_focus(
    lua: MizLua,
    ucid: &Ucid,
    jtid: JtId,
    pos: Option<Vector2>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_set_focus_in(lua, &mut entered, ucid, jtid, pos)
}

/// `jtac_set_focus` for a caller that already holds the campaign state.
pub(crate) fn jtac_set_focus_in(
    lua: MizLua,
    ctx: &mut Context,
    ucid: &Ucid,
    jtid: JtId,
    pos: Option<Vector2>,
) -> Result<()> {
    let jtac = get_jtac_mut(&mut ctx.jtac, &jtid)?;
    let n = jtac.set_focus(&mut ctx.db, lua, pos).context("setting jtac focus")?;
    let (near, name) = change_info(jtac, &ctx.db, ucid);
    let km = JTAC_FOCUS_RADIUS_M / 1000.;
    let code = jtac.code();
    let (in_area, nearest) = jtac.focus_area_contacts();
    let limit_km = jtac.lase_limit() / 1000.;
    let msg = match pos {
        None => format_compact!(
            "JTAC {jtid} near {near}: focus cleared, back to working its whole area\nrequested by {name}"
        ),
        // It can see them, it just can't reach them with the laser: say so,
        // and what to do about it, instead of a bare "nothing to lase".
        Some(_) if n == 0 && in_area > 0 => format_compact!(
            "JTAC {jtid} near {near}: focusing on {name}'s mark. It sees {in_area} contact(s) there, but the nearest is {:.1} km away and it lases out to {limit_km:.1} km -- move it closer (Actions > DRONE Waypoint) and it will lase on code {code}",
            nearest.unwrap_or(0.) / 1000.
        ),
        Some(_) if n == 0 => format_compact!(
            "JTAC {jtid} near {near}: focusing on {name}'s mark. It sees nothing within {km:.0} km of it yet -- it will lase the first contact there on code {code}"
        ),
        Some(_) => format_compact!(
            "JTAC {jtid} near {near}: focusing on {name}'s mark, {n} contact(s) within {km:.0} km, lasing the nearest on code {code}"
        ),
    };
    notify_jtac(ctx, jtid, ucid, msg);
    Ok(())
}

fn jtac_focus_my_mark(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    match latest_player_mark(ctx, lua, &arg.fst)? {
        Some(pos) => jtac_set_focus_in(lua, ctx, &arg.fst, arg.snd, Some(pos)),
        None => {
            // the requester's mistake -- this went to the whole coalition
            tell(
                ctx,
                10,
                &arg.fst,
                "Place an F10 map mark near the targets first, then use Focus on My Mark",
            );
            Ok(())
        }
    }
}

fn jtac_clear_focus(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    jtac_set_focus(lua, &arg.fst, arg.snd, None)
}

pub fn jtac_artillery_mission(
    lua: MizLua,
    arg: ArgQuad<JtId, DbGid, u8, Ucid>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_artillery_mission_in(lua, &mut entered, arg)
}

/// `jtac_artillery_mission` for a caller that already holds the campaign state.
pub(crate) fn jtac_artillery_mission_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgQuad<JtId, DbGid, u8, Ucid>,
) -> Result<()> {
    match ctx.jtac.artillery_mission(&ctx.db, lua, &arg.fst, &arg.snd, arg.trd) {
        Ok(()) => {
            ctx.db.claim_battery_for_player(arg.snd, "JTAC fire mission");
            let jtac = get_jtac(&ctx.jtac, &arg.fst).context("getting jtac")?;
            let (near, name) = change_info(jtac, &ctx.db, &arg.fth);
            let msg = format_compact!(
                "ARTILLERY MISSION STARTED for {}\ndirected by jtac {} near {}\nrequested by {}",
                arg.snd,
                arg.fst,
                near,
                name
            );
            notify_jtac(ctx, arg.fst, &arg.fth, msg)
        }
        Err(e) => {
            let msg =
                format!("jtac {} could not start artillery mission {:?}", arg.fst, e);
            tell(ctx, 10, &arg.fth, msg);
        }
    }
    Ok(())
}

pub fn jtac_artillery_fire_all(
    lua: MizLua,
    arg: ArgTriple<JtId, DbGid, Ucid>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    match ctx.jtac.artillery_fire_all(&ctx.db, lua, &arg.fst, &arg.snd) {
        Ok(()) => {
            ctx.db.claim_battery_for_player(arg.snd, "JTAC fire all");
            let jtac = get_jtac(&ctx.jtac, &arg.fst).context("getting jtac")?;
            let (near, name) = change_info(jtac, &ctx.db, &arg.trd);
            let msg = format_compact!(
                "ARTILLERY FIRE ALL MISSION STARTED for {}\ndirected by jtac {} near {}\nrequested by {}",
                arg.snd,
                arg.fst,
                near,
                name
            );
            notify_jtac(ctx, arg.fst, &arg.trd, msg)
        }
        Err(e) => {
            let msg = format!(
                "jtac {} could not start artillery fire all mission {:?}",
                arg.fst, e
            );
            tell(ctx, 10, &arg.trd, msg);
        }
    }
    Ok(())
}

/// Fire every nearby artillery group simultaneously at the current JTAC target.
/// arg: (jtac_id, rounds_per_gun, ucid)
pub fn jtac_fire_all_artillery_together(
    lua: MizLua,
    arg: ArgTriple<JtId, u8, Ucid>,
) -> Result<()> {
    group_fire(lua, arg.fst, arg.snd, arg.trd, None)
}

/// Fire only the battery at one objective, leaving the rest of the JTAC's guns
/// alone. arg: (jtac_id, rounds_per_gun, ucid, objective)
pub fn jtac_fire_battery_together(
    lua: MizLua,
    arg: ArgQuad<JtId, u8, Ucid, ObjectiveId>,
) -> Result<()> {
    group_fire(lua, arg.fst, arg.snd, arg.trd, Some(arg.fth))
}

fn group_fire(
    lua: MizLua,
    jtid: JtId,
    n: u8,
    ucid: Ucid,
    at: Option<ObjectiveId>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    match ctx.jtac.fire_all_artillery_together(&ctx.db, lua, &jtid, n, at) {
        Ok((fired, skipped)) => {
            for gid in &fired {
                ctx.db.claim_battery_for_player(*gid, "JTAC group fire");
            }
            let count = fired.len();
            let jtac = get_jtac(&ctx.jtac, &jtid).context("getting jtac")?;
            let (near, name) = change_info(jtac, &ctx.db, &ucid);
            let rounds = if n == 0 {
                format_compact!("all remaining")
            } else {
                format_compact!("{}", n)
            };
            let battery = match at.and_then(|oid| ctx.db.objective(&oid).ok()) {
                Some(obj) => format_compact!(" ({} battery)", obj.name),
                None => format_compact!(""),
            };
            let mut msg = format_compact!(
                "GROUP FIRE MISSION{}: {} guns firing {} rounds each\njtac {} near {}\nrequested by {}",
                battery,
                count,
                rounds,
                jtid,
                near,
                name
            );
            for reason in &skipped {
                msg.push_str("\nskipped ");
                msg.push_str(reason);
            }
            notify_jtac(ctx, jtid, &ucid, msg)
        }
        Err(e) => {
            let msg = format!("group fire failed: {e:?}");
            tell(ctx, 10, &ucid, msg);
        }
    }
    Ok(())
}

pub fn jtac_get_artillery_ammo(
    lua: MizLua,
    arg: ArgTriple<JtId, DbGid, Ucid>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    match ctx.jtac.get_artillery_ammo(&ctx.db, lua, &arg.snd) {
        Ok(ammo_report) => {
            tell(ctx, 10, &arg.trd, ammo_report);
        }
        Err(e) => {
            let msg = format!("Could not get artillery ammunition report: {:?}", e);
            tell(ctx, 10, &arg.trd, msg);
        }
    }
    Ok(())
}

pub fn jtac_artillery_combo_mission(
    lua: MizLua,
    arg: ArgQuad<JtId, DbGid, Vec<u8>, Ucid>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let mut params = arg.trd;
    let num_targets =
        params.pop().ok_or_else(|| anyhow!("missing combo target count"))?;
    let rounds_per_target =
        params.pop().ok_or_else(|| anyhow!("missing combo round count"))?;
    match ctx.jtac.artillery_combo_mission(
        &ctx.db,
        lua,
        &arg.fst,
        &arg.snd,
        rounds_per_target,
        num_targets,
    ) {
        Ok(()) => {
            ctx.db.claim_battery_for_player(arg.snd, "JTAC combo mission");
            let jtac = get_jtac(&ctx.jtac, &arg.fst).context("getting jtac")?;
            let (_near, name) = change_info(jtac, &ctx.db, &arg.fth);
            let msg = format_compact!(
                "Artillery Combo Mission: {name} firing {rounds_per_target} rounds per target at {num_targets} targets"
            );
            notify_jtac(ctx, arg.fst, &arg.fth, msg);
        }
        Err(e) => {
            let msg = format_compact!("Artillery Combo Mission failed: {e}");
            tell(ctx, 10, &arg.fth, msg);
        }
    }
    Ok(())
}

pub fn jtac_alcm_mission(
    lua: MizLua,
    arg: ArgQuad<JtId, DbGid, Vec<u8>, Ucid>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    match ctx.jtac.alcm_mission(&ctx.db, lua, &arg.fst, &arg.snd, arg.trd) {
        Ok(()) => {
            let jtac = get_jtac(&ctx.jtac, &arg.fst).context("getting jtac")?;
            let (near, name) = change_info(jtac, &ctx.db, &arg.fth);
            let msg = format_compact!(
                "ALCM MISSION STARTED for {}\ndirected by jtac {} near {}\nrequested by {}",
                arg.snd,
                arg.fst,
                near,
                name
            );
            notify_jtac(ctx, arg.fst, &arg.fth, msg)
        }
        Err(e) => {
            let msg = format!("jtac {} could not start ALCM mission {:?}", arg.fst, e);
            tell(ctx, 10, &arg.fth, msg);
        }
    }
    Ok(())
}

fn jtac_relay_target(lua: MizLua, arg: ArgTriple<JtId, DbGid, Ucid>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let jtac = get_jtac_mut(&mut ctx.jtac, &arg.fst)?;
    match jtac.relay_target(&ctx.db, lua, &arg.snd) {
        Ok(()) => {
            let (near, name) = change_info(jtac, &ctx.db, &arg.trd);
            let msg = format_compact!(
                "TARGET RELAYED to {}\ndirected by jtac {} near {}\nrequested by {}",
                arg.snd,
                arg.fst,
                near,
                name
            );
            notify_jtac(ctx, arg.fst, &arg.trd, msg)
        }
        Err(e) => {
            let msg = format!("jtac {} could not relay target {:?}", arg.fst, e);
            tell(ctx, 10, &arg.trd, msg);
        }
    }
    Ok(())
}

pub(crate) fn jtac_clear_filter(lua: MizLua, arg: ArgTuple<Ucid, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_clear_filter_in(lua, &mut entered, arg)
}

/// `jtac_clear_filter` for a caller that already holds the campaign state.
pub(crate) fn jtac_clear_filter_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTuple<Ucid, JtId>,
) -> Result<()> {
    let jtac = get_jtac_mut(&mut ctx.jtac, &arg.snd)?;
    jtac.clear_filter(&mut ctx.db, lua).context("clearing jtac target filter")?;
    let (near, name) = change_info(jtac, &ctx.db, &arg.fst);
    let msg = format_compact!(
        "JTAC FILTER CLEARED\njtac {} near {}\ncleared by {}",
        arg.snd,
        near,
        name
    );
    notify_jtac(ctx, arg.snd, &arg.fst, msg);
    Ok(())
}

pub(crate) fn jtac_filter(lua: MizLua, arg: ArgTriple<JtId, u64, Ucid>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_filter_in(lua, &mut entered, arg)
}

/// `jtac_filter` for a caller that already holds the campaign state.
pub(crate) fn jtac_filter_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTriple<JtId, u64, Ucid>,
) -> Result<()> {
    let filter = BitFlags::<UnitTag>::from_bits(arg.snd)
        .map_err(|_| anyhow!("invalid filter bits"))?;
    let jtac = get_jtac_mut(&mut ctx.jtac, &arg.fst)?;
    jtac.add_filter(&mut ctx.db, lua, filter).context("setting jtac target filter")?;
    let (near, name) = change_info(jtac, &ctx.db, &arg.trd);
    let msg = format_compact!(
        "JTAC FILTER CHANGED TO {}\njtac {} near {}\nchanged by {}",
        jtac.filter(),
        arg.fst,
        near,
        name
    );
    notify_jtac(ctx, arg.fst, &arg.trd, msg);
    Ok(())
}

pub fn jtac_set_code(lua: MizLua, arg: ArgTriple<JtId, u16, Ucid>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    jtac_set_code_in(lua, &mut entered, arg)
}

/// `jtac_set_code` for a caller that already holds the campaign state.
pub(crate) fn jtac_set_code_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTriple<JtId, u16, Ucid>,
) -> Result<()> {
    if let Err(e) = ctx.jtac.set_code_part(&mut ctx.db, lua, &arg.fst, arg.snd) {
        // a bad code is the requester's to fix, and should say why
        tell(
            ctx,
            10,
            &arg.trd,
            format_compact!("JTAC {}: code not changed, {e:#}", arg.fst),
        );
        return Ok(());
    }
    let jtac = get_jtac_mut(&mut ctx.jtac, &arg.fst)?;
    let (near, name) = change_info(jtac, &ctx.db, &arg.trd);
    let (side, code) = (jtac.side(), jtac.code());
    let mut msg = format_compact!(
        "JTAC CODE CHANGED TO {}\njtac {} near {}\nchanged by {}",
        code,
        arg.fst,
        near,
        name
    );
    let shared = ctx.jtac.code_users(side, code, arg.fst);
    if !shared.is_empty() {
        let ids: Vec<std::string::String> =
            shared.iter().map(|j| j.to_string()).collect();
        msg.push_str(&format_compact!(
            "\nWARNING: JTAC {} also lase on {code}",
            ids.join(", ")
        ));
    }
    notify_jtac(ctx, arg.fst, &arg.trd, msg);
    Ok(())
}

/// The contents of one gun's submenu: relay, ammo, and its fire missions.
fn add_menu_for_gun(
    mc: &MissionCommands,
    mizgid: GroupId,
    ucid: Ucid,
    root: GroupSubMenu,
    jtac: JtId,
    gid: DbGid,
) -> Result<()> {
    mc.add_command_for_group(
        mizgid,
        "Relay Target".into(),
        Some(root.clone()),
        jtac_relay_target,
        ArgTriple { fst: jtac, snd: gid, trd: ucid },
    )?;
    mc.add_command_for_group(
        mizgid,
        "Get Ammo".into(),
        Some(root.clone()),
        jtac_get_artillery_ammo,
        ArgTriple { fst: jtac, snd: gid, trd: ucid },
    )?;
    mc.add_command_for_group(
        mizgid,
        "Fire One".into(),
        Some(root.clone()),
        jtac_artillery_mission,
        ArgQuad { fst: jtac, snd: gid, trd: 1, fth: ucid },
    )?;
    let for_effect =
        mc.add_submenu_for_group(mizgid, "Fire For Effect".into(), Some(root.clone()))?;
    for n in [5u8, 10, 20, 40] {
        mc.add_command_for_group(
            mizgid,
            format_compact!("{n}").into(),
            Some(for_effect.clone()),
            jtac_artillery_mission,
            ArgQuad { fst: jtac, snd: gid, trd: n, fth: ucid },
        )?;
    }
    mc.add_command_for_group(
        mizgid,
        "Fire All".into(),
        Some(root.clone()),
        jtac_artillery_fire_all,
        ArgTriple { fst: jtac, snd: gid, trd: ucid },
    )?;
    let target_group =
        mc.add_submenu_for_group(mizgid, "Target Group".into(), Some(root.clone()))?;
    for rounds_per_target in [1u8, 2, 5, 10] {
        let submenu = mc.add_submenu_for_group(
            mizgid,
            format_compact!("Fire {rounds_per_target} per").into(),
            Some(target_group.clone()),
        )?;
        for num_targets in 2..=6u8 {
            mc.add_command_for_group(
                mizgid,
                format_compact!("Target {num_targets} units").into(),
                Some(submenu.clone()),
                jtac_artillery_combo_mission,
                ArgQuad {
                    fst: jtac,
                    snd: gid,
                    trd: vec![rounds_per_target, num_targets],
                    fth: ucid,
                },
            )?;
        }
    }
    Ok(())
}

/// The salvo sizes offered by every "fire together" menu. `0` is the
/// "everything you have left" sentinel the engine understands.
const SALVO: [(&str, u8); 5] = [
    ("1 round each", 1),
    ("3 rounds each", 3),
    ("5 rounds each", 5),
    ("10 rounds each", 10),
    ("all ammo", 0),
];

fn add_artillery_menu_for_jtac(
    db: &Db,
    lua: MizLua,
    mizgid: GroupId,
    ucid: Ucid,
    root: GroupSubMenu,
    jtac: JtId,
    side: Side,
    arty: &[DbGid],
) -> Result<()> {
    let mc = MissionCommands::singleton(lua)?;
    let root =
        mc.add_submenu_for_group(mizgid, "Artillery".into(), Some(root.clone()))?;
    let mut p = Pager::new(mizgid, root);

    // Salvo first. It used to be added after the gun list, which meant it
    // landed on the last "More >>" page -- players had to click through the
    // whole list to fire everything.
    if arty.len() >= 2 {
        let group_fire = p.submenu(&mc, "Fire All Groups Together".into())?;
        for (label, n) in SALVO {
            mc.add_command_for_group(
                mizgid,
                label.into(),
                Some(group_fire.clone()),
                jtac_fire_all_artillery_together,
                ArgTriple { fst: jtac, snd: n, trd: ucid },
            )?;
        }
    }

    // Then the guns, bucketed by the objective they are sitting at, the way
    // the JTAC list itself is organized. A busy front no longer produces one
    // flat chain of anonymous group ids.
    let mut by_obj: SmallVec<[(String, Option<ObjectiveId>, SmallVec<[DbGid; 8]>); 8]> =
        smallvec![];
    for gid in arty {
        let oid = Jtacs::artillery_objective(db, gid, side);
        let name = match oid.and_then(|oid| db.objective(&oid).ok()) {
            Some(obj) => obj.name.clone(),
            None => String::from("Unknown"),
        };
        match by_obj.iter_mut().find(|(n, _, _)| n == &name) {
            Some((_, _, guns)) => guns.push(*gid),
            None => by_obj.push((name, oid, smallvec![*gid])),
        }
    }
    by_obj.sort_by(|a, b| a.0.cmp(&b.0));
    if by_obj.len() == 1 {
        // Everything is at one place -- keep the guns where they have always
        // been rather than burying them a level deeper for no information.
        for gid in &by_obj[0].2 {
            let gun = p.submenu(&mc, format_compact!("{gid}").into())?;
            add_menu_for_gun(&mc, mizgid, ucid, gun, jtac, *gid)?;
        }
        return Ok(());
    }
    for (name, oid, guns) in by_obj {
        let obj_root =
            p.submenu(&mc, format_compact!("{name} ({})", guns.len()).into())?;
        let mut gp = Pager::new(mizgid, obj_root);
        // Fire just this battery -- the common case once guns are spread over
        // several objectives and only the ones nearby can reach the target.
        if let Some(oid) = oid
            && guns.len() >= 2
        {
            let battery_fire = gp.submenu(&mc, "Fire Battery Together".into())?;
            for (label, n) in SALVO {
                mc.add_command_for_group(
                    mizgid,
                    label.into(),
                    Some(battery_fire.clone()),
                    jtac_fire_battery_together,
                    ArgQuad { fst: jtac, snd: n, trd: ucid, fth: oid },
                )?;
            }
        }
        for gid in guns {
            let gun = gp.submenu(&mc, format_compact!("{gid}").into())?;
            add_menu_for_gun(&mc, mizgid, ucid, gun, jtac, gid)?;
        }
    }

    Ok(())
}

fn add_alcm_menu_for_jtac(
    lua: MizLua,
    mizgid: GroupId,
    ucid: Ucid,
    root: GroupSubMenu,
    jtac: JtId,
    alcm: &[(DbGid, i32)],
) -> Result<()> {
    let mc = MissionCommands::singleton(lua)?;

    let root = mc.add_submenu_for_group(mizgid, "ALCM".into(), Some(root.clone()))?;
    let mut p = Pager::new(mizgid, root);
    for (gid, ammo) in alcm {
        let root = p.submenu(&mc, format_compact!("{gid}({ammo})").into())?;

        let quarter =
            mc.add_submenu_for_group(mizgid, "Fire Quarter".into(), Some(root.clone()))?;
        let half =
            mc.add_submenu_for_group(mizgid, "Fire Half".into(), Some(root.clone()))?;
        let all =
            mc.add_submenu_for_group(mizgid, "Fire All".into(), Some(root.clone()))?;

        for (submenu, n) in [(quarter, 1), (half, 2), (all, 4)] {
            mc.add_command_for_group(
                mizgid,
                "Fire One per target".into(),
                Some(submenu.clone()),
                jtac_alcm_mission,
                ArgQuad { fst: jtac, snd: *gid, trd: vec![n, 1], fth: ucid },
            )?;
            mc.add_command_for_group(
                mizgid,
                "Fire Two per target".into(),
                Some(submenu.clone()),
                jtac_alcm_mission,
                ArgQuad { fst: jtac, snd: *gid, trd: vec![n, 2], fth: ucid },
            )?;
            mc.add_command_for_group(
                mizgid,
                "Fire Four per target".into(),
                Some(submenu.clone()),
                jtac_alcm_mission,
                ArgQuad { fst: jtac, snd: *gid, trd: vec![n, 4], fth: ucid },
            )?;
        }
    }

    Ok(())
}

pub fn call_bomber(lua: MizLua, arg: ArgTriple<JtId, Ucid, String>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    call_bomber_in(lua, &mut entered, arg)
}

/// `call_bomber` for a caller that already holds the campaign state.
pub(crate) fn call_bomber_in(
    lua: MizLua,
    ctx: &mut Context,
    arg: ArgTriple<JtId, Ucid, String>,
) -> Result<()> {
    let mut perf_guard = Perf::get_mut();
    let perf = Arc::make_mut(&mut perf_guard.inner);
    // The menu lists the JTACs there were when it was built. One that has
    // since gone (a player JTAC left its slot, a drone was shot down) is
    // the player's to hear about, not an error.
    if ctx.jtac.get(&arg.fst).is_err() {
        tell(
            ctx,
            10,
            &arg.snd,
            format_compact!(
                "JTAC {} is no longer on station, pick another from the menu",
                arg.fst
            ),
        );
        return Ok(());
    }
    let spctx = SpawnCtx::new(lua)?;
    let jtac = get_jtac(&ctx.jtac, &arg.fst)?;
    let (near, name) = change_info(jtac, &ctx.db, &arg.snd);
    let action = ctx
        .db
        .ephemeral
        .cfg
        .actions
        .get(&jtac.side())
        .and_then(|acts| acts.get(&arg.trd))
        .ok_or_else(|| anyhow!("no such action {}", arg.trd))?;
    let cfg = match &action.kind {
        ActionKind::Bomber(cfg) => cfg.clone(),
        _ => bail!("not a bomber action"),
    };
    match ctx.db.start_action(
        lua,
        perf,
        &spctx,
        &ctx.idx,
        &ctx.jtac,
        jtac.side(),
        Some(arg.snd),
        ActionCmd {
            name: arg.trd,
            action: action.clone(),
            args: ActionArgs::Bomber(WithJtac { jtac: arg.fst, cfg }),
        },
    ) {
        Ok(()) => {
            let msg = format_compact!(
                "BOMBER MISSION STARTED\ntargeting by jtac {} near {}\nstarted by {}",
                arg.fst,
                near,
                name
            );
            ctx.db.ephemeral.msgs().panel_to_side(10, false, jtac.side(), msg)
        }
        Err(e) => tell(
            ctx,
            10,
            &arg.snd,
            format_compact!("bomber mission could not start {e:?}"),
        ),
    }
    Ok(())
}

fn toggle_pin_jtac(lua: MizLua, arg: ArgTuple<SlotId, JtId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let subd = ctx.subscribed_jtac_menus.entry(arg.fst).or_default();
    if subd.pinned.contains(&arg.snd) {
        subd.pinned.remove(&arg.snd);
    } else {
        subd.pinned.insert(arg.snd);
    }
    init_jtac_menu_for_slot(ctx, lua, &arg.fst)
}

fn is_pinned(
    subscribed: &fxhash::FxHashMap<SlotId, crate::JtacSlotIfo>,
    slot: SlotId,
    jtac: &Jtac,
) -> bool {
    subscribed.get(&slot).map(|subd| subd.pinned.contains(&jtac.gid())).unwrap_or(false)
}

pub(super) fn add_menu_for_jtac(
    db: &Db,
    _side: Side,
    root: GroupSubMenu,
    lua: MizLua,
    mizgid: GroupId,
    jtac: &Jtac,
    ucid: &Ucid,
    slot: SlotId,
    // whether the player pinned this JTAC (`Context::subscribed_jtac_menus`)
    pinned: bool,
) -> Result<()> {
    let mc = MissionCommands::singleton(lua)?;
    // The group id rides along with a configured callsign: callsigns come
    // from the unit spec, so every JTAC of one type shares it, and DCS menus
    // are addressed by label -- two "Reaper" submenus under one parent
    // collided. The laser code goes on the end so it can be read off the
    // menu without opening it.
    let name = if let Some(cs) = jtac.callsign() {
        format_compact!("{cs} {}", jtac.gid())
    } else {
        match jtac.gid() {
            JtId::Group(gid) => match db.group(&gid) {
                Err(_) => format_compact!("{gid}"),
                Ok(group) => match &group.origin {
                    DeployKind::Action { name, .. } => format_compact!("{gid}({name})"),
                    DeployKind::Deployed { player, spec, .. } => {
                        match db.player(player) {
                            Some(player) => {
                                format_compact!(
                                    "{gid}({} {})",
                                    spec.path
                                        .last()
                                        .map(|p| p.as_str())
                                        .unwrap_or("deployed"),
                                    player.name
                                )
                            }
                            None => format_compact!(
                                "{gid}({})",
                                spec.path
                                    .last()
                                    .map(|p| p.as_str())
                                    .unwrap_or("deployed")
                            ),
                        }
                    }
                    DeployKind::Troop { player, spec, .. } => match db.player(player) {
                        Some(player) => {
                            format_compact!("{gid}({} {})", spec.name, player.name)
                        }
                        None => format_compact!("{gid}({})", spec.name),
                    },
                    DeployKind::Objective { .. }
                    | DeployKind::ObjectiveDeprecated
                    | DeployKind::Crate { .. }
                    | DeployKind::DownedPilot { .. }
                    | DeployKind::Dismount { .. } => format_compact!("{gid}"),
                },
            },
            JtId::Slot(sl) => {
                let name = match db.ephemeral.player_in_slot(&sl) {
                    None => String::from(""),
                    Some(ucid) => match db.player(ucid) {
                        None => String::from(""),
                        Some(p) => p.name.clone(),
                    },
                };
                let typ = db
                    .ephemeral
                    .get_slot_info(&sl)
                    .map(|ifo| ifo.typ.clone())
                    .unwrap_or_else(|| Vehicle::from(""));
                format_compact!("sl{sl}({typ} {name})")
            }
        }
    };
    let name = format_compact!("{name} [{}]", jtac.code());
    let root = mc.add_submenu_for_group(mizgid, name.clone().into(), Some(root))?;
    // DCS only shows 10 entries per menu page, so every entry below claims its
    // slot from the pager first -- that keeps Artillery/ALCM/Bomber reachable
    // however many options this JTAC ends up with.
    let mut p = Pager::new(mizgid, root);
    // Page one carries what a pilot works a target with -- status, 9-line,
    // shift, smoke, code, filter, fire support, focus. Code, Filter, Artillery
    // and ALCM used to sit behind "More >>" while the set-and-forget toggles
    // and Pin took the first page.
    let root = p.page(&mc)?;
    mc.add_command_for_group(
        mizgid,
        "Status".into(),
        Some(root.clone()),
        jtac_status,
        ArgTuple { fst: Some(*ucid), snd: jtac.gid() },
    )?;
    let root = p.page(&mc)?;
    mc.add_command_for_group(
        mizgid,
        "9-Line".into(),
        Some(root.clone()),
        jtac_nine_line,
        ArgTuple { fst: *ucid, snd: jtac.gid() },
    )?;
    let root = p.page(&mc)?;
    mc.add_command_for_group(
        mizgid,
        "Shift".into(),
        Some(root.clone()),
        jtac_shift,
        ArgTuple { fst: *ucid, snd: jtac.gid() },
    )?;
    let root = p.page(&mc)?;
    mc.add_command_for_group(
        mizgid,
        "Smoke Current Target".into(),
        Some(root.clone()),
        jtac_smoke_target,
        ArgTuple { fst: *ucid, snd: jtac.gid() },
    )?;
    let root = p.page(&mc)?;
    let code_root =
        mc.add_submenu_for_group(mizgid, "Code".into(), Some(root.clone()))?;
    let thou_root =
        mc.add_submenu_for_group(mizgid, "Xxxx".into(), Some(code_root.clone()))?;
    let hund_root =
        mc.add_submenu_for_group(mizgid, "xXxx".into(), Some(code_root.clone()))?;
    let tens_root =
        mc.add_submenu_for_group(mizgid, "xxXx".into(), Some(code_root.clone()))?;
    let ones_root =
        mc.add_submenu_for_group(mizgid, "xxxX".into(), Some(code_root.clone()))?;
    for (scale, root) in
        [(1000, &thou_root), (100, &hund_root), (10, &tens_root), (1, &ones_root)]
    {
        let range = if scale == 1000 {
            1..=1
        } else if scale == 100 {
            1..=7
        } else {
            1..=8
        };
        for n in range {
            mc.add_command_for_group(
                mizgid,
                format_compact!("{n}").into(),
                Some(root.clone()),
                jtac_set_code,
                ArgTriple { fst: jtac.gid(), snd: n * scale, trd: *ucid },
            )?;
        }
    }
    let root = p.page(&mc)?;
    let filter_root =
        mc.add_submenu_for_group(mizgid, "Filter".into(), Some(root.clone()))?;
    let mut fp = Pager::new(mizgid, filter_root);
    fp.command(
        &mc,
        "Clear".into(),
        jtac_clear_filter,
        ArgTuple { fst: *ucid, snd: jtac.gid() },
    )?;
    for tag in UnitTag::all().iter() {
        fp.command(
            &mc,
            format_compact!("{:?}", tag).into(),
            jtac_filter,
            ArgTriple { fst: jtac.gid(), snd: BitFlags::from(tag).bits(), trd: *ucid },
        )?;
    }
    // Artillery / ALCM submenus are always present (drone JTACs included) so the
    // option is discoverable; when nothing is in range they show a single
    // informational line instead of being empty.
    let root = p.page(&mc)?;
    if jtac.nearby_artillery().is_empty() {
        let arty_root =
            mc.add_submenu_for_group(mizgid, "Artillery".into(), Some(root.clone()))?;
        mc.add_command_for_group(
            mizgid,
            "(no guns in range — deploy artillery nearby)".into(),
            Some(arty_root.clone()),
            jtac_no_fire_support,
            ArgTuple { fst: *ucid, snd: jtac.gid() },
        )?;
    } else {
        add_artillery_menu_for_jtac(
            db,
            lua,
            mizgid,
            *ucid,
            root.clone(),
            jtac.gid(),
            jtac.side(),
            jtac.nearby_artillery(),
        )?;
    }

    let root = p.page(&mc)?;
    if jtac.nearby_alcm().is_empty() {
        let alcm_root =
            mc.add_submenu_for_group(mizgid, "ALCM".into(), Some(root.clone()))?;
        mc.add_command_for_group(
            mizgid,
            "(no ALCM shooters in range)".into(),
            Some(alcm_root.clone()),
            jtac_no_fire_support,
            ArgTuple { fst: *ucid, snd: jtac.gid() },
        )?;
    } else {
        add_alcm_menu_for_jtac(
            lua,
            mizgid,
            *ucid,
            root.clone(),
            jtac.gid(),
            jtac.nearby_alcm(),
        )?;
    }
    let root = p.page(&mc)?;
    mc.add_command_for_group(
        mizgid,
        if jtac.focus().is_some() {
            "Focus: Move to My Latest Mark".into()
        } else {
            "Focus on My Latest Mark".into()
        },
        Some(root.clone()),
        jtac_focus_my_mark,
        ArgTuple { fst: *ucid, snd: jtac.gid() },
    )?;
    if jtac.focus().is_some() {
        let root = p.page(&mc)?;
        mc.add_command_for_group(
            mizgid,
            "Clear Focus".into(),
            Some(root.clone()),
            jtac_clear_focus,
            ArgTuple { fst: *ucid, snd: jtac.gid() },
        )?;
    }
    let root = p.page(&mc)?;
    mc.add_command_for_group(
        mizgid,
        "Toggle Auto Shift".into(),
        Some(root.clone()),
        jtac_toggle_auto_shift,
        ArgTuple { fst: *ucid, snd: jtac.gid() },
    )?;
    let root = p.page(&mc)?;
    mc.add_command_for_group(
        mizgid,
        "Toggle IR Pointer".into(),
        Some(root.clone()),
        jtac_toggle_ir_pointer,
        ArgTuple { fst: *ucid, snd: jtac.gid() },
    )?;
    let root = p.page(&mc)?;
    mc.add_command_for_group(
        mizgid,
        "Designate Building".into(),
        Some(root.clone()),
        jtac_designate_building,
        ArgTuple { fst: *ucid, snd: jtac.gid() },
    )?;
    let root = p.page(&mc)?;
    mc.add_command_for_group(
        mizgid,
        if !pinned { "Pin".into() } else { "Unpin".into() },
        Some(root.clone()),
        toggle_pin_jtac,
        ArgTuple { fst: slot, snd: jtac.gid() },
    )?;

    // Bomber-mission actions are surfaced in the Actions menu (each expands to a
    // JTAC picker there), not here -- keeps the JTAC menu focused on targeting.
    // `call_bomber` is still used by that Actions entry and the `-bomber` chat cmd.
    Ok(())
}

/// Expand one location into the JTACs standing on it.
///
/// `pnt` is the exact text of the entry that was clicked, passed along rather
/// than rebuilt here: the label carries a JTAC count that may already have
/// changed by the time the click lands, and the removal has to match the
/// command that is actually on the menu or the entry is left behind.
///
/// Building a JTAC's full menu runs to about seventy DCS calls, so this stays
/// lazy -- which means DCS closes the F10 menu on the click, exactly as it does
/// for any command. Players read that as the menu breaking ("I click a jtac and
/// the menu disappears, no other menu opens"), so say plainly what happened and
/// where the new submenu is.
fn add_jtacs_by_location(
    lua: MizLua,
    arg: ArgPent<Ucid, GroupId, ObjectiveId, GroupSubMenu, String>,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let player = ctx.db.player(&arg.fst).ok_or_else(|| anyhow!("missing player"))?;
    if let Some((slot, _)) = &player.current_slot {
        let slot = *slot;
        ctx.subscribed_jtac_menus
            .entry(slot)
            .or_default()
            .subscribed_objectives
            .insert(arg.trd);
        let mc = MissionCommands::singleton(lua)?;
        let name = ctx.db.objective(&arg.trd)?.name.clone();
        let mut cmd: Vec<String> = arg.fth.clone().into();
        cmd.push(arg.pnt.clone());
        mc.remove_command_for_group(arg.snd, cmd.into())?;
        let root = mc.add_submenu_for_group(arg.snd, name.clone(), Some(arg.fth))?;
        let mut p = Pager::new(arg.snd, root);
        let mut n = 0;
        for jtac in ctx.jtac.jtacs() {
            if jtac.side() == player.side && jtac.location().oid == arg.trd {
                let page = p.page(&mc)?;
                add_menu_for_jtac(
                    &ctx.db,
                    player.side,
                    page,
                    lua,
                    arg.snd,
                    jtac,
                    &arg.fst,
                    slot,
                    is_pinned(&ctx.subscribed_jtac_menus, slot, jtac),
                )?;
                n += 1;
            }
        }
        tell(
            ctx,
            15,
            &arg.fst,
            format_compact!(
                "{n} JTAC near {name} loaded.\nRe-open F10 and go to JTAC > {name} to work them."
            ),
        );
    }
    Ok(())
}

fn jtac_refresh_locations(lua: MizLua, arg: Ucid) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let player = ctx.db.player(&arg).ok_or_else(|| anyhow!("missing player"))?;
    if let Some((slot, _)) = player.current_slot.as_ref() {
        let slot = *slot;
        init_jtac_menu_for_slot(ctx, lua, &slot)?
    }
    Ok(())
}

fn add_jtac_locations(lua: MizLua, arg: ArgTriple<Ucid, GroupId, SlotId>) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let slot = arg.trd;
    let mc = MissionCommands::singleton(lua)?;
    let player = ctx.db.player(&arg.fst).ok_or_else(|| anyhow!("missing player"))?;
    let mut roots: SmallVec<[String; 16]> = smallvec![];
    mc.remove_command_for_group(arg.snd, vec!["JTAC>>".into()].into())?;
    let root = mc.add_submenu_for_group(arg.snd, "JTAC".into(), None)?;
    // Pinned JTACs and one entry per objective with JTACs on it -- both grow
    // with the campaign, so the whole list goes through the pager, refresh
    // included.
    let mut p = Pager::new(arg.snd, root);
    p.command(&mc, "Refresh Locations".into(), jtac_refresh_locations, arg.fst)?;
    struct JtEntry<'a> {
        jtac: &'a Jtac,
        near: String,
        oid: ObjectiveId,
        pinned: bool,
    }
    let mut jtacs: SmallVec<[JtEntry; 64]> = smallvec![];
    jtacs.extend(ctx.jtac.jtacs().filter_map(|jtac| {
        if jtac.side() != player.side {
            return None;
        }
        let (near, oid) = match ctx
            .db
            .objective(&jtac.location().oid)
            .map(|o| (o.name.clone(), o.id))
            .ok()
        {
            Some((near, oid)) => (near, oid),
            None => {
                error!("jtac near missing objective {:?}", jtac.location());
                return None;
            }
        };
        let pinned = ctx
            .subscribed_jtac_menus
            .get(&slot)
            .map(|subd| subd.pinned.contains(&jtac.gid()))
            .unwrap_or(false);
        Some(JtEntry { jtac, near, oid, pinned })
    }));
    jtacs.sort_by(|jte0, jte1| {
        use std::cmp::Ordering;
        match jte1.pinned.cmp(&jte0.pinned) {
            Ordering::Equal => jte0.near.cmp(&jte1.near),
            o => o,
        }
    });
    for jte in &jtacs {
        if jte.pinned {
            let page = p.page(&mc)?;
            add_menu_for_jtac(
                &ctx.db,
                player.side,
                page,
                lua,
                arg.snd,
                jte.jtac,
                &arg.fst,
                slot,
                jte.pinned,
            )?;
        } else if !roots.contains(&jte.near) {
            roots.push(jte.near.clone());
            // This list is PLACES, not JTACs -- one entry per objective that has
            // any. Players kept reading it as the JTAC list itself and then
            // reporting that "my drone isn't in the list", so each entry says how
            // many JTACs are waiting behind it.
            let n = jtacs.iter().filter(|o| o.oid == jte.oid).count();
            let label = String::from(format_compact!("{} ({n} JTAC)>>", jte.near));
            // The expanded list is hung off the same page this entry sits on,
            // so a location that lands on "More >>" expands there too.
            let page = p.page(&mc)?;
            mc.add_command_for_group(
                arg.snd,
                label.clone(),
                Some(page.clone()),
                add_jtacs_by_location,
                ArgPent {
                    fst: arg.fst,
                    snd: arg.snd,
                    trd: jte.oid,
                    fth: page,
                    pnt: label,
                },
            )?;
        }
    }
    Ok(())
}

pub(crate) fn init_jtac_menu_for_slot(
    ctx: &mut Context,
    lua: MizLua,
    slot: &SlotId,
) -> Result<()> {
    let ucid = match ctx.db.ephemeral.player_in_slot(slot) {
        Some(ucid) => ucid,
        None => return Ok(()),
    };
    // Callers that rebuild on a JTAC change reach every player on the side, not
    // just the ones who already have this menu, so the authorization rule is
    // checked here rather than only at slot init.
    if !ctx.db.ephemeral.cfg.rules.jtac.check(ucid) {
        return Ok(());
    }
    let si = ctx.db.ephemeral.get_slot_info(slot).context("getting slot info")?;
    let mc = MissionCommands::singleton(lua)?;
    mc.remove_command_for_group(
        si.miz_gid,
        GroupCommandItem::from(vec!["JTAC>>".into()]),
    )?;
    mc.remove_submenu_for_group(si.miz_gid, GroupSubMenu::from(vec!["JTAC".into()]))?;
    mc.add_command_for_group(
        si.miz_gid,
        "JTAC>>".into(),
        None,
        add_jtac_locations,
        ArgTriple { fst: *ucid, snd: si.miz_gid, trd: *slot },
    )?;
    Ok(())
}
