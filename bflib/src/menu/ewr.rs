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

use super::slot_for_group;
use crate::{
    Context,
    ewr::{self, EwrUnits},
};
use anyhow::{Context as ErrContext, Result};
use compact_str::{CompactString, format_compact};
use dcso3::{
    MizLua, Vector2, env::miz::GroupId, mission_commands::MissionCommands, net::Ucid,
};
use std::fmt::Write;

// ─── Shared report-building logic ──────────────────────────────────────────
// Used by both the F10 menu closures below and the cockpit-UI RPC handlers
// in bflib/src/admin.rs (AdminCommand::Ewr*), so the two UIs can never drift
// out of sync with each other.

pub(crate) fn ewr_toggle_for(ctx: &mut Context, ucid: &Ucid) -> bool {
    ctx.ewr.toggle(ucid)
}

pub(crate) fn ewr_set_units_for(ctx: &mut Context, ucid: &Ucid, imperial: bool) {
    ctx.ewr.set_units(ucid, if imperial { EwrUnits::Imperial } else { EwrUnits::Metric });
}

/// Set the player's EWR/GCI threat radius (0 = automatic). Returns the
/// radius now in force (`None` = automatic).
pub(crate) fn ewr_set_radius_for(ctx: &mut Context, ucid: &Ucid, nm: u16) -> Option<u16> {
    ctx.db.set_threat_radius(ucid, Some(nm))
}

/// "20 nm" or "automatic", for replies.
pub(crate) fn radius_label(nm: Option<u16>) -> CompactString {
    match nm {
        Some(n) => format_compact!("{n} nm"),
        None => "automatic".into(),
    }
}

/// What a player is told after changing the radius.
pub(crate) fn radius_reply(nm: Option<u16>) -> CompactString {
    match nm {
        Some(n) => format_compact!(
            "Threat radius {n} nm: EWR reports and GCI calls you did not ask for only cover hostile air inside {n} nm"
        ),
        None => format_compact!(
            "Threat radius automatic: about 25-30 nm for fighters with radar missiles, more when they close fast, 15 nm for the rest"
        ),
    }
}

pub(crate) fn build_braa_report(
    ctx: &mut Context,
    ucid: &Ucid,
    friendly: bool,
) -> CompactString {
    let mut report =
        format_compact!("{} BRAA\n", if friendly { "Friendlies" } else { "Bandits" });
    let mode = ctx.db.ephemeral.cfg.ewr_mode;
    let delay = ctx.db.ephemeral.cfg.ewr_delay;
    let max_nm = ctx.db.ephemeral.cfg.ewr_threat_max_nm as f64;
    if let Some(player) = ctx.db.player(ucid)
        && let Some((_, Some(inst))) = &player.current_slot
    {
        let contacts = ctx.ewr.where_chicken(
            &ctx.db,
            ctx.db.ephemeral.now(),
            friendly,
            true,
            ucid,
            player,
            inst,
            mode,
            delay,
            max_nm,
        );
        let _ = writeln!(report, "{}", ewr::HEADER);
        for braa in contacts {
            let _ = writeln!(report, "{braa}");
        }
    }
    report
}

pub(crate) fn build_ground_intel_report(ctx: &mut Context, ucid: &Ucid) -> CompactString {
    let mut report = format_compact!("Ground Intel\n");
    if let Some(player) = ctx.db.player(ucid) {
        let side = player.side;
        if let Some((_, Some(inst))) = &player.current_slot {
            let pos = Vector2::new(inst.position.p.x, inst.position.p.z);
            let lines = ctx.ewr.intel_picture(side, pos, &ctx.db.ephemeral.intel_db);
            for line in lines {
                let _ = writeln!(report, "{line}");
            }
        } else {
            let _ = write!(report, "Not in a slot");
        }
    }
    report
}

// ─── F10 menu glue ──────────────────────────────────────────────────────────

fn toggle_ewr(lua: MizLua, gid: GroupId) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        let st = if ewr_toggle_for(ctx, &ucid) { "enabled" } else { "disabled" };
        ctx.db.ephemeral.msgs().panel_to_group(
            5,
            false,
            gid,
            format_compact!("ewr reports are {st}"),
        )
    }
    Ok(())
}

fn ewr_report(lua: MizLua, gid: GroupId) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        let report = build_braa_report(ctx, &ucid, false);
        ctx.db.ephemeral.msgs().panel_to_group(10, false, gid, report);
    }
    Ok(())
}

fn friendly_ewr_report(lua: MizLua, gid: GroupId) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        let report = build_braa_report(ctx, &ucid, true);
        ctx.db.ephemeral.msgs().panel_to_group(10, false, gid, report);
    }
    Ok(())
}

fn ewr_units_imperial(lua: MizLua, gid: GroupId) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        ewr_set_units_for(ctx, &ucid, true);
        ctx.db.ephemeral.msgs().panel_to_group(
            5,
            false,
            gid,
            "EWR units are now Imperial",
        );
    }
    Ok(())
}

fn ewr_units_metric(lua: MizLua, gid: GroupId) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        ewr_set_units_for(ctx, &ucid, false);
        ctx.db.ephemeral.msgs().panel_to_group(5, false, gid, "EWR units are now Metric");
    }
    Ok(())
}

fn gci_toggle(lua: MizLua, gid: GroupId) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        let st = if ctx.ewr.gci_toggle(&ucid) { "enabled" } else { "disabled" };
        ctx.db.ephemeral.msgs().panel_to_group(
            5,
            false,
            gid,
            format_compact!("GCI voice calls are {st}"),
        );
    }
    Ok(())
}

/// Unprompted calls on/off. Distinct from `gci_toggle`, which removes the
/// player from the controller's picture altogether: with auto off the
/// controller still answers a request, it just never speaks first.
fn gci_toggle_auto(lua: MizLua, gid: GroupId) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        let on = ctx.ewr.gci_toggle_auto(&ucid);
        let msg = if on {
            "GCI will call you unprompted (threats, new groups, picture)"
        } else {
            "GCI will stay quiet unless you call — key up and ask for a bogey dope or picture"
        };
        ctx.db.ephemeral.msgs().panel_to_group(8, false, gid, format_compact!("{msg}"));
    }
    Ok(())
}

fn gci_units_set(
    lua: MizLua,
    gid: GroupId,
    units: Option<crate::ewr::EwrUnits>,
    label: &str,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        ctx.ewr.gci_set_units(&ucid, units);
        ctx.db.ephemeral.msgs().panel_to_group(
            5,
            false,
            gid,
            format_compact!("GCI calls will use {label} units"),
        );
    }
    Ok(())
}

fn gci_units_imperial(lua: MizLua, gid: GroupId) -> Result<()> {
    gci_units_set(lua, gid, Some(crate::ewr::EwrUnits::Imperial), "imperial")
}

fn gci_units_metric(lua: MizLua, gid: GroupId) -> Result<()> {
    gci_units_set(lua, gid, Some(crate::ewr::EwrUnits::Metric), "metric")
}

fn gci_units_auto(lua: MizLua, gid: GroupId) -> Result<()> {
    gci_units_set(lua, gid, None, "the server default")
}

fn gci_ref_set(
    lua: MizLua,
    gid: GroupId,
    refmode: Option<u8>,
    label: &str,
) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        ctx.ewr.gci_set_reference(&ucid, refmode);
        ctx.db.ephemeral.msgs().panel_to_group(
            5,
            false,
            gid,
            format_compact!("GCI calls will use {label}"),
        );
    }
    Ok(())
}

fn gci_ref_braa(lua: MizLua, gid: GroupId) -> Result<()> {
    gci_ref_set(lua, gid, Some(0), "BRAA from your aircraft")
}

fn gci_ref_bullseye(lua: MizLua, gid: GroupId) -> Result<()> {
    gci_ref_set(lua, gid, Some(1), "bullseye reference")
}

fn gci_ref_clock(lua: MizLua, gid: GroupId) -> Result<()> {
    gci_ref_set(lua, gid, Some(2), "clock position")
}

fn radius_set(lua: MizLua, gid: GroupId, nm: u16) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        let set = ewr_set_radius_for(ctx, &ucid, nm);
        ctx.db.ephemeral.msgs().panel_to_group(8, false, gid, radius_reply(set));
    }
    Ok(())
}

fn radius_10(lua: MizLua, gid: GroupId) -> Result<()> {
    radius_set(lua, gid, 10)
}

fn radius_20(lua: MizLua, gid: GroupId) -> Result<()> {
    radius_set(lua, gid, 20)
}

fn radius_30(lua: MizLua, gid: GroupId) -> Result<()> {
    radius_set(lua, gid, 30)
}

fn radius_40(lua: MizLua, gid: GroupId) -> Result<()> {
    radius_set(lua, gid, 40)
}

fn radius_60(lua: MizLua, gid: GroupId) -> Result<()> {
    radius_set(lua, gid, 60)
}

fn radius_auto(lua: MizLua, gid: GroupId) -> Result<()> {
    radius_set(lua, gid, 0)
}

fn ground_intel_report(lua: MizLua, gid: GroupId) -> Result<()> {
    let mut entered = crate::Entered::enter(lua)?;
    let ctx = &mut *entered;
    let (_, slot) = slot_for_group(lua, ctx, &gid).context("getting slot for group")?;
    if let Some(ucid) = ctx.db.ephemeral.player_in_slot(&slot).copied() {
        let report = build_ground_intel_report(ctx, &ucid);
        ctx.db.ephemeral.msgs().panel_to_group(15, false, gid, report);
    }
    Ok(())
}

pub(super) fn add_ewr_menu_for_group(mc: &MissionCommands, group: GroupId) -> Result<()> {
    use super::Pager;
    let root = mc.add_submenu_for_group(group, "GCI/EWR".into(), None)?;

    // Both levels are paged: the root is already near DCS's 10-entry cap and
    // gains entries as features land, and the GCI submenu likewise.
    let mut p = Pager::new(group, root.clone());
    p.command(mc, "Report".into(), ewr_report, group)?;
    p.command(mc, "Toggle".into(), toggle_ewr, group)?;
    p.command(mc, "Friendly Report".into(), friendly_ewr_report, group)?;
    p.command(mc, "Units to Imperial".into(), ewr_units_imperial, group)?;
    p.command(mc, "Units to Metric".into(), ewr_units_metric, group)?;
    p.command(mc, "Ground Intel".into(), ground_intel_report, group)?;

    // Applies to both the text reports and the voice GCI's unprompted calls.
    let radius = p.submenu(mc, "Threat Radius".into())?;
    let mut r = Pager::new(group, radius);
    r.command(mc, "Automatic".into(), radius_auto, group)?;
    r.command(mc, "10 nm".into(), radius_10, group)?;
    r.command(mc, "20 nm".into(), radius_20, group)?;
    r.command(mc, "30 nm".into(), radius_30, group)?;
    r.command(mc, "40 nm".into(), radius_40, group)?;
    r.command(mc, "60 nm".into(), radius_60, group)?;

    let gci = p.submenu(mc, "GCI Voice".into())?;
    let mut g = Pager::new(group, gci);
    g.command(mc, "Toggle GCI Calls".into(), gci_toggle, group)?;
    g.command(mc, "Toggle Auto Callouts".into(), gci_toggle_auto, group)?;
    g.command(mc, "Units: Imperial".into(), gci_units_imperial, group)?;
    g.command(mc, "Units: Metric".into(), gci_units_metric, group)?;
    g.command(mc, "Units: Server Default".into(), gci_units_auto, group)?;
    g.command(mc, "Reference: BRAA".into(), gci_ref_braa, group)?;
    g.command(mc, "Reference: Bullseye".into(), gci_ref_bullseye, group)?;
    g.command(mc, "Reference: Clock".into(), gci_ref_clock, group)?;
    Ok(())
}
