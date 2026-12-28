/*
Copyright 2026 Dillen Weerasinghe.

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

//! A blockaded strait (`BlockadeCfg`): merchant ships bound for the
//! blockader's enemy sail a lane past its coast, its coastal missile
//! batteries and fast boats go for them, and both sides' players decide how
//! it ends. Everything is read from the campaign as it stands: a battery that
//! is dead or captured does not fire, boats only come from bases the
//! blockader still holds, and with neither left the strait is open.
//!
//! The ships fly the escorting side's flag, because DCS's AI ignores neutral
//! ones. That also means anything of the blockader's in range, a warship
//! patrol or a battery already awake, engages them without being told.
//!
//! The ships live outside the campaign db, like the sea drones (`boats`);
//! their names start with `RUNNER_PREFIX`, which the birth handler leaves
//! alone. Session state: a restart starts the traffic afresh.

use super::{boats, humans};
use crate::{Context, airlife::dist, db::group::DeployKind, sea};
use anyhow::{Context as _, Result, bail};
use bfprotocols::{
    cfg::BlockadeCfg,
    db::{
        group::GroupId,
        objective::{ObjectiveId, ObjectiveKind},
    },
    stats::{Stat, StoryEventStat},
};
use chrono::{Duration, prelude::*};
use compact_str::{CompactString, format_compact};
use dcso3::{
    MizLua, String, Vector2,
    controller::{AiOption, AlarmState, AttackParams, GroundOption, GroundRoe, Task},
    group::Group,
    net::Ucid,
    unit::Unit,
};
use fxhash::FxHashMap;
use log::{info, warn};
use rand::{Rng, seq::SliceRandom, thread_rng};

pub(crate) const RUNNER_PREFIX: &str = "MERCHANT ";

/// This close to the end of the lane a ship is through.
const THROUGH_M: f64 = 3_000.;
/// How long a battery called into action is kept in DCS, and how long it has
/// to get there before the attack is dropped.
const ALERT_SECS: i64 = 600;
const ORDER_SECS: i64 = 180;
/// A player's hit counts for a sinking this long after it.
const HIT_MEMORY_SECS: i64 = 600;
const NAMES: &[&str] = &[
    "Gulf Horizon",
    "Hormuz Venture",
    "Persian Dawn",
    "Sea Pearl",
    "Arabian Star",
    "Jebel Trader",
    "Khor Fakkan",
    "Muscat Spirit",
    "Ocean Falcon",
    "Desert Rose",
    "Eastern Promise",
    "Pacific Crown",
];

#[derive(Debug)]
struct Runner {
    group: String,
    unit: String,
    label: CompactString,
    end: Vector2,
    expires: DateTime<Utc>,
    /// Seconds each player of its side has spent near it.
    escorts: FxHashMap<Ucid, i64>,
    last_hit: Option<(Ucid, DateTime<Utc>)>,
    /// Set once it first comes within reach.
    next_missile: Option<DateTime<Utc>>,
    next_boats: Option<DateTime<Utc>>,
    speed_ms: f64,
    lookout: sea::Lookout,
}

/// A battery sent after a ship: it may still be on its way into DCS.
#[derive(Debug)]
struct Strike {
    battery: GroupId,
    ship: String,
    until: DateTime<Utc>,
}

#[derive(Debug, Default)]
pub(crate) struct Blockade {
    runners: Vec<Runner>,
    strikes: Vec<Strike>,
    next_ship: Option<DateTime<Utc>>,
    seq: u32,
    /// Whether anything still closes the strait. `None` until first looked at.
    closed: Option<bool>,
    last_tick: Option<DateTime<Utc>>,
}

#[derive(Debug, Clone, Copy)]
struct Battery {
    gid: GroupId,
    oid: Option<ObjectiveId>,
    pos: Vector2,
}

pub(crate) fn is_runner(name: &str) -> bool {
    name.starts_with(RUNNER_PREFIX)
}

/// What is left of `lane` after `frac` (0..1) of its length: that point, then
/// the points still ahead.
fn remaining(lane: &[Vector2], frac: f64) -> Vec<Vector2> {
    let total: f64 = lane.windows(2).map(|w| dist(w[0], w[1])).sum();
    let mut left = total * frac.clamp(0., 1.);
    for (i, w) in lane.windows(2).enumerate() {
        let d = dist(w[0], w[1]);
        if left < d {
            let mut out = vec![w[0] + (w[1] - w[0]) * (left / d)];
            out.extend_from_slice(&lane[i + 1..]);
            return out;
        }
        left -= d;
    }
    lane.last().copied().into_iter().collect()
}

/// How close `p` is to the polyline `lane`.
fn lane_dist(lane: &[Vector2], p: Vector2) -> f64 {
    lane.windows(2)
        .map(|w| {
            let ab = w[1] - w[0];
            let len2 = ab.norm_squared();
            let t =
                if len2 > 0. { ((p - w[0]).dot(&ab) / len2).clamp(0., 1.) } else { 0. };
            dist(p, w[0] + ab * t)
        })
        .fold(f64::INFINITY, f64::min)
}

/// The bearing from `a` to `b` in words, for a warning that does not give a
/// hidden battery away.
fn compass(a: Vector2, b: Vector2) -> &'static str {
    const NAMES: [&str; 8] = [
        "north",
        "north-east",
        "east",
        "south-east",
        "south",
        "south-west",
        "west",
        "north-west",
    ];
    let d = b - a;
    let deg = d.y.atan2(d.x).to_degrees().rem_euclid(360.);
    NAMES[((deg + 22.5) / 45.) as usize % 8]
}

fn jittered(secs: f64) -> Duration {
    Duration::seconds((secs * thread_rng().gen_range(0.7..1.3)) as i64)
}

/// The blockader's live coastal batteries.
fn batteries(ctx: &Context, cfg: &BlockadeCfg) -> Vec<Battery> {
    let db = &ctx.db;
    let Some(gids) = db.persisted.groups_by_side.get(&cfg.blockader) else {
        return vec![];
    };
    gids.into_iter()
        .filter_map(|gid| {
            let g = db.persisted.groups.get(gid)?;
            g.units.into_iter().filter_map(|u| db.persisted.units.get(u)).find(|u| {
                !u.dead
                    && cfg.battery_types.iter().any(|t| t.as_str() == u.typ.0.as_str())
            })?;
            let oid = match &g.origin {
                DeployKind::Objective { origin } => Some(*origin),
                _ => None,
            };
            Some(Battery { gid: *gid, oid, pos: db.group_center(gid).ok()? })
        })
        .collect()
}

/// The places the blockader's boats can still come from.
fn boat_bases(ctx: &Context, cfg: &BlockadeCfg) -> Vec<Vector2> {
    if !cfg.boats.enabled {
        return vec![];
    }
    ctx.db
        .objectives()
        .filter(|(_, o)| o.owner() == cfg.blockader && o.health() > 0)
        .filter(|(_, o)| {
            if cfg.boat_bases.is_empty() {
                matches!(o.kind(), ObjectiveKind::NavalBase)
            } else {
                cfg.boat_bases.iter().any(|b| b.as_str() == o.name.as_str())
            }
        })
        .map(|(_, o)| o.pos())
        .collect()
}

/// Player `shooter`'s weapon hit the merchant unit `unit`.
pub(crate) fn hit(
    ctx: &mut Context,
    unit: &str,
    shooter: Option<Ucid>,
    now: DateTime<Utc>,
) {
    if let Some(ucid) = shooter
        && let Some(r) =
            ctx.modern_war.blockade.runners.iter_mut().find(|r| r.unit.as_str() == unit)
    {
        r.last_hit = Some((ucid, now));
    }
}

fn sail(
    lua: MizLua,
    ctx: &mut Context,
    cfg: &BlockadeCfg,
    lane: &[Vector2],
    now: DateTime<Utc>,
) -> Result<()> {
    let first = ctx.modern_war.blockade.seq == 0;
    ctx.modern_war.blockade.seq += 1;
    let seq = ctx.modern_war.blockade.seq;
    let mut rng = thread_rng();
    let mut lane = lane.to_vec();
    if cfg.both_ways && rng.gen_bool(0.5) {
        lane.reverse();
    }
    // The first one is already under way, so a fresh mission has a ship to
    // look after at once.
    let path = remaining(&lane, if first { rng.gen_range(0.1..0.4) } else { 0. });
    let ship = cfg
        .ships
        .choose_weighted(&mut rng, |s| s.weight.max(1))
        .context("picking a merchant ship")?
        .clone();
    let label =
        format_compact!("MV {}", NAMES[(seq as usize - 1 + NAMES.len()) % NAMES.len()]);
    let group = format_compact!("{RUNNER_PREFIX}{seq} {label}");
    let side = cfg.blockader.opposite();
    let (path, there) = sea::merchant_stops(lua, &path, &label);
    if !there {
        bail!("the lane is not open water all the way")
    }
    boats::spawn_ship(lua, side, &group, &ship.typ, &path, ship.speed_ms)
        .with_context(|| format_compact!("spawning {label} ({})", ship.typ))?;
    let length = sea::length(&path);
    info!("blockade: {label} ({}) sailing {:.0} km", ship.typ, length / 1_000.);
    ctx.modern_war.blockade.runners.push(Runner {
        unit: String::from(format_compact!("{group}-1")),
        group: String::from(group),
        label: label.clone(),
        end: path.last().copied().unwrap_or_default(),
        expires: now + Duration::seconds((length / ship.speed_ms * 1.5) as i64 + 600),
        escorts: FxHashMap::default(),
        last_hit: None,
        next_missile: None,
        next_boats: None,
        speed_ms: ship.speed_ms,
        lookout: sea::Lookout::default(),
    });
    let msgs = ctx.db.ephemeral.msgs();
    msgs.panel_to_side(
        15,
        false,
        side,
        format_compact!("{}: {label} is making the passage. Escort it.", cfg.name),
    );
    msgs.panel_to_side(
        15,
        false,
        cfg.blockader,
        format_compact!("{}: {label} is trying to get through. Stop it.", cfg.name),
    );
    Ok(())
}

/// `r` made it: its side is paid, and so is everyone who stayed with it.
fn through(ctx: &mut Context, cfg: &BlockadeCfg, r: Runner) {
    let side = cfg.blockader.opposite();
    let escorts: Vec<Ucid> = r
        .escorts
        .iter()
        .filter(|(_, secs)| **secs >= cfg.escort_min_secs as i64)
        .map(|(u, _)| *u)
        .collect();
    info!("blockade: {} is through, {} escort(s)", r.label, escorts.len());
    if cfg.escort_points != 0 {
        for u in &escorts {
            ctx.db.adjust_points(
                u,
                cfg.escort_points,
                &format!("for escorting {}", r.label),
            );
        }
    }
    ctx.db.persisted.adjust_treasury(side, cfg.passage_treasury);
    ctx.db.ephemeral.dirty();
    ctx.db.ephemeral.msgs().panel_to_all(
        15,
        false,
        format_compact!("{}: {} got through the blockade.", cfg.name, r.label),
    );
}

/// `r` was sunk: the blockader is paid, unless its own side did it.
fn sunk(ctx: &mut Context, cfg: &BlockadeCfg, r: Runner, now: DateTime<Utc>) {
    let by = r
        .last_hit
        .filter(|(_, t)| (now - *t).num_seconds() < HIT_MEMORY_SECS)
        .and_then(|(u, _)| ctx.db.player(&u).map(|p| (u, p.name.clone(), p.side)));
    info!("blockade: {} sunk, last player hit by {by:?}", r.label);
    let own = by.as_ref().is_some_and(|(_, _, s)| *s != cfg.blockader);
    if let Some((ucid, _, _)) = &by {
        let points = if own { -cfg.friendly_fire_points } else { cfg.sink_points };
        if points != 0 {
            ctx.db.adjust_points(ucid, points, &format!("for sinking {}", r.label));
        }
    }
    if !own {
        ctx.db.persisted.adjust_treasury(cfg.blockader, cfg.sunk_treasury);
        ctx.db.ephemeral.dirty();
    }
    let who = by.map(|(_, n, _)| format_compact!(" by {n}")).unwrap_or_default();
    ctx.db.ephemeral.msgs().panel_to_all(
        20,
        true,
        format_compact!("{}: {} has been sunk{who}.", cfg.name, r.label),
    );
}

/// Give a battery that is now in DCS its target.
fn order_strike(lua: MizLua, battery: &str, ship: &str) -> Result<()> {
    let target = Group::get_by_name(lua, ship)?.id()?;
    let con = Group::get_by_name(lua, battery)?.get_controller()?;
    // the AI of a base nobody is near is switched off
    con.set_on_off(true)?;
    con.set_option(AiOption::Ground(GroundOption::AlarmState(AlarmState::Red)))?;
    con.set_option(AiOption::Ground(GroundOption::Roe(GroundRoe::OpenFire)))?;
    con.push_task(Task::AttackGroup {
        group: target,
        params: AttackParams {
            weapon_type: None,
            expend: None,
            direction: None,
            altitude: None,
            attack_qty_limit: None,
            altitude_enabled: None,
            direction_enabled: None,
            point: None,
            attack_qty: None,
            group_attack: None,
            x: None,
            y: None,
        },
    })
}

/// Batteries called up: order the ones that have arrived in DCS, forget the
/// ones that never will.
fn run_strikes(lua: MizLua, ctx: &mut Context, now: DateTime<Utc>) {
    for s in std::mem::take(&mut ctx.modern_war.blockade.strikes) {
        let Some(name) = ctx.db.persisted.groups.get(&s.battery).map(|g| g.name.clone())
        else {
            continue;
        };
        match order_strike(lua, name.as_str(), s.ship.as_str()) {
            Ok(()) => info!("blockade: battery {name} ordered to fire on {}", s.ship),
            Err(e) if now >= s.until => {
                warn!("blockade: battery {name} never fired on {}: {e:?}", s.ship)
            }
            Err(_) => ctx.modern_war.blockade.strikes.push(s),
        }
    }
}

/// Tell everyone when the last battery and boat base are gone, or one is back.
fn announce_state(
    ctx: &mut Context,
    cfg: &BlockadeCfg,
    closed: bool,
    now: DateTime<Utc>,
) {
    let was = ctx.modern_war.blockade.closed.replace(closed);
    if was == Some(closed) {
        return;
    }
    info!("blockade: {} is {}", cfg.name, if closed { "closed" } else { "open" });
    if was.is_none() {
        return;
    }
    let msg = if closed {
        format_compact!(
            "{} is closed again: {} can reach the shipping lane.",
            cfg.name,
            cfg.blockader
        )
    } else {
        format_compact!(
            "{} is open: {} has no coastal battery or boat base left in reach of the lane.",
            cfg.name,
            cfg.blockader
        )
    };
    ctx.db.ephemeral.msgs().panel_to_all(20, true, msg.clone());
    ctx.db.ephemeral.stat(Stat::StoryEvent(state_event(cfg, closed, &msg, now)));
}

/// The strait opening or closing, for the dashboard's war diary and Discord:
/// it goes out with the campaign's story events. `side` is who it is bad for.
fn state_event(
    cfg: &BlockadeCfg,
    closed: bool,
    msg: &str,
    now: DateTime<Utc>,
) -> StoryEventStat {
    let state = if closed { "closed again" } else { "open" };
    StoryEventStat {
        id: if closed { "blockade_closed" } else { "blockade_open" }.into(),
        time: now,
        title: format_compact!("{} is {state}", cfg.name).as_str().into(),
        text: msg.into(),
        caused_by: vec![],
        side: Some(if closed { cfg.blockader.opposite() } else { cfg.blockader }),
        effects: vec![],
    }
}

pub(crate) fn tick(
    lua: MizLua,
    ctx: &mut Context,
    cfg: &BlockadeCfg,
    now: DateTime<Utc>,
) {
    let elapsed = ctx
        .modern_war
        .blockade
        .last_tick
        .replace(now)
        .map(|t| (now - t).num_seconds().clamp(0, 60))
        .unwrap_or(0);
    let lane: Vec<Vector2> = cfg.lane.iter().map(|(x, y)| Vector2::new(*x, *y)).collect();
    let side = cfg.blockader.opposite();
    let guns: Vec<Battery> = batteries(ctx, cfg)
        .into_iter()
        .filter(|b| lane_dist(&lane, b.pos) <= cfg.missile_range_m)
        .collect();
    let bases: Vec<Vector2> = boat_bases(ctx, cfg)
        .into_iter()
        .filter(|b| lane_dist(&lane, *b) <= cfg.boats.max_range_m)
        .collect();
    let closed = !(guns.is_empty() && bases.is_empty());
    announce_state(ctx, cfg, closed, now);
    run_strikes(lua, ctx, now);

    let active = humans(ctx) > 0 || cfg.run_when_empty;
    let friends: Vec<(Ucid, Vector2)> = ctx
        .db
        .instanced_players()
        .filter(|(_, p, i)| p.side == side && i.in_air)
        .map(|(u, _, i)| (*u, Vector2::new(i.position.p.x, i.position.p.z)))
        .collect();
    for mut r in std::mem::take(&mut ctx.modern_war.blockade.runners) {
        let group = Group::get_by_name(lua, r.group.as_str()).ok();
        let afloat = Unit::get_by_name(lua, r.unit.as_str())
            .and_then(|u| u.get_life())
            .is_ok_and(|life| life >= 1.);
        let pos = boats::unit_pos(lua, r.unit.as_str());
        let (Some(group), true, Some(pos)) = (group, afloat, pos) else {
            sunk(ctx, cfg, r, now);
            continue;
        };
        if dist(pos, r.end) <= THROUGH_M {
            let _ = group.destroy();
            through(ctx, cfg, r);
            continue;
        }
        if now >= r.expires {
            warn!("blockade: {} is stuck, removed", r.label);
            let _ = group.destroy();
            continue;
        }
        if let Some(times @ 1..=3) = r.lookout.stuck(pos, now) {
            // Aground or pushed off her course: go on from here. One stopped
            // by damage stays where she is until she sinks or time is up.
            info!(
                "blockade: {} has stopped at ({:.0}, {:.0}), new course no. {times}",
                r.label, pos.x, pos.y
            );
            if let Some(p) = sea::merchant_route(lua, pos, r.end)
                && let Err(e) = group
                    .get_controller()
                    .and_then(|c| c.set_task(sea::sail_task(&p, r.speed_ms)))
            {
                warn!("blockade: {}: no new course: {e:?}", r.label);
            }
        }
        for (u, _) in friends.iter().filter(|(_, p)| dist(*p, pos) <= cfg.escort_radius_m)
        {
            *r.escorts.entry(*u).or_default() += elapsed;
        }
        if active {
            let mut near: Vec<&Battery> =
                guns.iter().filter(|b| dist(b.pos, pos) <= cfg.missile_range_m).collect();
            near.sort_by(|a, b| dist(a.pos, pos).total_cmp(&dist(b.pos, pos)));
            near.truncate(3);
            let every = cfg.missile_interval_secs as f64;
            if let Some(b) = near.choose(&mut thread_rng()) {
                // the first shot comes some way into the danger zone
                let due =
                    *r.next_missile.get_or_insert_with(|| now + jittered(every / 3.));
                if now >= due {
                    r.next_missile = Some(now + jittered(every));
                    if let Some(oid) = b.oid {
                        ctx.db
                            .ephemeral
                            .on_alert
                            .insert(oid, now + Duration::seconds(ALERT_SECS));
                    }
                    ctx.modern_war.blockade.strikes.push(Strike {
                        battery: b.gid,
                        ship: r.group.clone(),
                        until: now + Duration::seconds(ORDER_SECS),
                    });
                    let msgs = ctx.db.ephemeral.msgs();
                    msgs.panel_to_side(
                        15,
                        true,
                        side,
                        format_compact!(
                            "A coastal battery is targeting {}: bearing {} of the ship, about {:.0} km.",
                            r.label,
                            compass(pos, b.pos),
                            (dist(pos, b.pos) / 10_000.).round().max(1.) * 10.
                        ),
                    );
                    msgs.panel_to_side(
                        15,
                        false,
                        cfg.blockader,
                        format_compact!(
                            "Coastal battery ordered to fire on {}.",
                            r.label
                        ),
                    );
                }
            }
            let mut near: Vec<Vector2> = bases
                .iter()
                .copied()
                .filter(|b| dist(*b, pos) <= cfg.boats.max_range_m)
                .collect();
            near.sort_by(|a, b| dist(*a, pos).total_cmp(&dist(*b, pos)));
            let every = cfg.boat_interval_secs as f64;
            if !near.is_empty()
                && now >= *r.next_boats.get_or_insert_with(|| now + jittered(every / 3.))
            {
                r.next_boats = Some(now + jittered(every));
                let course =
                    near.iter().find_map(|b| boats::course(lua, &cfg.boats, *b, pos));
                match course {
                    Some(course) => {
                        boats::launch(
                            lua,
                            ctx,
                            &cfg.boats,
                            cfg.blockader,
                            r.unit.clone(),
                            String::from(r.label.as_str()),
                            &course,
                            true,
                            now,
                        );
                    }
                    None => info!("blockade: no boat base has open water to {}", r.label),
                }
            }
        }
        ctx.modern_war.blockade.runners.push(r);
    }

    if !active || ctx.modern_war.blockade.runners.len() >= cfg.max_ships as usize {
        return;
    }
    if ctx.modern_war.blockade.next_ship.is_none_or(|t| now >= t) {
        let factor = if closed { 1. } else { cfg.open_interval_factor };
        ctx.modern_war.blockade.next_ship =
            Some(now + jittered(cfg.ship_interval_secs as f64 * factor));
        if let Err(e) = sail(lua, ctx, cfg, &lane, now) {
            warn!("blockade: no merchant sailed: {e:?}");
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use dcso3::coalition::Side;

    fn v(x: f64, y: f64) -> Vector2 {
        Vector2::new(x, y)
    }

    #[test]
    fn a_ship_under_way_has_the_rest_of_the_lane_ahead() {
        let lane = [v(0., 0.), v(100., 0.), v(100., 100.)];
        assert_eq!(remaining(&lane, 0.), lane.to_vec());
        assert_eq!(remaining(&lane, 0.25), vec![v(50., 0.), v(100., 0.), v(100., 100.)]);
        assert_eq!(remaining(&lane, 0.75), vec![v(100., 50.), v(100., 100.)]);
        assert_eq!(remaining(&lane, 1.), vec![v(100., 100.)]);
    }

    #[test]
    fn reach_is_measured_to_the_lane_not_its_corners() {
        let lane = [v(0., 0.), v(100., 0.)];
        assert_eq!(lane_dist(&lane, v(50., 30.)), 30.);
        assert_eq!(lane_dist(&lane, v(-40., 30.)), 50.);
    }

    #[test]
    fn a_warning_names_the_side_the_battery_is_on() {
        // DCS: x is north, y is east
        assert_eq!(compass(v(0., 0.), v(10., 0.)), "north");
        assert_eq!(compass(v(0., 0.), v(0., 10.)), "east");
        assert_eq!(compass(v(0., 0.), v(-10., -10.)), "south-west");
        assert_eq!(compass(v(0., 0.), v(10., -1.)), "north");
    }

    #[test]
    fn the_strait_opening_is_a_loss_for_the_side_that_closed_it() {
        let cfg: BlockadeCfg = serde_json::from_value(serde_json::json!({
            "name": "The Strait of Hormuz",
            "blockader": "Red",
            "lane": [],
        }))
        .unwrap();
        let e = state_event(&cfg, false, "It is open.", Utc::now());
        assert_eq!(
            (e.side, e.title.as_str()),
            (Some(Side::Red), "The Strait of Hormuz is open")
        );
        let e = state_event(&cfg, true, "It is closed.", Utc::now());
        assert_eq!(e.side, Some(Side::Blue));
        assert_eq!(
            (e.id.as_str(), e.text.as_str()),
            ("blockade_closed", "It is closed.")
        );
    }

    #[test]
    fn merchants_are_left_alone_at_birth() {
        let unit = format!("{RUNNER_PREFIX}3 MV Sea Pearl-1");
        assert!(super::super::is_unmanaged(&unit));
        assert!(is_runner(&unit) && !is_runner("USV 3-1"));
        assert!(!crate::airlife::is_civil(&unit));
    }
}
