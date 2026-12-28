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

//! Naval patrols (`Cfg::naval_patrols`): warship groups sailing fixed loops
//! for whoever holds their naval base.
//!
//! Each patrol is session state: a restart drops the ships (`EventSpawn`) and
//! the next tick puts them back to sea. A patrol that is sunk is replaced
//! `respawn_minutes` later; one whose base changes hands is withdrawn and
//! the new owner's ships sail the same loop.

use crate::{Context, airlife::alive, sea};
use bfprotocols::{
    cfg::NavalPatrol,
    db::{group::GroupId, objective::ObjectiveId},
};
use chrono::{Duration, prelude::*};
use compact_str::format_compact;
use dcso3::{MizLua, Vector2, coalition::Side, group::Group};
use fxhash::FxHashMap;
use log::{info, warn};

/// How often patrols are looked after.
const TICK_SECS: i64 = 30;
/// A patrol this close to the end of its loop starts the next lap.
const LAP_DONE_M: f64 = 2_000.;
/// It doesn't count as finishing a lap this soon after starting one: it
/// starts at the point it also finishes at.
const LAP_MIN_SECS: i64 = 600;

#[derive(Debug)]
struct Patrol {
    gid: GroupId,
    side: Side,
    /// The loop it was given, in open water; it starts and ends at path[0].
    path: Vec<Vector2>,
    lap_started: DateTime<Utc>,
    lookout: sea::Lookout,
}

#[derive(Debug, Default)]
pub(crate) struct NavalPatrols {
    /// By the patrol's name.
    at_sea: FxHashMap<dcso3::String, Patrol>,
    /// When each patrol may next put to sea: after a sinking, a failed
    /// spawn, or a change of owner.
    next_sail: FxHashMap<dcso3::String, DateTime<Utc>>,
    last_tick: Option<DateTime<Utc>>,
}

/// The owner of the patrol's naval base, and the base, if it exists.
fn base_owner(ctx: &Context, p: &NavalPatrol) -> Option<(ObjectiveId, Side)> {
    ctx.db
        .objectives()
        .find(|(_, o)| o.name.as_str() == p.base.as_str())
        .map(|(id, o)| (*id, o.owner()))
}

/// The loop as sailed: the route, back to its start.
fn lap(route: &[(f64, f64)]) -> Vec<Vector2> {
    let mut v: Vec<Vector2> = route.iter().map(|(x, y)| Vector2::new(*x, *y)).collect();
    if let Some(first) = v.first().copied() {
        v.push(first);
    }
    v
}

pub(crate) fn tick(lua: MizLua, ctx: &mut Context, now: DateTime<Utc>) {
    let Some(cfg) = ctx.db.ephemeral.cfg.naval_patrols.clone().filter(|c| c.enabled)
    else {
        // switched off: anything at sea goes home
        let gone: Vec<GroupId> = ctx.naval.at_sea.drain().map(|(_, p)| p.gid).collect();
        for gid in gone {
            let _ = ctx.db.delete_group(&gid);
        }
        return;
    };
    if ctx.naval.last_tick.is_some_and(|t| (now - t).num_seconds() < TICK_SECS) {
        return;
    }
    ctx.naval.last_tick = Some(now);
    let respawn = Duration::minutes(cfg.respawn_minutes as i64);
    for p in &cfg.patrols {
        let owner = base_owner(ctx, p);
        // what is at sea: still afloat, and still the owner's?
        if let Some(cur) = ctx.naval.at_sea.get(&p.name) {
            let gid = cur.gid;
            if !alive(ctx, &gid) {
                let side = cur.side;
                ctx.naval.at_sea.remove(&p.name);
                let _ = ctx.db.delete_group(&gid);
                ctx.naval.next_sail.insert(p.name.clone(), now + respawn);
                info!("[NAVAL_PATROL] {} ({side:?}) sunk", p.name);
                ctx.db.ephemeral.msgs().panel_to_side(
                    15,
                    false,
                    side,
                    format_compact!(
                        "Our naval patrol {} has been sunk. A replacement sails in {} min.",
                        p.name,
                        cfg.respawn_minutes
                    ),
                );
                continue;
            }
            if owner.map(|(_, s)| s) != Some(cur.side) {
                // the base changed hands: these ships are withdrawn
                info!(
                    "[NAVAL_PATROL] {}: base lost by {:?}, withdrawn",
                    p.name, cur.side
                );
                ctx.naval.at_sea.remove(&p.name);
                let _ = ctx.db.delete_group(&gid);
            } else {
                next_lap(lua, ctx, p, now);
                continue;
            }
        }
        // nothing at sea: sail one if the base has an owner with ships for it
        let Some((base, side)) = owner else { continue };
        if side == Side::Neutral {
            continue;
        }
        let Some(template) = p.templates.get(&side) else { continue };
        if ctx.naval.next_sail.get(&p.name).is_some_and(|t| now < *t) {
            continue;
        }
        let what = format!("naval patrol {}", p.name);
        match ctx.db.spawn_ships_on_path(
            lua,
            &ctx.idx,
            side,
            template.as_str(),
            base,
            &lap(&p.route),
            p.speed_kph,
            &what,
        ) {
            Ok((gid, path)) => {
                info!("[NAVAL_PATROL] {} ({side:?}) at sea with {template}", p.name);
                ctx.naval.next_sail.remove(&p.name);
                ctx.naval.at_sea.insert(
                    p.name.clone(),
                    Patrol {
                        gid,
                        side,
                        path,
                        lap_started: now,
                        lookout: sea::Lookout::default(),
                    },
                );
            }
            Err(e) => {
                warn!("[NAVAL_PATROL] {} could not sail {template}: {e:?}", p.name);
                ctx.naval.next_sail.insert(p.name.clone(), now + respawn);
            }
        }
    }
}

/// What is left of the loop `path` for ships at `at`: from the end of the
/// leg they are nearest to.
fn rest_of(path: &[Vector2], at: Vector2) -> &[Vector2] {
    let off = |w: &[Vector2]| {
        let d = w[1] - w[0];
        let len2 = d.norm_squared();
        let t = if len2 > 0. { ((at - w[0]).dot(&d) / len2).clamp(0., 1.) } else { 0. };
        (at - (w[0] + d * t)).norm()
    };
    let leg = path
        .windows(2)
        .enumerate()
        .min_by(|(_, a), (_, b)| off(a).total_cmp(&off(b)))
        .map_or(0, |(i, _)| i);
    &path[(leg + 1).min(path.len())..]
}

/// Back at the start of the loop: go round again. Stopped on the way: carry
/// on from there by a new course, and if that doesn't free them, sail a new
/// patrol instead.
fn next_lap(lua: MizLua, ctx: &mut Context, p: &NavalPatrol, now: DateTime<Utc>) {
    let Some(cur) = ctx.naval.at_sea.get_mut(&p.name) else { return };
    let gid = cur.gid;
    let Some(name) = ctx.db.persisted.groups.get(&gid).map(|g| g.name.clone()) else {
        return;
    };
    let Some(end) = cur.path.last().copied() else { return };
    let Ok(ships) = Group::get_by_name(lua, name.as_str()) else { return };
    let Ok(at) = ships.get_unit(1).and_then(|u| u.get_point()) else { return };
    let at = Vector2::new(at.x, at.z);
    let lapped = (now - cur.lap_started).num_seconds() >= LAP_MIN_SECS
        && (at - end).norm() <= LAP_DONE_M;
    let ahead = if lapped {
        cur.lookout.clear();
        &cur.path[..]
    } else {
        match cur.lookout.stuck(at, now) {
            None => return,
            Some(1 | 2) => rest_of(&cur.path, at),
            Some(_) => {
                warn!(
                    "[NAVAL_PATROL] {} is stuck at ({:.0}, {:.0}), replaced",
                    p.name, at.x, at.y
                );
                ctx.naval.at_sea.remove(&p.name);
                let _ = ctx.db.delete_group(&gid);
                return;
            }
        }
    };
    let stops: Vec<Vector2> = std::iter::once(at).chain(ahead.iter().copied()).collect();
    let (course, _) = sea::route_stops(lua, &stops, sea::SHIP_ROOM_M, p.name.as_str());
    if course.len() < 2 {
        return;
    }
    let sent = ships
        .get_controller()
        .and_then(|c| c.set_task(sea::sail_task(&course, p.speed_kph / 3.6)));
    match sent {
        Ok(()) if lapped => cur.lap_started = now,
        Ok(()) => info!(
            "[NAVAL_PATROL] {} had stopped at ({:.0}, {:.0}), given a new course",
            p.name, at.x, at.y
        ),
        Err(e) => warn!("[NAVAL_PATROL] {}: no new course: {e:?}", p.name),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_lap_closes_on_its_start() {
        let l = lap(&[(0., 0.), (1_000., 0.), (1_000., 1_000.)]);
        assert_eq!(l.len(), 4);
        assert_eq!(l[0], l[3]);
    }

    #[test]
    fn a_patrol_carries_on_from_the_leg_it_is_on() {
        let l = lap(&[(0., 0.), (9_000., 0.), (9_000., 9_000.)]);
        assert_eq!(rest_of(&l, Vector2::new(4_000., 100.)), &l[1..]);
        assert_eq!(rest_of(&l, Vector2::new(8_900., 5_000.)), &l[2..]);
        assert_eq!(rest_of(&l, Vector2::new(4_000., 4_200.)), &l[3..]);
    }
}
