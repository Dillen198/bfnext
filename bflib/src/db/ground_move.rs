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

//! Move orders for ground groups outside a formation: crate-built and
//! command-map platoons, and troops.
//!
//! A Move used to hand DCS the whole road to the point in one task, up to
//! 80-odd "On Road" waypoints, with an "engage ground units within 2 km"
//! task on the first. Then nothing watched it. Blue platoons stopped less
//! than a mile out (Discord, 3 December): DCS's road planner gives up on a
//! route that long ("CREATING PATH MAKES TOO LONG" in dcs.log), and the
//! engage task halts a group to shoot at whatever it sees, whatever its
//! alarm state.
//!
//! Now the route is kept here and handed to DCS a leg at a time (`LEG_M`,
//! as the formations do), the next leg before the group reaches the end of
//! the last. The group returns fire only while it drives (air defence keeps
//! weapons free) and opens fire when it gets there. A group that hasn't
//! moved in `STALL_SECS` without firing or being hit gets a fresh road
//! route from where it is, then a straight line across country, then the
//! order is dropped and the log says so. A group found well off its route
//! is being driven by someone else (Combined Arms) and is left to them.

use super::{
    Db,
    formation::{
        GROUND_FIRE_SECS, LEG_M, LEG_RENEW_M, STALL_MOVE_M, STALL_SECS, decimate,
        ground_point, leg_of, seg_dist,
    },
};
use crate::group;
use anyhow::{Context, Result, anyhow};
use bfprotocols::{cfg::UnitTag, db::group::GroupId};
use chrono::{Duration, prelude::*};
use compact_str::{CompactString, format_compact};
use dcso3::{
    LuaVec2, MizLua, Vector2,
    controller::{
        AiOption, AlarmState, GroundOption, GroundRoe, MissionPoint, Task,
        VehicleFormation,
    },
    group::Group,
    land::{Land, RoadType},
};
use log::{info, warn};
use smallvec::SmallVec;

/// The road path is kept at about this point spacing...
const PATH_SPACING_M: f64 = 200.;
/// ...and handed to DCS at about this one.
const ROUTE_SPACING_M: f64 = 2_500.;
/// Speed a Move asks for, m/s; each vehicle caps it at its own.
const MOVE_MPS: f64 = 20.;
/// Within this of the point it has arrived (`advance_actions` retires it).
pub(super) const ARRIVED_M: f64 = 100.;
/// This far from its route, a group is being driven by someone else.
const OFF_ROUTE_M: f64 = 3_000.;
/// A road this much longer than the straight line is a detour round half
/// the map: across country instead.
const ROAD_DETOUR_FACTOR: f64 = 2.5;
/// A re-routed group starts counting its attempts again once it has driven
/// this far from where it was stuck.
const RECOVERED_M: f64 = 1_000.;
/// Route points looked at to see what has been passed (`advance`).
const WINDOW: usize = 25;

fn dist(a: Vector2, b: Vector2) -> f64 {
    (a - b).norm()
}

/// A ground group's Move order in progress.
#[derive(Debug, Clone)]
pub struct MoveMission {
    /// The point it was sent to.
    pub dest: Vector2,
    /// Route points still ahead, ending at `dest`.
    pub path: Vec<Vector2>,
    /// The route point passed last (where it set out, at first).
    pub prev: Vector2,
    pub off_road: bool,
    /// The end of the leg DCS has, while more of the route is to come.
    pub leg_end: Option<Vector2>,
    /// The stall clock: where it was when it started, and when.
    pub anchor: Vector2,
    pub since: DateTime<Utc>,
    /// Re-routes so far, and where the last one found it.
    pub attempts: u8,
    pub rerouted_at: Option<Vector2>,
    /// Air defence: keeps weapons free on the move.
    pub weapons_free: bool,
}

impl MoveMission {
    /// Drop the route points behind `pos`.
    fn advance(&mut self, pos: Vector2) {
        let window = self.path.len().min(WINDOW);
        if window > 1 {
            let best = self.path[..window]
                .iter()
                .enumerate()
                .min_by(|(_, a), (_, b)| dist(**a, pos).total_cmp(&dist(**b, pos)))
                .map(|(i, _)| i)
                .unwrap_or(0);
            if best > 0 {
                self.prev = self.path[best - 1];
                self.path.drain(..best);
            }
        }
        if self.path.len() > 1 && dist(self.path[0], pos) < 250. {
            self.prev = self.path.remove(0);
        }
    }

    /// How far `pos` is from the route ahead.
    fn off_route(&self, pos: Vector2) -> f64 {
        let mut a = self.prev;
        let mut best = f64::MAX;
        for b in self.path.iter().take(WINDOW) {
            best = best.min(seg_dist(a, *b, pos));
            a = *b;
        }
        if best == f64::MAX { dist(self.prev, pos) } else { best }
    }

    fn km_to_go(&self, pos: Vector2) -> f64 {
        let mut prev = pos;
        let mut d = 0.;
        for p in &self.path {
            d += dist(prev, *p);
            prev = *p;
        }
        d / 1000.
    }
}

/// The road from `from` to `to` as route points ending at `to`, or a straight
/// line across country (`true`) when there's no sensible road.
fn plan(land: &Land, from: Vector2, to: Vector2) -> (Vec<Vector2>, bool) {
    let straight = dist(from, to);
    if let Ok(seq) = land.find_path_on_roads(RoadType::Road, LuaVec2(from), LuaVec2(to)) {
        let mut pts: Vec<Vector2> =
            seq.into_iter().filter_map(|p| p.ok()).map(|p| p.0).collect();
        if pts.len() >= 2 {
            let mut len = dist(from, pts[0]) + dist(pts[pts.len() - 1], to);
            for w in pts.windows(2) {
                len += dist(w[0], w[1]);
            }
            if len <= straight * ROAD_DETOUR_FACTOR + 2_000. {
                pts.push(to);
                return (decimate(&pts, PATH_SPACING_M), false);
            }
        }
    }
    (vec![to], true)
}

fn opt(o: GroundOption) -> Task {
    Task::WrappedOption(AiOption::Ground(o))
}

/// The DCS route from `from` along `leg`. `final_leg`: it ends at the
/// destination, where the group opens fire.
fn route(
    land: &Land,
    from: Vector2,
    leg: &[Vector2],
    final_leg: bool,
    off_road: bool,
    weapons_free: bool,
) -> Vec<MissionPoint> {
    let roe = if weapons_free { GroundRoe::WeaponFree } else { GroundRoe::ReturnFire };
    let mut start = ground_point(
        land,
        from,
        VehicleFormation::OffRoad,
        MOVE_MPS,
        // Green then Auto clears an alarm state a fight left it in.
        Task::ComboTask(vec![
            opt(GroundOption::AlarmState(AlarmState::Green)),
            opt(GroundOption::AlarmState(AlarmState::Auto)),
            opt(GroundOption::Roe(roe)),
        ]),
    );
    start.eta = Some(dcso3::Time(0.));
    start.eta_locked = Some(true);
    start.speed_locked = Some(true);
    let mut out = vec![start];
    let along =
        if off_road { VehicleFormation::OffRoad } else { VehicleFormation::OnRoad };
    let pts = decimate(leg, ROUTE_SPACING_M);
    let n = pts.len();
    for (i, p) in pts.into_iter().enumerate() {
        if i + 1 == n && final_leg {
            // Off road onto the exact point: an "On Road" end point snaps to
            // the nearest road.
            out.push(ground_point(
                land,
                p,
                VehicleFormation::OffRoad,
                MOVE_MPS,
                Task::ComboTask(vec![
                    opt(GroundOption::AlarmState(AlarmState::Red)),
                    opt(GroundOption::Roe(GroundRoe::WeaponFree)),
                ]),
            ));
        } else {
            out.push(ground_point(
                land,
                p,
                along.clone(),
                MOVE_MPS,
                Task::ComboTask(vec![]),
            ));
        }
    }
    out
}

impl Db {
    /// Send ground group `gid`, at `from`, to `to`: the route is planned
    /// here and DCS gets its first leg.
    pub(super) fn start_move(
        &mut self,
        lua: MizLua,
        gid: GroupId,
        from: Vector2,
        to: Vector2,
        now: DateTime<Utc>,
    ) -> Result<()> {
        let land = Land::singleton(lua)?;
        let (path, off_road) = plan(&land, from, to);
        let tags = &group!(self, gid)?.tags;
        let weapons_free = tags.contains(UnitTag::SAM) || tags.contains(UnitTag::AAA);
        self.ephemeral.groups_with_move_missions.insert(
            gid,
            MoveMission {
                dest: to,
                path,
                prev: from,
                off_road,
                leg_end: None,
                anchor: from,
                since: now,
                attempts: 0,
                rerouted_at: None,
                weapons_free,
            },
        );
        let res = self.issue_move_leg(lua, &land, gid, from);
        if res.is_err() {
            self.ephemeral.groups_with_move_missions.remove(&gid);
        }
        res
    }

    /// Hand DCS the next leg of `gid`'s Move, from `from`.
    fn issue_move_leg(
        &mut self,
        lua: MizLua,
        land: &Land,
        gid: GroupId,
        from: Vector2,
    ) -> Result<()> {
        let name = group!(self, gid)?.name.clone();
        let Some(m) = self.ephemeral.groups_with_move_missions.get_mut(&gid) else {
            return Ok(());
        };
        let (leg, final_leg) = leg_of(from, &m.path, LEG_M);
        m.leg_end = if final_leg { None } else { leg.last().copied() };
        let route = route(land, from, leg, final_leg, m.off_road, m.weapons_free);
        let group = Group::get_by_name(lua, &name).context("getting group")?;
        group
            .get_controller()?
            .set_task(Task::Mission { airborne: Some(false), route })?;
        Ok(())
    }

    /// Keep Move orders going: the next leg near the end of the last, and a
    /// stalled group re-routed (see the module docs).
    pub(super) fn tend_moves(&mut self, lua: MizLua, now: DateTime<Utc>) {
        let gids: SmallVec<[GroupId; 16]> =
            self.ephemeral.groups_with_move_missions.keys().copied().collect();
        if gids.is_empty() {
            return;
        }
        let land = match Land::singleton(lua) {
            Ok(l) => l,
            Err(e) => {
                warn!("[MOVE] no land singleton: {e:?}");
                return;
            }
        };
        for gid in gids {
            let Some(g) = self.persisted.groups.get(&gid) else { continue };
            let name = g.name.clone();
            let alive = g
                .units
                .into_iter()
                .any(|u| self.persisted.units.get(u).is_some_and(|u| !u.dead));
            if !alive {
                self.ephemeral.groups_with_move_missions.remove(&gid);
                continue;
            }
            let Ok(pos) = self.group_center(&gid) else { continue };
            let fired = self.ephemeral.ground_fire.get(&gid).copied();
            let fighting =
                fired.is_some_and(|t| (now - t).num_seconds() <= GROUND_FIRE_SECS);
            let Some(m) = self.ephemeral.groups_with_move_missions.get_mut(&gid) else {
                continue;
            };
            if dist(pos, m.dest) <= ARRIVED_M {
                continue;
            }
            m.advance(pos);
            let off = m.off_route(pos);
            if off > OFF_ROUTE_M {
                info!(
                    "[MOVE] {name} is {:.1} km off its route: someone else is driving it, \
                     its Move order is dropped",
                    off / 1000.
                );
                self.ephemeral.groups_with_move_missions.remove(&gid);
                continue;
            }
            if m.rerouted_at.is_some_and(|p| dist(pos, p) >= RECOVERED_M) {
                m.attempts = 0;
                m.rerouted_at = None;
            }
            let mut reissue: Option<CompactString> = None;
            if m.leg_end.is_some_and(|e| dist(e, pos) < LEG_RENEW_M) {
                m.leg_end = None;
                reissue = Some("next leg".into());
            }
            if dist(pos, m.anchor) >= STALL_MOVE_M || fighting {
                m.anchor = pos;
                m.since = now;
            } else if now - m.since >= Duration::seconds(STALL_SECS) {
                m.anchor = pos;
                m.since = now;
                m.attempts += 1;
                m.rerouted_at = Some(pos);
                let fire = match fired {
                    Some(t) => {
                        format_compact!("last fire {}s ago", (now - t).num_seconds())
                    }
                    None => "no fire".into(),
                };
                let leg = match m.leg_end {
                    Some(e) => format_compact!("leg ends {:.0} m on", dist(e, pos)),
                    None => "last leg".into(),
                };
                warn!(
                    "[MOVE] {name} has not moved in {} min, {:.1} km to go ({} route points, {leg}, {fire}, off road: {})",
                    STALL_SECS / 60,
                    m.km_to_go(pos),
                    m.path.len(),
                    m.off_road
                );
                match m.attempts {
                    1 => {
                        let (path, off_road) = plan(&land, pos, m.dest);
                        m.path = path;
                        m.off_road = off_road;
                        m.prev = pos;
                        reissue = Some(format_compact!(
                            "stuck, fresh route (off road: {off_road})"
                        ));
                    }
                    2 => {
                        m.path = vec![m.dest];
                        m.off_road = true;
                        m.prev = pos;
                        reissue = Some("stuck, straight across country".into());
                    }
                    _ => {
                        warn!("[MOVE] {name} stuck for good, its Move order is dropped");
                        self.ephemeral.groups_with_move_missions.remove(&gid);
                        continue;
                    }
                }
            }
            if let Some(why) = reissue {
                match self.issue_move_leg(lua, &land, gid, pos) {
                    Ok(()) => info!("[MOVE] {name}: {why}"),
                    Err(e) => warn!("[MOVE] {name}: {why}, but routing it failed: {e:?}"),
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn v(x: f64, y: f64) -> Vector2 {
        Vector2::new(x, y)
    }

    fn mission(path: Vec<Vector2>) -> MoveMission {
        MoveMission {
            dest: *path.last().unwrap(),
            path,
            prev: v(0., 0.),
            off_road: false,
            leg_end: None,
            anchor: v(0., 0.),
            since: Utc::now(),
            attempts: 0,
            rerouted_at: None,
            weapons_free: false,
        }
    }

    #[test]
    fn advance_drops_what_it_has_passed() {
        let mut m = mission((1..=10).map(|i| v(i as f64 * 200., 0.)).collect());
        m.advance(v(1_050., 10.));
        // 1000 was closest, everything before it is behind; then 1000 itself
        // is within 250 m and goes too.
        assert_eq!(m.path[0], v(1_200., 0.));
        assert_eq!(m.prev, v(1_000., 0.));
    }

    #[test]
    fn advance_keeps_the_destination() {
        let mut m = mission(vec![v(100., 0.)]);
        m.advance(v(90., 0.));
        assert_eq!(m.path, vec![v(100., 0.)]);
    }

    #[test]
    fn off_route_measures_from_the_road_ahead() {
        let m = mission(vec![v(1_000., 0.), v(2_000., 0.)]);
        assert!(m.off_route(v(500., 40.)) < 50.);
        assert!((m.off_route(v(1_500., 3_500.)) - 3_500.).abs() < 1.);
    }

    #[test]
    fn km_to_go_follows_the_route() {
        let m = mission(vec![v(1_000., 0.), v(1_000., 1_000.)]);
        assert!((m.km_to_go(v(0., 0.)) - 2.).abs() < 1e-9);
    }
}
