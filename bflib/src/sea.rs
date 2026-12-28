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

//! Sea routes that go round land.
//!
//! A DCS ship steams straight at its next waypoint. It doesn't steer round
//! an island or a headland: it runs into the coast and stops there for good.
//! So everything that sends a ship anywhere asks here for the points to sail:
//! convoys, patrols, carrier groups, hunter groups, merchant ships and boats.
//!
//! Nor does she sail in water too shallow for her: a warship put in 7 m never
//! moves. So shoals count as land, for ships and for boats each their own.
//!
//! The sea is looked at in `STEP_M` squares, remembered for the session (the
//! map doesn't change). A route keeps `room` metres of water on every side,
//! is found by A* when the straight line won't do, is pulled tight so ships
//! only turn where they have to, and then every leg is checked finely for
//! islands too small for the squares.

use chrono::prelude::*;
use dcso3::{
    LuaVec2, MizLua, Vector2,
    controller::{MissionPoint, PointType, Task},
    land::{Land, SurfaceType},
};
use fxhash::{FxHashMap, FxHashSet};
use log::{info, warn};
use std::{
    cell::{Cell as Cell_, RefCell},
    cmp::Reverse,
    collections::BinaryHeap,
};

/// Room a ship keeps from land where there is enough sea for it.
pub(crate) const SHIP_ROOM_M: f64 = 1_000.;
/// Room a boat keeps, and the least any ship makes do with in a narrows.
pub(crate) const BOAT_ROOM_M: f64 = 500.;
/// The least water ships, merchant ships and boats are sent through. Tried in
/// DCS in December 2026, every type the campaigns use: a CVN_72, a Moskva and
/// a Type 052C never move in 13 m and sail in 16 m, a supertanker
/// (Seawise_Giant) not even in 26 m, a speedboat goes in 3 m.
const SHIP_DEPTH_M: f64 = 16.;
const MERCHANT_DEPTH_M: f64 = 35.;
const BOAT_DEPTH_M: f64 = 3.;
/// How far astern of the lead an escort's station is at least, how far apart
/// the rows of those moved there are, and any two ships.
const ASTERN_M: f64 = 300.;
const ROW_M: f64 = 600.;
const SHIP_GAP_M: f64 = 450.;
/// Size of the squares the sea is looked at in.
const STEP_M: f64 = 500.;
/// How far along a finished leg between checks for small islands, and how far
/// to either side of it.
const FINE_STEP_M: f64 = 150.;
const FINE_SIDE_M: f64 = 200.;
/// Small islands found on one route before giving up.
const MAX_ISLANDS: usize = 40;
/// How far from land a harbour's or a badly placed point's sea may be.
const FIND_SEA_M: f64 = 30_000.;
/// Water with fewer squares than this is a lagoon or a dock, not the sea.
const OPEN_SEA_CELLS: usize = 600;
/// Most points looked at in one search.
const MAX_EXPANDED: usize = 40_000;
/// The remembered squares are dropped past this many.
const MAX_SEEN: usize = 2_000_000;

/// How many squares from either end a search looks at every one.
const END_CELLS: i32 = 30;
/// The ways on from a square.
const WAYS: [Cell; 8] =
    [(1, 0), (-1, 0), (0, 1), (0, -1), (1, 1), (1, -1), (-1, 1), (-1, -1)];

type Cell = (i32, i32);
type Seen = FxHashMap<Cell, bool>;

thread_local! {
    /// Is there water enough in the middle of each square looked at so far,
    /// for each `Keel`.
    static SEEN: [RefCell<Seen>; 3] = Default::default();
    /// Does this map know how deep its sea is. Asked once.
    static HAS_DEPTHS: Cell_<Option<bool>> = const { Cell_::new(None) };
}

/// How much water a vessel needs under her.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Keel {
    Ship,
    /// May be a supertanker.
    Merchant,
    Boat,
}

impl Keel {
    fn depth(self) -> f64 {
        match self {
            Keel::Ship => SHIP_DEPTH_M,
            Keel::Merchant => MERCHANT_DEPTH_M,
            Keel::Boat => BOAT_DEPTH_M,
        }
    }
}

fn cell(p: Vector2) -> Cell {
    ((p.x / STEP_M).round() as i32, (p.y / STEP_M).round() as i32)
}

fn at(c: Cell) -> Vector2 {
    Vector2::new(c.0 as f64 * STEP_M, c.1 as f64 * STEP_M)
}

/// The length of a route, metres.
pub(crate) fn length(path: &[Vector2]) -> f64 {
    path.windows(2).map(|w| (w[1] - w[0]).norm()).sum()
}

/// The sea as ships needing `room` squares of water all round see it.
struct Chart<'a, W: Fn(Vector2) -> bool> {
    water: &'a W,
    seen: &'a mut Seen,
    room: i32,
    clear: Seen,
    /// Squares known to be in a lagoon.
    enclosed: FxHashSet<Cell>,
}

impl<'a, W: Fn(Vector2) -> bool> Chart<'a, W> {
    fn new(water: &'a W, seen: &'a mut Seen, room_m: f64) -> Self {
        let room = (room_m / STEP_M).ceil().max(1.) as i32;
        Chart {
            water,
            seen,
            room,
            clear: Seen::default(),
            enclosed: FxHashSet::default(),
        }
    }

    fn wet(&mut self, c: Cell) -> bool {
        let water = self.water;
        *self.seen.entry(c).or_insert_with(|| water(at(c)))
    }

    /// Water at `c` and all round it.
    fn clear(&mut self, c: Cell) -> bool {
        if let Some(v) = self.clear.get(&c) {
            return *v;
        }
        let r = self.room;
        let v = (-r..=r).all(|dx| (-r..=r).all(|dy| self.wet((c.0 + dx, c.1 + dy))));
        self.clear.insert(c, v);
        v
    }

    fn leg_clear(&mut self, a: Vector2, b: Vector2) -> bool {
        let n = ((b - a).norm() / (STEP_M / 2.)).ceil().max(1.) as usize;
        (0..=n).all(|i| self.clear(cell(a + (b - a) * (i as f64 / n as f64))))
    }

    /// The first bit of land on or beside the leg `a`-`b`, looked for finely.
    fn leg_land(&self, a: Vector2, b: Vector2) -> Option<Vector2> {
        let len = (b - a).norm();
        if len < 1. {
            return None;
        }
        let dir = (b - a) / len;
        let side = Vector2::new(-dir.y, dir.x) * FINE_SIDE_M;
        let mut d = 0.;
        while d < len {
            let p = a + dir * d;
            for q in [p, p + side, p - side] {
                if !(self.water)(q) {
                    return Some(q);
                }
            }
            d += FINE_STEP_M;
        }
        (!(self.water)(b)).then_some(b)
    }

    /// Is clear square `c` part of the open sea, not a lagoon or a dock?
    fn open_sea(&mut self, c: Cell) -> bool {
        if self.enclosed.contains(&c) || !self.clear(c) {
            return false;
        }
        let mut found = FxHashSet::default();
        let mut todo = vec![c];
        found.insert(c);
        while let Some(c) = todo.pop() {
            for (dx, dy) in [(1, 0), (-1, 0), (0, 1), (0, -1)] {
                let n = (c.0 + dx, c.1 + dy);
                if self.clear(n) && found.insert(n) {
                    if found.len() >= OPEN_SEA_CELLS {
                        return true;
                    }
                    todo.push(n);
                }
            }
        }
        self.enclosed.extend(found);
        false
    }

    /// Water everywhere within `room_m` of `p`, looked for finely: the squares
    /// miss islets, and ships that put to sea here lie up to that far apart.
    fn no_islet(&self, p: Vector2, room_m: f64) -> bool {
        let n = (room_m / FINE_STEP_M).ceil() as i32;
        (-n..=n).all(|i| {
            (-n..=n).all(|j| {
                let d = Vector2::new(i as f64, j as f64) * (room_m / n as f64);
                d.norm() > room_m || (self.water)(p + d)
            })
        })
    }

    /// `p` if it is open sea with room round it, else the nearest place that
    /// is and that `ok` accepts.
    fn nearest_sea(
        &mut self,
        p: Vector2,
        ok: impl Fn(&Self, Vector2) -> bool,
    ) -> Option<Vector2> {
        let c = cell(p);
        if self.open_sea(c) && (self.water)(p) && ok(self, p) {
            return Some(p);
        }
        let r = (FIND_SEA_M / STEP_M) as i32;
        let mut rings: Vec<(i32, Cell)> = (-r..=r)
            .flat_map(|dx| (-r..=r).map(move |dy| (dx, dy)))
            .map(|(dx, dy)| (dx * dx + dy * dy, (c.0 + dx, c.1 + dy)))
            .filter(|(d, _)| *d <= r * r)
            .collect();
        rings.sort_unstable();
        rings
            .into_iter()
            .find_map(|(_, c)| (self.open_sea(c) && ok(self, at(c))).then(|| at(c)))
    }

    /// A* from `from` to `to`, both clear. Near either end, where a harbour
    /// or an inlet can be narrow, it goes square by square, and in between in
    /// strides of `stride` squares.
    fn search(
        &mut self,
        from: Vector2,
        to: Vector2,
        stride: i32,
    ) -> Option<Vec<Vector2>> {
        let start = cell(from);
        let goal = cell(to);
        // eight ways, 10 straight and 14 diagonally
        let guess = |c: Cell| {
            let (dx, dy) = ((c.0 - goal.0).abs(), (c.1 - goal.1).abs());
            // a little eager: far fewer squares looked at for a route a few
            // per cent longer, which pulling it tight mostly wins back
            (10 * dx.max(dy) + 4 * dx.min(dy)) as i64 * 6 / 5
        };
        let end = |c: Cell, r: i32| {
            [start, goal].iter().any(|e| (c.0 - e.0).abs().max((c.1 - e.1).abs()) <= r)
        };
        let mut best: FxHashMap<Cell, (i64, Cell)> = FxHashMap::default();
        let mut done: FxHashSet<Cell> = FxHashSet::default();
        let mut open = BinaryHeap::new();
        best.insert(start, (0, start));
        open.push(Reverse((guess(start), start)));
        while let Some(Reverse((_, c))) = open.pop() {
            if !done.insert(c) {
                continue;
            }
            if done.len() > MAX_EXPANDED {
                return None;
            }
            let near = (c.0 - goal.0).abs().max((c.1 - goal.1).abs()) <= 2;
            if near && self.leg_clear(at(c), to) {
                let mut path = vec![to];
                let mut c = c;
                while c != start {
                    path.push(at(c));
                    c = best[&c].1;
                }
                path.push(from);
                path.reverse();
                return Some(path);
            }
            let g = best[&c].0;
            // Long strides start and end on every `stride`th square; single
            // ones reach just far enough past the ends to meet them.
            let on_grid = c.0 % stride == 0 && c.1 % stride == 0;
            let steps = [
                (on_grid && !end(c, END_CELLS)).then_some(stride),
                end(c, END_CELLS + stride).then_some(1),
            ];
            for step in steps.into_iter().flatten() {
                for (dx, dy) in WAYS {
                    let n = (c.0 + dx * step, c.1 + dy * step);
                    if done.contains(&n) {
                        continue;
                    }
                    let cost = g + step as i64 * if dx != 0 && dy != 0 { 14 } else { 10 };
                    if best.get(&n).is_some_and(|(b, _)| *b <= cost)
                        || !(1..=step).all(|i| self.clear((c.0 + dx * i, c.1 + dy * i)))
                    {
                        continue;
                    }
                    best.insert(n, (cost, c));
                    open.push(Reverse((cost + guess(n), n)));
                }
            }
        }
        None
    }

    /// `path` without the points it can do without.
    fn pulled_tight(&mut self, path: &[Vector2]) -> Vec<Vector2> {
        let mut out = vec![path[0]];
        let mut i = 0;
        while i + 1 < path.len() {
            let mut j = i + 1;
            // looking a few points past one that is hidden: what lies behind
            // a headland's tip can be in sight again
            let mut k = i + 2;
            while k < path.len() && k <= j + 12 {
                if self.leg_clear(path[i], path[k]) {
                    j = k;
                }
                k += 1;
            }
            out.push(path[j]);
            i = j;
        }
        out
    }

    fn plan(&mut self, from: Vector2, to: Vector2) -> Option<Vec<Vector2>> {
        for _ in 0..MAX_ISLANDS {
            // A ship lying close inshore first makes for the sea, by water.
            let sea =
                self.nearest_sea(from, |s, p| s.leg_land_ahead(from, p).is_none())?;
            let to = self.nearest_sea(to, |_, _| true)?;
            let mut path = if self.leg_clear(sea, to) {
                vec![sea, to]
            } else {
                let found = [4, 1].into_iter().find_map(|s| self.search(sea, to, s))?;
                // tight from both ends: each way finds shortcuts the other misses
                let mut p = self.pulled_tight(&found);
                p.reverse();
                let mut p = self.pulled_tight(&p);
                p.reverse();
                p
            };
            let islands: Vec<Vector2> =
                path.windows(2).filter_map(|w| self.leg_land(w[0], w[1])).collect();
            if islands.is_empty() {
                if (sea - from).norm() >= 1. {
                    path.insert(0, from);
                }
                return Some(path);
            }
            // Too small for the squares: remember them as land and go again.
            for c in islands.into_iter().map(cell) {
                self.seen.insert(c, false);
                let r = self.room;
                for dx in -r..=r {
                    for dy in -r..=r {
                        self.clear.insert((c.0 + dx, c.1 + dy), false);
                    }
                }
            }
        }
        None
    }

    /// Land straight ahead between a ship at `a` and `b`. The first 300 m are
    /// let off, and so is what lies beside her: she may be lying at the quay.
    fn leg_land_ahead(&self, a: Vector2, b: Vector2) -> Option<Vector2> {
        let len = (b - a).norm();
        let n = (len / 100.).ceil() as usize;
        (3..=n).map(|i| a + (b - a) * (i as f64 / n as f64)).find(|p| !(self.water)(*p))
    }
}

/// The points to sail from `from` to `to`, `from` first, keeping `room_m`
/// metres from land, or `BOAT_ROOM_M` where the sea is too narrow for that.
/// A `to` on land or hard by it becomes the nearest open sea. `None`: there
/// is no way by sea.
fn plan(
    from: Vector2,
    to: Vector2,
    room_m: f64,
    seen: &mut Seen,
    water: &impl Fn(Vector2) -> bool,
) -> Option<Vec<Vector2>> {
    Chart::new(water, seen, room_m).plan(from, to).or_else(|| {
        (room_m > BOAT_ROOM_M)
            .then(|| Chart::new(water, seen, BOAT_ROOM_M).plan(from, to))
            .flatten()
    })
}

/// The points to sail `stops` in order from the first, and whether the last
/// one can be reached. A stop with no way to it by sea is left out.
fn plan_stops(
    stops: &[Vector2],
    room_m: f64,
    seen: &mut Seen,
    water: &impl Fn(Vector2) -> bool,
    what: &str,
) -> (Vec<Vector2>, bool) {
    let Some(first) = stops.first() else { return (vec![], false) };
    let mut path = vec![*first];
    let mut there = false;
    for to in &stops[1..] {
        let from = path[path.len() - 1];
        match plan(from, *to, room_m, seen, water) {
            Some(leg) => {
                path.extend(leg.into_iter().skip(1).filter(|p| (p - from).norm() >= 1.));
                there = true;
            }
            None => {
                warn!(
                    "[SEA] {what}: no way by sea from ({:.0}, {:.0}) to ({:.0}, {:.0})",
                    from.x, from.y, to.x, to.y
                );
                there = false;
            }
        }
    }
    (path, there)
}

fn is_water(land: &Land, p: Vector2) -> bool {
    matches!(land.get_surface_type(LuaVec2(p)), Ok(SurfaceType::Water))
}

/// Metres of water at `p`, 0 on land.
fn depth(land: &Land, p: Vector2) -> f64 {
    land.get_surface_height_with_seabed(LuaVec2(p)).map_or(0., |(_, d)| d)
}

/// Does the map have a seabed worth the name? If not one of the sea's points
/// for 200 km round `p` is deep enough for a ship, its depths mean nothing.
fn has_depths(land: &Land, p: Vector2) -> bool {
    if let Some(known) = HAS_DEPTHS.get() {
        return known;
    }
    let mut sea = false;
    for i in -20..=20 {
        for j in -20..=20 {
            let q = p + Vector2::new(i as f64, j as f64) * 10_000.;
            if is_water(land, q) {
                sea = true;
                if depth(land, q) >= SHIP_DEPTH_M {
                    HAS_DEPTHS.set(Some(true));
                    return true;
                }
            }
        }
    }
    if sea {
        warn!("[SEA] this map has no sea depths: ships are only kept off the land");
        HAS_DEPTHS.set(Some(false));
    }
    false
}

/// Run `f` on the sea a vessel of `keel` can use. `near` is somewhere in it.
fn with_sea<R>(
    lua: MizLua,
    keel: Keel,
    near: Vector2,
    f: impl FnOnce(&mut Seen, &dyn Fn(Vector2) -> bool) -> R,
) -> Option<R> {
    let land = Land::singleton(lua).ok()?;
    let least = has_depths(&land, near).then(|| keel.depth());
    let water = |p: Vector2| match least {
        Some(d) => depth(&land, p) >= d && is_water(&land, p),
        None => is_water(&land, p),
    };
    SEEN.with(|seen| {
        let mut seen = seen[keel as usize].borrow_mut();
        if seen.len() > MAX_SEEN {
            seen.clear();
        }
        Some(f(&mut seen, &water))
    })
}

/// The way by sea for ships from `from` to `to`.
pub(crate) fn route(
    lua: MizLua,
    from: Vector2,
    to: Vector2,
    room_m: f64,
) -> Option<Vec<Vector2>> {
    route_for(lua, Keel::Ship, from, to, room_m)
}

/// The way by sea for a merchant ship.
pub(crate) fn merchant_route(
    lua: MizLua,
    from: Vector2,
    to: Vector2,
) -> Option<Vec<Vector2>> {
    route_for(lua, Keel::Merchant, from, to, SHIP_ROOM_M)
}

/// `plan` on the map the mission runs on.
fn route_for(
    lua: MizLua,
    keel: Keel,
    from: Vector2,
    to: Vector2,
    room_m: f64,
) -> Option<Vec<Vector2>> {
    let st = Utc::now();
    let path =
        with_sea(lua, keel, from, |seen, water| plan(from, to, room_m, seen, &water))?;
    let ms = (Utc::now() - st).num_milliseconds();
    if ms >= 50 {
        info!(
            "[SEA] ({:.0}, {:.0}) to ({:.0}, {:.0}) took {ms} ms to plan, {}",
            from.x,
            from.y,
            to.x,
            to.y,
            path.as_ref().map_or("no way".into(), |p| format!("{} points", p.len()))
        );
    }
    path
}

/// Where the ships of a formation go, each `(ahead, right)` of the lead: as
/// they are, but none of them level with her or ahead.
///
/// DCS keeps every escort on the station she spawned on. With one ahead, the
/// lead brakes for her in a turn; she is on her station and waits for the
/// lead, and the group never moves again, whatever it is told.
pub(crate) fn astern(ships: &[Vector2]) -> Vec<Vector2> {
    let fits = |out: &[Option<Vector2>], p: Vector2| {
        p.norm() >= SHIP_GAP_M
            && out.iter().flatten().all(|o| (o - p).norm() >= SHIP_GAP_M)
    };
    let mut out: Vec<Option<Vector2>> =
        ships.iter().map(|p| (p.x <= -ASTERN_M).then_some(*p)).collect();
    for (i, p) in ships.iter().enumerate() {
        if out[i].is_some() {
            continue;
        }
        let rows = (1..=ships.len() + 1).flat_map(|k| {
            [1., -1.].map(|side| Vector2::new(-ROW_M * k as f64, side * SHIP_GAP_M))
        });
        out[i] = std::iter::once(Vector2::new((-p.x.abs()).min(-ROW_M), p.y))
            .chain(rows)
            .find(|q| fits(&out, *q));
    }
    out.into_iter().zip(ships).map(|(o, p)| o.unwrap_or(*p)).collect()
}

/// `astern` for ships at `pos`, the first of them the lead, steering
/// `heading`. Ships whose new station has no water for them stay put.
pub(crate) fn astern_of(lua: MizLua, heading: f64, pos: &[Vector2]) -> Vec<Vector2> {
    let Some((lead, rest)) = pos.split_first() else { return vec![] };
    let ahead = Vector2::new(heading.cos(), heading.sin());
    let right = Vector2::new(-ahead.y, ahead.x);
    let rel: Vec<Vector2> = rest
        .iter()
        .map(|p| Vector2::new((p - lead).dot(&ahead), (p - lead).dot(&right)))
        .collect();
    let new = astern(&rel);
    with_sea(lua, Keel::Ship, *lead, |_, water| {
        std::iter::once(*lead)
            .chain(rest.iter().zip(&rel).zip(&new).map(|((old, r), n)| {
                let at = lead + ahead * n.x + right * n.y;
                if n == r || !water(at) { *old } else { at }
            }))
            .collect()
    })
    .unwrap_or_else(|| pos.to_vec())
}

/// `path` carried on to a ship at `target` lying closer inshore than a route
/// goes, if there is only water in between.
fn close_in(
    mut path: Vec<Vector2>,
    target: Vector2,
    water: &impl Fn(Vector2) -> bool,
) -> Vec<Vector2> {
    if let Some(end) = path.last().copied() {
        let len = (target - end).norm();
        let n = (len / 100.).ceil() as usize;
        if len >= 1.
            && (1..=n).all(|i| water(end + (target - end) * (i as f64 / n as f64)))
        {
            path.push(target);
        }
    }
    path
}

/// The way for a boat from `from` right up to a ship at `target`.
pub(crate) fn attack_route(
    lua: MizLua,
    from: Vector2,
    target: Vector2,
) -> Option<Vec<Vector2>> {
    let path = route_for(lua, Keel::Boat, from, target, BOAT_ROOM_M)?;
    with_sea(lua, Keel::Boat, target, |_, water| close_in(path, target, &water))
}

/// The way for ships from the first of `stops` past the others, and whether it
/// gets to the last.
pub(crate) fn route_stops(
    lua: MizLua,
    stops: &[Vector2],
    room_m: f64,
    what: &str,
) -> (Vec<Vector2>, bool) {
    stops_for(lua, Keel::Ship, stops, room_m, what)
}

/// The same for a merchant ship.
pub(crate) fn merchant_stops(
    lua: MizLua,
    stops: &[Vector2],
    what: &str,
) -> (Vec<Vector2>, bool) {
    stops_for(lua, Keel::Merchant, stops, SHIP_ROOM_M, what)
}

/// `plan_stops` on the map the mission runs on.
fn stops_for(
    lua: MizLua,
    keel: Keel,
    stops: &[Vector2],
    room_m: f64,
    what: &str,
) -> (Vec<Vector2>, bool) {
    let Some(first) = stops.first() else { return (vec![], false) };
    with_sea(lua, keel, *first, |seen, water| {
        plan_stops(stops, room_m, seen, &water, what)
    })
    .unwrap_or_else(|| (stops.to_vec(), true))
}

/// Where ships put to sea near `p`: `p` itself, or the nearest open sea with
/// `room_m` metres of water round it.
pub(crate) fn put_to_sea(lua: MizLua, p: Vector2, room_m: f64) -> Option<Vector2> {
    with_sea(lua, Keel::Ship, p, |seen, water| near_sea(p, room_m, seen, &water))?
}

/// Where a pack of boats puts to sea near `p`.
pub(crate) fn boats_put_to_sea(lua: MizLua, p: Vector2) -> Option<Vector2> {
    with_sea(lua, Keel::Boat, p, |seen, water| near_sea(p, BOAT_ROOM_M, seen, &water))?
}

fn near_sea(
    p: Vector2,
    room_m: f64,
    seen: &mut Seen,
    water: &impl Fn(Vector2) -> bool,
) -> Option<Vector2> {
    Chart::new(water, seen, room_m).nearest_sea(p, |s, p| s.no_islet(p, room_m))
}

/// Which way `path` sets out, a unit vector; north if it goes nowhere. A
/// ship spawned on a direction of no length has no position at all, and DCS
/// takes her all the same.
pub(crate) fn sets_out(path: &[Vector2]) -> Vector2 {
    path.windows(2)
        .find_map(|w| (w[1] - w[0]).try_normalize(1.))
        .unwrap_or_else(|| Vector2::new(1., 0.))
}

/// The order to sail `path` at `speed` m/s. Its first point is where the
/// ships are.
pub(crate) fn sail_task(path: &[Vector2], speed: f64) -> Task {
    Task::Mission { airborne: Some(false), route: points(path, speed) }
}

pub(crate) fn points(path: &[Vector2], speed: f64) -> Vec<MissionPoint> {
    path.iter()
        .map(|p| MissionPoint {
            typ: PointType::TurningPoint,
            airdrome_id: None,
            time_re_fu_ar: None,
            helipad: None,
            link_unit: None,
            action: None,
            pos: LuaVec2(*p),
            alt: 0.,
            alt_typ: None,
            speed,
            speed_locked: None,
            eta: None,
            eta_locked: None,
            name: None,
            task: Box::new(Task::ComboTask(vec![])),
        })
        .collect()
}

/// A ship that should be under way and has moved less than this in
/// `STUCK_SECS` is stuck.
const STUCK_M: f64 = 200.;
const STUCK_SECS: i64 = 300;

/// Notices a ship that has stopped short of where she is going.
#[derive(Debug, Clone, Default)]
pub(crate) struct Lookout {
    last: Option<(Vector2, DateTime<Utc>)>,
    times: u32,
}

impl Lookout {
    /// How many times in a row she has been found stuck, each time she is.
    /// Call it only while she should be moving; `clear` when she needn't.
    pub(crate) fn stuck(&mut self, pos: Vector2, now: DateTime<Utc>) -> Option<u32> {
        let (from, since) = *self.last.get_or_insert((pos, now));
        if (pos - from).norm() >= STUCK_M {
            *self = Lookout { last: Some((pos, now)), times: 0 };
            return None;
        }
        if (now - since).num_seconds() < STUCK_SECS {
            return None;
        }
        self.last = Some((pos, now));
        self.times += 1;
        Some(self.times)
    }

    pub(crate) fn clear(&mut self) {
        *self = Lookout::default();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn v(x: f64, y: f64) -> Vector2 {
        Vector2::new(x, y)
    }

    fn go(
        from: Vector2,
        to: Vector2,
        room: f64,
        water: impl Fn(Vector2) -> bool,
    ) -> Option<Vec<Vector2>> {
        plan(from, to, room, &mut Seen::default(), &water)
    }

    /// Every metre or so of `path` is water, 200 m to either side as well.
    fn afloat(path: &[Vector2], water: impl Fn(Vector2) -> bool) -> bool {
        path.windows(2).all(|w| {
            let n = ((w[1] - w[0]).norm() / 50.).ceil().max(1.) as usize;
            (0..=n).all(|i| water(w[0] + (w[1] - w[0]) * (i as f64 / n as f64)))
        })
    }

    #[test]
    fn open_water_is_sailed_straight() {
        let path = go(v(0., 0.), v(80_000., 30_000.), SHIP_ROOM_M, |_| true);
        assert_eq!(path, Some(vec![v(0., 0.), v(80_000., 30_000.)]));
    }

    #[test]
    fn a_headland_is_gone_round_not_over() {
        // land for |y| < 4 km up to x = 30 km: 30 km out and back, more than
        // the old detours reached
        let water = |p: Vector2| !(p.x < 30_000. && p.y.abs() < 4_000.);
        let (from, to) = (v(0., -20_000.), v(0., 20_000.));
        let path = go(from, to, SHIP_ROOM_M, water).unwrap();
        assert!(afloat(&path, water), "{path:?}");
        assert_eq!((path[0], path[path.len() - 1]), (from, to));
        // pulled tight round the tip: the shortest way is 79.6 km
        assert!(length(&path) < 82_000. && path.len() <= 6, "{path:?}");
    }

    #[test]
    fn a_bay_that_ends_is_backed_out_of() {
        // a C-shaped bay, open to the west, between a ship in it and the
        // open sea to the east
        let water = |p: Vector2| {
            let wall = p.x.abs() < 20_000. && p.y > 10_000. && p.y < 14_000.;
            let arms =
                (p.x.abs() - 18_000.).abs() < 2_000. && p.y > -20_000. && p.y < 14_000.;
            !(wall || arms)
        };
        let path = go(v(0., 0.), v(0., 40_000.), SHIP_ROOM_M, water).unwrap();
        assert!(afloat(&path, water), "{path:?}");
    }

    #[test]
    fn a_small_island_on_the_line_is_seen() {
        // 240 m across, in the middle of a square nobody looks at
        let water = |p: Vector2| (p - v(20_240., 240.)).norm() > 120.;
        let path = go(v(0., 0.), v(40_000., 0.), SHIP_ROOM_M, water).unwrap();
        assert!(path.len() > 2 && afloat(&path, water), "{path:?}");
    }

    #[test]
    fn narrows_are_used_when_there_is_no_other_way() {
        // a strait 1.6 km wide: too tight for the room a ship likes
        let water = |p: Vector2| p.x.abs() > 5_000. || (p.y - 250.).abs() < 800.;
        let path = go(v(-20_000., 9_000.), v(20_000., -9_000.), SHIP_ROOM_M, water);
        assert!(afloat(&path.unwrap(), water));
    }

    #[test]
    fn a_ship_starts_and_ends_at_sea() {
        // coast along x = 0; a harbour's own position is ashore
        let water = |p: Vector2| p.x > 0.;
        let sea = |p| near_sea(p, 2_400., &mut Seen::default(), &water).unwrap();
        let start = sea(v(-1_000., 0.));
        assert!(start.x >= 2_400. && start.y.abs() < 1_000., "{start:?}");
        // with room already: left where it is
        assert_eq!(sea(v(9_100., 40.)), v(9_100., 40.));
        // sent to a point ashore: the nearest sea
        let path = go(v(9_000., 0.), v(-2_000., 30_000.), SHIP_ROOM_M, water).unwrap();
        assert!(path[path.len() - 1].x >= 1_000., "{path:?}");
        // lying at the quay, 100 m off the beach: out to sea first
        let path = go(v(100., 0.), v(9_000., 30_000.), SHIP_ROOM_M, water).unwrap();
        assert!(path[0] == v(100., 0.) && afloat(&path, water), "{path:?}");
    }

    #[test]
    fn a_boat_goes_right_up_to_a_ship_inshore() {
        let water = |p: Vector2| p.x > 0.;
        let ship = v(150., 20_000.);
        let path = go(v(5_000., 0.), ship, BOAT_ROOM_M, water).unwrap();
        assert!(path[path.len() - 1] != ship);
        let path = close_in(path, ship, &water);
        assert!(path[path.len() - 1] == ship && afloat(&path, water), "{path:?}");
        // not over a spit of land
        let spit = |p: Vector2| p.x > 0. && !(p.x > 300. && p.x < 400.);
        let end = vec![v(900., 20_000.)];
        assert_eq!(close_in(end.clone(), ship, &spit), end);
    }

    #[test]
    fn ships_do_not_put_to_sea_on_an_islet() {
        // 100 m of rock between the squares, 250 m from the best spot
        let rock = v(5_250., 250.);
        let water = |p: Vector2| p.x > 0. && (p - rock).norm() > 100.;
        let mut seen = Seen::default();
        let at = near_sea(v(5_000., 0.), BOAT_ROOM_M, &mut seen, &water).unwrap();
        assert!((at - rock).norm() > BOAT_ROOM_M - 100., "{at:?}");
        assert!((at - v(5_000., 0.)).norm() < 1_500., "{at:?}");
    }

    #[test]
    fn no_escort_sails_ahead() {
        // Gulf Ablaze's two carrier groups, which both locked up
        for ships in [
            [
                v(-105., 1_722.),
                v(753., 871.),
                v(-825., 915.),
                v(-887., 2_510.),
                v(858., -813.),
            ],
            [
                v(0., -856.),
                v(628., -460.),
                v(-555., -456.),
                v(609., -1_427.),
                v(-564., 517.),
            ],
        ] {
            let out = astern(&ships);
            assert!(out.iter().all(|p| p.x <= -ASTERN_M), "{out:?}");
            // those already astern stay where they are
            for (a, b) in ships.iter().zip(&out) {
                assert!(a.x > -ASTERN_M || a == b);
            }
            for (i, a) in out.iter().enumerate() {
                assert!(out[..i].iter().all(|b| (a - b).norm() >= SHIP_GAP_M), "{out:?}");
            }
        }
        assert!(astern(&[]).is_empty());
    }

    #[test]
    fn a_way_that_goes_nowhere_still_has_a_direction() {
        assert_eq!(sets_out(&[v(5., 5.), v(5., 5.), v(5., 905.)]), v(0., 1.));
        assert_eq!(sets_out(&[v(5., 5.), v(5., 5.)]), v(1., 0.));
        assert_eq!(sets_out(&[]), v(1., 0.));
    }

    #[test]
    fn a_lagoon_is_not_the_sea() {
        // a 6 km lagoon at the origin, land out to x = 9 km, then the sea
        let water = |p: Vector2| p.norm() < 3_000. || p.x > 9_000.;
        let start = near_sea(v(0., 0.), SHIP_ROOM_M, &mut Seen::default(), &water);
        assert!(start.unwrap().x > 9_000., "{start:?}");
        // no sea anywhere, and none to sail to
        assert!(near_sea(v(0., 0.), 500., &mut Seen::default(), &|_| false).is_none());
        assert!(go(v(0., 0.), v(50_000., 0.), SHIP_ROOM_M, |_| false).is_none());
    }

    #[test]
    fn a_stop_ashore_of_nowhere_is_left_out() {
        // two seas with 100 km of land between
        let water = |p: Vector2| p.x.abs() > 50_000.;
        let stops = [v(60_000., 0.), v(-90_000., 0.), v(80_000., 20_000.)];
        let mut seen = Seen::default();
        let (path, there) = plan_stops(&stops, SHIP_ROOM_M, &mut seen, &water, "test");
        assert_eq!((path, there), (vec![stops[0], stops[2]], true));
        let (_, there) = plan_stops(&stops[..2], SHIP_ROOM_M, &mut seen, &water, "test");
        assert!(!there);
    }

    #[test]
    fn a_ship_that_stops_is_noticed_every_five_minutes() {
        let t = |m: i64| DateTime::from_timestamp(1_700_000_000 + m * 60, 0).unwrap();
        let mut l = Lookout::default();
        assert_eq!(l.stuck(v(0., 0.), t(0)), None);
        assert_eq!(l.stuck(v(150., 0.), t(4)), None);
        assert_eq!(l.stuck(v(150., 0.), t(5)), Some(1));
        assert_eq!(l.stuck(v(150., 0.), t(6)), None);
        assert_eq!(l.stuck(v(150., 0.), t(10)), Some(2));
        // under way again: the count starts over
        assert_eq!(l.stuck(v(900., 0.), t(11)), None);
        assert_eq!(l.stuck(v(900., 0.), t(16)), Some(1));
    }

    /// Thousands of runs on a real map's coast. `BF_SEA_MAP` is a dump of
    /// it: "x0 y0 step nx ny" on the first line, then ny rows for each of nx
    /// columns of '1' for water. Run by hand:
    /// `cargo test --release -p bflib sea::tests::a_real_coast -- --ignored --nocapture`
    #[test]
    #[ignore]
    fn a_real_coast() {
        use rand::{Rng, SeedableRng, rngs::StdRng};
        let map = std::fs::read_to_string(std::env::var("BF_SEA_MAP").unwrap()).unwrap();
        let mut lines = map.lines();
        let head: Vec<f64> =
            lines.next().unwrap().split(' ').map(|s| s.parse().unwrap()).collect();
        let (x0, y0, step, nx, ny) =
            (head[0], head[1], head[2], head[3] as usize, head[4] as usize);
        let rows: Vec<&[u8]> = lines.map(|l| l.as_bytes()).collect();
        let water = |p: Vector2| {
            let (i, j) = (((p.x - x0) / step).round(), ((p.y - y0) / step).round());
            i >= 0.
                && j >= 0.
                && rows.get(i as usize).and_then(|r| r.get(j as usize)) == Some(&b'1')
        };
        let mut rng = StdRng::seed_from_u64(7);
        let mut seen = Seen::default();
        let (mut done, mut bent, mut none, mut worst, mut total) = (0, 0, 0, 0., 0.);
        while done < 3_000 {
            let mut p = || {
                v(
                    x0 + rng.gen_range(0.0..nx as f64 * step),
                    y0 + rng.gen_range(0.0..ny as f64 * step),
                )
            };
            let (a, b) = (p(), p());
            if (a - b).norm() > 350_000. || !water(b) {
                continue;
            }
            let Some(a) = near_sea(a, SHIP_ROOM_M, &mut seen, &water) else { continue };
            done += 1;
            let st = std::time::Instant::now();
            let path = plan(a, b, SHIP_ROOM_M, &mut seen, &water);
            let ms = st.elapsed().as_secs_f64() * 1000.;
            total += ms;
            worst = f64::max(worst, ms);
            match path {
                Some(path) => {
                    bent += (path.len() > 2) as u32;
                    assert!(afloat(&path, water), "{a:?} -> {b:?}: {path:?}");
                }
                None => {
                    none += 1;
                    println!("no way {a:?} -> {b:?}");
                }
            }
        }
        println!(
            "{done} runs, {bent} go round land, {none} with no way, \
             {:.1} ms on average, {worst:.0} ms at worst",
            total / done as f64
        );
    }
}
