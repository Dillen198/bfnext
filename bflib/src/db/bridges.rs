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

//! Destructible bridges (`Cfg::bridges`), Falcon BMS style.
//!
//! The campaign config lists bridges by position. At mission load the
//! bridge's map (scenery) object is looked up once near that position
//! (`Db::scan_bridges`; a world search is expensive, so only then), and the
//! main loop polls `is_exist` on it (`Db::check_bridges`). When it goes, the
//! bridge is down: every supply leg whose line passes within `cut_radius_m`
//! of it counts as cut (`route_crosses_down_bridge`, checked by
//! `logistics::route_interdicted_inner`) until it is repaired `repair_mins`
//! later.
//!
//! DCS cannot rebuild a map object, so "repaired" only means the campaign
//! stops counting the bridge as cut; the rubble stays until the mission
//! restarts. The other way round, DCS puts the bridge back standing on every
//! restart, which is why a downed bridge is kept in `persisted.bridges_down`.
//! A DCS API call that fails says nothing about the bridge and never counts
//! as a destruction.

use super::{Db, persisted::Persisted};
use anyhow::Result;
use chrono::{Duration, prelude::*};
use compact_str::{CompactString, format_compact};
use dcso3::{
    LuaVec2, LuaVec3, MizLua, Vector2, Vector3,
    land::Land,
    object::{ClassObject, DcsObject, DcsOid, Object, ObjectCategory},
    world::{SearchVolume, World},
};
use log::{info, warn};
use serde_derive::{Deserialize, Serialize};
use smallvec::SmallVec;
use std::{cell::RefCell, rc::Rc};

/// The most map objects tracked for one bridge.
const MAX_OBJECTS: usize = 4;

/// A bridge that is down, saved so a restart doesn't rebuild it.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub struct BridgeDown {
    /// The bridge's position (DCS x, z), from its config.
    pub pos: Vector2,
    /// Legs passing within this many metres of `pos` are cut.
    pub cut_radius: f64,
    /// When it went down.
    pub since: DateTime<Utc>,
    /// When the campaign counts it as repaired.
    pub until: DateTime<Utc>,
}

#[derive(Debug)]
struct TrackedBridge {
    name: CompactString,
    objects: SmallVec<[DcsOid<ClassObject>; MAX_OBJECTS]>,
    /// All its objects were there at the last check. A bridge goes down
    /// only on the change from standing to gone, so one still in rubble
    /// after its repair time doesn't go straight back down.
    standing: bool,
}

/// The bridges' map objects found at load (`Ephemeral::bridges`).
#[derive(Debug, Default)]
pub struct BridgeTracker {
    bridges: Vec<TrackedBridge>,
}

/// Shortest distance from `p` to the segment `a`-`b`.
fn distance_to_segment(p: Vector2, a: Vector2, b: Vector2) -> f64 {
    let ab = b - a;
    let len2 = ab.norm_squared();
    if len2 <= f64::EPSILON {
        return (p - a).norm();
    }
    let t = ((p - a).dot(&ab) / len2).clamp(0., 1.);
    (p - (a + ab * t)).norm()
}

/// Does the leg `a`-`b` cross the bridge at `bridge`, that is, pass within
/// `radius` metres of it?
pub fn leg_crosses(a: Vector2, b: Vector2, bridge: Vector2, radius: f64) -> bool {
    distance_to_segment(bridge, a, b) <= radius
}

/// When a bridge that went down at `since` counts as repaired.
pub fn repair_time(since: DateTime<Utc>, repair_mins: u32) -> DateTime<Utc> {
    since + Duration::minutes(repair_mins as i64)
}

/// Has `down` been repaired by `now`?
pub fn is_repaired(down: &BridgeDown, now: DateTime<Utc>) -> bool {
    now >= down.until
}

/// Does this poll take the bridge down? Only the change from standing to
/// gone does, and only for a bridge that isn't down already.
fn newly_destroyed(was_standing: bool, standing: bool, already_down: bool) -> bool {
    was_standing && !standing && !already_down
}

/// Which of the scenery objects found near a bridge to track, given each
/// one's type name and squared distance from the configured position. Type
/// names are not known for every map, so they are only a hint: objects whose
/// type says bridge ("BRIDGE", or "MOST", Russian for bridge) win, nearest
/// first, up to `MAX_OBJECTS`; with none of those, the nearest object alone.
fn pick_objects(found: &[(CompactString, f64)]) -> SmallVec<[usize; MAX_OBJECTS]> {
    let mut idx: Vec<usize> = (0..found.len()).collect();
    idx.sort_by(|a, b| found[*a].1.total_cmp(&found[*b].1));
    let is_bridge = |i: &usize| {
        let t = found[*i].0.to_uppercase();
        t.contains("BRIDGE") || t.contains("MOST")
    };
    let named: SmallVec<[usize; MAX_OBJECTS]> =
        idx.iter().copied().filter(is_bridge).take(MAX_OBJECTS).collect();
    if !named.is_empty() {
        return named;
    }
    idx.into_iter().take(1).collect()
}

/// Is the leg `from`-`to` cut by a downed bridge? Applies to both sides.
pub(super) fn route_crosses_down_bridge(
    persisted: &Persisted,
    from: Vector2,
    to: Vector2,
) -> bool {
    persisted
        .bridges_down
        .into_iter()
        .any(|(_, d)| leg_crosses(from, to, d.pos, d.cut_radius))
}

impl Db {
    /// Find each configured bridge's map object(s) and register them for
    /// `check_bridges`. Runs at every mission load. Also drops saved downed
    /// bridges that are no longer in the config, and refreshes the position
    /// of the rest from it.
    pub fn scan_bridges(&mut self, lua: MizLua) -> Result<()> {
        self.ephemeral.bridges.bridges.clear();
        let cfgs = self.ephemeral.cfg.bridges.clone();
        let saved: Vec<(CompactString, BridgeDown)> = self
            .persisted
            .bridges_down
            .into_iter()
            .map(|(n, d)| (n.clone(), d.clone()))
            .collect();
        for (name, mut d) in saved {
            match cfgs.iter().find(|b| b.name.as_str() == name.as_str()) {
                None => {
                    warn!(
                        "[BRIDGES] {name} is down in the save but not in the config, dropped"
                    );
                    self.persisted.bridges_down.remove_cow(&name);
                    self.ephemeral.dirty();
                }
                Some(b) => {
                    let pos = Vector2::new(b.pos.x, b.pos.y);
                    if d.pos != pos || d.cut_radius != b.cut_radius_m {
                        d.pos = pos;
                        d.cut_radius = b.cut_radius_m;
                        self.persisted.bridges_down.insert_cow(name, d);
                        self.ephemeral.dirty();
                    }
                }
            }
        }
        if cfgs.is_empty() {
            return Ok(());
        }
        let world = World::singleton(lua)?;
        let land = Land::singleton(lua)?;
        for b in &cfgs {
            let center = Vector2::new(b.pos.x, b.pos.y);
            let alt = land.get_height(LuaVec2(center))?;
            let point = LuaVec3(Vector3::new(center.x, alt, center.y));
            let vol = SearchVolume::Sphere { point, radius: b.radius_m };
            let found: Rc<RefCell<Vec<(CompactString, f64, DcsOid<ClassObject>)>>> =
                Rc::new(RefCell::new(Vec::new()));
            let found_cb = Rc::clone(&found);
            world.search_objects(
                ObjectCategory::Scenery,
                vol,
                mlua::Value::Nil,
                move |_, o, _| {
                    let Ok(id) = o.object_id() else { return Ok(true) };
                    let typ = o.get_type_name().unwrap_or_else(|_| "?".into());
                    let p = o.get_point().unwrap_or(point);
                    let d2 = (p.x - center.x).powi(2) + (p.z - center.y).powi(2);
                    found_cb.borrow_mut().push((
                        CompactString::from(typ.as_str()),
                        d2,
                        id,
                    ));
                    Ok(true)
                },
            )?;
            let found = found.borrow();
            let kinds: Vec<(CompactString, f64)> =
                found.iter().map(|(t, d2, _)| (t.clone(), *d2)).collect();
            let picked = pick_objects(&kinds);
            if picked.is_empty() {
                warn!(
                    "[BRIDGES] {}: no map object within {:.0} m of ({:.0}, {:.0}), it can't be destroyed",
                    b.name, b.radius_m, center.x, center.y
                );
                continue;
            }
            info!(
                "[BRIDGES] {}: tracking {} of {} map object(s) within {:.0} m: {}",
                b.name,
                picked.len(),
                found.len(),
                b.radius_m,
                picked
                    .iter()
                    .map(|i| format!("{} at {:.0} m", found[*i].0, found[*i].1.sqrt()))
                    .collect::<Vec<_>>()
                    .join(", ")
            );
            self.ephemeral.bridges.bridges.push(TrackedBridge {
                name: CompactString::from(b.name.as_str()),
                objects: picked.iter().map(|i| found[*i].2.clone()).collect(),
                standing: true,
            });
        }
        Ok(())
    }

    /// Repair bridges whose time is up, then poll the tracked bridges and
    /// take down any that has gone. Announcements for players go in `msgs`.
    /// Stops at the first failed DCS call (returned as the error) without
    /// counting anything as destroyed.
    pub fn check_bridges(
        &mut self,
        lua: MizLua,
        now: DateTime<Utc>,
        msgs: &mut SmallVec<[CompactString; 2]>,
    ) -> Result<()> {
        let repaired: SmallVec<[CompactString; 2]> = self
            .persisted
            .bridges_down
            .into_iter()
            .filter(|(_, d)| is_repaired(d, now))
            .map(|(n, _)| n.clone())
            .collect();
        for name in repaired {
            // DCS can't rebuild the bridge; the campaign just stops counting
            // it as cut.
            self.persisted.bridges_down.remove_cow(&name);
            self.ephemeral.dirty();
            info!("[BRIDGES] {name} repaired");
            msgs.push(format_compact!(
                "The {name} bridge has been repaired: supply routes across it are open again."
            ));
        }
        for i in 0..self.ephemeral.bridges.bridges.len() {
            let mut standing = true;
            for id in &self.ephemeral.bridges.bridges[i].objects {
                match Object::get_instance(lua, id) {
                    Ok(o) => {
                        if !o.is_exist().unwrap_or(true) {
                            standing = false;
                            break;
                        }
                    }
                    Err(e) if dcso3::is_gone(&e) => {
                        standing = false;
                        break;
                    }
                    Err(e) => {
                        return Err(
                            e.context("checking bridges, none counted as destroyed")
                        );
                    }
                }
            }
            let tb = &mut self.ephemeral.bridges.bridges[i];
            let was = tb.standing;
            tb.standing = standing;
            let name = tb.name.clone();
            let down = self.persisted.bridges_down.get(&name).is_some();
            if !newly_destroyed(was, standing, down) {
                continue;
            }
            let Some(b) = self
                .ephemeral
                .cfg
                .bridges
                .iter()
                .find(|b| b.name.as_str() == name.as_str())
            else {
                continue;
            };
            let d = BridgeDown {
                pos: Vector2::new(b.pos.x, b.pos.y),
                cut_radius: b.cut_radius_m,
                since: now,
                until: repair_time(now, b.repair_mins),
            };
            info!("[BRIDGES] {name} destroyed, repaired at {}", d.until);
            self.persisted.bridges_down.insert_cow(name.clone(), d);
            self.ephemeral.dirty();
            msgs.push(format_compact!(
                "The {name} bridge is down: supply routes across it are cut until it is repaired."
            ));
        }
        Ok(())
    }

    /// The bridges that are down: name, position (DCS x, z) and when each
    /// counts as repaired.
    pub fn bridges_down(&self) -> Vec<(CompactString, Vector2, DateTime<Utc>)> {
        self.persisted
            .bridges_down
            .into_iter()
            .map(|(n, d)| (n.clone(), d.pos, d.until))
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn v(x: f64, y: f64) -> Vector2 {
        Vector2::new(x, y)
    }

    fn t0() -> DateTime<Utc> {
        Utc.with_ymd_and_hms(2026, 12, 17, 12, 0, 0).unwrap()
    }

    #[test]
    fn leg_over_the_bridge_crosses() {
        assert!(leg_crosses(v(-10_000., 0.), v(10_000., 0.), v(0., 0.), 60.));
        assert!(leg_crosses(v(-10_000., 0.), v(10_000., 0.), v(500., 50.), 60.));
    }

    #[test]
    fn leg_wide_of_the_bridge_does_not() {
        assert!(!leg_crosses(v(-10_000., 0.), v(10_000., 0.), v(0., 61.), 60.));
        // beyond the end of the leg
        assert!(!leg_crosses(v(0., 0.), v(10_000., 0.), v(-200., 0.), 60.));
        // a wide cut radius catches it
        assert!(leg_crosses(v(-10_000., 0.), v(10_000., 0.), v(0., 1500.), 2000.));
    }

    #[test]
    fn zero_length_leg() {
        assert!(leg_crosses(v(5., 5.), v(5., 5.), v(5., 40.), 60.));
        assert!(!leg_crosses(v(5., 5.), v(5., 5.), v(5., 100.), 60.));
    }

    #[test]
    fn repair_timing() {
        let until = repair_time(t0(), 120);
        assert_eq!(until, t0() + Duration::hours(2));
        let d = BridgeDown { pos: v(0., 0.), cut_radius: 60., since: t0(), until };
        assert!(!is_repaired(&d, t0()));
        assert!(!is_repaired(&d, until - Duration::seconds(1)));
        assert!(is_repaired(&d, until));
        assert!(is_repaired(&d, until + Duration::minutes(5)));
    }

    #[test]
    fn only_the_fall_takes_it_down() {
        assert!(newly_destroyed(true, false, false));
        // still rubble after its repair: not down again
        assert!(!newly_destroyed(false, false, false));
        // already down
        assert!(!newly_destroyed(true, false, true));
        assert!(!newly_destroyed(true, true, false));
    }

    #[test]
    fn picks_bridge_typed_objects_first() {
        let found = vec![
            ("HOUSE_1".into(), 100.),
            ("most_big".into(), 900.),
            ("Bridge_seg".into(), 400.),
        ];
        assert_eq!(pick_objects(&found).as_slice(), &[2, 1]);
        let found = vec![("HOUSE_1".into(), 900.), ("PIER".into(), 100.)];
        assert_eq!(pick_objects(&found).as_slice(), &[1]);
        assert!(pick_objects(&[]).is_empty());
    }

    #[test]
    fn downed_bridge_cuts_and_survives_a_save() {
        let mut p = Persisted::default();
        let from = v(-20_000., 0.);
        let to = v(20_000., 0.);
        assert!(!route_crosses_down_bridge(&p, from, to));
        let d = BridgeDown {
            pos: v(0., 1000.),
            cut_radius: 2000.,
            since: t0(),
            until: repair_time(t0(), 120),
        };
        p.bridges_down.insert_cow("Rioni".into(), d.clone());
        assert!(route_crosses_down_bridge(&p, from, to));
        assert!(!route_crosses_down_bridge(&p, v(-20_000., 5000.), v(20_000., 5000.)));
        let back: Persisted =
            serde_json::from_str(&serde_json::to_string(&p).unwrap()).unwrap();
        assert_eq!(back.bridges_down.get(&CompactString::from("Rioni")), Some(&d));
        assert!(route_crosses_down_bridge(&back, from, to));
        // a save from before bridges loads with none down
        let mut old = serde_json::to_value(Persisted::default()).unwrap();
        old.as_object_mut().unwrap().remove("bridges_down");
        let old: Persisted = serde_json::from_value(old).unwrap();
        assert!(old.bridges_down.into_iter().next().is_none());
    }
}
