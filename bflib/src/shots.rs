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

//! Lets not bicker and argue about oo killed oo
use crate::db::{Db, group::DeployKind};
use anyhow::Result;
use bfprotocols::cfg::UnitTag;
use bfprotocols::shots::{Dead, Shot, Who};
use chrono::{Duration, prelude::*};
use dcso3::{
    String,
    coalition::Side,
    event::Shot as ShotEvent,
    net::Ucid,
    object::{DcsObject, DcsOid},
    unit::{ClassUnit, Unit, UnitCategory},
    weapon::MissileCategory,
};
use fxhash::FxHashMap;
use std::collections::hash_map::Entry;

#[derive(Debug, Clone, Default)]
pub struct ShotDb {
    by_target: FxHashMap<DcsOid<ClassUnit>, Vec<Shot>>,
    dead: FxHashMap<DcsOid<ClassUnit>, DateTime<Utc>>,
    recently_dead: FxHashMap<DcsOid<ClassUnit>, DateTime<Utc>>,
    /// The newest weapon each unit released, from its Shot events. A cluster
    /// weapon's bomblets hit with no weapon name (the dispenser is gone by
    /// then), so a JSOW or CBU kill used to reach the kill feed with a blank
    /// weapon; the hit borrows this name instead.
    last_release: FxHashMap<DcsOid<ClassUnit>, (String, DateTime<Utc>)>,
    /// The same releases with who made them and where, for a hit DCS gives
    /// no shooter at all (see `hit_unattributed`).
    releases: Vec<Release>,
    last_gc: DateTime<Utc>,
}

/// A weapon released, as the Shot event reported it.
#[derive(Debug, Clone)]
struct Release {
    shooter: Who,
    shooter_typ: Option<String>,
    weapon: String,
    /// Where the shooter was (x, z), metres.
    at: (f64, f64),
    time: DateTime<Utc>,
}

/// The farthest a released weapon is taken to travel: a JSOW tossed from
/// altitude glides about 120 km.
const MAX_STANDOFF_M: f64 = 150_000.;

/// The release that most likely made a hit with no shooter on it: the one
/// nearest the target, by an enemy of the target, recent enough and close
/// enough to have got there.
fn pick_release(
    releases: &[Release],
    target_side: Side,
    target_at: (f64, f64),
    now: DateTime<Utc>,
) -> Option<&Release> {
    releases
        .iter()
        .filter(|r| now - r.time <= RELEASE_WINDOW && now >= r.time)
        .filter(|r| *r.shooter.side() != target_side)
        .map(|r| {
            let (dx, dz) = (r.at.0 - target_at.0, r.at.1 - target_at.1);
            (r, dx * dx + dz * dz)
        })
        .filter(|(_, d2)| *d2 <= MAX_STANDOFF_M * MAX_STANDOFF_M)
        .min_by(|a, b| a.1.total_cmp(&b.1))
        .map(|(r, _)| r)
}

/// How long a released weapon can still be the one doing the hitting: a
/// glide weapon tossed from far out is in the air a few minutes.
const RELEASE_WINDOW: Duration = Duration::minutes(5);

macro_rules! ok {
    ($r:expr) => {
        match $r {
            Ok(u) => u,
            Err(_) => return Ok(()),
        }
    };
}

macro_rules! some {
    ($o:expr) => {
        match $o {
            Some(u) => u,
            None => return Ok(()),
        }
    };
}

/// Public wrapper around `who` for callers outside the shot pipeline
/// (e.g. the slot-leave-under-threat handler).
pub fn who_for(db: &Db, id: DcsOid<ClassUnit>) -> Option<Who> {
    who(db, id)
}

fn who(db: &Db, id: DcsOid<ClassUnit>) -> Option<Who> {
    match db.ephemeral.get_uid_by_object_id(&id) {
        Some(uid) => db.unit(uid).ok().map(|u| Who::AI {
            side: u.side,
            gid: u.group,
            uid: *uid,
            unit: id,
            ucid: db
                .group(&u.group)
                .ok()
                .and_then(|g| match &g.origin {
                    DeployKind::Action { player, .. } => *player,
                    DeployKind::Deployed { player, .. } => Some(*player),
                    DeployKind::Troop { player, .. } => Some(*player),
                    DeployKind::Crate { .. }
                    | DeployKind::Objective { .. }
                    | DeployKind::ObjectiveDeprecated
                    | DeployKind::Dismount { .. }
                    | DeployKind::DownedPilot { .. } => None,
                })
                // Groups no player deployed (ground war formations, AI
                // commander and admin spawns) carry the all-zero ucid. Their
                // kills belong to nobody; crediting them put a pilot named
                // "00000000000000000000000000000000" on the stats.
                .filter(|ucid| *ucid != Ucid::default()),
        }),
        None => db
            .ephemeral
            .get_slot_by_object_id(&id)
            .and_then(|sl| db.ephemeral.player_in_slot(sl).map(|ucid| (sl, ucid)))
            .and_then(|(sl, ucid)| db.player(ucid).map(|p| (sl, ucid, p)))
            .map(|(sl, ucid, p)| Who::Player {
                side: p.side,
                slot: *sl,
                ucid: *ucid,
                unit: id,
            }),
    }
}

/// `who` for the unit that fired. A ground unit a Combined Arms player is
/// driving is that player's: a `Who::Player` in their commander slot, so the
/// kill pays them in full, never the group's deployer (`ucid` of `Who::AI`,
/// who wasn't the one shooting). As a target it stays `Who::AI` -- losing it
/// costs the driver no life, and whoever kills it is paid for the unit it is.
fn shooter(db: &Db, id: DcsOid<ClassUnit>) -> Option<Who> {
    if let Some((ucid, slot)) = db.ephemeral.ca_driver(&id)
        && let Some(p) = db.player(ucid)
    {
        return Some(Who::Player { side: p.side, slot: *slot, ucid: *ucid, unit: id });
    }
    who(db, id)
}

impl ShotDb {
    pub fn dead(&mut self, target: DcsOid<ClassUnit>, time: DateTime<Utc>) {
        if let Entry::Vacant(e) = self.dead.entry(target) {
            e.insert(time);
        }
    }

    /// A player left their slot away from a friendly objective. Returns
    /// whether that counts as a death.
    ///
    /// It used to count unconditionally, and the kill went to whoever was
    /// first in `by_target` -- which keeps every shot, hit or miss, for up to
    /// an hour. So a pilot who dodged a Hawk, flew on, landed at a strip that
    /// isn't an objective and logged off handed that Hawk a kill (reported on
    /// Discord, Sept 25). Now leaving is only a death when the aircraft could
    /// still have been killed: airborne, or hit recently. And only recent
    /// shots can be credited: a hit within `HIT_WINDOW`, or anything still in
    /// the air within `THREAT_WINDOW` -- leaving to dodge a missile in flight
    /// is exactly what should cost the kill.
    pub fn left_slot(
        &mut self,
        target: DcsOid<ClassUnit>,
        in_air: bool,
        now: DateTime<Utc>,
    ) -> bool {
        const HIT_WINDOW: Duration = Duration::minutes(10);
        const THREAT_WINDOW: Duration = Duration::seconds(90);
        let recent = |s: &Shot| {
            let age = now - s.time;
            (s.hit && age <= HIT_WINDOW) || age <= THREAT_WINDOW
        };
        let recently_hit = self
            .by_target
            .get(&target)
            .is_some_and(|v| v.iter().any(|s| s.hit && now - s.time <= HIT_WINDOW));
        if !in_air && !recently_hit {
            return false;
        }
        let emptied = match self.by_target.get_mut(&target) {
            Some(shots) => {
                shots.retain(|s| recent(s));
                shots.is_empty()
            }
            None => false,
        };
        if emptied {
            self.by_target.remove(&target);
        }
        self.dead(target, now);
        true
    }

    /// A player bailed out of a slot while airborne and under threat (an enemy
    /// aircraft close by). Credit that enemy with the kill: mark the unit dead
    /// and, only if nothing has already been recorded against it, attach a
    /// synthetic shot so `bring_out_your_dead` produces a `Dead`.
    pub fn abandoned_under_threat(
        &mut self,
        target_oid: DcsOid<ClassUnit>,
        shooter: Who,
        target: Who,
        shooter_typ: Option<String>,
        target_typ: String,
        time: DateTime<Utc>,
    ) {
        if self.recently_dead.contains_key(&target_oid) {
            return;
        }
        let entry = self.by_target.entry(target_oid.clone()).or_default();
        if entry.is_empty() {
            entry.push(Shot {
                weapon_name: Some(String::from("left slot under threat")),
                weapon: None,
                shooter,
                shooter_typ,
                target,
                target_typ,
                time,
                hit: true,
            });
        }
        self.dead.entry(target_oid).or_insert(time);
    }

    pub fn shot(&mut self, db: &Db, now: DateTime<Utc>, e: &ShotEvent) -> Result<()> {
        // Only the event's own fields: no call into the weapon, so this is
        // safe for every shooter, ground and ship included.
        if let (Some(name), Some(u)) = (e.weapon_name.as_ref(), e.initiator.as_ref())
            && let Ok(oid) = u.object_id()
        {
            self.last_release.insert(oid.clone(), (name.clone(), now));
            if let Some(who) = shooter(db, oid)
                && let Ok(p) = u.get_point()
            {
                self.releases.retain(|r| now - r.time <= RELEASE_WINDOW);
                self.releases.push(Release {
                    shooter: who,
                    shooter_typ: u
                        .get_type_name()
                        .ok()
                        .map(|s| dcso3::String::from(s.as_str())),
                    weapon: name.clone(),
                    at: (p.0.x, p.0.z),
                    time: now,
                });
            }
        }
        // A shot with no weapon name can't match an exclusion entry, so it
        // falls through to the normal path -- same as any unlisted weapon.
        if let Some(name) = e.weapon_name.as_ref()
            && db.ephemeral.cfg.weapon_target_exclusions.contains(name)
        {
            return Ok(());
        }
        // Calling weapon.get_target() on a weapon that targets a ground point
        // rather than a unit object hard-crashes DCS inside
        // wAmmunitionGuided::Target_ID -- no Lua error, a straight access
        // violation that takes the whole server down. Ground units (artillery,
        // MLRS), ships firing FireAtPoint, and *ballistic weapons that fire a
        // second shot event with the rocket itself as initiator* (Scud /
        // Iskander cluster warheads -- initiator category then comes back as
        // something other than a real aircraft) all hit this.
        //
        // So this is an allow-list, not a deny-list: only proceed when the
        // initiator is unambiguously an Airplane or Helicopter AND we can
        // resolve it to a unit we actually know about. Anything else -- ground,
        // ship, structure, a weapon masquerading as a unit, an errored
        // category lookup -- bails before get_target() is ever called.
        // (a shooter already gone when the event arrives can't be attributed)
        let initiator = some!(e.initiator.as_ref());
        let category = ok!(initiator.get_category());
        if category != UnitCategory::Airplane && category != UnitCategory::Helicopter {
            return Ok(());
        }
        let initiator_oid = ok!(initiator.object_id());
        let initiator_uid = *some!(db.ephemeral.get_uid_by_object_id(&initiator_oid));
        let initiator_unit = ok!(db.unit(&initiator_uid));
        // Second line of defence for the crash the comment above describes.
        // `get_category()` on a China-Asset-Pack / modded ballistic launcher
        // (Scud_B, CHAP_9K720, ...) has been seen to come back as Airplane,
        // which slips a ground SSM shot past the category gate and straight
        // into the get_target() access violation that takes the whole server
        // down (`weapon_target_exclusions` only matches by display name and
        // missed e.g. "Scud R-17"). Surface-to-surface artillery and SSM/coastal
        // launchers fire at ground points, never at a unit we attribute a kill
        // to -- skip their shots outright. SAM launchers also carry `Launcher`
        // but they DO target aircraft, so keep tracking those.
        let itags = &initiator_unit.tags.0;
        if itags.contains(UnitTag::Artillery)
            || (itags.contains(UnitTag::Launcher) && !itags.contains(UnitTag::SAM))
        {
            return Ok(());
        }
        // Third line, from our own data instead of DCS's: only an aircraft's
        // shot is worth a target lookup. A destroyer's Tomahawk got past the
        // category gate above (Oct 8, vs1: ship fires FireAtPoint -> shot
        // event -> get_target() -> access violation, server down on every
        // naval strike once ships actually started firing).
        if !(itags.contains(UnitTag::Aircraft) || itags.contains(UnitTag::Helicopter)) {
            return Ok(());
        }
        // Last line, from the weapon itself: air-to-air missiles only. They are
        // guided on a unit or on nothing, never on a map point. An aircraft's
        // bombs, ALCMs and ground-attack missiles can all fly at a point (Oct
        // 27, vs1: an AI F-117A's GBU-27 on a Bombing point -> get_target()
        // -> access violation). Their kills are credited from the hit and
        // kill events instead, which name the shooter.
        match e.weapon.get_weapon_desc() {
            Ok(d) if d.missile_category == Some(MissileCategory::Aam) => (),
            _ => return Ok(()),
        }
        let target = ok!(some!(e.weapon.get_target()?).as_unit());
        let target_oid = target.object_id()?;
        if self.dead.contains_key(&target_oid)
            || self.recently_dead.contains_key(&target_oid)
        {
            return Ok(());
        }
        let shooter = some!(shooter(db, initiator.object_id()?));
        let shooter_typ =
            initiator.get_type_name().ok().map(|s| dcso3::String::from(s.as_str()));
        let target_typ = target.get_type_name()?;
        let target = some!(who(db, target_oid.clone()));
        self.by_target.entry(target_oid).or_default().push(Shot {
            weapon_name: e.weapon_name.clone(),
            weapon: Some(e.weapon.object_id()?),
            shooter,
            shooter_typ,
            target,
            target_typ,
            time: now,
            hit: false,
        });
        Ok(())
    }

    pub fn hit(
        &mut self,
        db: &Db,
        now: DateTime<Utc>,
        dead: bool,
        target: &Unit,
        shooter: &Unit,
        weapon_name: Option<String>,
    ) -> Result<()> {
        let target_oid = target.object_id()?;
        if self.dead.contains_key(&target_oid)
            || self.recently_dead.contains_key(&target_oid)
        {
            return Ok(());
        }
        let target_typ = target.get_type_name()?;
        let shooter_typ =
            shooter.get_type_name().ok().map(|s| dcso3::String::from(s.as_str()));
        let shooter_oid = shooter.object_id()?;
        let weapon_name = weapon_name.or_else(|| self.released_by(&shooter_oid, now));
        let shooter = some!(self::shooter(db, shooter_oid));
        let target = some!(who(db, target_oid.clone()));
        self.by_target.entry(target_oid.clone()).or_default().push(Shot {
            weapon_name,
            weapon: None,
            shooter,
            shooter_typ,
            target,
            target_typ,
            time: now,
            hit: true,
        });
        if dead {
            self.dead.insert(target_oid, now);
        }
        Ok(())
    }

    /// A hit DCS reported with no shooter, and whose weapon could not name
    /// its launcher either. Cluster bomblets (a JSOW-A's BLU-97s, CBUs) hit
    /// like this: the dispenser that knew who dropped it is gone. Without
    /// this the hit was dropped, and a target the bomblets killed never
    /// reached the kill feed. Credit the nearest recent enemy release.
    pub fn hit_unattributed(
        &mut self,
        db: &Db,
        now: DateTime<Utc>,
        dead: bool,
        target: &Unit,
        weapon_name: Option<String>,
    ) -> Result<()> {
        let target_oid = target.object_id()?;
        if self.dead.contains_key(&target_oid)
            || self.recently_dead.contains_key(&target_oid)
        {
            return Ok(());
        }
        let target_who = some!(who(db, target_oid.clone()));
        let p = target.get_point()?;
        let r =
            some!(pick_release(&self.releases, *target_who.side(), (p.0.x, p.0.z), now))
                .clone();
        let target_typ = target.get_type_name()?;
        self.by_target.entry(target_oid.clone()).or_default().push(Shot {
            // the dispenser's name, not the bomblet's
            weapon_name: Some(r.weapon).or(weapon_name),
            weapon: None,
            shooter: r.shooter,
            shooter_typ: r.shooter_typ,
            target: target_who,
            target_typ,
            time: now,
            hit: true,
        });
        if dead {
            self.dead.insert(target_oid, now);
        }
        Ok(())
    }

    /// The weapon `shooter` released last, if it is recent enough to be what
    /// just hit.
    fn released_by(
        &self,
        shooter: &DcsOid<ClassUnit>,
        now: DateTime<Utc>,
    ) -> Option<String> {
        self.last_release
            .get(shooter)
            .filter(|(_, t)| now - *t <= RELEASE_WINDOW)
            .map(|(name, _)| name.clone())
    }

    pub fn bring_out_your_dead(&mut self, now: DateTime<Utc>) -> Vec<Dead> {
        let mut dead = Vec::with_capacity(self.dead.len());
        for (target, time) in self.dead.drain() {
            if let Some(shots) = self.by_target.remove(&target)
                && !shots.is_empty()
            {
                let victim = shots[0].target.clone();
                dead.push(Dead { victim, time, shots });
            }
            self.recently_dead.insert(target, time);
        }
        const FIVE_MIN: Duration = Duration::minutes(5);
        const THIRTY_MIN: Duration = Duration::minutes(30);
        self.recently_dead.retain(|_, t| now - *t <= FIVE_MIN);
        if now - self.last_gc >= THIRTY_MIN {
            self.last_gc = now;
            self.last_release.retain(|_, (_, t)| now - *t <= RELEASE_WINDOW);
            self.releases.retain(|r| now - r.time <= RELEASE_WINDOW);
            self.by_target.retain(|_, shots| {
                shots.retain(|shot| now - shot.time <= THIRTY_MIN);
                !shots.is_empty()
            });
        }
        dead
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use bfprotocols::db::group::{GroupId, UnitId};
    use std::marker::PhantomData;

    fn t(secs: i64) -> DateTime<Utc> {
        Utc.timestamp_opt(1_760_000_000 + secs, 0).unwrap()
    }

    fn release(id: u64, side: Side, at: (f64, f64), time: DateTime<Utc>) -> Release {
        Release {
            shooter: Who::AI {
                unit: DcsOid { id, class: "Unit".into(), t: PhantomData },
                side,
                gid: GroupId::from(1),
                uid: UnitId::from(1),
                ucid: None,
            },
            shooter_typ: Some("FA-18C_hornet".into()),
            weapon: format!("weapon {id}").into(),
            at,
            time,
        }
    }

    fn picked(rs: &[Release], now: DateTime<Utc>) -> Option<u64> {
        pick_release(rs, Side::Red, (0., 0.), now).map(|r| r.shooter.unit().id)
    }

    #[test]
    fn the_nearest_enemy_release_gets_the_hit() {
        let rs = vec![
            release(1, Side::Blue, (90_000., 0.), t(0)),
            release(2, Side::Blue, (30_000., 10_000.), t(10)),
            release(3, Side::Blue, (60_000., 0.), t(20)),
        ];
        assert_eq!(picked(&rs, t(60)), Some(2));
    }

    #[test]
    fn friendly_old_and_far_releases_do_not() {
        let rs = vec![
            // the target's own side
            release(1, Side::Red, (1_000., 0.), t(50)),
            // too long ago
            release(2, Side::Blue, (2_000., 0.), t(0) - Duration::minutes(6)),
            // too far away to have got there
            release(3, Side::Blue, (200_000., 0.), t(50)),
        ];
        assert_eq!(picked(&rs, t(60)), None);
    }
}
