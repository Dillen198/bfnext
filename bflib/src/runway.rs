//! Runway damage (`Cfg::runway_damage`): bombs on an airfield's runway
//! close it, the way a Falcon BMS campaign does. Enough hits in a short
//! time and no fixed wing starts there -- AI launches (`Db::launch_spot`)
//! and ground starts go to another field, players can't take a fixed-wing
//! slot there -- until it is repaired.
//!
//! DCS has no impact event, so each bomb is followed from its Shot event
//! (`RunwayDamage::shot`) until its weapon object is gone; where it hit is
//! its last fix carried down to the ground along its last velocity. That
//! point counts if the terrain says it is runway surface and it lies on an
//! enemy airfield (`RunwayDamage::tick`). Nothing here spawns or destroys
//! anything: the Shot event only records, the main loop does the rest.

use crate::db::Db;
use bfprotocols::cfg::RunwayDamageCfg;
use chrono::prelude::*;
use dcso3::{
    LuaVec2, MizLua, Vector2, Vector3,
    coalition::Side,
    land::{Land, SurfaceType},
    object::{DcsObject, DcsOid},
    weapon::{ClassWeapon, Weapon, WeaponCategory},
};
use log::{info, warn};

/// Bombs followed at once; a carpet of them beyond this goes untracked.
const MAX_TRACKED: usize = 400;
/// A bomb older than this is dropped (a stuck weapon object).
const MAX_FLIGHT_SECS: i64 = 180;
/// An airfield's runways lie within this of its objective's centre.
const FIELD_RADIUS_M: f64 = 5_000.;
const G: f64 = 9.81;

#[derive(Debug)]
struct Bomb {
    oid: DcsOid<ClassWeapon>,
    /// The side that dropped it.
    side: Side,
    launched: DateTime<Utc>,
    /// The last fix: position, velocity.
    last: Option<(Vector3, Vector3)>,
}

#[derive(Debug, Default)]
pub(crate) struct RunwayDamage {
    bombs: Vec<Bomb>,
}

/// Record `hit` in an airfield's recent hits (dropping those outside the
/// window); true when that makes enough to close it.
pub(crate) fn record_hit(
    hits: &mut Vec<DateTime<Utc>>,
    now: DateTime<Utc>,
    cfg: &RunwayDamageCfg,
) -> bool {
    let window = chrono::Duration::minutes(cfg.window_mins as i64);
    hits.retain(|t| now - *t < window);
    hits.push(now);
    hits.len() as u32 >= cfg.hits_to_close.max(1)
}

/// How long a runway stays closed: `closed_mins` with full logistics, up to
/// half as long again with none.
pub(crate) fn closed_for(cfg: &RunwayDamageCfg, logi: u8) -> chrono::Duration {
    let lack = 1. - logi.min(100) as f64 / 100.;
    chrono::Duration::seconds((cfg.closed_mins as f64 * 60. * (1. + 0.5 * lack)) as i64)
}

/// Where a falling object at `p` with velocity `v` meets the ground at
/// height `ground`, under gravity: DCS (x, z) as a Vector2 (x north, y
/// east). Climbing or level, it is carried along until it comes down.
pub(crate) fn predict_impact(p: Vector3, v: Vector3, ground: f64) -> Vector2 {
    let h = (p.y - ground).max(0.);
    // h + vy t - g t^2 / 2 = 0
    let t = (v.y + (v.y * v.y + 2. * G * h).sqrt()) / G;
    Vector2::new(p.x + v.x * t, p.z + v.z * t)
}

impl RunwayDamage {
    /// A Shot event: follow it if it is a bomb and runway damage is on.
    pub(crate) fn shot(
        &mut self,
        db: &Db,
        weapon: &Weapon,
        side: Option<Side>,
        now: DateTime<Utc>,
    ) {
        if db.ephemeral.cfg.runway_damage.is_none() || self.bombs.len() >= MAX_TRACKED {
            return;
        }
        let Some(side) = side.filter(|s| *s != Side::Neutral) else { return };
        let bomb = weapon
            .get_weapon_desc()
            .is_ok_and(|d| d.category == Some(WeaponCategory::Bomb));
        if !bomb {
            return;
        }
        if let Ok(oid) = weapon.object_id() {
            self.bombs.push(Bomb { oid, side, launched: now, last: None });
        }
    }

    /// Once a main-loop pass: update every bomb in the air, and for each one
    /// that has hit, see if it hit a runway. Returns the messages to send:
    /// one per runway this closed.
    pub(crate) fn tick(
        &mut self,
        lua: MizLua,
        db: &mut Db,
        now: DateTime<Utc>,
    ) -> Vec<String> {
        if self.bombs.is_empty() {
            return vec![];
        }
        let land = match Land::singleton(lua) {
            Ok(l) => l,
            Err(e) => {
                warn!("runway damage: no land: {e:?}");
                return vec![];
            }
        };
        let mut landed: Vec<(Side, Vector3, Vector3)> = vec![];
        self.bombs.retain_mut(|b| {
            if (now - b.launched).num_seconds() > MAX_FLIGHT_SECS {
                return false;
            }
            let fix = Weapon::get_instance(lua, &b.oid)
                .and_then(|w| Ok((w.get_point()?, w.get_velocity()?)));
            match fix {
                Ok((p, v)) => {
                    b.last = Some((p.0, v.0));
                    true
                }
                // gone: it went off (or DCS cleaned it up)
                Err(_) => {
                    if let Some((p, v)) = b.last {
                        landed.push((b.side, p, v));
                    }
                    false
                }
            }
        });
        let mut msgs = vec![];
        for (side, p, v) in landed {
            let ground = land.get_height(LuaVec2(Vector2::new(p.x, p.z))).unwrap_or(0.);
            let at = predict_impact(p, v, ground);
            if land.get_surface_type(LuaVec2(at)).ok() != Some(SurfaceType::Runway) {
                continue;
            }
            // the enemy airfield it lies on
            let field = db
                .objectives()
                .filter(|(_, o)| {
                    o.is_airbase() && o.owner != side && o.owner != Side::Neutral
                })
                .map(|(id, o)| {
                    (
                        *id,
                        o.name.clone(),
                        o.logi(),
                        na::distance(&o.pos().into(), &at.into()),
                    )
                })
                .filter(|(_, _, _, d)| *d <= FIELD_RADIUS_M)
                .min_by(|a, b| a.3.total_cmp(&b.3));
            let Some((oid, name, logi, _)) = field else { continue };
            info!("runway damage: {side:?} bomb on {name}'s runway");
            if let Some(until) = db.ephemeral.note_runway_hit(oid, now, logi) {
                let mins = (until - now).num_minutes();
                info!("runway damage: {name}'s runway closed until {until}");
                msgs.push(format!(
                    "{name}'s runway is cratered: no fixed-wing departures for about {mins} minutes while it is repaired."
                ));
            }
        }
        msgs
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn t(m: i64) -> DateTime<Utc> {
        DateTime::from_timestamp(1_800_000_000, 0).unwrap() + chrono::Duration::minutes(m)
    }

    #[test]
    fn hits_close_a_runway_inside_the_window() {
        let cfg = RunwayDamageCfg::default();
        let mut hits = vec![];
        assert!(!record_hit(&mut hits, t(0), &cfg));
        assert!(!record_hit(&mut hits, t(5), &cfg));
        // the first hit has aged out: still two
        assert!(!record_hit(&mut hits, t(21), &cfg));
        assert!(record_hit(&mut hits, t(22), &cfg));
    }

    #[test]
    fn repair_takes_longer_with_less_logistics() {
        let cfg = RunwayDamageCfg::default();
        assert_eq!(closed_for(&cfg, 100).num_minutes(), 45);
        assert_eq!(closed_for(&cfg, 0).num_minutes(), 67);
        assert_eq!(closed_for(&cfg, 50).num_minutes(), 56);
    }

    #[test]
    fn falling_bombs_land_ahead_of_their_last_fix() {
        // dropped level at 1000 m, 200 m/s north: about 14.3 s to fall
        let at =
            predict_impact(Vector3::new(0., 1000., 0.), Vector3::new(200., 0., 0.), 0.);
        assert!((at.x - 2857.).abs() < 5., "{at:?}");
        assert!(at.y.abs() < 1e-6);
        // diving at the ground, 50 m up: a fraction of a second
        let at = predict_impact(
            Vector3::new(100., 150., 50.),
            Vector3::new(150., -150., 0.),
            100.,
        );
        assert!(at.x > 100. && at.x < 160., "{at:?}");
        // already on (or under) the ground: where it is
        let at =
            predict_impact(Vector3::new(10., 0., 20.), Vector3::new(100., -50., 0.), 5.);
        assert_eq!((at.x, at.y), (10., 20.));
    }
}
