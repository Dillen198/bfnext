//! Which hostile air contacts are worth an unprompted call to a flight.
//!
//! Shared by bflib's EWR text report and bfdb's voice GCI so the two agree on
//! what a "threat" is. The rule, after SkyEye's threat monitoring:
//!
//! * Every flight has a **call radius**. The player can set one ("-gci radius
//!   20"); then nothing beyond it is ever called unprompted. Left on auto, the
//!   radius is worked out per contact from what it can shoot and how fast it
//!   is closing: about 25-30 nm for a fighter with radar missiles, more for a
//!   Phoenix or R-33 carrier, [`AUTO_MIN_NM`] for helicopters, bombers and
//!   guns-only types, never more than the server's ceiling.
//! * Inside the radius a contact is called only when it is pointed at the
//!   flight (hot or flanking) or already inside its own weapons reach.
//!   Beaming and cold contacts outside their reach are left to PICTURE.
//! * It is a **threat** (the urgent call) inside [`ALWAYS_THREAT_NM`], or
//!   inside its weapons reach (plus [`LOOKAHEAD_SECS`] of closure) while not
//!   running away.
//!
//! Requests (PICTURE, BOGEY DOPE, the F10 report) are not filtered by this.

use crate::gci::GciAspect;

/// Any hostile this close is a threat whatever it is doing.
pub const ALWAYS_THREAT_NM: f64 = 5.0;
/// Smallest automatic radius: a hot contact of any kind is called inside it.
pub const AUTO_MIN_NM: f64 = 15.0;
/// Default ceiling of the automatic radius.
pub const AUTO_MAX_NM: f64 = 40.0;
/// Seconds of closure added to a contact's weapons reach: a fighter 30 s from
/// being able to shoot is already worth a call.
pub const LOOKAHEAD_SECS: f64 = 30.0;
/// Bounds of a radius a player can set.
pub const PLAYER_MIN_NM: u16 = 5;
pub const PLAYER_MAX_NM: u16 = 160;

const M_PER_NM: f64 = 1852.0;

/// Contact class as carried on the GCI picture (`GciContact::class`).
pub const CLASS_UNKNOWN: u8 = 0;
pub const CLASS_FIGHTER: u8 = 1;
pub const CLASS_BOMBER: u8 = 2;
pub const CLASS_HELICOPTER: u8 = 3;

/// Rough head-on air-to-air reach in nm by DCS type name, first match wins
/// (so longer prefixes come first). Not a missile model: the range a
/// controller would treat as "can shoot you" for a co-altitude head-on shot.
const REACH: &[(&str, f64)] = &[
    // Before "f-1": the F-117 carries nothing for air-to-air.
    ("f-117", 0.0),
    // Long-range missile carriers.
    ("mig-31", 50.0),
    ("f-14", 45.0),
    ("mig-25", 25.0),
    // Fox 3 / long Fox 1.
    ("f-15", 25.0),
    ("f-16", 25.0),
    ("fa-18", 25.0),
    ("f/a-18", 25.0),
    ("ef-2000", 25.0),
    ("eurofighter", 25.0),
    ("jf-17", 25.0),
    ("j-11", 25.0),
    ("su-27", 25.0),
    ("su-30", 25.0),
    ("su-33", 25.0),
    ("su-35", 25.0),
    ("su-57", 25.0),
    ("mig-29", 22.0),
    ("m-2000", 20.0),
    ("mirage-2000", 20.0),
    ("m2000", 20.0),
    // Fox 1 era.
    ("f-4", 15.0),
    ("mig-23", 15.0),
    ("mirage-f1", 12.0),
    ("mirage f1", 12.0),
    ("f-1", 12.0),
    ("j-8", 12.0),
    // Fox 2 and guns.
    ("f-5", 6.0),
    ("mig-21", 6.0),
    ("av8b", 6.0),
    ("av-8", 6.0),
    ("ajs37", 6.0),
    ("ajs-37", 6.0),
    ("a-4", 5.0),
    ("mig-19", 4.0),
    ("a-10", 3.0),
    ("su-25", 3.0),
    ("l-39", 3.0),
    ("c-101", 3.0),
    ("mb-339", 3.0),
    ("mig-15", 1.0),
    ("f-86", 1.0),
    ("p-51", 1.0),
    ("p-47", 1.0),
    ("spitfire", 1.0),
    ("bf-109", 1.0),
    ("fw-190", 1.0),
    ("i-16", 1.0),
    ("mosquito", 1.0),
    // Attack helicopters with air-to-air missiles.
    ("ah-64", 2.0),
    ("ka-50", 2.0),
    ("ka-52", 2.0),
    ("mi-24", 2.0),
    ("mi-28", 2.0),
    // No air-to-air weapons worth calling a threat.
    ("b-1", 0.0),
    ("b-52", 0.0),
    ("tu-", 0.0),
    ("kc-", 0.0),
    ("kc1", 0.0),
    ("il-", 0.0),
    ("c-130", 0.0),
    ("c-17", 0.0),
    ("an-", 0.0),
    ("e-3", 0.0),
    ("e-2", 0.0),
    ("a-50", 0.0),
    ("s-3", 0.0),
    ("mq-", 0.0),
    ("rq-", 0.0),
];

/// Air-to-air reach in nm of a contact, from its DCS type when known and its
/// class otherwise.
pub fn weapon_reach_nm(type_name: Option<&str>, class: u8) -> f64 {
    if let Some(t) = type_name {
        let t = t.trim().to_ascii_lowercase();
        if let Some((_, r)) = REACH.iter().find(|(p, _)| t.starts_with(p)) {
            return *r;
        }
    }
    match class {
        CLASS_FIGHTER => 20.0,
        CLASS_BOMBER => 0.0,
        CLASS_HELICOPTER => 2.0,
        _ => 15.0,
    }
}

/// Closing speed in m/s between a flight and a contact, positive when the
/// range is shrinking. Bearings and headings are degrees in one frame (true
/// or magnetic, as long as both match); `brg` is from the flight to the
/// contact.
pub fn closure_ms(brg: f64, own_hdg: f64, own_spd: f64, c_hdg: f64, c_spd: f64) -> f64 {
    let own = own_spd * (own_hdg - brg).to_radians().cos();
    let theirs = c_spd * (c_hdg - (brg + 180.0)).to_radians().cos();
    own + theirs
}

/// The contact's reach plus what its closure covers in [`LOOKAHEAD_SECS`].
pub fn threat_reach_nm(reach_nm: f64, closure_ms: f64) -> f64 {
    reach_nm + closure_ms.max(0.0) * LOOKAHEAD_SECS / M_PER_NM
}

/// The automatic call radius for one contact: its threat reach, held between
/// [`AUTO_MIN_NM`] and `max_nm`.
pub fn auto_radius_nm(reach_nm: f64, closure_ms: f64, max_nm: f64) -> f64 {
    let max_nm = max_nm.max(AUTO_MIN_NM);
    threat_reach_nm(reach_nm, closure_ms).clamp(AUTO_MIN_NM, max_nm)
}

/// A radius a player asked for, held to sane bounds. `0` means "auto".
pub fn player_radius(nm: u16) -> Option<u16> {
    (nm != 0).then(|| nm.clamp(PLAYER_MIN_NM, PLAYER_MAX_NM))
}

/// What an unprompted call about a contact may be.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Callable {
    /// Say nothing about it unless asked.
    No,
    /// Worth telling the flight about (new group, updates).
    Aware,
    /// A danger now: the THREAT call.
    Threat,
}

/// Everything [`assess`] needs about one contact.
#[derive(Debug, Clone, Copy)]
pub struct ThreatInput<'a> {
    pub range_m: f64,
    pub aspect: GciAspect,
    pub type_name: Option<&'a str>,
    pub class: u8,
    /// From [`closure_ms`].
    pub closure_ms: f64,
}

/// The radius used for this contact: the player's own when they set one,
/// otherwise the automatic one under `auto_max_nm`.
pub fn radius_nm(c: &ThreatInput, player_nm: Option<u16>, auto_max_nm: f64) -> f64 {
    match player_nm {
        Some(r) => r as f64,
        None => auto_radius_nm(
            weapon_reach_nm(c.type_name, c.class),
            c.closure_ms,
            auto_max_nm,
        ),
    }
}

/// Should the controller speak about this contact unprompted, and how?
pub fn assess(c: &ThreatInput, player_nm: Option<u16>, auto_max_nm: f64) -> Callable {
    let r = c.range_m / M_PER_NM;
    if r > radius_nm(c, player_nm, auto_max_nm) {
        return Callable::No;
    }
    if r <= ALWAYS_THREAT_NM {
        return Callable::Threat;
    }
    let reach = weapon_reach_nm(c.type_name, c.class);
    let pointed = matches!(c.aspect, GciAspect::Hot | GciAspect::Flank);
    if c.aspect != GciAspect::Cold && r <= threat_reach_nm(reach, c.closure_ms) {
        // Beaming inside its own reach still counts: one turn and it shoots.
        // Beyond plain reach only a contact pointed at the flight does.
        if r <= reach || pointed {
            return Callable::Threat;
        }
    }
    if pointed || r <= reach {
        Callable::Aware
    } else {
        Callable::No
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn nm(n: f64) -> f64 {
        n * M_PER_NM
    }

    fn c(range_nm: f64, aspect: GciAspect, typ: &str, closure: f64) -> ThreatInput<'_> {
        ThreatInput {
            range_m: nm(range_nm),
            aspect,
            type_name: Some(typ),
            class: CLASS_FIGHTER,
            closure_ms: closure,
        }
    }

    #[test]
    fn reach_by_type_and_class() {
        assert_eq!(weapon_reach_nm(Some("F-14B"), CLASS_FIGHTER), 45.0);
        assert_eq!(weapon_reach_nm(Some("FA-18C_hornet"), CLASS_FIGHTER), 25.0);
        assert_eq!(weapon_reach_nm(Some("F-5E-3"), CLASS_FIGHTER), 6.0);
        assert_eq!(weapon_reach_nm(Some("MiG-31"), CLASS_FIGHTER), 50.0);
        assert_eq!(weapon_reach_nm(Some("Tu-22M3"), CLASS_BOMBER), 0.0);
        // Unknown type: the class decides.
        assert_eq!(weapon_reach_nm(Some("Zz-1"), CLASS_FIGHTER), 20.0);
        assert_eq!(weapon_reach_nm(None, CLASS_HELICOPTER), 2.0);
        assert_eq!(weapon_reach_nm(None, CLASS_UNKNOWN), 15.0);
    }

    #[test]
    fn closure_head_on_and_tail_chase() {
        // Head on: we fly north at 200, it flies south at 250, it is north.
        assert!((closure_ms(0.0, 0.0, 200.0, 180.0, 250.0) - 450.0).abs() < 1e-6);
        // It runs away north as fast as we chase.
        assert!(closure_ms(0.0, 0.0, 200.0, 0.0, 200.0).abs() < 1e-6);
        // Beaming contact, we fly away from it: opening.
        assert!(closure_ms(0.0, 180.0, 200.0, 90.0, 250.0) < 0.0);
    }

    #[test]
    fn auto_radius_is_scaled_not_flat() {
        // An AMRAAM fighter closing at 300 m/s: about 30 nm.
        let r = auto_radius_nm(25.0, 300.0, AUTO_MAX_NM);
        assert!((29.0..=31.0).contains(&r), "{r}");
        // A guns-only or bomber contact gets the floor.
        assert_eq!(auto_radius_nm(0.0, 300.0, AUTO_MAX_NM), AUTO_MIN_NM);
        // A Phoenix carrier is held to the ceiling.
        assert_eq!(auto_radius_nm(45.0, 400.0, AUTO_MAX_NM), AUTO_MAX_NM);
        // Opening contacts get no lookahead.
        assert_eq!(auto_radius_nm(25.0, -300.0, AUTO_MAX_NM), 25.0);
    }

    #[test]
    fn far_contacts_are_never_called() {
        // The bug report: fighters 100 nm+ away were being called.
        for a in [GciAspect::Hot, GciAspect::Flank, GciAspect::Beam, GciAspect::Cold] {
            assert_eq!(
                assess(&c(100.0, a, "Su-27", 500.0), None, AUTO_MAX_NM),
                Callable::No
            );
            assert_eq!(
                assess(&c(100.0, a, "MiG-31", 500.0), None, AUTO_MAX_NM),
                Callable::No
            );
        }
    }

    #[test]
    fn player_radius_is_a_hard_limit() {
        let hot = c(25.0, GciAspect::Hot, "F-15C", 400.0);
        assert_eq!(assess(&hot, None, AUTO_MAX_NM), Callable::Threat);
        assert_eq!(assess(&hot, Some(20), AUTO_MAX_NM), Callable::No);
        // A wide radius lets a hot bomber be called well out, but not as a threat.
        let bomber = ThreatInput {
            range_m: nm(50.0),
            aspect: GciAspect::Hot,
            type_name: Some("Tu-22M3"),
            class: CLASS_BOMBER,
            closure_ms: 300.0,
        };
        assert_eq!(assess(&bomber, None, AUTO_MAX_NM), Callable::No);
        assert_eq!(assess(&bomber, Some(60), AUTO_MAX_NM), Callable::Aware);
    }

    #[test]
    fn hot_or_flank_or_inside_reach() {
        // Hot fighter inside its reach: threat. Beaming inside reach: threat.
        assert_eq!(
            assess(&c(20.0, GciAspect::Hot, "F-16C_50", 300.0), None, AUTO_MAX_NM),
            Callable::Threat
        );
        assert_eq!(
            assess(&c(20.0, GciAspect::Beam, "F-16C_50", 0.0), None, AUTO_MAX_NM),
            Callable::Threat
        );
        // Cold inside reach: worth knowing, not a threat.
        assert_eq!(
            assess(&c(20.0, GciAspect::Cold, "F-16C_50", -300.0), None, AUTO_MAX_NM),
            Callable::Aware
        );
        // A Fox-2 fighter hot at 12 nm: called, not yet a threat.
        assert_eq!(
            assess(&c(12.0, GciAspect::Hot, "F-5E-3", 100.0), None, AUTO_MAX_NM),
            Callable::Aware
        );
        // Beaming outside its reach: left to the picture.
        assert_eq!(
            assess(&c(12.0, GciAspect::Beam, "F-5E-3", 0.0), None, AUTO_MAX_NM),
            Callable::No
        );
        // Anything inside 5 nm is a threat, even cold.
        assert_eq!(
            assess(&c(4.0, GciAspect::Cold, "F-5E-3", -100.0), None, AUTO_MAX_NM),
            Callable::Threat
        );
    }

    #[test]
    fn player_radius_bounds() {
        assert_eq!(player_radius(0), None);
        assert_eq!(player_radius(1), Some(PLAYER_MIN_NM));
        assert_eq!(player_radius(20), Some(20));
        assert_eq!(player_radius(999), Some(PLAYER_MAX_NM));
    }
}
