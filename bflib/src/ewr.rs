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

EWR SYSTEM CONFIGURATION:
The EWR system supports two modes controlled by the 'ewr_mode' configuration option:
- EwrMode::Original: Original implementation with immediate track updates and complex reporting timing
- EwrMode::Delayed: Modified implementation with configurable delay on track updates and simplified reporting

The delay is controlled by the 'ewr_delay' configuration option (in seconds, default: 60).
The default mode is EwrMode::Original to maintain backward compatibility.
*/

use crate::{
    db::{
        Db,
        objective::ObjGroupClass,
        player::{InstancedPlayer, Player},
    },
    landcache::LandCache,
};
use anyhow::Result;
use bfprotocols::{
    cfg::{EwrMode, IadnConfig, RadarBand, RadarPhysicsCfg, SensorType, UnitTag},
    db::group::GroupId,
    stats::{DetectionSource, EnId, Stat},
};
use chrono::prelude::*;
use compact_str::{CompactString, format_compact};
use dcso3::{
    MizLua, Position3, Vector2, Vector3, azumith2d_to, azumith3d, azumith3d_to,
    coalition::Side,
    land::Land,
    net::Ucid,
    object::{DcsObject, DcsOid},
    radians_to_degrees,
    unit::Unit,
    weapon::{ClassWeapon, Weapon},
};
use enumflags2::BitFlags;
use fxhash::FxHashMap;
use smallvec::{SmallVec, smallvec};
use std::fmt;

/// Bitmask recording which sensor type(s) detected a track.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct DetectedBy(u8);

impl DetectedBy {
    pub const GROUND: DetectedBy = DetectedBy(0b01);
    pub const AIRBORNE: DetectedBy = DetectedBy(0b10);

    pub fn with(self, other: DetectedBy) -> Self {
        DetectedBy(self.0 | other.0)
    }

    /// A ground-based sensor contributed to this track.
    pub fn is_ground(self) -> bool {
        self.0 & Self::GROUND.0 != 0
    }

    /// An airborne sensor (AWACS) contributed to this track.
    pub fn is_airborne(self) -> bool {
        self.0 & Self::AIRBORNE.0 != 0
    }

    fn label(self) -> &'static str {
        match self.0 {
            0b01 => "[G]",
            0b10 => "[A]",
            _ => "[GA]",
        }
    }
}

/// Aspect of the contact relative to the observing player.
/// HOT = nose-on, COLD = tail-on, FLANK/BEAM = crossing.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Aspect {
    Hot,
    FlankLeft,
    FlankRight,
    BeamLeft,
    BeamRight,
    Cold,
}

impl Aspect {
    /// The four-way aspect the GCI and the threat filter use.
    pub fn gci(self) -> bfprotocols::gci::GciAspect {
        use bfprotocols::gci::GciAspect;
        match self {
            Aspect::Hot => GciAspect::Hot,
            Aspect::FlankLeft | Aspect::FlankRight => GciAspect::Flank,
            Aspect::BeamLeft | Aspect::BeamRight => GciAspect::Beam,
            Aspect::Cold => GciAspect::Cold,
        }
    }

    /// Compute aspect from the contact's heading and the bearing from player to contact.
    /// `bearing_to_contact` and `contact_heading` are both in degrees (0–360, north-up).
    /// `pos` is the player's 2D position, `cpos` is the contact's 2D position (DCS XZ plane).
    fn compute(
        bearing_to_contact: f64,
        contact_heading: f64,
        pos: Vector2,
        cpos: Vector2,
    ) -> Self {
        // Reciprocal: direction FROM contact TO player
        let reciprocal = (bearing_to_contact + 180.0) % 360.0;
        // Angular difference between contact heading and the line back to the player (0–180°)
        let mut diff = (contact_heading - reciprocal).abs() % 360.0;
        if diff > 180.0 {
            diff = 360.0 - diff;
        }
        // Left/right: 2D cross product of the contact's heading and the
        // contact-to-player vector. DCS world x is NORTH and z is EAST
        // (`azumith2d` is atan2(z, x)), so Vector2.x = north, Vector2.y = east.
        // This used to take x as east, which made the product a mix of dot and
        // cross terms and called left/right by quadrant, not by side.
        let hdg_rad = contact_heading.to_radians();
        let h_n = hdg_rad.cos();
        let h_e = hdg_rad.sin();
        let d_n = pos.x - cpos.x;
        let d_e = pos.y - cpos.y;
        // In an (east, north) frame, > 0 = the player is counter-clockwise of
        // the heading, i.e. on the contact's LEFT.
        let cross = h_e * d_n - h_n * d_e;
        let left = cross > 0.0;
        match diff as u32 {
            0..=30 => Aspect::Hot,
            31..=60 => {
                if left {
                    Aspect::FlankLeft
                } else {
                    Aspect::FlankRight
                }
            }
            61..=120 => {
                if left {
                    Aspect::BeamLeft
                } else {
                    Aspect::BeamRight
                }
            }
            _ => {
                if diff >= 150.0 {
                    Aspect::Cold
                } else if left {
                    Aspect::FlankLeft
                } else {
                    Aspect::FlankRight
                }
            }
        }
    }

    fn label(self) -> &'static str {
        match self {
            Aspect::Hot => "HOT      ",
            Aspect::FlankLeft => "FLANK L  ",
            Aspect::FlankRight => "FLANK R  ",
            Aspect::BeamLeft => "BEAM  L  ",
            Aspect::BeamRight => "BEAM  R  ",
            Aspect::Cold => "COLD     ",
        }
    }
}

#[derive(Debug, Clone)]
pub struct GibBraa {
    pub bearing: u16,
    pub range: u32,
    pub altitude: u32,
    pub heading: u16,
    pub speed: u16,
    pub age: u16,
    pub aspect: Aspect,
    pub units: EwrUnits,
    pub stale: bool,
    pub detected_by: DetectedBy,
    /// What the contact is, as GCI names it ("Fulcrum", "MQ-9 Reaper").
    /// `None` when the type can't be resolved.
    pub typ: Option<CompactString>,
    /// How much of a threat the contact is; the text report lists the
    /// biggest threats first.
    pub threat: ThreatClass,
    /// Aircraft in this row's group: nearby contacts flying together are
    /// reported once, as "2x Fulcrum".
    pub count: u8,
    converted: bool,
}

/// Coarse threat ordering for the text report: fighters first, then other
/// armed aircraft, then helicopters, then support (AWACS, tankers,
/// transports, drones). Variant order is sort order.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum ThreatClass {
    Fighter,
    Attack,
    Helicopter,
    Support,
}

impl ThreatClass {
    /// Classify an aircraft from its classification tags and DCS type name.
    /// The campaign cfg tags most types only `Aircraft` / `Helicopter` /
    /// `AWACS` (and AI CAP flights `CAP`), so the type name fills in the
    /// fighter / attack / support split the tags don't carry.
    pub fn of(tags: BitFlags<UnitTag>, typ: Option<&str>) -> Self {
        let t = typ.map(|t| t.to_ascii_lowercase()).unwrap_or_default();
        let any = |names: &[&str]| names.iter().any(|n| t.contains(n));
        // Helicopters before support: "ka-50" contains "a-50" (Mainstay).
        if tags.contains(UnitTag::Helicopter)
            || any(&[
                "ka-", "mi-", "ah-", "uh-", "ch-", "oh-", "oh58", "mh-", "sh-60", "sa342",
            ])
        {
            ThreatClass::Helicopter
        } else if tags.contains(UnitTag::AWACS)
            || tags.contains(UnitTag::Unarmed)
            || any(&[
                "kc-",
                "kc130",
                "kc135",
                "il-78",
                "tanker",
                "e-3",
                "e-2",
                "a-50",
                "kj-2000",
                "c-130",
                "c-17",
                "c-47",
                "il-76",
                "an-12",
                "an-26",
                "an-30",
                "yak-40",
                "mq-",
                "rq-",
                "wingloong",
                "predator",
                "reaper",
                "drone",
                "uav",
            ])
        {
            ThreatClass::Support
        } else if tags.contains(UnitTag::CAP)
            || any(&[
                "f-14",
                "f-15",
                "f-16",
                "fa-18",
                "f/a-18",
                "f-18",
                "f-4",
                "f-5",
                "f-86",
                "f-35",
                "mig-15",
                "mig-19",
                "mig-21",
                "mig-23",
                "mig-25",
                "mig-29",
                "mig-31",
                "su-27",
                "su-30",
                "su-33",
                "su-35",
                "su-57",
                "j-11",
                "j-10",
                "jf-17",
                "m-2000",
                "mirage",
                "jas39",
                "gripen",
                "eurofighter",
                "rafale",
            ])
        {
            ThreatClass::Fighter
        } else {
            ThreatClass::Attack
        }
    }
}

/// Age at which a track is considered stale (data may be old) but still reported.
pub const STALE_AGE_SECS: i64 = 60;
/// Age at which a track is dropped from the table entirely.
pub const DROP_AGE_SECS: i64 = 120;

/// BRG and HDG are magnetic in the text report (see `Ewr::where_chicken`).
/// Imperial altitude is in angels (thousands of feet, "A23.8" = 23,800 ft).
pub const HEADER: &str =
    "   BRG°M      RNG      ALT      SPD      HDG°M      AGE  ASPECT    SRC   TYPE";

impl fmt::Display for GibBraa {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (range_u, speed_u) = match self.units {
            EwrUnits::Imperial => ("nm", "kts "),
            EwrUnits::Metric => ("km", "km/h"),
        };
        let altitude = match self.units {
            // `convert` leaves imperial altitude in feet, rounded to 100.
            EwrUnits::Imperial => format_compact!(
                "A{}.{}",
                self.altitude / 1000,
                (self.altitude % 1000) / 100
            ),
            EwrUnits::Metric => format_compact!("{}m ", self.altitude),
        };
        let stale = if self.stale { "*" } else { " " };
        write!(
            f,
            "{}{:>6} {:>6}{} {:>8} {:>6}{} {:>6} {:>6}s {} {}   {}{}",
            stale,
            self.bearing,
            self.range,
            range_u,
            altitude,
            self.speed,
            speed_u,
            self.heading,
            self.age,
            self.aspect.label(),
            self.detected_by.label(),
            if self.count > 1 { format_compact!("{}x ", self.count) } else { "".into() },
            self.typ.as_deref().unwrap_or("?"),
        )
    }
}

impl GibBraa {
    fn convert(&mut self, unit: EwrUnits) {
        if self.converted {
            return;
        }
        self.converted = true;
        match unit {
            EwrUnits::Metric => {
                self.range /= 1000;
                self.speed =
                    ((((self.speed as f64) * 3.6) / 100.0).round() * 100.0) as u16;
                if self.altitude < 1000 {
                    self.altitude =
                        ((self.altitude as f64 / 100.0).round() * 100.0) as u32;
                } else {
                    self.altitude =
                        ((self.altitude as f64 / 1000.0).round() * 1000.0) as u32;
                }
            }
            EwrUnits::Imperial => {
                self.range /= 1852;
                self.speed =
                    ((((self.speed as f64) * 1.94384) / 100.0).round() * 100.0) as u16;
                // Feet to the nearest hundred, shown as angels ("A23.8").
                self.altitude =
                    ((self.altitude as f64 * 3.28084 / 100.0).round() * 100.0) as u32;
            }
        }
        self.units = unit;
    }
}

#[derive(Debug, Clone, Copy, Default)]
struct Track {
    pos: Position3,
    velocity: Vector3,
    last: DateTime<Utc>,
    last_update: DateTime<Utc>,
    side: Side,
    detected_by: DetectedBy,
    was_detected: bool,
    detected: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum EwrUnits {
    #[default]
    Imperial,
    Metric,
}

impl EwrUnits {
    /// The units an airframe's own instruments read in: metric for the
    /// Russian / Soviet (and Czech, Chinese Flanker) types, imperial for
    /// everything else.
    pub fn for_airframe(typ: &str) -> Self {
        let t = typ.to_ascii_lowercase();
        const METRIC: [&str; 10] =
            ["mig-", "su-", "yak-", "ka-", "mi-", "il-", "tu-", "an-", "l-39", "j-11"];
        if METRIC.iter().any(|p| t.starts_with(p)) {
            EwrUnits::Metric
        } else {
            EwrUnits::Imperial
        }
    }
}

/// A friendly aircraft a player has locked up (or fired at): "buddy spike".
/// Refreshed by the radar poll / Shot event while it lasts.
#[derive(Debug, Clone)]
pub struct BuddyLock {
    /// DCS unit name of the friendly, to tell a new lock from the same one.
    pub key: CompactString,
    /// Its position when last seen locked.
    pub pos: Vector3,
    pub typ: Option<CompactString>,
    /// Pilot name when the friendly is a player.
    pub player_name: Option<CompactString>,
    /// The player has fired a missile at it.
    pub shot: bool,
    pub last: DateTime<Utc>,
    last_warned: DateTime<Utc>,
}

/// How long a buddy lock stays live after it was last seen.
const BUDDY_LOCK_FRESH_SECS: i64 = 10;

#[derive(Debug, Clone)]
struct PlayerState {
    enabled: bool,
    units: EwrUnits,
    /// The player picked `units` themselves (F10 or cockpit UI), so taking a
    /// new slot must not reset it to the airframe's default.
    units_explicit: bool,
    buddy: Option<BuddyLock>,
    last: DateTime<Utc>,
    last_spike_warned: DateTime<Utc>,
    /// Live voice GCI: whether this player wants anything to do with the
    /// voice controller at all. Off removes them from the controller's picture
    /// entirely, so they can neither be called nor answered.
    gci_enabled: bool,
    /// Live voice GCI: whether the controller calls *unprompted*. Off keeps
    /// the player in the picture -- so they can still key up and ask for a
    /// bogey dope or a picture -- but the net stays quiet until they do. For
    /// players who can talk and would rather run their own comms; players with
    /// no mic leave it on.
    gci_auto: bool,
    /// Live voice GCI: this player's explicit spoken-unit override. `None`
    /// means bfdb should use the server default.
    gci_units: Option<EwrUnits>,
    /// Live voice GCI: position reference — `Some(0)` BRAA (own aircraft),
    /// `Some(1)` bullseye, `Some(2)` clock, `None` server default.
    gci_ref: Option<u8>,
    /// When each track last went out in an unprompted text report, so the
    /// same group is not reported again inside `REPORT_COOLDOWN_SECS`.
    reported: FxHashMap<EnId, DateTime<Utc>>,
}

impl Default for PlayerState {
    fn default() -> Self {
        Self {
            enabled: true,
            units: EwrUnits::default(),
            units_explicit: false,
            buddy: None,
            last: DateTime::default(),
            last_spike_warned: DateTime::default(),
            gci_enabled: true,
            gci_auto: true,
            gci_units: None,
            gci_ref: None,
            reported: FxHashMap::default(),
        }
    }
}

// ─── IADN: Fused multi-sensor air picture ────────────────────────────────────

/// Stable ID for a fused track (survives across multiple detection updates).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FusedTrackId(u64);

impl FusedTrackId {
    fn new() -> Self {
        use std::sync::atomic::{AtomicU64, Ordering};
        static SEQ: AtomicU64 = AtomicU64::new(1);
        Self(SEQ.fetch_add(1, Ordering::Relaxed))
    }
}

/// Coarse classification of a fused contact.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ContactClass {
    Fighter,
    Bomber,
    Helicopter,
    Unknown,
}

impl ContactClass {
    /// The class number the GCI picture carries (`GciContact::class`).
    pub fn gci_code(self) -> u8 {
        use bfprotocols::gci_threat::*;
        match self {
            ContactClass::Unknown => CLASS_UNKNOWN,
            ContactClass::Fighter => CLASS_FIGHTER,
            ContactClass::Bomber => CLASS_BOMBER,
            ContactClass::Helicopter => CLASS_HELICOPTER,
        }
    }
}

/// Identification-friend-or-foe state for a fused contact.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[allow(dead_code)]
pub enum IffState {
    Friendly,
    Hostile,
    Unknown,
}

/// A fused track combining contributions from multiple sensors.
#[derive(Debug, Clone)]
pub struct FusedTrack {
    pub id: FusedTrackId,
    pub side: Side,
    pub pos: Position3,
    pub velocity: Vector3,
    /// 1-sigma position uncertainty (meters). Decreases with more sensor coverage.
    pub pos_uncertainty_m: f32,
    /// Detection confidence 0.0–1.0; decays without sensor hits.
    pub confidence: f32,
    pub last_detection: DateTime<Utc>,
    pub last_update: DateTime<Utc>,
    pub classification: ContactClass,
    pub iff: IffState,
    /// Accumulated sensor type mask.
    pub detected_by: DetectedBy,
    /// Number of independent sensors currently tracking this contact.
    pub sensor_count: u8,
    /// True when the track is old enough to be marked stale but not yet dropped.
    pub stale: bool,
}

impl FusedTrack {
    fn is_stale(&self, now: DateTime<Utc>, stale_secs: u32) -> bool {
        (now - self.last_detection).num_seconds() >= stale_secs as i64
    }

    fn is_expired(&self, now: DateTime<Utc>, cfg: &IadnConfig) -> bool {
        (now - self.last_detection).num_seconds() >= cfg.track_drop_secs as i64
            || self.confidence <= 0.02
    }
}

// ─── Radar physics ───────────────────────────────────────────────────────────

/// Compute the detection probability for one (donor, target) pair.
/// Returns 0.0–1.0.  The caller does a Bernoulli trial against this value.
fn compute_detection_probability(
    donor_range: u32,
    range_m: f64,
    aspect: Aspect,
    contact_alt_agl_m: f64,
    contact_velocity: Vector3,
    donor_pos: nalgebra::Point3<f64>,
    sensor_type: SensorType,
    pulse_doppler: bool,
    look_down_capable: bool,
    frequency_band: RadarBand,
    cfg: &RadarPhysicsCfg,
) -> f32 {
    // 1. Inverse fourth-power radar range equation.
    let range_factor = ((donor_range as f64) / range_m).powi(4) as f32;

    // 2. Aspect / RCS factor, compressed toward 1.0 for low-frequency radars.
    // VHF/UHF radars operate near the Rayleigh scattering regime for aircraft-sized
    // targets — aspect and shaping matter much less, making stealth less effective.
    let base_rcs = match aspect {
        Aspect::Hot => cfg.rcs_hot,
        Aspect::FlankLeft | Aspect::FlankRight => cfg.rcs_flank,
        Aspect::BeamLeft | Aspect::BeamRight => cfg.rcs_beam,
        Aspect::Cold => cfg.rcs_cold,
    };
    // band_sharpness: 1.0 = full aspect variation (X-band), lower = compressed toward 1.0
    let band_sharpness = match frequency_band {
        RadarBand::Vhf => 0.3,
        RadarBand::Uhf => 0.5,
        RadarBand::Lband => 0.7,
        RadarBand::Sband => 0.85,
        RadarBand::Cband => 0.95,
        RadarBand::Xband | RadarBand::Kuband => 1.0,
    };
    let rcs_factor = 1.0 - (1.0 - base_rcs) * band_sharpness;

    // 3. Doppler notch: beam-aspect target whose closure rate toward the donor
    //    is below the threshold is almost invisible to pulse-Doppler radars.
    let notch_factor = if pulse_doppler
        && matches!(aspect, Aspect::BeamLeft | Aspect::BeamRight)
    {
        let to_donor_dir = (donor_pos.coords
            - nalgebra::Vector3::new(
                contact_velocity.x,
                contact_velocity.y,
                contact_velocity.z,
            ))
        .normalize();
        let closure = contact_velocity.dot(&to_donor_dir).abs() as f32;
        if closure < cfg.notch_closure_threshold_ms { cfg.notch_attenuation } else { 1.0 }
    } else {
        1.0
    };

    // 4. Altitude / clutter factor.
    // Radars that cannot look down have a much steeper clutter penalty — they are
    // nearly blind below the terrain masking threshold regardless of tuning.
    let alt_factor = match sensor_type {
        SensorType::Awacs | SensorType::AirborneFighter => {
            let base = if look_down_capable {
                1.0
            } else {
                // Non-look-down fighter/early AWACS: severe penalty below 500 m AGL.
                (contact_alt_agl_m as f32 / 500.0).clamp(0.0, 1.0)
            };
            // AWACS's look-down radar has a real tactical edge over ground EWR
            // specifically against low fliers -- boost it there so it isn't just
            // "as good as" a ground set at low altitude but noticeably better.
            if sensor_type == SensorType::Awacs
                && look_down_capable
                && (contact_alt_agl_m as f32) < cfg.ground_radar_low_alt_threshold_m
            {
                base * cfg.awacs_look_down_bonus
            } else {
                base
            }
        }
        SensorType::NavalRadar => {
            let base = (contact_alt_agl_m as f32 / 150.0).clamp(0.3, 1.0);
            if look_down_capable { base } else { base * 0.4 }
        }
        SensorType::GroundEwr | SensorType::SamSearchRadar => {
            if look_down_capable {
                (contact_alt_agl_m as f32 / cfg.ground_radar_low_alt_threshold_m)
                    .clamp(0.1, 1.0)
            } else {
                // Non-look-down ground radar: near-zero below 3× threshold.
                (contact_alt_agl_m as f32 / (cfg.ground_radar_low_alt_threshold_m * 3.0))
                    .clamp(0.0, 1.0)
            }
        }
    };

    (range_factor * rcs_factor * notch_factor * alt_factor).clamp(0.0, 1.0)
}

// ─────────────────────────────────────────────────────────────────────────────

/// One air contact on a coalition's fused picture, in DCS world coordinates.
/// Consumed by `crate::admin::query_tacmap`, which converts to lat/lon for the
/// dashboard TACMAP (`bfprotocols::tacmap`).
#[derive(Debug, Clone)]
pub struct AirContact {
    /// Stable id (hash of the engine `EnId`) so the client can keep a trail.
    pub id: u64,
    /// Owning coalition of the tracked unit.
    pub side: Side,
    /// DCS world position (x = north, z = east), y = altitude MSL metres.
    pub pos: Position3,
    pub velocity: Vector3,
    /// True when `side` owns this contact (BFT / own radar), false for a
    /// detected hostile.
    pub friendly: bool,
    pub class: ContactClass,
    /// DCS unit type name (e.g. `"F-16C_50"`), when the engine can resolve
    /// it. Lets the dashboard TACMAP draw an exact aircraft-type icon
    /// instead of the coarse `class` bucket.
    pub typ: Option<CompactString>,
    /// In-game player name, for a friendly human-flown contact only.
    pub player_name: Option<CompactString>,
    /// Seconds since the last sensor hit.
    pub age_s: u32,
    pub stale: bool,
    pub detected_by: DetectedBy,
}

/// An anti-radiation missile (or a decoy) in flight, for the IADN's HARM
/// defence.
#[derive(Debug, Clone)]
struct TrackedArm {
    oid: DcsOid<ClassWeapon>,
    /// The side whose SAM sites it threatens (the shooter's opposite).
    side: Side,
    /// For a safety expiry if the weapon object outlives any reasonable
    /// flight.
    launched: DateTime<Utc>,
    /// A TALD/MALD: never makes a site go dark, only saturates it.
    decoy: bool,
    /// Per site it has flown at: whether that site noticed it. Rolled once.
    rolled: FxHashMap<GroupId, bool>,
}

/// Drawn once per mission load: which sites are drilled for ARMs changes
/// every round.
static ARM_SEED: std::sync::OnceLock<u64> = std::sync::OnceLock::new();

/// Is this SAM site drilled to shut down for an anti-radiation missile?
/// `arm_discipline` of them are, chosen per site and per mission load.
pub(crate) fn site_drilled(gid: GroupId, cfg: &IadnConfig) -> bool {
    use std::hash::{Hash, Hasher};
    let seed = *ARM_SEED.get_or_init(|| rand::Rng::r#gen(&mut rand::thread_rng()));
    let mut h = fxhash::FxHasher::default();
    seed.hash(&mut h);
    gid.hash(&mut h);
    (h.finish() % 10_000) as f64 / 10_000. < cfg.arm_discipline.clamp(0., 1.)
}

#[derive(Debug, Clone, Default)]
pub struct Ewr {
    tracks: FxHashMap<Side, FxHashMap<EnId, Track>>,
    player_state: FxHashMap<Ucid, PlayerState>,
    /// Snapshot of all active radar donors, rebuilt each tick in update_tracks.
    /// Stored so spike_warnings can query enemy donors without re-iterating db.
    donor_snapshot: Vec<crate::db::RadarDonor>,
    /// IADN: fused multi-sensor air picture, keyed by owning coalition.
    /// Only populated when `cfg.iadn` is Some.
    pub fused_tracks: FxHashMap<Side, Vec<FusedTrack>>,
    /// IADN HARM defense: anti-radiation missiles currently in flight,
    /// tracked so nearby SAM sites of the threatened side can be warned to
    /// go dark before impact. (weapon object id, side under threat, launch
    /// time -- used for a safety expiry if the weapon object outlives any
    /// reasonable ARM flight time).
    tracked_arms: Vec<TrackedArm>,
    /// SAM site group -> timestamp its radar is forced dark until, due to a
    /// detected ARM threat. Consulted by the EMCON logic in update_tracks,
    /// which overrides the normal cue-based decision while an entry here is
    /// still in the future.
    harm_dark_until: FxHashMap<GroupId, DateTime<Utc>>,
    /// IADN engagement doctrine/hysteresis: per-SAM-site hot/dark state,
    /// so a site doesn't flicker between AlarmState values every tick and
    /// doesn't snap hot the instant a cue appears -- see decide_hot_state.
    sam_emcon: FxHashMap<GroupId, SamEmconState>,
    /// Live voice GCI: recent enemy SAM missile launches, for "SAM launch,
    /// defend" calls. `(launch site 2D pos, launcher side, launch time)`.
    /// Populated from Shot events, expired lazily.
    sam_launches: Vec<(Vector2, Side, DateTime<Utc>)>,
    /// Live voice GCI: recent air kills for "splash" calls.
    /// `(kill 2D pos, VICTIM side, time)`.
    air_kills: Vec<(Vector2, Side, DateTime<Utc>)>,
    /// Live voice GCI: recent ejections for "chute observed" calls.
    /// `(2D pos, EJECTED PILOT side, time)`.
    ejections: Vec<(Vector2, Side, DateTime<Utc>)>,
    /// Magnetic variation (degrees, east positive), refreshed each
    /// `update_tracks`, for the magnetic bearings in the text BRAA report.
    magvar_deg: f64,
    /// When the buddy-spike radar poll last ran (see `buddy_poll_due`).
    buddy_poll_at: DateTime<Utc>,
}

/// Per-SAM-site engagement doctrine state (see Ewr::decide_hot_state).
#[derive(Debug, Clone, Copy, Default)]
struct SamEmconState {
    /// Whether this site is currently commanded hot (AlarmState::Auto),
    /// tracked independently of DCS's own state so hysteresis doesn't need
    /// a round-trip Lua call to know its own last decision.
    hot: bool,
    /// When this site last transitioned dark -> hot, for the minimum
    /// engagement dwell check.
    went_hot_at: Option<DateTime<Utc>>,
    /// Scheduled time this site is allowed to go hot after first detecting
    /// a qualifying cue, for the randomized per-site reaction delay.
    pending_hot_at: Option<DateTime<Utc>>,
}

/// Shared filter for the GCI event vecs: entries whose side matches `want`,
/// within `radius_m` of `pos`, no older than `max_secs`.
/// A special SAM site's point defence group (`red_defence`/`blue_defence`,
/// class Sr). The IADN's emission control leaves it alone: it stays on DCS's
/// own Auto so it covers the site while the main group is dark.
fn is_sam_site_defence(db: &Db, gid: &GroupId) -> bool {
    db.persisted.groups.get(gid).is_some_and(|g| g.class == ObjGroupClass::Sr)
        && db
            .persisted
            .objectives_by_group
            .get(gid)
            .and_then(|oid| db.persisted.objectives.get(oid))
            .is_some_and(|o| o.kind().is_special_sam_site())
}

fn near(
    events: &[(Vector2, Side, DateTime<Utc>)],
    pos: Vector2,
    want: Side,
    radius_m: f64,
    max_secs: i64,
    now: DateTime<Utc>,
) -> SmallVec<[Vector2; 4]> {
    let r2 = radius_m * radius_m;
    events
        .iter()
        .filter(|(_, s, t)| *s == want && (now - *t).num_seconds() <= max_secs)
        .filter(|(p, _, _)| {
            let dn = p.x - pos.x;
            let de = p.y - pos.y;
            dn * dn + de * de <= r2
        })
        .map(|(p, _, _)| *p)
        .collect()
}

impl Ewr {
    pub fn update_tracks(
        &mut self,
        lua: MizLua,
        landcache: &mut LandCache,
        db: &Db,
        now: DateTime<Utc>,
        ewr_mode: EwrMode,
        ewr_delay: u32,
    ) -> Result<()> {
        self.magvar_deg = crate::atis::magnetic_variation_deg(lua, &db.ephemeral.cfg);
        let radar_physics = db.ephemeral.cfg.radar_physics.clone();
        let iadn_cfg = db.ephemeral.cfg.iadn.clone();
        let mut rng = rand::thread_rng();
        let land = Land::singleton(lua)?;
        let aircraft: SmallVec<[(EnId, Side, Position3, Vector3); 128]> = {
            let players = db.instanced_players().filter(|(_, _, inst)| inst.in_air).map(
                |(ucid, player, inst)| {
                    (EnId::Player(*ucid), player.side, inst.position, inst.velocity)
                },
            );
            // Action groups (player-deployed AWACS, drones, etc.) — use stored airborne_velocity.
            let actions = db
                .persisted
                .actions
                .into_iter()
                .filter_map(|gid| db.persisted.groups.get(gid))
                .flat_map(|sg| {
                    sg.units
                        .into_iter()
                        .filter_map(|uid| db.persisted.units.get(uid).map(|u| (*uid, u)))
                        .filter_map(|(uid, su)| {
                            su.airborne_velocity
                                .map(|v| (EnId::Unit(uid), sg.side, su.position, v))
                        })
                });
            // AI aircraft (spawned CAP, AI AWACS, any AI airborne group).
            // These are NOT in `db.persisted.actions` and do NOT have `airborne_velocity` set
            // because they never go through `update_unit_positions()`.  We query DCS directly
            // here — the same way player positions are queried — using the object-id map
            // populated at birth time.
            let mut ai_aircraft: SmallVec<[(EnId, Side, Position3, Vector3); 32]> =
                SmallVec::new();
            for (uid, oid, side) in db.ai_aircraft_unit_ids() {
                // Query DCS for live position and in_air state.
                let unit_instance: Unit = match Unit::get_instance(lua, oid) {
                    Ok(u) => u,
                    Err(_) => continue, // unit may have died but not yet been cleaned up
                };
                let in_air = match unit_instance.in_air() {
                    Ok(b) => b,
                    Err(_) => continue,
                };
                if !in_air {
                    continue;
                }
                let pos = match unit_instance.get_position() {
                    Ok(p) => p,
                    Err(_) => continue,
                };
                let vel = match unit_instance.get_velocity() {
                    Ok(v) => v.0,
                    Err(_) => Vector3::zeros(),
                };
                ai_aircraft.push((EnId::Unit(uid), side, pos, vel));
            }
            players.chain(actions).chain(ai_aircraft).collect()
        };

        for tracks in self.tracks.values_mut() {
            for track in tracks.values_mut() {
                track.detected = false;
                track.detected_by = DetectedBy::default();
            }
        }

        // Snapshot donors for spike_warnings use later in the same tick
        self.donor_snapshot = db.radar_donors().collect();

        // IADN jamming: snapshot every UnitTag::Jammer-tagged aircraft's
        // position per side, once per tick, reused by every donor below
        // (jamming_factor_for_donor only cares about the nearest enemy
        // jammer to a given donor, not per-contact).
        let jammer_positions: FxHashMap<Side, SmallVec<[Vector3; 8]>> =
            if iadn_cfg.as_ref().map(|c| c.jamming_enabled).unwrap_or(false) {
                let mut m: FxHashMap<Side, SmallVec<[Vector3; 8]>> = FxHashMap::default();
                for (id, side, pos, _vel) in &aircraft {
                    if Self::is_jammer(id, db) {
                        m.entry(*side).or_default().push(pos.p.0);
                    }
                }
                m
            } else {
                FxHashMap::default()
            };

        // Accumulate per-sensor contributions for IADN fusion this tick.
        // Maps (donor_side, EnId) -> Vec<(snr, pos, velocity, sensor_type, detected_by)>
        let mut fusion_contributions: FxHashMap<
            (Side, EnId),
            SmallVec<[(f32, Position3, Vector3, SensorType, DetectedBy); 4]>,
        > = FxHashMap::default();

        for donor in &self.donor_snapshot {
            let range_sq = (donor.range as f64).powi(2);
            let tracks = self.tracks.entry(donor.side).or_default();
            let mut donor_pos = donor.pos.p.0;
            donor_pos.y += 10.; // factor in antenna height
            let jamming_factor = iadn_cfg
                .as_ref()
                .filter(|c| c.jamming_enabled)
                .map(|c| {
                    Self::jamming_factor_for_donor(donor, donor_pos, &jammer_positions, c)
                })
                .unwrap_or(1.0);
            let sensor =
                if donor.airborne { DetectedBy::AIRBORNE } else { DetectedBy::GROUND };
            for (id, obj_side, pos, velocity) in &aircraft {
                let track = tracks.entry(*id).or_default();
                if track.last != now {
                    let dist_sq =
                        na::distance_squared(&donor_pos.into(), &pos.p.0.into());
                    if dist_sq <= range_sq {
                        let in_cone = match donor.aspect_half_angle {
                            None => true,
                            Some(half_deg) => {
                                let donor_heading = azumith3d(donor.pos.x.0);
                                let bearing_to_target = azumith3d_to(donor_pos, pos.p.0);
                                let mut diff = (bearing_to_target - donor_heading).abs();
                                if diff > std::f64::consts::PI {
                                    diff = 2. * std::f64::consts::PI - diff;
                                }
                                diff <= (half_deg as f64).to_radians()
                            }
                        };
                        if in_cone
                            && landcache.is_visible(
                                &land,
                                dist_sq.sqrt(),
                                donor_pos,
                                pos.p.0,
                            )?
                        {
                            // Scan interval gate: slow-rotating radars only refresh tracks
                            // every scan_interval_secs. Between sweeps the track position is
                            // held but the contact is still considered detected (track memory).
                            let scan_due = donor.scan_interval_secs == 0
                                || (now - track.last_update).num_seconds()
                                    >= donor.scan_interval_secs as i64
                                || track.last_update == DateTime::<Utc>::UNIX_EPOCH;

                            // Probabilistic detection gate: with radar_physics config we roll
                            // against the computed probability; without it we use legacy binary.
                            let detected = if let Some(rp) = &radar_physics {
                                let bearing =
                                    radians_to_degrees(azumith3d_to(donor_pos, pos.p.0));
                                let heading = radians_to_degrees(azumith3d(pos.x.0));
                                let contact_pos2 = Vector2::new(pos.p.x, pos.p.z);
                                let donor_pos2 = Vector2::new(donor_pos.x, donor_pos.z);
                                let aspect = Aspect::compute(
                                    bearing,
                                    heading,
                                    donor_pos2,
                                    contact_pos2,
                                );
                                let alt_agl = pos.p.y;
                                let prob = compute_detection_probability(
                                    donor.range,
                                    dist_sq.sqrt(),
                                    aspect,
                                    alt_agl,
                                    *velocity,
                                    nalgebra::Point3::from(donor_pos),
                                    donor.sensor_type,
                                    donor.pulse_doppler,
                                    donor.look_down_capable,
                                    donor.frequency_band,
                                    rp,
                                ) * jamming_factor;
                                // Collect SNR for IADN fusion
                                if iadn_cfg.is_some() && donor.side != *obj_side {
                                    fusion_contributions
                                        .entry((donor.side, *id))
                                        .or_default()
                                        .push((
                                            prob,
                                            *pos,
                                            *velocity,
                                            donor.sensor_type,
                                            sensor,
                                        ));
                                }
                                rand::Rng::r#gen::<f32>(&mut rng) < prob
                            } else {
                                true // legacy: always detected if in range/cone/LOS
                            };

                            if detected {
                                // Only refresh position/velocity when a scan sweep is due.
                                // This models slow-rotating radars: detection is remembered
                                // between sweeps but position is only updated each rotation.
                                if scan_due {
                                    match ewr_mode {
                                        EwrMode::Original => {
                                            if let Some(rp) = &radar_physics {
                                                let a = rp.track_smoothing_alpha as f64;
                                                let op = track.pos.p.0;
                                                let np = pos.p.0;
                                                let sp = nalgebra::Vector3::new(
                                                    op.x * (1.0 - a) + np.x * a,
                                                    op.y * (1.0 - a) + np.y * a,
                                                    op.z * (1.0 - a) + np.z * a,
                                                );
                                                track.pos.p.0 = sp;
                                                track.velocity = track.velocity
                                                    * (1.0 - a)
                                                    + velocity * a;
                                            } else {
                                                track.pos = *pos;
                                                track.velocity = *velocity;
                                            }
                                            track.last_update = now;
                                        }
                                        EwrMode::Delayed => {
                                            let time_since_update =
                                                (now - track.last_update).num_seconds();
                                            if time_since_update >= ewr_delay as i64
                                                || track.last_update
                                                    == DateTime::<Utc>::UNIX_EPOCH
                                            {
                                                track.pos = *pos;
                                                track.velocity = *velocity;
                                                track.last_update = now;
                                            }
                                        }
                                    } // end scan_due
                                }
                                track.last = now;
                                track.side = *obj_side;
                                if donor.side != *obj_side {
                                    track.detected = true;
                                    track.detected_by = track.detected_by.with(sensor);
                                }
                            }
                        }
                    }
                }
            }
        }

        // IADN fusion pass: merge per-sensor contributions into FusedTrack table.
        if let Some(iadn) = &iadn_cfg {
            self.fuse_tracks(&fusion_contributions, iadn, db, now);
        }

        // BFT: register friendly airborne players in their own side's track table
        // so that "Friendly Report" always has current data even without a ground EWR.
        for (ucid, player, inst) in db.instanced_players().filter(|(_, _, i)| i.in_air) {
            let tracks = self.tracks.entry(player.side).or_default();
            let id = EnId::Player(*ucid);
            let track = tracks.entry(id).or_default();
            if track.last != now {
                track.pos = inst.position;
                track.velocity = inst.velocity;
                track.last = now;
                track.last_update = now;
                track.side = player.side;
                // detected/detected_by stay false/empty for own-side entries
            }
        }

        for tracks in self.tracks.values_mut() {
            for (id, track) in tracks.iter_mut() {
                if track.was_detected != track.detected {
                    track.was_detected = track.detected;
                    db.ephemeral.stat(Stat::Detected {
                        id: *id,
                        detected: track.was_detected,
                        source: DetectionSource::EWR,
                    })
                }
            }
        }
        // IADN SAM cueing + EMCON: use the fused, multi-sensor track picture
        // (not each SAM's own organic radar alone) to decide whether a SAM
        // site's radar should be hot. No qualifying fused hostile in range ->
        // AlarmState::Green (radar dark, doesn't light up for nothing).
        // Otherwise -> AlarmState::Auto (radar on, DCS's native SAM AI takes
        // it from there using its own seeker/engagement logic). This is the
        // "smart" half of IADN; the fusion feeding it already ran above.
        //
        // Every donor is resolved fresh by DCS group name each tick via
        // Group::get_by_name -- never a cached handle -- so a SAM site whose
        // objective is currently culled/despawned just fails that lookup and
        // is silently skipped this tick, with zero interaction with the
        // culling system: nothing here holds a reference across a
        // despawn/respawn cycle, so there's nothing to go stale.
        if let (Some(iadn), Some(_rp)) = (&iadn_cfg, &radar_physics)
            && iadn.sam_cue_enabled
        {
            // HARM defense: poll in-flight tracked ARMs and mark any SAM
            // site within harm_defense_radius_m as threatened. Must run
            // before the cue loop below so a fresh threat overrides this
            // tick's targeting decision, not next tick's.
            self.update_harm_threats(lua, iadn, now);
            // Clone the snapshot (RadarDonor is Copy) so the loop body
            // is free to call &mut self methods (decide_hot_state,
            // apply_layered_radar_emission) without borrow conflicts.
            let donors = self.donor_snapshot.clone();
            for donor in &donors {
                if !matches!(donor.sensor_type, SensorType::SamSearchRadar) {
                    continue;
                }
                let Some(gid) = donor.gid else { continue };
                let Some(group) = db.persisted.groups.get(&gid) else { continue };
                // Player-deployed SAMs are tactical assets positioned
                // deliberately by a player -- IADN EMCON must not manage
                // them. They are brought up hot at spawn (see
                // Ephemeral::spawn_group) and left under player control,
                // otherwise this loop drives them to Auto every tick and
                // they never light up.
                if db.persisted.deployed.contains(&gid) || is_sam_site_defence(db, &gid) {
                    continue;
                }
                let sam_pos = Vector2::new(donor.pos.p.x, donor.pos.p.z);
                let under_harm_threat = self
                    .harm_dark_until
                    .get(&gid)
                    .map(|until| now < *until)
                    .unwrap_or(false);
                // IADN network gating: this site only gets smart,
                // network-fused cueing if its linked command center is
                // alive and still friendly. Cut off (never linked, or
                // the command center died/was captured) -> it doesn't
                // just get abandoned in whatever EMCON state it was
                // last forced into; it's explicitly returned to Auto,
                // DCS's own always-on default, same as a site with no
                // IADN involvement at all.
                let networked = db
                    .persisted
                    .objectives_by_group
                    .get(&gid)
                    .and_then(|sam_oid| db.persisted.sam_command_center_link.get(sam_oid))
                    .and_then(|cc_oid| db.persisted.objectives.get(cc_oid))
                    .map(|cc| cc.owner == donor.side && cc.health() > 0)
                    .unwrap_or(false);
                let mut nearest_cue_dist: Option<f64> = None;
                let desired = if under_harm_threat {
                    // Survival overrides everything else, networked or
                    // not: go dark even if a good cue exists, rather
                    // than trading the site for one more shot. Also
                    // reset engagement-doctrine state so coming off a
                    // HARM threat re-enters the reaction-delay process
                    // fresh rather than snapping straight back hot.
                    self.sam_emcon.remove(&gid);
                    dcso3::controller::AlarmState::Green
                } else if !networked {
                    self.sam_emcon.remove(&gid);
                    dcso3::controller::AlarmState::Auto
                } else {
                    let cues = self.sam_cue_targets(
                        donor.side,
                        sam_pos,
                        donor.range as f64,
                        iadn,
                    );
                    nearest_cue_dist = cues
                        .iter()
                        .map(|(_, pos, _)| na::distance(&sam_pos.into(), &(*pos).into()))
                        .fold(None, |acc: Option<f64>, d| {
                            Some(acc.map_or(d, |a| a.min(d)))
                        });
                    self.decide_hot_state(gid, !cues.is_empty(), now, iadn)
                };
                let group_name = group.name.clone();
                if let Ok(live) = dcso3::group::Group::get_by_name(lua, &group_name)
                    && let Ok(con) = live.get_controller()
                {
                    let _ = con.set_option(dcso3::controller::AiOption::Ground(
                        dcso3::controller::GroundOption::AlarmState(desired),
                    ));
                    // DCS's own ARM evasion is near-perfect on its
                    // own; it follows the site's drill too, or every
                    // site would still drop for every HARM.
                    let _ = con.set_option(dcso3::controller::AiOption::Ground(
                        dcso3::controller::GroundOption::EvasionOfArm(site_drilled(
                            gid, iadn,
                        )),
                    ));
                }
                // Layered search/track radar: an optional second control
                // layer on top of the group AlarmState above, only for
                // sites with units tagged SearchRadar/TrackRadar. Search
                // radar mirrors the site's hot/dark state; the separate
                // tracking/engagement radar only powers up once a cue is
                // within track_radar_range_fraction of the search
                // radar's own range, mirroring real layered SAM systems
                // (SA-10, Patriot) that keep the higher-exposure
                // engagement radar dark until close to actually firing.
                let hot = matches!(
                    desired,
                    dcso3::controller::AlarmState::Auto
                        | dcso3::controller::AlarmState::Red
                );
                self.apply_layered_radar_emission(
                    lua,
                    db,
                    gid,
                    hot,
                    nearest_cue_dist,
                    donor.range as f64,
                    iadn,
                );
                // IADN jamming: degrade this donor's effective detection
                // range against airborne contacts near a UnitTag::Jammer
                // unit -- see jamming_factor_for_donor.
            }
            // Sites that have lost their own search radar produce no donor
            // above and would otherwise fall out of the network entirely --
            // cue them off-board from the fused picture instead.
            self.cue_blinded_sam_sites(lua, db, now, iadn);
        }
        Ok(())
    }

    /// Keep a command-center-networked SAM site fighting after its own
    /// search/acquisition radar is gone. It produces no `SamSearchRadar` donor,
    /// so the main cue loop never sees it; here the fused network picture (EWR,
    /// AWACS, other SAM search radars) decides when it comes up hot, and its
    /// remaining tracking radar / launcher is held live so DCS's own AI can
    /// acquire and engage within that sensor's sector. A site with no live
    /// command-center link just goes inert, exactly as before.
    fn cue_blinded_sam_sites(
        &mut self,
        lua: MizLua,
        db: &Db,
        now: DateTime<Utc>,
        cfg: &IadnConfig,
    ) {
        use dcso3::controller::{AiOption, AlarmState, GroundOption};
        if !cfg.sam_offboard_cue_enabled {
            return;
        }
        // Sites the main (search-radar donor) loop already drove this tick.
        let handled: SmallVec<[GroupId; 16]> = self
            .donor_snapshot
            .iter()
            .filter(|d| matches!(d.sensor_type, SensorType::SamSearchRadar))
            .filter_map(|d| d.gid)
            .collect();
        // (side, gid, group_name, sam_pos) for every blinded-but-networked SAM
        // group, gathered before we touch &mut self.
        let mut blinded: SmallVec<[(Side, GroupId, CompactString, Vector2); 16]> =
            smallvec![];
        for (sam_oid, cc_oid) in &db.persisted.sam_command_center_link {
            let Some(sam) = db.persisted.objectives.get(sam_oid) else {
                continue;
            };
            let side = sam.owner();
            if side == Side::Neutral {
                continue;
            }
            let networked = db
                .persisted
                .objectives
                .get(cc_oid)
                .map(|cc| cc.owner() == side && cc.health() > 0)
                .unwrap_or(false);
            if !networked {
                continue;
            }
            let Some(gids) = sam.groups().get(&side) else {
                continue;
            };
            let sam_pos = sam.pos();
            for gid in gids {
                if handled.contains(gid)
                    || db.persisted.deployed.contains(gid)
                    || is_sam_site_defence(db, gid)
                {
                    continue;
                }
                let Some(group) = db.persisted.groups.get(gid) else {
                    continue;
                };
                let mut is_sam = false;
                let mut live_search = false;
                let mut live_shooter = false;
                for uid in &group.units {
                    let Some(u) = db.persisted.units.get(uid) else {
                        continue;
                    };
                    if u.tags.contains(UnitTag::SAM) {
                        is_sam = true;
                    }
                    if u.dead {
                        continue;
                    }
                    if u.tags.contains(UnitTag::SearchRadar) {
                        live_search = true;
                    }
                    if u.tags.contains(UnitTag::TrackRadar)
                        || u.tags.contains(UnitTag::Launcher)
                        || u.tags.contains(UnitTag::EngagesWeapons)
                    {
                        live_shooter = true;
                    }
                }
                if is_sam && !live_search && live_shooter {
                    blinded.push((
                        side,
                        *gid,
                        CompactString::from(group.name.as_str()),
                        sam_pos,
                    ));
                }
            }
        }
        for (side, gid, group_name, sam_pos) in blinded {
            let cues =
                self.sam_cue_targets(side, sam_pos, cfg.sam_offboard_cue_range_m, cfg);
            let desired = self.decide_hot_state(gid, !cues.is_empty(), now, cfg);
            if let Ok(live) = dcso3::group::Group::get_by_name(lua, group_name.as_str())
                && let Ok(con) = live.get_controller()
            {
                let _ =
                    con.set_option(AiOption::Ground(GroundOption::AlarmState(desired)));
            }
            let hot = matches!(desired, AlarmState::Auto | AlarmState::Red);
            self.apply_layered_radar_emission(
                lua,
                db,
                gid,
                hot,
                None,
                cfg.sam_offboard_cue_range_m,
                cfg,
            );
        }
    }

    // ─── IADN: fuse sensor contributions into FusedTrack table ──────────────

    /// Derive a ContactClass from unit tags for a given tracked entity.
    /// IADN jamming: does this contact's vehicle type carry
    /// UnitTag::Jammer? Same type-lookup shape as classify_contact just
    /// below, kept separate since the callers care about different things
    /// (contact classification vs. "is this a jamming platform").
    fn is_jammer(id: &EnId, db: &Db) -> bool {
        let typ = match id {
            EnId::Player(ucid) => db
                .persisted
                .players
                .get(ucid)
                .and_then(|p| p.current_slot.as_ref())
                .and_then(|(_, inst)| inst.as_ref())
                .map(|inst| inst.typ.clone()),
            EnId::Unit(uid) => db.persisted.units.get(uid).map(|u| u.typ.clone()),
        };
        typ.as_ref()
            .and_then(|t| db.ephemeral.cfg.unit_classification.get(t))
            .map(|tags| tags.contains(UnitTag::Jammer))
            .unwrap_or(false)
    }

    /// IADN jamming: detection-probability multiplier for a donor given the
    /// nearest enemy jammer, if any is within cfg.jamming_range_m. Linear
    /// falloff from full effect at 0m to none at jamming_range_m, scaled by
    /// jamming_detection_penalty and the donor's own ecm_susceptibility.
    /// 1.0 (no degradation) if no enemy jammer is in range.
    fn jamming_factor_for_donor(
        donor: &crate::db::RadarDonor,
        donor_pos: Vector3,
        jammer_positions: &FxHashMap<Side, SmallVec<[Vector3; 8]>>,
        cfg: &IadnConfig,
    ) -> f32 {
        let Some(enemy_jammers) = jammer_positions.get(&donor.side.opposite()) else {
            return 1.0;
        };
        let range_sq = cfg.jamming_range_m.powi(2);
        let mut worst_proximity = 0.0f64; // 0 = no effect, 1 = jammer right on top
        for jpos in enemy_jammers {
            let dist_sq = na::distance_squared(&donor_pos.into(), &(*jpos).into());
            if dist_sq <= range_sq {
                let proximity = 1.0 - (dist_sq.sqrt() / cfg.jamming_range_m);
                if proximity > worst_proximity {
                    worst_proximity = proximity;
                }
            }
        }
        let effect = worst_proximity
            * cfg.jamming_detection_penalty as f64
            * donor.ecm_susceptibility as f64;
        (1.0 - effect).clamp(0.0, 1.0) as f32
    }

    fn contact_typ_vehicle(id: &EnId, db: &Db) -> Option<bfprotocols::cfg::Vehicle> {
        match id {
            EnId::Player(ucid) => db
                .persisted
                .players
                .get(ucid)
                .and_then(|p| p.current_slot.as_ref())
                .and_then(|(_, inst)| inst.as_ref())
                .map(|inst| inst.typ.clone()),
            EnId::Unit(uid) => db.persisted.units.get(uid).map(|u| u.typ.clone()),
        }
    }

    /// DCS unit type name (e.g. `"F-16C_50"`) for a contact, when resolvable.
    fn contact_typ(id: &EnId, db: &Db) -> Option<CompactString> {
        Self::contact_typ_vehicle(id, db).map(|v| CompactString::from(v.as_str()))
    }

    /// Player callsign for a friendly human contact, `None` for AI or an
    /// unresolvable slot.
    fn contact_player_name(id: &EnId, db: &Db) -> Option<CompactString> {
        match id {
            EnId::Player(ucid) => db
                .persisted
                .players
                .get(ucid)
                .map(|p| CompactString::from(p.name.as_str())),
            EnId::Unit(_) => None,
        }
    }

    fn classify_contact(id: &EnId, db: &Db) -> ContactClass {
        let typ = Self::contact_typ_vehicle(id, db);
        let tags = typ.as_ref().and_then(|t| db.ephemeral.cfg.unit_classification.get(t));
        match tags {
            Some(tags) if tags.contains(UnitTag::Helicopter) => ContactClass::Helicopter,
            Some(tags)
                if tags.contains(UnitTag::Aircraft) && tags.contains(UnitTag::AWACS) =>
            {
                ContactClass::Bomber
            }
            Some(tags) if tags.contains(UnitTag::Aircraft) => ContactClass::Fighter,
            _ => ContactClass::Unknown,
        }
    }

    fn fuse_tracks(
        &mut self,
        contributions: &FxHashMap<
            (Side, EnId),
            SmallVec<[(f32, Position3, Vector3, SensorType, DetectedBy); 4]>,
        >,
        cfg: &IadnConfig,
        db: &Db,
        now: DateTime<Utc>,
    ) {
        let assoc_sq = cfg.track_association_radius_m.powi(2);

        for ((side, id), sensor_hits) in contributions {
            if sensor_hits.is_empty() {
                continue;
            }
            // Weighted centroid from all sensors that hit this tick.
            let total_snr: f32 = sensor_hits.iter().map(|(snr, ..)| snr).sum();
            if total_snr < cfg.detection_snr_threshold {
                continue;
            }
            // Classify by unit tags from the cfg unit_classification table.
            let contact_class = Self::classify_contact(id, db);
            let mut fused_pos = Position3::default();
            let mut fused_vel = Vector3::zeros();
            let mut fused_db = DetectedBy::default();
            for (snr, pos, vel, _, db) in sensor_hits {
                let w = snr / total_snr;
                fused_pos.p.0 += pos.p.0 * w as f64;
                fused_vel += vel * w as f64;
                fused_db = fused_db.with(*db);
            }
            let fused_2d = Vector2::new(fused_pos.p.x, fused_pos.p.z);
            let tracks = self.fused_tracks.entry(*side).or_default();

            // Find the closest existing track within association radius.
            let existing =
                tracks.iter_mut().filter(|t| t.iff == IffState::Hostile).find(|t| {
                    let t2d = Vector2::new(t.pos.p.x, t.pos.p.z);
                    na::distance_squared(&fused_2d.into(), &t2d.into()) <= assoc_sq
                });

            let confidence_gain = (total_snr / sensor_hits.len() as f32).clamp(0.0, 0.3);
            if let Some(track) = existing {
                // Update existing track with smoothed position.
                let op = track.pos.p.0;
                let np = fused_pos.p.0;
                track.pos.p.0 = nalgebra::Vector3::new(
                    op.x * 0.6 + np.x * 0.4,
                    op.y * 0.6 + np.y * 0.4,
                    op.z * 0.6 + np.z * 0.4,
                );
                track.velocity = track.velocity * 0.7 + fused_vel * 0.3;
                track.confidence = (track.confidence + confidence_gain).clamp(0.0, 1.0);
                let n = sensor_hits.len() as u8;
                track.pos_uncertainty_m =
                    (track.pos_uncertainty_m * 0.8).max(1000.0 / (n as f32 + 1.0));
                track.detected_by = track.detected_by.with(fused_db);
                track.sensor_count = sensor_hits.len() as u8;
                track.last_detection = now;
                track.last_update = now;
                // Refine classification when we get a better identification.
                if track.classification == ContactClass::Unknown
                    && contact_class != ContactClass::Unknown
                {
                    track.classification = contact_class;
                }
            } else {
                // Tentative new track.
                tracks.push(FusedTrack {
                    id: FusedTrackId::new(),
                    side: *side,
                    pos: fused_pos,
                    velocity: fused_vel,
                    pos_uncertainty_m: 5000.0,
                    confidence: confidence_gain,
                    last_detection: now,
                    last_update: now,
                    classification: contact_class,
                    iff: IffState::Hostile,
                    detected_by: fused_db,
                    sensor_count: sensor_hits.len() as u8,
                    stale: false,
                });
            }
        }

        // Decay and drop stale fused tracks.
        for tracks in self.fused_tracks.values_mut() {
            tracks.retain_mut(|t| {
                let age_secs = (now - t.last_detection).num_seconds() as f32;
                // Exponential decay: half-life ~60 s
                t.confidence *= (-age_secs * std::f32::consts::LN_2 / 60.0).exp();
                t.stale = t.is_stale(now, cfg.track_stale_secs);
                !t.is_expired(now, cfg)
            });
        }
    }

    /// IADN HARM defense: register a freshly-launched weapon for in-flight
    /// tracking, once the caller (Event::Shot handler) has already matched
    /// its type name against cfg.iadn.anti_radiation_weapons (or, with
    /// `decoy`, decoy_weapons). `threatened_side` is the side whose SAM
    /// sites this missile might be homing on -- i.e. the opposite of
    /// whoever fired it.
    pub fn track_potential_arm(
        &mut self,
        oid: DcsOid<ClassWeapon>,
        threatened_side: Side,
        now: DateTime<Utc>,
        decoy: bool,
    ) {
        self.tracked_arms.push(TrackedArm {
            oid,
            side: threatened_side,
            launched: now,
            decoy,
            rolled: FxHashMap::default(),
        });
    }

    /// IADN HARM defense: poll all in-flight tracked ARMs and, for any
    /// within `cfg.harm_defense_radius_m` of a live SAM search radar on the
    /// threatened side, force that site's radar dark until
    /// `now + cfg.harm_defense_cooldown_secs`. Drops a tracking entry once
    /// its weapon object no longer exists (impacted, or DCS cleaned it up)
    /// or a safety flight-time cap is exceeded -- this is a "might be
    /// targeting us" proximity heuristic, not true seeker/guidance physics.
    ///
    /// Each tracked weapon is resolved fresh via Weapon::get_instance every
    /// call -- never a cached handle across ticks beyond the DcsOid itself,
    /// which is a lightweight identifier, not a live reference. A weapon
    /// that no longer exists just fails that lookup and gets dropped from
    /// tracking; no interaction with SAM culling either way, since this only
    /// ever reads donor_snapshot (already culling-safe) and writes
    /// timestamps keyed by GroupId, never touching a live DCS handle for the
    /// SAM site itself.
    ///
    /// It used to be omniscient: every search radar within range of any ARM
    /// went dark, every time, so a HARM never hit anything that radiated
    /// (the "6 TALDs and 2 HARMs can't kill a radar" complaint, Oct 7).
    /// Now only a site the missile is flying at reacts; only drilled sites
    /// (`site_drilled`, re-rolled each mission load) react at all; and a
    /// drilled one notices with `arm_react_chance`, cut by every decoy in
    /// the air near it -- rolled once per missile per site, so a miss
    /// stays a miss.
    fn update_harm_threats(&mut self, lua: MizLua, cfg: &IadnConfig, now: DateTime<Utc>) {
        const MAX_ARM_FLIGHT_SECS: i64 = 90;
        let range = cfg.harm_defense_radius_m;
        let cooldown = chrono::Duration::seconds(cfg.harm_defense_cooldown_secs as i64);
        let cone = cfg.arm_aim_cone_deg.clamp(1., 180.).to_radians();
        let Self { tracked_arms, donor_snapshot, harm_dark_until, .. } = self;
        // Where everything still in the air is this tick.
        let mut live: Vec<(usize, Vector2, Vector2)> = Vec::new();
        let mut i = 0;
        tracked_arms.retain(|a| {
            let idx = i;
            i += 1;
            if (now - a.launched).num_seconds() > MAX_ARM_FLIGHT_SECS {
                return false;
            }
            let Ok(obj) = Weapon::get_instance(lua, &a.oid).and_then(|w| w.as_object())
            else {
                return false; // impacted or otherwise gone
            };
            let Ok(p) = obj.get_point() else { return false };
            let v = obj
                .get_velocity()
                .map(|v| Vector2::new(v.0.x, v.0.z))
                .unwrap_or_default();
            live.push((idx, Vector2::new(p.x, p.z), v));
            true
        });
        // `retain` dropped entries; map the surviving original indices onto
        // their new positions.
        let mut kept = 0;
        let live: Vec<(usize, Vector2, Vector2)> = live
            .into_iter()
            .map(|(_, p, v)| {
                let k = kept;
                kept += 1;
                (k, p, v)
            })
            .collect();
        let decoys: SmallVec<[(Side, Vector2); 16]> = live
            .iter()
            .filter(|(k, _, _)| tracked_arms[*k].decoy)
            .map(|(k, p, _)| (tracked_arms[*k].side, *p))
            .collect();
        let mut rng = rand::thread_rng();
        for (k, arm_pos, vel) in live {
            let arm = &mut tracked_arms[k];
            if arm.decoy {
                continue;
            }
            for donor in donor_snapshot.iter() {
                if donor.side != arm.side
                    || !matches!(donor.sensor_type, SensorType::SamSearchRadar)
                {
                    continue;
                }
                let Some(gid) = donor.gid else { continue };
                let site = Vector2::new(donor.pos.p.x, donor.pos.p.z);
                let to_site = site - arm_pos;
                let d = to_site.norm();
                if d > range {
                    continue;
                }
                // Flying at it? (A missile too slow to have a heading yet
                // counts as aimed at everything in range.)
                if vel.norm() > 50. && d > 1. && vel.angle(&to_site) > cone {
                    continue;
                }
                let noticed = *arm.rolled.entry(gid).or_insert_with(|| {
                    if !site_drilled(gid, cfg) {
                        return false;
                    }
                    let near = decoys
                        .iter()
                        .filter(|(s, p)| *s == donor.side && (*p - site).norm() <= range)
                        .count() as i32;
                    let chance = cfg.arm_react_chance.clamp(0., 1.)
                        * (1. - cfg.decoy_saturation.clamp(0., 1.)).powi(near);
                    rand::Rng::gen_bool(&mut rng, chance.clamp(0., 1.))
                });
                if noticed {
                    harm_dark_until.insert(gid, now + cooldown);
                }
            }
        }
    }

    /// IADN engagement doctrine: decide whether a SAM site should be hot
    /// (AlarmState::Auto) or dark (AlarmState::Green) given whether it
    /// currently has a qualifying cue, applying two pieces of hysteresis so
    /// the decision doesn't look mechanically instant:
    ///
    /// - On first detecting a cue, the site waits a random
    ///   0..=reaction_delay_max_secs before actually going hot (rolled once
    ///   per activation), so a cluster of networked sites doesn't snap to
    ///   Auto in the same tick.
    /// - Once hot, the site stays hot for at least min_hot_dwell_secs even
    ///   if the cue drops in the meantime, so it actually gets a chance to
    ///   engage instead of flickering dark the instant track quality dips.
    ///
    /// Per-site state lives in `sam_emcon`, keyed by GroupId -- Rust-side
    /// bookkeeping only, never a live DCS handle, so it has no interaction
    /// with SAM culling; a culled/despawned site's state just sits idle
    /// until it's relevant again.
    fn decide_hot_state(
        &mut self,
        gid: GroupId,
        has_cue: bool,
        now: DateTime<Utc>,
        cfg: &IadnConfig,
    ) -> dcso3::controller::AlarmState {
        use dcso3::controller::AlarmState;
        let state = self.sam_emcon.entry(gid).or_default();
        if has_cue {
            if state.hot {
                return AlarmState::Auto;
            }
            match state.pending_hot_at {
                None => {
                    let mut rng = rand::thread_rng();
                    let delay_secs = rand::Rng::gen_range(
                        &mut rng,
                        0..=cfg.reaction_delay_max_secs.max(1),
                    );
                    state.pending_hot_at =
                        Some(now + chrono::Duration::seconds(delay_secs as i64));
                    AlarmState::Green
                }
                Some(t) if now >= t => {
                    state.hot = true;
                    state.went_hot_at = Some(now);
                    state.pending_hot_at = None;
                    AlarmState::Auto
                }
                Some(_) => AlarmState::Green, // still waiting out the reaction delay
            }
        } else {
            state.pending_hot_at = None; // cue gone -- cancel any pending activation
            if state.hot {
                let dwell_ok = state
                    .went_hot_at
                    .map(|t| (now - t).num_seconds() >= cfg.min_hot_dwell_secs as i64)
                    .unwrap_or(true);
                if dwell_ok {
                    state.hot = false;
                    AlarmState::Green
                } else {
                    AlarmState::Auto // still within the minimum engagement dwell
                }
            } else {
                AlarmState::Green
            }
        }
    }

    /// IADN layered search/track radar: an optional second control layer on
    /// top of the group-level AlarmState. Units tagged UnitTag::SearchRadar
    /// mirror the site's overall hot/dark state; units tagged
    /// UnitTag::TrackRadar only emit once a cue is within
    /// `cfg.track_radar_range_fraction` of the search radar's own range --
    /// real layered SAM systems (SA-10, Patriot) keep the higher-exposure
    /// engagement/tracking radar dark until close to actually firing, not
    /// lit the whole time the site is merely alert.
    ///
    /// Also point defense: units tagged UnitTag::EngagesWeapons (a Pantsir,
    /// Shilka, Tor, or similar short-range gun/missile system co-located in
    /// the same DCS group as the main search radar) always stay emission-on,
    /// regardless of the site's own hot/dark EMCON state -- including while
    /// the group as a whole is forced dark by HARM defense. AlarmState is
    /// necessarily group-wide (DCS has no per-unit AlarmState), so this is
    /// what lets the SAM go dark to deny an inbound ARM a target while its
    /// point defense stays alert and able to shoot it down; DCS's own native
    /// AI handles the actual intercept, this only ensures the unit's sensor
    /// is live. A point-defense system doesn't try to hide -- its job is
    /// reactive short-range defense, not staying dark for a search radar's
    /// sake -- so this is unconditional, not layered on top of `hot` the
    /// way search/track radar are.
    ///
    /// Sites with no unit tagged any of these roles are untouched -- this
    /// adds layers, it doesn't replace the group AlarmState control.
    ///
    /// Each unit is resolved fresh via Unit::get_by_name every call, same
    /// culling-safe pattern as the group-level lookup: a dead/despawned
    /// unit just fails that lookup and is silently skipped.
    fn apply_layered_radar_emission(
        &self,
        lua: MizLua,
        db: &Db,
        gid: GroupId,
        hot: bool,
        nearest_cue_dist_m: Option<f64>,
        search_range_m: f64,
        cfg: &IadnConfig,
    ) {
        let Some(group) = db.persisted.groups.get(&gid) else { return };
        let track_range_m = search_range_m * cfg.track_radar_range_fraction as f64;
        // Cue-gate the engagement radar ONLY when we actually have a fused cue
        // distance. With no cue data (a site handed back to DCS-native Auto
        // because it isn't networked to a live command center, or a hot site
        // whose cue just dropped during its min-hot dwell) we must NOT hold the
        // tracking radar down -- a SAM with its search radar up but engagement
        // radar forced off sees targets and never fires, which is how strikers
        // were leaking straight through un-networked SA-10/Patriot/Hawk sites.
        let track_should_be_on =
            hot && nearest_cue_dist_m.map(|d| d <= track_range_m).unwrap_or(true);
        for uid in &group.units {
            let Some(unit) = db.persisted.units.get(uid) else { continue };
            if unit.dead {
                continue;
            }
            let want_on = if unit.tags.contains(UnitTag::SearchRadar) {
                hot
            } else if unit.tags.contains(UnitTag::TrackRadar) {
                track_should_be_on
            } else if unit.tags.contains(UnitTag::EngagesWeapons) {
                true
            } else {
                continue; // not a radar-role unit -- leave it alone entirely
            };
            if let Ok(live) = dcso3::unit::Unit::get_by_name(lua, &unit.name) {
                let _ = live.enable_emission(want_on);
            }
        }
    }

    /// Returns SAM cue targets for a given SAM position and range.
    /// Returns up to 3 (FusedTrackId, position, priority) sorted by priority descending.
    pub fn sam_cue_targets(
        &self,
        side: Side,
        sam_pos: Vector2,
        sam_range_m: f64,
        cfg: &IadnConfig,
    ) -> SmallVec<[(FusedTrackId, Vector2, f32); 3]> {
        let mut result: SmallVec<[(FusedTrackId, Vector2, f32); 3]> = smallvec![];
        let tracks = match self.fused_tracks.get(&side) {
            Some(t) => t,
            None => return result,
        };
        let range_sq = sam_range_m.powi(2);
        for track in tracks {
            if track.side != side
                || track.iff != IffState::Hostile
                || track.confidence < cfg.sam_cue_confidence_threshold
            {
                continue;
            }
            let t2d = Vector2::new(track.pos.p.x, track.pos.p.z);
            let dist_sq = na::distance_squared(&sam_pos.into(), &t2d.into());
            if dist_sq > range_sq {
                continue;
            }
            // Priority: high confidence × close × fighter bonus.
            let class_bonus = match track.classification {
                ContactClass::Fighter => 1.5,
                ContactClass::Bomber => 1.2,
                ContactClass::Helicopter => 0.8,
                ContactClass::Unknown => 1.0,
            };
            let priority = track.confidence
                * class_bonus
                * (sam_range_m as f32 / dist_sq.sqrt() as f32);
            if result.len() < 3 {
                result.push((track.id, t2d, priority));
                result.sort_by(|a, b| {
                    b.2.partial_cmp(&a.2).unwrap_or(std::cmp::Ordering::Equal)
                });
            } else if let Some(last) = result.last()
                && priority > last.2
            {
                result.pop();
                result.push((track.id, t2d, priority));
                result.sort_by(|a, b| {
                    b.2.partial_cmp(&a.2).unwrap_or(std::cmp::Ordering::Equal)
                });
            }
        }
        result
    }

    pub fn toggle(&mut self, ucid: &Ucid) -> bool {
        let st = self.player_state.entry(*ucid).or_default();
        st.enabled = !st.enabled;
        st.enabled
    }

    pub fn set_units(&mut self, ucid: &Ucid, units: EwrUnits) {
        let st = self.player_state.entry(*ucid).or_default();
        st.units = units;
        st.units_explicit = true;
    }

    /// A player took a slot in `typ`: unless they have chosen EWR units
    /// themselves, report in the units that airframe's gauges read.
    pub fn slot_airframe(&mut self, ucid: &Ucid, typ: &str) {
        let st = self.player_state.entry(*ucid).or_default();
        if !st.units_explicit {
            st.units = EwrUnits::for_airframe(typ);
        }
    }

    /// The units this player's EWR text reports are in.
    pub fn units(&self, ucid: &Ucid) -> EwrUnits {
        self.player_state.get(ucid).map_or(EwrUnits::default(), |s| s.units)
    }

    /// The player's radar is locked on a friendly (or they fired at one).
    /// Returns true when they should be warned now: a new friendly, a first
    /// shot at it, or the same lock still held 30s after the last warning.
    pub fn note_buddy_lock(
        &mut self,
        ucid: &Ucid,
        key: CompactString,
        pos: Vector3,
        typ: Option<CompactString>,
        player_name: Option<CompactString>,
        shot: bool,
        now: DateTime<Utc>,
    ) -> bool {
        let st = self.player_state.entry(*ucid).or_default();
        // The same friendly, still live: only re-warn on a first shot or
        // after 30s of holding the lock.
        let same = st.buddy.as_ref().filter(|b| {
            b.key == key && (now - b.last).num_seconds() <= BUDDY_LOCK_FRESH_SECS
        });
        let (warn, was_shot, last_warned) = match same {
            Some(b) => {
                let warn = (shot && !b.shot) || (now - b.last_warned).num_seconds() >= 30;
                (warn, b.shot, if warn { now } else { b.last_warned })
            }
            None => (true, false, now),
        };
        st.buddy = Some(BuddyLock {
            key,
            pos,
            typ,
            player_name,
            shot: shot || was_shot,
            last: now,
            last_warned,
        });
        warn
    }

    /// Throttle for the buddy-spike radar poll: true at most every 2s.
    pub fn buddy_poll_due(&mut self, now: DateTime<Utc>) -> bool {
        if (now - self.buddy_poll_at).num_milliseconds() < 2000 {
            return false;
        }
        self.buddy_poll_at = now;
        true
    }

    /// The text warning for this player's current buddy lock, in their EWR
    /// units with a magnetic bearing, from their own position `own`.
    pub fn buddy_warning(
        &self,
        ucid: &Ucid,
        own: Vector2,
        now: DateTime<Utc>,
    ) -> Option<CompactString> {
        let b = self.buddy_lock(ucid, now)?;
        let tpos = Vector2::new(b.pos.x, b.pos.z);
        let range = na::distance(&own.into(), &tpos.into());
        let brg = crate::atis::true_to_magnetic(
            radians_to_degrees(azumith2d_to(own, tpos)),
            self.magvar_deg,
        )
        .round() as u16
            % 360;
        let brg = if brg == 0 { 360 } else { brg };
        let alt_m = b.pos.y.max(0.);
        let (rng, alt) = match self.units(ucid) {
            EwrUnits::Imperial => {
                let ft = ((alt_m * 3.28084 / 100.).round() * 100.) as u32;
                (
                    format_compact!("{}nm", (range / 1852.).round() as u32),
                    format_compact!("A{}.{}", ft / 1000, (ft % 1000) / 100),
                )
            }
            EwrUnits::Metric => (
                format_compact!("{}km", (range / 1000.).round() as u32),
                format_compact!("{}m", ((alt_m / 100.).round() * 100.) as u32),
            ),
        };
        let typ = b
            .typ
            .as_deref()
            .map(|t| CompactString::from(bfprotocols::gci::type_label(t)))
            .unwrap_or_else(|| CompactString::from("aircraft"));
        let who = match b.player_name.as_deref() {
            Some(n) => format_compact!("{typ} ({n})"),
            None => typ,
        };
        Some(if b.shot {
            format_compact!(
                "CHECK FIRE! Your missile is guided on a FRIENDLY {who}, {brg:03}°M {rng} {alt}."
            )
        } else {
            format_compact!(
                "BUDDY SPIKE! Your radar is locked on a FRIENDLY {who}, {brg:03}°M {rng} {alt}. Do not shoot."
            )
        })
    }

    /// The player's current buddy lock, if one was seen in the last few
    /// seconds. Read by `crate::admin::query_gci` for the voice call.
    pub fn buddy_lock(&self, ucid: &Ucid, now: DateTime<Utc>) -> Option<&BuddyLock> {
        self.player_state
            .get(ucid)
            .and_then(|s| s.buddy.as_ref())
            .filter(|b| (now - b.last).num_seconds() <= BUDDY_LOCK_FRESH_SECS)
    }

    /// Live voice GCI: is this player opted in to unsolicited GCI calls, what
    /// spoken-unit override, and what position-reference override (if any) have
    /// they set? Read by `crate::admin::query_gci`.
    pub fn gci_prefs(&self, ucid: &Ucid) -> (bool, Option<EwrUnits>, Option<u8>) {
        self.player_state
            .get(ucid)
            .map(|s| (s.gci_enabled, s.gci_units, s.gci_ref))
            .unwrap_or((true, None, None))
    }

    /// Live voice GCI: does this player want unprompted calls? Read by
    /// `crate::admin::query_gci` and sent on as `GciFlight.auto`.
    pub fn gci_auto(&self, ucid: &Ucid) -> bool {
        self.player_state.get(ucid).is_none_or(|s| s.gci_auto)
    }

    /// Live voice GCI: flip unprompted calls, returning the new state.
    pub fn gci_toggle_auto(&mut self, ucid: &Ucid) -> bool {
        let s = self.player_state.entry(*ucid).or_default();
        s.gci_auto = !s.gci_auto;
        s.gci_auto
    }

    /// Live voice GCI: set unprompted calls explicitly.
    pub fn gci_set_auto(&mut self, ucid: &Ucid, on: bool) {
        self.player_state.entry(*ucid).or_default().gci_auto = on;
    }

    /// Live voice GCI: set this player's position-reference override
    /// (`Some(0)` BRAA, `Some(1)` bullseye, `Some(2)` clock, `None` default).
    pub fn gci_set_reference(&mut self, ucid: &Ucid, refmode: Option<u8>) {
        self.player_state.entry(*ucid).or_default().gci_ref = refmode;
    }

    /// Live voice GCI: record an enemy SAM missile launch (from a Shot event)
    /// so `crate::admin::query_gci` can raise a "SAM launch, defend" call for
    /// nearby friendly flights.
    pub fn record_sam_launch(&mut self, pos: Vector2, side: Side, now: DateTime<Utc>) {
        self.sam_launches.retain(|(_, _, t)| (now - *t).num_seconds() < 40);
        self.sam_launches.push((pos, side, now));
    }

    /// Live voice GCI: enemy SAM launches within `radius_m` of `pos` in the
    /// last 30s, as 2D positions.
    pub fn recent_sam_launches_near(
        &self,
        pos: Vector2,
        enemy_of: Side,
        radius_m: f64,
        now: DateTime<Utc>,
    ) -> SmallVec<[Vector2; 4]> {
        near(&self.sam_launches, pos, enemy_of.opposite(), radius_m, 30, now)
    }

    /// Live voice GCI: record a hostile air kill for "splash" calls.
    pub fn record_air_kill(
        &mut self,
        pos: Vector2,
        victim_side: Side,
        now: DateTime<Utc>,
    ) {
        self.air_kills.retain(|(_, _, t)| (now - *t).num_seconds() < 30);
        self.air_kills.push((pos, victim_side, now));
    }

    /// Live voice GCI: hostile air killed within `radius_m` of `pos` in the
    /// last 12s ("splash").
    pub fn recent_air_kills_near(
        &self,
        pos: Vector2,
        friendly: Side,
        radius_m: f64,
        now: DateTime<Utc>,
    ) -> SmallVec<[Vector2; 4]> {
        near(&self.air_kills, pos, friendly.opposite(), radius_m, 12, now)
    }

    /// Live voice GCI: record an ejection for "chute observed" calls.
    pub fn record_ejection(
        &mut self,
        pos: Vector2,
        pilot_side: Side,
        now: DateTime<Utc>,
    ) {
        self.ejections.retain(|(_, _, t)| (now - *t).num_seconds() < 90);
        self.ejections.push((pos, pilot_side, now));
    }

    /// Live voice GCI: friendly ejections in the last 60s.
    pub fn recent_ejections(
        &self,
        side: Side,
        now: DateTime<Utc>,
    ) -> SmallVec<[Vector2; 4]> {
        self.ejections
            .iter()
            .filter(|(_, s, t)| *s == side && (now - *t).num_seconds() <= 60)
            .map(|(p, _, _)| *p)
            .collect()
    }

    /// Live voice GCI: toggle this player's opt-in. Returns the new state.
    pub fn gci_toggle(&mut self, ucid: &Ucid) -> bool {
        let s = self.player_state.entry(*ucid).or_default();
        s.gci_enabled = !s.gci_enabled;
        s.gci_enabled
    }

    /// Live voice GCI: set this player's spoken-unit override
    /// (`None` = follow the server default).
    pub fn gci_set_units(&mut self, ucid: &Ucid, units: Option<EwrUnits>) {
        self.player_state.entry(*ucid).or_default().gci_units = units;
    }

    /// Read-only bandit snapshot for the live voice GCI
    /// (`crate::admin::query_gci`). Unlike [`Self::where_chicken`] this never
    /// mutates player or track state; magnitudes are raw SI (metres, m/s) and
    /// bfdb converts to the flight's chosen units at render time. Nearest-first,
    /// capped at 12 groups; each entry is paired with its coarse class.
    pub fn gci_contacts(
        &self,
        now: DateTime<Utc>,
        db: &crate::db::Db,
        ucid: &Ucid,
        player: &Player,
        inst: &InstancedPlayer,
    ) -> SmallVec<[(GibBraa, ContactClass, Option<CompactString>, i16); 16]> {
        let side = player.side;
        let pos = Vector2::new(inst.position.p.x, inst.position.p.z);
        let mut reports: SmallVec<
            [(GibBraa, ContactClass, Option<CompactString>, i16); 16],
        > = smallvec![];
        let Some(tracks) = self.tracks.get(&side) else {
            return reports;
        };
        let ownship = EnId::Player(*ucid);
        for (tid, track) in tracks.iter() {
            if tid == &ownship || track.side == side {
                continue;
            }
            let age = (now - track.last).num_seconds();
            if age > DROP_AGE_SECS {
                continue;
            }
            let cpos = Vector2::new(track.pos.p.x, track.pos.p.z);
            let range = na::distance(&pos.into(), &cpos.into());
            let bearing = radians_to_degrees(azumith2d_to(pos, cpos));
            let heading = radians_to_degrees(azumith3d(track.pos.x.0));
            let speed = track.velocity.magnitude();
            let altitude = track.pos.p.y;
            let aspect = Aspect::compute(bearing, heading, pos, cpos);
            let braa = GibBraa {
                range: range as u32,
                heading: heading as u16,
                altitude: altitude.max(0.0) as u32,
                bearing: bearing as u16,
                age: age as u16,
                speed: speed as u16,
                aspect,
                units: EwrUnits::Metric,
                stale: age >= STALE_AGE_SECS,
                detected_by: track.detected_by,
                typ: None,
                threat: ThreatClass::Attack,
                count: 1,
                converted: false,
            };
            let vspd = track.velocity.y as i16;
            reports.push((
                braa,
                Self::classify_contact(tid, db),
                Self::contact_type(tid, db),
                vspd,
            ));
        }
        reports.sort_by_key(|(r, _, _, _)| r.range);
        while reports.len() > 12 {
            reports.pop();
        }
        reports
    }

    /// Raw DCS type name of a tracked contact (e.g. "MiG-29A"), when known.
    fn contact_type(id: &EnId, db: &crate::db::Db) -> Option<CompactString> {
        let typ = match id {
            EnId::Player(ucid) => db
                .persisted
                .players
                .get(ucid)
                .and_then(|p| p.current_slot.as_ref())
                .and_then(|(_, inst)| inst.as_ref())
                .map(|inst| inst.typ.clone()),
            EnId::Unit(uid) => db.persisted.units.get(uid).map(|u| u.typ.clone()),
        };
        typ.map(|t| CompactString::from(t.to_string()))
    }

    /// Threat class of a tracked contact: cfg tags for its type, plus an AI
    /// unit's own tags (reactive CAP flights carry `CAP`), plus its type name.
    fn threat_class(id: &EnId, typ: Option<&str>, db: &crate::db::Db) -> ThreatClass {
        let mut tags = Self::contact_typ_vehicle(id, db)
            .and_then(|v| db.ephemeral.cfg.unit_classification.get(&v).map(|t| t.0))
            .unwrap_or_default();
        if let EnId::Unit(uid) = id
            && let Some(u) = db.persisted.units.get(uid)
        {
            tags |= u.tags.0;
        }
        ThreatClass::of(tags, typ)
    }

    /// The BRAA text report for one player. `force` is a request (F10, the
    /// cockpit panel): every live contact, biggest threat first. Without it
    /// this is the unprompted report, which only carries contacts the
    /// threat filter (`bfprotocols::gci_threat`) passes for this player and
    /// is only sent when there is something new or threatening to say.
    /// `auto_max_nm` caps the automatic radius (`Cfg::ewr_threat_max_nm`).
    #[allow(clippy::too_many_arguments)]
    pub fn where_chicken(
        &mut self,
        db: &Db,
        now: DateTime<Utc>,
        friendly: bool,
        force: bool,
        ucid: &Ucid,
        player: &Player,
        inst: &InstancedPlayer,
        ewr_mode: EwrMode,
        ewr_delay: u32,
        auto_max_nm: f64,
    ) -> SmallVec<[GibBraa; 64]> {
        use bfprotocols::gci_threat::{Callable, ThreatInput, assess};
        let side = player.side;
        let pos = Vector2::new(inst.position.p.x, inst.position.p.z);
        let own_v = Vector2::new(inst.velocity.x, inst.velocity.z);
        let player_nm = player.threat_radius_nm;
        let mut rows: SmallVec<[(GibBraa, Callable, EnId); 64]> = smallvec![];
        let tracks = match self.tracks.get_mut(&side) {
            Some(t) => t,
            None => return smallvec![],
        };
        let state = self.player_state.entry(*ucid).or_default();
        if !force && !state.enabled {
            return smallvec![];
        }
        let ownship = EnId::Player(*ucid);
        // The text report is read by pilots, so bearing and heading are
        // magnetic (aspect is relative, computed from the true pair first).
        // The voice GCI path (`gci_contacts`) stays true: bfdb works in true.
        let magvar = self.magvar_deg;
        let mag = |true_deg: f64| {
            let d = crate::atis::true_to_magnetic(true_deg, magvar).round() as u16 % 360;
            if d == 0 { 360 } else { d }
        };
        tracks.retain(|tucid, track| {
            let age = (now - track.last).num_seconds();
            let include =
                (friendly && track.side == side) || (!friendly && track.side != side);
            if include && age <= DROP_AGE_SECS && tucid != &ownship {
                let cpos = Vector2::new(track.pos.p.x, track.pos.p.z);
                let range = na::distance(&pos.into(), &cpos.into());
                let bearing = radians_to_degrees(azumith2d_to(pos, cpos));
                let heading = radians_to_degrees(azumith3d(track.pos.x.0));
                let speed = track.velocity.magnitude();
                let altitude = track.pos.p.y;
                let aspect = Aspect::compute(bearing, heading, pos, cpos);
                let typ = Self::contact_type(tucid, db);
                let callable = if friendly {
                    Callable::Aware
                } else {
                    let los = (cpos - pos) / range.max(1.0);
                    let cv = Vector2::new(track.velocity.x, track.velocity.z);
                    assess(
                        &ThreatInput {
                            range_m: range,
                            aspect: aspect.gci(),
                            type_name: typ.as_deref(),
                            class: Self::classify_contact(tucid, db).gci_code(),
                            closure_ms: (own_v - cv).dot(&los),
                        },
                        player_nm,
                        auto_max_nm,
                    )
                };
                let braa = GibBraa {
                    range: range as u32,
                    heading: mag(heading),
                    altitude: altitude.max(0.0) as u32,
                    bearing: mag(bearing),
                    age: age as u16,
                    speed: speed as u16,
                    aspect,
                    units: EwrUnits::Metric,
                    stale: age >= STALE_AGE_SECS,
                    detected_by: track.detected_by,
                    threat: Self::threat_class(tucid, typ.as_deref(), db),
                    typ: typ
                        .map(|t| CompactString::from(bfprotocols::gci::type_label(&t))),
                    count: 1,
                    converted: false,
                };
                rows.push((braa, callable, *tucid));
            }
            age <= DROP_AGE_SECS
        });
        let since_last = (now - state.last).num_seconds();
        let send = if force {
            !rows.is_empty()
        } else {
            rows.retain(|(_, c, _)| *c != Callable::No);
            state.reported.retain(|_, t| (now - *t).num_seconds() < REPORT_COOLDOWN_SECS);
            auto_report_due(
                ewr_mode,
                ewr_delay,
                since_last,
                rows.iter()
                    .map(|(r, c, id)| (*c, r.stale, state.reported.contains_key(id))),
            )
        };
        if !send {
            return smallvec![];
        }
        state.last = now;
        if !force {
            for (_, _, id) in &rows {
                state.reported.insert(*id, now);
            }
        }
        // Threats first, then the biggest kind of threat (a fighter at 18nm
        // before a helicopter at 10nm), nearest first within a class.
        rows.sort_by_key(|(r, c, _)| (std::cmp::Reverse(*c), r.threat, r.range));
        let mut reports: SmallVec<[GibBraa; 64]> =
            rows.into_iter().map(|(r, _, _)| r).collect();
        group_rows(&mut reports);
        reports.truncate(10);
        reports.iter_mut().for_each(|r| r.convert(state.units));
        reports
    }

    /// Check whether any enemy radar donor has the player in its detection cone.
    /// Returns a warning message for each spiking radar (max one per enemy donor type
    /// per 30-second window to avoid spam). Only fires when the player is in the air.
    pub fn spike_warnings(
        &mut self,
        now: DateTime<Utc>,
        ucid: &Ucid,
        player: &Player,
        inst: &InstancedPlayer,
    ) -> SmallVec<[CompactString; 4]> {
        let mut warnings: SmallVec<[CompactString; 4]> = smallvec![];
        if !inst.in_air {
            return warnings;
        }
        let state = self.player_state.entry(*ucid).or_default();
        let since_last = (now - state.last_spike_warned).num_seconds();
        if since_last < 30 {
            return warnings;
        }
        let player_pos = inst.position.p.0;
        let mut spiked = false;
        for donor in &self.donor_snapshot {
            if donor.side == player.side {
                continue;
            }
            let half_angle = match donor.aspect_half_angle {
                // Omnidirectional donors don't produce a directional spike
                None => continue,
                Some(h) => h,
            };
            let range_sq = (donor.range as f64).powi(2);
            let donor_pos = donor.pos.p.0;
            let dist_sq = na::distance_squared(&donor_pos.into(), &player_pos.into());
            if dist_sq > range_sq {
                continue;
            }
            let donor_heading = azumith3d(donor.pos.x.0);
            let bearing_to_player = azumith3d_to(donor_pos, player_pos);
            let mut diff = (bearing_to_player - donor_heading).abs();
            if diff > std::f64::consts::PI {
                diff = 2. * std::f64::consts::PI - diff;
            }
            if diff <= (half_angle as f64).to_radians() {
                spiked = true;
                let label =
                    if donor.airborne { "airborne radar" } else { "ground radar" };
                warnings.push(format_compact!("SPIKE: enemy {label} has you in cone"));
            }
        }
        if spiked {
            state.last_spike_warned = now;
        }
        warnings
    }

    /// Return the 2D (x,z) positions of all enemy aircraft currently detected by
    /// `defending_side`'s EWR network (`Track.detected == true`, enemy side, fresh age).
    /// Only contacts that a radar has actually seen are included — players on the ground
    /// or outside radar range do NOT appear here.
    /// This is the authoritative source for reactive CAP spawning.
    pub fn detected_enemy_positions(
        &self,
        defending_side: Side,
        now: DateTime<Utc>,
    ) -> Vec<Vector2> {
        let tracks = match self.tracks.get(&defending_side) {
            Some(t) => t,
            None => return vec![],
        };
        tracks
            .values()
            .filter(|t| {
                t.detected
                    && t.side != defending_side
                    && (now - t.last).num_seconds() <= DROP_AGE_SECS
            })
            .map(|t| Vector2::new(t.pos.p.x, t.pos.p.z))
            .collect()
    }

    /// The fused air picture `side` currently holds: every own-side track
    /// (BFT / friendly radar) plus every hostile track its radar network is
    /// actually painting. Stale-but-not-dropped tracks are included with
    /// `stale = true`; dropped tracks (past `DROP_AGE_SECS`) are omitted.
    ///
    /// This is the authoritative fog-of-war source for the dashboard TACMAP —
    /// a contact absent here is a contact the coalition has not earned.
    pub fn air_picture_for(
        &self,
        side: Side,
        now: DateTime<Utc>,
        db: &Db,
    ) -> Vec<AirContact> {
        use std::hash::{Hash, Hasher};
        let Some(tracks) = self.tracks.get(&side) else {
            return vec![];
        };
        tracks
            .iter()
            .filter_map(|(id, t)| {
                let age = (now - t.last).num_seconds();
                if age > DROP_AGE_SECS {
                    return None;
                }
                let friendly = t.side == side;
                // Hostiles only appear once a sensor has actually detected them.
                if !friendly && !t.detected {
                    return None;
                }
                let mut h = fxhash::FxHasher::default();
                id.hash(&mut h);
                Some(AirContact {
                    id: h.finish(),
                    side: t.side,
                    pos: t.pos,
                    velocity: t.velocity,
                    friendly,
                    class: Self::classify_contact(id, db),
                    typ: Self::contact_typ(id, db),
                    player_name: if friendly {
                        Self::contact_player_name(id, db)
                    } else {
                        None
                    },
                    age_s: age.max(0) as u32,
                    stale: age >= STALE_AGE_SECS,
                    detected_by: t.detected_by,
                })
            })
            .collect()
    }

    /// Ground intel radio picture from the ELINT/SIGINT database.
    /// Returns up to 5 highest-confidence ground contacts near the player, formatted
    /// for radio broadcast: "BOGEY 3 ARMOR, 047 FOR 32, CONFIDENCE HIGH".
    pub fn intel_picture(
        &self,
        side: Side,
        player_pos: Vector2,
        intel_db: &crate::db::intel::IntelDatabase,
    ) -> SmallVec<[CompactString; 8]> {
        let mut lines: SmallVec<[CompactString; 8]> = smallvec![];
        let contacts = intel_db.top_contacts_for_side(side, player_pos, 5);
        if contacts.is_empty() {
            lines.push(format_compact!("No current ground intel"));
            return lines;
        }
        for contact in contacts {
            let bearing =
                radians_to_degrees(azumith2d_to(player_pos, contact.pos)) as u16;
            let range_km =
                (na::distance(&player_pos.into(), &contact.pos.into()) / 1000.0) as u32;
            let class_str = match contact.unit_class {
                crate::db::intel::IntelUnitClass::Armor => "ARMOR",
                crate::db::intel::IntelUnitClass::AirDefense => "ADS",
                crate::db::intel::IntelUnitClass::Artillery => "ARTY",
                crate::db::intel::IntelUnitClass::Infantry => "INF",
                crate::db::intel::IntelUnitClass::AirBase => "AIRBASE",
                crate::db::intel::IntelUnitClass::Naval => "NAVAL",
                crate::db::intel::IntelUnitClass::Unknown => "UNK",
            };
            let conf_str = if contact.confidence >= 0.8 {
                "HIGH"
            } else if contact.confidence >= 0.4 {
                "MEDIUM"
            } else {
                "LOW"
            };
            lines.push(format_compact!(
                "{} {}×{class_str}, {bearing:03} FOR {range_km}km, CONF {conf_str}",
                contact.unit_count,
                contact.unit_count,
            ));
        }
        lines
    }

    /// Count the number of **enemy player** contacts currently detected by
    /// `defending_side`'s EWR network, in one airframe class.
    ///
    /// With `rotary == false` this counts **fixed-wing only** (`UnitTag::
    /// Aircraft`, NOT `UnitTag::Helicopter`) -- helicopters are left out
    /// because fighters are the wrong answer to them and SAMs are expected to
    /// cover that. With `rotary == true` it counts **helicopters only**, which
    /// is what the reactive helicopter patrol scrambles against.
    ///
    /// AI aircraft are excluded either way because they should not trigger a
    /// reactive response (a lone AI scout or logistics flight does not
    /// constitute an air threat).
    ///
    /// Returns the count of qualifying fresh tracks.
    pub fn detected_enemy_player_count(
        &self,
        defending_side: Side,
        now: DateTime<Utc>,
        db: &crate::db::Db,
        rotary: bool,
    ) -> usize {
        use bfprotocols::cfg::UnitTag;
        use bfprotocols::stats::EnId;
        let tracks = match self.tracks.get(&defending_side) {
            Some(t) => t,
            None => return 0,
        };
        tracks
            .iter()
            .filter(|(id, t)| {
                if !t.detected
                    || t.side == defending_side
                    || (now - t.last).num_seconds() > DROP_AGE_SECS
                {
                    return false;
                }
                // Only player contacts — AI aircraft don't trigger CAP.
                let ucid = match id {
                    EnId::Player(ucid) => ucid,
                    EnId::Unit(_) => return false,
                };
                // Look up what they're flying and exclude helicopters.
                let tags = db
                    .persisted
                    .players
                    .get(ucid)
                    .and_then(|p| p.current_slot.as_ref())
                    .and_then(|(_, inst)| inst.as_ref())
                    .and_then(|inst| db.ephemeral.cfg.unit_classification.get(&inst.typ));
                match tags {
                    Some(tags) => {
                        if rotary {
                            tags.contains(UnitTag::Helicopter)
                        } else {
                            tags.contains(UnitTag::Aircraft)
                                && !tags.contains(UnitTag::Helicopter)
                        }
                    }
                    // Type unknown. For CAP, be conservative and include it.
                    // For the helicopter patrol, don't -- an unclassified
                    // contact is far more likely to be a jet, and guessing
                    // wrong there scrambles helos at fighters.
                    None => !rotary,
                }
            })
            .count()
    }

    /// Positions of the enemy **helicopter** contacts `defending_side` is
    /// actually painting. The rotary counterpart of `detected_enemy_positions`,
    /// which returns every class -- stationing a helicopter patrol on a jet
    /// track would send it somewhere it cannot fight.
    pub fn detected_enemy_helo_positions(
        &self,
        defending_side: Side,
        now: DateTime<Utc>,
        db: &crate::db::Db,
    ) -> Vec<Vector2> {
        let tracks = match self.tracks.get(&defending_side) {
            Some(t) => t,
            None => return vec![],
        };
        tracks
            .iter()
            .filter(|(id, t)| {
                t.detected
                    && t.side != defending_side
                    && (now - t.last).num_seconds() <= DROP_AGE_SECS
                    && Self::classify_contact(id, db) == ContactClass::Helicopter
            })
            .map(|(_, t)| Vector2::new(t.pos.p.x, t.pos.p.z))
            .collect()
    }
}

/// How long a contact that went out in an unprompted text report is left
/// out of the "something new" trigger.
const REPORT_COOLDOWN_SECS: i64 = 120;

/// Is an unprompted text report due? `rows` is (how callable, stale, sent
/// in the last `REPORT_COOLDOWN_SECS`) for every contact that passed the
/// threat filter.
fn auto_report_due(
    mode: EwrMode,
    delay: u32,
    since_last: i64,
    rows: impl Iterator<Item = (bfprotocols::gci_threat::Callable, bool, bool)>,
) -> bool {
    use bfprotocols::gci_threat::Callable;
    let (mut any, mut threat, mut new, mut new_threat) = (false, false, false, false);
    for (c, stale, sent) in rows {
        any = true;
        threat |= c == Callable::Threat;
        let fresh = !stale && !sent;
        new |= fresh;
        new_threat |= fresh && c == Callable::Threat;
    }
    if !any {
        return false;
    }
    match mode {
        // A new threat at once; a new contact after 30s; and while a
        // threat stays, a refreshed table every minute.
        EwrMode::Original => {
            (new_threat && since_last >= 10)
                || (new && since_last >= 30)
                || (threat && since_last >= 60)
        }
        EwrMode::Delayed => since_last >= delay as i64,
    }
}

/// Fold rows that are one group into the first of them (`count` goes up):
/// within ~9 km of range, 10 degrees of bearing and 25 degrees of heading,
/// like the voice GCI's grouping. Rows are in metres, before `convert`.
fn group_rows(rows: &mut SmallVec<[GibBraa; 64]>) {
    fn ang(a: u16, b: u16) -> i32 {
        let d = (a as i32 - b as i32).abs() % 360;
        d.min(360 - d)
    }
    let mut out: SmallVec<[GibBraa; 64]> = smallvec![];
    'next: for r in rows.drain(..) {
        for g in out.iter_mut() {
            if (g.range as i64 - r.range as i64).abs() <= 9000
                && ang(g.bearing, r.bearing) <= 10
                && ang(g.heading, r.heading) <= 25
            {
                g.count = g.count.saturating_add(r.count);
                g.stale &= r.stale;
                if g.typ != r.typ {
                    g.typ = match (&g.typ, &r.typ) {
                        (Some(_), Some(_)) => Some("mixed".into()),
                        (a, b) => a.clone().or(b.clone()),
                    };
                }
                continue 'next;
            }
        }
        out.push(r);
    }
    *rows = out;
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Vector2 is (north, east). A contact at the origin heading north.
    fn aspect_of(player: Vector2) -> Aspect {
        let cpos = Vector2::new(0., 0.);
        let bearing = radians_to_degrees(azumith2d_to(player, cpos));
        Aspect::compute(bearing, 0., player, cpos)
    }

    #[test]
    fn aspect_sides() {
        // player due west of a north-bound contact is off its LEFT wing
        assert_eq!(aspect_of(Vector2::new(0., -10_000.)), Aspect::BeamLeft);
        assert_eq!(aspect_of(Vector2::new(0., 10_000.)), Aspect::BeamRight);
        assert_eq!(aspect_of(Vector2::new(10_000., 0.)), Aspect::Hot);
        assert_eq!(aspect_of(Vector2::new(-10_000., 0.)), Aspect::Cold);
        assert_eq!(aspect_of(Vector2::new(10_000., -7_000.)), Aspect::FlankLeft);
        assert_eq!(aspect_of(Vector2::new(10_000., 7_000.)), Aspect::FlankRight);
    }

    #[test]
    fn imperial_altitude() {
        let mut b = GibBraa {
            bearing: 0,
            range: 0,
            altitude: 3048,
            heading: 0,
            speed: 0,
            age: 0,
            aspect: Aspect::Hot,
            units: EwrUnits::Metric,
            stale: false,
            detected_by: DetectedBy::GROUND,
            typ: None,
            threat: ThreatClass::Attack,
            count: 1,
            converted: false,
        };
        b.convert(EwrUnits::Imperial);
        assert_eq!(b.altitude, 10_000);
    }

    #[test]
    fn angels() {
        let mut b = GibBraa {
            bearing: 90,
            range: 30_000,
            altitude: 7254, // 23,800 ft
            heading: 270,
            speed: 250,
            age: 3,
            aspect: Aspect::Hot,
            units: EwrUnits::Metric,
            stale: false,
            detected_by: DetectedBy::GROUND,
            typ: Some("Fulcrum".into()),
            threat: ThreatClass::Fighter,
            count: 1,
            converted: false,
        };
        b.convert(EwrUnits::Imperial);
        assert_eq!(b.altitude, 23_800);
        let line = b.to_string();
        assert!(line.contains("A23.8"), "{line}");
        assert!(line.ends_with("Fulcrum"), "{line}");
    }

    fn row(range: u32, bearing: u16, heading: u16, typ: &str) -> GibBraa {
        GibBraa {
            bearing,
            range,
            altitude: 6000,
            heading,
            speed: 250,
            age: 2,
            aspect: Aspect::Hot,
            units: EwrUnits::Metric,
            stale: false,
            detected_by: DetectedBy::GROUND,
            typ: Some(typ.into()),
            threat: ThreatClass::Fighter,
            count: 1,
            converted: false,
        }
    }

    #[test]
    fn a_pair_is_one_row() {
        // Two Flankers in formation and a third 40 km behind them.
        let mut rows: SmallVec<[GibBraa; 64]> = smallvec![
            row(30_000, 40, 220, "Flanker"),
            row(31_500, 42, 225, "Flanker"),
            row(70_000, 41, 220, "Flanker"),
        ];
        group_rows(&mut rows);
        assert_eq!(rows.len(), 2);
        assert_eq!(rows[0].count, 2);
        assert_eq!(rows[1].count, 1);
        let mut first = rows[0].clone();
        first.convert(EwrUnits::Imperial);
        assert!(first.to_string().ends_with("2x Flanker"), "{first}");
        // Same place, crossing headings: two groups.
        let mut rows: SmallVec<[GibBraa; 64]> =
            smallvec![row(30_000, 40, 220, "Flanker"), row(30_500, 40, 90, "Fulcrum")];
        group_rows(&mut rows);
        assert_eq!(rows.len(), 2);
    }

    #[test]
    fn unprompted_reports_need_something_new() {
        use bfprotocols::gci_threat::Callable::*;
        let due =
            |since: i64, rows: &[(bfprotocols::gci_threat::Callable, bool, bool)]| {
                auto_report_due(EwrMode::Original, 60, since, rows.iter().copied())
            };
        // Nothing passed the threat filter (all far or cold): never a report,
        // however long it has been. This was the 100 nm+ report every minute.
        assert!(!due(600, &[]));
        // A new threat goes out at once, a new contact after 30 s.
        assert!(due(10, &[(Threat, false, false)]));
        assert!(!due(10, &[(Aware, false, false)]));
        assert!(due(30, &[(Aware, false, false)]));
        // Contacts already reported: no repeat inside the cooldown...
        assert!(!due(90, &[(Aware, false, true)]));
        // ...except a threat, refreshed every minute while it lasts.
        assert!(!due(30, &[(Threat, false, true)]));
        assert!(due(60, &[(Threat, false, true)]));
        // A stale track is not news.
        assert!(!due(45, &[(Aware, true, false)]));
        // Delayed mode keeps its fixed cadence, but only with something to say.
        assert!(auto_report_due(
            EwrMode::Delayed,
            60,
            60,
            [(Aware, false, true)].into_iter()
        ));
        assert!(!auto_report_due(EwrMode::Delayed, 60, 600, std::iter::empty()));
    }

    #[test]
    fn airframe_units() {
        assert_eq!(EwrUnits::for_airframe("MiG-29S"), EwrUnits::Metric);
        assert_eq!(EwrUnits::for_airframe("Su-25T"), EwrUnits::Metric);
        assert_eq!(EwrUnits::for_airframe("Ka-50_3"), EwrUnits::Metric);
        assert_eq!(EwrUnits::for_airframe("Mi-24P"), EwrUnits::Metric);
        assert_eq!(EwrUnits::for_airframe("F-16C_50"), EwrUnits::Imperial);
        assert_eq!(EwrUnits::for_airframe("FA-18C_hornet"), EwrUnits::Imperial);
        assert_eq!(EwrUnits::for_airframe("Mirage-F1CE"), EwrUnits::Imperial);
    }

    #[test]
    fn threat_order() {
        let none = BitFlags::<UnitTag>::empty();
        let c = |t: &str| ThreatClass::of(none, Some(t));
        assert_eq!(c("F-16C_50"), ThreatClass::Fighter);
        assert_eq!(c("MiG-29S"), ThreatClass::Fighter);
        assert_eq!(c("Su-25T"), ThreatClass::Attack);
        assert_eq!(c("A-10C_2"), ThreatClass::Attack);
        assert_eq!(c("Ka-50"), ThreatClass::Helicopter);
        assert_eq!(c("Mi-8MT"), ThreatClass::Helicopter);
        assert_eq!(c("A-50"), ThreatClass::Support);
        assert_eq!(c("KC135MPRS"), ThreatClass::Support);
        assert_eq!(c("MQ-9 Reaper"), ThreatClass::Support);
        assert_eq!(c("C-130J-30"), ThreatClass::Support);
        assert_eq!(
            ThreatClass::of(UnitTag::Aircraft | UnitTag::CAP, Some("Su-25T")),
            ThreatClass::Fighter
        );
        assert!(ThreatClass::Fighter < ThreatClass::Attack);
        assert!(ThreatClass::Helicopter < ThreatClass::Support);
    }
}
