//! Air traffic control picture — the state a spoken tower, ground or approach
//! controller works from.
//!
//! Everything here comes out of the engine once per poll. The weather and
//! active-runway fields are the same ones the text ATIS already computes, so a
//! spoken ATIS and a text ATIS can never disagree.

use serde::{Deserialize, Serialize};

/// One runway, as DCS reports it.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AtcRunway {
    /// The designator DCS gives, e.g. "09", "13L". Both ends of a strip appear
    /// as separate entries.
    pub name: String,
    /// Magnetic-ish heading implied by the designator, degrees.
    pub heading: u16,
    pub length_m: u32,
    pub width_m: u32,
    /// Where this end's threshold is. Set by the training range, whose
    /// controllers align their taxi network to it; the campaign leaves it out.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub thr_lat: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub thr_lon: Option<f64>,
}

/// The ship a carrier group recovers aircraft on.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AtcCarrier {
    /// DCS type name ("CVN_73", "LHA_Tarawa"): the deck angle follows it.
    pub unit_type: String,
    /// Where the bow points, degrees TRUE.
    pub heading_true: f64,
    pub speed_kts: f64,
}

/// An airfield or carrier a controller can speak for.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AtcAirfield {
    /// Objective id, stringified — stable across a campaign.
    pub id: String,
    /// Objective name, which is what players call the field ("Incirlik").
    pub name: String,
    pub lat: f64,
    pub lon: f64,
    /// Field elevation, feet MSL.
    pub elev_ft: i32,
    /// "airbase", "fob" or "carrier" — they get different phraseology. A FOB
    /// has no runways.
    pub kind: String,

    // ── runways ────────────────────────────────────────────────────────────
    #[serde(default)]
    pub runways: Vec<AtcRunway>,
    /// The end currently favoured by the wind, by designator. `None` when DCS
    /// reports no usable runway (FARPs, carriers).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub active_runway: Option<String>,
    /// Carrier base recovery course, degrees. Only set for carrier groups.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub brc: Option<u16>,
    /// The ship itself, for a carrier group's Marshal and Approach: set by the
    /// campaign, whose `lat`/`lon` for a carrier are then the ship's.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub carrier: Option<AtcCarrier>,
    /// Every runway end with its threshold, for controllers that work from
    /// the field's geometry (the campaign's full ATC). `heading` here is the
    /// TRUE landing direction, unlike `runways`. The training range leaves
    /// this empty: its `runways` already carry thresholds and true headings.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub ends: Vec<AtcRunway>,
    /// Magnetic variation at the field, degrees east. The campaign's bearings
    /// (`wind_from_deg`, `runways[].heading`) are magnetic; add this to get
    /// true. Zero on the training range, whose bearings are true.
    #[serde(default)]
    pub magvar_deg: f64,

    // ── weather ────────────────────────────────────────────────────────────
    /// Surface wind, direction it blows *from*.
    pub wind_from_deg: u16,
    pub wind_speed_kts: u16,
    pub qnh_inhg: f64,
    pub qnh_hpa: f64,
    /// Field-level pressure, for the altimeter setting on the deck.
    pub qfe_inhg: f64,
    pub qfe_hpa: f64,
    pub temp_c: i16,
    pub dewpoint_c: i16,
    pub visibility_m: u32,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cloud_base_ft: Option<i32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub cloud_cover: Option<String>,
    pub precipitation: bool,
    /// Carrier recovery case (1, 2 or 3) implied by the cloud base.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub recovery_case: Option<u8>,

    // ── campaign state ─────────────────────────────────────────────────────
    /// Logistics rating, 0-100. Drives whether rearm and refuel are available.
    pub logi: u8,
    pub health: u8,
    pub supply: u8,
    pub fuel: u8,
    /// An enemy is inside or close to the zone — the field is under threat and
    /// ATIS says so.
    pub threatened: bool,
    /// Field is serviceable at all (owned, not neutral, logistics alive).
    pub open: bool,
}

/// A human aircraft in an airfield's area of responsibility.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AtcTraffic {
    pub ucid: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub unit_id: Option<u64>,
    pub callsign: String,
    #[serde(default)]
    pub player_name: String,
    pub lat: f64,
    pub lon: f64,
    /// Altitude feet MSL and height above the field, feet.
    pub alt_ft: i32,
    pub agl_ft: i32,
    pub heading: u16,
    pub speed_kts: u16,
    /// Climbing/descending, feet per minute.
    pub vspd_fpm: i32,
    pub on_ground: bool,
    /// Nearest friendly field, and where the aircraft is from it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub field: Option<String>,
    #[serde(default)]
    pub field_brg: u16,
    /// Range to that field, metres.
    #[serde(default)]
    pub field_rng_m: u32,
    /// True when the aircraft is a helicopter — different pattern and
    /// clearances.
    #[serde(default)]
    pub rotary: bool,
    /// An AI flight the range flies for the controllers to work. Its
    /// `player_name` is the DCS group name, which the controllers' commands
    /// (`range-atc`) address.
    #[serde(default)]
    pub ai: bool,
    /// For AI: "departure" or "arrival".
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ai_plan: Option<String>,
    /// For AI: "waiting" (parked, engines running, until released), "holding"
    /// or "active".
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ai_state: Option<String>,
    /// DCS type name ("C-17A").
    #[serde(default)]
    pub unit_type: String,
}

/// One coalition's ATC picture.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct AtcPicture {
    #[serde(default)]
    pub airfields: Vec<AtcAirfield>,
    #[serde(default)]
    pub traffic: Vec<AtcTraffic>,
    /// The mission clock, seconds since midnight, when the picture was made:
    /// a carrier's Marshal gives times by it. The range sends its own.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub mission_s: Option<f64>,
}
