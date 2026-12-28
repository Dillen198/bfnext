//! The ATO: sorties that put pilots into a flight with a flight callsign.
//!
//! A pilot builds a sortie on the dashboard's ATO tab -- "Viper 1", a task, a
//! time window and up to four pilots in positions 1-1 to 1-4 -- and while the
//! window is open the voice GCI addresses each member by that callsign
//! ("Viper 1-2, Magic, ...") instead of their pilot name, and knows who is
//! calling when they say it.
//!
//! The link to the GCI is [`annotate_gci`]: bfdb stamps each flight in the
//! engine's `query-gci` picture with its `ato_callsign` ([`stamp`]) where the
//! GCI's engine calls come through -- `EngineHost::rpc_str` for the
//! in-process GCI and the worker hub for a `bfdb --worker` -- so the worker
//! needs no database and the engine no change.
//!
//! Stored like flight plans (`crate::flightplans`): JSON in a plain sled
//! tree keyed `<instance>\0<id>`, so the sortie can gain fields without
//! making older rows unreadable. Sorties are short-lived: a row is dropped a
//! day after its window closes.

use anyhow::{bail, Result};
use chrono::{DateTime, Duration, Utc};
use dcso3::net::Ucid;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashMap};
use uuid::Uuid;
use yats::{Db, RawTree as Tree};

pub(crate) mod card;
pub(crate) mod map;

/// A DCS flight is at most four aircraft.
pub(crate) const MAX_MEMBERS: usize = 4;
/// Longest window one sortie may hold a callsign for.
pub(crate) const MAX_WINDOW_HOURS: i64 = 12;
/// How far ahead a sortie may be planned.
pub(crate) const MAX_LEAD_DAYS: i64 = 7;
/// The callsign is live from this long before the window opens (start-up and
/// taxi) ...
pub(crate) const GRACE_BEFORE_MIN: i64 = 30;
/// ... until this long after it closes (a late recovery).
pub(crate) const GRACE_AFTER_MIN: i64 = 60;
/// A row outlives its window by this much, then goes.
pub(crate) const KEEP_AFTER_HOURS: i64 = 24;
pub(crate) const MAX_PER_AUTHOR: usize = 10;
pub(crate) const MAX_PER_SIDE: usize = 100;
/// The largest cartridge kept, once its whitespace is gone (`compact_json`).
/// A full Hornet cartridge with its whole RWR and CMDS threat tables is
/// about 230 KB that way.
pub(crate) const MAX_DTC_BYTES: usize = 512 * 1024;
/// The largest file taken before that. DCS saves a cartridge indented, and
/// the indentation alone is most of it: a 1.9 MB Hornet file (15 Dec) was
/// 227 KB of JSON.
pub(crate) const MAX_DTC_UPLOAD_BYTES: usize = 4 * 1024 * 1024;

/// What a flight is for, on the ATO's MSNTYPE line. Empty is allowed: the
/// free-text `task` still says it.
pub(crate) const ROLES: &[&str] = &[
    "CAP",
    "CAS",
    "SEAD",
    "STRIKE",
    "ESCORT",
    "SWEEP",
    "INTERCEPT",
    "RECON",
    "CSAR",
    "LOGISTICS",
    "TANKER",
    "AWACS",
    // the rest of the NATO task list (AJP-3.3), by category; shared/ato
    // groups them the same way for the picker
    "OCA",
    "DCA",
    "DEAD",
    "AP",
    "BMD",
    "AI",
    "XINT",
    "XCAS",
    "SCAR",
    "FACA",
    "TASMO",
    "ASUW",
    "ASW",
    "MPA",
    "MCM",
    "ISR",
    "ISTAR",
    "ELINT",
    "BDA",
    "EW",
    "SOJ",
    "ESJ",
    "AIRDROP",
    "AIRBORNE",
    "SAR",
    "MEDEVAC",
    "SOF",
    "FERRY",
];

/// The kind of combat air patrol, for a CAP, DCA or OCA flight.
pub(crate) const CAP_MODIFIERS: &[&str] =
    &["BARCAP", "TARCAP", "HAVCAP", "MIGCAP", "RESCAP", "FORCAP"];
/// The tasks a [`CAP_MODIFIERS`] entry may qualify.
const CAP_ROLES: &[&str] = &["CAP", "DCA", "OCA"];

/// The family a task is judged as in a [`verdict`].
fn role_family(role: &str) -> &'static str {
    match role {
        "CAS" | "STRIKE" | "SEAD" | "DEAD" | "OCA" | "AI" | "XINT" | "XCAS" | "SCAR"
        | "FACA" | "TASMO" | "ASUW" => "attack",
        "RECON" | "ISR" | "ISTAR" | "ELINT" | "BDA" | "MPA" | "ASW" => "recon",
        "CAP" | "DCA" | "ESCORT" | "SWEEP" | "INTERCEPT" | "AP" | "BMD" => "air",
        _ => "other",
    }
}

/// The co-op bonus, paid once to each pilot of a package flight
/// ([`coop_due`]).
pub(crate) const COOP_BONUS_POINTS: i32 = 50;
/// The least time between two co-op bonuses to one pilot, so a flight
/// deleted and made again doesn't pay again straight away.
pub(crate) const COOP_COOLDOWN_MIN: i64 = 90;
/// How near the task's objective a pilot has to be, airborne: 20 nm.
pub(crate) const COOP_NEAR_M: f64 = 37_040.;
/// How near it another flight of the package has to be at the same moment
/// (an escort or a CAP holds off the target): 40 nm.
pub(crate) const COOP_SUPPORT_M: f64 = 74_080.;
/// Over the target, for the flight's log and report: 10 nm.
pub(crate) const ON_TARGET_M: f64 = 18_520.;

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct Member {
    pub(crate) ucid: String,
    /// The pilot's name when added, for the dashboard. bfdb fills it in from
    /// its own records; what the browser sends is ignored.
    #[serde(default)]
    pub(crate) name: String,
    /// 1 to 4: "Viper 1-2" is position 2.
    pub(crate) position: u8,
}

/// The dashboard's Tasking item a flight was planned against. Copied in
/// when the flight is made: the situation report rebuilds its tasks every
/// time, so this is what the ATO still shows once the task drops off.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct TaskLink {
    /// The report's task id, `"<kind>-<objective>"`: "cas-Al Safira Military
    /// Base". Flights with the same one on a side are a package.
    pub(crate) task_id: String,
    /// "cas", "recon", ...
    pub(crate) kind: String,
    /// The objective's name, empty for a task that has none.
    #[serde(default)]
    pub(crate) objective: String,
    /// "CAS Al Safira Military Base".
    pub(crate) title: String,
    pub(crate) lat: f64,
    pub(crate) lon: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct Sortie {
    /// The flight's callsign word, "Viper".
    pub(crate) callsign: String,
    /// The flight number: "Viper 1".
    pub(crate) number: u8,
    /// "CAP north", "SEAD Kutaisi" -- free text.
    #[serde(default)]
    pub(crate) task: String,
    pub(crate) start: DateTime<Utc>,
    pub(crate) end: DateTime<Utc>,
    /// One of the side's flight plans (`crate::flightplans`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) plan_id: Option<Uuid>,
    #[serde(default)]
    pub(crate) notes: String,
    pub(crate) members: Vec<Member>,
    /// One of [`ROLES`], or empty.
    #[serde(default)]
    pub(crate) role: String,
    /// A second task the flight also flies (CAS + SCAR), or empty.
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub(crate) role2: String,
    /// One of [`CAP_MODIFIERS`] for a CAP/DCA/OCA flight, or empty.
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub(crate) modifier: String,
    /// The Tasking item this flight is part of.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) link: Option<TaskLink>,
    /// Seats anyone on the side may claim (`claim`). An open flight may be
    /// drafted with nobody in it yet.
    #[serde(default)]
    pub(crate) open: bool,
    /// The airframe the flight flies, a Planner aircraft id ("F-16C_50"),
    /// or empty: what a new plan for the flight starts on.
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub(crate) aircraft: String,
    /// The route the Air Tasking Cell drafted with the flight, kept as the
    /// Cell's own so "Default plan" can go back to it. Set by bfdb only: a
    /// save keeps the stored one whatever the browser sends.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) default_plan_id: Option<Uuid>,
}

impl Sortie {
    /// Is the flight in the air window at `now`, grace included? What the
    /// co-op check flies against.
    pub(crate) fn is_live(&self, now: DateTime<Utc>) -> bool {
        self.live_at(now)
    }

    /// "Viper 1".
    pub(crate) fn flight(&self) -> String {
        format!("{} {}", self.callsign, self.number)
    }

    /// "Viper 1-2" for position 2.
    pub(crate) fn member_callsign(&self, position: u8) -> String {
        format!("{} {}-{}", self.callsign, self.number, position)
    }

    fn overlaps(&self, o: &Sortie) -> bool {
        self.start < o.end && o.start < self.end
    }

    /// Is the callsign live at `now`, grace included?
    fn live_at(&self, now: DateTime<Utc>) -> bool {
        now >= self.start - Duration::minutes(GRACE_BEFORE_MIN)
            && now <= self.end + Duration::minutes(GRACE_AFTER_MIN)
    }

    /// How far `now` is outside the window proper; 0 inside it.
    fn distance(&self, now: DateTime<Utc>) -> Duration {
        if now < self.start {
            self.start - now
        } else if now > self.end {
            now - self.end
        } else {
            Duration::zero()
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(crate) struct Stored {
    pub(crate) id: Uuid,
    /// "Blue" or "Red", fixed when the sortie is made.
    pub(crate) side: String,
    /// The creator's session discord id: who may edit or delete it.
    pub(crate) by: String,
    pub(crate) by_name: String,
    pub(crate) created: DateTime<Utc>,
    pub(crate) updated: DateTime<Utc>,
    pub(crate) sortie: Sortie,
    /// The flight's shared cartridge, when someone has attached one. Kept
    /// apart from `sortie`, which is what the edit form sends back.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) dtc: Option<DtcMeta>,
    /// Who drafted an open flight that a claiming pilot then took over.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) drafted_by: Option<String>,
    /// The pilots (ucids) the co-op bonus has been paid to for this flight.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub(crate) coop_paid: Vec<String>,
    /// The generated ATO period this flight was drafted for (`ato_gen`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) cycle: Option<DateTime<Utc>>,
    /// What each pilot (by ucid) has done in the window so far: checked in
    /// on the dashboard, got airborne, reached the target ([`track`]).
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub(crate) log: BTreeMap<String, MemberLog>,
    /// The mission report, written once the window has closed ([`report`]).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) report: Option<Report>,
    /// The flight's objective as it stood when the flight first got over
    /// it ([`note_seen`]). For a BDA flight that is the assessment.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) seen: Option<TargetState>,
    /// Nobody claimed it by the window: the Cell asked the HQ's AI to fly
    /// it ([`crate::ato_gen::handoffs`]), and what the HQ said.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) handed_to_ai: Option<Handoff>,
}

/// The HQ's answer when the Cell handed it an unclaimed flight.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct Handoff {
    pub(crate) at: DateTime<Utc>,
    pub(crate) ok: bool,
    pub(crate) message: String,
}

/// An objective's state, from the engine's `query-objective`.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct TargetState {
    pub(crate) at: DateTime<Utc>,
    /// "Blue" | "Red" | "Neutral".
    pub(crate) owner: String,
    /// Defences, percent.
    pub(crate) health: u8,
    /// Logistics (repair, rearm), percent.
    pub(crate) logi: u8,
    pub(crate) supply: u8,
}

impl TargetState {
    /// From `query-objective`'s JSON; None if it isn't that.
    pub(crate) fn from_engine(v: &serde_json::Value, at: DateTime<Utc>) -> Option<Self> {
        let pct = |k: &str| v[k].as_u64().map(|n| n.min(100) as u8);
        Some(TargetState {
            at,
            owner: v["owner"].as_str()?.to_string(),
            health: pct("health")?,
            logi: pct("logi")?,
            supply: pct("supply").unwrap_or(0),
        })
    }
}

/// Battle damage assessment for a package's target: what a BDA flight saw,
/// against how it stood when the strike got there.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct Bda {
    /// The BDA flight: "Hunter 1".
    pub(crate) by: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) before: Option<TargetState>,
    pub(crate) after: TargetState,
}

/// The tasks whose flights assess a target when they get over it.
pub(crate) const BDA_ROLES: &[&str] = &["BDA", "RECON", "ISR", "ISTAR"];

fn assesses(s: &Stored) -> bool {
    BDA_ROLES.contains(&s.sortie.role.as_str())
        || BDA_ROLES.contains(&s.sortie.role2.as_str())
}

/// Record the target's state the first time a pilot of `s` is over it.
/// True if it changed `s`.
pub(crate) fn note_seen(s: &mut Stored, state: &TargetState) -> bool {
    if s.seen.is_some() || !s.log.values().any(|l| l.on_target.is_some()) {
        return false;
    }
    s.seen = Some(state.clone());
    true
}

/// The BDA for `s`'s target from its package (same side, same task):
/// the first assessing flight over it after `s` got there, measured
/// against `s`'s own picture. For an assessing flight, its own picture
/// against the first strike flight's.
pub(crate) fn bda_for(s: &Stored, all: &[Stored]) -> Option<Bda> {
    let task = &s.sortie.link.as_ref()?.task_id;
    let mates = || {
        all.iter().filter(move |o| {
            o.id != s.id
                && o.side == s.side
                && o.sortie.link.as_ref().is_some_and(|l| &l.task_id == task)
        })
    };
    if assesses(s) {
        let after = s.seen.clone()?;
        let before = mates()
            .filter(|o| !assesses(o))
            .filter_map(|o| o.seen.clone())
            .filter(|t| t.at <= after.at)
            .min_by_key(|t| t.at);
        return Some(Bda { by: s.sortie.flight(), before, after });
    }
    let mine = s.seen.clone();
    let (by, after) = mates()
        .filter(|o| assesses(o))
        .filter_map(|o| Some((o.sortie.flight(), o.seen.clone()?)))
        .filter(|(_, t)| mine.as_ref().is_none_or(|m| t.at >= m.at))
        .min_by_key(|(_, t)| t.at)?;
    Some(Bda { by, before: mine, after })
}

/// One pilot's progress through a flight's window. Each time is the first
/// time it happened; later fixes don't move it.
#[derive(Debug, Clone, Default, Serialize, Deserialize, PartialEq)]
pub(crate) struct MemberLog {
    /// Pressed "Check in" on the dashboard: on their way to a slot.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) checked_in: Option<DateTime<Utc>>,
    /// The engine saw them in the air.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) airborne: Option<DateTime<Utc>>,
    /// Airborne within [`ON_TARGET_M`] of the flight's objective.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) on_target: Option<DateTime<Utc>>,
}

/// How a pilot's sortie in the window ended.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct CrewResult {
    pub(crate) ucid: String,
    pub(crate) name: String,
    /// "landed" | "killed" | "lost" | "no_landing" (from the pilot's sortie
    /// record), or "no_show" when they never took off in the window.
    pub(crate) outcome: String,
    #[serde(default)]
    pub(crate) aircraft: String,
}

/// The flight's mission report: written by bfdb after the window, from the
/// tracked log, the pilots' sortie records and the capture history.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct Report {
    pub(crate) at: DateTime<Utc>,
    /// The first pilot over the target; None if nobody got there (or the
    /// flight has no objective).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) on_target: Option<DateTime<Utc>>,
    /// Reached the target inside the window proper (None: never did).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) on_time: Option<bool>,
    /// The objective changed hands in the window: to whom ("Blue"/"Red").
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) captured_by: Option<String>,
    pub(crate) air_kills: u32,
    pub(crate) ground_kills: u32,
    pub(crate) crew: Vec<CrewResult>,
    /// Judged against the mission type ([`verdict`]): "success" | "partial"
    /// | "failed". Empty on a report from before verdicts.
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub(crate) verdict: String,
    /// Why, in a few words.
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub(crate) why: String,
    /// What a BDA flight of the package saw of the target ([`bda_for`]).
    /// May come after the report itself: the BDA flight is over the target
    /// half an hour after the strike.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) bda: Option<Bda>,
    /// Recon photos of the target taken after the strike got there
    /// ([`bda_photos`]): the imagery behind the assessment.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub(crate) photos: Vec<BdaPhoto>,
}

/// A recon photo that shows a flight's target after the strike.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct BdaPhoto {
    /// The capture's id: `/api/intel/images/<id>`.
    pub(crate) id: Uuid,
    pub(crate) by: String,
    pub(crate) at: DateTime<Utc>,
    /// From the target, metres.
    pub(crate) range_m: u32,
}

/// A photo counts as BDA this close to the target.
pub(crate) const PHOTO_NEAR_M: f64 = 5_000.;
/// And this long after the flight's window closed.
pub(crate) const PHOTO_AFTER_H: i64 = 6;

/// The side's placed recon photos of `s`'s target, taken after the first
/// pilot of the package got over it (or the window opened, if nobody
/// did) and before [`PHOTO_AFTER_H`] past the window: nearest first, at
/// most four. `caps` is (id, side "Blue"/"Red", by, taken, lat, lon).
pub(crate) fn bda_photos(
    s: &Stored,
    since: Option<DateTime<Utc>>,
    caps: &[(Uuid, String, String, DateTime<Utc>, f64, f64)],
) -> Vec<BdaPhoto> {
    let Some(l) = s.sortie.link.as_ref() else { return vec![] };
    if l.lat == 0. && l.lon == 0. {
        return vec![];
    }
    let from = since.unwrap_or(s.sortie.start);
    let to = s.sortie.end + Duration::hours(PHOTO_AFTER_H);
    let mut out: Vec<BdaPhoto> = caps
        .iter()
        .filter(|c| c.1 == s.side && c.3 >= from && c.3 <= to && (c.4 != 0. || c.5 != 0.))
        .filter_map(|c| {
            let d = crate::ato::metres(l.lat, l.lon, c.4, c.5);
            (d <= PHOTO_NEAR_M).then(|| BdaPhoto {
                id: c.0,
                by: c.2.clone(),
                at: c.3,
                range_m: d as u32,
            })
        })
        .collect();
    out.sort_by_key(|p| p.range_m);
    out.truncate(4);
    out
}

/// Great-circle metres.
pub(crate) fn metres(a_lat: f64, a_lon: f64, b_lat: f64, b_lon: f64) -> f64 {
    let (p1, p2) = (a_lat.to_radians(), b_lat.to_radians());
    let (dp, dl) = ((b_lat - a_lat).to_radians(), (b_lon - a_lon).to_radians());
    let h = (dp / 2.).sin().powi(2) + p1.cos() * p2.cos() * (dl / 2.).sin().powi(2);
    2. * 6_371_000. * h.sqrt().min(1.).asin()
}

/// What the ATO tab shows about an attached cartridge. The file itself is in
/// its own tree (`Ato::get_dtc`): the sortie list never carries it.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub(crate) struct DtcMeta {
    pub(crate) filename: String,
    /// The cartridge's `type`, a DCS unit type ("F-16C_50"); empty if it
    /// doesn't say.
    pub(crate) aircraft: String,
    /// `data.terrain`, the map it loads on ("Caucasus"); empty if it doesn't say.
    pub(crate) terrain: String,
    pub(crate) bytes: usize,
    pub(crate) by_name: String,
    pub(crate) at: DateTime<Utc>,
}

/// `text` (JSON) without the whitespace between its tokens, and without a
/// BOM. Everything else is kept byte for byte: strings, numbers as written,
/// key order.
pub(crate) fn compact_json(text: &str) -> String {
    let mut out = String::with_capacity(text.len() / 2);
    let (mut in_str, mut esc) = (false, false);
    for c in text.trim_start_matches('\u{feff}').chars() {
        if in_str {
            out.push(c);
            if esc {
                esc = false;
            } else if c == '\\' {
                esc = true;
            } else if c == '"' {
                in_str = false;
            }
        } else if c == '"' {
            in_str = true;
            out.push(c);
        } else if !c.is_whitespace() {
            out.push(c);
        }
    }
    out
}

/// A cartridge file a pilot uploads, as it is kept.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct CheckedDtc {
    /// The name to save it as.
    pub(crate) filename: String,
    pub(crate) aircraft: String,
    pub(crate) terrain: String,
    /// The file, compacted (`compact_json`).
    pub(crate) text: String,
}

/// Check a cartridge file a pilot uploads: a DCS `.dtc` is JSON,
/// `{name, type, data}`. Only its size and shape are checked; what is in
/// `data` is DCS's business. The size limit is on the file compacted, which
/// is what is kept: DCS reads it the same.
pub(crate) fn check_dtc(filename: &str, text: &str) -> Result<CheckedDtc> {
    if text.len() > MAX_DTC_UPLOAD_BYTES {
        bail!("a cartridge file is at most {} MB", MAX_DTC_UPLOAD_BYTES / (1024 * 1024))
    }
    let v: serde_json::Value = serde_json::from_str(text.trim_start_matches('\u{feff}'))
        .map_err(|_| anyhow::anyhow!("that isn't a DCS cartridge (.dtc) file"))?;
    let text = compact_json(text);
    if text.len() > MAX_DTC_BYTES {
        bail!(
            "that cartridge is {} KB without its spacing; the most is {} KB",
            text.len() / 1024,
            MAX_DTC_BYTES / 1024
        )
    }
    let Some(o) = v.as_object() else { bail!("that isn't a DCS cartridge (.dtc) file") };
    let word = |s: Option<&str>| -> String {
        s.unwrap_or("")
            .chars()
            .filter(|c| c.is_ascii_alphanumeric() || "-_. ".contains(*c))
            .take(32)
            .collect::<String>()
            .trim()
            .to_string()
    };
    let aircraft = word(o.get("type").and_then(|t| t.as_str()));
    let terrain =
        word(o.get("data").and_then(|d| d.get("terrain")).and_then(|t| t.as_str()));
    if !o.get("data").is_some_and(|d| d.is_object()) {
        bail!("that cartridge file has no data in it")
    }
    let stem: String = filename
        .trim()
        .trim_end_matches(".dtc")
        .chars()
        .filter(|c| c.is_ascii_alphanumeric() || "-_. ".contains(*c))
        .take(60)
        .collect::<String>()
        .trim()
        .to_string();
    let stem = if stem.is_empty() { "cartridge".to_string() } else { stem };
    Ok(CheckedDtc { filename: format!("{stem}.dtc"), aircraft, terrain, text })
}

fn clean(s: &str, max: usize, what: &str) -> Result<String> {
    let s = s.trim();
    if s.chars().count() > max {
        bail!("{what} is limited to {max} characters")
    }
    if s.chars().any(|c| c.is_control() && c != '\n') {
        bail!("{what} has control characters in it")
    }
    Ok(s.to_string())
}

/// "viper" -> "Viper". Letters only: the controller reads it aloud and the
/// recogniser has to find it in what a pilot says.
pub(crate) fn callsign_word(s: &str) -> Result<String> {
    let s = s.trim();
    let n = s.chars().count();
    if !(3..=16).contains(&n) || !s.chars().all(|c| c.is_ascii_alphabetic()) {
        bail!("a flight callsign is one word of 3 to 16 letters, like Viper")
    }
    if crate::squadrons::offensive(s) {
        bail!("that callsign isn't allowed, pick another")
    }
    let lower = s.to_ascii_lowercase();
    let mut c = lower.chars();
    Ok(c.next()
        .map(|f| f.to_ascii_uppercase().to_string() + c.as_str())
        .unwrap_or_default())
}

/// Check and normalise a sortie from the browser. `now` bounds the window.
/// Member names are left for the caller to fill from bfdb's own records.
pub(crate) fn validate(s: Sortie, now: DateTime<Utc>) -> Result<Sortie> {
    let callsign = callsign_word(&s.callsign)?;
    if !(1..=9).contains(&s.number) {
        bail!("the flight number is 1 to 9")
    }
    if s.end <= s.start {
        bail!("the window has to end after it starts")
    }
    if s.end - s.start > Duration::hours(MAX_WINDOW_HOURS) {
        bail!("a sortie holds its callsign for at most {MAX_WINDOW_HOURS} hours")
    }
    if s.end <= now {
        bail!("that window is already over")
    }
    if s.start > now + Duration::days(MAX_LEAD_DAYS) {
        bail!("a sortie can be planned at most {MAX_LEAD_DAYS} days ahead")
    }
    if (s.members.is_empty() && !s.open) || s.members.len() > MAX_MEMBERS {
        bail!(
            "a flight has 1 to {MAX_MEMBERS} pilots, or is left open for others to claim"
        )
    }
    let role = s.role.trim().to_ascii_uppercase();
    if !role.is_empty() && !ROLES.contains(&role.as_str()) {
        bail!("{role} isn't a mission type here")
    }
    let mut role2 = s.role2.trim().to_ascii_uppercase();
    if !role2.is_empty() && !ROLES.contains(&role2.as_str()) {
        bail!("{role2} isn't a mission type here")
    }
    if role.is_empty() && !role2.is_empty() {
        bail!("pick the main task before a second one")
    }
    if role2 == role {
        role2.clear();
    }
    let modifier = s.modifier.trim().to_ascii_uppercase();
    if !modifier.is_empty() {
        if !CAP_MODIFIERS.contains(&modifier.as_str()) {
            bail!("{modifier} isn't a kind of CAP here")
        }
        if !CAP_ROLES.contains(&role.as_str()) && !CAP_ROLES.contains(&role2.as_str()) {
            bail!("{modifier} only goes with a CAP, DCA or OCA task")
        }
    }
    let link = match s.link {
        None => None,
        Some(l) => {
            if !(l.lat.is_finite()
                && l.lon.is_finite()
                && (-90. ..=90.).contains(&l.lat)
                && (-180. ..=180.).contains(&l.lon))
            {
                bail!("that task's position is off the map")
            }
            let task_id = clean(&l.task_id, 120, "the task id")?;
            if task_id.is_empty() {
                bail!("the task id is missing")
            }
            Some(TaskLink {
                task_id,
                kind: clean(&l.kind, 20, "the task kind")?.to_ascii_lowercase(),
                objective: clean(&l.objective, 80, "the objective")?,
                title: clean(&l.title, 120, "the task title")?,
                lat: l.lat,
                lon: l.lon,
            })
        }
    };
    let mut members = Vec::with_capacity(s.members.len());
    for m in s.members {
        if !(1..=MAX_MEMBERS as u8).contains(&m.position) {
            bail!("positions are 1 to {MAX_MEMBERS}")
        }
        let ucid: Ucid =
            m.ucid.trim().parse().map_err(|_| anyhow::anyhow!("unknown pilot"))?;
        let ucid = ucid.to_string();
        if members.iter().any(|o: &Member| o.position == m.position) {
            bail!("two pilots are in position {}", m.position)
        }
        if members.iter().any(|o: &Member| o.ucid == ucid) {
            bail!("a pilot is in the flight twice")
        }
        members.push(Member {
            ucid,
            name: clean(&m.name, 40, "a pilot name")?,
            position: m.position,
        });
    }
    members.sort_by_key(|m| m.position);
    Ok(Sortie {
        callsign,
        number: s.number,
        task: clean(&s.task, 40, "the task")?,
        start: s.start,
        end: s.end,
        plan_id: s.plan_id,
        notes: clean(&s.notes, 500, "the notes")?,
        members,
        role,
        role2,
        modifier,
        link,
        open: s.open,
        aircraft: clean(&s.aircraft, 32, "the aircraft")?,
        default_plan_id: None,
    })
}

/// Put `ucid` in the first free seat of an open flight. Claiming a flight
/// nobody is in yet takes it over: the claimer may then change it as their
/// own, and the drafter is kept as `drafted_by`. Returns the seat.
pub(crate) fn claim(
    s: &mut Stored,
    ucid: &str,
    name: &str,
    by: &str,
    by_name: &str,
    now: DateTime<Utc>,
) -> Result<u8> {
    if !s.sortie.open {
        bail!("that flight isn't taking volunteers")
    }
    if s.sortie.end <= now {
        bail!("that flight's window is over")
    }
    if s.sortie.members.iter().any(|m| m.ucid == ucid) {
        bail!("you are already in {}", s.sortie.flight())
    }
    let Some(position) = (1..=MAX_MEMBERS as u8)
        .find(|p| !s.sortie.members.iter().any(|m| m.position == *p))
    else {
        bail!("{} is full", s.sortie.flight())
    };
    if s.sortie.members.is_empty() && s.by != by {
        s.drafted_by.get_or_insert_with(|| s.by_name.clone());
        s.by = by.to_string();
        s.by_name = by_name.to_string();
    }
    s.sortie.members.push(Member {
        ucid: ucid.to_string(),
        name: name.to_string(),
        position,
    });
    s.sortie.members.sort_by_key(|m| m.position);
    s.updated = now;
    Ok(position)
}

/// Where a pilot is, from the engine's `query-player`: airborne, and the
/// jet's DCS (x, z) in metres.
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct Fix {
    pub(crate) in_air: bool,
    pub(crate) pos: Option<(f64, f64)>,
}

/// The packages live at `now`: a side's flights that share a task, where at
/// least two of them have a pilot. Keyed (side, task id); each with the
/// task's objective name.
pub(crate) fn live_packages(
    all: &[Stored],
    now: DateTime<Utc>,
) -> Vec<((String, String), String, Vec<&Stored>)> {
    let mut by: Vec<((String, String), String, Vec<&Stored>)> = vec![];
    for s in all.iter().filter(|s| s.sortie.is_live(now) && !s.sortie.members.is_empty())
    {
        let Some(l) = &s.sortie.link else { continue };
        let k = (s.side.clone(), l.task_id.clone());
        match by.iter_mut().find(|(key, _, _)| *key == k) {
            Some((_, _, v)) => v.push(s),
            None => by.push((k, l.objective.clone(), vec![s])),
        }
    }
    by.retain(|(_, _, v)| v.len() >= 2);
    by
}

/// Who in `package` has earned the co-op bonus now and has not been paid it
/// for that flight: airborne within [`COOP_NEAR_M`] of the objective while a
/// pilot of another flight in the package is airborne within
/// [`COOP_SUPPORT_M`] of it. Each as (flight id, ucid).
pub(crate) fn coop_due(
    package: &[&Stored],
    fixes: &HashMap<String, Fix>,
    target: (f64, f64),
) -> Vec<(Uuid, String)> {
    let within = |ucid: &str, r: f64| {
        fixes.get(ucid).is_some_and(|f| {
            f.in_air
                && f.pos.is_some_and(|(x, z)| {
                    ((x - target.0).powi(2) + (z - target.1).powi(2)).sqrt() <= r
                })
        })
    };
    let mut due = vec![];
    for s in package {
        let supported = package
            .iter()
            .filter(|o| o.id != s.id)
            .any(|o| o.sortie.members.iter().any(|m| within(&m.ucid, COOP_SUPPORT_M)));
        if !supported {
            continue;
        }
        for m in &s.sortie.members {
            if !s.coop_paid.contains(&m.ucid) && within(&m.ucid, COOP_NEAR_M) {
                due.push((s.id, m.ucid.clone()));
            }
        }
    }
    due
}

/// Mark `ucid` checked in on `s`. Only a pilot in the flight, and only
/// before its window (grace included) has closed.
pub(crate) fn check_in(s: &mut Stored, ucid: &str, now: DateTime<Utc>) -> Result<()> {
    if !s.sortie.members.iter().any(|m| m.ucid == ucid) {
        bail!("you aren't in {}", s.sortie.flight())
    }
    if now > s.sortie.end + Duration::minutes(GRACE_AFTER_MIN) {
        bail!("{}'s window is over", s.sortie.flight())
    }
    let e = s.log.entry(ucid.to_string()).or_default();
    if e.checked_in.is_none() {
        e.checked_in = Some(now);
    }
    s.updated = now;
    Ok(())
}

/// Bring `s`'s log up to date from where its pilots are (`fixes`) and where
/// its objective is (`target`, DCS x/z), at `now`. True if anything changed.
pub(crate) fn track(
    s: &mut Stored,
    fixes: &HashMap<String, Fix>,
    target: Option<(f64, f64)>,
    now: DateTime<Utc>,
) -> bool {
    let mut changed = false;
    for m in &s.sortie.members {
        let Some(f) = fixes.get(&m.ucid) else { continue };
        if !f.in_air {
            continue;
        }
        let e = s.log.entry(m.ucid.clone()).or_default();
        if e.airborne.is_none() {
            e.airborne = Some(now);
            changed = true;
        }
        let over = match (f.pos, target) {
            (Some((x, z)), Some((tx, tz))) => {
                ((x - tx).powi(2) + (z - tz).powi(2)).sqrt() <= ON_TARGET_M
            }
            _ => false,
        };
        if over && e.on_target.is_none() {
            e.on_target = Some(now);
            changed = true;
        }
    }
    changed
}

/// Is `s` waiting for its mission report: manned, window and grace over,
/// none written yet.
pub(crate) fn report_due(s: &Stored, now: DateTime<Utc>) -> bool {
    s.report.is_none()
        && !s.sortie.members.is_empty()
        && now > s.sortie.end + Duration::minutes(GRACE_AFTER_MIN)
}

/// A pilot's sortie, as [`report`] needs it.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Flown {
    pub(crate) takeoff: DateTime<Utc>,
    pub(crate) outcome: String,
    pub(crate) aircraft: String,
    pub(crate) air_kills: u32,
    pub(crate) ground_kills: u32,
}

/// The mission report for `s`: `flown` holds each member's sorties (any
/// time; only those that took off in the window, grace included, count),
/// `captures` the (time, objective, side) changes of hands.
pub(crate) fn report(
    s: &Stored,
    flown: &HashMap<String, Vec<Flown>>,
    captures: &[(DateTime<Utc>, String, String)],
    now: DateTime<Utc>,
) -> Report {
    let from = s.sortie.start - Duration::minutes(GRACE_BEFORE_MIN);
    let to = s.sortie.end + Duration::minutes(GRACE_AFTER_MIN);
    let mut air_kills = 0;
    let mut ground_kills = 0;
    let mut crew = vec![];
    for m in &s.sortie.members {
        let in_window: Vec<&Flown> = flown
            .get(&m.ucid)
            .map(|v| v.iter().filter(|f| f.takeoff >= from && f.takeoff <= to).collect())
            .unwrap_or_default();
        for f in &in_window {
            air_kills += f.air_kills;
            ground_kills += f.ground_kills;
        }
        // the last sortie in the window is how their mission ended
        let last = in_window.iter().max_by_key(|f| f.takeoff);
        crew.push(CrewResult {
            ucid: m.ucid.clone(),
            name: m.name.clone(),
            outcome: last.map(|f| f.outcome.clone()).unwrap_or_else(|| "no_show".into()),
            aircraft: last.map(|f| f.aircraft.clone()).unwrap_or_default(),
        });
    }
    let on_target = s.log.values().filter_map(|l| l.on_target).min();
    let on_time = on_target.map(|t| t >= s.sortie.start && t <= s.sortie.end);
    let objective = s.sortie.link.as_ref().map(|l| l.objective.as_str()).unwrap_or("");
    let captured_by = if objective.is_empty() {
        None
    } else {
        captures
            .iter()
            .filter(|(t, o, _)| o == objective && *t >= from && *t <= to)
            .max_by_key(|(t, _, _)| *t)
            .map(|(_, _, side)| side.clone())
    };
    let mut r = Report {
        at: now,
        on_target,
        on_time,
        captured_by,
        air_kills,
        ground_kills,
        crew,
        verdict: String::new(),
        why: String::new(),
        bda: None,
        photos: vec![],
    };
    let (v, why) = verdict(s, &r);
    r.verdict = v.to_string();
    r.why = why;
    r
}

/// Did the flight do its job? Judged the way a Falcon BMS debrief does, by
/// mission type, from what bfdb can see: whether it got over the target,
/// whether the objective changed hands, and what it killed.
pub(crate) fn verdict(s: &Stored, r: &Report) -> (&'static str, String) {
    if r.crew.iter().all(|c| c.outcome == "no_show") {
        return ("failed", "nobody flew it".into());
    }
    let kind = s.sortie.link.as_ref().map(|l| l.kind.as_str()).unwrap_or("");
    let role = if s.sortie.role.is_empty() {
        kind.to_uppercase()
    } else {
        s.sortie.role.clone()
    };
    let has_target = s.sortie.link.as_ref().is_some_and(|l| !l.objective.is_empty());
    let ours = r.captured_by.as_deref() == Some(s.side.as_str());
    let theirs = r.captured_by.as_deref().is_some_and(|c| c != s.side);
    let objective =
        s.sortie.link.as_ref().map(|l| l.objective.clone()).unwrap_or_default();
    let over = r.on_target.is_some();
    if kind == "defend" {
        return if theirs {
            ("failed", format!("{objective} was lost"))
        } else if over {
            ("success", format!("{objective} held"))
        } else {
            ("partial", format!("{objective} held, but the flight never got there"))
        };
    }
    if kind == "capture" && ours {
        return ("success", format!("{objective} taken"));
    }
    match role_family(&role) {
        "attack" => {
            if ours {
                ("success", format!("{objective} taken"))
            } else if has_target && !over {
                ("failed", "never reached the target".into())
            } else if r.ground_kills > 0 {
                ("success", format!("{} ground kill(s)", r.ground_kills))
            } else if theirs {
                ("failed", format!("{objective} was lost"))
            } else {
                ("partial", "over the target, nothing destroyed".into())
            }
        }
        "recon" => {
            if over || !has_target {
                ("success", "target photographed".into())
            } else {
                ("failed", "never reached the target".into())
            }
        }
        "air" => {
            if theirs {
                ("partial", format!("{objective} fell while we were up"))
            } else if r.air_kills > 0 {
                ("success", format!("{} air kill(s)", r.air_kills))
            } else if over || !has_target {
                ("success", "on station, no losses to the enemy".into())
            } else {
                ("partial", "never reached the station".into())
            }
        }
        _ => {
            if over || !has_target {
                ("success", "flown as tasked".into())
            } else {
                ("partial", "never reached the target".into())
            }
        }
    }
}

/// Why `s` can't sit beside the sorties already in `others` (the same
/// instance, any side): a pilot already flying in one at that time, or the
/// same callsign twice on one side at once.
pub(crate) fn conflict(s: &Stored, others: &[Stored]) -> Option<String> {
    for o in others.iter().filter(|o| o.id != s.id && o.sortie.overlaps(&s.sortie)) {
        if o.side == s.side
            && o.sortie.number == s.sortie.number
            && o.sortie.callsign.eq_ignore_ascii_case(&s.sortie.callsign)
        {
            return Some(format!("{} is already flying at that time", o.sortie.flight()));
        }
        if let Some(m) = s
            .sortie
            .members
            .iter()
            .find(|m| o.sortie.members.iter().any(|x| x.ucid == m.ucid))
        {
            let who = if m.name.is_empty() { "a pilot" } else { m.name.as_str() };
            return Some(format!(
                "{who} is already in {} at that time",
                o.sortie.flight()
            ));
        }
    }
    None
}

/// Each pilot's live callsign on `side` at `now`, by ucid. A pilot is in one
/// sortie at a time, but the grace either side of two back-to-back windows
/// can overlap; the sortie whose window is nearer `now` wins.
pub(crate) fn live_callsigns(
    all: &[Stored],
    side: &str,
    now: DateTime<Utc>,
) -> HashMap<Ucid, String> {
    let mut best: HashMap<Ucid, (Duration, String)> = HashMap::new();
    for s in all.iter().filter(|s| s.side == side && s.sortie.live_at(now)) {
        let d = s.sortie.distance(now);
        for m in &s.sortie.members {
            let Ok(u) = m.ucid.parse::<Ucid>() else { continue };
            let cs = s.sortie.member_callsign(m.position);
            match best.get(&u) {
                Some((bd, _)) if *bd <= d => {}
                _ => {
                    best.insert(u, (d, cs));
                }
            }
        }
    }
    best.into_iter().map(|(u, (_, cs))| (u, cs)).collect()
}

/// Stamp `ato_callsign` on each flight in a `query-gci` picture whose pilot
/// is in a live sortie on `side` ("blue"/"red"). Anything that doesn't parse
/// goes back untouched: the GCI must never lose its picture over the ATO.
pub(crate) fn annotate_picture(json: String, live: &HashMap<Ucid, String>) -> String {
    if live.is_empty() {
        return json;
    }
    let Ok(mut v) = serde_json::from_str::<serde_json::Value>(&json) else { return json };
    let Some(flights) = v.get_mut("flights").and_then(|f| f.as_array_mut()) else {
        return json;
    };
    let mut any = false;
    for f in flights {
        let Some(u) =
            f.get("ucid").and_then(|u| u.as_str()).and_then(|u| u.parse::<Ucid>().ok())
        else {
            continue;
        };
        if let (Some(cs), Some(o)) = (live.get(&u), f.as_object_mut()) {
            o.insert("ato_callsign".into(), serde_json::Value::String(cs.clone()));
            any = true;
        }
    }
    if !any {
        return json;
    }
    serde_json::to_string(&v).unwrap_or(json)
}

/// [`annotate_picture`] with this instance's sorties, read now.
pub(crate) fn annotate_gci(
    store: &Ato,
    instance: &str,
    side: &str,
    json: String,
) -> String {
    let side = match side {
        "red" | "Red" => "Red",
        _ => "Blue",
    };
    match store.list(instance, Some(side)) {
        Ok(all) => annotate_picture(json, &live_callsigns(&all, side, Utc::now())),
        Err(e) => {
            log::warn!("ato: reading sorties for the GCI picture: {e:#}");
            json
        }
    }
}

/// The side a `query-gci` call asks for, when this is one: what [`stamp`]
/// needs. Taken before the call, since the call consumes its arguments.
pub(crate) fn gci_side(
    proc_name: &str,
    args: &[(&str, netidx::publisher::Value)],
) -> Option<String> {
    if proc_name != "query-gci" {
        return None;
    }
    args.iter().find(|(k, _)| *k == "side").and_then(|(_, v)| match v {
        netidx::publisher::Value::String(s) => Some(s.to_string()),
        _ => None,
    })
}

/// Stamp a `query-gci` reply with the ATO's callsigns (`side` from
/// [`gci_side`]); any other reply goes back as it came. Called where the GCI
/// reaches the engine -- `EngineHost::rpc_str` in bfdb and the worker hub --
/// and not inside `call_engine_rpc_str`, whose future every dashboard
/// handler carries.
pub(crate) fn stamp(
    db: &crate::db::StatsDb,
    instance: &str,
    side: Option<String>,
    reply: String,
) -> String {
    match side {
        Some(side) => annotate_gci(db.ato(), instance, &side, reply),
        None => reply,
    }
}

#[derive(Clone)]
pub(crate) struct Ato {
    sorties: Tree,
    /// Attached cartridge files, by the sortie's key.
    dtc: Tree,
}

fn key(instance: &str, id: &Uuid) -> Vec<u8> {
    let mut k = instance.as_bytes().to_vec();
    k.push(0);
    k.extend_from_slice(id.as_bytes());
    k
}

impl Ato {
    pub(crate) fn new(db: &Db) -> Result<Self> {
        Ok(Self { sorties: db.open_tree("ato_sorties")?, dtc: db.open_tree("ato_dtc")? })
    }

    /// Every sortie on `instance`, or only `side`'s, by window start. A row
    /// this build cannot read is skipped rather than failing the list.
    pub(crate) fn list(&self, instance: &str, side: Option<&str>) -> Result<Vec<Stored>> {
        let mut prefix = instance.as_bytes().to_vec();
        prefix.push(0);
        let mut out = Vec::new();
        for r in self.sorties.scan_prefix(&prefix) {
            let (_, v) = r?;
            let Ok(s) = serde_json::from_slice::<Stored>(&v) else { continue };
            if side.is_none_or(|x| s.side == x) {
                out.push(s);
            }
        }
        out.sort_by_key(|s| (s.sortie.start, s.sortie.number));
        Ok(out)
    }

    pub(crate) fn get(&self, instance: &str, id: &Uuid) -> Result<Option<Stored>> {
        match self.sorties.get(key(instance, id))? {
            Some(v) => Ok(Some(serde_json::from_slice(&v)?)),
            None => Ok(None),
        }
    }

    pub(crate) fn put(&self, instance: &str, s: &Stored) -> Result<()> {
        self.sorties.insert(key(instance, &s.id), serde_json::to_vec(s)?)?;
        Ok(())
    }

    /// The sortie and its cartridge.
    pub(crate) fn delete(&self, instance: &str, id: &Uuid) -> Result<()> {
        self.sorties.remove(key(instance, id))?;
        self.dtc.remove(key(instance, id))?;
        Ok(())
    }

    pub(crate) fn put_dtc(&self, instance: &str, id: &Uuid, text: &str) -> Result<()> {
        self.dtc.insert(key(instance, id), text.as_bytes().to_vec())?;
        Ok(())
    }

    pub(crate) fn get_dtc(&self, instance: &str, id: &Uuid) -> Result<Option<String>> {
        match self.dtc.get(key(instance, id))? {
            Some(v) => Ok(Some(String::from_utf8(v.to_vec())?)),
            None => Ok(None),
        }
    }

    pub(crate) fn delete_dtc(&self, instance: &str, id: &Uuid) -> Result<()> {
        self.dtc.remove(key(instance, id))?;
        Ok(())
    }

    /// Drop sorties whose window closed more than a day before `now`, and
    /// return them.
    pub(crate) fn prune(
        &self,
        instance: &str,
        now: DateTime<Utc>,
    ) -> Result<Vec<Stored>> {
        let old: Vec<_> = self
            .list(instance, None)?
            .into_iter()
            .filter(|s| s.sortie.end + Duration::hours(KEEP_AFTER_HOURS) < now)
            .collect();
        for s in &old {
            self.delete(instance, &s.id)?;
        }
        Ok(old)
    }

    /// Refuse a new sortie past the per-author or per-side cap (open ones).
    pub(crate) fn check_quota(
        &self,
        instance: &str,
        side: &str,
        by: &str,
        now: DateTime<Utc>,
    ) -> Result<()> {
        let open: Vec<_> = self
            .list(instance, Some(side))?
            .into_iter()
            .filter(|s| s.sortie.end > now)
            .collect();
        if open.len() >= MAX_PER_SIDE {
            bail!("your coalition has {MAX_PER_SIDE} sorties planned; let some finish first")
        }
        if open.iter().filter(|s| s.by == by).count() >= MAX_PER_AUTHOR {
            bail!("you have {MAX_PER_AUTHOR} sorties planned; delete some first")
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const A: &str = "0123456789abcdef0123456789abcdef";
    const B: &str = "fedcba9876543210fedcba9876543210";
    const C: &str = "00112233445566778899aabbccddeeff";

    fn t(h: i64) -> DateTime<Utc> {
        DateTime::from_timestamp(1_800_000_000, 0).unwrap() + Duration::hours(h)
    }

    fn member(ucid: &str, position: u8) -> Member {
        Member { ucid: ucid.into(), name: format!("pilot{position}"), position }
    }

    fn sortie() -> Sortie {
        Sortie {
            callsign: " viper ".into(),
            number: 1,
            task: " CAP north ".into(),
            start: t(1),
            end: t(3),
            plan_id: None,
            notes: String::new(),
            members: vec![member(B, 2), member(A, 1)],
            role: String::new(),
            role2: String::new(),
            modifier: String::new(),
            link: None,
            open: false,
            aircraft: String::new(),
            default_plan_id: None,
        }
    }

    fn stored(side: &str, s: Sortie) -> Stored {
        Stored {
            id: Uuid::new_v4(),
            side: side.into(),
            by: "1".into(),
            by_name: "lead".into(),
            created: t(0),
            updated: t(0),
            sortie: validate(s, t(0)).unwrap(),
            dtc: None,
            drafted_by: None,
            coop_paid: vec![],
            cycle: None,
            log: BTreeMap::new(),
            report: None,
            seen: None,
            handed_to_ai: None,
        }
    }

    fn link(task: &str) -> TaskLink {
        TaskLink {
            task_id: task.into(),
            kind: "cas".into(),
            objective: "Al Safira".into(),
            title: "CAS Al Safira".into(),
            lat: 36.0,
            lon: 37.0,
        }
    }

    #[test]
    fn roles_links_and_open_flights() {
        let mut s = sortie();
        s.role = " escort ".into();
        s.link = Some(link("cas-Al Safira"));
        let v = validate(s.clone(), t(0)).unwrap();
        assert_eq!(v.role, "ESCORT");
        assert_eq!(v.link.unwrap().task_id, "cas-Al Safira");
        s.role = "BOMBING".into();
        assert!(validate(s.clone(), t(0)).is_err());
        // two tasks, and a kind of CAP only on a CAP-family task
        s.role = "cas".into();
        s.role2 = " scar ".into();
        let v = validate(s.clone(), t(0)).unwrap();
        assert_eq!((v.role.as_str(), v.role2.as_str()), ("CAS", "SCAR"));
        s.modifier = "barcap".into();
        assert!(validate(s.clone(), t(0)).is_err());
        s.role2 = "DCA".into();
        assert_eq!(validate(s.clone(), t(0)).unwrap().modifier, "BARCAP");
        s.modifier = "SUPERCAP".into();
        assert!(validate(s.clone(), t(0)).is_err());
        s.modifier = String::new();
        s.role2 = "CAS".into();
        assert_eq!(validate(s.clone(), t(0)).unwrap().role2, "");
        s.role = String::new();
        s.role2 = "SCAR".into();
        assert!(validate(s.clone(), t(0)).is_err());
        s.role2 = String::new();
        s.role = String::new();
        // nobody in it is fine only for an open flight
        s.members.clear();
        assert!(validate(s.clone(), t(0)).is_err());
        s.open = true;
        assert!(validate(s.clone(), t(0)).is_ok());
        let mut bad = s.clone();
        bad.link.as_mut().unwrap().lat = f64::NAN;
        assert!(validate(bad, t(0)).is_err());
        let mut bad = s;
        bad.link.as_mut().unwrap().task_id = " ".into();
        assert!(validate(bad, t(0)).is_err());
    }

    #[test]
    fn claiming_seats() {
        let mut s = sortie();
        s.members = vec![];
        s.open = true;
        let mut st = stored("Blue", s);
        // the first claimer takes over a flight with nobody in it
        assert_eq!(claim(&mut st, A, "alpha", "9", "Alpha", t(0)).unwrap(), 1);
        assert_eq!((st.by.as_str(), st.drafted_by.as_deref()), ("9", Some("lead")));
        assert!(claim(&mut st, A, "alpha", "9", "Alpha", t(0)).is_err());
        // the next ones only fill seats
        assert_eq!(claim(&mut st, B, "bravo", "8", "Bravo", t(0)).unwrap(), 2);
        assert_eq!(st.by, "9");
        claim(&mut st, C, "c", "7", "C", t(0)).unwrap();
        claim(&mut st, &format!("{:032x}", 4), "d", "6", "D", t(0)).unwrap();
        assert!(claim(&mut st, &format!("{:032x}", 5), "e", "5", "E", t(0)).is_err());
        // a closed flight or a finished one takes nobody
        let mut closed = stored("Blue", sortie());
        assert!(claim(&mut closed, C, "c", "7", "C", t(0)).is_err());
        closed.sortie.open = true;
        assert!(claim(&mut closed, C, "c", "7", "C", t(4)).is_err());
        assert_eq!(claim(&mut closed, C, "c", "7", "C", t(0)).unwrap(), 3);
        assert_eq!(closed.by, "1", "a flight with pilots in it keeps its maker");
    }

    #[test]
    fn coop_bonus_needs_the_package_together_over_the_target() {
        let mut cas = sortie();
        cas.link = Some(link("cas-Al Safira"));
        cas.members = vec![member(A, 1)];
        let cas = stored("Blue", cas);
        let mut esc = sortie();
        esc.callsign = "Colt".into();
        esc.link = Some(link("cas-Al Safira"));
        esc.members = vec![member(B, 1)];
        let esc = stored("Blue", esc);
        // another task's flight, and a red one on the same task, aren't in it
        let mut other = sortie();
        other.callsign = "Hawg".into();
        other.link = Some(link("sead-Hatay"));
        other.members = vec![member(C, 1)];
        let all = vec![cas.clone(), esc.clone(), stored("Blue", other)];
        let packages = live_packages(&all, t(2));
        assert_eq!(packages.len(), 1);
        assert_eq!(packages[0].1, "Al Safira");
        assert!(live_packages(&all, t(0) - Duration::hours(1)).is_empty());
        let pkg = &packages[0].2;
        let at = |x: f64| Fix { in_air: true, pos: Some((x, 0.)) };
        let target = (0., 0.);
        // the CAS over the target, the escort 30 nm off: both paid
        let mut fixes = HashMap::new();
        fixes.insert(A.to_string(), at(5_000.));
        fixes.insert(B.to_string(), at(55_000.));
        let due = coop_due(pkg, &fixes, target);
        assert_eq!(due, vec![(cas.id, A.to_string())]);
        // the escort comes in too
        fixes.insert(B.to_string(), at(30_000.));
        assert_eq!(coop_due(pkg, &fixes, target).len(), 2);
        // alone over the target is no package
        fixes.insert(B.to_string(), at(200_000.));
        assert!(coop_due(pkg, &fixes, target).is_empty());
        // on the ground doesn't count
        fixes.insert(B.to_string(), Fix { in_air: false, pos: Some((0., 0.)) });
        assert!(coop_due(pkg, &fixes, target).is_empty());
        // paid once per flight
        fixes.insert(B.to_string(), at(0.));
        let mut paid = cas.clone();
        paid.coop_paid.push(A.into());
        let pkg2 = vec![&paid, &esc];
        assert_eq!(coop_due(&pkg2, &fixes, target), vec![(esc.id, B.to_string())]);
    }

    #[test]
    fn cartridge_files_are_checked() {
        let dtc =
            r#"{"name":"CAP","type":"F-16C_50","data":{"terrain":"Caucasus","MPD":{}}}"#;
        let c = check_dtc("Viper 1 <CAP>.dtc", dtc).unwrap();
        assert_eq!(
            (c.filename.as_str(), c.aircraft.as_str(), c.terrain.as_str()),
            ("Viper 1 CAP.dtc", "F-16C_50", "Caucasus")
        );
        assert_eq!(c.text, dtc);
        // a BOM in front, as some editors save it, is fine
        assert!(check_dtc("a.dtc", &format!("\u{feff}{dtc}")).is_ok());
        assert_eq!(check_dtc("", dtc).unwrap().filename, "cartridge.dtc");
        assert!(check_dtc("a.dtc", "not json").is_err());
        assert!(check_dtc("a.dtc", "[1, 2]").is_err());
        assert!(check_dtc("a.dtc", r#"{"type":"F-16C_50"}"#).is_err());
        let big = format!(r#"{{"data":{{"x":"{}"}}}}"#, "a".repeat(MAX_DTC_BYTES));
        assert!(check_dtc("a.dtc", &big).is_err());
        // DCS's indentation doesn't count (15 Dec: a 1.9 MB Hornet cartridge
        // that is 227 KB of JSON)
        let indented = format!(
            "{{\n{pad}\"name\": \"SEAD\",\n{pad}\"data\": {{\"x\": \"{a}\"}}\n}}",
            pad = " ".repeat(400 * 1024),
            a = "a".repeat(300 * 1024),
        );
        assert!(indented.len() > MAX_DTC_BYTES);
        let c = check_dtc("a.dtc", &indented).unwrap();
        assert!(c.text.len() < MAX_DTC_BYTES);
        assert!(c.text.starts_with(r#"{"name":"SEAD","data":{"x":"aaa"#));
    }

    #[test]
    fn compacting_keeps_everything_but_the_spacing() {
        let pretty = "\u{feff}{\n  \"a b\": \"x  \\\" y\",\n  \"n\": [1.0, -2e5,\ttrue, null]\r\n}";
        assert_eq!(compact_json(pretty), r#"{"a b":"x  \" y","n":[1.0,-2e5,true,null]}"#);
        let v: serde_json::Value = serde_json::from_str(&compact_json(pretty)).unwrap();
        assert_eq!(v["a b"], "x  \" y");
    }

    #[test]
    fn a_cartridge_goes_with_its_sortie() {
        let db = yats::Db::temporary_sled().unwrap();
        let ato = Ato::new(&db).unwrap();
        let a = stored("Blue", sortie());
        ato.put("main", &a).unwrap();
        ato.put_dtc("main", &a.id, "{}").unwrap();
        assert_eq!(ato.get_dtc("main", &a.id).unwrap().as_deref(), Some("{}"));
        assert!(ato.get_dtc("other", &a.id).unwrap().is_none());
        ato.delete("main", &a.id).unwrap();
        assert!(ato.get_dtc("main", &a.id).unwrap().is_none());
    }

    #[test]
    fn validate_keeps_the_aircraft_but_not_a_default_plan() {
        let s = validate(
            Sortie {
                aircraft: " F-16C_50 ".into(),
                default_plan_id: Some(Uuid::new_v4()),
                ..sortie()
            },
            t(0),
        )
        .unwrap();
        assert_eq!(s.aircraft, "F-16C_50");
        // only bfdb sets it: a browser cannot point a flight at another route
        assert_eq!(s.default_plan_id, None);
    }

    #[test]
    fn validate_normalises() {
        let s = validate(sortie(), t(0)).unwrap();
        assert_eq!(s.callsign, "Viper");
        assert_eq!(s.task, "CAP north");
        assert_eq!(s.members[0].position, 1);
        assert_eq!(s.members[0].ucid, A);
        assert_eq!(s.flight(), "Viper 1");
        assert_eq!(s.member_callsign(2), "Viper 1-2");
        // a ucid in capitals is the same pilot
        let mut up = sortie();
        up.members[0].ucid = B.to_uppercase();
        assert_eq!(validate(up, t(0)).unwrap().members[1].ucid, B);
    }

    #[test]
    fn validate_rejects_bad_input() {
        let bad = |f: fn(&mut Sortie)| {
            let mut s = sortie();
            f(&mut s);
            validate(s, t(0)).is_err()
        };
        assert!(bad(|s| s.callsign = "Vi".into()));
        assert!(bad(|s| s.callsign = "Viper1".into()));
        assert!(bad(|s| s.callsign = "Big Dog".into()));
        assert!(bad(|s| s.callsign = "a".repeat(17)));
        assert!(bad(|s| s.number = 0));
        assert!(bad(|s| s.number = 10));
        assert!(bad(|s| s.end = s.start));
        assert!(bad(|s| s.end = s.start + Duration::hours(MAX_WINDOW_HOURS + 1)));
        assert!(bad(|s| {
            s.start = t(-5);
            s.end = t(-1);
        }));
        assert!(bad(|s| {
            s.start = t(24 * 8);
            s.end = t(24 * 8 + 1);
        }));
        assert!(bad(|s| s.members.clear()));
        assert!(bad(|s| s.members[1].position = 2));
        assert!(bad(|s| s.members[1].ucid = B.into()));
        assert!(bad(|s| s.members[0].position = 5));
        assert!(bad(|s| s.members[0].ucid = "not a ucid".into()));
        assert!(bad(|s| {
            s.members = (1..=5).map(|p| member(&format!("{p:032x}"), p)).collect()
        }));
        assert!(bad(|s| s.task = "x".repeat(41)));
        assert!(bad(|s| s.notes = "\u{7}".into()));
    }

    #[test]
    fn conflicts() {
        let viper = stored("Blue", sortie());
        // the same pilot in another flight at an overlapping time
        let mut s = sortie();
        s.callsign = "Colt".into();
        s.members = vec![member(A, 1)];
        let colt = stored("Blue", s.clone());
        assert!(conflict(&colt, std::slice::from_ref(&viper))
            .unwrap()
            .contains("Viper 1"));
        // ... but not once the first window has closed
        s.start = t(3);
        s.end = t(5);
        let later = stored("Blue", s);
        assert!(conflict(&later, std::slice::from_ref(&viper)).is_none());
        // the same callsign twice on one side
        let mut s = sortie();
        s.members = vec![member(C, 1)];
        let twin = stored("Blue", s.clone());
        assert!(conflict(&twin, std::slice::from_ref(&viper))
            .unwrap()
            .contains("already flying"));
        // the other side may use it
        assert!(conflict(&stored("Red", s), std::slice::from_ref(&viper)).is_none());
        // a sortie never conflicts with itself (an edit)
        assert!(conflict(&viper, std::slice::from_ref(&viper)).is_none());
    }

    #[test]
    fn live_callsigns_follow_the_window() {
        let viper = stored("Blue", sortie());
        let all = vec![viper];
        let a: Ucid = A.parse().unwrap();
        let b: Ucid = B.parse().unwrap();
        // before the grace: nothing
        assert!(live_callsigns(&all, "Blue", t(0)).is_empty());
        // in the start-up grace
        let at = t(1) - Duration::minutes(GRACE_BEFORE_MIN - 1);
        assert_eq!(live_callsigns(&all, "Blue", at)[&b], "Viper 1-2");
        let live = live_callsigns(&all, "Blue", t(2));
        assert_eq!(live[&a], "Viper 1-1");
        assert_eq!(live[&b], "Viper 1-2");
        // the other side's picture never gets it
        assert!(live_callsigns(&all, "Red", t(2)).is_empty());
        // a late recovery keeps it; after that it's gone
        assert_eq!(live_callsigns(&all, "Blue", t(3) + Duration::minutes(59)).len(), 2);
        assert!(live_callsigns(&all, "Blue", t(3) + Duration::minutes(61)).is_empty());
    }

    #[test]
    fn back_to_back_sorties_pick_the_nearer_window() {
        let first = stored("Blue", sortie());
        let mut s = sortie();
        s.callsign = "Colt".into();
        s.start = t(3);
        s.end = t(5);
        let second = stored("Blue", s);
        let all = vec![first, second];
        let a: Ucid = A.parse().unwrap();
        // 20 minutes before the switch: still Viper; 20 after: Colt
        assert_eq!(
            live_callsigns(&all, "Blue", t(3) - Duration::minutes(20))[&a],
            "Viper 1-1"
        );
        assert_eq!(
            live_callsigns(&all, "Blue", t(3) + Duration::minutes(20))[&a],
            "Colt 1-1"
        );
    }

    #[test]
    fn annotate_stamps_only_known_pilots() {
        let picture = serde_json::json!({
            "side": "blue",
            "flights": [
                { "ucid": A, "callsign": "Enfield11", "contacts": [] },
                { "ucid": C, "callsign": "Colt11", "contacts": [] },
            ],
            "anything_else": 7,
        })
        .to_string();
        let mut live = HashMap::new();
        live.insert(A.parse::<Ucid>().unwrap(), "Viper 1-1".to_string());
        let out: serde_json::Value =
            serde_json::from_str(&annotate_picture(picture.clone(), &live)).unwrap();
        assert_eq!(out["flights"][0]["ato_callsign"], "Viper 1-1");
        assert!(out["flights"][1].get("ato_callsign").is_none());
        assert_eq!(out["anything_else"], 7);
        // what can't be read goes back as it came
        assert_eq!(annotate_picture("not json".into(), &live), "not json");
        // and with no sorties nothing is touched
        assert_eq!(annotate_picture(picture.clone(), &HashMap::new()), picture);
        // the stamped flight is still a GCI flight
        let stamped = annotate_picture(
            serde_json::json!({ "flights": [{
                "ucid": A, "callsign": "Enfield11", "lat": 0.0, "lon": 0.0,
                "alt_m": 0, "heading": 0, "speed_ms": 0, "contacts": []
            }] })
            .to_string(),
            &live,
        );
        let v: serde_json::Value = serde_json::from_str(&stamped).unwrap();
        let f: bfprotocols::gci::GciFlight =
            serde_json::from_value(v["flights"][0].clone()).unwrap();
        assert_eq!(f.ato_callsign.as_deref(), Some("Viper 1-1"));
    }

    #[test]
    fn only_gci_pictures_are_stamped() {
        use netidx::publisher::Value;
        let side = vec![("side", Value::from("red"))];
        assert_eq!(gci_side("query-gci", &side).as_deref(), Some("red"));
        assert_eq!(gci_side("query-atc", &side), None);
        assert_eq!(gci_side("query-gci", &[]), None);
    }

    #[test]
    fn store_is_per_instance_and_prunes() {
        let db = yats::Db::temporary_sled().unwrap();
        let ato = Ato::new(&db).unwrap();
        let a = stored("Blue", sortie());
        let b = stored("Red", sortie());
        ato.put("main", &a).unwrap();
        ato.put("main", &b).unwrap();
        ato.put("other", &stored("Blue", sortie())).unwrap();
        assert_eq!(ato.list("main", None).unwrap().len(), 2);
        assert_eq!(ato.list("main", Some("Blue")).unwrap()[0].id, a.id);
        assert!(ato.get("other", &b.id).unwrap().is_none());
        assert!(ato.check_quota("main", "Blue", "1", t(0)).is_ok());
        assert_eq!(ato.prune("main", t(3 + KEEP_AFTER_HOURS - 1)).unwrap().len(), 0);
        assert_eq!(ato.prune("main", t(3 + KEEP_AFTER_HOURS + 1)).unwrap().len(), 2);
        assert!(ato.list("main", None).unwrap().is_empty());
        assert_eq!(ato.list("other", None).unwrap().len(), 1);
    }

    #[test]
    fn annotate_gci_reads_the_store() {
        let db = yats::Db::temporary_sled().unwrap();
        let ato = Ato::new(&db).unwrap();
        let now = Utc::now();
        let mut s = sortie();
        s.start = now - Duration::hours(1);
        s.end = now + Duration::hours(1);
        let st = Stored { sortie: validate(s, now).unwrap(), ..stored("Blue", sortie()) };
        ato.put("main", &st).unwrap();
        let pic = serde_json::json!({ "flights": [{ "ucid": B }] }).to_string();
        let out: serde_json::Value =
            serde_json::from_str(&annotate_gci(&ato, "main", "blue", pic.clone()))
                .unwrap();
        assert_eq!(out["flights"][0]["ato_callsign"], "Viper 1-2");
        assert_eq!(annotate_gci(&ato, "main", "red", pic.clone()), pic);
        assert_eq!(annotate_gci(&ato, "other", "blue", pic.clone()), pic);
    }

    #[test]
    fn bda_flights_assess_the_package_target() {
        let state = |at, health, logi| TargetState {
            at,
            owner: "Red".into(),
            health,
            logi,
            supply: 50,
        };
        let flight = |callsign: &str, role: &str| {
            let mut s = sortie();
            s.callsign = callsign.into();
            s.role = role.into();
            s.link = Some(link("strike-Gali"));
            let mut st = stored("Blue", s);
            st.id = Uuid::new_v4();
            st
        };
        let mut strike = flight("Devil", "STRIKE");
        let mut bda = flight("Hunter", "BDA");
        // nothing seen until a pilot is over the target
        assert!(!note_seen(&mut strike, &state(t(2), 80, 90)));
        strike
            .log
            .insert(A.into(), MemberLog { on_target: Some(t(2)), ..Default::default() });
        assert!(note_seen(&mut strike, &state(t(2), 80, 90)));
        // only the first look counts
        assert!(!note_seen(&mut strike, &state(t(3), 10, 10)));
        assert_eq!(strike.seen.as_ref().unwrap().health, 80);
        // no BDA flight over it yet: no assessment
        let all = vec![strike.clone(), bda.clone()];
        assert_eq!(bda_for(&strike, &all), None);
        bda.log
            .insert(B.into(), MemberLog { on_target: Some(t(3)), ..Default::default() });
        note_seen(&mut bda, &state(t(3), 35, 60));
        let all = vec![strike.clone(), bda.clone()];
        let got = bda_for(&strike, &all).unwrap();
        assert_eq!(got.by, "Hunter 1");
        assert_eq!((got.before.unwrap().health, got.after.health), (80, 35));
        // the BDA flight's own report carries the same picture
        let own = bda_for(&bda, &all).unwrap();
        assert_eq!((own.before.unwrap().logi, own.after.logi), (90, 60));
        // another package's BDA doesn't count
        let mut other = bda.clone();
        other.id = Uuid::new_v4();
        other.sortie.link = Some(link("strike-Elsewhere"));
        assert_eq!(bda_for(&strike, &[strike.clone(), other]), None);
        // the engine's objective JSON
        let v =
            serde_json::json!({"owner": "Red", "health": 40, "logi": 70, "supply": 20});
        assert_eq!(TargetState::from_engine(&v, t(1)).unwrap().health, 40);
        assert_eq!(TargetState::from_engine(&serde_json::json!({}), t(1)), None);
    }

    #[test]
    fn recon_photos_of_the_target_back_the_bda() {
        let mut s = sortie();
        s.link = Some(link("cas-Al Safira"));
        let st = stored("Blue", s);
        let cap = |side: &str, at, lat: f64, lon: f64| {
            (Uuid::new_v4(), side.to_string(), "Kodak".to_string(), at, lat, lon)
        };
        let caps = vec![
            cap("Blue", t(2), 36.01, 37.0), // ~1.1 km, after the strike: yes
            cap("Blue", t(2), 36.2, 37.0),  // 22 km off: no
            cap("Red", t(2), 36.0, 37.0),   // theirs: no
            cap("Blue", t(1), 36.0, 37.0),  // before the strike got there: no
            cap("Blue", t(2), 0.0, 0.0),    // not placed: no
            cap("Blue", t(2), 36.0, 37.001), // ~90 m: yes, and first
        ];
        let got = bda_photos(&st, Some(t(1) + Duration::minutes(30)), &caps);
        assert_eq!(got.len(), 2);
        assert!(got[0].range_m < got[1].range_m);
        assert_eq!(got[1].range_m / 100, 11);
        assert_eq!(got[0].by, "Kodak");
        // nobody got there: from the window's start
        assert_eq!(bda_photos(&st, None, &caps).len(), 3);
        // long after the window: not this flight's BDA any more
        let late =
            vec![cap("Blue", t(3) + Duration::hours(PHOTO_AFTER_H + 1), 36.0, 37.0)];
        assert!(bda_photos(&st, None, &late).is_empty());
    }

    #[test]
    fn check_in_track_and_report() {
        let mut s = sortie();
        s.link = Some(link("cas-Al Safira"));
        let mut st = stored("Blue", s);
        // only a pilot in the flight checks in, and not after the window
        assert!(check_in(&mut st, C, t(0)).is_err());
        check_in(&mut st, A, t(0)).unwrap();
        check_in(&mut st, A, t(1)).unwrap();
        assert_eq!(st.log[A].checked_in, Some(t(0)));
        assert!(check_in(&mut st, B, t(5)).is_err());
        // airborne, then over the target; first times stick
        let mut fixes = HashMap::new();
        fixes.insert(A.to_string(), Fix { in_air: true, pos: Some((50_000., 0.)) });
        fixes.insert(B.to_string(), Fix { in_air: false, pos: Some((0., 0.)) });
        assert!(track(&mut st, &fixes, Some((0., 0.)), t(1)));
        assert_eq!(st.log[A].airborne, Some(t(1)));
        assert_eq!(st.log[A].on_target, None);
        assert!(!st.log.contains_key(B));
        assert!(!track(&mut st, &fixes, Some((0., 0.)), t(1)));
        let later = t(1) + Duration::minutes(30);
        fixes.insert(A.to_string(), Fix { in_air: true, pos: Some((10_000., 0.)) });
        assert!(track(&mut st, &fixes, Some((0., 0.)), later));
        assert_eq!(st.log[A].on_target, Some(later));
        // no target known: airborne only
        let mut other = stored("Blue", sortie());
        assert!(track(&mut other, &fixes, None, t(1)));
        assert_eq!(other.log[A].on_target, None);
        // the report waits for the window and its grace
        assert!(!report_due(&st, t(3)));
        let after = t(3) + Duration::minutes(GRACE_AFTER_MIN + 1);
        assert!(report_due(&st, after));
        let mut flown = HashMap::new();
        flown.insert(
            A.to_string(),
            vec![
                // a sortie the day before doesn't count
                Flown {
                    takeoff: t(-24),
                    outcome: "killed".into(),
                    aircraft: "F-16C_50".into(),
                    air_kills: 5,
                    ground_kills: 5,
                },
                Flown {
                    takeoff: t(1),
                    outcome: "landed".into(),
                    aircraft: "F-16C_50".into(),
                    air_kills: 1,
                    ground_kills: 3,
                },
            ],
        );
        let captures = vec![
            (t(2), "Al Safira".to_string(), "Blue".to_string()),
            (t(2), "Hatay".to_string(), "Red".to_string()),
            (t(-5), "Al Safira".to_string(), "Red".to_string()),
        ];
        let r = report(&st, &flown, &captures, after);
        assert_eq!(r.on_target, Some(later));
        assert_eq!(r.on_time, Some(true));
        assert_eq!(r.captured_by.as_deref(), Some("Blue"));
        assert_eq!((r.air_kills, r.ground_kills), (1, 3));
        let outcome =
            |u: &str| r.crew.iter().find(|c| c.ucid == u).unwrap().outcome.clone();
        assert_eq!(outcome(A), "landed");
        assert_eq!(outcome(B), "no_show");
        assert_eq!((r.verdict.as_str(), r.why.as_str()), ("success", "Al Safira taken"));
        st.report = Some(r);
        assert!(!report_due(&st, after));
        // an empty open flight never gets one
        let mut open = sortie();
        open.open = true;
        open.members = vec![];
        assert!(!report_due(&stored("Blue", open), after));
    }

    #[test]
    fn verdicts_by_mission_type() {
        let rep = |on: bool, captured: Option<&str>, air: u32, ground: u32| Report {
            at: t(5),
            on_target: on.then(|| t(2)),
            on_time: on.then_some(true),
            captured_by: captured.map(String::from),
            air_kills: air,
            ground_kills: ground,
            crew: vec![CrewResult {
                ucid: A.into(),
                name: "pilot1".into(),
                outcome: "landed".into(),
                aircraft: String::new(),
            }],
            bda: None,
            photos: vec![],
            verdict: String::new(),
            why: String::new(),
        };
        let flight = |role: &str, kind: &str| {
            let mut s = sortie();
            s.role = role.into();
            let mut l = link("x");
            l.kind = kind.into();
            s.link = Some(l);
            stored("Blue", s)
        };
        let v = |s: &Stored, r: &Report| verdict(s, r).0;
        let cas = flight("CAS", "cas");
        assert_eq!(v(&cas, &rep(false, None, 0, 0)), "failed");
        assert_eq!(v(&cas, &rep(true, None, 0, 3)), "success");
        assert_eq!(v(&cas, &rep(true, None, 0, 0)), "partial");
        assert_eq!(v(&cas, &rep(true, Some("Red"), 0, 0)), "failed");
        let def = flight("CAS", "defend");
        assert_eq!(v(&def, &rep(true, None, 0, 0)), "success");
        assert_eq!(v(&def, &rep(true, Some("Red"), 0, 5)), "failed");
        let cap = flight("CAP", "cas");
        assert_eq!(v(&cap, &rep(false, None, 2, 0)), "success");
        assert_eq!(v(&cap, &rep(false, None, 0, 0)), "partial");
        let recon = flight("RECON", "recon");
        assert_eq!(v(&recon, &rep(true, None, 0, 0)), "success");
        // the newer tasks judge by their family
        assert_eq!(v(&flight("SCAR", "cas"), &rep(true, None, 0, 2)), "success");
        assert_eq!(v(&flight("DEAD", "sead"), &rep(false, None, 0, 0)), "failed");
        assert_eq!(v(&flight("DCA", "cas"), &rep(false, None, 1, 0)), "success");
        assert_eq!(v(&flight("BDA", "recon"), &rep(false, None, 0, 0)), "failed");
        let mut none = rep(true, None, 0, 0);
        none.crew[0].outcome = "no_show".into();
        assert_eq!(verdict(&cas, &none), ("failed", "nobody flew it".to_string()));
    }
}
