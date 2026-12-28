//! The generated ATO: every two hours the Air Tasking Cell drafts the side's
//! packages from the engine's Tasking list -- the flight the task asks for and
//! the support it wants, each with open seats and a route of its own. A
//! flight lead claims one, takes over its flight and its route, changes what
//! they like and loads it with the cartridge. Flights nobody claims go when
//! their window closes or their task drops off the list.
//!
//! The drafting here is pure (`draft`), so it is tested without an engine;
//! `routes::ato::ato_cell` runs it against the live situation report.

use crate::{
    ato::{self, Sortie, Stored, TaskLink},
    flightplans::{self, Plan, Waypoint},
};
use bfprotocols::situation::{
    Airframes, MapObjective, SituationReport, Task, TaskKind, ThreatArea,
};
use chrono::{DateTime, Duration, DurationRound, Utc};
use uuid::Uuid;

/// One ATO covers this many hours, aligned to UTC (00Z, 02Z, ...).
pub(crate) const PERIOD_HOURS: i64 = 2;
/// The next period's ATO is out this long before it opens.
pub(crate) const LEAD_MIN: i64 = 45;
/// A period already running is still drafted when at least this much of it
/// is left (bfdb started, or there was nothing to task before).
pub(crate) const LATE_MIN: i64 = 60;
/// Packages per side per period: the top tasks, not the whole list.
pub(crate) const MAX_PACKAGES: usize = 3;
/// `Stored::by` (sorties and plans) for what the cell drafted. Never a
/// Discord id, which is all digits.
pub(crate) const BY: &str = "ato-cell";
pub(crate) const BY_NAME: &str = "Air Tasking Cell";

/// The push and egress points, this far from the target.
const IP_NM: f64 = 15.;
/// A SAM ring with no known size is taken to be this big.
const DEFAULT_RING_M: f64 = 15_000.;
/// A ring this near the target (beyond its own radius) brings a SEAD flight.
const SEAD_MARGIN_NM: f64 = 10.;
const M_PER_NM: f64 = 1852.;
const FT_PER_M: f64 = 3.28084;

pub(crate) fn period_start(t: DateTime<Utc>) -> DateTime<Utc> {
    t.duration_trunc(Duration::hours(PERIOD_HOURS)).unwrap_or(t)
}

/// The periods to have an ATO for at `now`: the running one while enough of
/// it is left, and the next one once it is near.
pub(crate) fn periods_due(now: DateTime<Utc>) -> Vec<DateTime<Utc>> {
    let cur = period_start(now);
    let next = cur + Duration::hours(PERIOD_HOURS);
    let mut out = vec![];
    if next - now >= Duration::minutes(LATE_MIN) {
        out.push(cur);
    }
    if next - now <= Duration::minutes(LEAD_MIN) {
        out.push(next);
    }
    out
}

/// "1521": day and hour the period opens.
pub(crate) fn serial(period: DateTime<Utc>) -> String {
    period.format("%d%H").to_string()
}

/// One flight of a package: its task (and a second one), the kind of CAP,
/// and how many minutes after the package's TOT it is over the target (a
/// BDA flight follows the strike).
#[derive(Debug, Clone, Copy, PartialEq)]
struct Flt {
    role: &'static str,
    role2: &'static str,
    modifier: &'static str,
    after_min: i64,
}

const fn flt(role: &'static str) -> Flt {
    Flt { role, role2: "", modifier: "", after_min: 0 }
}

/// Minutes after the strike's TOT a BDA flight is over the target: the
/// smoke has cleared and the strike flights are on their way home.
const BDA_AFTER_MIN: i64 = 30;

/// Task ids the cell makes itself (not on the engine's Tasking list).
const OCA_PREFIX: &str = "oca-";
const HAVCAP_PREFIX: &str = "havcap-";

/// What each task gets: the flight it asks for, then its support, the way
/// a Falcon BMS frag builds a package. None for what the cell leaves to
/// the pilots (intercepts are minutes, not hours; logistics and CSAR are
/// the helicopter crews' own).
fn package(task: &Task, sam_near: bool) -> Option<Vec<Flt>> {
    let cap = |m: &'static str| Flt { modifier: m, ..flt("CAP") };
    let bda = Flt { after_min: BDA_AFTER_MIN, ..flt("BDA") };
    let mut r = if task.id.starts_with(HAVCAP_PREFIX) {
        return Some(vec![cap("HAVCAP")]);
    } else if task.id.starts_with(OCA_PREFIX) {
        vec![flt("OCA"), flt("ESCORT"), bda]
    } else {
        match task.kind {
            TaskKind::Cas => vec![flt("CAS"), flt("ESCORT")],
            TaskKind::Strike => vec![flt("STRIKE"), cap("TARCAP"), bda],
            TaskKind::Sead => vec![Flt { role2: "DEAD", ..flt("SEAD") }, flt("ESCORT")],
            TaskKind::Capture => vec![flt("CAS"), cap("TARCAP")],
            TaskKind::Defend => vec![flt("CAS"), cap("BARCAP")],
            TaskKind::Recon => vec![flt("RECON"), flt("ESCORT")],
            TaskKind::Intercept | TaskKind::Logistics | TaskKind::Csar => return None,
        }
    };
    if sam_near && !r.iter().any(|f| f.role == "SEAD") {
        r.insert(1, flt("SEAD"));
    }
    Some(r)
}

/// The aircraft, callsign and altitude a task draws on.
fn base_role(role: &str) -> &str {
    match role {
        "OCA" => "STRIKE",
        "BDA" => "RECON",
        "DEAD" => "SEAD",
        r => r,
    }
}

/// Packages the cell adds to the engine's list on its own:
/// - an OCA strike on the nearest enemy airfield, when bombs close runways
///   on this campaign and it is still open;
/// - a HAVCAP over the side's AWACS or tanker.
pub(crate) fn extra_tasks(rep: &SituationReport) -> Vec<Task> {
    let mut out = vec![];
    let task =
        |id: String, kind, title: String, objective: Option<String>, lat, lon| Task {
            id,
            kind,
            urgency: bfprotocols::situation::Urgency::Routine,
            title,
            detail: String::new(),
            success: None,
            objective,
            lat,
            lon,
            bearing_deg: None,
            range_nm: None,
            roles: vec![],
        };
    if rep.runway_damage {
        let ours: Vec<&MapObjective> = rep
            .map
            .iter()
            .filter(|o| o.owner == rep.side && o.kind == "Airbase")
            .collect();
        let target = rep
            .map
            .iter()
            .filter(|o| {
                o.kind == "Airbase"
                    && o.owner != rep.side
                    && o.owner != dcso3::coalition::Side::Neutral
                    && o.runway_closed_until.is_none()
                    && !(o.lat == 0. && o.lon == 0.)
            })
            .map(|o| {
                let f = Frame::new(o.lat, o.lon);
                let d = ours
                    .iter()
                    .map(|h| dist((0., 0.), f.xy(h.lat, h.lon)))
                    .fold(f64::INFINITY, f64::min);
                (o, d)
            })
            .min_by(|a, b| a.1.total_cmp(&b.1));
        if let Some((o, _)) = target {
            out.push(task(
                format!("{OCA_PREFIX}{}", o.name),
                TaskKind::Strike,
                format!("OCA {}: crater the runway", o.name),
                Some(o.name.clone()),
                o.lat,
                o.lon,
            ));
        }
    }
    if let Some(st) = rep.support.iter().find(|s| {
        matches!(s.kind.as_str(), "AWACS" | "TANKER")
            && s.lat.is_some()
            && s.lon.is_some()
    }) {
        out.push(task(
            format!("{HAVCAP_PREFIX}{}", st.label),
            TaskKind::Defend,
            format!("HAVCAP over {}", st.label),
            None,
            st.lat.unwrap_or_default(),
            st.lon.unwrap_or_default(),
        ));
    }
    out
}

const CALLSIGNS: &[(&str, &[&str])] = &[
    ("CAS", &["Hawg", "Sandy", "Tusk", "Pig"]),
    ("STRIKE", &["Devil", "Bone", "Chevy", "Rage"]),
    ("SEAD", &["Weasel", "Jedi", "Venom", "Wild"]),
    ("RECON", &["Hunter", "Ghost", "Snoop"]),
    ("ESCORT", &["Colt", "Dodge", "Ford", "Uzi"]),
    ("CAP", &["Viper", "Eagle", "Pontiac", "Enfield"]),
];

/// Aircraft a role's plan starts on, per side, best first. The one most
/// flown this round wins; the flight lead changes it anyway.
fn aircraft_for(role: &str, side: &str) -> &'static [&'static str] {
    match (role, side) {
        ("CAS", "Red") => &["Su-25T", "Su-25", "Ka-50_3", "JF-17", "MiG-21Bis"],
        ("CAS", _) => &[
            "A-10C_2",
            "A-10C",
            "A-10A",
            "AV8BNA",
            "AH-64D_BLK_II",
            "F-4E-45MC",
            "F-5E-3",
        ],
        ("STRIKE" | "RECON", "Red") => {
            &["Su-25T", "JF-17", "MiG-29 Fulcrum", "MiG-21Bis"]
        }
        ("STRIKE" | "RECON", _) => {
            &["F-15ESE", "F-16C_50", "FA-18C_hornet", "F-4E-45MC", "AJS37", "Mirage-F1EE"]
        }
        ("SEAD", "Red") => &["Su-25T", "JF-17", "MiG-29 Fulcrum"],
        ("SEAD", _) => &["F-16C_50", "FA-18C_hornet", "F-4E-45MC"],
        (_, "Red") => &[
            "MiG-29 Fulcrum",
            "MiG-29S",
            "Su-27",
            "J-11A",
            "Su-33",
            "MiG-21Bis",
            "MiG-19P",
        ],
        _ => &[
            "F-16C_50",
            "FA-18C_hornet",
            "F-15C",
            "F-14BU",
            "F-14B",
            "M-2000C",
            "F-4E-45MC",
            "F-5E-3",
        ],
    }
}

/// The type a flight of `role` flies: one the side has airframes of, the
/// most flown this round first. None when every type for the role is one
/// the warehouses carry and all are out: the squadrons have nothing left.
fn pick_aircraft(
    role: &str,
    side: &str,
    usage: &[(String, u32, f32)],
    stock: &Airframes,
) -> Option<&'static str> {
    let all = aircraft_for(base_role(role), side);
    let have: Vec<&'static str> =
        all.iter().copied().filter(|a| stock.has(a) == Some(true)).collect();
    // a type the warehouses don't carry isn't modelled: fly it as before
    let unknown: Vec<&'static str> =
        all.iter().copied().filter(|a| stock.has(a).is_none()).collect();
    let list = if !have.is_empty() {
        have
    } else if unknown.len() == all.len() {
        unknown
    } else {
        return None;
    };
    Some(
        usage
            .iter()
            .find_map(|(t, n, _)| {
                (*n > 0).then(|| list.iter().find(|a| **a == t.as_str())).flatten()
            })
            .copied()
            .unwrap_or(list[0]),
    )
}

fn is_helicopter(t: &str) -> bool {
    ["AH-64", "Ka-50", "OH58", "CH-47", "UH-1", "Mi-8", "Mi-24", "SA342"]
        .iter()
        .any(|h| t.starts_with(h))
}

/// Cruise altitude for the role, feet MSL.
fn role_alt_ft(role: &str, aircraft: &str) -> f64 {
    if is_helicopter(aircraft) {
        return 500.;
    }
    match base_role(role) {
        "CAS" => 12_000.,
        "RECON" => 15_000.,
        "STRIKE" => 18_000.,
        "SEAD" => 22_000.,
        _ => 24_000.,
    }
}

fn speed_kts(aircraft: &str) -> f64 {
    if is_helicopter(aircraft) {
        100.
    } else if aircraft.starts_with("A-10") || aircraft.starts_with("Su-25") {
        300.
    } else {
        420.
    }
}

/// A flat frame in nautical miles around `origin`: good enough over the
/// hundred-odd miles of one sortie.
#[derive(Clone, Copy)]
struct Frame {
    lat0: f64,
    lon0: f64,
    k: f64,
}

impl Frame {
    fn new(lat: f64, lon: f64) -> Self {
        Frame { lat0: lat, lon0: lon, k: lat.to_radians().cos() }
    }
    fn xy(&self, lat: f64, lon: f64) -> (f64, f64) {
        ((lon - self.lon0) * 60. * self.k, (lat - self.lat0) * 60.)
    }
    fn ll(&self, (x, y): (f64, f64)) -> (f64, f64) {
        (self.lat0 + y / 60., self.lon0 + x / (60. * self.k))
    }
}

fn dist((ax, ay): (f64, f64), (bx, by): (f64, f64)) -> f64 {
    ((ax - bx).powi(2) + (ay - by).powi(2)).sqrt()
}

/// Distance from `p` to the segment a-b.
fn seg_dist(p: (f64, f64), a: (f64, f64), b: (f64, f64)) -> f64 {
    let (dx, dy) = (b.0 - a.0, b.1 - a.1);
    let len2 = dx * dx + dy * dy;
    let t = if len2 == 0. {
        0.
    } else {
        (((p.0 - a.0) * dx + (p.1 - a.1) * dy) / len2).clamp(0., 1.)
    };
    dist(p, (a.0 + t * dx, a.1 + t * dy))
}

/// A known ring, in the frame: centre and radius, nm.
fn rings(f: &Frame, threats: &[ThreatArea]) -> Vec<((f64, f64), f64)> {
    threats
        .iter()
        .filter(|t| t.lat.is_finite() && t.lon.is_finite())
        .map(|t| {
            let r =
                t.radius_m.filter(|r| r.is_finite() && *r > 0.).unwrap_or(DEFAULT_RING_M);
            (f.xy(t.lat, t.lon), r / M_PER_NM)
        })
        .collect()
}

/// How many rings the legs fly through.
fn crossings(legs: &[((f64, f64), (f64, f64))], rings: &[((f64, f64), f64)]) -> usize {
    rings
        .iter()
        .filter(|(c, r)| legs.iter().any(|(a, b)| seg_dist(*c, *a, *b) < *r))
        .count()
}

/// The radios a drafted flight's cartridge carries: the side's comms card
/// (UHF on COMM1, VHF and FM on COMM2, at the card's own preset where it has
/// one) and the package frequency on the first free UHF preset.
pub(crate) fn plan_comms(
    card: &[bfprotocols::situation::CommsChannel],
    package: Option<(char, f64)>,
) -> (Vec<flightplans::Channel>, Vec<flightplans::Channel>) {
    const MAX: u8 = 20;
    let uhf = |f: f64| (225. ..400.).contains(&f);
    let mut radios: [Vec<flightplans::Channel>; 2] = [vec![], vec![]];
    let mut wanted: Vec<(Option<u8>, String, f64, String)> = card
        .iter()
        .filter(|c| (30.0..=400.0).contains(&c.freq_mhz))
        .map(|c| (c.preset, c.label.clone(), c.freq_mhz, c.modulation.clone()))
        .collect();
    if let Some((pkg, f)) = package {
        wanted.push((None, format!("PKG {pkg}"), f, "AM".into()));
    }
    // card presets first, then the rest on whatever is free
    wanted.sort_by_key(|w| w.0.is_none());
    for (preset, label, freq_mhz, modulation) in wanted {
        let r = &mut radios[usize::from(!uhf(freq_mhz))];
        if r.iter().any(|c| (c.freq_mhz - freq_mhz).abs() < 0.0005) {
            continue;
        }
        let taken = |n: u8| r.iter().any(|c| c.preset == n);
        let Some(n) = preset
            .filter(|n| (1..=MAX).contains(n) && !taken(*n))
            .or_else(|| (1..=MAX).find(|n| !taken(*n)))
        else {
            continue;
        };
        r.push(flightplans::Channel {
            preset: n,
            freq_mhz,
            label: label.chars().take(16).collect(),
            modulation: if modulation == "FM" { "FM".into() } else { "AM".into() },
        });
    }
    for r in &mut radios {
        r.sort_by_key(|c| c.preset);
    }
    let [c1, c2] = radios;
    (c1, c2)
}

/// Bearing (degrees true) from a to b in the frame.
fn bearing(a: (f64, f64), b: (f64, f64)) -> f64 {
    (b.0 - a.0).atan2(b.1 - a.1).to_degrees().rem_euclid(360.)
}

fn along(p: (f64, f64), brg: f64, nm: f64) -> (f64, f64) {
    let r = brg.to_radians();
    (p.0 + nm * r.sin(), p.1 + nm * r.cos())
}

/// The route out and back: home, push, target, egress, home. Push and egress
/// sit `IP_NM` off the target on the home side, turned as far as it takes
/// (up to 60 degrees) to keep the legs out of the side's known SAM rings;
/// rings around the target itself can't be avoided and don't count.
fn route(
    home: &MapObjective,
    task: &Task,
    threats: &[ThreatArea],
    alt_ft: f64,
) -> Vec<Waypoint> {
    let f = Frame::new(task.lat, task.lon);
    let tgt = (0., 0.);
    let base = f.xy(home.lat, home.lon);
    let all = rings(&f, threats);
    let around: Vec<_> = all.into_iter().filter(|(c, r)| dist(*c, tgt) > *r).collect();
    let to_home = bearing(tgt, base);
    let ip_nm = IP_NM.min(dist(tgt, base) * 0.7).max(3.);
    let offsets = [0., 15., -15., 30., -30., 45., -45., 60., -60.];
    let best = |legs: &dyn Fn(f64) -> Vec<((f64, f64), (f64, f64))>,
                skip: Option<f64>| {
        offsets
            .iter()
            .copied()
            .filter(|o| skip.is_none_or(|s| (o - s).abs() >= 30.))
            .min_by_key(|o| (crossings(&legs(*o), &around), (o.abs() - 30.).abs() as i64))
            .unwrap_or(0.)
    };
    let ip_at = |o: f64| along(tgt, to_home + o, ip_nm);
    let ip_off = best(&|o| vec![(base, ip_at(o)), (ip_at(o), tgt)], None);
    let eg_off = best(&|o| vec![(tgt, ip_at(o)), (ip_at(o), base)], Some(ip_off));
    let wp = |name: &str, (lat, lon): (f64, f64), alt: f64, target: bool, note: &str| {
        Waypoint {
            name: name.chars().take(24).collect(),
            lat,
            lon,
            alt_ft: alt,
            elev_ft: 0.,
            target,
            note: note.into(),
            oa: vec![],
            vip: None,
            vrp: None,
        }
    };
    let home_name: String = home.name.chars().take(24).collect();
    vec![
        wp(&home_name, (home.lat, home.lon), 0., false, "Departure"),
        wp(
            "PUSH",
            f.ll(ip_at(ip_off)),
            alt_ft,
            false,
            "Push point: the package joins up here",
        ),
        wp("TGT", (task.lat, task.lon), alt_ft, true, &task.title),
        wp("EGRESS", f.ll(ip_at(eg_off)), alt_ft, false, ""),
        wp(&home_name, (home.lat, home.lon), 0., false, "Recovery"),
    ]
}

/// The airfield a package flies from: the side's nearest airbase, else its
/// nearest base of any kind that makes sorties.
fn home_for<'a>(rep: &'a SituationReport, task: &Task) -> Option<&'a MapObjective> {
    let f = Frame::new(task.lat, task.lon);
    let near = |kinds: &[&str]| {
        rep.map
            .iter()
            .filter(|o| {
                o.owner == rep.side && o.primary && kinds.contains(&o.kind.as_str())
            })
            .min_by(|a, b| {
                let d = |o: &MapObjective| dist((0., 0.), f.xy(o.lat, o.lon));
                d(a).total_cmp(&d(b))
            })
    };
    near(&["Airbase"])
        .or_else(|| near(&["Airbase", "Naval Base", "Carrier Group", "FARP"]))
}

fn kind_name(k: TaskKind) -> String {
    serde_json::to_value(k)
        .ok()
        .and_then(|v| v.as_str().map(str::to_string))
        .unwrap_or_default()
}

/// A flight the cell drafted, with the route it was given.
#[derive(Debug, Clone)]
pub(crate) struct Drafted {
    pub(crate) sortie: Stored,
    pub(crate) plan: flightplans::Stored,
}

/// Draft `side`'s ATO for the period opening at `period`: the first
/// [`MAX_PACKAGES`] tasks on the list that the cell tasks and that the
/// side's pilots haven't already put a flight on. `existing` is every
/// sortie on the instance (callsigns must not clash); `usage` the round's
/// aircraft by sorties flown.
pub(crate) fn draft(
    rep: &SituationReport,
    side: &str,
    period: DateTime<Utc>,
    now: DateTime<Utc>,
    existing: &[Stored],
    usage: &[(String, u32, f32)],
) -> Vec<Drafted> {
    let end = period + Duration::hours(PERIOD_HOURS);
    // The first time over target: 40 minutes in, or 30 from now in a period
    // already running; the next packages follow 20 minutes apart.
    let first = (period + Duration::minutes(40)).max(
        (now + Duration::minutes(30))
            .duration_round_up(Duration::minutes(15))
            .unwrap_or(now),
    );
    let mut taken: Vec<Stored> = existing.to_vec();
    let mut out = vec![];
    let mut letter = 0u8;
    let extra = extra_tasks(rep);
    let mut havcap_done = false;
    for task in rep.tasking.iter().chain(extra.iter()) {
        // the HAVCAP rides on top of the packages; the rest share the limit
        let havcap = task.id.starts_with(HAVCAP_PREFIX);
        if havcap && havcap_done {
            continue;
        }
        if !havcap && letter as usize >= MAX_PACKAGES {
            continue;
        }
        let tot = first + Duration::minutes(20 * letter as i64);
        if tot + Duration::minutes(30) > end {
            break;
        }
        // the side already has it in hand
        if existing.iter().any(|s| {
            s.side == side
                && s.sortie.link.as_ref().is_some_and(|l| l.task_id == task.id)
                && s.sortie.end > period
                && s.sortie.start < end
        }) {
            continue;
        }
        let f = Frame::new(task.lat, task.lon);
        let sam_near = rings(&f, &rep.threats)
            .iter()
            .any(|(c, r)| dist(*c, (0., 0.)) <= r + SEAD_MARGIN_NM);
        let Some(flights) = package(task, sam_near) else { continue };
        let Some(home) = home_for(rep, task) else { continue };
        let pkg = (b'A' + letter) as char;
        letter += 1;
        let freq = rep.flight_channels.get(letter as usize - 1).map(|(_, f)| *f);
        havcap_done |= havcap;
        let link = TaskLink {
            task_id: task.id.clone(),
            kind: if task.id.starts_with(OCA_PREFIX) {
                "oca".into()
            } else if havcap {
                "havcap".into()
            } else {
                kind_name(task.kind)
            },
            objective: task.objective.clone().unwrap_or_default(),
            title: task.title.clone(),
            lat: task.lat,
            lon: task.lon,
        };
        let where_: String = task.objective.clone().unwrap_or_else(|| task.title.clone());
        for fl in flights {
            let role = fl.role;
            let tot = tot + Duration::minutes(fl.after_min);
            // what the ATO prints: "BARCAP", "SEAD+DEAD"
            let shown = match (fl.modifier, fl.role2) {
                ("", "") => role.to_string(),
                ("", r2) => format!("{role}+{r2}"),
                (m, _) => m.to_string(),
            };
            let Some((callsign, number)) = free_callsign(role, side, tot, &taken) else {
                continue;
            };
            let Some(aircraft) = pick_aircraft(role, side, usage, &rep.airframes) else {
                continue;
            };
            let alt = role_alt_ft(role, aircraft);
            let created = now;
            let mut notes = format!(
                "Package {pkg}, TOT {}Z. Drafted by the Air Tasking Cell: claim it and the flight and its route are yours to change.",
                tot.format("%H%M")
            );
            if let Some(f) = freq {
                notes.push_str(&format!(" Package frequency {f:.3}."));
            }
            let (comm1, comm2) = plan_comms(&rep.comms, freq.map(|f| (pkg, f)));
            let include_comms = !(comm1.is_empty() && comm2.is_empty());
            let plan = flightplans::Stored {
                id: Uuid::new_v4(),
                side: side.into(),
                by: BY.into(),
                by_name: BY_NAME.into(),
                created,
                updated: created,
                plan: Plan {
                    name: format!(
                        "ATO {} {pkg}: {callsign} {number} {shown}",
                        serial(period)
                    )
                    .chars()
                    .take(60)
                    .collect(),
                    aircraft: aircraft.into(),
                    callsign: format!("{callsign} {number}"),
                    speed_kts: speed_kts(aircraft),
                    start_time: None,
                    waypoints: route(home, task, &rep.threats, alt),
                    comm1,
                    comm2,
                    include_comms,
                    notes: format!(
                        "{shown} for {}. TOT {}Z.",
                        task.title,
                        tot.format("%H%M")
                    ),
                    systems: Default::default(),
                },
            };
            let sortie = Stored {
                id: Uuid::new_v4(),
                side: side.into(),
                by: BY.into(),
                by_name: BY_NAME.into(),
                created,
                updated: created,
                sortie: Sortie {
                    callsign: callsign.into(),
                    number,
                    task: format!("{shown} {where_}").chars().take(40).collect(),
                    start: tot - Duration::minutes(45),
                    end: tot + Duration::minutes(45),
                    plan_id: Some(plan.id),
                    notes,
                    members: vec![],
                    role: role.into(),
                    role2: fl.role2.into(),
                    modifier: fl.modifier.into(),
                    link: Some(link.clone()),
                    open: true,
                    aircraft: aircraft.into(),
                    default_plan_id: Some(plan.id),
                },
                dtc: None,
                drafted_by: None,
                coop_paid: vec![],
                log: Default::default(),
                report: None,
                seen: None,
                handed_to_ai: None,
                cycle: Some(period),
            };
            taken.push(sortie.clone());
            out.push(Drafted { sortie, plan });
        }
    }
    out
}

/// A callsign for `role` free on `side` around `tot`.
fn free_callsign(
    role: &str,
    side: &str,
    tot: DateTime<Utc>,
    taken: &[Stored],
) -> Option<(&'static str, u8)> {
    let pool = CALLSIGNS
        .iter()
        .find(|(r, _)| *r == base_role(role))
        .map(|(_, p)| *p)
        .unwrap_or(&["Uzi"]);
    let window = (tot - Duration::minutes(45), tot + Duration::minutes(45));
    for n in 1..=9u8 {
        for c in pool {
            let probe = Sortie {
                callsign: (*c).into(),
                number: n,
                task: String::new(),
                start: window.0,
                end: window.1,
                plan_id: None,
                notes: String::new(),
                members: vec![],
                role: String::new(),
                role2: String::new(),
                modifier: String::new(),
                link: None,
                open: true,
                aircraft: String::new(),
                default_plan_id: None,
            };
            let s = Stored {
                id: Uuid::nil(),
                side: side.into(),
                by: String::new(),
                by_name: String::new(),
                created: tot,
                updated: tot,
                sortie: probe,
                dtc: None,
                drafted_by: None,
                coop_paid: vec![],
                log: Default::default(),
                report: None,
                seen: None,
                handed_to_ai: None,
                cycle: None,
            };
            if ato::conflict(&s, taken).is_none() {
                return Some((c, n));
            }
        }
    }
    None
}

/// The HQ request (`bfprotocols::hq::RequestKind`, snake case) that flies
/// a flight of `role`, and whether it goes on a friendly objective.
pub(crate) fn ai_request(role: &str) -> Option<(&'static str, bool)> {
    Some(match base_role(role) {
        "CAS" | "STRIKE" | "AI" | "XINT" | "XCAS" | "SCAR" | "FACA" | "TASMO"
        | "ASUW" => ("cas", false),
        "SEAD" => ("sead", false),
        "RECON" | "ISR" | "ISTAR" => ("recon", false),
        "CAP" | "DCA" | "INTERCEPT" | "AP" => ("cap", true),
        "TANKER" => ("tanker", true),
        "AWACS" => ("awacs", true),
        _ => return None,
    })
}

/// One HQ request for a package's unclaimed flights.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct HandoffReq {
    /// The flights it answers for: all get the reply.
    pub(crate) flights: Vec<Uuid>,
    /// "Hunter 1"
    pub(crate) flight: String,
    pub(crate) request: &'static str,
    pub(crate) objective: String,
}

/// The Cell's flights whose window has opened with nobody in them: one
/// request per package and kind, for the HQ's AI to fly. A request has
/// to fit its objective (CAS on the enemy's, CAP over ours), so a TARCAP
/// over an enemy target or an escort is left to the HQ's own escorts.
pub(crate) fn handoffs(
    all: &[Stored],
    side: &str,
    rep: &SituationReport,
    now: DateTime<Utc>,
) -> Vec<HandoffReq> {
    let mut out: Vec<HandoffReq> = vec![];
    for s in all.iter().filter(|s| {
        s.side == side
            && s.cycle.is_some()
            && s.by == BY
            && s.sortie.members.is_empty()
            && s.handed_to_ai.is_none()
            && s.sortie.start <= now
            && now < s.sortie.end
    }) {
        let Some(l) = s.sortie.link.as_ref() else { continue };
        let Some((request, friendly)) = ai_request(&s.sortie.role) else { continue };
        let Some(o) = rep.map.iter().find(|o| o.name == l.objective) else { continue };
        if (o.owner == rep.side) != friendly {
            continue;
        }
        if let Some(h) =
            out.iter_mut().find(|h| h.request == request && h.objective == l.objective)
        {
            h.flights.push(s.id);
            continue;
        }
        out.push(HandoffReq {
            flights: vec![s.id],
            flight: s.sortie.flight(),
            request,
            objective: l.objective.clone(),
        });
    }
    out
}

/// The cell's flights nobody claimed that should go now: their window is
/// over, or their task is off the side's list. Ids of the sortie and its
/// plan.
pub(crate) fn lapsed(
    all: &[Stored],
    side: &str,
    rep: &SituationReport,
    now: DateTime<Utc>,
) -> Vec<(Uuid, Option<Uuid>)> {
    let extra = extra_tasks(rep);
    let tasks: Vec<&Task> = rep.tasking.iter().chain(extra.iter()).collect();
    all.iter()
        .filter(|s| {
            s.side == side
                && s.cycle.is_some()
                && s.by == BY
                && s.sortie.members.is_empty()
        })
        .filter(|s| {
            s.sortie.end <= now
                || s.sortie
                    .link
                    .as_ref()
                    .is_some_and(|l| !tasks.iter().any(|t| t.id == l.task_id))
        })
        .map(|s| (s.id, s.sortie.plan_id))
        .collect()
}

// ── Ground elevation ───────────────────────────────────────────────────────
//
// The same open Terrarium tiles the Planner uses in the browser: a target
// steerpoint left at 0 ft puts the jet's cues under the hills.

const TILE_Z: u32 = 11;

fn tile_at(lat: f64, lon: f64) -> (u32, u32, f64, f64) {
    let n = 2f64.powi(TILE_Z as i32);
    let tx = (lon + 180.) / 360. * n;
    let r = lat.to_radians();
    let ty = (1. - (r.tan() + 1. / r.cos()).ln() / std::f64::consts::PI) / 2. * n;
    let x = tx.floor().clamp(0., n - 1.);
    let y = ty.floor().clamp(0., n - 1.);
    (x as u32, y as u32, tx - x, ty - y)
}

/// Heights, metres, of a decoded Terrarium tile.
fn decode_tile(png_bytes: &[u8]) -> anyhow::Result<(usize, Vec<f64>)> {
    let dec = png::Decoder::new(std::io::Cursor::new(png_bytes));
    let mut reader = dec.read_info()?;
    let size =
        reader.output_buffer_size().ok_or_else(|| anyhow::anyhow!("tile too large"))?;
    let mut buf = vec![0; size];
    let info = reader.next_frame(&mut buf)?;
    let ch = match info.color_type {
        png::ColorType::Rgb => 3,
        png::ColorType::Rgba => 4,
        c => anyhow::bail!("unexpected tile colour type {c:?}"),
    };
    if info.bit_depth != png::BitDepth::Eight || info.width != info.height {
        anyhow::bail!("unexpected tile format")
    }
    let n = info.width as usize;
    let h = buf[..n * n * ch]
        .chunks_exact(ch)
        .map(|p| (p[0] as f64 * 256. + p[1] as f64 + p[2] as f64 / 256. - 32768.).max(0.))
        .collect();
    Ok((n, h))
}

fn sample(h: &[f64], n: usize, fx: f64, fy: f64) -> f64 {
    let px = fx * n as f64 - 0.5;
    let py = fy * n as f64 - 0.5;
    let x0 = (px.floor().max(0.) as usize).min(n - 2);
    let y0 = (py.floor().max(0.) as usize).min(n - 2);
    let ax = (px - x0 as f64).clamp(0., 1.);
    let ay = (py - y0 as f64).clamp(0., 1.);
    let (a, b, c, d) = (
        h[y0 * n + x0],
        h[y0 * n + x0 + 1],
        h[(y0 + 1) * n + x0],
        h[(y0 + 1) * n + x0 + 1],
    );
    (a * (1. - ax) + b * ax) * (1. - ay) + (c * (1. - ax) + d * ax) * ay
}

/// Fill in each waypoint's ground elevation, and lift the departure and
/// recovery points to it. A tile that can't be had leaves its points at 0.
pub(crate) async fn fill_ground(plans: &mut [&mut Plan]) {
    use std::collections::HashMap;
    let client = crate::botlink::http_client();
    let mut tiles: HashMap<(u32, u32), Option<(usize, Vec<f64>)>> = HashMap::new();
    for p in plans.iter_mut() {
        for w in p.waypoints.iter_mut() {
            let (x, y, fx, fy) = tile_at(w.lat, w.lon);
            if let std::collections::hash_map::Entry::Vacant(slot) = tiles.entry((x, y)) {
                let url = format!(
                    "https://s3.amazonaws.com/elevation-tiles-prod/terrarium/{TILE_Z}/{x}/{y}.png"
                );
                let got = async {
                    let r = client
                        .get(&url)
                        .timeout(std::time::Duration::from_secs(10))
                        .send()
                        .await?
                        .error_for_status()?;
                    let bytes = r.bytes().await?;
                    decode_tile(&bytes)
                }
                .await;
                if let Err(e) = &got {
                    log::warn!("ato cell: elevation tile {TILE_Z}/{x}/{y}: {e:#}");
                }
                slot.insert(got.ok());
            }
            if let Some(Some((n, h))) = tiles.get(&(x, y)) {
                let ft = (sample(h, *n, fx, fy) * FT_PER_M).round();
                w.elev_ft = ft;
                if w.alt_ft < ft {
                    w.alt_ft = ft;
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use bfprotocols::situation::Urgency;
    use dcso3::coalition::Side;

    fn t(h: i64, m: i64) -> DateTime<Utc> {
        DateTime::parse_from_rfc3339("2026-12-15T00:00:00Z").unwrap().with_timezone(&Utc)
            + Duration::hours(h)
            + Duration::minutes(m)
    }

    fn task(id: &str, kind: TaskKind, lat: f64, lon: f64) -> Task {
        serde_json::from_value(serde_json::json!({
            "id": id, "kind": kind, "urgency": Urgency::High, "title": id.to_uppercase(),
            "detail": "", "objective": id.split('-').nth(1), "lat": lat, "lon": lon, "roles": [],
        }))
        .unwrap()
    }

    fn base(name: &str, owner: Side, lat: f64, lon: f64) -> MapObjective {
        serde_json::from_value(serde_json::json!({
            "name": name, "kind": "Airbase", "owner": owner, "lat": lat, "lon": lon,
            "health": 100, "logi": 100, "threatened": false, "captureable": false,
            "priority": false, "primary": true,
        }))
        .unwrap()
    }

    fn report(tasking: Vec<Task>, threats: Vec<ThreatArea>) -> SituationReport {
        let mut r: SituationReport = serde_json::from_value(serde_json::json!({
            "side": Side::Blue, "generated": t(0, 0), "headline": "",
            "posture": {
                "friendly_objectives": 1, "enemy_objectives": 1, "neutral_objectives": 0,
                "friendly_primary": 1, "enemy_primary": 1, "territory_pct": 50.0,
                "gained_recent": 0, "lost_recent": 0, "treasury": 0,
                "players_friendly": 0, "players_enemy": 0,
            },
            "tasking": [], "hotspots": [], "threats": [],
            "air": { "hostile_tracks": 0, "friendly_airborne": 0, "stale_tracks": 0, "radar_blind": false },
            "logistics": { "hubs": [], "gaps": [], "convoys_active": 0, "stage": "" },
            "support": [],
            "flight_channels": [["FLIGHT 1", 305.0], ["FLIGHT 2", 306.0]],
        }))
        .unwrap();
        r.tasking = tasking;
        r.threats = threats;
        r.map = vec![
            base("Kutaisi", Side::Blue, 42.18, 42.48),
            base("Senaki", Side::Blue, 42.24, 42.05),
            base("Sukhumi", Side::Red, 42.86, 41.13),
        ];
        r
    }

    fn sam(lat: f64, lon: f64, r: f64) -> ThreatArea {
        serde_json::from_value(serde_json::json!({
            "label": "SA-6", "lat": lat, "lon": lon, "radius_m": r, "uncertainty_m": 500.0,
            "confidence": 0.8, "source": "recon", "age_s": 60, "count": 1,
        }))
        .unwrap()
    }

    #[test]
    fn drafted_flights_carry_the_comms_card_and_package_frequency() {
        let card: Vec<bfprotocols::situation::CommsChannel> = serde_json::from_value(serde_json::json!([
            {"preset": 1, "label": "Guard", "freq_mhz": 243.0, "modulation": "AM", "live": false},
            {"preset": 2, "label": "Magic", "freq_mhz": 251.0, "modulation": "AM", "live": true},
            {"label": "Tanker", "freq_mhz": 251.0, "modulation": "AM", "live": false},
            {"preset": 3, "label": "Ground", "freq_mhz": 133.0, "modulation": "AM", "live": false},
            {"label": "JTAC", "freq_mhz": 40.5, "modulation": "FM", "live": false}
        ]))
        .unwrap();
        let (c1, c2) = plan_comms(&card, Some(('A', 305.0)));
        let p = |v: &[flightplans::Channel]| {
            v.iter().map(|c| (c.preset, c.freq_mhz)).collect::<Vec<_>>()
        };
        assert_eq!(p(&c1), vec![(1, 243.0), (2, 251.0), (3, 305.0)]);
        assert_eq!(c1[2].label, "PKG A");
        assert_eq!(p(&c2), vec![(1, 40.5), (3, 133.0)]);
        assert_eq!(c2[0].modulation, "FM");
        assert!(plan_comms(&[], None).0.is_empty());
    }

    #[test]
    fn periods() {
        assert_eq!(period_start(t(3, 10)), t(2, 0));
        // early in a period: that one; late: the next one
        assert_eq!(periods_due(t(2, 30)), vec![t(2, 0)]);
        assert_eq!(periods_due(t(3, 20)), vec![t(4, 0)]);
        assert_eq!(periods_due(t(3, 0)), vec![t(2, 0)]);
        assert_eq!(serial(t(14, 0)), "1514");
    }

    #[test]
    fn drafts_packages_from_the_tasking() {
        let rep = report(
            vec![
                task("cas-Gudauta", TaskKind::Cas, 43.1, 40.58),
                task("intercept-x", TaskKind::Intercept, 42.9, 41.0),
                task("strike-Ochamchira", TaskKind::Strike, 42.71, 41.47),
                task("capture-Zugdidi", TaskKind::Capture, 42.5, 41.87),
                task("recon-Hatay", TaskKind::Recon, 42.6, 41.6),
            ],
            vec![sam(43.05, 40.7, 20_000.)],
        );
        let got = draft(&rep, "Blue", t(4, 0), t(3, 20), &[], &[("A-10A".into(), 9, 3.)]);
        let line: Vec<_> = got
            .iter()
            .map(|d| {
                (
                    d.sortie.sortie.role.as_str(),
                    d.sortie.sortie.link.as_ref().unwrap().task_id.as_str(),
                )
            })
            .collect();
        // a SAM ring by Gudauta brings SEAD; the intercept is left alone; three packages
        assert_eq!(
            line,
            vec![
                ("CAS", "cas-Gudauta"),
                ("SEAD", "cas-Gudauta"),
                ("ESCORT", "cas-Gudauta"),
                ("STRIKE", "strike-Ochamchira"),
                ("CAP", "strike-Ochamchira"),
                ("BDA", "strike-Ochamchira"),
                ("CAS", "capture-Zugdidi"),
                ("CAP", "capture-Zugdidi"),
            ]
        );
        // the strike's CAP sits over the target; the BDA flight follows it in
        assert_eq!(got[4].sortie.sortie.modifier, "TARCAP");
        assert!(got[4].sortie.sortie.task.starts_with("TARCAP "));
        assert_eq!(got[5].sortie.sortie.start, t(5, 30) - Duration::minutes(45));
        assert_eq!(got[5].sortie.sortie.callsign, "Hunter");
        let first = &got[0];
        let s = &first.sortie;
        assert_eq!((s.by.as_str(), s.cycle), (BY, Some(t(4, 0))));
        assert!(s.sortie.open && s.sortie.members.is_empty());
        assert_eq!(s.sortie.plan_id, Some(first.plan.id));
        // the route is the flight's default too, and the flight flies its type
        assert_eq!(s.sortie.default_plan_id, Some(first.plan.id));
        assert_eq!(s.sortie.aircraft, first.plan.plan.aircraft);
        assert_eq!(s.sortie.start, t(4, 40) - Duration::minutes(45));
        assert_eq!((s.sortie.callsign.as_str(), s.sortie.number), ("Hawg", 1));
        assert!(
            s.sortie.notes.contains("Package A, TOT 0440Z")
                && s.sortie.notes.contains("305.000")
        );
        // the most flown type that suits the role
        assert_eq!(first.plan.plan.aircraft, "A-10A");
        assert_eq!(got[1].plan.plan.aircraft, "F-16C_50");
        // packages follow 20 minutes apart; two CAPs don't share a callsign
        assert_eq!(got[3].sortie.sortie.start, t(5, 0) - Duration::minutes(45));
        assert_ne!(
            (got[4].sortie.sortie.callsign.clone(), got[4].sortie.sortie.number),
            (got[7].sortie.sortie.callsign.clone(), got[7].sortie.sortie.number)
        );
        // every drafted flight and plan passes the checks a pilot's would
        for d in &got {
            ato::validate(d.sortie.sortie.clone(), t(3, 20)).unwrap();
            flightplans::validate(d.plan.plan.clone()).unwrap();
        }
    }

    #[test]
    fn leaves_tasks_the_side_has_in_hand() {
        let rep = report(vec![task("cas-Gudauta", TaskKind::Cas, 43.1, 40.58)], vec![]);
        let mine = draft(&rep, "Blue", t(4, 0), t(3, 20), &[], &[]);
        assert_eq!(mine.len(), 2);
        let existing: Vec<_> = mine.into_iter().map(|d| d.sortie).collect();
        assert!(draft(&rep, "Blue", t(4, 0), t(3, 20), &existing, &[]).is_empty());
        // red's flights on a task of the same name are red's business
        let red: Vec<_> = existing
            .into_iter()
            .map(|mut s| {
                s.side = "Red".into();
                s
            })
            .collect();
        assert_eq!(draft(&rep, "Blue", t(4, 0), t(3, 20), &red, &[]).len(), 2);
    }

    #[test]
    fn a_late_period_starts_half_an_hour_out() {
        let rep = report(vec![task("cas-Gudauta", TaskKind::Cas, 43.1, 40.58)], vec![]);
        let got = draft(&rep, "Blue", t(2, 0), t(2, 50), &[], &[]);
        // 02:50 + 30 min, rounded up to the quarter: TOT 03:30
        assert_eq!(got[0].sortie.sortie.start, t(3, 30) - Duration::minutes(45));
        // too late in the period for anything
        assert!(draft(&rep, "Blue", t(2, 0), t(3, 40), &[], &[]).is_empty());
    }

    #[test]
    fn routes_keep_out_of_known_rings() {
        let tk = task("strike-Ochamchira", TaskKind::Strike, 42.71, 41.47);
        let home = base("Kutaisi", Side::Blue, 42.18, 42.48);
        let f = Frame::new(tk.lat, tk.lon);
        let straight = route(&home, &tk, &[], 18_000.);
        // nothing in the way: push and egress either side of the line home
        assert_eq!(straight.len(), 5);
        assert!(straight[2].target);
        let ring = sam(straight[1].lat, straight[1].lon, 12_000.);
        let rings_ = rings(&f, std::slice::from_ref(&ring));
        let r = route(&home, &tk, &[ring], 18_000.);
        let p = |w: &Waypoint| f.xy(w.lat, w.lon);
        let legs = vec![(p(&r[0]), p(&r[1])), (p(&r[1]), p(&r[2]))];
        assert_eq!(crossings(&legs, &rings_), 0, "the push leg goes round the ring");
        let out = vec![(p(&r[2]), p(&r[3])), (p(&r[3]), p(&r[4]))];
        assert_eq!(crossings(&out, &rings_), 0, "and so does the way home");
        // push and egress are IP_NM off the target
        assert!((dist(p(&r[1]), (0., 0.)) - IP_NM).abs() < 0.1);
    }

    #[test]
    fn unclaimed_flights_lapse() {
        let rep = report(vec![task("cas-Gudauta", TaskKind::Cas, 43.1, 40.58)], vec![]);
        let mut got: Vec<_> = draft(&rep, "Blue", t(4, 0), t(3, 20), &[], &[])
            .into_iter()
            .map(|d| d.sortie)
            .collect();
        assert!(lapsed(&got, "Blue", &rep, t(4, 0)).is_empty());
        // the task drops off: both go; one claimed stays
        got[0].sortie.members.push(ato::Member {
            ucid: format!("{:032x}", 1),
            name: "a".into(),
            position: 1,
        });
        let mut off = rep.clone();
        off.tasking.clear();
        let gone = lapsed(&got, "Blue", &off, t(4, 0));
        assert_eq!(gone, vec![(got[1].id, got[1].sortie.plan_id)]);
        // the window ends
        assert_eq!(lapsed(&got, "Blue", &rep, t(6, 0)).len(), 1);
    }

    #[test]
    fn squadrons_fly_what_they_have() {
        let stock = |pairs: &[(&str, u32)]| Airframes {
            stock: pairs.iter().map(|(t, n)| (t.to_string(), *n)).collect(),
            unlimited: false,
        };
        // nothing known: as before, the most flown type
        let usage = vec![("F-16C_50".to_string(), 4, 2.0)];
        assert_eq!(
            pick_aircraft("CAS", "Blue", &usage, &Airframes::default()),
            Some("A-10C_2")
        );
        assert_eq!(
            pick_aircraft("SEAD", "Blue", &usage, &Airframes::default()),
            Some("F-16C_50")
        );
        // the Vipers are gone, the Hornets aren't
        let s = stock(&[("F-16C_50", 0), ("FA-18C_hornet", 3)]);
        assert_eq!(pick_aircraft("SEAD", "Blue", &usage, &s), Some("FA-18C_hornet"));
        // every SEAD type the warehouses carry is out: no flight
        let s = stock(&[("F-16C_50", 0), ("FA-18C_hornet", 0), ("F-4E-45MC", 0)]);
        assert_eq!(pick_aircraft("SEAD", "Blue", &usage, &s), None);
        // a field that never runs out: anything goes
        let mut s = s;
        s.unlimited = true;
        assert_eq!(pick_aircraft("SEAD", "Blue", &usage, &s), Some("F-16C_50"));
        // and the Cell drafts nothing it can't fly
        let mut rep = report(vec![task("sead-Gali", TaskKind::Sead, 42.6, 41.7)], vec![]);
        rep.airframes = stock(&[("F-16C_50", 0), ("FA-18C_hornet", 0), ("F-4E-45MC", 0)]);
        let got = draft(&rep, "Blue", t(4, 0), t(3, 20), &[], &[]);
        assert!(got.iter().all(|d| d.sortie.sortie.role != "SEAD"), "{got:?}");
    }

    #[test]
    fn unclaimed_flights_go_to_the_hq_at_the_window() {
        let mut rep = report(
            vec![
                task("strike-Sukhumi", TaskKind::Strike, 42.86, 41.13),
                task("defend-Kutaisi", TaskKind::Defend, 42.18, 42.48),
            ],
            vec![],
        );
        rep.support.clear();
        let all: Vec<Stored> = draft(&rep, "Blue", t(4, 0), t(3, 20), &[], &[])
            .into_iter()
            .map(|d| d.sortie)
            .collect();
        // before the window: nothing
        assert!(handoffs(&all, "Blue", &rep, t(3, 50)).is_empty());
        // the latest start: every window is open
        let at = all.iter().map(|s| s.sortie.start).max().unwrap();
        assert!(all.iter().all(|s| s.sortie.end > at));
        let got = handoffs(&all, "Blue", &rep, at);
        let kinds: Vec<(&str, &str)> =
            got.iter().map(|h| (h.request, h.objective.as_str())).collect();
        // the strike and its BDA on Sukhumi, the BARCAP over Kutaisi; not the
        // TARCAP over the enemy target, nor CAS on our own field
        assert_eq!(
            kinds,
            vec![("cas", "Sukhumi"), ("recon", "Sukhumi"), ("cap", "Kutaisi")]
        );
        assert!(got.iter().all(|h| h.flights.len() == 1));
        // once answered, or with a pilot in it, never again
        let mut done = all.clone();
        for s in done.iter_mut() {
            s.handed_to_ai =
                Some(ato::Handoff { at: t(4, 0), ok: true, message: "HQ copies".into() });
        }
        assert!(handoffs(&done, "Blue", &rep, at).is_empty());
        // the other side's flights are theirs
        assert!(handoffs(&all, "Red", &rep, at).is_empty());
        assert_eq!(ai_request("OCA"), Some(("cas", false)));
        assert_eq!(ai_request("ESCORT"), None);
    }

    #[test]
    fn oca_havcap_and_dead_packages() {
        let mut rep = report(vec![task("sead-Gali", TaskKind::Sead, 42.6, 41.7)], vec![]);
        // Kutaisi and Senaki are ours, Sukhumi theirs (`report`); Sochi further off
        rep.map.push(base("Sochi", Side::Red, 43.45, 39.95));
        rep.support.push(
            serde_json::from_value(serde_json::json!({
                "label": "Texaco", "kind": "TANKER", "lat": 42.3, "lon": 42.0
            }))
            .unwrap(),
        );
        // no runway damage on this campaign: no OCA, but the tanker gets its CAP
        let got = draft(&rep, "Blue", t(4, 0), t(3, 20), &[], &[]);
        let line = |got: &[Drafted]| -> Vec<(String, String, String)> {
            got.iter()
                .map(|d| {
                    let s = &d.sortie.sortie;
                    (s.role.clone(), s.role2.clone(), s.modifier.clone())
                })
                .collect()
        };
        let sd =
            |a: &str, b: &str, c: &str| (a.to_string(), b.to_string(), c.to_string());
        assert_eq!(
            line(&got),
            vec![sd("SEAD", "DEAD", ""), sd("ESCORT", "", ""), sd("CAP", "", "HAVCAP")]
        );
        assert_eq!(got[2].sortie.sortie.link.as_ref().unwrap().kind, "havcap");
        // runways can be closed: the nearest open enemy field gets an OCA package
        rep.runway_damage = true;
        let got = draft(&rep, "Blue", t(4, 0), t(3, 20), &[], &[]);
        let oca: Vec<_> = got
            .iter()
            .filter(|d| d.sortie.sortie.link.as_ref().unwrap().kind == "oca")
            .collect();
        assert_eq!(oca.len(), 3);
        assert_eq!(oca[0].sortie.sortie.link.as_ref().unwrap().objective, "Sukhumi");
        assert_eq!(oca[0].sortie.sortie.role, "OCA");
        assert_eq!(oca[2].sortie.sortie.role, "BDA");
        // a closed runway is left alone: Sochi is next
        rep.map[2].runway_closed_until = Some(t(5, 0));
        let got = draft(&rep, "Blue", t(4, 0), t(3, 20), &[], &[]);
        assert!(got
            .iter()
            .any(|d| d.sortie.sortie.link.as_ref().unwrap().objective == "Sochi"));
        // the cell's own packages don't lapse while they still apply
        let flights: Vec<_> = got.into_iter().map(|d| d.sortie).collect();
        assert!(lapsed(&flights, "Blue", &rep, t(4, 0)).is_empty());
        for f in &flights {
            ato::validate(f.sortie.clone(), t(3, 20)).unwrap();
        }
    }

    /// Fetches real tiles: `cargo test -p bfdb ground_from_real_tiles -- --ignored`.
    #[tokio::test(flavor = "multi_thread")]
    #[ignore]
    async fn ground_from_real_tiles() {
        let wp = |lat: f64, lon: f64| Waypoint {
            name: String::new(),
            lat,
            lon,
            alt_ft: 0.,
            elev_ft: 0.,
            target: false,
            note: String::new(),
            oa: vec![],
            vip: None,
            vrp: None,
        };
        let mut p: Plan = serde_json::from_value(serde_json::json!({
            "name": "t", "aircraft": "F-16C_50", "speed_kts": 400.0, "waypoints": [],
        }))
        .unwrap();
        // Kutaisi airfield (~45 m) and Mount Elbrus's summit area (~5,000 m)
        p.waypoints = vec![wp(42.1765, 42.4826), wp(43.3499, 42.4453)];
        fill_ground(&mut [&mut p]).await;
        let (a, b) = (p.waypoints[0].elev_ft, p.waypoints[1].elev_ft);
        assert!((50. ..400.).contains(&a), "Kutaisi at {a} ft");
        assert!(b > 14_000., "Elbrus at {b} ft");
        assert_eq!(p.waypoints[0].alt_ft, a, "a point below the ground is lifted to it");
    }

    #[test]
    fn terrarium_sampling() {
        // a 2x2 tile, heights 0, 100, 200, 300 m
        let h = vec![0., 100., 200., 300.];
        assert_eq!(sample(&h, 2, 0.25, 0.25), 0.);
        assert_eq!(sample(&h, 2, 0.5, 0.5), 150.);
        let (x, y, fx, fy) = tile_at(0., 0.);
        assert_eq!((x, y), (1024, 1024));
        assert!(fx.abs() < 1e-9 && fy.abs() < 1e-9);
    }
}
