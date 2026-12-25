//! The ATO on the F10 map. Pilots in the jet see what the dashboard's
//! planner shows: each flight's route while its window is near or open, the
//! CAP stations, and the kill boxes over the front (the dashboard's airspace
//! layer, `shared/briefing/aco.ts`, ported). The engine draws the list for
//! each coalition (`bflib::intel_marks`, `ato-marks` RPC); a mark is never
//! edited, so anything that changes gets a new id and is drawn again.

use super::Stored;
use crate::flightplans::Plan;
use bfprotocols::situation::MapObjective;
use chrono::{DateTime, Duration, Utc};
use dcso3::coalition::Side;
use serde_json::{json, Value};
use std::{
    collections::{BTreeMap, HashMap},
    hash::{Hash, Hasher},
};
use uuid::Uuid;

const NM: f64 = 1852.;
/// A kill box is this many degrees a side: the 30-minute grid.
pub(crate) const BOX_DEG: f64 = 0.5;
/// Boxes farther than this from every objective are left out.
const BOX_REACH_NM: f64 = 25.;
/// An enemy objective's box is OPEN only with none of ours this near.
const OPEN_CLEAR_NM: f64 = 10.;
pub(crate) const CAP_TRACK_NM: f64 = 20.;
/// Half-width of a racetrack: the turn radius.
const CAP_TURN_NM: f64 = 5.;
/// A route goes on the map this long before its window opens.
const ROUTE_BEFORE_MIN: i64 = 60;
/// Most kill boxes drawn per side; the rest are the farthest from the front.
const MAX_BOXES: usize = 80;
const CAP: &[&str] =
    &["CAP", "DCA", "BARCAP", "TARCAP", "HAVCAP", "MIGCAP", "RESCAP", "FORCAP"];

const ROUTE_COLOR: &str = "#facc15";
const CAP_COLOR: &str = "#4ade80";
const OPEN_COLOR: &str = "#22c55e";
const CLOSED_COLOR: &str = "#f04747";
const RESTRICTED_COLOR: &str = "#facc15";

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum BoxStatus {
    Open,
    Restricted,
    Closed,
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct KillBox {
    pub(crate) name: String,
    pub(crate) south: f64,
    pub(crate) west: f64,
    pub(crate) status: BoxStatus,
}

fn dm(v: f64, pos: char, neg: char, w: usize) -> String {
    let a = v.abs();
    let d = (a + 1e-9).floor();
    let m = ((a - d) * 60.).round();
    format!("{:0w$}{:02}{}", d as i64, m as i64, if v < 0. { neg } else { pos }, w = w)
}

/// "4230N04130E": the box's south-west corner.
pub(crate) fn box_name(south: f64, west: f64) -> String {
    format!("{}{}", dm(south, 'N', 'S', 2), dm(west, 'E', 'W', 3))
}

fn metres(a: (f64, f64), b: (f64, f64)) -> f64 {
    super::metres(a.0, a.1, b.0, b.1)
}

/// Initial great-circle bearing, degrees true.
fn bearing(a: (f64, f64), b: (f64, f64)) -> f64 {
    let (p1, p2) = (a.0.to_radians(), b.0.to_radians());
    let dl = (b.1 - a.1).to_radians();
    let y = dl.sin() * p2.cos();
    let x = p1.cos() * p2.sin() - p1.sin() * p2.cos() * dl.cos();
    y.atan2(x).to_degrees().rem_euclid(360.)
}

/// A point `nm` from `p` on bearing `deg` (flat, fine at these ranges).
fn offset(p: (f64, f64), deg: f64, nm: f64) -> (f64, f64) {
    let r = deg.to_radians();
    let d_lat = nm * NM * r.cos() / 111_320.;
    let d_lon = nm * NM * r.sin() / (111_320. * p.0.to_radians().cos());
    (p.0 + d_lat, p.1 + d_lon)
}

fn is_enemy(owner: Side, side: Side) -> bool {
    owner != side && owner != Side::Neutral
}

/// Where the front runs for `side`: from our objectives' middle towards the
/// enemy's, turned a quarter. Tracks lie along it.
pub(crate) fn front_axis(side: Side, map: &[MapObjective]) -> f64 {
    let mid = |f: &dyn Fn(Side) -> bool| {
        let os: Vec<_> =
            map.iter().filter(|o| f(o.owner) && (o.lat != 0. || o.lon != 0.)).collect();
        (!os.is_empty()).then(|| {
            let n = os.len() as f64;
            (
                os.iter().map(|o| o.lat).sum::<f64>() / n,
                os.iter().map(|o| o.lon).sum::<f64>() / n,
            )
        })
    };
    match (mid(&|o| o == side), mid(&|o| is_enemy(o, side))) {
        (Some(us), Some(them)) => (bearing(us, them) + 90.) % 360.,
        _ => 90.,
    }
}

/// Every cell with an objective in it, and its neighbours within reach.
pub(crate) fn kill_boxes(side: Side, map: &[MapObjective]) -> Vec<KillBox> {
    let objs: Vec<_> = map.iter().filter(|o| o.lat != 0. || o.lon != 0.).collect();
    let cell = |v: f64| (v / BOX_DEG).floor() * BOX_DEG;
    let round = |v: f64| (v * 10_000.).round() / 10_000.;
    let mut cells: BTreeMap<(i64, i64), KillBox> = BTreeMap::new();
    for o in &objs {
        let (s0, w0) = (cell(o.lat), cell(o.lon));
        for i in -1..=1 {
            for j in -1..=1 {
                let south = round(s0 + i as f64 * BOX_DEG);
                let west = round(w0 + j as f64 * BOX_DEG);
                let key =
                    ((south / BOX_DEG).round() as i64, (west / BOX_DEG).round() as i64);
                if cells.contains_key(&key) {
                    continue;
                }
                let c = (south + BOX_DEG / 2., west + BOX_DEG / 2.);
                let near: Vec<_> = objs
                    .iter()
                    .map(|x| (x, metres(c, (x.lat, x.lon))))
                    .filter(|(_, d)| *d <= BOX_REACH_NM * NM)
                    .collect();
                if near.is_empty() {
                    continue;
                }
                let inside = |x: &&&MapObjective| {
                    x.lat >= south
                        && x.lat < south + BOX_DEG
                        && x.lon >= west
                        && x.lon < west + BOX_DEG
                };
                let ins: Vec<_> = objs.iter().filter(inside).collect();
                let status = if ins.iter().any(|x| x.owner == side) {
                    BoxStatus::Closed
                } else if ins.iter().any(|x| is_enemy(x.owner, side))
                    && !near
                        .iter()
                        .any(|(x, d)| x.owner == side && *d < OPEN_CLEAR_NM * NM)
                {
                    BoxStatus::Open
                } else {
                    BoxStatus::Restricted
                };
                cells.insert(
                    key,
                    KillBox { name: box_name(south, west), south, west, status },
                );
            }
        }
    }
    let mut out: Vec<_> = cells.into_values().collect();
    out.sort_by(|a, b| a.status.cmp(&b.status).then_with(|| a.name.cmp(&b.name)));
    out
}

/// A racetrack centred on `c`, long axis `axis`, as a closed outline.
pub(crate) fn racetrack(c: (f64, f64), axis: f64, length_nm: f64) -> Vec<[f64; 2]> {
    let half = length_nm / 2.;
    let a = offset(c, axis, half);
    let b = offset(c, axis + 180., half);
    let mut pts = Vec::with_capacity(27);
    for i in 0..=12 {
        let p = offset(a, axis - 90. + i as f64 * 15., CAP_TURN_NM);
        pts.push([p.0, p.1]);
    }
    for i in 0..=12 {
        let p = offset(b, axis + 90. + i as f64 * 15., CAP_TURN_NM);
        pts.push([p.0, p.1]);
    }
    pts.push(pts[0]);
    pts
}

/// The mark's id: the source and a digest of what it draws, so a change
/// draws it again.
fn id(prefix: &str, v: &impl Hash) -> String {
    let mut h = std::collections::hash_map::DefaultHasher::new();
    v.hash(&mut h);
    format!("{prefix}:{:016x}", h.finish())
}

fn pts_key(pts: &[[f64; 2]]) -> Vec<(i64, i64)> {
    pts.iter()
        .map(|p| ((p[0] * 1e5).round() as i64, (p[1] * 1e5).round() as i64))
        .collect()
}

/// "1100-1300Z".
pub(super) fn window(s: &Stored) -> String {
    format!("{}-{}Z", s.sortie.start.format("%H%M"), s.sortie.end.format("%H%M"))
}

/// The task as the ATO prints it: "CAS/SCAR", "BARCAP".
pub(super) fn task(s: &Stored) -> String {
    let r = &s.sortie;
    let first = if r.modifier.is_empty() { r.role.clone() } else { r.modifier.clone() };
    match (first.is_empty(), r.role2.is_empty()) {
        (true, _) => r.task.to_uppercase(),
        (false, true) => first,
        (false, false) => format!("{first}/{}", r.role2),
    }
}

/// The side's ATO picture for the F10 map at `now`.
pub(crate) fn marks(
    side: Side,
    flights: &[Stored],
    plans: &HashMap<Uuid, &Plan>,
    map: &[MapObjective],
    now: DateTime<Utc>,
) -> Vec<Value> {
    let side_s = format!("{side:?}");
    let mut out = Vec::new();
    let near = |s: &Stored| {
        now >= s.sortie.start - Duration::minutes(ROUTE_BEFORE_MIN) && now <= s.sortie.end
    };
    let flights: Vec<_> =
        flights.iter().filter(|s| s.side == side_s && near(s)).collect();

    // routes
    for s in &flights {
        let Some(plan) = s.sortie.plan_id.and_then(|p| plans.get(&p)) else { continue };
        let pts: Vec<[f64; 2]> = plan.waypoints.iter().map(|w| [w.lat, w.lon]).collect();
        if pts.len() < 2 {
            continue;
        }
        let label =
            format!("{} {} {}", s.sortie.flight().to_uppercase(), task(s), window(s))
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" ");
        out.push(json!({
            "id": id("ato-route", &(s.id, &label, pts_key(&pts))),
            "side": side_s, "kind": "line", "points": pts,
            "color": ROUTE_COLOR, "label": label, "dash": false,
        }));
    }

    // CAP stations, one per point
    let axis = front_axis(side, map);
    let mut seen = std::collections::HashSet::new();
    for s in &flights {
        let r = &s.sortie;
        let kind =
            if r.modifier.is_empty() { r.role.as_str() } else { r.modifier.as_str() };
        let Some(link) = r.link.as_ref() else { continue };
        if !CAP.contains(&kind) || (link.lat == 0. && link.lon == 0.) {
            continue;
        }
        let key = ((link.lat * 100.).round() as i64, (link.lon * 100.).round() as i64);
        if !seen.insert(key) {
            continue;
        }
        let pts = racetrack((link.lat, link.lon), axis, CAP_TRACK_NM);
        let place = if link.objective.is_empty() { &link.title } else { &link.objective };
        let label = format!(
            "{kind} {} ({}) {}",
            place.to_uppercase(),
            r.flight().to_uppercase(),
            window(s)
        );
        out.push(json!({
            "id": id("ato-cap", &(&label, pts_key(&pts))),
            "side": side_s, "kind": "line", "points": pts,
            "color": CAP_COLOR, "label": label, "dash": true,
        }));
    }

    // kill boxes
    for b in kill_boxes(side, map).into_iter().take(MAX_BOXES) {
        let (s, w, d) = (b.south, b.west, BOX_DEG);
        let pts = vec![[s, w], [s, w + d], [s + d, w + d], [s + d, w], [s, w]];
        let (color, label, dash) = match b.status {
            BoxStatus::Open => (OPEN_COLOR, format!("KB {} OPEN", b.name), false),
            BoxStatus::Closed => (CLOSED_COLOR, format!("KB {} CLOSED", b.name), true),
            BoxStatus::Restricted => (RESTRICTED_COLOR, String::new(), true),
        };
        out.push(json!({
            "id": id("ato-box", &(&side_s, &b.name, b.status as u8)),
            "side": side_s, "kind": "line", "points": pts,
            "color": color, "label": label, "dash": dash,
        }));
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ato::{Sortie, TaskLink};
    use chrono::TimeZone;

    fn obj(name: &str, owner: Side, lat: f64, lon: f64) -> MapObjective {
        serde_json::from_value(json!({
            "name": name, "kind": "Airbase", "owner": owner, "lat": lat, "lon": lon,
            "health": 100, "logi": 100, "threatened": false, "captureable": false, "priority": false,
            "primary": true,
        }))
        .unwrap()
    }

    fn flight(
        role: &str,
        start: DateTime<Utc>,
        plan: Option<Uuid>,
        link: Option<TaskLink>,
    ) -> Stored {
        Stored {
            id: Uuid::new_v4(),
            side: "Blue".into(),
            by: "x".into(),
            by_name: "x".into(),
            created: start,
            updated: start,
            sortie: Sortie {
                callsign: "Viper".into(),
                number: 1,
                task: String::new(),
                start,
                end: start + Duration::hours(2),
                plan_id: plan,
                notes: String::new(),
                members: vec![],
                role: role.into(),
                role2: String::new(),
                modifier: String::new(),
                link,
                open: true,
                aircraft: String::new(),
                default_plan_id: None,
            },
            dtc: None,
            drafted_by: None,
            coop_paid: vec![],
            cycle: None,
            log: Default::default(),
            report: None,
            seen: None,
            handed_to_ai: None,
        }
    }

    #[test]
    fn boxes_open_over_the_enemy_and_close_over_us() {
        let map = vec![
            obj("Ours", Side::Blue, 42.1, 41.6),
            obj("Theirs", Side::Red, 43.2, 43.3),
        ];
        let b = kill_boxes(Side::Blue, &map);
        let find = |n: &str| b.iter().find(|x| x.name == n).unwrap().status;
        assert_eq!(find("4200N04130E"), BoxStatus::Closed);
        assert_eq!(find("4300N04300E"), BoxStatus::Open);
        assert_eq!(b[0].status, BoxStatus::Open);
        assert_eq!(box_name(-33.5, -70.), "3330S07000W");
    }

    #[test]
    fn a_flight_route_shows_near_its_window_only() {
        let t0 = Utc.with_ymd_and_hms(2026, 12, 17, 11, 0, 0).unwrap();
        let pid = Uuid::new_v4();
        let plan: Plan = serde_json::from_value(json!({
            "name": "r", "aircraft": "F-16C_50", "speed_kts": 400,
            "waypoints": [
                {"name": "A", "lat": 42.0, "lon": 41.6, "alt_ft": 20000},
                {"name": "B", "lat": 42.5, "lon": 42.0, "alt_ft": 20000}
            ]
        }))
        .unwrap();
        let plans = HashMap::from([(pid, &plan)]);
        let f = vec![flight("CAS", t0, Some(pid), None)];
        let at = |m: i64| marks(Side::Blue, &f, &plans, &[], t0 + Duration::minutes(m));
        assert!(at(-90).is_empty());
        let m = at(-30);
        assert_eq!(m.len(), 1);
        assert_eq!(m[0]["label"], "VIPER 1 CAS 1100-1300Z");
        assert_eq!(m[0]["points"][1][0], 42.5);
        assert!(at(121).is_empty());
        // Red never sees Blue's flights
        assert!(marks(Side::Red, &f, &plans, &[], t0).is_empty());
    }

    #[test]
    fn cap_flights_get_one_racetrack_per_station() {
        let t0 = Utc.with_ymd_and_hms(2026, 12, 17, 11, 0, 0).unwrap();
        let link = TaskLink {
            task_id: "cap-Kutaisi".into(),
            kind: "cap".into(),
            objective: "Kutaisi".into(),
            title: "CAP Kutaisi".into(),
            lat: 42.17,
            lon: 42.48,
        };
        let f = vec![
            flight("CAP", t0, None, Some(link.clone())),
            flight("CAP", t0, None, Some(link)),
        ];
        let m = marks(Side::Blue, &f, &HashMap::new(), &[], t0);
        assert_eq!(m.len(), 1);
        assert_eq!(m[0]["label"], "CAP KUTAISI (VIPER 1) 1100-1300Z");
        let pts = m[0]["points"].as_array().unwrap();
        assert_eq!(pts.first(), pts.last());
        // a changed station is a new mark
        let mut g = f.clone();
        g[0].sortie.link.as_mut().unwrap().lat = 42.3;
        let n = marks(Side::Blue, &g[..1], &HashMap::new(), &[], t0);
        assert_ne!(m[0]["id"], n[0]["id"]);
    }
}
