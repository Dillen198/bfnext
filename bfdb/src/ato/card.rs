//! The pilot's own line of the ATO, for the cockpit panel's ATO tab: which
//! flight they are in, its task, window, target, package, radios and
//! steerpoints. Added to `/api/cockpit/context` as `ato`.

use super::{map, Stored, GRACE_AFTER_MIN};
use crate::flightplans::Plan;
use chrono::{DateTime, Duration, Utc};
use serde_json::{json, Value};
use std::collections::HashMap;
use uuid::Uuid;

/// A flight further off than this is not "your next one" yet.
const AHEAD_H: i64 = 12;
/// Steerpoints and radio presets the card lists.
const MAX_POINTS: usize = 25;
const MAX_RADIOS: usize = 10;

/// The caller's flight nearest `now`: one in its window first, else the next
/// one to open (within `AHEAD_H`), else the one that closed last (within the
/// grace after it). `None` when they are on no flight.
pub(crate) fn card(
    flights: &[Stored],
    plans: &HashMap<Uuid, &Plan>,
    ucid: &str,
    now: DateTime<Utc>,
) -> Option<Value> {
    let mine = flights
        .iter()
        .filter(|s| s.sortie.members.iter().any(|m| m.ucid == ucid))
        .filter(|s| {
            s.sortie.start <= now + Duration::hours(AHEAD_H)
                && s.sortie.end + Duration::minutes(GRACE_AFTER_MIN) >= now
        })
        .min_by_key(|s| (s.sortie.distance(now), s.sortie.start))?;
    let r = &mine.sortie;
    let me = r.members.iter().find(|m| m.ucid == ucid)?;
    let state = if now < r.start {
        "upcoming"
    } else if now <= r.end {
        "live"
    } else {
        "closed"
    };
    let package: Vec<Value> = match &r.link {
        Some(l) => flights
            .iter()
            .filter(|o| o.id != mine.id && o.side == mine.side)
            .filter(|o| o.sortie.link.as_ref().is_some_and(|ol| ol.task_id == l.task_id))
            .filter(|o| o.sortie.start < r.end && r.start < o.sortie.end)
            .map(|o| {
                json!({
                    "flight": o.sortie.flight(),
                    "task": map::task(o),
                    "window": map::window(o),
                    "crew": o.sortie.members.len(),
                    "ai": o.handed_to_ai.is_some() && o.sortie.members.is_empty(),
                })
            })
            .collect(),
        None => vec![],
    };
    let plan = r.plan_id.and_then(|id| plans.get(&id).copied());
    let radios: Vec<Value> = plan
        .map(|p| {
            let one = |radio: &'static str, c: &crate::flightplans::Channel| {
                json!({ "radio": radio, "preset": c.preset, "freq_mhz": c.freq_mhz,
                        "label": c.label, "modulation": c.modulation })
            };
            p.comm1
                .iter()
                .map(|c| one("COMM1", c))
                .chain(p.comm2.iter().map(|c| one("COMM2", c)))
                .take(MAX_RADIOS)
                .collect()
        })
        .unwrap_or_default();
    let points: Vec<Value> = plan
        .map(|p| {
            p.waypoints
                .iter()
                .take(MAX_POINTS)
                .enumerate()
                .map(|(i, w)| {
                    json!({ "n": i + 1, "name": w.name, "lat": w.lat, "lon": w.lon,
                            "alt_ft": w.alt_ft.round(), "target": w.target })
                })
                .collect()
        })
        .unwrap_or_default();
    Some(json!({
        "callsign": r.member_callsign(me.position),
        "flight": r.flight(),
        "task": map::task(mine),
        "detail": r.task,
        "window": map::window(mine),
        "start": r.start,
        "end": r.end,
        "state": state,
        "minutes": match state {
            "upcoming" => (r.start - now).num_minutes(),
            "live" => (r.end - now).num_minutes(),
            _ => 0,
        },
        "target": r.link.as_ref().map(|l| json!({ "title": l.title, "lat": l.lat, "lon": l.lon })),
        "crew": r.members.iter().map(|m| json!({ "callsign": r.member_callsign(m.position), "name": m.name })).collect::<Vec<_>>(),
        "package": package,
        "aircraft": plan.map(|p| p.aircraft.clone()),
        "radios": radios,
        "points": points,
        "dtc": mine.dtc.as_ref().map(|d| d.filename.clone()),
        "notes": r.notes.chars().take(300).collect::<String>(),
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::flightplans::{Channel, Waypoint};

    fn t(h: i64) -> DateTime<Utc> {
        DateTime::parse_from_rfc3339("2026-12-15T10:00:00Z").unwrap().with_timezone(&Utc)
            + Duration::hours(h)
    }

    fn flight(
        cs: &str,
        task_id: &str,
        start: i64,
        ucids: &[&str],
        plan: Option<Uuid>,
    ) -> Stored {
        serde_json::from_value(json!({
            "id": Uuid::new_v4(), "side": "Blue", "by": "x", "by_name": "x",
            "created": t(-5), "updated": t(-5),
            "sortie": {
                "callsign": cs, "number": 1, "task": "", "start": t(start), "end": t(start + 2),
                "plan_id": plan, "notes": "Package A",
                "members": ucids.iter().enumerate().map(|(i, u)| json!({"ucid": u, "name": format!("P{i}"), "position": i + 1})).collect::<Vec<_>>(),
                "role": "CAS", "link": {"task_id": task_id, "kind": "cas", "objective": "Senaki", "title": "CAS Senaki", "lat": 42.2, "lon": 42.0},
            },
        }))
        .unwrap()
    }

    #[test]
    fn the_card_is_the_pilots_nearest_flight_with_its_package_and_route() {
        let plan: Plan = serde_json::from_value(json!({
            "name": "p", "aircraft": "F-16C_50", "speed_kts": 420.0,
            "waypoints": [], "comm1": [], "comm2": [],
        }))
        .unwrap();
        let mut plan = plan;
        plan.waypoints = vec![serde_json::from_value::<Waypoint>(json!({
            "name": "IP", "lat": 42.0, "lon": 41.9, "alt_ft": 15000.2,
        }))
        .unwrap()];
        plan.comm1 = vec![Channel {
            preset: 3,
            freq_mhz: 305.0,
            label: "PKG A".into(),
            modulation: "AM".into(),
        }];
        let pid = Uuid::new_v4();
        let plans = HashMap::from([(pid, &plan)]);
        let later = flight("Hawg", "cas-Senaki", 5, &["me"], None);
        let now_f = flight("Viper", "cas-Senaki", 0, &["other", "me"], Some(pid));
        let mate = flight("Weasel", "cas-Senaki", 1, &[], None);
        let elsewhere = flight("Uzi", "cas-Kutaisi", 0, &["x"], None);
        let all = vec![later, now_f, mate, elsewhere];
        let c = card(&all, &plans, "me", t(1)).unwrap();
        assert_eq!(c["callsign"], "Viper 1-2");
        assert_eq!(c["state"], "live");
        assert_eq!(c["minutes"], 60);
        assert_eq!(c["package"].as_array().unwrap().len(), 1);
        assert_eq!(c["package"][0]["flight"], "Weasel 1");
        assert_eq!(c["radios"][0]["freq_mhz"], 305.0);
        assert_eq!(c["points"][0]["alt_ft"], 15000.0);
        assert_eq!(c["target"]["title"], "CAS Senaki");
        // before the first opens, the next one is the card
        assert_eq!(card(&all, &plans, "me", t(-3)).unwrap()["state"], "upcoming");
        assert!(card(&all, &plans, "nobody", t(1)).is_none());
        // long after both have closed, nothing
        assert!(card(&all, &plans, "me", t(12)).is_none());
    }
}
