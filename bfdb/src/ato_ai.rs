//! The HQ's AI air operations on the ATO, and the HQ's directive for the
//! Air Tasking Cell.
//!
//! The engine's HQ (`query-hq`, `bfprotocols::hq::HqView`) runs the side's
//! AI war: CAP, strikes, SEAD, tankers, AWACS, with escorts. A Falcon BMS
//! pilot expects to see all of that in the frag, flying beside the player
//! flights, so the ATO list carries each air op as a read-only AI flight
//! ([`ai_flights`]). Strikes, SEAD and recon get the Tasking list's task id
//! (`"<kind>-<objective>"`), so a player flight planned against the same
//! task is in the same package; the others get `"hq-<op id>"`, which a
//! player escort can join from the ATO tab.
//!
//! The view is read as plain JSON, not the typed struct: a newer engine
//! adding fields, or an older one missing some, must not empty the ATO.

use chrono::{DateTime, Duration, Utc};
use serde_json::{json, Value};

/// What the ATO shows for an AI flight's maker.
pub(crate) const AI_NAME: &str = "HQ (AI)";
/// Finished AI ops stay listed this long, with how they went.
pub(crate) const KEEP_FINISHED_HOURS: i64 = 3;

/// The ATO role and on-station time of an HQ op kind; None for the ground
/// war's ops (artillery, convoys, ...), which aren't air tasking.
fn role_of(kind: &str) -> Option<(&'static str, i64)> {
    Some(match kind {
        "cap" => ("CAP", 60),
        "strike" | "bomber" | "naval_strike" | "anti_ship" => ("STRIKE", 45),
        "sead" => ("SEAD", 45),
        "recon" => ("RECON", 45),
        "awacs" => ("AWACS", 120),
        "tanker" => ("TANKER", 120),
        "helo_supply" | "helo_troops" | "air_repair" => ("LOGISTICS", 45),
        _ => return None,
    })
}

/// The Tasking list's task kind an op shares, so it packages with the
/// players' flights on that task.
fn task_kind(kind: &str) -> Option<&'static str> {
    match kind {
        "strike" | "bomber" => Some("strike"),
        "sead" => Some("sead"),
        "recon" => Some("recon"),
        _ => None,
    }
}

/// AI callsigns: kept apart from the ones the Air Tasking Cell and pilots
/// use, so the frag never shows two "Viper 1"s.
fn callsign(role: &str, id: u64) -> (String, u8) {
    let pool: &[&str] = match role {
        "CAP" => &["Mako", "Cobra", "Lancer"],
        "STRIKE" => &["Ram", "Hammer", "Anvil"],
        "SEAD" => &["Wolf", "Rattler"],
        "RECON" => &["Raven", "Kodak"],
        "AWACS" => &["Overlord", "Darkstar", "Wizard"],
        "TANKER" => &["Texaco", "Arco", "Shell"],
        "ESCORT" => &["Spear", "Saber", "Talon"],
        _ => &["Dusty", "Moose"],
    };
    let i = id as usize;
    (pool[i % pool.len()].to_string(), (5 + (i / pool.len()) % 5) as u8)
}

fn op_time(v: &Value) -> Option<DateTime<Utc>> {
    DateTime::parse_from_rfc3339(v.as_str()?).ok().map(|t| t.with_timezone(&Utc))
}

/// The side's AI air ops from `hq` (the engine's `query-hq` JSON) as ATO
/// flights, in the same shape the ATO list serves stored flights in: an
/// active op, or one that finished in the last [`KEEP_FINISHED_HOURS`],
/// and each escort or SEAD flight with it as its own flight in the package.
pub(crate) fn ai_flights(hq: &Value, side: &str, now: DateTime<Utc>) -> Vec<Value> {
    let mut out = vec![];
    let Some(ops) = hq["ops"].as_array() else { return out };
    for op in ops {
        let kind = op["kind"].as_str().unwrap_or("");
        let Some((role, minutes)) = role_of(kind) else { continue };
        let Some(id) = op["id"].as_u64() else { continue };
        let Some(start) = op_time(&op["started"]) else { continue };
        let status = op["status"].as_str().unwrap_or("active");
        let end = start + Duration::minutes(minutes);
        if status != "active" && start + Duration::hours(KEEP_FINISHED_HOURS) < now {
            continue;
        }
        let target = op["target_name"].as_str().unwrap_or("").to_string();
        let (lat, lon) = (
            op["pos"]["lat"].as_f64().unwrap_or(0.),
            op["pos"]["lon"].as_f64().unwrap_or(0.),
        );
        let task_id = match task_kind(kind) {
            Some(k) if !target.is_empty() => format!("{k}-{target}"),
            _ => format!("hq-{id}"),
        };
        let title =
            if target.is_empty() { role.to_string() } else { format!("{role} {target}") };
        let link = json!({
            "task_id": task_id,
            "kind": task_kind(kind).unwrap_or(kind),
            "objective": target,
            "title": title,
            "lat": lat,
            "lon": lon,
        });
        let detail = op["detail"].as_str().unwrap_or("").to_string();
        let flight = |n: u64, role: &str, note: String| {
            let (cs, number) = callsign(role, id * 3 + n);
            json!({
                "id": format!("hq-{id}-{n}"),
                "side": side,
                "by_name": AI_NAME,
                "created": start.to_rfc3339(),
                "updated": start.to_rfc3339(),
                "mine": false,
                "position": null,
                "seats": 0,
                "ai": true,
                "ai_status": status,
                "sortie": {
                    "callsign": cs,
                    "number": number,
                    "task": title,
                    "start": start.to_rfc3339(),
                    "end": end.to_rfc3339(),
                    "notes": note,
                    "members": [],
                    "role": role,
                    "link": link,
                    "open": false,
                },
            })
        };
        out.push(flight(0, role, detail.clone()));
        for (n, s) in op["support"].as_array().into_iter().flatten().enumerate() {
            let r = match s.as_str().unwrap_or("") {
                "sead" => "SEAD",
                _ => "ESCORT",
            };
            out.push(flight(n as u64 + 1, r, format!("{r} for the {role} package")));
        }
    }
    out
}

/// What the HQ's strategy says the air effort should go to, by objective
/// name: what the Air Tasking Cell drafts against first ([`order_tasks`]).
#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct Directive {
    pub(crate) main_effort: Option<String>,
    pub(crate) defend: Vec<String>,
    pub(crate) avoid: Vec<String>,
    /// "offensive" | "balanced" | "defensive".
    pub(crate) posture: Option<String>,
}

/// The directive in force in an HQ view (`query-hq` JSON).
pub(crate) fn directive(hq: &Value) -> Directive {
    let names = |k: &str| -> Vec<String> {
        hq[k]
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(|o| o["name"].as_str().map(String::from))
            .collect()
    };
    Directive {
        main_effort: hq["main_effort"]["name"].as_str().map(String::from),
        defend: names("defend"),
        avoid: names("avoid"),
        posture: hq["posture"].as_str().map(String::from),
    }
}

/// Reorder the Tasking list's task indices for the Cell: the main effort's
/// tasks first, then the objectives the HQ defends, then the rest in the
/// report's order; tasks on an objective the HQ avoids drop out. A
/// defensive posture puts defend tasks ahead of attacks; an offensive one
/// puts them last. `tasks` is (kind, objective) per task.
pub(crate) fn order_tasks(tasks: &[(String, String)], d: &Directive) -> Vec<usize> {
    let rank = |(kind, obj): &(String, String)| -> i32 {
        let defending = kind == "defend";
        let mut r = 0;
        if d.main_effort.as_deref() == Some(obj.as_str()) {
            r -= 100;
        }
        if d.defend.iter().any(|o| o == obj) {
            r -= 50;
        }
        match (d.posture.as_deref(), defending) {
            (Some("defensive"), true) | (Some("offensive"), false) => r -= 10,
            (Some("defensive"), false) | (Some("offensive"), true) => r += 10,
            _ => (),
        }
        r
    };
    let mut idx: Vec<usize> =
        (0..tasks.len()).filter(|i| !d.avoid.iter().any(|o| *o == tasks[*i].1)).collect();
    // stable: equal ranks keep the report's own urgency order
    idx.sort_by_key(|i| rank(&tasks[*i]));
    idx
}

#[cfg(test)]
mod tests {
    use super::*;

    fn t(m: i64) -> DateTime<Utc> {
        DateTime::from_timestamp(1_800_000_000, 0).unwrap() + Duration::minutes(m)
    }

    fn hq() -> Value {
        json!({
            "side": "Blue",
            "posture": "defensive",
            "main_effort": {"id": 3, "name": "Gudauta", "pos": {"lat": 43.1, "lon": 40.6}},
            "defend": [{"id": 4, "name": "Sukhumi", "pos": {"lat": 43, "lon": 41}}],
            "avoid": [{"id": 9, "name": "Sochi", "pos": {"lat": 43.5, "lon": 39.9}}],
            "ops": [
                {"id": 7, "kind": "strike", "target_name": "Gudauta", "pos": {"lat": 43.1, "lon": 40.6},
                 "started": t(-10).to_rfc3339(), "status": "active", "detail": "4x Su-24M",
                 "support": ["escort", "sead"]},
                {"id": 8, "kind": "cap", "target_name": "", "pos": {"lat": 43, "lon": 41},
                 "started": t(-20).to_rfc3339(), "status": "active", "detail": "2x F-15C", "support": []},
                {"id": 9, "kind": "artillery", "target_name": "Hill", "pos": {"lat": 43, "lon": 41},
                 "started": t(-5).to_rfc3339(), "status": "active", "detail": "", "support": []},
                {"id": 10, "kind": "sead", "target_name": "Senaki", "pos": {"lat": 42, "lon": 42},
                 "started": t(-200).to_rfc3339(), "status": "succeeded", "detail": "", "support": []},
                {"id": 11, "kind": "tanker", "target_name": "", "pos": {"lat": 42, "lon": 42},
                 "started": t(-60).to_rfc3339(), "status": "failed", "detail": "", "support": []}
            ]
        })
    }

    #[test]
    fn air_ops_become_ai_flights() {
        let f = ai_flights(&hq(), "Blue", t(0));
        let roles: Vec<&str> =
            f.iter().map(|x| x["sortie"]["role"].as_str().unwrap()).collect();
        // the strike and its two support flights, the CAP, the failed tanker;
        // no artillery, and the SEAD that finished hours ago is gone
        assert_eq!(roles, vec!["STRIKE", "ESCORT", "SEAD", "CAP", "TANKER"]);
        // the strike packages with the Tasking list's strike on Gudauta
        assert_eq!(f[0]["sortie"]["link"]["task_id"], "strike-Gudauta");
        assert_eq!(f[1]["sortie"]["link"]["task_id"], "strike-Gudauta");
        assert_eq!(f[3]["sortie"]["link"]["task_id"], "hq-8");
        assert_eq!(f[0]["ai"], true);
        assert_eq!(f[0]["by_name"], AI_NAME);
        assert_eq!(f[4]["ai_status"], "failed");
        assert_eq!(f[0]["sortie"]["members"].as_array().unwrap().len(), 0);
        // ids and callsigns are distinct within the frag
        let ids: std::collections::HashSet<_> =
            f.iter().map(|x| x["id"].as_str().unwrap().to_string()).collect();
        assert_eq!(ids.len(), f.len());
        let cs: std::collections::HashSet<_> = f
            .iter()
            .map(|x| format!("{} {}", x["sortie"]["callsign"], x["sortie"]["number"]))
            .collect();
        assert_eq!(cs.len(), f.len());
        // a window as long as the role stays on station
        let s = t(-10);
        assert_eq!(f[0]["sortie"]["end"], (s + Duration::minutes(45)).to_rfc3339());
        // an engine view with no ops, or garbage, is just an empty frag
        assert!(ai_flights(&json!({}), "Blue", t(0)).is_empty());
        assert!(ai_flights(&json!({"ops": [{"kind": "cap"}]}), "Blue", t(0)).is_empty());
    }

    #[test]
    fn the_directive_orders_the_cells_tasks() {
        let d = directive(&hq());
        assert_eq!(d.main_effort.as_deref(), Some("Gudauta"));
        assert_eq!(d.defend, vec!["Sukhumi".to_string()]);
        assert_eq!(d.avoid, vec!["Sochi".to_string()]);
        let tasks: Vec<(String, String)> = [
            ("cas", "Batumi"),
            ("strike", "Sochi"),
            ("defend", "Kobuleti"),
            ("defend", "Sukhumi"),
            ("strike", "Gudauta"),
        ]
        .iter()
        .map(|(k, o)| (k.to_string(), o.to_string()))
        .collect();
        // main effort, the defended objective, then (defensive posture) the
        // other defence, then the attack; Sochi is avoided
        assert_eq!(order_tasks(&tasks, &d), vec![4, 3, 2, 0]);
        // no directive: the report's order, nothing dropped
        assert_eq!(order_tasks(&tasks, &Directive::default()), vec![0, 1, 2, 3, 4]);
    }
}
