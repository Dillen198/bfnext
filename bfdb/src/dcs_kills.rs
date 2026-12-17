//! DCS's own kill events, for the kill feed.
//!
//! The kill feed is built from what bflib records (`Dead`), and bflib only
//! sees the mission's hit and kill events. Those can name no shooter at all:
//! a JSOW-A's bomblets, CBUs. DCS's multiplayer `onGameEvent('kill', ...)`
//! hook, which DCSServerBot (and its own kill statistics) read, always names
//! the killing player and the weapon. The fowlengine bot plugin passes those
//! events here (`POST /api/admin/dcs-kills`), and `merge` lays them over the
//! feed: a row DCS agrees on takes DCS's killer and weapon, and a player kill
//! the engine never recorded is added.
//!
//! Only kills by players arrive (the plugin drops the rest): an AI shooter is
//! always on the engine's own hit events.

use chrono::{DateTime, Duration, TimeZone, Utc};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};

/// One `kill` event, as the bot plugin sends it.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub(crate) struct DcsKill {
    pub time: DateTime<Utc>,
    pub killer_ucid: String,
    pub killer_name: String,
    /// The killer's unit type ("FA-18C_hornet").
    pub killer_type: String,
    /// "Red", "Blue" or "Neutral", as the feed spells sides.
    pub killer_side: String,
    pub victim_ucid: Option<String>,
    /// The victim's unit type, the same name bflib records ("SA-11 Buk LN 9A310M1").
    pub victim_type: String,
    pub victim_side: String,
    /// DCSServerBot's category of the victim ("Planes", "Air Defence", ...).
    pub victim_category: Option<String>,
    pub weapon: Option<String>,
}

/// What the plugin posts: `{"kills": [...]}`.
#[derive(Debug, Deserialize)]
pub(crate) struct DcsKillsBody {
    pub kills: Vec<DcsKillIn>,
}

/// One kill as posted, before it is checked.
#[derive(Debug, Deserialize)]
pub(crate) struct DcsKillIn {
    /// Unix milliseconds, when the bot received the event.
    pub t: i64,
    pub killer_ucid: String,
    #[serde(default)]
    pub killer_name: String,
    #[serde(default)]
    pub killer_type: String,
    #[serde(default)]
    pub killer_side: String,
    #[serde(default)]
    pub victim_ucid: Option<String>,
    #[serde(default)]
    pub victim_type: String,
    #[serde(default)]
    pub victim_side: String,
    #[serde(default)]
    pub victim_category: Option<String>,
    #[serde(default)]
    pub weapon: Option<String>,
}

/// The most kills one post may carry; the plugin sends every few seconds.
pub(crate) const MAX_PER_POST: usize = 200;

/// How far apart the engine's record and DCS's event may be and still be
/// the same kill. Both are stamped on the same box, a few seconds apart at
/// most (the bot batches for five).
const MATCH_WINDOW_SECS: i64 = 30;

fn is_ucid(s: &str) -> bool {
    s.len() == 32 && s.bytes().all(|b| b.is_ascii_hexdigit())
}

/// Printable text, at most `max` characters.
fn clean(s: &str, max: usize) -> String {
    s.chars().filter(|c| !c.is_control()).take(max).collect::<String>().trim().to_string()
}

fn side(s: &str) -> String {
    match s.to_ascii_lowercase().as_str() {
        "red" => "Red",
        "blue" => "Blue",
        _ => "Neutral",
    }
    .to_string()
}

impl DcsKillIn {
    /// The kill as stored, or None when it can't be one: no player killer,
    /// no victim type. A time far from `now` is a bad clock: `now` stands in.
    pub(crate) fn check(self, now: DateTime<Utc>) -> Option<DcsKill> {
        if !is_ucid(&self.killer_ucid) {
            return None;
        }
        let victim_type = clean(&self.victim_type, 64);
        if victim_type.is_empty() {
            return None;
        }
        let time = Utc
            .timestamp_millis_opt(self.t)
            .single()
            .filter(|t| (*t - now).abs() <= Duration::hours(1))
            .unwrap_or(now);
        Some(DcsKill {
            time,
            killer_ucid: self.killer_ucid.to_ascii_lowercase(),
            killer_name: clean(&self.killer_name, 64),
            killer_type: clean(&self.killer_type, 64),
            killer_side: side(&self.killer_side),
            victim_ucid: self
                .victim_ucid
                .filter(|u| is_ucid(u))
                .map(|u| u.to_ascii_lowercase()),
            victim_type,
            victim_side: side(&self.victim_side),
            victim_category: self
                .victim_category
                .map(|c| clean(&c, 32))
                .filter(|c| !c.is_empty()),
            weapon: self.weapon.map(|w| clean(&w, 64)).filter(|w| !w.is_empty()),
        })
    }
}

/// The feed's category for a kill only DCS saw, from DCSServerBot's.
fn category(k: &DcsKill) -> &'static str {
    match k.victim_category.as_deref() {
        Some("Planes") => "AIRCRAFT",
        Some("Helicopters") => "HELO",
        Some("Ships") => "NAVAL",
        Some("Air Defence") => "AIR DEF",
        Some("Artillery") | Some("MissilesSS") => "ARTY",
        Some("Armor") => "ARMOR",
        Some("Unarmed") => "LOGISTICS",
        Some("Infantry") => "INFANTRY",
        // A player is always flying something.
        _ if k.victim_ucid.is_some() => "AIRCRAFT",
        _ => "GROUND",
    }
}

fn killer_json(k: &DcsKill, weapon: Option<&str>) -> Value {
    json!({
        "ucid": k.killer_ucid,
        "side": k.killer_side,
        "weapon": k.weapon.as_deref().or(weapon),
        "airframe": k.killer_type,
    })
}

fn row_time(row: &Value) -> Option<DateTime<Utc>> {
    row.get("time")?.as_str()?.parse::<DateTime<Utc>>().ok()
}

/// Lay DCS's kills over the feed rows `rows` (newest first, as `api_kills`
/// builds them) and keep the newest `limit`.
///
/// A row matches a DCS kill of the same victim type (and the same player,
/// when the victim is one) within `MATCH_WINDOW_SECS`; the nearest in time
/// wins and each DCS kill is used once. A matched row takes DCS's killer
/// and keeps its own weapon only where DCS named none. A DCS kill no row
/// matched becomes a row of its own, unless it is older than everything a
/// full page shows (it would be on a later page, which the feed doesn't
/// have).
pub(crate) fn merge(rows: Vec<Value>, kills: &[DcsKill], limit: usize) -> Vec<Value> {
    let full = rows.len() >= limit;
    let oldest = rows.iter().filter_map(row_time).min();
    let mut used = vec![false; kills.len()];
    let window = Duration::seconds(MATCH_WINDOW_SECS);
    let mut out: Vec<(DateTime<Utc>, Value)> = Vec::with_capacity(rows.len());
    for mut row in rows {
        let Some(t) = row_time(&row) else {
            out.push((DateTime::<Utc>::MIN_UTC, row));
            continue;
        };
        let typ =
            row.get("target_type").and_then(Value::as_str).unwrap_or("").to_string();
        let victim = row
            .pointer("/victim/ucid")
            .and_then(Value::as_str)
            .map(str::to_ascii_lowercase);
        let best = kills
            .iter()
            .enumerate()
            .filter(|(i, _)| !used[*i])
            .filter(|(_, k)| k.victim_type.eq_ignore_ascii_case(&typ))
            .filter(|(_, k)| victim.is_none() || k.victim_ucid == victim)
            .map(|(i, k)| (i, (k.time - t).abs()))
            .filter(|(_, d)| *d <= window)
            .min_by_key(|(_, d)| *d)
            .map(|(i, _)| i);
        if let Some(i) = best {
            used[i] = true;
            let weapon =
                row.pointer("/killer/weapon").and_then(Value::as_str).map(str::to_string);
            row["killer"] = killer_json(&kills[i], weapon.as_deref());
        }
        out.push((t, row));
    }
    for (k, _) in kills.iter().zip(&used).filter(|(_, u)| !**u) {
        if full && oldest.is_some_and(|o| k.time < o) {
            continue;
        }
        out.push((
            k.time,
            json!({
                "time": k.time.to_rfc3339(),
                "victim": { "ucid": k.victim_ucid, "side": k.victim_side },
                "killer": killer_json(k, None),
                "target_type": k.victim_type,
                "is_air": matches!(category(k), "AIRCRAFT" | "HELO"),
                "category": category(k),
            }),
        ));
    }
    out.sort_by_key(|a| std::cmp::Reverse(a.0));
    out.truncate(limit);
    out.into_iter().map(|(_, v)| v).collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    const PILOT: &str = "0123456789abcdef0123456789abcdef";

    fn t(secs: i64) -> DateTime<Utc> {
        Utc.timestamp_opt(1_760_000_000 + secs, 0).unwrap()
    }

    fn kill(at: i64, victim: &str, weapon: Option<&str>) -> DcsKill {
        DcsKill {
            time: t(at),
            killer_ucid: PILOT.into(),
            killer_name: "Shamansky".into(),
            killer_type: "FA-18C_hornet".into(),
            killer_side: "Blue".into(),
            victim_ucid: None,
            victim_type: victim.into(),
            victim_side: "Red".into(),
            victim_category: Some("Air Defence".into()),
            weapon: weapon.map(Into::into),
        }
    }

    fn row(at: i64, victim: &str, killer: Value) -> Value {
        json!({
            "time": t(at).to_rfc3339(),
            "victim": { "ucid": null, "side": "Red" },
            "killer": killer,
            "target_type": victim,
            "is_air": false,
            "category": "AIR DEF",
        })
    }

    #[test]
    fn a_kill_the_engine_missed_is_added() {
        // the JSOW strike: the engine recorded the AGM-88 kill, not the JSOW's
        let rows = vec![row(
            0,
            "Kub 1S91 str",
            json!({ "ucid": PILOT, "side": "Blue", "weapon": "AGM-88C", "airframe": "FA-18C_hornet" }),
        )];
        let kills = vec![
            kill(2, "Kub 1S91 str", Some("AGM-88C")),
            kill(300, "SA-11 Buk LN 9A310M1", Some("AGM-154A")),
        ];
        let out = merge(rows, &kills, 50);
        assert_eq!(out.len(), 2);
        assert_eq!(out[0]["target_type"], "SA-11 Buk LN 9A310M1");
        assert_eq!(out[0]["killer"]["weapon"], "AGM-154A");
        assert_eq!(out[0]["killer"]["ucid"], PILOT);
        assert_eq!(out[0]["category"], "AIR DEF");
        assert_eq!(out[1]["killer"]["weapon"], "AGM-88C");
    }

    #[test]
    fn a_matched_row_takes_the_dcs_killer() {
        // the engine's guess named nobody (or someone else); DCS knows
        let rows = vec![row(10, "SA-11 Buk LN 9A310M1", Value::Null)];
        let kills = vec![kill(14, "SA-11 Buk LN 9A310M1", Some("AGM-154A"))];
        let out = merge(rows, &kills, 50);
        assert_eq!(out.len(), 1, "the same kill, not a second row");
        assert_eq!(out[0]["killer"]["ucid"], PILOT);
        assert_eq!(out[0]["killer"]["weapon"], "AGM-154A");
    }

    #[test]
    fn a_row_keeps_its_weapon_when_dcs_names_none() {
        let rows = vec![row(
            10,
            "T-72B",
            json!({ "ucid": PILOT, "side": "Blue", "weapon": "Mk-82", "airframe": "FA-18C_hornet" }),
        )];
        let out = merge(rows, &[kill(11, "T-72B", None)], 50);
        assert_eq!(out[0]["killer"]["weapon"], "Mk-82");
    }

    #[test]
    fn each_dcs_kill_matches_one_row_only() {
        // two launchers of one type die together: two rows, two kills
        let rows = vec![
            row(10, "SA-11 Buk LN 9A310M1", Value::Null),
            row(11, "SA-11 Buk LN 9A310M1", Value::Null),
        ];
        let kills = vec![kill(12, "SA-11 Buk LN 9A310M1", Some("AGM-154A"))];
        let out = merge(rows, &kills, 50);
        assert_eq!(out.len(), 2);
        let named = out.iter().filter(|r| r["killer"]["ucid"] == PILOT).count();
        assert_eq!(named, 1);
    }

    #[test]
    fn far_apart_in_time_is_not_the_same_kill() {
        let rows = vec![row(0, "T-72B", Value::Null)];
        let out = merge(rows, &[kill(120, "T-72B", Some("Mk-82"))], 50);
        assert_eq!(out.len(), 2);
    }

    #[test]
    fn a_full_page_does_not_take_older_kills() {
        let rows: Vec<Value> =
            (0..3).map(|i| row(100 + i, "T-72B", Value::Null)).collect();
        let out = merge(rows, &[kill(0, "BMP-2", Some("Mk-82"))], 3);
        assert_eq!(out.len(), 3);
        assert!(out.iter().all(|r| r["target_type"] == "T-72B"));
    }

    #[test]
    fn checking_a_posted_kill() {
        let now = t(0);
        let ok = DcsKillIn {
            t: now.timestamp_millis(),
            killer_ucid: PILOT.to_uppercase(),
            killer_name: "Sham\u{7}ansky".into(),
            killer_type: "FA-18C_hornet".into(),
            killer_side: "blue".into(),
            victim_ucid: Some("not a ucid".into()),
            victim_type: "SA-11 Buk LN 9A310M1".into(),
            victim_side: "red".into(),
            victim_category: Some("Air Defence".into()),
            weapon: Some(String::new()),
        }
        .check(now)
        .unwrap();
        assert_eq!(ok.killer_ucid, PILOT);
        assert_eq!(ok.killer_name, "Shamansky");
        assert_eq!((ok.killer_side.as_str(), ok.victim_side.as_str()), ("Blue", "Red"));
        assert_eq!(ok.victim_ucid, None);
        assert_eq!(ok.weapon, None);
        // a bad clock: the server's time stands in
        let skewed = DcsKillIn {
            t: (now + Duration::days(3)).timestamp_millis(),
            killer_ucid: PILOT.into(),
            killer_name: String::new(),
            killer_type: String::new(),
            killer_side: String::new(),
            victim_ucid: None,
            victim_type: "T-72B".into(),
            victim_side: String::new(),
            victim_category: None,
            weapon: None,
        };
        assert_eq!(skewed.check(now).unwrap().time, now);
        // AI killers are not sent, and are refused if they are
        let ai = DcsKillIn {
            t: now.timestamp_millis(),
            killer_ucid: String::new(),
            killer_name: String::new(),
            killer_type: String::new(),
            killer_side: String::new(),
            victim_ucid: None,
            victim_type: "T-72B".into(),
            victim_side: String::new(),
            victim_category: None,
            weapon: None,
        };
        assert!(ai.check(now).is_none());
    }
}
