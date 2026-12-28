//! What is copied: for each tree, the columns its rows become.
//!
//! The columns are listed by hand, never "the whole record". A field added to
//! a stored type later stays out of Postgres until someone adds it here, and
//! what must never leave bfdb (`Pilot::token`, players' addresses, sessions)
//! has no line here at all.

use crate::{
    db::{
        Aggregates, CaptureId, CaptureRecord, CombatLogLine, DeployId, DeployRecord,
        KillId, Pilot, Round, RoundId, Scenario, Sortie, SortieId, StatsDb,
    },
    dcs_kills::DcsKill,
    routes::live::display_weapon,
};
use anyhow::{anyhow, Context, Result};
use bfprotocols::{
    cfg::Vehicle,
    shots::{Dead, Shot, Who},
    stats::EnId,
};
use chrono::prelude::*;
use dcso3::{coalition::Side, net::Ucid};
use serde_json::{json, Value};
use sha2::{Digest, Sha256};

/// One tree and the table it is copied to.
pub(crate) struct Table {
    pub(crate) name: &'static str,
    /// The tree's name in bfdb's database.
    pub(crate) tree: &'static str,
    /// Column names and types, as in the SQL files, in `project`'s order.
    pub(crate) cols: &'static [(&'static str, &'static str)],
    project: fn(&StatsDb, &[u8], &[u8]) -> Result<Vec<Value>>,
    /// The round a key belongs to; `None` for rows of no round.
    round: fn(&[u8]) -> Result<Option<i64>>,
}

/// A row as it goes to Postgres.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Row {
    /// Of the columns, to tell a stale copy from a current one.
    pub(crate) hash: i64,
    /// The whole row, `src_key` and `row_hash` included, as a JSON object.
    pub(crate) json: String,
}

/// Mixed into every hash. Raise it to have every row copied again after a
/// change here that the hash of the columns would not show.
const FORMAT: u8 = 1;

impl Table {
    pub(crate) fn row(&self, db: &StatsDb, key: &[u8], value: &[u8]) -> Result<Row> {
        let mut vals = (self.project)(db, key, value)?;
        debug_assert_eq!(vals.len(), self.cols.len(), "{}", self.name);
        vals.iter_mut().for_each(clean);
        let mut h = Sha256::new();
        h.update([FORMAT]);
        h.update(serde_json::to_vec(&vals)?);
        let hash = i64::from_be_bytes(h.finalize()[..8].try_into()?);
        let mut row = serde_json::Map::new();
        row.insert("src_key".into(), bytea(key).into());
        row.insert("row_hash".into(), hash.into());
        for ((name, _), v) in self.cols.iter().zip(vals) {
            row.insert((*name).into(), v);
        }
        Ok(Row { hash, json: Value::Object(row).to_string() })
    }

    pub(crate) fn round_of(&self, key: &[u8]) -> Result<Option<i64>> {
        (self.round)(key)
    }

    /// Whether the table has a `round_id` to count rows by.
    pub(crate) fn has_round(&self) -> bool {
        self.cols.iter().any(|(n, _)| *n == "round_id")
    }
}

/// Postgres's text form of a `bytea`.
fn bytea(b: &[u8]) -> String {
    use std::fmt::Write;
    let mut s = String::with_capacity(2 + b.len() * 2);
    s.push_str("\\x");
    for x in b {
        let _ = write!(s, "{x:02x}");
    }
    s
}

/// Postgres text cannot hold a NUL, and one would fail the row.
fn clean(v: &mut Value) {
    match v {
        Value::String(s) if s.contains('\0') => *s = s.replace('\0', "\u{fffd}"),
        Value::Array(a) => a.iter_mut().for_each(clean),
        Value::Object(o) => o.values_mut().for_each(clean),
        _ => (),
    }
}

/// bfdb's ids are unsigned, Postgres's `bigint` is not. One that does not fit
/// is an error for its row, never a wrapped number.
fn id(v: u64) -> Result<Value> {
    Ok(json!(i64::try_from(v).map_err(|_| anyhow!("id {v} does not fit a bigint"))?))
}

fn round_id(r: RoundId) -> Result<Option<i64>> {
    Ok(Some(i64::try_from(r.0).context("round id")?))
}

fn side(s: &Side) -> &'static str {
    match s {
        Side::Blue => "blue",
        Side::Red => "red",
        Side::Neutral => "neutral",
    }
}

/// A side kept as text ("Red", "blue", "neutrals"), as `side` spells it.
fn side_text(s: &str) -> String {
    let s = s.to_ascii_lowercase();
    if s == "neutrals" {
        "neutral".into()
    } else {
        s
    }
}

fn time(t: DateTime<Utc>) -> Value {
    json!(t.to_rfc3339())
}

fn counters(a: &Aggregates) -> [Value; 12] {
    [
        json!(a.air_kills),
        json!(a.ground_kills),
        json!(a.captures),
        json!(a.repairs),
        json!(a.supply_transfers),
        json!(a.troops),
        json!(a.farps),
        json!(a.deploys),
        json!(a.actions),
        json!(a.deaths),
        json!(a.hours),
        json!(a.donated_points),
    ]
}

/// Who a shot's kill is credited to, as `record_kill` keys it.
fn credited(w: &Who) -> EnId {
    match w {
        Who::AI { ucid: None, uid, .. } => EnId::Unit(*uid),
        Who::Player { ucid, .. } | Who::AI { ucid: Some(ucid), .. } => {
            EnId::Player(*ucid)
        }
    }
}

/// The last shot of `shots` that hit, else the last one.
fn last_hit<'a>(
    shots: impl DoubleEndedIterator<Item = &'a Shot> + Clone,
) -> Option<&'a Shot> {
    shots.clone().filter(|s| s.hit).max_by_key(|s| s.time).or_else(|| shots.last())
}

fn kill(db: &StatsDb, k: &[u8], v: &[u8]) -> Result<Vec<Value>> {
    let (shooter, round, kid): (EnId, RoundId, KillId) = yats::decode_plain(k)?;
    let dead: Dead = yats::deserialize(v)?;
    let own = dead.shots.iter().filter(|s| credited(&s.shooter) == shooter);
    let shot = last_hit(own.clone());
    // A cluster bomb's bomblets hit with no name: take the newest weapon the
    // same shooter did name, as the kill feed does.
    let weapon =
        shot.and_then(|s| display_weapon(s.weapon_name.as_ref())).or_else(|| {
            own.filter_map(|s| Some((s.time, display_weapon(s.weapon_name.as_ref())?)))
                .max_by_key(|(t, _)| *t)
                .map(|(_, w)| w)
        });
    let finished =
        last_hit(dead.shots.iter()).is_some_and(|s| credited(&s.shooter) == shooter);
    let (ucid, unit) = match shooter {
        EnId::Player(u) => (Some(u.to_string()), None),
        EnId::Unit(u) => (None, Some(u.inner())),
    };
    Ok(vec![
        id(round.0)?,
        id(kid.0)?,
        time(dead.time),
        json!(ucid),
        json!(unit),
        json!(shot.map(|s| side(s.shooter.side()))),
        json!(shot.and_then(|s| s.shooter_typ.as_ref()).map(|t| t.to_string())),
        json!(weapon),
        json!(finished),
        json!(dead.victim.ucid().map(|u| u.to_string())),
        json!(side(dead.victim.side())),
        json!(dead.shots.first().map(|s| s.target_typ.to_string())),
        json!(db.victim_is_air(round, &dead.victim)?),
        serde_json::to_value(&dead)?,
    ])
}

/// `"<round>:<unix nanos>"`, see `db::combat_log_key`.
fn combat_log_key(k: &[u8]) -> Result<(RoundId, DateTime<Utc>)> {
    let k: String = yats::decode_plain(k)?;
    let (round, nanos) =
        k.split_once(':').ok_or_else(|| anyhow!("odd combat log key {k:?}"))?;
    let nanos = nanos.parse::<i64>().context("combat log key's time")?;
    Ok((round.parse()?, DateTime::from_timestamp_nanos(nanos)))
}

const COUNTERS: [(&str, &str); 12] = [
    ("air_kills", "bigint"),
    ("ground_kills", "bigint"),
    ("captures", "bigint"),
    ("repairs", "bigint"),
    ("supply_transfers", "bigint"),
    ("troops", "bigint"),
    ("farps", "bigint"),
    ("deploys", "bigint"),
    ("actions", "bigint"),
    ("deaths", "bigint"),
    ("hours", "real"),
    ("donated_points", "bigint"),
];

/// `first` followed by the counters, as a constant.
const fn with_counters<const N: usize, const M: usize>(
    first: [(&'static str, &'static str); N],
) -> [(&'static str, &'static str); M] {
    let mut out = [("", ""); M];
    let mut i = 0;
    while i < M {
        out[i] = if i < N { first[i] } else { COUNTERS[i - N] };
        i += 1;
    }
    out
}

const PILOT_ROUND_COLS: [(&str, &str); 15] =
    with_counters([("ucid", "text"), ("vehicle", "text"), ("round_id", "bigint")]);
const PILOT_COLS: [(&str, &str); 14] =
    with_counters([("ucid", "text"), ("names", "text[]")]);

/// Every table, in the order they are reconciled: the small ones a report
/// joins to first.
pub(crate) static TABLES: &[Table] = &[
    Table {
        name: "rounds",
        tree: "round",
        cols: &[
            ("round_id", "bigint"),
            ("scenario", "text"),
            ("started", "timestamptz"),
            ("ended", "timestamptz"),
            ("winner", "text"),
        ],
        project: |_, k, v| {
            let (scenario, rid): (Scenario, RoundId) = yats::decode_plain(k)?;
            let r: Round = yats::deserialize(v)?;
            Ok(vec![
                id(rid.0)?,
                json!(scenario.to_string()),
                time(r.start),
                json!(r.end.map(time)),
                json!(r.winner.as_ref().map(side)),
            ])
        },
        round: |k| round_id(yats::decode_plain::<(Scenario, RoundId)>(k)?.1),
    },
    Table {
        name: "round_instances",
        tree: "round_instance",
        cols: &[("round_id", "bigint"), ("instance", "text")],
        project: |_, k, v| {
            let rid: RoundId = yats::decode_plain(k)?;
            Ok(vec![id(rid.0)?, json!(yats::deserialize::<String>(v)?)])
        },
        round: |k| round_id(yats::decode_plain(k)?),
    },
    Table {
        name: "round_names",
        tree: "round_names",
        cols: &[("round_id", "bigint"), ("name", "text")],
        project: |_, k, v| {
            let rid: RoundId = yats::decode_plain(k)?;
            Ok(vec![id(rid.0)?, json!(yats::deserialize::<String>(v)?)])
        },
        round: |k| round_id(yats::decode_plain(k)?),
    },
    Table {
        name: "pilots",
        tree: "pilots",
        cols: &PILOT_COLS,
        project: |_, k, v| {
            let ucid: Ucid = yats::decode_plain(k)?;
            // `token` signs the pilot in: it stays in bfdb.
            let Pilot { name, total, token: _ } = yats::deserialize(v)?;
            let names: Vec<String> = name.iter().map(|n| n.to_string()).collect();
            let mut row = vec![json!(ucid.to_string()), json!(names)];
            row.extend(counters(&total));
            Ok(row)
        },
        round: |_| Ok(None),
    },
    Table {
        name: "pilot_rounds",
        tree: "aggregates",
        cols: &PILOT_ROUND_COLS,
        project: |_, k, v| {
            let (ucid, vehicle, rid): (Ucid, Vehicle, RoundId) = yats::decode_plain(k)?;
            let mut row =
                vec![json!(ucid.to_string()), json!(vehicle.0.to_string()), id(rid.0)?];
            row.extend(counters(&yats::deserialize(v)?));
            Ok(row)
        },
        round: |k| round_id(yats::decode_plain::<(Ucid, Vehicle, RoundId)>(k)?.2),
    },
    Table {
        name: "sorties",
        tree: "sortie",
        cols: &[
            ("ucid", "text"),
            ("round_id", "bigint"),
            ("sortie_id", "bigint"),
            ("vehicle", "text"),
            ("takeoff", "timestamptz"),
            ("land", "timestamptz"),
        ],
        project: |_, k, v| {
            let (ucid, rid, sid): (Ucid, RoundId, SortieId) = yats::decode_plain(k)?;
            let s: Sortie = yats::deserialize(v)?;
            Ok(vec![
                json!(ucid.to_string()),
                id(rid.0)?,
                id(sid.0)?,
                json!(s.vehicle.0.to_string()),
                time(s.takeoff),
                json!(s.land.map(time)),
            ])
        },
        round: |k| round_id(yats::decode_plain::<(Ucid, RoundId, SortieId)>(k)?.1),
    },
    Table {
        name: "captures",
        tree: "captures",
        cols: &[
            ("round_id", "bigint"),
            ("capture_id", "bigint"),
            ("at", "timestamptz"),
            ("objective", "text"),
            ("side", "text"),
            ("by_ucids", "text[]"),
        ],
        project: |_, k, v| {
            let (rid, cid): (RoundId, CaptureId) = yats::decode_plain(k)?;
            let c: CaptureRecord = yats::deserialize(v)?;
            // Old records name the "no player" ucid for AI troops; see
            // `StatsDb::recent_captures`.
            let by: Vec<String> =
                c.by.iter()
                    .filter(|u| **u != Ucid::default())
                    .map(|u| u.to_string())
                    .collect();
            Ok(vec![
                id(rid.0)?,
                id(cid.0)?,
                time(c.time),
                json!(c.objective_name),
                json!(side(&c.side)),
                json!(by),
            ])
        },
        round: |k| round_id(yats::decode_plain::<(RoundId, CaptureId)>(k)?.0),
    },
    Table {
        name: "deploys",
        tree: "deploys",
        cols: &[
            ("ucid", "text"),
            ("round_id", "bigint"),
            ("deploy_id", "bigint"),
            ("at", "timestamptz"),
            ("deployable", "text"),
            ("aircraft", "text"),
            ("method", "text"),
        ],
        project: |_, k, v| {
            let (ucid, rid, did): (Ucid, RoundId, DeployId) = yats::decode_plain(k)?;
            let d: DeployRecord = yats::deserialize(v)?;
            Ok(vec![
                json!(ucid.to_string()),
                id(rid.0)?,
                id(did.0)?,
                time(d.time),
                json!(d.deployable),
                json!(d.aircraft),
                json!(d.method),
            ])
        },
        round: |k| round_id(yats::decode_plain::<(Ucid, RoundId, DeployId)>(k)?.1),
    },
    Table {
        name: "kill_credits",
        tree: "kills",
        cols: &[
            ("round_id", "bigint"),
            ("kill_id", "bigint"),
            ("at", "timestamptz"),
            ("shooter_ucid", "text"),
            ("shooter_unit", "bigint"),
            ("shooter_side", "text"),
            ("shooter_type", "text"),
            ("weapon", "text"),
            ("finished", "boolean"),
            ("victim_ucid", "text"),
            ("victim_side", "text"),
            ("victim_type", "text"),
            ("victim_air", "boolean"),
            ("dead", "jsonb"),
        ],
        project: kill,
        round: |k| round_id(yats::decode_plain::<(EnId, RoundId, KillId)>(k)?.1),
    },
    Table {
        name: "dcs_kills",
        tree: "dcs_kills",
        cols: &[
            ("round_id", "bigint"),
            ("at", "timestamptz"),
            ("killer_ucid", "text"),
            ("killer_type", "text"),
            ("killer_side", "text"),
            ("victim_ucid", "text"),
            ("victim_type", "text"),
            ("victim_side", "text"),
            ("victim_category", "text"),
            ("weapon", "text"),
        ],
        project: |_, k, v| {
            let (rid, _): (RoundId, i64) = yats::decode_plain(k)?;
            let d: DcsKill = serde_json::from_str(&yats::deserialize::<String>(v)?)?;
            Ok(vec![
                id(rid.0)?,
                time(d.time),
                json!(d.killer_ucid),
                json!(d.killer_type),
                json!(side_text(&d.killer_side)),
                json!(d.victim_ucid),
                json!(d.victim_type),
                json!(side_text(&d.victim_side)),
                json!(d.victim_category),
                json!(d.weapon),
            ])
        },
        round: |k| round_id(yats::decode_plain::<(RoundId, i64)>(k)?.0),
    },
    Table {
        name: "combat_log",
        tree: "combat_log",
        cols: &[
            ("round_id", "bigint"),
            ("at", "timestamptz"),
            ("side", "text"),
            ("kind", "text"),
            ("text", "text"),
            ("pos", "double precision[]"),
            ("formation", "bigint"),
        ],
        project: |_, k, v| {
            let (rid, at) = combat_log_key(k)?;
            let l: CombatLogLine =
                serde_json::from_str(&yats::deserialize::<String>(v)?)?;
            Ok(vec![
                id(rid.0)?,
                time(at),
                json!(side_text(&l.side)),
                json!(l.kind),
                json!(l.text),
                json!(l.pos),
                json!(l.formation),
            ])
        },
        round: |k| round_id(combat_log_key(k)?.0),
    },
];

#[cfg(test)]
mod tests {
    use super::*;

    /// The column lists here and in the SQL file are written twice; a table
    /// or column in one and not the other would fail on the server only.
    #[test]
    fn columns_match_the_sql() {
        let sql = include_str!("001_tables.sql");
        let mut in_sql = vec![];
        for t in sql.split("CREATE TABLE ").skip(1) {
            let (name, rest) = t.split_once(" (").unwrap();
            let body = rest.split_once("\n);").unwrap().0;
            let cols: Vec<(String, String)> = body
                .lines()
                .map(|l| l.trim().trim_end_matches(','))
                .filter(|l| !l.is_empty())
                .map(|l| {
                    let (n, ty) = l.split_once(' ').unwrap();
                    let ty = ty.trim().trim_end_matches("NOT NULL").trim_end();
                    (n.to_string(), ty.to_string())
                })
                .collect();
            in_sql.push((name.to_string(), cols));
        }
        in_sql.sort();
        let mut here: Vec<_> = TABLES
            .iter()
            .map(|t| {
                let mut cols = vec![
                    ("src_key".to_string(), "bytea PRIMARY KEY".to_string()),
                    ("row_hash".into(), "bigint".into()),
                ];
                cols.extend(t.cols.iter().map(|(n, ty)| (n.to_string(), ty.to_string())));
                (t.name.to_string(), cols)
            })
            .collect();
        here.sort();
        assert_eq!(here, in_sql);
    }

    #[test]
    fn values_postgres_would_refuse_are_made_safe() {
        let mut v = json!({"a": ["x\0y"], "b": "ok"});
        clean(&mut v);
        assert_eq!(v, json!({"a": ["x\u{fffd}y"], "b": "ok"}));
        assert!(id(u64::MAX).is_err());
        assert_eq!(id(i64::MAX as u64).unwrap(), json!(i64::MAX));
        assert_eq!(bytea(&[0, 0xab]), "\\x00ab");
        assert_eq!([side_text("Red"), side_text("neutrals")], ["red", "neutral"]);
    }
}
