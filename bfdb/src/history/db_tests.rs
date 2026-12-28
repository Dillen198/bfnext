//! The Postgres copy against a real Postgres. A child module of `db` (see the
//! `#[path]` there), so it can write the trees as bfdb does.
//!
//! They are ignored unless asked for, so `cargo test --workspace` needs no
//! service. To run them, name a server and a role that may create databases;
//! each test makes its own and drops it:
//!
//! ```text
//! BFDB_TEST_PG_DSN=postgresql://postgres:...@127.0.0.1:5432/postgres
//! cargo test -p bfdb history_pg -- --ignored
//! ```

use super::{storage_tests::*, *};
use crate::{
    dcs_kills::DcsKill,
    history::testing::{Copier, TABLES},
    storage::Backend,
};
use tokio_postgres::NoTls;

/// A database of the test's own.
struct Pg {
    admin: tokio_postgres::Client,
    name: std::string::String,
    dsn: std::string::String,
}

impl Pg {
    async fn new() -> Self {
        let dsn = std::env::var("BFDB_TEST_PG_DSN").expect("BFDB_TEST_PG_DSN");
        let (admin, conn) = tokio_postgres::connect(&dsn, NoTls).await.unwrap();
        tokio::spawn(conn);
        let name = format!("bfdb_history_test_{}", Uuid::new_v4().simple());
        admin.batch_execute(&format!("CREATE DATABASE {name}")).await.unwrap();
        let (server, _) = dsn.rsplit_once('/').unwrap();
        Self { admin, dsn: format!("{server}/{name}"), name }
    }

    async fn done(self) {
        self.admin
            .batch_execute(&format!("DROP DATABASE {} WITH (FORCE)", self.name))
            .await
            .unwrap();
    }
}

/// `drive`, plus the trees it leaves empty: every copied tree has a row.
fn full(db: &StatsDb) -> RoundId {
    drive(db);
    let rid = db.all_rounds().unwrap()[0].1;
    db.round_names.insert(&rid, &"Opening night".into()).unwrap();
    db.pilots
        .with_pilot(ucid(1), |p| p.token.push(Uuid::from_u128(SECRET_TOKEN)))
        .unwrap();
    let did = DeployId::new(&db.db).unwrap();
    db.deploys
        .insert(
            &(ucid(1), rid, did),
            &DeployRecord {
                time: t(9),
                by: ucid(1),
                deployable: "Hawk".into(),
                aircraft: None,
                method: Some("air drop".into()),
            },
        )
        .unwrap();
    for (i, side) in ["Blue", "Red"].iter().enumerate() {
        log_line(db, rid, 1_760_000_000_000_000_000 + i as i64, side, "SAM \"Hawk\" up");
    }
    db.dcs_kills
        .insert(
            &(rid, t(8).timestamp_micros()),
            &serde_json::to_string(&DcsKill {
                time: t(8),
                killer_ucid: ucid(1).to_string(),
                killer_name: "Alpha".into(),
                killer_type: "F-16C_50".into(),
                killer_side: "Blue".into(),
                victim_ucid: None,
                victim_type: "MiG-29S".into(),
                victim_side: "Red".into(),
                victim_category: Some("Planes".into()),
                weapon: Some("AIM-120C".into()),
            })
            .unwrap(),
        )
        .unwrap();
    rid
}

const SECRET_TOKEN: u128 = 0xdead_beef_dead_beef_dead_beef_dead_beef;

fn log_line(db: &StatsDb, rid: RoundId, nanos: i64, side: &str, text: &str) {
    let line = CombatLogLine {
        at: nanos / 1_000_000_000,
        side: side.into(),
        kind: "deploy".into(),
        text: text.into(),
        pos: Some([41.5, -42.25]),
        formation: None,
    };
    db.combat_log
        .insert(&combat_log_key(rid, nanos), &serde_json::to_string(&line).unwrap())
        .unwrap();
}

/// Everything in every table, as text.
async fn dump(c: &Copier) -> Vec<(&'static str, Vec<std::string::String>)> {
    let mut out = vec![];
    for t in TABLES {
        let sql = format!("SELECT to_jsonb(x)::text FROM {} x ORDER BY src_key", t.name);
        let rows = c.client.query(&sql, &[]).await.unwrap();
        out.push((t.name, rows.iter().map(|r| r.get(0)).collect()));
    }
    out
}

async fn count(c: &Copier, from: &str) -> i64 {
    let sql = format!("SELECT count(*) FROM {from}");
    c.client.query_one(&sql, &[]).await.unwrap().get(0)
}

/// Compare everything and insist both sides agree. Returns how many rows it
/// had to fix.
async fn compare(c: &mut Copier) -> u64 {
    c.compare(true).await.unwrap();
    let r = c.report();
    assert!(r.matches, "{r:#?}");
    c.fixed()
}

/// The import: a database with history already in it, on both engines.
#[tokio::test(flavor = "multi_thread")]
#[ignore = "needs BFDB_TEST_PG_DSN"]
async fn history_pg_imports_what_is_already_there() {
    let dir = scratch("history-import");
    let mut dumps = vec![];
    for backend in [Backend::Sled, Backend::Redb] {
        let pg = Pg::new().await;
        let db = open_quiet(&dir.join(format!("db-{backend}")), backend);
        full(&db);
        let mut c = Copier::start(db.clone(), &pg.dsn, 1000).await;
        assert_eq!(c.waiting().0, 0, "written before anyone listened");
        assert!(compare(&mut c).await > 0);
        let r = c.report();
        assert!(r.tables.iter().all(|t| t.postgres > 0 && t.refused == 0), "{r:#?}");
        assert_eq!(compare(&mut c).await, 0, "the second compare has nothing to fix");

        let k = c
            .client
            .query_one(
                "SELECT shooter_ucid, shooter_side, shooter_type, weapon, finished, \
                        victim_ucid, victim_side, victim_type, victim_air, dead::text, \
                        extract(epoch FROM at)::bigint \
                 FROM kill_credits",
                &[],
            )
            .await
            .unwrap();
        let s = |i: usize| k.get::<_, Option<std::string::String>>(i);
        assert_eq!(s(0), Some(ucid(1).to_string()));
        assert_eq!(s(1).as_deref(), Some("blue"));
        assert_eq!(s(2).as_deref(), Some("F-16C_50"));
        assert_eq!(s(3).as_deref(), Some("AIM-120C"));
        assert!(k.get::<_, bool>(4));
        assert_eq!((s(5), s(6).as_deref()), (None, Some("red")));
        assert_eq!(s(7).as_deref(), Some("MiG-29S"));
        assert_eq!(k.get::<_, i64>(10), t(8).timestamp());
        // `dead` gives back exactly the record bfdb holds
        let stored = db.kills.iter().next().unwrap().unwrap().1;
        let back: Dead = serde_json::from_str(&s(9).unwrap()).unwrap();
        assert_eq!(format!("{back:?}"), format!("{stored:?}"));
        assert_eq!(count(&c, "kills").await, 1);
        assert_eq!(count(&c, "sorties WHERE land > takeoff").await, 1);
        assert_eq!(count(&c, "captures WHERE by_ucids @> ARRAY[(SELECT shooter_ucid FROM kill_credits)]").await, 1);
        assert_eq!(
            count(&c, "combat_log WHERE side = 'red' AND pos[2] = -42.25").await,
            1
        );
        assert_eq!(count(&c, "rounds WHERE winner = 'blue'").await, 1);
        assert_eq!(
            count(
                &c,
                "pilots WHERE names = ARRAY['Alpha'] AND air_kills + ground_kills = 1"
            )
            .await,
            1
        );

        let all = dump(&c).await;
        let text = format!("{all:?}").to_lowercase().replace('-', "");
        for secret in ["deadbeef", "192.0.2.1", "discord", "token"] {
            assert!(!text.contains(secret), "{secret} reached Postgres");
        }
        dumps.push(all);
        drop(c);
        pg.done().await;
    }
    assert_eq!(dumps[0], dumps[1], "both engines give the same rows");
    let _ = std::fs::remove_dir_all(&dir);
}

/// Everything bfdb does to a round once it is stored.
#[tokio::test(flavor = "multi_thread")]
#[ignore = "needs BFDB_TEST_PG_DSN"]
async fn history_pg_follows_changes_merges_deletes_and_resets() {
    let dir = scratch("history-follow");
    let pg = Pg::new().await;
    let db = open_quiet(&dir.join("db"), Backend::Sled);
    let mut c = Copier::start(db.clone(), &pg.dsn, 1000).await;
    // written live: no compare needed
    let r1 = full(&db);
    assert!(c.waiting().0 > 0);
    c.flush().await.unwrap();
    assert_eq!(c.waiting(), (0, 0, 0));
    assert_eq!(compare(&mut c).await, 0, "the live copy alone was complete");

    db.pilots.with_pilot(ucid(1), |p| p.total.air_kills = 41).unwrap();
    c.flush().await.unwrap();
    assert_eq!(count(&c, "pilots WHERE air_kills = 41").await, 1);

    drive_again(&db);
    c.flush().await.unwrap();
    assert_eq!(count(&c, "rounds").await, 2);
    let r2 =
        *db.all_rounds().unwrap().iter().map(|(_, r, _)| r).find(|r| **r != r1).unwrap();
    let keep = db.merge_round_into(r2, r1).unwrap();
    c.flush().await.unwrap();
    assert_eq!(compare(&mut c).await, 0, "a merge");
    assert_eq!(count(&c, "rounds").await, 1);
    assert_eq!(count(&c, &format!("kill_credits WHERE round_id = {}", keep.0)).await, 2);

    db.delete_round(keep).unwrap();
    c.flush().await.unwrap();
    assert_eq!(compare(&mut c).await, 0, "a deleted round");
    assert_eq!(count(&c, "kill_credits").await, 0);

    drive_again(&db);
    c.flush().await.unwrap();
    db.wipe_stats_derived_trees().unwrap();
    assert!(c.waiting().1 > 0, "a cleared tree asks for a compare");
    c.compare(false).await.unwrap();
    assert!(c.report().matches);
    assert_eq!(count(&c, "sorties").await + count(&c, "pilots").await, 0);
    // and it fills up again
    full(&db);
    c.flush().await.unwrap();
    assert_eq!(compare(&mut c).await, 0);
    assert!(count(&c, "kill_credits").await > 0);
    drop(c);
    pg.done().await;
    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread")]
#[ignore = "needs BFDB_TEST_PG_DSN"]
async fn history_pg_survives_outages_and_a_wiped_database() {
    let dir = scratch("history-outage");
    let pg = Pg::new().await;
    let db = open_quiet(&dir.join("db"), Backend::Sled);
    let mut c = Copier::start(db.clone(), &pg.dsn, 1000).await;
    full(&db);
    let waiting = c.waiting().0;
    pg.admin
        .execute(
            "SELECT pg_terminate_backend(pid) FROM pg_stat_activity WHERE datname = $1",
            &[&pg.name],
        )
        .await
        .unwrap();
    assert!(c.flush().await.is_err());
    assert_eq!(c.waiting().0, waiting, "nothing is lost while it is away");
    c.reconnect().await;
    c.flush().await.unwrap();
    assert_eq!(compare(&mut c).await, 0);

    // more than it will remember: a compare instead
    let mut small = Copier::start(open_other(&dir), &pg.dsn, 3).await;
    small.compare(true).await.unwrap();
    drop(small);
    assert!(compare(&mut c).await > 0, "another bfdb's rows are put right");

    // someone changes and deletes rows by hand
    c.client
        .batch_execute(
            "UPDATE pilots SET row_hash = 0, air_kills = 999; DELETE FROM sorties; \
             DROP TABLE history_schema_version",
        )
        .await
        .unwrap();
    assert!(c.migrate().await.is_err(), "tables it does not know are not touched");
    c.client
        .batch_execute("DROP SCHEMA public CASCADE; CREATE SCHEMA public")
        .await
        .unwrap();
    assert!(c.migrate().await.unwrap(), "a wiped database starts over");
    assert!(!c.migrate().await.unwrap());
    assert!(compare(&mut c).await > 0);
    assert_eq!(compare(&mut c).await, 0);

    // a newer bfdb's tables are left alone
    c.client
        .batch_execute("INSERT INTO history_schema_version VALUES (99)")
        .await
        .unwrap();
    let e = format!("{:#}", c.migrate().await.unwrap_err());
    assert!(e.contains("newer bfdb"), "{e}");
    drop(c);
    pg.done().await;
    let _ = std::fs::remove_dir_all(&dir);
}

fn open_other(dir: &Path) -> StatsDb {
    let db = open_quiet(&dir.join("other"), Backend::Redb);
    drive(&db);
    db
}

#[tokio::test(flavor = "multi_thread")]
#[ignore = "needs BFDB_TEST_PG_DSN"]
async fn history_pg_too_many_changes_become_a_compare() {
    let dir = scratch("history-overflow");
    let pg = Pg::new().await;
    let db = open_quiet(&dir.join("db"), Backend::Sled);
    let mut c = Copier::start(db.clone(), &pg.dsn, 3).await;
    full(&db);
    let (keys, tables, overflows) = c.waiting();
    assert!(keys <= 3 && tables == TABLES.len() && overflows > 0);
    c.flush().await.unwrap();
    c.compare(false).await.unwrap();
    assert!(c.report().matches);
    assert_eq!(compare(&mut c).await, 0);
    drop(c);
    pg.done().await;
    let _ = std::fs::remove_dir_all(&dir);
}

/// One bad row costs one row: the rest of its batch still goes over, and it
/// is counted, not hidden.
#[tokio::test(flavor = "multi_thread")]
#[ignore = "needs BFDB_TEST_PG_DSN"]
async fn history_pg_sets_aside_only_the_rows_it_cannot_copy() {
    let dir = scratch("history-bad-rows");
    let pg = Pg::new().await;
    let db = open_quiet(&dir.join("db"), Backend::Sled);
    let rid = full(&db);
    for i in 0..500 {
        log_line(&db, rid, 1_760_000_100_000_000_000 + i, "Blue", "ok");
    }
    // Postgres has no NUL in text: replaced
    log_line(&db, rid, 1_760_000_200_000_000_000, "Blue", "a\0b");
    // not a combat log line at all: refused by us
    db.combat_log
        .insert(&combat_log_key(rid, 1_760_000_100_000_000_100), &"garbage".into())
        .unwrap();
    // a time and an id out of its range: refused by it, and by us
    let far = Round { start: DateTime::<Utc>::MAX_UTC, end: None, winner: None };
    db.round.insert(&(Scenario::from("far"), RoundId(7)), &far).unwrap();
    let big = Round { start: t(0), end: None, winner: None };
    db.round.insert(&(Scenario::from("big"), RoundId(1 << 63)), &big).unwrap();

    let mut c = Copier::start(db.clone(), &pg.dsn, 1000).await;
    compare(&mut c).await;
    let refused: Vec<_> = c
        .report()
        .tables
        .iter()
        .filter(|t| t.refused > 0)
        .map(|t| (t.table, t.refused))
        .collect();
    assert_eq!(refused, [("rounds", 2), ("combat_log", 1)]);
    assert_eq!(count(&c, "combat_log").await, 2 + 500 - 1 + 1);
    assert_eq!(count(&c, "combat_log WHERE text = 'a\u{fffd}b'").await, 1);
    assert_eq!(compare(&mut c).await, 0, "bad rows are not tried again");
    assert_eq!(c.status()["rows_refused"], 3);
    // fixed in bfdb, it is copied like any other
    log_line(&db, rid, 1_760_000_100_000_000_100, "Blue", "mended");
    c.flush().await.unwrap();
    assert_eq!(c.status()["rows_refused"], 2);
    assert_eq!(compare(&mut c).await, 0);
    drop(c);
    pg.done().await;
    let _ = std::fs::remove_dir_all(&dir);
}

#[tokio::test(flavor = "multi_thread")]
#[ignore = "needs BFDB_TEST_PG_DSN"]
async fn history_pg_never_takes_over_a_database_in_use() {
    let dir = scratch("history-in-use");
    let pg = Pg::new().await;
    let db = open_quiet(&dir.join("db"), Backend::Sled);
    let mut c = Copier::start(db, &pg.dsn, 10).await;
    c.client
        .batch_execute(
            "DROP SCHEMA public CASCADE; CREATE SCHEMA public; \
             CREATE TABLE players (ucid text)",
        )
        .await
        .unwrap();
    let e = format!("{:#}", c.migrate().await.unwrap_err());
    assert!(e.contains("empty database of its own"), "{e}");
    assert_eq!(count(&c, "pg_tables WHERE schemaname = 'public'").await, 1);
    drop(c);
    pg.done().await;
    let _ = std::fs::remove_dir_all(&dir);
}

/// More rows than one page of either side, there and back, through the real
/// loop, with a write in the middle of it. Prints how long the copy took.
#[tokio::test(flavor = "multi_thread")]
#[ignore = "needs BFDB_TEST_PG_DSN"]
async fn history_pg_the_running_task_copies_a_big_round() {
    const KILLS: u64 = 12_345;
    let dir = scratch("history-volume");
    let pg = Pg::new().await;
    let db = open_quiet(&dir.join("db"), Backend::Sled);
    let rid = full(&db);
    for i in 0..KILLS {
        let u = ucid((i % 90) as u8);
        db.kills
            .insert(&(EnId::Player(u), rid, KillId(1 << 40 | i)), &dead(t(i as i64), u))
            .unwrap();
    }
    let mut c = Copier::start(db.clone(), &pg.dsn, 1000).await;
    let task = c.run_loop();
    let started = std::time::Instant::now();
    let until = |want: i64| {
        let c = &c;
        async move {
            while count(c, "kill_credits").await != want {
                assert!(started.elapsed() < Duration::from_secs(60), "{}", c.status());
                tokio::time::sleep(Duration::from_millis(100)).await;
            }
        }
    };
    db.kills
        .insert(&(EnId::Player(ucid(1)), rid, KillId(5)), &dead(t(1), ucid(1)))
        .unwrap();
    until(KILLS as i64 + 2).await;
    println!("{KILLS} kills copied in {:?}", started.elapsed());
    db.kills.clear().unwrap();
    until(0).await;
    assert_eq!(c.status()["connected"], true);
    task.abort();
    let _ = task.await;
    assert_eq!(compare(&mut c).await, 0);
    drop(c);
    pg.done().await;
    let _ = std::fs::remove_dir_all(&dir);
}
