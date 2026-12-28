//! A copy of bfdb's history in Postgres, for SQL and for lookups the trees
//! have no index for. The plan is `docs/plans/postgres-history.md`; setting it
//! up is `deploy/postgres-history.md`.
//!
//! bfdb's own database stays the one that counts. The trees listed in
//! `project::TABLES` report every write (`yats::Db::watch`) to an in-memory
//! set, and one task here sends the changed rows on every two seconds. It
//! compares everything after start-up and once a day, which is also how the
//! existing history gets there in the first place.
//!
//! Nothing in bfdb waits for Postgres or needs it. While it is away changed
//! keys collect in the set; if it never comes back they are dropped again at
//! `copy::MAX_WAITING`.

mod copy;
mod project;
mod reconcile;
mod schema;

use crate::db::StatsDb;
use anyhow::{bail, Context, Result};
use chrono::{DateTime, Utc};
use copy::{Change, Dirty, Source};
use project::TABLES;
use reconcile::{Fixed, Report};
use serde_json::{json, Value};
use std::{
    collections::{BTreeMap, HashMap},
    net::IpAddr,
    sync::{Arc, Mutex, MutexGuard, OnceLock},
    time::Duration,
};
use tokio::time::Instant;
use tokio_postgres::{config::Host, Client, NoTls};

/// The connection string, e.g. `postgresql://fowl_history:...@127.0.0.1/fowl_history`.
/// It holds a password, so it comes in the environment and never as a flag.
const DSN_VAR: &str = "BFDB_HISTORY_PG_DSN";

const CONNECT_TIMEOUT: Duration = Duration::from_secs(10);
const RETRY_MIN: Duration = Duration::from_secs(5);
const RETRY_MAX: Duration = Duration::from_secs(60);
/// Refused rows logged one by one; the rest are only counted.
const REFUSALS_LOGGED: usize = 100;

#[derive(Debug, Clone, Copy)]
struct Timing {
    /// How often changed rows are sent.
    copy: Duration,
    /// The first full compare waits for start-up, and the stats catch-up, to
    /// pass.
    first_compare: Duration,
    compare: Duration,
}

impl Default for Timing {
    fn default() -> Self {
        Self {
            copy: Duration::from_secs(2),
            first_compare: Duration::from_secs(2 * 60),
            compare: Duration::from_secs(24 * 3600),
        }
    }
}

#[derive(Default)]
struct Status {
    connected_since: Option<DateTime<Utc>>,
    /// Why it is not connected, or was not last time.
    error: Option<String>,
    comparing: Option<&'static str>,
    last_copy: Option<DateTime<Utc>>,
    rows_written: u64,
    rows_deleted: u64,
    compared: BTreeMap<&'static str, (DateTime<Utc>, Fixed)>,
    report: Option<(DateTime<Utc>, Report)>,
}

type Refused = HashMap<(usize, Vec<u8>), (Option<i64>, String)>;

struct Shared {
    source: Arc<Source>,
    dirty: Arc<Dirty>,
    status: Mutex<Status>,
    /// Rows that cannot be copied: the hash that was tried and why.
    refused: Mutex<Refused>,
}

fn lock<T>(m: &Mutex<T>) -> MutexGuard<'_, T> {
    m.lock().unwrap_or_else(|e| e.into_inner())
}

impl Shared {
    /// Start listening to `db`'s trees. Once per database.
    fn open(db: StatsDb, max_waiting: usize) -> Result<Arc<Self>> {
        let dirty = Arc::new(Dirty::new(max_waiting));
        for (i, t) in TABLES.iter().enumerate() {
            let d = dirty.clone();
            db.sled().watch(t.tree, Box::new(move |c| d.note(i, c)))?;
        }
        Ok(Arc::new(Self {
            source: Arc::new(Source::open(db)?),
            dirty,
            status: Mutex::default(),
            refused: Mutex::default(),
        }))
    }

    /// `batch` is in Postgres.
    fn written(&self, batch: &[Change]) {
        {
            let mut refused = lock(&self.refused);
            for c in batch {
                let key = (c.table, c.key.clone());
                match &c.refused {
                    None => {
                        refused.remove(&key);
                    }
                    Some(why) => {
                        if refused.insert(key, why.clone()).as_ref() != Some(why)
                            && refused.len() <= REFUSALS_LOGGED
                        {
                            log::warn!(
                                "history: a row of {} is not copied: {} (key {})",
                                TABLES[c.table].name,
                                why.1,
                                c.key
                                    .iter()
                                    .map(|b| format!("{b:02x}"))
                                    .collect::<String>()
                            );
                        }
                    }
                }
            }
        }
        let written = batch.iter().filter(|c| c.row.is_some()).count() as u64;
        let mut s = lock(&self.status);
        s.last_copy = Some(Utc::now());
        s.rows_written += written;
        s.rows_deleted += batch.len() as u64 - written;
    }

    fn is_refused(&self, c: &Change, hash: Option<i64>) -> bool {
        lock(&self.refused)
            .get(&(c.table, c.key.clone()))
            .is_some_and(|(h, _)| *h == hash)
    }

    fn refused_reason(&self, table: usize, key: &[u8]) -> Option<String> {
        lock(&self.refused).get(&(table, key.to_vec())).map(|(_, why)| why.clone())
    }

    fn status_json(&self) -> Value {
        let (keys, tables, overflows) = self.dirty.waiting();
        let refused = lock(&self.refused).len();
        let s = lock(&self.status);
        let compared: serde_json::Map<String, Value> = s
            .compared
            .iter()
            .map(|(t, (at, f))| {
                let mut v = json!(f);
                v["at"] = json!(at.to_rfc3339());
                (t.to_string(), v)
            })
            .collect();
        json!({
            "configured": true,
            "connected": s.connected_since.is_some(),
            "connected_since": s.connected_since.map(|t| t.to_rfc3339()),
            "error": s.error,
            "rows_waiting": keys,
            "tables_to_compare": tables,
            "comparing": s.comparing,
            "times_overflowed": overflows,
            "last_copy": s.last_copy.map(|t| t.to_rfc3339()),
            "rows_written": s.rows_written,
            "rows_deleted": s.rows_deleted,
            "rows_refused": refused,
            "compared": compared,
            "report_at": s.report.as_ref().map(|(at, _)| at.to_rfc3339()),
            "report": s.report.as_ref().map(|(_, r)| r),
        })
    }
}

static RUNNING: OnceLock<Arc<Shared>> = OnceLock::new();

/// For `/api/admin/health`. Information only: whatever it says, bfdb is well.
pub(crate) fn status() -> Value {
    match RUNNING.get() {
        Some(sh) => sh.status_json(),
        None => json!({ "configured": false }),
    }
}

/// Start the copy if it is configured. A bad setting is logged and leaves it
/// off: bfdb does not need it.
pub(crate) fn spawn(db: StatsDb) {
    let dsn = std::env::var(DSN_VAR).unwrap_or_default();
    let dsn = dsn.trim();
    if dsn.is_empty() {
        log::info!("history: no {DSN_VAR} -- the Postgres copy of the history is off");
        return;
    }
    let started = parse_dsn(dsn).and_then(|cfg| {
        let sh = Shared::open(db, copy::MAX_WAITING)?;
        Ok((cfg, sh))
    });
    match started {
        Ok((cfg, sh)) => {
            log::info!(
                "history: copying to the Postgres database {:?}",
                cfg.get_dbname().unwrap_or("")
            );
            let _ = RUNNING.set(sh.clone());
            tokio::spawn(run(sh, cfg, Timing::default()));
        }
        Err(e) => log::error!("history: the Postgres copy is OFF -- {e:#}"),
    }
}

/// Errors here must not quote the string: it holds the password.
fn parse_dsn(dsn: &str) -> Result<tokio_postgres::Config> {
    let mut cfg: tokio_postgres::Config = dsn.parse().map_err(|_| {
        anyhow::anyhow!(
            "{DSN_VAR} is not a connection string like \
             postgresql://user:password@127.0.0.1:5432/fowl_history \
             (escape @ : / % and # in the password as %40 %3A %2F %25 and %23)"
        )
    })?;
    if cfg.get_dbname().is_none() {
        bail!("{DSN_VAR} names no database");
    }
    let hosts_ok = !cfg.get_hosts().is_empty()
        && cfg.get_hosts().iter().all(|h| match h {
            Host::Tcp(h) => {
                h.eq_ignore_ascii_case("localhost")
                    || h.trim_matches(['[', ']'])
                        .parse::<IpAddr>()
                        .is_ok_and(|ip| ip.is_loopback())
            }
            #[cfg(unix)]
            Host::Unix(_) => true,
        });
    if !hosts_ok || !cfg.get_hostaddrs().iter().all(|a| a.is_loopback()) {
        bail!(
            "{DSN_VAR} must name this machine (127.0.0.1): the connection is not \
             encrypted"
        );
    }
    if cfg.get_application_name().is_none() {
        cfg.application_name("bfdb history");
    }
    cfg.connect_timeout(CONNECT_TIMEOUT);
    Ok(cfg)
}

/// When the next full compare is due. Kept across reconnects.
struct Clock {
    timing: Timing,
    next_compare: Instant,
    /// No compare at all before this.
    quiet_until: Instant,
}

/// Forever: connect, copy until something fails, wait, again.
async fn run(sh: Arc<Shared>, cfg: tokio_postgres::Config, timing: Timing) {
    let first = Instant::now() + timing.first_compare;
    let mut clock = Clock { timing, next_compare: first, quiet_until: first };
    let mut wait = RETRY_MIN;
    loop {
        let err = match session(&sh, &cfg, &mut clock).await {
            Err(e) => format!("{e:#}"),
            Ok(never) => match never {},
        };
        let was_up = {
            let mut s = lock(&sh.status);
            s.comparing = None;
            let was_up = s.connected_since.take().is_some();
            // once per outage, and when the reason changes
            if was_up || s.error.as_ref() != Some(&err) {
                log::warn!("history: Postgres copy interrupted, will retry: {err}");
            }
            s.error = Some(err);
            was_up
        };
        wait = if was_up { RETRY_MIN } else { (wait * 2).min(RETRY_MAX) };
        tokio::time::sleep(wait).await;
    }
}

/// Ends the connection's task with the session.
struct Driver(tokio::task::JoinHandle<()>);

impl Drop for Driver {
    fn drop(&mut self) {
        self.0.abort();
    }
}

async fn connect(cfg: &tokio_postgres::Config) -> Result<(Client, Driver)> {
    let (client, conn) = tokio::time::timeout(CONNECT_TIMEOUT, cfg.connect(NoTls))
        .await
        .context("connecting to Postgres took too long")?
        .context("connecting to Postgres")?;
    let driver = Driver(tokio::spawn(async move {
        if let Err(e) = conn.await {
            log::debug!("history: connection ended: {e}");
        }
    }));
    // The role's own limits (deploy/postgres-history.sql) are for people's
    // queries; a page of a compare may need longer.
    client
        .batch_execute("SET statement_timeout = '60s'; SET lock_timeout = '5s'")
        .await?;
    Ok((client, driver))
}

async fn session(
    sh: &Arc<Shared>,
    cfg: &tokio_postgres::Config,
    clock: &mut Clock,
) -> Result<std::convert::Infallible> {
    let (mut client, _driver) = connect(cfg).await?;
    if schema::migrate(&mut client).await.context("preparing the tables")? {
        sh.dirty.reconcile_all();
    }
    {
        let mut s = lock(&sh.status);
        s.connected_since = Some(Utc::now());
        if s.error.take().is_some() {
            log::info!("history: Postgres is back");
        }
    }
    loop {
        copy::flush(&mut client, sh).await?;
        if Instant::now() >= clock.quiet_until {
            if Instant::now() >= clock.next_compare {
                sh.dirty.reconcile_all();
                clock.next_compare = Instant::now() + clock.timing.compare;
            }
            compare_waiting(&mut client, sh).await?;
        }
        if client.is_closed() {
            bail!("the connection to Postgres closed");
        }
        tokio::time::sleep(clock.timing.copy).await;
    }
}

/// Compare every table that is waiting for it, then report.
async fn compare_waiting(client: &mut Client, sh: &Arc<Shared>) -> Result<()> {
    let started = Instant::now();
    let mut any = false;
    while let Some(i) = sh.dirty.take_reconcile() {
        any = true;
        let name = TABLES[i].name;
        lock(&sh.status).comparing = Some(name);
        let t = Instant::now();
        let fixed = match reconcile::table(client, sh, i).await {
            Ok(f) => f,
            Err(e) => {
                sh.dirty.reconcile(i);
                return Err(e.context(format!("comparing {name}")));
            }
        };
        if fixed.total() > 0 {
            log::info!(
                "history: {name}: {} rows compared in {:.1} s, {} added, {} updated, \
                 {} removed",
                fixed.rows,
                t.elapsed().as_secs_f64(),
                fixed.added,
                fixed.updated,
                fixed.removed
            );
        }
        lock(&sh.status).compared.insert(name, (Utc::now(), fixed));
    }
    lock(&sh.status).comparing = None;
    if !any {
        return Ok(());
    }
    let r = reconcile::report(client, sh).await?;
    log_report(&r, started.elapsed());
    lock(&sh.status).report = Some((Utc::now(), r));
    Ok(())
}

fn log_report(r: &Report, took: Duration) {
    let rows: Vec<String> =
        r.tables.iter().map(|t| format!("{} {}", t.table, t.postgres)).collect();
    if r.matches {
        log::info!(
            "history: Postgres matches bfdb, every table and round ({:.0} s): {}",
            took.as_secs_f64(),
            rows.join(", ")
        );
    }
    for t in &r.tables {
        if t.rounds_differing > 0 {
            log::warn!(
                "history: {} differs: bfdb {}, Postgres {}, in {} round(s): {:?}",
                t.table,
                t.bfdb,
                t.postgres,
                t.rounds_differing,
                t.rounds
            );
        }
        if t.refused > 0 {
            log::warn!("history: {}: {} row(s) could not be copied", t.table, t.refused);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_this_machine_and_never_the_password_in_an_error() {
        for ok in [
            "postgresql://u:pw@127.0.0.1:5432/fowl_history",
            "postgres://u:pw@localhost/fowl_history",
            "postgresql://u:pw@[::1]/fowl_history",
            "host=127.0.0.1 user=u password=pw dbname=fowl_history",
        ] {
            assert!(parse_dsn(ok).is_ok(), "{ok}");
        }
        for bad in [
            "postgresql://u:hunter2@db.example.com/fowl_history",
            "postgresql://u:hunter2@192.168.1.5/fowl_history",
            "postgresql://u:hunter2@127.0.0.1,192.168.1.5/fowl_history",
            "host=localhost hostaddr=192.168.1.5 user=u password=hunter2 dbname=x",
            "postgresql://u:hunter2@127.0.0.1",
            "postgresql:///fowl_history?password=hunter2",
            "postgresql://u:hunter2@127.0.0.1:notaport/x",
            "host=127.0.0.1 user=u password=a hunter2 dbname=x",
            "hunter2",
        ] {
            let e = format!("{:#}", parse_dsn(bad).expect_err(bad));
            assert!(!e.contains("hunter2"), "{e}");
        }
    }
}

/// Used by `db`'s tests, which can write its trees.
#[cfg(test)]
pub(crate) mod testing {
    use super::*;

    pub(crate) use super::project::TABLES;

    /// The copier without its timers.
    pub(crate) struct Copier {
        sh: Arc<Shared>,
        pub(crate) client: Client,
        _driver: Driver,
        cfg: tokio_postgres::Config,
    }

    impl Copier {
        pub(crate) async fn start(db: StatsDb, dsn: &str, max_waiting: usize) -> Self {
            let cfg = parse_dsn(dsn).unwrap();
            let sh = Shared::open(db, max_waiting).unwrap();
            let (client, driver) = connect(&cfg).await.unwrap();
            let mut c = Self { sh, client, _driver: driver, cfg };
            c.migrate().await.unwrap();
            c
        }

        pub(crate) async fn migrate(&mut self) -> Result<bool> {
            schema::migrate(&mut self.client).await
        }

        pub(crate) async fn reconnect(&mut self) {
            let (client, driver) = connect(&self.cfg).await.unwrap();
            self.client = client;
            self._driver = driver;
        }

        /// Send what is waiting, without comparing.
        pub(crate) async fn flush(&mut self) -> Result<()> {
            copy::flush(&mut self.client, &self.sh).await
        }

        /// Compare the tables that ask for it (all of them with `all`).
        pub(crate) async fn compare(&mut self, all: bool) -> Result<()> {
            if all {
                self.sh.dirty.reconcile_all();
            }
            compare_waiting(&mut self.client, &self.sh).await
        }

        /// The task bfdb runs, on a connection of its own and in a hurry.
        pub(crate) fn run_loop(&self) -> tokio::task::JoinHandle<()> {
            let timing = Timing {
                copy: Duration::from_millis(50),
                first_compare: Duration::ZERO,
                ..Timing::default()
            };
            tokio::spawn(run(self.sh.clone(), self.cfg.clone(), timing))
        }

        pub(crate) fn waiting(&self) -> (usize, usize, u64) {
            self.sh.dirty.waiting()
        }

        /// Rows the last compare had to fix, over all tables.
        pub(crate) fn fixed(&self) -> u64 {
            lock(&self.sh.status).compared.values().map(|(_, f)| f.total()).sum()
        }

        pub(crate) fn report(&self) -> Report {
            lock(&self.sh.status).report.clone().expect("no report yet").1
        }

        pub(crate) fn status(&self) -> Value {
            self.sh.status_json()
        }
    }
}
