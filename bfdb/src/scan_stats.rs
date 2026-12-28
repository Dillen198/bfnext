//! How long bfdb's whole-tree scans take, and how big the history trees are.
//!
//! The `kills` tree is keyed (killer, round, kill), so finding one round's
//! kills walks every round's. Whether that is worth an index, or a copy of
//! the history in Postgres, depends on numbers only a live server has: this
//! is phase 0 of `docs/plans/postgres-history.md`.
//!
//! Scans are totalled in memory and logged as one line per scan per hour,
//! and only if it ran; the row counts once a day.

use crate::db::StatsDb;
use std::{
    collections::BTreeMap,
    sync::Mutex,
    time::{Duration, Instant},
};
use tokio::task;

/// A scan at least this long counts as slow. The plan's threshold for doing
/// something about it.
const SLOW: Duration = Duration::from_millis(50);

const REPORT_EVERY: Duration = Duration::from_secs(3600);
/// The first row count waits for startup (and the stats catch-up) to pass.
const FIRST_COUNT_AFTER: Duration = Duration::from_secs(10 * 60);
const COUNT_EVERY: Duration = Duration::from_secs(24 * 3600);

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct Totals {
    runs: u64,
    slow: u64,
    total: Duration,
    max: Duration,
    /// The most rows one run visited.
    max_rows: u64,
}

impl Totals {
    fn add(&mut self, took: Duration, rows: u64) {
        self.runs += 1;
        self.slow += u64::from(took >= SLOW);
        self.total += took;
        self.max = self.max.max(took);
        self.max_rows = self.max_rows.max(rows);
    }

    fn line(&self, name: &str) -> String {
        let ms = |d: Duration| d.as_secs_f64() * 1000.0;
        format!(
            "scan timing: {name}: {} run(s) in the last hour, avg {:.1} ms, max {:.1} ms, \
             {} over {} ms, up to {} rows read",
            self.runs,
            ms(self.total) / self.runs.max(1) as f64,
            ms(self.max),
            self.slow,
            SLOW.as_millis(),
            self.max_rows,
        )
    }
}

/// Totals since the last report, by scan name.
#[derive(Default)]
struct Recorder(Mutex<BTreeMap<&'static str, Totals>>);

impl Recorder {
    fn record(&self, name: &'static str, took: Duration, rows: u64) {
        let mut g = self.0.lock().unwrap_or_else(|e| e.into_inner());
        g.entry(name).or_default().add(took, rows);
    }

    fn take(&self) -> BTreeMap<&'static str, Totals> {
        std::mem::take(&mut *self.0.lock().unwrap_or_else(|e| e.into_inner()))
    }
}

static RECORDER: Recorder = Recorder(Mutex::new(BTreeMap::new()));

/// Times one scan, from `start` until it is dropped (so also one that stops
/// on an error).
pub(crate) struct ScanTimer {
    name: &'static str,
    started: Instant,
    rows: u64,
}

impl ScanTimer {
    pub(crate) fn start(name: &'static str) -> Self {
        Self { name, started: Instant::now(), rows: 0 }
    }

    /// One more row read, whether or not it was wanted.
    pub(crate) fn row(&mut self) {
        self.rows += 1;
    }
}

impl Drop for ScanTimer {
    fn drop(&mut self) {
        RECORDER.record(self.name, self.started.elapsed(), self.rows);
    }
}

/// Log the scan timings every hour and the row counts every day.
pub(crate) fn spawn(db: StatsDb) {
    tokio::spawn(async move {
        let start = tokio::time::Instant::now();
        let mut tick = tokio::time::interval_at(start + REPORT_EVERY, REPORT_EVERY);
        tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
        loop {
            tick.tick().await;
            for (name, t) in RECORDER.take() {
                log::info!("{}", t.line(name));
            }
        }
    });
    tokio::spawn(async move {
        let start = tokio::time::Instant::now();
        let mut tick = tokio::time::interval_at(start + FIRST_COUNT_AFTER, COUNT_EVERY);
        tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
        loop {
            tick.tick().await;
            let d = db.clone();
            // sled counts a tree by walking it, so off the async threads.
            let res = task::spawn_blocking(move || {
                let started = Instant::now();
                (d.history_row_counts(), started.elapsed())
            })
            .await;
            match res {
                Ok((counts, took)) => log::info!(
                    "history rows: {} (counted in {} ms)",
                    counts_line(&counts),
                    took.as_millis()
                ),
                Err(e) => log::warn!("counting the history rows died: {e}"),
            }
        }
    });
}

fn counts_line(counts: &[(&'static str, usize)]) -> String {
    counts.iter().map(|(n, c)| format!("{n} {c}")).collect::<Vec<_>>().join(", ")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn totals_add_up_and_reset_when_taken() {
        let r = Recorder::default();
        r.record("a", Duration::from_millis(10), 100);
        r.record("a", Duration::from_millis(50), 300);
        r.record("a", Duration::from_millis(90), 200);
        r.record("b", Duration::from_millis(1), 1);
        let t = r.take();
        assert_eq!(
            t["a"],
            Totals {
                runs: 3,
                // exactly the threshold is slow
                slow: 2,
                total: Duration::from_millis(150),
                max: Duration::from_millis(90),
                max_rows: 300,
            }
        );
        assert_eq!(t["b"].runs, 1);
        assert_eq!(
            t["a"].line("a"),
            "scan timing: a: 3 run(s) in the last hour, avg 50.0 ms, max 90.0 ms, \
             2 over 50 ms, up to 300 rows read"
        );
        assert!(r.take().is_empty(), "a report starts the next hour from zero");
    }

    #[test]
    fn a_timer_records_when_dropped() {
        {
            let mut t = ScanTimer::start("scan_stats_timer_test");
            t.row();
            t.row();
        }
        // Other tests share the recorder, so look at this name only and
        // leave the rest.
        let g = RECORDER.0.lock().unwrap();
        let t = g["scan_stats_timer_test"];
        assert_eq!((t.runs, t.max_rows), (1, 2));
    }

    #[test]
    fn counts_read_as_one_line() {
        assert_eq!(counts_line(&[("kills", 12), ("sortie", 3)]), "kills 12, sortie 3");
    }
}
