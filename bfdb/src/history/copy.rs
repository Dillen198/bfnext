//! Getting changed rows across: the set of keys waiting, and the writer.
//!
//! What is remembered is *which* rows changed, not what to. The row is read
//! when it is sent, so order does not matter, a repeat is harmless, and a row
//! changed forty times is sent once.

use super::{
    project::{Row, Table, TABLES},
    Shared,
};
use crate::db::StatsDb;
use anyhow::{Context, Result};
use std::{
    collections::{BTreeMap, BTreeSet, HashSet},
    sync::{Mutex, MutexGuard},
    time::Duration,
};
use tokio_postgres::Client;
use yats::{Change as TreeChange, RawTree};

/// Keys sent at a time.
pub(super) const BATCH: usize = 1_000;
/// And at most about this much JSON in one statement.
const BATCH_BYTES: usize = 4 * 1024 * 1024;
/// Keys remembered while Postgres is away. Past this it is cheaper to forget
/// them and compare whole tables.
pub(super) const MAX_WAITING: usize = 1_000_000;
/// One transaction. Postgres is on this machine; longer means it is stuck.
const WRITE_TIMEOUT: Duration = Duration::from_secs(60);

/// A row of `TABLES[table]`, by its key in the tree.
type Key = (usize, Vec<u8>);

/// What has changed in bfdb and not yet in Postgres. Filled by the write path
/// of every copied tree, so it only ever touches memory.
pub(super) struct Dirty {
    inner: Mutex<Waiting>,
    max: usize,
}

#[derive(Default)]
struct Waiting {
    keys: HashSet<Key>,
    /// Tables to compare whole.
    reconcile: BTreeSet<usize>,
    overflows: u64,
}

impl Dirty {
    pub(super) fn new(max: usize) -> Self {
        Self { inner: Mutex::default(), max }
    }

    fn lock(&self) -> MutexGuard<'_, Waiting> {
        self.inner.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// The watcher of `TABLES[table]`'s tree.
    pub(super) fn note(&self, table: usize, change: TreeChange<'_>) {
        let mut w = self.lock();
        match change {
            TreeChange::Key(k) => w.add((table, k.to_vec()), self.max),
            // Any key already waiting stays: it may have been written since.
            TreeChange::Cleared => {
                w.reconcile.insert(table);
            }
        }
    }

    fn take(&self, n: usize) -> Vec<Key> {
        let mut w = self.lock();
        let keys: Vec<Key> = w.keys.iter().take(n).cloned().collect();
        for k in &keys {
            w.keys.remove(k);
        }
        // a drained backlog need not hold its memory for good
        if w.keys.is_empty() && w.keys.capacity() > 64 * 1024 {
            w.keys = HashSet::new();
        }
        keys
    }

    fn put_back(&self, keys: Vec<Key>) {
        let mut w = self.lock();
        for k in keys {
            w.add(k, self.max);
        }
    }

    pub(super) fn reconcile_all(&self) {
        self.lock().reconcile.extend(0..TABLES.len());
    }

    pub(super) fn reconcile(&self, table: usize) {
        self.lock().reconcile.insert(table);
    }

    /// The next table to compare whole, which is then this caller's to do.
    pub(super) fn take_reconcile(&self) -> Option<usize> {
        self.lock().reconcile.pop_first()
    }

    /// Keys waiting, tables waiting to be compared, and times it overflowed.
    pub(super) fn waiting(&self) -> (usize, usize, u64) {
        let w = self.lock();
        (w.keys.len(), w.reconcile.len(), w.overflows)
    }
}

impl Waiting {
    fn add(&mut self, key: Key, max: usize) {
        if self.keys.len() >= max && !self.keys.contains(&key) {
            self.keys = HashSet::new();
            self.reconcile.extend(0..TABLES.len());
            self.overflows += 1;
            // This key is covered by the reconcile too.
            return;
        }
        self.keys.insert(key);
    }
}

/// bfdb's side: the trees the tables are copied from.
pub(super) struct Source {
    pub(super) db: StatsDb,
    /// In `TABLES`' order.
    trees: Vec<RawTree>,
}

impl Source {
    pub(super) fn open(db: StatsDb) -> Result<Self> {
        let trees =
            TABLES.iter().map(|t| db.sled().open_tree(t.tree)).collect::<Result<_>>()?;
        Ok(Self { db, trees })
    }

    pub(super) fn tree(&self, table: usize) -> &RawTree {
        &self.trees[table]
    }

    /// The change that brings `key`'s row in Postgres up to `value`.
    pub(super) fn change(
        &self,
        table: usize,
        key: &[u8],
        value: Option<&[u8]>,
    ) -> Change {
        let mut c = Change { table, key: key.to_vec(), row: None, refused: None };
        if let Some(v) = value {
            match TABLES[table].row(&self.db, key, v) {
                Ok(r) => c.row = Some(r),
                Err(e) => c.refused = Some((None, format!("{e:#}"))),
            }
        }
        c
    }

    fn current(&self, (table, key): &Key) -> Result<Change> {
        let v = self.trees[*table].get(key)?;
        Ok(self.change(*table, key, v.as_deref()))
    }
}

/// One row to write, or to delete when there is no `row`.
#[derive(Debug, Clone)]
pub(super) struct Change {
    pub(super) table: usize,
    pub(super) key: Vec<u8>,
    pub(super) row: Option<Row>,
    /// Why bfdb's row is not copied: its hash, if it got that far, and the
    /// reason. The copy Postgres may have of it is then out of date and goes.
    pub(super) refused: Option<(Option<i64>, String)>,
}

/// Send up to `BATCH` waiting keys. Returns how many it took: 0 means there
/// was nothing to do. On an error they are waiting again.
pub(super) async fn flush_some(client: &mut Client, sh: &Shared) -> Result<usize> {
    let keys = sh.dirty.take(BATCH);
    let n = keys.len();
    if n == 0 {
        return Ok(0);
    }
    let src = sh.source.clone();
    let read = tokio::task::spawn_blocking(move || {
        let r: Result<Vec<Change>> = keys.iter().map(|k| src.current(k)).collect();
        (keys, r)
    });
    // If the read itself died, which rows it had is lost: compare them all.
    let (keys, changes) = match read.await {
        Ok(r) => r,
        Err(e) => {
            sh.dirty.reconcile_all();
            return Err(e).context("reading changed rows");
        }
    };
    let res = match changes {
        Ok(c) => write(client, sh, c).await,
        Err(e) => Err(e.context("reading changed rows")),
    };
    if let Err(e) = res {
        sh.dirty.put_back(keys);
        return Err(e);
    }
    Ok(n)
}

/// Send everything that is waiting.
pub(super) async fn flush(client: &mut Client, sh: &Shared) -> Result<()> {
    while flush_some(client, sh).await? == BATCH {}
    Ok(())
}

/// Write `changes`. A row Postgres will not take is set aside with its reason
/// (`Shared::refused`) and the rest go in: halve the batch until it is alone.
pub(super) async fn write(
    client: &mut Client,
    sh: &Shared,
    changes: Vec<Change>,
) -> Result<()> {
    let mut todo = split_by_size(changes);
    while let Some(mut batch) = todo.pop() {
        match tokio::time::timeout(WRITE_TIMEOUT, write_once(client, &batch)).await {
            Err(_) => anyhow::bail!("a write took over {} s", WRITE_TIMEOUT.as_secs()),
            Ok(Ok(())) => sh.written(&batch),
            Ok(Err(e)) => match row_fault(&e) {
                None => return Err(e).context("writing"),
                Some(why) if batch.len() == 1 => {
                    let c = &mut batch[0];
                    let hash = c.row.take().map(|r| r.hash);
                    if c.refused.is_some() {
                        // a delete was refused: not a bad row
                        return Err(e).context("writing");
                    }
                    c.refused = Some((hash, why));
                    todo.push(batch);
                }
                Some(_) => {
                    let rest = batch.split_off(batch.len() / 2);
                    todo.push(batch);
                    todo.push(rest);
                }
            },
        }
    }
    Ok(())
}

fn split_by_size(changes: Vec<Change>) -> Vec<Vec<Change>> {
    let mut out = vec![];
    let (mut cur, mut bytes) = (vec![], 0);
    for c in changes {
        let n = c.row.as_ref().map_or(0, |r| r.json.len());
        if !cur.is_empty() && (cur.len() >= BATCH || bytes + n > BATCH_BYTES) {
            out.push(std::mem::take(&mut cur));
            bytes = 0;
        }
        bytes += n;
        cur.push(c);
    }
    if !cur.is_empty() {
        out.push(cur);
    }
    out
}

/// The reason, if `e` is about the data sent (a time or number out of range,
/// a broken constraint, a value too big) and not about the server. Without
/// the error's detail, which quotes the row.
fn row_fault(e: &tokio_postgres::Error) -> Option<String> {
    let db = e.as_db_error()?;
    let code = db.code().code();
    ["22", "23", "54"]
        .iter()
        .any(|class| code.starts_with(class))
        .then(|| format!("Postgres refused it: {} ({code})", db.message()))
}

async fn write_once(
    client: &mut Client,
    changes: &[Change],
) -> Result<(), tokio_postgres::Error> {
    let mut by_table: BTreeMap<usize, (Vec<&[u8]>, String)> = BTreeMap::new();
    for c in changes {
        let (gone, rows) = by_table.entry(c.table).or_default();
        match &c.row {
            None => gone.push(&c.key),
            Some(r) => {
                rows.push(if rows.is_empty() { '[' } else { ',' });
                rows.push_str(&r.json);
            }
        }
    }
    let tx = client.transaction().await?;
    for (table, (gone, mut rows)) in by_table {
        let t = &TABLES[table];
        if !gone.is_empty() {
            let sql = format!("DELETE FROM {} WHERE src_key = ANY($1)", t.name);
            tx.execute(&sql, &[&gone]).await?;
        }
        if !rows.is_empty() {
            rows.push(']');
            tx.execute(&upsert_sql(t), &[&rows]).await?;
        }
    }
    tx.commit().await
}

/// One statement for any number of rows: they go over as one JSON array.
fn upsert_sql(t: &Table) -> String {
    let names: Vec<&str> = t.cols.iter().map(|(n, _)| *n).collect();
    let typed: Vec<String> = t.cols.iter().map(|(n, ty)| format!("{n} {ty}")).collect();
    let set: Vec<String> = names.iter().map(|n| format!("{n} = EXCLUDED.{n}")).collect();
    format!(
        "INSERT INTO {table} (src_key, row_hash, {names}) \
         SELECT src_key, row_hash, {names} FROM jsonb_to_recordset($1::text::jsonb) \
         AS r(src_key bytea, row_hash bigint, {typed}) \
         ON CONFLICT (src_key) DO UPDATE SET row_hash = EXCLUDED.row_hash, {set}",
        table = t.name,
        names = names.join(", "),
        typed = typed.join(", "),
        set = set.join(", "),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_key_waits_once_until_taken() {
        let d = Dirty::new(10);
        for _ in 0..40 {
            d.note(3, TreeChange::Key(b"pilot"));
        }
        d.note(4, TreeChange::Key(b"pilot"));
        assert_eq!(d.waiting(), (2, 0, 0));
        let mut got = d.take(10);
        got.sort();
        assert_eq!(got, [(3, b"pilot".to_vec()), (4, b"pilot".to_vec())]);
        assert_eq!(d.waiting(), (0, 0, 0));
        // a failed send
        d.put_back(got);
        assert_eq!(d.waiting(), (2, 0, 0));
        assert_eq!(d.take(1).len(), 1);
        assert_eq!(d.waiting(), (1, 0, 0));
    }

    #[test]
    fn a_clear_compares_the_table_and_forgets_nothing() {
        let d = Dirty::new(10);
        d.note(2, TreeChange::Key(b"written since"));
        d.note(2, TreeChange::Cleared);
        assert_eq!(d.waiting(), (1, 1, 0));
        assert_eq!((d.take_reconcile(), d.take_reconcile()), (Some(2), None));
    }

    #[test]
    fn too_many_keys_turn_into_a_full_compare() {
        let d = Dirty::new(3);
        for i in 0..3u8 {
            d.note(0, TreeChange::Key(&[i]));
        }
        // one it already has is no overflow
        d.note(0, TreeChange::Key(&[0]));
        assert_eq!(d.waiting(), (3, 0, 0));
        d.note(0, TreeChange::Key(&[9]));
        assert_eq!(d.waiting(), (0, TABLES.len(), 1));
        d.note(0, TreeChange::Key(&[10]));
        assert_eq!(d.waiting(), (1, TABLES.len(), 1));
    }

    #[test]
    fn batches_stay_small() {
        let c = |bytes: usize| Change {
            table: 0,
            key: vec![],
            row: Some(Row { hash: 0, json: "x".repeat(bytes) }),
            refused: None,
        };
        let sizes = |v: Vec<Change>| -> Vec<usize> {
            split_by_size(v).iter().map(Vec::len).collect()
        };
        assert_eq!(sizes(vec![]), [0usize; 0]);
        assert_eq!(sizes(vec![c(1); BATCH + 1]), [BATCH, 1]);
        // one too big for a batch still goes, alone
        assert_eq!(sizes(vec![c(1), c(BATCH_BYTES + 1), c(1)]), [1, 1, 1]);
    }
}
