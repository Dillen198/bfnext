//! Comparing whole tables, and the report that says they match.
//!
//! The tree and its table are walked side by side in key order. Rows Postgres
//! lacks or has an old copy of are written, rows bfdb no longer has are
//! deleted. On an empty database that is the import of everything bfdb has;
//! after a crash, a restored backup or a wiped table it is the repair.

use super::{
    copy::{self, Change},
    project::TABLES,
    Shared,
};
use anyhow::{Context, Result};
use serde::Serialize;
use std::{cmp::Ordering, collections::BTreeMap, ops::Bound, sync::Arc, time::Duration};
use tokio_postgres::Client;

/// Rows of bfdb read at a time.
const CHUNK: usize = 1_000;
/// Rows of Postgres read at a time.
const PAGE: i64 = 5_000;
/// Between chunks, to leave the disk and processor to the game.
const PAUSE: Duration = Duration::from_millis(20);
/// Round ids named per table in a report that found differences.
const ROUNDS_LISTED: usize = 20;

/// What one table's compare did.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize)]
pub(crate) struct Fixed {
    /// Rows bfdb has.
    pub(crate) rows: u64,
    /// Rows Postgres was missing.
    pub(crate) added: u64,
    /// Rows Postgres had an old copy of.
    pub(crate) updated: u64,
    /// Rows bfdb no longer has.
    pub(crate) removed: u64,
}

impl Fixed {
    pub(crate) fn total(&self) -> u64 {
        self.added + self.updated + self.removed
    }
}

/// Compare `TABLES[table]` with its tree and write the differences. Changes
/// made meanwhile are sent along the way, so a long first copy does not hold
/// up the current round.
pub(super) async fn table(
    client: &mut Client,
    sh: &Shared,
    table: usize,
) -> Result<Fixed> {
    let name = TABLES[table].name;
    let mut fixed = Fixed::default();
    let mut after: Vec<u8> = vec![];
    loop {
        let ours = {
            let (src, after) = (sh.source.clone(), after.clone());
            tokio::task::spawn_blocking(move || -> Result<Vec<Change>> {
                let from = (Bound::Excluded(after), Bound::Unbounded);
                src.tree(table)
                    .range::<Vec<u8>, _>(from)
                    .take(CHUNK)
                    .map(|r| {
                        let (k, v) = r?;
                        Ok(src.change(table, &k, Some(&v)))
                    })
                    .collect()
            })
            .await?
            .with_context(|| format!("reading {name} from bfdb"))?
        };
        // This pass covers keys up to `upto`, or all that are left.
        let mut upto = (ours.len() == CHUNK).then(|| ours[CHUNK - 1].key.clone());
        let theirs: Vec<(Vec<u8>, i64)> = client
            .query(
                &format!(
                    "SELECT src_key, row_hash FROM {name} \
                     WHERE src_key > $1 AND ($2::bytea IS NULL OR src_key <= $2) \
                     ORDER BY src_key LIMIT {PAGE}"
                ),
                &[&after, &upto],
            )
            .await
            .with_context(|| format!("reading {name} from Postgres"))?
            .iter()
            .map(|r| (r.get(0), r.get(1)))
            .collect();
        if theirs.len() as i64 == PAGE {
            upto = theirs.last().map(|(k, _)| k.clone());
        }
        let ours = ours
            .into_iter()
            .take_while(|c| upto.as_ref().is_none_or(|u| c.key <= *u))
            .collect();
        let changes =
            diff(table, ours, &theirs, &mut fixed, |c, hash| sh.is_refused(c, hash));
        copy::write(client, sh, changes).await?;
        match upto {
            None => return Ok(fixed),
            Some(k) => after = k,
        }
        copy::flush(client, sh).await?;
        tokio::time::sleep(PAUSE).await;
    }
}

/// The changes that make `theirs` (key and hash) into `ours`, both in key
/// order. `known` says a row was already found impossible to copy, at that
/// hash, so it is not tried again every day.
fn diff(
    table: usize,
    ours: Vec<Change>,
    theirs: &[(Vec<u8>, i64)],
    fixed: &mut Fixed,
    known: impl Fn(&Change, Option<i64>) -> bool,
) -> Vec<Change> {
    let mut out = vec![];
    let mut theirs = theirs.iter().peekable();
    let gone = |key: &[u8]| Change { table, key: key.to_vec(), row: None, refused: None };
    for c in ours {
        while let Some((k, _)) = theirs.next_if(|(k, _)| k[..] < c.key[..]) {
            fixed.removed += 1;
            out.push(gone(k));
        }
        fixed.rows += 1;
        let hash = c.row.as_ref().map(|r| r.hash);
        let copy = theirs.next_if(|(k, _)| k[..].cmp(&c.key[..]) == Ordering::Equal);
        match (hash, copy) {
            (Some(h), Some((_, theirs))) if h == *theirs => (),
            (_, None) if known(&c, hash) => (),
            (Some(_), None) => {
                fixed.added += 1;
                out.push(c);
            }
            (Some(_), Some(_)) => {
                fixed.updated += 1;
                out.push(c);
            }
            // Cannot be copied: record why, and drop any old copy.
            (None, copy) => {
                fixed.removed += u64::from(copy.is_some());
                out.push(c);
            }
        }
    }
    for (k, _) in theirs {
        fixed.removed += 1;
        out.push(gone(k));
    }
    out
}

/// Rows per table on both sides: what "the import is finished" means.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
pub(crate) struct Report {
    pub(crate) matches: bool,
    pub(crate) tables: Vec<TableReport>,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
pub(crate) struct TableReport {
    pub(crate) table: &'static str,
    /// Rows bfdb has, less the refused ones.
    pub(crate) bfdb: u64,
    pub(crate) postgres: u64,
    /// Rows that could not be copied; the log has each one's reason.
    pub(crate) refused: u64,
    /// Rounds whose rows differ in number, and by how many of them it does.
    pub(crate) rounds_differing: usize,
    /// The first of them.
    pub(crate) rounds: Vec<i64>,
}

type PerRound = BTreeMap<Option<i64>, u64>;

/// Count both sides, per table and round. bfdb keeps writing meanwhile, so a
/// difference is looked at again before it is believed.
pub(super) async fn report(client: &mut Client, sh: &Arc<Shared>) -> Result<Report> {
    let mut last = Report::default();
    for attempt in 0..3 {
        if attempt > 0 {
            tokio::time::sleep(Duration::from_secs(2)).await;
        }
        last = count(client, sh).await?;
        if last.matches {
            break;
        }
    }
    Ok(last)
}

async fn count(client: &mut Client, sh: &Arc<Shared>) -> Result<Report> {
    let mut out = Report { matches: true, tables: vec![] };
    for (i, t) in TABLES.iter().enumerate() {
        copy::flush(client, sh).await?;
        let s = sh.clone();
        let (ours, refused) =
            tokio::task::spawn_blocking(move || -> Result<(PerRound, u64)> {
                let (mut n, mut refused) = (PerRound::new(), 0);
                for r in s.source.tree(i).iter() {
                    let (k, _) = r?;
                    if s.refused_reason(i, &k).is_some() {
                        refused += 1;
                        continue;
                    }
                    *n.entry(TABLES[i].round_of(&k)?).or_default() += 1;
                }
                Ok((n, refused))
            })
            .await?
            .with_context(|| format!("counting {} in bfdb", t.name))?;
        let sql = if t.has_round() {
            format!("SELECT round_id, count(*) FROM {} GROUP BY round_id", t.name)
        } else {
            // one row of nothing would be a round "none" with 0 rows
            format!("SELECT NULL::bigint, count(*) FROM {} HAVING count(*) > 0", t.name)
        };
        let theirs: PerRound = client
            .query(&sql, &[])
            .await
            .with_context(|| format!("counting {} in Postgres", t.name))?
            .iter()
            .map(|r| (r.get(0), r.get::<_, i64>(1) as u64))
            .collect();
        let mut rounds: Vec<i64> = ours
            .keys()
            .chain(theirs.keys())
            .filter(|r| ours.get(r) != theirs.get(r))
            .map(|r| r.unwrap_or(-1))
            .collect();
        rounds.sort_unstable();
        rounds.dedup();
        out.matches &= rounds.is_empty();
        out.tables.push(TableReport {
            table: t.name,
            bfdb: ours.values().sum(),
            postgres: theirs.values().sum(),
            refused,
            rounds_differing: rounds.len(),
            rounds: rounds.into_iter().take(ROUNDS_LISTED).collect(),
        });
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::history::project::Row;

    fn ours(key: u8, hash: i64) -> Change {
        let row = Some(Row { hash, json: String::new() });
        Change { table: 0, key: vec![key], row, refused: None }
    }

    fn keys(v: &[Change]) -> Vec<(u8, bool)> {
        v.iter().map(|c| (c.key[0], c.row.is_some())).collect()
    }

    #[test]
    fn the_diff_adds_updates_and_removes() {
        let mut f = Fixed::default();
        let theirs =
            [(vec![0], 1), (vec![2], 1), (vec![3], 1), (vec![5], 1), (vec![9], 1)];
        let mine = vec![ours(1, 1), ours(2, 1), ours(3, 7), ours(6, 1)];
        let out = diff(0, mine, &theirs, &mut f, |_, _| false);
        assert_eq!(
            keys(&out),
            [(0, false), (1, true), (3, true), (5, false), (6, true), (9, false)]
        );
        assert_eq!(f, Fixed { rows: 4, added: 2, updated: 1, removed: 3 });
    }

    #[test]
    fn an_emptied_tree_empties_the_table() {
        let mut f = Fixed::default();
        let theirs = [(vec![0], 1), (vec![2], 1)];
        let out = diff(7, vec![], &theirs, &mut f, |_, _| false);
        assert!(out.iter().all(|c| c.table == 7 && c.row.is_none()));
        assert_eq!((out.len(), f.removed), (2, 2));
    }

    #[test]
    fn a_row_known_to_be_refused_is_not_tried_again() {
        let mut f = Fixed::default();
        let known = |_: &Change, h: Option<i64>| h == Some(1);
        let out = diff(0, vec![ours(1, 1), ours(2, 2)], &[], &mut f, known);
        assert_eq!(keys(&out), [(2, true)]);
        assert_eq!(f, Fixed { rows: 2, added: 1, ..Default::default() });
    }
}
