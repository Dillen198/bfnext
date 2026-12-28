//! The tables themselves: created on first use and moved on by numbered SQL
//! files, each applied once.

use anyhow::{bail, Context, Result};
use tokio_postgres::Client;

/// In order; a file's version is its place here, from 1. Never edit one that
/// has shipped: add the next. The copy can always be made again, so a file
/// may drop a table and create it afresh -- the reconcile refills it.
const MIGRATIONS: &[&str] = &[include_str!("001_tables.sql")];

/// Bring the database up to date. True if anything was changed, in which case
/// every table has to be reconciled.
pub(super) async fn migrate(client: &mut Client) -> Result<bool> {
    let tx = client.transaction().await?;
    // Two bfdbs pointed at one database must not both create the tables.
    tx.batch_execute("SELECT pg_advisory_xact_lock(4702111234474983745)").await?;
    let known: bool = tx
        .query_one("SELECT to_regclass('history_schema_version') IS NOT NULL", &[])
        .await?
        .get(0);
    if !known {
        // Only an empty database is taken over. Pointed at the bot's by
        // mistake, this must not add tables to it.
        let others: i64 = tx
            .query_one(
                "SELECT count(*) FROM pg_catalog.pg_tables \
                 WHERE schemaname NOT IN ('pg_catalog', 'information_schema')",
                &[],
            )
            .await?
            .get(0);
        if others > 0 {
            bail!(
                "the database already holds {others} table(s) that are not bfdb's \
                 history: give it an empty database of its own"
            );
        }
        tx.batch_execute(
            "CREATE TABLE history_schema_version (
                 version integer PRIMARY KEY,
                 applied timestamptz NOT NULL DEFAULT now()
             )",
        )
        .await?;
    }
    let at: i32 = tx
        .query_one("SELECT coalesce(max(version), 0) FROM history_schema_version", &[])
        .await?
        .get(0);
    let newest = MIGRATIONS.len() as i32;
    if at > newest {
        bail!(
            "the history tables are version {at}, but this bfdb only knows up to \
             {newest}: they were made by a newer bfdb"
        );
    }
    for (i, sql) in MIGRATIONS.iter().enumerate().skip(at as usize) {
        let version = i as i32 + 1;
        tx.batch_execute(sql)
            .await
            .with_context(|| format!("history schema version {version}"))?;
        tx.execute(
            "INSERT INTO history_schema_version (version) VALUES ($1)",
            &[&version],
        )
        .await?;
        log::info!("history: tables are now version {version}");
    }
    tx.commit().await?;
    Ok(at < newest)
}
