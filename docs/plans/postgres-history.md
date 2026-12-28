# Plan: a Postgres copy of bfdb's history

Status: **phases 0 to 2 are built, off by default, and not yet run on the live
box** (2026-12-28). Phases 3 to 5 are not started. Setting it up:
[`deploy/postgres-history.md`](../../deploy/postgres-history.md).

bfdb keeps running on its embedded database (sled, or redb after
[`storage-migration.md`](storage-migration.md)). A background task copies the
history (rounds, kills, sorties, captures, deploys, pilot totals, the combat
log), **old rounds as well as new ones**, into indexed Postgres tables on the
PostgreSQL server the bot already uses. Pages that need an index read from
Postgres, and fall back to today's code when it is not there.

## Goals

- Kill and sortie questions answered by an index instead of a walk over every
  round ever played.
- SQL over the whole history: weapon results, a pilot's career, side balance.
- Postgres stopped, slow or wiped never stops bfdb, the engine or the bot.

Not goals:

- **The campaign save.** Loaded and written whole; nothing to index.
- **`stats.jsonl`.** It stays the engine's output and bfdb's input. For its
  size, use `FOWL_STATS_JSONL_ROTATE_MB` (`bflib/src/bg/mod.rs`).
- **Unit positions, trails, detections, inventories.** High volume, and only
  the current round's are used.
- **Replacing sled.** About 50 trees and a synchronous API; that is the redb
  plan's job. This one works the same on either engine.

## Phase 0: measure first

Not measured yet: the live files are not on the dev PC.

`StatsDb::recent_kills` and `StatsDb::round_report` (`bfdb/src/db.rs`) walk
the whole `kills` tree, because its key is (killer, round, kill). Their routes
are cached (`cached_json`), so the walk is paid on a cache miss, not on every
request.

`bfdb/src/scan_stats.rs` measures both and writes to the bfdb log at info:

- `scan timing: recent_kills: ...` and `scan timing: round_report kills: ...`,
  once an hour for each walk that ran: runs, average and longest time, how many
  took 50 ms or more, and the most rows read;
- `history rows: ...`, ten minutes after bfdb starts and then daily: the rows
  in each tree this plan would copy, and how long counting them took.

`recent_kills` also serves the news writer and the cockpit dashboard, so its
line covers those too. Run it on the live box for a week, then collect the
lines:

```powershell
Select-String -Path "<bfdb log file>" -Pattern "scan timing:", "history rows:"
```

**Decision:** if the walks are short (say under 50 ms) and nobody needs SQL
reports, stop here. If only the walks are the problem, a `(round, kill)` index
tree in bfdb fixes them with no Postgres. Continue if the reports are wanted.

## Design

### The copy is state-based

About 60 places in `db.rs` insert, update, merge, purge or clear these trees.
A Postgres write beside each one would miss some, now or later. Instead:

1. **One hook, in yats.** Every write already goes through `RawTree`
   (`yats/src/backend.rs`): `insert`, `remove`, `apply`, `replace_unchanged`,
   `compare_and_swap`, `update`, `pop_min`, `pop_max`, `clear`. A tree opened
   with a watcher reports the key it changed, or "cleared", *after* the write
   succeeds. Trees without one pay a null check. sled's own `watch_prefix` is
   no use here: it blocks writers when the reader falls behind, and redb has
   no equivalent.
2. **A dirty set, not a queue.** The watcher adds (tree, key) to an in-memory
   set. A pilot total changed 40 times between flushes is one entry. It does
   no I/O, so ingest never waits for Postgres.
3. **The copier.** Every 2 s it takes up to 1,000 keys, reads each row's
   *current* value from bfdb, and in one transaction upserts the ones that
   exist and deletes the ones that do not. Order does not matter and a repeat
   is harmless. Keys go back in the set if the transaction fails.
4. **Reconcile.** Walks each tree beside its table, comparing row hashes, and
   marks every difference dirty. It runs at startup, after a reconnect that
   overflowed the set (cap: 1 million keys), and daily. It *is* the first
   backfill, and it repairs a bfdb crash, a restored bfdb backup and a wiped
   Postgres. No separate import tool.

What that gives for the awkward cases:

| Event | Result in Postgres |
| --- | --- |
| Postgres down | keys collect in the set; copied on reconnect |
| bfdb killed mid-flush | the startup reconcile finds the gap |
| rounds merged, purged, deleted | same rows re-keyed or deleted |
| stats rebuild | tables emptied, then refilled as bfdb re-ingests |
| bfdb backup restored | reconcile removes rows newer than the backup |

A rebuild gives rounds and kills new ids, so nothing outside bfdb should store
them. And because the copy follows bfdb, **it is not an archive**: a round
deleted in bfdb goes here too.

### Existing data

The first reconcile finds the Postgres tables empty, so it marks every row in
bfdb and copies all of it: every past round bfdb still has. It resumes after a
restart, because what is already copied no longer differs.

| Data today | Gets to Postgres |
| --- | --- |
| `stats.jsonl` and rotated `stats-*.jsonl` | through bfdb, which has already read them. Not parsed a second time: bfdb's reader is what drops repeats and gives rows their round. |
| combat log and DCS kill events (JSON text in bfdb) | copied, split into columns |
| rounds deleted or reset in bfdb | no, see decision 2 |
| campaign save, positions, inventories, configs | no, see "Not goals" |

The import is finished when a report of rows per table and per round, bfdb
beside Postgres, shows no difference. Rows that could not be copied are listed
with the reason, not skipped quietly.

If a round is missing from bfdb itself but its old stats file still exists,
bfdb has to read that file first. That means a stats rebuild with *all* the old
files in the `Logs` folder, named so they sort by age. A rebuild wipes the
derived data first, so history whose file is gone would be lost: back up the
bfdb database, and compare the rounds before and after.

The JSON files stay. They are the only source for a rebuild, and Postgres does
not replace them.

### Where it lives

A separate database, `fowl_history`, on the bot's PostgreSQL server, with two
roles: `fowl_history` (owner, used by bfdb) and `fowl_reader` (SELECT only,
for reports).

Not a schema inside the bot's database, for one concrete reason. The Manager
runs `pg_dump` over that whole database as the bot's user
(`bfmanager/src-tauri/src/backup.rs`). Tables owned by another role would make
that dump fail with a permission error, and **the bot's own backup with it**.

- Backups: none needed, a reconcile rebuilds it from bfdb.
- Joins with the bot's tables: Postgres cannot join across databases directly.
  If wanted later, `postgres_fdw` can expose the bot's player table read-only.
- Limits on the bfdb role, so the bot always has room: `CONNECTION LIMIT 5`,
  `statement_timeout = 5s`, `lock_timeout = 2s`. Reconcile raises its own
  statement timeout.

### Tables

One table per tree and one row per tree row, so a reconcile compares like with
like. Every table also has `src_key bytea PRIMARY KEY` (the tree key) and
`row_hash bigint` (of the copied columns only).

| Table | From tree | Columns | Indexes |
| --- | --- | --- | --- |
| `rounds` | `round` | round_id, scenario, started, ended, winner | round_id |
| `round_instances` | `round_instance` | round_id, instance | (instance, round_id) |
| `round_names` | `round_names` | round_id, name | round_id |
| `kill_credits` | `kills` | round_id, kill_id, at, shooter_ucid, shooter_unit, shooter_side, shooter_type, weapon, finished, victim_ucid, victim_side, victim_type, victim_air, dead jsonb | (round_id, at desc), (shooter_ucid, at desc), (victim_ucid, at desc) |
| `sorties` | `sortie` | ucid, round_id, sortie_id, vehicle, takeoff, land | (ucid, takeoff desc), (round_id), (vehicle) |
| `captures` | `captures` | round_id, capture_id, at, objective, side, by_ucids text[] | (round_id, at), GIN (by_ucids) |
| `deploys` | `deploys` | ucid, round_id, deploy_id, at, deployable, aircraft, method | (round_id, at), (ucid, at desc) |
| `pilot_rounds` | `aggregates` | ucid, vehicle, round_id, the 12 counters | (ucid), (round_id) |
| `pilots` | `pilots` | ucid, names text[], the 12 lifetime counters | (ucid) |
| `combat_log` | `combat_log` | round_id, at, side, kind, text, pos, formation | (round_id, at) |
| `dcs_kills` | `dcs_kills` | round_id, at, killer_ucid, killer_type, killer_side, victim_ucid, victim_type, victim_side, victim_category, weapon | (round_id, at), (killer_ucid, at desc) |

- `kill_credits` has one row per credited shooter, like the tree. A `kills`
  view (`DISTINCT ON (round_id, kill_id)`) gives one row per kill, credited to
  the shooter whose shot was the last to hit (`finished`). Count kills there.
- `dead` holds the whole record, so Rust decodes the same `Dead` it gets from
  sled and the pages keep their own rules for who gets the kill.
- `victim_air` is worked out at copy time (`victim_is_air`), because it needs the
  `units` tree, which is not copied.
- No foreign keys: rows arrive in any order, and bfdb itself has orphans.
- Ids are `u64` in bfdb and `bigint` here; a value that does not fit is an
  error for that row, never a wrapped number.
- Schema changes: numbered SQL files embedded in bfdb and a
  `history_schema_version` table. bfdb only ever takes over an empty database. The copy is disposable, so a hard change may drop and refill a table.

**Never copied:** `pilots.token` and `by_token` (login tokens),
`round_info.connected` (player IP addresses), and all session, auth, ban and
audit trees. The projection is an explicit list of columns, so a field added
to a stored type later is left out until someone adds it.

### Reading

`History::round_kills(round)` returns `None` when Postgres is not configured,
not connected, or the round still has unsent changes older than 10 s. The
caller then runs today's scan. Both paths return `Vec<Dead>`.

The instance and coalition checks stay in the routes, ahead of either path.
`fowl_reader` bypasses them, so it is for admins and never for a public page.
The combat log in particular is per coalition while a round is running.

### Configuration

Off unless set. The connection string holds a password, so it goes through the
environment, never on the command line (as `BFDB_LOG_READ_TOKEN` does):

- `BFDB_HISTORY_PG_DSN` on bfdb;
- `history_pg_dsn` in `fowlengine.yaml`, passed on by `Procman._bfdb_env`, and
  removed from `_worker_env` because the worker has no use for it. Not `_url`:
  the OPS config editor treats a changed `*_url` beside a masked secret as a
  moved endpoint, and a masked `*_url` would block every save.

Client: `tokio-postgres`, one connection for the copier (phase 3 adds one for
readers). It is async,
small and needs no build-time database; it is a new dependency in
`Cargo.lock`. Version 1 accepts loopback hosts only and refuses others, since
it has no TLS.

`/api/admin/health` gains a `history` block (state, keys waiting, last copy, last
reconcile and what it fixed). It is information only: Postgres being down must
not turn bfdb unhealthy, or the bot's health check could restart it.

## Phases

Each one can ship alone and is off until configured.

1. **Hook and dirty set.** `yats/src/backend.rs`, `yats/src/lib.rs`. Tests on
   both engines: every write method reports its key, `clear` reports a clear,
   a failed write reports nothing.
2. **Copier and reconcile.** New `bfdb/src/history/` (`schema.rs`,
   `project.rs`, `copy.rs`, `reconcile.rs`), a spawn beside `snapshot::spawn`
   in `main.rs`, the health block, `deploy/postgres-history.sql` for the
   database and roles, and the `history_pg_dsn` setting.
   *Done when* the import report shows no difference on the live box, and a
   week later the daily reconcile fixes 0 rows on days bfdb did not crash.
3. **Reads.** `api_kills` and `api_round_report` use `round_kills`, with the
   fallback. The news writer keeps the scan. An admin-only check runs both
   paths for every round and reports differences.
   *Done when* that check is clean on live data, and stopping Postgres during
   a session changes nothing a player can see.
4. **Reports.** SQL views first (weapon results, pilot career, side balance
   per round), then dashboard pages for the ones that get used.
5. **Manager.** The new-box flow creates the database and roles; a restore
   recreates them empty and lets the reconcile fill them.

## Testing

- No Postgres needed: projection of each row type, an explicit test that
  tokens and addresses never appear in the output, dirty-set coalescing and
  overflow, the reconcile diff.
- Postgres needed (`bfdb/src/history/db_tests.rs`): `#[ignore]`, run with
  `-- --ignored` and `BFDB_TEST_PG_DSN` set, so
  `cargo test --workspace` stays free of services. Cover copy, merge, purge,
  rebuild, a dropped connection mid-batch, and wipe then reconcile.
- CI: a job with a Postgres service for the second group. Service containers
  need a Linux runner, and CI builds bfdb only on Windows today, so check that
  it builds on Linux first; otherwise start a Postgres on the Windows runner.

## Risks

- **Load on the game box.** The first reconcile reads every kill. Run it at a
  capped rate, and not in the first minutes after a mission start.
- **Two answers.** Postgres trails bfdb by a few seconds. The 10 s rule and the
  phase 3 check cover the pages; ad-hoc SQL has to accept it.
- **Disk.** `dead` is the bulk of it. Record the size after the backfill.
- **One more service.** Hence off by default, with every read able to fall back.

## Found on the way

`reset_campaign_data` (the single-instance wipe) clears neither `captures` nor
`deploys`, though the per-instance purge and the stats rebuild clear both. The
rows it leaves have no round. Worth a small fix of its own; the copy would
otherwise show them faithfully.

## Decisions needed

1. Go on after phase 0 only if the numbers or the reports justify it?
2. Deleted rounds: follow bfdb (planned), or keep them in Postgres as an
   archive? An archive needs a "deleted" mark, its own backups, and ids that
   survive a rebuild.
3. Which boxes: campaign only (planned), or the range box as well?
