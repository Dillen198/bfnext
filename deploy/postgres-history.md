# bfdb's history in Postgres

bfdb can keep a copy of its history (rounds, kills, sorties, captures, deploys,
pilots, the combat log) in the PostgreSQL server the bot already uses, so it
can be asked questions in SQL. The design is in
[`docs/plans/postgres-history.md`](../docs/plans/postgres-history.md).

- **Off unless you set it up.** Without `history_pg_dsn` nothing changes.
- **bfdb's own database stays the real one.** Postgres can be stopped, wiped or
  removed at any time; bfdb carries on and fills it again.
- **It is not an archive.** A round deleted in bfdb is deleted here too.
- **The website does not read it yet.** It is for your own queries for now.

## Set it up

On the campaign box, as the Postgres administrator (`postgres`). Take the
folder and port of your own server.

1. Create the database and its two roles. The script stops at the first one
   that exists already and leaves it as it is.

   ```powershell
   & "C:\Program Files\PostgreSQL\18\bin\psql.exe" -h 127.0.0.1 -U postgres -f deploy\postgres-history.sql
   ```

2. Give each role a password; `psql` asks for it, so it lands in no file or
   history. Letters and digits only save you the escaping in step 3.

   ```powershell
   & "C:\Program Files\PostgreSQL\18\bin\psql.exe" -h 127.0.0.1 -U postgres -c "\password fowl_history"
   ```

   ```powershell
   & "C:\Program Files\PostgreSQL\18\bin\psql.exe" -h 127.0.0.1 -U postgres -c "\password fowl_reader"
   ```

3. In `fowlengine.yaml`, in the `bfdb:` block:

   ```yaml
   history_pg_dsn: "postgresql://fowl_history:PASSWORD@127.0.0.1:5432/fowl_history"
   ```

   In the password, write `@ : / % #` as `%40 %3A %2F %25 %23`. The address has
   to be this machine: the connection is not encrypted, and bfdb refuses any
   other. The bot hands the string to bfdb in its environment, and the
   dashboard shows it masked.

4. Restart bfdb.

**Never name the bot's own database.** bfdb refuses one that already has tables
in it, but use `fowl_history` and the question does not come up.

## What happens then

Changes are copied within a couple of seconds. Two minutes after the start bfdb
compares everything it has with Postgres and copies what is missing. The first
time, that is **all the history there is**. In the bfdb log:

```
history: tables are now version 1
history: kill_credits: 48211 rows compared in 16.2 s, 48211 added, 0 updated, 0 removed
history: Postgres matches bfdb, every table and round (21 s): rounds 14, ...
```

The last line is the one to wait for: the number of rows of every table agrees
for every single round. If it does not, a `differs` line names the rounds. A
row that cannot be copied is logged with the reason and counted, and does not
stop the rest.

The compare runs again after every start and once a day. On a day without a
crash it should have nothing to add, update or remove; if it regularly does,
something is wrong and worth reporting.

`GET /api/admin/health` (the ops role) has the same under `history`:
`connected`, `error`, `rows_waiting`, `last_copy` and the last `report`.

## Asking questions

Connect to `fowl_history` as `fowl_reader`, with pgAdmin or `psql`. It can read
everything and change nothing. The tables and columns are described in
[`001_tables.sql`](../bfdb/src/history/001_tables.sql).

**`fowl_reader` sees both sides**, the combat log of the round being played
included. It is for admins: never put it behind a public page.

Count kills in `kills`. `kill_credits` has a row for every pilot who shared one.

```sql
-- weapons by kills
SELECT weapon, count(*) AS kills, count(*) FILTER (WHERE victim_air) AS air
  FROM kills
 WHERE shooter_ucid IS NOT NULL
 GROUP BY weapon ORDER BY kills DESC;

-- one pilot, round by round
SELECT r.started, p.vehicle, p.air_kills, p.ground_kills, p.deaths, p.hours
  FROM pilot_rounds p JOIN rounds r USING (round_id)
 WHERE p.ucid = (SELECT ucid FROM pilots WHERE 'SomeName' = ANY (names) LIMIT 1)
 ORDER BY r.started DESC;

-- captures per side and round
SELECT round_id, side, count(*) FROM captures GROUP BY 1, 2 ORDER BY 1, 2;
```

Do not store `round_id`, `kill_id` and the like anywhere else: a stats rebuild
gives everything new ids.

## When something is off

| Log line | Meaning |
| --- | --- |
| `no BFDB_HISTORY_PG_DSN -- ... is off` | not configured |
| `the Postgres copy is OFF -- ...` | the setting is wrong; it says how |
| `Postgres copy interrupted, will retry: ...` | not reachable, or an error. Tried again every 5 to 60 s; nothing is lost meanwhile |
| `the database already holds N table(s)` | that is not an empty database: check the name in the setting |
| `they were made by a newer bfdb` | bfdb was rolled back. Update it again, or drop and recreate the database |

Player names and ucids are in here. Login tokens, IP addresses, bans and
sessions never are.

## Turn it off

Remove `history_pg_dsn` and restart bfdb. To remove the copy as well, for good,
as `postgres`:

```sql
DROP DATABASE fowl_history;
DROP ROLE fowl_history;
DROP ROLE fowl_reader;
```

It needs no backup: bfdb can make it again. The bot's own backup does not
include it.
