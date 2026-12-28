-- bfdb's history in Postgres: one table per bfdb tree, one row per tree row.
-- docs/plans/postgres-history.md says why; project.rs fills the columns.
--
-- Every table has src_key (the row's key in bfdb) and row_hash (of the copied
-- columns). They are bfdb's: it finds missing, stale and left-over rows by
-- them. Sides are 'blue', 'red' or 'neutral'. A ucid is 32 hex digits.
--
-- bfdb owns every row here. Anything edited by hand is put back.

CREATE TABLE rounds (
    src_key  bytea PRIMARY KEY,
    row_hash bigint NOT NULL,
    round_id bigint NOT NULL,
    scenario text NOT NULL,
    started  timestamptz NOT NULL,
    ended    timestamptz,
    winner   text
);
CREATE INDEX rounds_round ON rounds (round_id);

CREATE TABLE round_instances (
    src_key  bytea PRIMARY KEY,
    row_hash bigint NOT NULL,
    round_id bigint NOT NULL,
    instance text NOT NULL
);
CREATE INDEX round_instances_instance ON round_instances (instance, round_id);

CREATE TABLE round_names (
    src_key  bytea PRIMARY KEY,
    row_hash bigint NOT NULL,
    round_id bigint NOT NULL,
    name     text NOT NULL
);
CREATE INDEX round_names_round ON round_names (round_id);

-- One row per credited shooter, so a shared kill has several. Count kills in
-- the `kills` view. weapon and shooter_type are this shooter's own; finished
-- marks the shooter whose shot was the last to hit.
CREATE TABLE kill_credits (
    src_key      bytea PRIMARY KEY,
    row_hash     bigint NOT NULL,
    round_id     bigint NOT NULL,
    kill_id      bigint NOT NULL,
    at           timestamptz NOT NULL,
    shooter_ucid text,
    shooter_unit bigint,
    shooter_side text,
    shooter_type text,
    weapon       text,
    finished     boolean NOT NULL,
    victim_ucid  text,
    victim_side  text NOT NULL,
    victim_type  text,
    victim_air   boolean NOT NULL,
    dead         jsonb NOT NULL
);
CREATE INDEX kill_credits_round ON kill_credits (round_id, at DESC);
CREATE INDEX kill_credits_shooter ON kill_credits (shooter_ucid, at DESC)
    WHERE shooter_ucid IS NOT NULL;
CREATE INDEX kill_credits_victim ON kill_credits (victim_ucid, at DESC)
    WHERE victim_ucid IS NOT NULL;

-- One row per kill, credited to whoever finished it. round_id is in the
-- DISTINCT ON only so that asking for one round uses its index.
CREATE VIEW kills AS
    SELECT DISTINCT ON (round_id, kill_id)
           kill_id, round_id, at, shooter_ucid, shooter_unit, shooter_side,
           shooter_type, weapon, victim_ucid, victim_side, victim_type,
           victim_air
      FROM kill_credits
     ORDER BY round_id, kill_id, finished DESC, src_key;

CREATE TABLE sorties (
    src_key   bytea PRIMARY KEY,
    row_hash  bigint NOT NULL,
    ucid      text NOT NULL,
    round_id  bigint NOT NULL,
    sortie_id bigint NOT NULL,
    vehicle   text NOT NULL,
    takeoff   timestamptz NOT NULL,
    land      timestamptz
);
CREATE INDEX sorties_pilot ON sorties (ucid, takeoff DESC);
CREATE INDEX sorties_round ON sorties (round_id);
CREATE INDEX sorties_vehicle ON sorties (vehicle);

CREATE TABLE captures (
    src_key    bytea PRIMARY KEY,
    row_hash   bigint NOT NULL,
    round_id   bigint NOT NULL,
    capture_id bigint NOT NULL,
    at         timestamptz NOT NULL,
    objective  text NOT NULL,
    side       text NOT NULL,
    by_ucids   text[] NOT NULL
);
CREATE INDEX captures_round ON captures (round_id, at);
CREATE INDEX captures_by ON captures USING gin (by_ucids);

CREATE TABLE deploys (
    src_key    bytea PRIMARY KEY,
    row_hash   bigint NOT NULL,
    ucid       text NOT NULL,
    round_id   bigint NOT NULL,
    deploy_id  bigint NOT NULL,
    at         timestamptz NOT NULL,
    deployable text NOT NULL,
    aircraft   text,
    method     text
);
CREATE INDEX deploys_round ON deploys (round_id, at);
CREATE INDEX deploys_pilot ON deploys (ucid, at DESC);

-- A pilot's counters in one aircraft in one round.
CREATE TABLE pilot_rounds (
    src_key          bytea PRIMARY KEY,
    row_hash         bigint NOT NULL,
    ucid             text NOT NULL,
    vehicle          text NOT NULL,
    round_id         bigint NOT NULL,
    air_kills        bigint NOT NULL,
    ground_kills     bigint NOT NULL,
    captures         bigint NOT NULL,
    repairs          bigint NOT NULL,
    supply_transfers bigint NOT NULL,
    troops           bigint NOT NULL,
    farps            bigint NOT NULL,
    deploys          bigint NOT NULL,
    actions          bigint NOT NULL,
    deaths           bigint NOT NULL,
    hours            real,
    donated_points   bigint NOT NULL
);
CREATE INDEX pilot_rounds_pilot ON pilot_rounds (ucid);
CREATE INDEX pilot_rounds_round ON pilot_rounds (round_id);

-- A pilot's lifetime counters. names is oldest first.
CREATE TABLE pilots (
    src_key          bytea PRIMARY KEY,
    row_hash         bigint NOT NULL,
    ucid             text NOT NULL,
    names            text[] NOT NULL,
    air_kills        bigint NOT NULL,
    ground_kills     bigint NOT NULL,
    captures         bigint NOT NULL,
    repairs          bigint NOT NULL,
    supply_transfers bigint NOT NULL,
    troops           bigint NOT NULL,
    farps            bigint NOT NULL,
    deploys          bigint NOT NULL,
    actions          bigint NOT NULL,
    deaths           bigint NOT NULL,
    hours            real,
    donated_points   bigint NOT NULL
);
CREATE INDEX pilots_ucid ON pilots (ucid);

-- Both sides' combat logs, including the round being played: secret from the
-- other side until it ends.
CREATE TABLE combat_log (
    src_key   bytea PRIMARY KEY,
    row_hash  bigint NOT NULL,
    round_id  bigint NOT NULL,
    at        timestamptz NOT NULL,
    side      text NOT NULL,
    kind      text NOT NULL,
    text      text NOT NULL,
    pos       double precision[],
    formation bigint
);
CREATE INDEX combat_log_round ON combat_log (round_id, at);

-- DCS's own kill events, which the bot passes on. Player kills only.
CREATE TABLE dcs_kills (
    src_key         bytea PRIMARY KEY,
    row_hash        bigint NOT NULL,
    round_id        bigint NOT NULL,
    at              timestamptz NOT NULL,
    killer_ucid     text NOT NULL,
    killer_type     text NOT NULL,
    killer_side     text NOT NULL,
    victim_ucid     text,
    victim_type     text NOT NULL,
    victim_side     text NOT NULL,
    victim_category text,
    weapon          text
);
CREATE INDEX dcs_kills_round ON dcs_kills (round_id, at);
CREATE INDEX dcs_kills_killer ON dcs_kills (killer_ucid, at DESC);
