-- One-time setup for bfdb's copy of its history in Postgres.
-- Steps, passwords and removal: deploy/postgres-history.md.
--
-- Run it with psql as a Postgres administrator. It creates one database and
-- two roles and touches nothing else; on a server where they exist already it
-- stops at the first line. bfdb creates the tables itself.

\set ON_ERROR_STOP on

-- bfdb's own role. The limits keep room on the server for the bot; bfdb
-- lifts the statement limit for its own connection.
CREATE ROLE fowl_history LOGIN CONNECTION LIMIT 5;
ALTER ROLE fowl_history SET statement_timeout = '5s';
ALTER ROLE fowl_history SET lock_timeout = '2s';

-- For reports: may read, may not write.
CREATE ROLE fowl_reader LOGIN CONNECTION LIMIT 5;
ALTER ROLE fowl_reader SET statement_timeout = '30s';
ALTER ROLE fowl_reader SET default_transaction_read_only = on;

CREATE DATABASE fowl_history OWNER fowl_history ENCODING 'UTF8' TEMPLATE template0;
REVOKE ALL ON DATABASE fowl_history FROM PUBLIC;
GRANT CONNECT ON DATABASE fowl_history TO fowl_reader;

\connect fowl_history
REVOKE ALL ON SCHEMA public FROM PUBLIC;
ALTER SCHEMA public OWNER TO fowl_history;
GRANT USAGE ON SCHEMA public TO fowl_reader;
-- Every table and view bfdb makes from now on.
ALTER DEFAULT PRIVILEGES FOR ROLE fowl_history IN SCHEMA public
    GRANT SELECT ON TABLES TO fowl_reader;
