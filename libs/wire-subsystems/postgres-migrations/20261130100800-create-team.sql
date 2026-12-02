-- WPB-22956: team metadata columns beyond WPB-22960-pre's team table
-- (20261130100700-team-store.sql creates @team@; the TeamStore Postgres
-- interpreter in use is WPB-22960-pre's Wire.TeamStore.Postgres).
--
-- Encodings mirror the Cassandra schema (cassandra-schema.cql: team): every
-- column that Cassandra exposes a writetime for is mirrored by a nullable
-- @*_time@ column holding that writetime (@status_time@ and @binding_time@
-- already exist since WPB-22960-pre), plus the Cassandra @deleted@ flag.
-- Additive only: nullable columns, or a constant default.
ALTER TABLE team ADD COLUMN IF NOT EXISTS name_time timestamptz;
ALTER TABLE team ADD COLUMN IF NOT EXISTS icon_time timestamptz;
ALTER TABLE team ADD COLUMN IF NOT EXISTS icon_key_time timestamptz;
ALTER TABLE team ADD COLUMN IF NOT EXISTS splash_screen_time timestamptz;
ALTER TABLE team ADD COLUMN IF NOT EXISTS deleted boolean NOT NULL DEFAULT false;
ALTER TABLE team ADD COLUMN IF NOT EXISTS search_visibility_time timestamptz;
