-- WPB-22960-pre: TeamStore (team + team_member).
--
-- Encodings mirror the Cassandra schema (cassandra-schema.cql: team, team_member):
--
--   * Permissions  -> two int8 columns (perms_self, perms_copy) via permsToInt
--   * enum domains -> int4 with the Cassandra values
--     (TeamStatus: 0..4, TeamBinding: binding = 1 | non_binding = 0,
--      TeamSearchVisibility: 0..1, UserLegalHoldStatus: 0..3)
--   * Icon         -> text, 'default' or the asset key
--
-- Cassandra writetimes that are consumed by the API are replaced by explicitly
-- maintained columns: @status_time@ (TeamData.tdStatusTime, set whenever the
-- status is written), @binding_time@ (TeamCreationTime, set on team creation)
-- and @perms_write_time@ (TeamMemberInfo.permissionsWriteTime, set whenever
-- the permissions are written).
--
-- NOTE: "user" is a reserved word in PostgreSQL; user-facing columns are named
-- user_id.

CREATE TABLE IF NOT EXISTS team (
    team          uuid PRIMARY KEY,
    creator       uuid NOT NULL,
    name          text NOT NULL,
    icon          text NOT NULL,
    icon_key      text,
    splash_screen text,
    status        int4 NOT NULL,
    status_time   timestamptz,
    binding       int4 NOT NULL,
    binding_time  timestamptz,
    search_visibility int4
);

CREATE TABLE IF NOT EXISTS team_member (
    team             uuid NOT NULL,
    user_id          uuid NOT NULL,
    perms_self       int8 NOT NULL,
    perms_copy       int8 NOT NULL,
    invited_by       uuid,
    invited_at       timestamptz,
    legalhold_status int4,
    perms_write_time       timestamptz NOT NULL,
    PRIMARY KEY (team, user_id)
);

-- User -> team lookups (Cassandra's user_team table). Billing members and
-- team admins are derived from the permission columns, not stored separately.
CREATE INDEX IF NOT EXISTS team_member_user_idx ON team_member (user_id, team);
