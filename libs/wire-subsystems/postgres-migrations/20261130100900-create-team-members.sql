-- WPB-22957: team member objects beyond WPB-22960-pre's team store
-- (20261130100700-team-store.sql creates the team and team_member tables and the team_member_user_idx index; the team member Postgres interpreter in use is WPB-22960-pre's Wire.TeamMemberStore.Postgres and Wire.TeamStore.Postgres).
--
-- Additive only:
--   * perms_write_time default: the column maintains Cassandra's
--     writetime(perms), set to now() on direct permission writes and served
--     as TeamMemberInfo.permissionsWriteTime
ALTER TABLE team_member ALTER COLUMN perms_write_time SET DEFAULT now();
