-- PostgreSQL storage for team notifications (WPB-22958).
-- No data is copied from Cassandra: switching galley's
-- postgresMigration.teamNotifications to postgresql starts with an empty table.
-- payload is the JSON-encoded notification payload (mirrors the Cassandra
-- blob column as bytea).
-- occurred_at is the RFC 4122 v1 timestamp of the notification id;
-- expires_at is occurred_at + 28 days (the Cassandra TTL).

CREATE TABLE IF NOT EXISTS team_notifications (
  team uuid NOT NULL,
  id uuid NOT NULL,
  payload bytea NOT NULL,
  occurred_at timestamptz NOT NULL,
  expires_at timestamptz NOT NULL,
  PRIMARY KEY (team, id)
);

-- read path: WHERE team = ? AND expires_at > now() ORDER BY occurred_at, id
CREATE INDEX IF NOT EXISTS team_notifications_team_occurred_at_idx
  ON team_notifications (team, occurred_at, id);

-- expired rows are deleted hourly by the background-worker job
-- team-notifications-expire: DELETE FROM team_notifications WHERE expires_at < now()
CREATE INDEX IF NOT EXISTS team_notifications_expires_at_idx
  ON team_notifications (expires_at);
