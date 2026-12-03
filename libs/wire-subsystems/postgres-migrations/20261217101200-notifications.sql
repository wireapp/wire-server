-- Migration of user notifications from Cassandra to PostgreSQL (WPB-22971).
-- Mirrors the Cassandra `notifications` / `notification_payload` tables
-- (gundeck keyspace). `user` is a reserved word in PostgreSQL, so the column
-- is renamed `user_id`. `clients` (Cassandra set<text>) becomes text[].
-- The bytea columns hold the encoded payload bytes verbatim. occurred_at is
-- the RFC 4122 v1 timestamp of the notification id (payload ids are v4 and
-- anchor at the write time); expires_at plays the role of the Cassandra row
-- TTL.

CREATE TABLE IF NOT EXISTS notifications (
  user_id uuid NOT NULL,
  id uuid NOT NULL,
  payload bytea,
  payload_ref uuid,
  payload_ref_size int4,
  clients text[] NOT NULL DEFAULT '{}',
  occurred_at timestamptz NOT NULL,
  expires_at timestamptz NOT NULL,
  PRIMARY KEY (user_id, id)
);

-- read path: WHERE user_id = ? AND expires_at > now() ORDER BY occurred_at, id
CREATE INDEX IF NOT EXISTS notifications_user_occurred_at_idx
  ON notifications (user_id, occurred_at);

-- TTL garbage collection: the background-worker expire-notifications job deletes rows with expires_at < now()
CREATE INDEX IF NOT EXISTS notifications_expires_at_idx
  ON notifications (expires_at);

CREATE TABLE IF NOT EXISTS notification_payload (
  id uuid PRIMARY KEY,
  payload bytea NOT NULL,
  occurred_at timestamptz NOT NULL,
  expires_at timestamptz NOT NULL
);

-- TTL garbage collection (background-worker expire-notification-payloads job).
-- A payload row gets the expires_at of the notification rows referencing it.
CREATE INDEX IF NOT EXISTS notification_payload_expires_at_idx
  ON notification_payload (expires_at);
