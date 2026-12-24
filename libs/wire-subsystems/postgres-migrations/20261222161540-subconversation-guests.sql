-- Call guests: local users invited into a subconversation (the conference
-- call of an MLS 1:1 conversation) without being members of the parent.
CREATE TABLE IF NOT EXISTS subconversation_guests (
  conv uuid NOT NULL,
  subconv text NOT NULL,
  user_id uuid NOT NULL,
  inviter_id uuid NOT NULL,
  inviter_domain text NOT NULL,
  created_at timestamptz NOT NULL,
  expires_at timestamptz NOT NULL,
  PRIMARY KEY (conv, subconv, user_id)
);

-- Serves the expire-call-guests cleanup of the background-worker.
CREATE INDEX IF NOT EXISTS subconversation_guests_expires_at_idx ON subconversation_guests (expires_at);

-- Finds the calls a user is a guest of, when the user is deleted.
CREATE INDEX IF NOT EXISTS subconversation_guests_user_idx ON subconversation_guests (user_id);
