-- Serves the expire-call-guests cleanup of the background-worker.
CREATE INDEX IF NOT EXISTS subconversation_guests_expires_at_idx ON subconversation_guests (expires_at);
