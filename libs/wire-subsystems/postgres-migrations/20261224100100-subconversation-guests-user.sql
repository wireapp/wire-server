-- Finds the calls a user is a guest of, when the user is deleted.
CREATE INDEX IF NOT EXISTS subconversation_guests_user_idx ON subconversation_guests (user_id);
