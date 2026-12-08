-- The background-worker job 'expire-team-invitations' deletes expired
-- invitations in batches filtered on expires_at; team_invitation fills fast
-- (one row per invite), so index the delete predicate.
CREATE INDEX IF NOT EXISTS team_invitation_expires_at_idx ON team_invitation (expires_at);
