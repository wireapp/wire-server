-- Claim statuses: 0 = reserved, 1 = completed.
CREATE TABLE scim_invitation_claim (
  team UUID NOT NULL,
  email TEXT NOT NULL,
  invitation UUID NOT NULL,
  claim_status INTEGER NOT NULL,
  expires_at TIMESTAMPTZ NOT NULL,
  PRIMARY KEY (team, email)
);

CREATE INDEX scim_invitation_claim_expiry_idx ON scim_invitation_claim (expires_at, team, email);
