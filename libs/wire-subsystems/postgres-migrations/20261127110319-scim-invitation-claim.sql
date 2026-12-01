-- Claim statuses: 0 = reserved, 1 = completed.
CREATE TABLE scim_invitation_claim (
  team UUID NOT NULL,
  email TEXT NOT NULL,
  invitation UUID NOT NULL,
  claim_status INTEGER NOT NULL,
  PRIMARY KEY (team, email)
);
