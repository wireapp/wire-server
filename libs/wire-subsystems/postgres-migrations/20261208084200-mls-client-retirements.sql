-- Reserve a fresh package scope when an MLS client is deleted.
CREATE TABLE mls_client_retirements (
  user_id uuid NOT NULL,
  client_id text NOT NULL,
  next_revision uuid NOT NULL,
  PRIMARY KEY (user_id, client_id)
);
