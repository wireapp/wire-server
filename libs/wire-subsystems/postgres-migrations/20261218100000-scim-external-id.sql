CREATE TABLE IF NOT EXISTS scim_external (
  team uuid NOT NULL,
  external_id text NOT NULL,
  user_id uuid NOT NULL,
  creation_status int4,
  PRIMARY KEY (team, external_id)
);
