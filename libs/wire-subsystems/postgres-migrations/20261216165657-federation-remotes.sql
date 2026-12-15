CREATE TABLE IF NOT EXISTS federation_remotes (
  domain text PRIMARY KEY,
  search_policy integer NOT NULL,
  restriction integer NOT NULL,
  CHECK (restriction IN (0, 1))
);