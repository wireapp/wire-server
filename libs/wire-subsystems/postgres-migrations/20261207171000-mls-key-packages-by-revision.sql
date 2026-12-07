CREATE TABLE mls_key_packages_by_revision (
  user_id uuid NOT NULL,
  client text NOT NULL,
  revision uuid NOT NULL,
  cipher_suite int NOT NULL,
  ref bytea NOT NULL,
  data bytea NOT NULL,
  PRIMARY KEY (user_id, client, revision, cipher_suite, ref)
);
