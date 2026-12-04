ALTER TABLE wire_user
  ADD COLUMN IF NOT EXISTS virtual_background_key text,
  ADD COLUMN IF NOT EXISTS virtual_background_size integer;
