-- WPB-30700: expired user_cookies rows are now purged by the periodic
-- expire-user-cookies Arbiter job of background-worker (expirations queue;
-- ADR 0005: TTL deletions via Arbiter recurring jobs), so the pg_cron job of
-- the same name scheduled by 20261110121000-user-cookies-ttl-cleanup is
-- removed. The indexes created by that migration are kept: the Arbiter job uses
-- the same predicate.
-- Without pg_cron (or without the job) this is a no-op. Only the job of this
-- database owned by the migrating role (which scheduled it) is touched, so
-- other databases sharing the pg_cron cluster keep theirs. A failure to
-- unschedule must not fail boot: a leftover job only duplicates the work of
-- the background-worker job.
DO $mig$
BEGIN
  IF EXISTS (SELECT 1 FROM pg_extension WHERE extname = 'pg_cron') THEN
    BEGIN
      -- Selects nothing (and unschedules nothing) when the job does not exist.
      PERFORM cron.unschedule(jobid) FROM cron.job WHERE jobname = 'expire-user-cookies' AND username = current_user AND database = current_database();
    EXCEPTION WHEN OTHERS THEN
      RAISE WARNING 'could not unschedule pg_cron job expire-user-cookies: % (remove it manually with SELECT cron.unschedule(''expire-user-cookies''))', SQLERRM;
    END;
  END IF;
END
$mig$;
