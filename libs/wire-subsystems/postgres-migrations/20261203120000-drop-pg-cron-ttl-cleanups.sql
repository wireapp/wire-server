-- Expired oauth_auth_code and user_cookies rows are now purged by periodic
-- Arbiter jobs of background-worker (expirations queue, jobs
-- expire-oauth-auth-code and expire-user-cookies), so the pg_cron jobs of the
-- same names scheduled by 20261127110318-oauth-auth-code-ttl-cleanup and
-- 20261110121000-user-cookies-ttl-cleanup are removed.
-- Without pg_cron (or without the jobs) this is a no-op. Only jobs owned by
-- the migrating role (which scheduled them) are touched. A failure to
-- unschedule must not fail boot: a leftover job only duplicates the work of
-- the background-worker jobs.
DO $mig$
DECLARE
  job_name text;
BEGIN
  IF EXISTS (SELECT 1 FROM pg_extension WHERE extname = 'pg_cron') THEN
    FOREACH job_name IN ARRAY ARRAY['expire-oauth-auth-code', 'expire-user-cookies'] LOOP
      BEGIN
        -- Selects nothing (and unschedules nothing) when the job does not exist.
        PERFORM cron.unschedule(jobid) FROM cron.job WHERE cron.job.jobname = job_name AND cron.job.username = current_user;
      EXCEPTION WHEN OTHERS THEN
        RAISE WARNING 'could not unschedule pg_cron job %: % (remove it manually with %)', job_name, SQLERRM, format('SELECT cron.unschedule(%L)', job_name);
      END;
    END LOOP;
  END IF;
END
$mig$;
