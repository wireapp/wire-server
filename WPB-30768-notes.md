# WPB-30768 session notes

Ticket: `WPB-30768.md`.  Incident write-up: `tmp/confluence-3535274112.html`.
Related: WPB-30766 (torn MLS self-conv write in galley), WPB-30767 (no DLQ).

## Findings

- `pendingActivationCleanup` (`services/brig/src/Brig/Run.hs`) runs in **brig**,
  not galley; galley never reads `users_pending_activation`.
- The scan is paged (cql-io `paginate`, page size believed 10000, unverified).
  Brig heap blowup from the scan: unlikely.
- Enqueue then `removeMultiple`: if brig dies in between, rows stay and get
  re-enqueued next pass (duplicate deletes, not inconsistency).  Real risk:
  `DELETE ... WHERE user IN ?` with a full page times out -> pass throws after
  enqueueing -> `startPeriodicCleanup` retries after 60s -> re-enqueue loop,
  per replica.
- Queue is SQS/Stomp (`services/brig/src/Brig/DeleteQueue/Interpreter.hs`), not
  in brig memory.  `Wire.DeleteQueue.InMemory` is test-only and already in
  wire-subsystems.  Decided **not** to move the real interpreter (depends on
  `Brig.AWS`, `Brig.Queue.Stomp`; `QueueEnv` shared with consumer).
- Consumer `AWS.listen` (`services/brig/src/Brig/AWS.hs:166`): 10 msgs per
  poll, `mapConcurrently`, waits for the whole batch -> <= 10 concurrent
  `DELETE /i/user` per brig pod.  Cohort size only sets the *duration* of load
  on galley, not its concurrency.
- Inconsistency actually observed is galley-side (WPB-30766): galley OOM
  between the two writes of `createConversation`.
- Open: why bounded concurrency OOMs galley on `rmUser` for never-activated
  users -> profile galley.

## Fix ideas (not started)

1. Enqueue-side pacing / per-pass cap in `pendingActivationCleanup` /
   `deleteUsersNoVerify`.
2. Optional backpressure on queue depth (SQS `GetQueueAttributes`), like
   pending-cleanup 0.1.3's `QUEUE_BACKLOG_LIMIT`.
3. First pass delayed, fixed interval instead of `randomRIO (0.5t, t)`.
4. Make the hardcoded 10 in `AWS.listen` configurable (limits galley directly).
5. Unit tests: extract pass logic into wire-subsystems, use mock interpreters,
   test cap/pacing/ordering (write cap test first, red).
   Leader election / cron: later.

## Changes made

- `Makefile`: `make cr-heapprof` = `cr` with `RTS_OPTS_galley='-hT -i0.2 -l'`.
- `integration/test/Testlib/ModService.hs` (`createServiceInstance`): env var
  `RTS_OPTS_<service>` appends `+RTS ... -ol<service>@<domain>.eventlog -RTS`.
- `integration/test/Test/Spar.hs`: `testPendingActivationCleanupDeletesExpiredCohort`
  (20 SCIM users, 2s expiry, eventually none pending).  Compiles; **not run**.
  Weakness: passes trivially if the endpoint filters deleted users.
- `galley-rmuser-load.sh` (moved by human from `tmp/` to repo root, staged):
  concurrent `DELETE /i/user` with random `Z-User` against galley :8085,
  prints status-code histogram.  Its usage comment still says `tmp/...`.

The test and the load script are independent: the test starts its own
dynamic backend (`withModifiedBackend`), the script hits the `make cr` galley.

## Next steps

1. Set `optimization: True` in `cabal.project.local` (currently `-O0`).
2. `make cr-heapprof`; `./galley-rmuser-load.sh 10000 10` (and e.g. 40);
   stop backend; `eventlog2html services/galley/galley@example.com.eventlog`.
3. Check status histogram: if random uids produce errors, need real users.
4. If no growth reproduces: extend the test into a real cohort generator
   (cohort size from env, invitation timeout > creation phase, short cleanup
   interval) and run with `RTS_OPTS_galley=... TEST_INCLUDE=... make ci-fast package=integration`.
5. Escalate profiling if needed: `-hi` (`-finfo-table-map
   -fdistinct-constructor-tables`), then full profiling (`-hr` retainers).
