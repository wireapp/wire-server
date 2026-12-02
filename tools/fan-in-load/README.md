# Fan-in load driver

The driver exercises the notification APIs on a dedicated test backend. One
process provisions the fixtures, one producer controls the total event rate,
and one or more consumer processes hold disjoint sets of device WebSockets.
Workers can run on laptops or as processes inside the namespace.
[Fan-in notification paths](notification-paths.md) · [Legacy notification paths](legacy-notification-paths.md)

The wire-server Nix development environment includes Go. You can also build
from this directory with any Go installation at version 1.23 or later.

```sh
go build -o fan-in-load .
```

Run the commands below from the directory containing the binary. Use Go's
`GOOS` and `GOARCH` to build for another platform. Each run gets its own
directory for manifests and logs.

## Connect to the test backend

For a local smoke run, start these port forwards in separate terminals using
the backend integration tests kubeconfig. The example targets the Terraform
preview with one Cannon pod.

```sh
kubectl -n fan-in-wpb-26311 port-forward service/brig 18082:8080
kubectl -n fan-in-wpb-26311 port-forward service/gundeck 18084:8080
kubectl -n fan-in-wpb-26311 port-forward pod/cannon-0 18085:8080
```

The driver uses private test service endpoints and asserts synthetic user
identities directly as the integration tests do. Keep those endpoints private.
Each laptop running consumers needs access to the same Cannon pod and can have
its own local port forward. For capacity measurements, run workers inside the
test namespace to avoid measuring the port-forward path and laptop network.

## Provision and run

Edit the scenario once to set the topology, service addresses, and traffic.
The example provisions two devices across two workers. `members_per_team`
includes the owner. Each configured conversation is modeled as a synthetic
MLS epoch stream with a group ID and device membership in Gundeck.
Conversation sizes cycle through the supplied list, and the seed controls
member selection. [Example scenario](scenarios/scenario.example.json)

```sh
export SCENARIO=scenarios/scenario.example.json
export RUN_DIR=results/smoke-run
./fan-in-load setup -scenario "$SCENARIO"
```

Setup provisions the fixtures and writes the manifests to the new directory
given by `RUN_DIR`. Set the same `RUN_DIR` in each terminal. Run setup once.
Each worker manifest contains its own devices,
Cannon address, and journal filename. If workers use different Cannon
addresses, set `run.worker_cannon` to one URL per shard. Use the same number
of entries as `shards`.

The driver sends one single-tag ACK per event. Cannon treats each ACK as
cumulative within that event's stream. The report includes `ack_frames_sent`
and `events_acked` from successful client writes.

Set `worker.ack_delay_ms` to compare immediate ACKs
with a fixed delay after each event is received. Omit it or set it to `0`
for immediate ACKs. Set `run.ack_delay_ms` in a scenario to copy the delay
to all worker manifests when provisioning fixtures.

Start the worker manifests in separate terminals or copy each one to its
assigned machine. Its journal is written alongside its manifest.

```sh
./fan-in-load run "$RUN_DIR/online-worker-0.json"
./fan-in-load run "$RUN_DIR/online-worker-1.json"
```

Wait for all workers to print `ready`, then start the producer from another
terminal. The scenario's `team_percent` sets the team-wide event share.
`hot_conversations` selects the largest conversations, and `hot_percent`
sets their share of conversation traffic. `lanes` bounds parallel publishing
across streams and defaults to four. The achieved rate can fall if endpoints
slow down.

```sh
./fan-in-load run "$RUN_DIR/online-producer.json"
```

The producer and workers print progress every five seconds and a final count
when they stop. The producer shows completed attempts, accepted publishes,
and errors. Workers show deliveries, syncs, and errors. A reconnect can add
another sync for a device.

Allow delivery to drain, then stop the workers with Ctrl-C so they close their
sockets and flush their journals. If the scenario includes an `offline`
phase, run its producer while the workers are disconnected. Then start the
catch-up workers and stop each after it prints `ready`.

```sh
./fan-in-load run "$RUN_DIR/offline-producer.json"
./fan-in-load run "$RUN_DIR/catch-up-worker-0.json"
./fan-in-load run "$RUN_DIR/catch-up-worker-1.json"
```

Copy any remote worker journals into the run directory alongside the report
manifest. The report manifest already lists every expected journal. Run it to
save `$RUN_DIR/report.json`. Missing journals are listed by filename.

```sh
./fan-in-load run "$RUN_DIR/report.manifest.json"
```

The report checks expected, missing, duplicate, and unexpected deliveries
per run. It reports achieved publish attempt rate, publish and wake-up
latency, online delivery and catch-up latency, and connection and
acknowledgement send errors. For distributed online latency, synchronize
worker and producer clocks. Compare results per shard and record the worker
CPU and network utilization separately.

For larger runs, vary connected device count, publish rate, group sizes,
and payload bytes independently. Increase reconnect pressure by stopping
and restarting multiple initialized shards together. In direct mode the
online producer sends the wake-up with the stream's recipients to Cannon.
With `FAN_IN_AUTOMATIC_WAKEUPS=true`, Gundeck enqueues the wake-up in Arbiter
and the background worker resolves online recipients. Both modes exercise
ingestion, storage, Cannon delivery, and acknowledgements. End-user publication
through Brig and Galley and client encryption are outside this workload.
The driver exercises team and synthetic MLS epoch streams. User, individual
client, and local or remote connection streams are outside its traffic mix.

The larger scenario uses four 32-member teams, 256 devices, and
160 conversations with 2 to 32 members each. It sends 600 events at
5 publishes/s over about two minutes, with 1% team-wide traffic. Set
`SCENARIO=scenarios/scenario.larger.json` and `RUN_DIR=results/larger-run`, then follow the
online steps above.
[Larger scenario](scenarios/scenario.larger.json)

### Diagnose disconnects

Keep the Cannon image, memory limit, and PostgreSQL pool fixed across these
runs. Compare worker socket errors, replay counts, and delivery latency.

| Scenario | Connected devices | Workload |
|---|---:|---|
| [Idle sockets](scenarios/scenario.idle-256.json) | 256 | No publishes for three minutes after synchronization |
| [More devices, light traffic](scenarios/scenario.256-at-1.json) | 256 | 120 events at 1 publish/s |
| [More devices, double the rate](scenarios/scenario.256-at-2.json) | 256 | 240 events at 2 publishes/s |
| [Fewer devices, higher rate](scenarios/scenario.64-at-5.json) | 64 | 600 events at 5 publishes/s |

Use the same setup and report commands with a different `RUN_DIR` for
each scenario. In the idle scenario, run the online producer manifest as
usual. It holds the measurement window open without publishing. The report
counts socket errors during that window and fails if any occur.

To compare client latency with Cannon's timings, scrape `/i/metrics` after
workers are ready and again after delivery drains. Use the Cannon pod that
handles the workers' sockets.

```sh
kubectl --context backend-integration-tests -n fan-in-wpb-26311 \
  exec fan-in-driver -- wget -qO- http://cannon-0.cannon:8080/i/metrics \
  | rg '^wire_cannon_fan_in_'
```

The timing histograms have the
`wire_cannon_fan_in_` prefix and cover wake-to-read delay, read lock wait,
membership refresh, fetching streams, and WebSocket writes. Compare the
increase in each histogram bucket and use `read_batch_events` to count
reads that returned zero notifications. Wake-to-read already includes
lock wait. Read and write histograms also include batches triggered by
catch-up and acknowledgements, so compare their distributions separately.

## Repeat a run

Stop the producer and all workers first. With `RUN_DIR` set to the existing
run directory, clear the generated journals and report:

```sh
./fan-in-load clean
```

Clean preserves the manifests and their fixture IDs and assigns a fresh run
ID. Start the workers again and wait for `ready` before publishing. Workers
acknowledge any prior backlog during catch-up and count only events tagged
with the new run ID. For remote workers, copy the refreshed manifests to
their machines and remove those workers' previous journals before rerunning.

Run setup with a new `RUN_DIR` when you want fresh fixtures or separate
results. Remove the fixtures with the disposable test deployment after
collecting the results.

## Run and collect in Kubernetes

Run these commands from this directory. The wrapper can find the kubeconfig
and login tools through the linked Cailleach checkout. Load Cailleach's
direnv environment if your credentials are supplied there.

If your checkout is elsewhere, set `CAILLEACH_ROOT` to its absolute path.
An explicit
`KUBECONFIG` takes precedence over the checkout's kubeconfig. A configured
shell with `kubectl` and its credential helper can use `KUBECONFIG` directly.

```sh
RUN_DIR=larger-in-cluster ./run-in-cluster scenarios/scenario.larger.json
```

The wrapper stores results in the Git-ignored `results/larger-in-cluster/`
directory. A bare `RUN_DIR` name is relative to `results/`. You can also pass
a path, such as `RUN_DIR=results/another-run`.

The wrapper builds the Linux AMD64 driver, starts a temporary non-root pod
in `fan-in-wpb-26311`, and uses in-cluster service addresses. The driver
waits for the workers to synchronize, publishes the workload, and checks
for all expected deliveries before stopping the workers. Readiness is
bounded to two minutes per phase and delivery drain to one minute per phase.
The workload has a 30-minute time limit.

To reuse existing fixtures, pass the directory containing their manifests.
The wrapper copies those manifests and gives the new attempt its own run ID.

```sh
RUN_DIR=larger-in-cluster-retry ./run-in-cluster results/larger-in-cluster
```

To compare two Cannon pods under the same workload, scale the Cannon StatefulSet
to two ready replicas and replay the manifests with the wake-up worker enabled.
The runner assigns shards to `cannon-0` and `cannon-1` in turn. Use at least two
shards and keep the number of wake-up workers fixed for the comparison.

```sh
RUN_DIR=larger-two-cannons CANNON_REPLICAS=2 FAN_IN_AUTOMATIC_WAKEUPS=true \
  ./run-in-cluster results/larger-in-cluster
```

In this mode the driver leaves wake-ups to the background worker and saves
diagnostics for both pods as `cannon.diagnostics.json` and
`cannon-1.diagnostics.json`.

Automatic wake-ups require `background-worker.fanIn.enabled: true` and
compatible Cannon, Gundeck, Galley, and background-worker images. The wrapper
also saves `wakeup.diagnostics.json` with queue wait and execution timings
for each worker. Counts are job attempts and can include retries. The raw
metrics are retained for each worker, and deltas are unavailable if it
restarts or is replaced during the run.

The wrapper collects the worker and producer journals, report when available,
runner log, exit code, Cannon metrics, and Cannon pod status before and after
the run. `cannon.diagnostics.json` records the count and timestamps of observed
`PongTimeout` log entries, PostgreSQL pool counter deltas, and whether the Cannon
pod restarted or was replaced. Counter deltas are `null` across restarts or
replacements and when either counter sample is missing or the counter decreased.

The wrapper samples CPU usage for the Cannon container through Kubernetes
approximately every 15 seconds while monitoring the run and once when it
finishes. `cannon.cpu.jsonl` retains each sample's timestamp and measurement
window. The `cpu_usage` summary reports the mean and highest sampled usage
in millicores, using distinct samples timestamped within the run window.
These are rolling samples. If the Kubernetes Metrics API is unavailable,
the wrapper still collects the remaining results. A wrapper interruption
discards its unsaved CPU samples. Resumed collection records any new samples.

For CPU diagnosis, run `scenario.idle-256.json` and `scenario.256-at-5.json`
with the same Cannon image, runtime flags, and replica count. Wait until
the sockets have synchronized before sampling the Cannon process. Sample
again during steady publishing, excluding fixture setup and delivery drain.
Pod snapshots record the node name so the capture can be matched to the
node's CPU and throttling metrics.

`rts` in the diagnostics uses before/after scrapes of Cannon's cumulative
GHC counters. It reports allocated bytes, GC count and elapsed time, the
average cores spent in GC and in the mutator, and GC's fraction of those two
CPU totals. A restart, replacement, or missing CPU counter makes the RTS
comparison unavailable. The fraction describes GHC runtime CPU, while
`cpu_usage` measures the whole container using Kubernetes rolling samples.

`ack_timings` in the same file summarizes the notification ACK path in Cannon.
Each timing includes a sample count, a mean in seconds, and the upper edge of
the p95 histogram bucket. `lock_wait` and `processing` measure successful ACK
handling. `refresh` and `refresh_membership` measure access checks for streams
whose cursors can advance. ACKs that cannot advance a cursor skip those checks.
`persist` measures the pass that writes cursor advances and removes their
acknowledged deliveries from the pending set.

`read_refresh_timings` breaks down backlog read refresh by phase. Membership
covers client ownership and authorized team, connection, and epoch lookups.
Cursors covers loading stream heads, initializing cursors where needed, and
checking retention. Older Cannon images also report cursor checks under
`ack_timings.refresh_cursors`.

The percentile is `null` when there are no samples or p95 falls above the
largest finite bucket. The timings require a Cannon image with the corresponding
ACK histograms. Missing histograms produce `null` timing values.

Cannon's `fanInAckBatchSize` defaults to `1`. For the server-side batching
comparison, keep workers on immediate single ACKs and set
`cannon.config.fanInAckBatchSize` to `32` in the Helm values. Cannon reads the
setting on startup. Both settings use the same socket reader and bounded
queue. Cannon processes ACKs already queued when it acquires the session
lock, up to the configured size, with no batching timer. Compare
`ack_batching` in the diagnostics for completed batches, ACK frames processed,
and mean frames per batch. With batching enabled, `lock_wait` and
`processing` each record one sample per completed batch.

`cannon.log` contains the available log lines in the metrics snapshot window.
When a metrics snapshot is missing, the wrapper uses the pod status timestamps
if both are available. A restart in the same pod also triggers collection of
`cannon.previous.log`. Log coverage is best effort and depends on the logs
Kubernetes still retains.

The wrapper also collects results on a failed run and returns the workload
exit code. If the local connection drops after the workload starts, the pod
keeps running and holds its results for up to 24 hours after the run. Use
the same `RUN_DIR` to resume collection. The wrapper removes its temporary pod
after copying the results.

```sh
RUN_DIR=larger-in-cluster ./run-in-cluster --collect
```
