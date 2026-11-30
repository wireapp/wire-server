def restart_count($snapshot): $snapshot.containers[0].restartCount;
def started_at($snapshot): $snapshot.containers[0].state.running.startedAt;

def counter($text; $name):
  first(
    $text | split("\n")[] | select(startswith($name + " ")) |
    split(" ") | .[1] | tonumber?
  ) // null;

def counter_delta($before; $after):
  if $before != null and $after != null and $after >= $before
  then $after - $before else null end;

def ack_batching($before; $after; $comparable):
  "wire_cannon_fan_in_ack_batch_messages" as $name |
  (if $comparable then
    counter_delta(counter($before; $name + "_count"); counter($after; $name + "_count"))
   else null end) as $batches |
  (if $comparable then
    counter_delta(counter($before; $name + "_sum"); counter($after; $name + "_sum"))
   else null end) as $frames |
  {
    batches: $batches,
    ack_frames: $frames,
    mean_frames_per_batch: (if $batches > 0 and $frames != null then $frames / $batches else null end)
  };

def cpu_usage($samples; $from; $to):
  [
    $samples[] |
    select($from != "" and $to != "" and .millicores != null
           and .timestamp[0:19] >= $from[0:19] and .timestamp[0:19] <= $to[0:19])
  ] | unique_by(.timestamp) |
  {
    sample_count: length,
    mean_millicores: (if length > 0 then map(.millicores) | add / length else null end),
    peak_sample_millicores: (map(.millicores) | max),
    last_sample: (last // null)
  };

def histogram_buckets($text; $name):
  [
    $text | split("\n")[] | select(startswith($name + "_bucket{")) |
    capture("le=\"(?<bound>[^\"]+)\"\\} (?<count>[^ ]+)") |
    {key: .bound, value: (.count | tonumber)}
  ] | from_entries;

def histogram_delta($before; $after; $name; $comparable):
  (if $comparable then
    counter_delta(counter($before; $name + "_count"); counter($after; $name + "_count"))
   else null end) as $count |
  (if $count > 0 then
    counter_delta(counter($before; $name + "_sum"); counter($after; $name + "_sum"))
   else null end) as $sum |
  {
    count: $count,
    mean_seconds: (if $sum != null then $sum / $count else null end),
    p95_upper_bound_seconds: (
      if $count > 0 then
        histogram_buckets($before; $name) as $baseline |
        [
          histogram_buckets($after; $name) | to_entries[] |
          select(.key != "+Inf") |
          select(counter_delta($baseline[.key]; .value) >= ($count * 0.95)) |
          .key | tonumber
        ] | min
      else null end
    )
  };

($before.uid != null and $after.uid != null) as $known_pods |
(if $known_pods then $before.uid != $after.uid else null end) as $replaced |
(restart_count($before)) as $restarts_before |
(restart_count($after)) as $restarts_after |
(if $replaced == false and $restarts_before != null and $restarts_after != null
 then $restarts_after - $restarts_before else null end) as $restart_delta |
(if $restart_delta != null
 then $restart_delta != 0 or started_at($before) != started_at($after)
 else null end) as $restarted |
($replaced == false and $restarted == false and $before_prom != "" and $after_prom != "") as $comparable |
([$previous, $current] | map(split("\n")[] | select(contains("PongTimeout")) | split(" ")[0]) | sort) as $timeouts |
{
  window: {
    from: (if $from == "" then null else $from end),
    to: (if $to == "" then null else $to end),
    source: $source
  },
  pod: {
    uid_before: $before.uid,
    uid_after: $after.uid,
    replaced: $replaced,
    restarted: $restarted,
    restarts_before: $restarts_before,
    restarts_after: $restarts_after,
    restart_delta: $restart_delta
  },
  cpu_usage: cpu_usage(($ARGS.named.cpu_samples // []); $from; $to),
  pong_timeouts: {
    log_coverage: (
      if ($log_ok or $previous_ok) | not then "unavailable"
      elif $log_ok and $replaced == false and ($restarted == false or ($restart_delta == 1 and $previous_ok))
      then "available"
      else "partial" end
    ),
    count: (if $log_ok or $previous_ok then $timeouts | length else null end),
    timestamps: $timeouts
  },
  ack_timings: {
    lock_wait: histogram_delta($before_prom; $after_prom; "wire_cannon_fan_in_ack_lock_wait_seconds"; $comparable),
    processing: histogram_delta($before_prom; $after_prom; "wire_cannon_fan_in_ack_processing_seconds"; $comparable),
    refresh: histogram_delta($before_prom; $after_prom; "wire_cannon_fan_in_ack_refresh_seconds"; $comparable),
    refresh_membership: histogram_delta($before_prom; $after_prom; "wire_cannon_fan_in_ack_refresh_membership_seconds"; $comparable),
    refresh_cursors: histogram_delta($before_prom; $after_prom; "wire_cannon_fan_in_ack_refresh_cursors_seconds"; $comparable),
    persist: histogram_delta($before_prom; $after_prom; "wire_cannon_fan_in_ack_persist_seconds"; $comparable)
  },
  ack_batching: ack_batching($before_prom; $after_prom; $comparable),
  read_refresh_timings: {
    total: histogram_delta($before_prom; $after_prom; "wire_cannon_fan_in_read_refresh_seconds"; $comparable),
    membership: histogram_delta($before_prom; $after_prom; "wire_cannon_fan_in_read_refresh_membership_seconds"; $comparable),
    cursors: histogram_delta($before_prom; $after_prom; "wire_cannon_fan_in_read_refresh_cursors_seconds"; $comparable)
  },
  postgres: {
    comparable: $comparable,
    counters: (
      ["session_count", "acquisition_timeout_count", "session_failure_count", "connection_failure_count"] |
      map(
        ("wire_hasql_pool_" + .) as $name |
        counter($before_prom; $name) as $a |
        counter($after_prom; $name) as $b |
        {
          name: $name,
          before: $a,
          after: $b,
          delta: (if $comparable then counter_delta($a; $b) else null end)
        }
      )
    )
  }
}
