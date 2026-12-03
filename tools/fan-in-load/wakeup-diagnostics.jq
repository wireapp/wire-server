include "prometheus-diagnostics";

($before[0][] | select(.name == $name)) as $pod_before |
($after[0] // [] | map(select(.name == $name)) | first) as $pod_after |
(
  $pod_after.uid == $pod_before.uid and
  $pod_before.started_at != null and
  $pod_after.started_at == $pod_before.started_at and
  $pod_after.restart_count == $pod_before.restart_count and
  $before_prom != "" and $after_prom != ""
) as $comparable |
{
  pod: $name,
  comparable: $comparable,
  queue_wait: histogram_delta($before_prom; $after_prom; "wire_fan_in_wakeup_queue_wait_seconds"; $comparable),
  execution: histogram_delta($before_prom; $after_prom; "wire_fan_in_wakeup_execution_seconds"; $comparable)
}
