def counter($text; $name):
  first(
    $text | split("\n")[] | select(startswith($name + " ")) |
    split(" ") | .[1] | tonumber?
  ) // null;

def counter_delta($before; $after):
  if $before != null and $after != null and $after >= $before
  then $after - $before else null end;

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
