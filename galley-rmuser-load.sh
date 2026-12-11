#!/usr/bin/env bash
# Load galley like brig's internal event consumer does during a pending
# activation cleanup pass (WPB-30768): concurrent `DELETE /i/user` calls.
# Random user ids look like never-activated SCIM users to galley (no team
# membership, no conversations), so galley creates their MLS self-conversation.
#
# Usage: tmp/galley-rmuser-load.sh [TOTAL_REQUESTS] [CONCURRENCY]
# Run against `make cr-heapprof` (backend A galley on localhost:8085).
set -euo pipefail

total_requests="${1:-10000}"
concurrency="${2:-10}"
export galley_url="${GALLEY_URL:-http://localhost:8085}"

delete_random_user() {
  local user_id
  user_id="$(cat /proc/sys/kernel/random/uuid)"
  curl --silent --show-error --output /dev/null --write-out '%{http_code}\n' \
    --request DELETE --header "Z-User: ${user_id}" "${galley_url}/i/user"
}
export -f delete_random_user

# Prints a histogram of HTTP status codes.
seq "${total_requests}" \
  | xargs --max-procs="${concurrency}" -I{} bash -c delete_random_user \
  | sort | uniq -c
