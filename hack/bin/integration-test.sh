#!/usr/bin/env bash
set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
NAMESPACE=${NAMESPACE:-test-integration}
export NAMESPACE
# set to 1 to disable running helm tests in parallel
HELM_PARALLELISM=${HELM_PARALLELISM:-1}
CLEANUP_LOCAL_FILES=${CLEANUP_LOCAL_FILES:-1} # set to 0 to keep files
UPLOAD_LOGS=${UPLOAD_LOGS:-0}

echo "Running integration tests on wire-server with parallelism=${HELM_PARALLELISM} ..."

CHART=wire-server
tests=(integration stern galley cargohold gundeck federator spar brig)

cleanup() {
    if ((CLEANUP_LOCAL_FILES > 0)); then
        for t in "${tests[@]}"; do
            rm -f "stat-$t"
            rm -f "logs-$t"
        done
    fi
    return 0
}

# Upload test logs under the version, optionally prefixed by the pipeline.
copyToAwsS3() {
    if ((UPLOAD_LOGS > 0)); then
        local build_ts log_version destination
        build_ts=$(date +%s)
        log_version="${INTEGRATION_LOG_PREFIX:+${INTEGRATION_LOG_PREFIX}-}${VERSION}"
        for t in "${tests[@]}"; do
            destination="s3://wire-server-test-logs/test-logs-$log_version/$t-$log_version-$build_ts.log"
            echo "Copy logs-$t to $destination"
            aws s3 cp "logs-$t" "$destination"
        done
    fi
    return 0
}

summary() {
    echo "==============="
    echo "=== summary ==="
    echo "==============="
    printf '%s\n' "${tests[@]}" | parallel echo "=== tail {}: ===" ';' tail -2 logs-{}

    for t in "${tests[@]}"; do
        x=$(cat "stat-$t")
        if ((x > 0)); then
            echo "$t-integration FAILED ❌. pfff..."
        else
            echo "$t-integration passed ✅."
        fi
    done
    return 0
}

# Copy the secrets from the pinned federation namespaces to the current namespace
# so the integration tests can delete RabbitMQ queues and avoid overflows.
for fedVersion in $(seq 0 4); do
    # Local clusters (kind) do not run the legacy backends; see
    # integration.enabledLegacyFederationVersions in hack/helm_vars/wire-server.
    if ! kubectl get namespace "wire-federation-v${fedVersion}" >/dev/null 2>&1; then
        echo "Namespace wire-federation-v${fedVersion} not found, skipping its RabbitMQ secret"
        continue
    fi
    kubectl -n "$NAMESPACE" delete --force secret "rabbitmq-v${fedVersion}" || true
    kubectl -n "wire-federation-v${fedVersion}" get secrets rabbitmq -ojson | jq 'del(.metadata.namespace) | del(.metadata.resourceVersion) | del(.metadata.uid) | .metadata.name="rabbitmq-v'"${fedVersion}"'"' | kubectl -n "$NAMESPACE" apply -f -
done

# Run tests in parallel using GNU parallel (see https://www.gnu.org/software/parallel/)
# The below commands are a little convoluted, but we wish to:
# - run integration tests. If they fail, keep track of this, but still go and get logs, so we see what failed
# - run all tests. Perhaps multiple flaky tests in multiple services exist, if so, we wish to see all problems
mkdir -p ~/.parallel && touch ~/.parallel/will-cite
printf '%s\n' "${tests[@]}" | parallel echo "Running helm tests for {}..."
printf '%s\n' "${tests[@]}" | parallel -P "${HELM_PARALLELISM}" \
    helm test -n "${NAMESPACE}" "${CHART}" --timeout 2700s --filter name="${CHART}-{}-integration" '> logs-{};' \
    echo '$? > stat-{};' \
    echo "==== Done testing {}. ====" '};' \
    kubectl -n "${NAMESPACE}" logs "${CHART}-{}-integration" '>> logs-{};'

# Setup and test may be separate CI tasks; detect the installed ingress when the
# setup task's WIRE_INGRESS_MODE is no longer in the environment.
ingress_mode=${WIRE_INGRESS_MODE:-}
if [[ -z "$ingress_mode" ]]; then
    releases=$(helm list -n "$NAMESPACE" -o json)
    if jq -e 'any(.[]; .chart | startswith("wire-ingress-"))' <<<"$releases" >/dev/null; then
        ingress_mode=envoy
    fi
fi
if [[ "$ingress_mode" == envoy ]]; then
    tests+=(wire-ingress)
    if "$DIR/run-wire-ingress-tests.sh" > logs-wire-ingress 2>&1; then
        echo 0 > stat-wire-ingress
    else
        echo 1 > stat-wire-ingress
        echo "wire-ingress integration tests FAILED" >> logs-wire-ingress
    fi
fi

summary

# in case any integration test suite failed, exit this script with an error.
exit_code=0
for t in "${tests[@]}"; do
    x=$(cat "stat-$t")
    if ((x > 0)); then
        exit_code=1
    fi
done

if ((exit_code > 0)); then
    echo "======================="
    echo "=== failed job logs ==="
    echo "======================="
    # in case a integration test suite failed, print relevant logs
    for t in "${tests[@]}"; do
        x=$(cat "stat-$t")
        if ((x > 0)); then
            echo "=== logs for failed $t-integration ==="
            cat "logs-$t"
        fi
    done
    summary
    for t in "${tests[@]}"; do
        x=$(cat "stat-$t")
        if ((x > 0)); then
            echo "=== (relevant) logs for failed $t-integration ==="
            "$DIR/integration-logs-relevant-bits.sh" <"logs-$t"
        fi
    done
    summary
fi

copyToAwsS3
cleanup

if ((exit_code > 0)); then
    echo "Tests failed."
    exit 1
else
    echo "All integration tests passed ✅."
fi
