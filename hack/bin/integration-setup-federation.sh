#!/usr/bin/env bash

set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
TOP_LEVEL="$DIR/../.."
export NAMESPACE=${NAMESPACE:-test-integration}
# Available $HELMFILE_ENV profiles: default, default-ssl, kind, kind-ssl
HELMFILE_ENV=${HELMFILE_ENV:-default}
# This controls if integration tests run against ingress-nginx or envoy-gateway
WIRE_INGRESS_MODE=${WIRE_INGRESS_MODE:-envoy}
export WIRE_INGRESS_MODE
ENVOY_GATEWAY_NAMESPACE=${ENVOY_GATEWAY_NAMESPACE:-envoy-gateway-system}
export ENVOY_GATEWAY_NAMESPACE
CHARTS_DIR="${TOP_LEVEL}/.local/charts"
HELM_PARALLELISM=${HELM_PARALLELISM:-1}

# shellcheck disable=SC1091
. "$DIR/helm_overrides.sh"
"${DIR}"/integration-cleanup.sh

# The integration-only pipeline uses this mode to run tests against already
# published Helm charts with the Helmfile and values from this checkout.
if [[ -n "${INTEGRATION_CHART_REPOSITORY:-}${INTEGRATION_CHART_VERSION:-}" ]]; then
    : "${INTEGRATION_CHART_REPOSITORY:?Set the published integration chart repository}"
    : "${INTEGRATION_CHART_VERSION:?Set the published integration chart version}"

    # Use a fresh directory and keep the dependencies bundled in the packages.
    CHARTS_DIR=$(mktemp -d)
    trap 'rm -rf "$CHARTS_DIR"' EXIT
    export INTEGRATION_PUBLISHED_CHARTS_DIR="$CHARTS_DIR"

    chart_repository=${INTEGRATION_CHART_REPOSITORY%/}
    if [[ "$chart_repository" != oci://* ]]; then
        helm repo add wire-integration-published "$chart_repository"
    fi

    pull_chart() {
        local chart=$1 chart_ref
        if [[ "$chart_repository" == oci://* ]]; then
            chart_ref="$chart_repository/$chart"
        else
            chart_ref="wire-integration-published/$chart"
        fi
        helm pull "$chart_ref" --version "$INTEGRATION_CHART_VERSION" --untar --untardir "$CHARTS_DIR"
    }

    for chart in wire-server wire-server-enterprise elasticsearch-ephemeral k8ssandra-test-cluster; do
        pull_chart "$chart"
    done

    missing_aws_charts=()
    for chart in fake-aws-s3 fake-aws-sns fake-aws-ses; do
        if ! pull_chart "$chart"; then
            missing_aws_charts+=("$chart")
        fi
    done

    # Older releases only published some of the mocks inside the fake-aws package.
    # Extract the missing charts so Helmfile can install them as separate releases.
    if ((${#missing_aws_charts[@]})); then
        pull_chart fake-aws
        for chart in "${missing_aws_charts[@]}"; do
            legacy_dir="$CHARTS_DIR/fake-aws/charts"
            if [[ -d "$legacy_dir/$chart" ]]; then
                mv "$legacy_dir/$chart" "$CHARTS_DIR/"
            else
                archives=("$legacy_dir/$chart-"*.tgz)
                if [[ ${#archives[@]} -ne 1 || ! -f "${archives[0]}" ]]; then
                    echo "Could not find $chart in the published fake-aws bundle" >&2
                    exit 1
                fi
                tar -xzf "${archives[0]}" -C "$CHARTS_DIR"
                test -f "$CHARTS_DIR/$chart/Chart.yaml"
            fi
        done
    fi
else
    # FUTUREWORK explore: have helmfile do the interpolation (and skip the "make charts" step) https://wearezeta.atlassian.net/browse/SQPIT-722
    #
    # FUTUREWORK: get rid of wrapper charts, use helmfile for pinning. Then we may not need the recursive update hack anymore: https://wearezeta.atlassian.net/browse/SQPIT-721
    #
    # Sadly, even with helmfile, we still need to use use this recursive update
    # script beforehand on all relevant charts to download the nested dependencies
    # (e.g. the Elasticsearch dependency of databases-ephemeral).
    echo "updating recursive dependencies ..."
    charts=(fake-aws-s3 databases-ephemeral wire-server)
    mkdir -p ~/.parallel && touch ~/.parallel/will-cite
    printf '%s\n' "${charts[@]}" | parallel -P "${HELM_PARALLELISM}" "$DIR/update.sh" "$CHARTS_DIR/{}"
fi

export NAMESPACE_1="$NAMESPACE"
export NAMESPACE_2="$NAMESPACE-fed2"

if [[ "$WIRE_INGRESS_MODE" == "nginx" ]]; then
  export FEDERATION_DOMAIN_BASE_1="${NAMESPACE_1}.svc.cluster.local"
  export FEDERATION_DOMAIN_1="federation-test-helper.${FEDERATION_DOMAIN_BASE_1}"
  export FEDERATION_DOMAIN_BASE_2="${NAMESPACE_2}.svc.cluster.local"
  export FEDERATION_DOMAIN_2="federation-test-helper.${FEDERATION_DOMAIN_BASE_2}"
else
  export FEDERATION_DOMAIN_BASE_1="${ENVOY_GATEWAY_NAMESPACE}.svc.cluster.local"
  export FEDERATION_DOMAIN_1="${NAMESPACE_1}-fed.${FEDERATION_DOMAIN_BASE_1}"
  export FEDERATION_DOMAIN_BASE_2="${ENVOY_GATEWAY_NAMESPACE}.svc.cluster.local"
  export FEDERATION_DOMAIN_2="${NAMESPACE_2}-fed.${FEDERATION_DOMAIN_BASE_2}"
fi

echo "Fetch federation-ca secret from cert-manager namespace"
FEDERATION_CA_CERTIFICATE=$(kubectl -n cert-manager get secrets federation-ca -o json -o jsonpath="{.data['tls\.crt']}" | base64 -d)
export FEDERATION_CA_CERTIFICATE

echo "Installing charts..."

set +e
helmfile --environment "$HELMFILE_ENV" --file "${TOP_LEVEL}/hack/helmfile.yaml.gotmpl" sync --concurrency 0
EXIT_CODE=$?

if (( EXIT_CODE > 0)); then
    echo "!! Helm install failed. Attempting to get some more information ..."

    kubectl -n "$NAMESPACE_1" get events | grep -v "Normal "
    kubectl -n "$NAMESPACE_2" get events | grep -v "Normal "
    "${DIR}/kubectl-get-debug-info.sh" "$NAMESPACE_1"
    "${DIR}/kubectl-get-debug-info.sh" "$NAMESPACE_2"
    exit $EXIT_CODE
fi
set -e

# Envoy Gateway creates the proxies asynchronously, outside the Helm releases,
# so helmfile does not wait for them. Wait until every Gateway is programmed,
# i.e. its proxy has available replicas.
if [[ "$WIRE_INGRESS_MODE" == "envoy" ]]; then
    for namespace in "$NAMESPACE_1" "$NAMESPACE_2"; do
        echo "Waiting for Gateways in '$namespace' to be programmed..."
        if ! kubectl -n "$namespace" wait gateways.gateway.networking.k8s.io --all --for=condition=Programmed --timeout=300s; then
            echo "!! Gateways in '$namespace' not programmed. Attempting to get some more information ..."
            kubectl -n "$namespace" get gateways.gateway.networking.k8s.io -o yaml
            kubectl -n "$ENVOY_GATEWAY_NAMESPACE" get pods -o wide -l "gateway.envoyproxy.io/owning-gateway-namespace=$namespace"
            exit 1
        fi
    done
fi

# wait for fakeSNS to create resources. TODO, cleaner: make initiate-fake-aws-sns a post hook. See cassandra-migrations chart for an example.
resourcesReady() {
    SNS_POD=$(kubectl -n "${NAMESPACE_1}" get pods | grep fake-aws-sns | grep Running | awk '{print $1}')
    kubectl -n "${NAMESPACE_1}" logs "$SNS_POD" -c initiate-fake-aws-sns | grep created

    SNS_POD=$(kubectl -n "${NAMESPACE_2}" get pods | grep fake-aws-sns | grep Running | awk '{print $1}')
    kubectl -n "${NAMESPACE_2}" logs "$SNS_POD" -c initiate-fake-aws-sns | grep created
}
until resourcesReady; do
    echo 'waiting for SNS resources'
    sleep 1
done

echo "done"
