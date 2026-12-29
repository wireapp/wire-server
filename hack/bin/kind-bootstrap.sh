#!/usr/bin/env bash

# Installs the cluster add-ons that ./integration-setup-federation.sh expects in
# a kind cluster. On the CI clusters these add-ons are provisioned outside of
# this repository; the versions here follow the CI clusters.
#
# - Cilium as CNI, in VXLAN tunnel mode (see hack/kind/cluster.yaml)
# - MetalLB, so LoadBalancer services (Envoy proxies) get an address
# - cert-manager, plus the self-signed `federation-ca` secret and the
#   `federation` ClusterIssuer that the federator certificates are issued from
# - Envoy Gateway and the `envoy` GatewayClass
# - with K8SSANDRA=1: the k8ssandra operator (only for HELMFILE_ENV=kind-ssl)
#
# The script is idempotent: running it again upgrades the add-ons in place and
# keeps the existing federation CA.

set -euo pipefail

KIND_CLUSTER_NAME=${KIND_CLUSTER_NAME:-wire-server}
K8SSANDRA=${K8SSANDRA:-0}

CILIUM_VERSION=1.18.17
CERT_MANAGER_VERSION=v1.20.2
ENVOY_GATEWAY_VERSION=v1.9.2
METALLB_VERSION=v0.14.9
K8SSANDRA_OPERATOR_VERSION=1.20.2

echo "== Cilium"
# Policy enforcement is off to match the CI clusters, which do not enforce
# NetworkPolicy. Some charts ship policies that are incomplete for our
# configuration (e.g. the rabbitmq policy omits the management TLS port 15671).
helm upgrade --install cilium cilium \
    --repo https://helm.cilium.io/ --version "$CILIUM_VERSION" \
    --namespace kube-system \
    --set image.pullPolicy=IfNotPresent \
    --set ipam.mode=kubernetes \
    --set routingMode=tunnel \
    --set tunnelProtocol=vxlan \
    --set operator.replicas=1 \
    --set policyEnforcementMode=never \
    --wait --timeout 10m
kubectl wait node --all --for=condition=Ready --timeout=300s

# Integration test pods each request 2 CPUs. Without the control-plane node they
# stay Pending on a laptop-sized cluster, so let regular workloads use it.
kubectl taint nodes --all node-role.kubernetes.io/control-plane:NoSchedule- 2>/dev/null || true

echo "== MetalLB"
kubectl apply -f "https://raw.githubusercontent.com/metallb/metallb/${METALLB_VERSION}/config/manifests/metallb-native.yaml"
kubectl -n metallb-system wait deploy --all --for=condition=Available --timeout=300s
kubectl -n metallb-system wait pod -l component=speaker --for=condition=Ready --timeout=300s

# Hand out addresses from the top of the IPv4 subnet of the docker network that
# the kind nodes are attached to.
subnet=$(docker network inspect kind -f '{{range .IPAM.Config}}{{.Subnet}} {{end}}' | tr ' ' '\n' | grep -m1 -E '^[0-9]+\.[0-9]+\.[0-9]+\.[0-9]+/')
prefix=$(cut -d. -f1-2 <<<"$subnet")
# The MetalLB webhook needs a moment after its pods are ready before it accepts
# requests, so retry.
for attempt in $(seq 1 30); do
    if kubectl apply -f - <<EOF
apiVersion: metallb.io/v1beta1
kind: IPAddressPool
metadata:
  name: kind
  namespace: metallb-system
spec:
  addresses:
    - ${prefix}.255.200-${prefix}.255.250
---
apiVersion: metallb.io/v1beta1
kind: L2Advertisement
metadata:
  name: kind
  namespace: metallb-system
EOF
    then
        break
    fi
    if ((attempt == 30)); then
        echo "MetalLB webhook did not become ready" >&2
        exit 1
    fi
    echo "MetalLB webhook not ready yet, retrying ($attempt/30)"
    sleep 5
done

echo "== cert-manager"
helm upgrade --install cert-manager cert-manager \
    --repo https://charts.jetstack.io --version "$CERT_MANAGER_VERSION" \
    --namespace cert-manager --create-namespace \
    --set crds.enabled=true \
    --wait --timeout 10m

echo "== federation CA"
if kubectl -n cert-manager get secret federation-ca >/dev/null 2>&1; then
    echo "secret cert-manager/federation-ca exists, keeping it"
else
    tmp=$(mktemp -d)
    trap 'rm -rf "$tmp"' EXIT
    openssl ecparam -name secp384r1 -genkey -noout -out "$tmp/ca.key"
    openssl req -x509 -new -key "$tmp/ca.key" -days 1825 \
        -subj "/O=Federation Authority/CN=federation-ca" \
        -addext "basicConstraints=critical,CA:TRUE" \
        -addext "keyUsage=critical,keyCertSign,cRLSign,digitalSignature" \
        -addext "extendedKeyUsage=clientAuth,serverAuth" \
        -out "$tmp/ca.crt"
    kubectl -n cert-manager create secret tls federation-ca --cert="$tmp/ca.crt" --key="$tmp/ca.key"
fi
kubectl apply -f - <<EOF
apiVersion: cert-manager.io/v1
kind: ClusterIssuer
metadata:
  name: federation
spec:
  ca:
    secretName: federation-ca
EOF
kubectl wait clusterissuer federation --for=condition=Ready --timeout=120s

echo "== Envoy Gateway"
helm upgrade --install envoy-gateway oci://docker.io/envoyproxy/gateway-helm \
    --version "$ENVOY_GATEWAY_VERSION" \
    --namespace envoy-gateway-system --create-namespace \
    --set config.envoyGateway.extensionApis.enableEnvoyPatchPolicy=true \
    --set config.envoyGateway.extensionApis.enableLua=true \
    --set 'config.envoyGateway.runtimeFlags.enabled[0]=XDSNameSchemeV2' \
    --wait --timeout 10m
kubectl apply -f - <<EOF
apiVersion: gateway.networking.k8s.io/v1
kind: GatewayClass
metadata:
  name: envoy
spec:
  controllerName: gateway.envoyproxy.io/gatewayclass-controller
EOF

if [[ "$K8SSANDRA" == "1" ]]; then
    echo "== k8ssandra operator"
    helm upgrade --install k8ssandra-operator k8ssandra-operator \
        --repo https://helm.k8ssandra.io/stable --version "$K8SSANDRA_OPERATOR_VERSION" \
        --namespace k8ssandra-operator --create-namespace \
        --set global.clusterScoped=true \
        --wait --timeout 10m
fi

echo "== kind cluster '${KIND_CLUSTER_NAME}' is ready for 'make kind-integration-setup'"
