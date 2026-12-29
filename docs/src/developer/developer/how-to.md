# Developer how-to’s

The following assume you have a working developer environment with all the dependencies listed in [./dependencies.md](dependencies.md) available to you.

If you want to deploy to the CI kubernetes cluster (how-tos below), you need to set the `KUBECONFIG` env var, where `$cailleach_repo` is replaced by your local checkout of the `cailleach` repository.

```default
export KUBECONFIG=$cailleach_repo/environments/kube-ci/kubeconfig.dec
```

Check that this file exists by running `ls $KUBECONFIG`.

## How to look at the swagger docs / UI locally

Terminal 1:

* Set up backing services: `./deploy/dockerephemeral/run.sh`

Terminal 2:

* Build and start wire-server services: ` make c && ./dist/run-services`

Open your browser at:
[http://localhost:8080/api/swagger-ui](http://localhost:8080/api/swagger-ui) for a list of API versions.

Also check out the docs for swagger in our staging environment:
[Swagger / OpenAPI documentation](../../understand/api-client-perspective/swagger.md#swagger-api-docs).  Replace the staging domain by
`localhost:8080` to get to your local build.

## How to run federation tests across two backends

Requirements:

* `helm` and `kubectl` available on your PATH
* access to a kubernetes cluster via e.g. a `~/.kube/config` file.

The process consists of:

1. Inspect/change the multi-backend tests
2. Deploy two backends to kubernetes cluster
3. Run multi-backend test half-locally half-on-kubernetes or fully on kubernetes
4. Teardown

### Inspect/change the multi-backend test code

Refer to `services/brig/test/integration/API/Federation/End2End.hs` for the current multi-backend tests.

*Note that they only run if `INTEGRATION_FEDERATION_TESTS` is set to `1`. This is currently configured to be OFF when running regular brig integration tests (e.g. via `make -C services/brig integration`) but is by default ON when running tests on kubernetes or on CI, or when using the `services/brig/federation-tests.sh` script.*

### Deploy two backends to kubernetes cluster

Decide which code you would like to deploy. The following options are detailed in the subsections below.

* 2.1 Deploy the the latest compiled code from `develop`
* 2.2 Deploy code from your pull request
* 2.3 Deploy your local code to a kind cluster

#### Deploy the the latest compiled code from `develop`

First, find the latest CI-compiled code made available as docker images:

```default
# Run all commands from the top directory of wire-server
make latest-tag
```

Output might be

```default
./hack/bin/find-latest-docker-tag.sh
latest tag for brig:
2.104.11
latest tag for nginz:
2.104.11
```

Let’s assume the tags are the same(\*) for both, then export an environment variable:

```default
export DOCKER_TAG=2.104.11
export NAMESPACE="myname"
make kube-integration-setup
```

This will create two full installations of wire-server on the kubernetes cluster you’ve configured to connect to, and should take ~10 minutes. The namespaces will be `$NAMESPACE` and `$NAMESPACE-fed2`.

##### Troubleshooting

`make latest-tag` gives different tags for brig and nginz:

* maybe CI hasn’t finished, or failed. Look at concourse (`kubernetes-dev` pipeline)

#### Deploy code from your pull request

*Note: CI already runs multi-backend federation integration tests on your PR, so this section may not be often useful in practice. This is still documented for completeness and to help understand the relation between source code and compiled docker images on CI.*

Check CI for the latest tag that has been created on your PR (expect this to take at least 30-60 minutes from the last time you pushed to your branch). Example:

Look at a successful job in the `wire-server-pr` pipeline from a job build matching your desired PR and commit hash. Then, find the actual docker tag used.

![concourse-pr-version-circled](https://user-images.githubusercontent.com/2112744/114410146-69b34000-9bab-11eb-863c-106fb661ca82.png)

```default
# PR 1438 commit 7a183b2dbcf019df1af3d3b97604edac72eca762 translates to
export DOCKER_TAG=0.0.1-pr.3684
export NAMESPACE="myname"
make kube-integration-setup
```

#### Deploy your local code to a kind cluster

This gives quicker feedback on multi-backend code or configuration (e.g. helm charts) than waiting for CI, without pushing your code. It deploys the same two federated backends as the CI integration setup into a local [kind](https://kind.sigs.k8s.io/) cluster.

Requirements: Docker, the nix dev environment of this repository (it provides `kind`, `kubectl`, `helm` and `helmfile`), the `protected` git submodule (wire-server-enterprise) checked out, and `fs.inotify.max_user_instances` of at least 200 (`make kind-integration-setup` tells you how to raise it).

##### Profiles

`KIND_PROFILE` selects the size of the setup:

- `lean` (default): for a workstation with 8 CPUs and 16 GB of RAM. The cluster uses about 11 GB, so close memory-hungry applications while the tests run. It runs OpenSearch only (the brig test that migrates the search index to a second cluster runs against the same cluster), no ingress-nginx controller in envoy mode, and a Cassandra heap of 768 MB.
- `full`: the same services and sizing as CI, including a second search cluster (Elasticsearch). Plan for about 16 CPUs and 32 GB of RAM.

Neither profile deploys the legacy `wire-federation-v<N>` backends of the CI cluster, so the tests against those versions are disabled. To test with TLS connections to Cassandra (the local counterpart of the CI environment `default-ssl`), create the cluster with `K8SSANDRA=1 make kind-cluster`, which also installs the k8ssandra operator, and set `HELMFILE_ENV=kind-ssl` for `make kind-integration-setup` and `make kind-integration-test`. Cassandra then runs via k8ssandra and accepts only TLS connections. The k8ssandra Cassandra nodes keep the CI sizing (4 GiB of memory each, one per backend), also in the `lean` profile.

##### Run tests in kind

1. Create the cluster with `make kind-cluster`. It uses `hack/kind/cluster.yaml` (one control plane, two workers) and then runs `make kind-bootstrap`, which installs what the CI clusters provide: Cilium, MetalLB, cert-manager with the federation CA, and Envoy Gateway.
2. Build the images and load them into the cluster with `make kind-upload-images`. After a change to one service, rebuild and load only that image with `make kind-upload-image-<name>` (e.g. `make kind-upload-image-brig`). Code from `develop` comes from the nix binary cache; changed packages are compiled locally.
3. Install the two backends with `make kind-integration-setup` (or `KIND_PROFILE=full make kind-integration-setup`).
4. Run the tests with `make kind-integration-test`.
5. Delete the cluster with `make kind-delete`.

To restart the pods of one service in both backends after loading a new image, use `make kind-restart-<name>` (e.g. `make kind-restart-brig`), or `make kind-restart-all` for all wire-server pods.

The extra nodes exist to provide CPU for scheduling: every kind node reports the full CPU and memory of the host, and the backends plus a test pod (2 CPUs each) request more CPU than a workstation has. For the same reason the bootstrap removes the control-plane taint, so regular pods run on all three nodes. The node image is pinned to a kind 0.33 image with containerd 2.3, and the nix environment provides kind 0.33 to match. The kind 0.31 node images ship containerd 2.2.0, which refuses to start the wire images (their `/etc/passwd` is an absolute symlink into the nix store; [containerd#12683](https://github.com/containerd/containerd/issues/12683), fixed in containerd 2.2.3 and 2.3.0). Cilium runs in VXLAN tunnel mode instead of the default kind CNI because hosts with a strict reverse-path filter (e.g. the NixOS default firewall) drop pod traffic between kind nodes otherwise.

#### Deploy your local code to a kubernetes cluster

This sections describes how partially update a release with a local build of a service, in this example `brig`.

Start by deploying a published release (see 2.1 or 2.2).

```default
export NAMESPACE=$USER
export DOCKER_TAG=2.116.32
export ENTERPRISE_IMAGE_PULL_SECRET=... # .dockerconfigjson of wire+wire_server_enterprise quay.io robot
make kube-integration-setup
```

(You may consider to export `ENTERPRISE_IMAGE_PULL_SECRET` in `.envrc.local` as
well.)

Then build and push the `brig` image by running

```default
#FUTUREWORK
```

To update the release with brig’s local image run

```default
./hack/bin/set-chart-image-version.sh "$DOCKER_TAG_LOCAL_BUILD" brig
./hack/bin/integration-setup-federation.sh
```

### Run multi-backend tests

#### Run all integration tests on kubernetes

* takes ~10 minutes to run
* test output is delayed until all tests have run. You will have to scroll the output to find the relevant multi-backend test output.
* tests run entirely on kubernetes.
* includes running the federation multi-backend tests by default (see also section (1))

```default
make kube-integration-test
```

#### Run only the multi-backend tests

* runs faster (~ half a minute)
* test output is shown dynamically as tests run
* business logic code runs on kubernetes, but the test executable runs on your local computer (which connects using `telepresence`)

1. ensure you have compiled brig-integration: `make -C services/brig fast`
2. ensure you have `telepresence` installed (see developer dependencies documentation)
3. Run the actual tests, (takes half a minute):

```default
./services/brig/federation-tests.sh "$NAMESPACE"
```

Note that this runs your *locally* compiled `brig-integration`, so this allows to easily change test code locally with the following process:

1. change code under `services/brig/test/integration/Federation/`
2. recompile: `make -C services/brig fast`
3. run `./services/brig/federation-tests.sh test-$USER` again.

#### Run selected integration tests on kubernetes

To run selective tests from brig-integration:

```default
helm -n $NAMESPACE get hooks $NAMESPACE-wire-server | yq '.' | jq -r 'select(.metadata.name | contains("brig-integration"))' > /tmp/integration-pod

# optional: edit the test pattern /tmp/integration-pod

kubectl apply -n $NAMESPACE -f /tmp/integration-pod
```

### Teardown

To destroy all the resources on the kubernetes cluster that have been created run

```default
./hack/bin/integration-teardown-federation.sh
```

Note: Simply deleting the namespaces is insufficient, because it leaves some resources (of kind ClusterRole, ClusterRoleBinding) that cause problems when redeploying to the same namespace via helm.

## How to manage RabbitMQ

We support two different ways of managing the docker-compose instance of rabbitmq:

* A web console interface is available [here](http://localhost:15672)
* `rabbitmqadmin` CLI is made available in the dev environment

## Avoid Github HTTPS authentication for wire-server-enterprise

Having to provide HTTPS authentication credentials is annoying. Unfortunately,
we have to use HTTPS Git repository URLs for submodules, because some
Concourse tasks require them (cannot clone with SSH.)

A hacky workaround is to rewrite the URLs in the `~/.gitconfig`:

```default
git config --global url."git@github.com:".insteadOf "https://github.com/"
```

This leads to such entry:

```default
[url "git@github.com:"]
        insteadOf = https://github.com/
```
