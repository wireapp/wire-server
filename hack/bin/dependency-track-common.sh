#!/usr/bin/env bash

# Common functions for uploading SBOMs to Dependency Track.
#
# The Dependency Track API is described by the instance itself (openapi/swagger):
# ${DEPENDENCY_TRACK_URL}/api/openapi.json
#
# Project hierarchy (all versions are the release version, e.g. 5.28.22):
#
#   <project-name>                 root        (APPLICATION)
#   └── <source>                   collection  (one per SBOM directory, e.g. "Helm charts")
#       └── [<prefix>: ]<purl>     leaf        (one per SBOM)
#
# Collection and leaf names are the ones the uploader used before projects got
# the release version (see sbom_source_name and sbom_leaf_id).
#
# Root and collections aggregate their direct children. Every project of the
# current upload is marked `isLatest`, so Dependency Track groups the versions
# of one name and shows the newest one by default.
#
# Environment variables:
#   DEPENDENCY_TRACK_URL      Base URL of the instance, e.g. https://deptrack.example.com
#                             (required unless DRY_RUN=1)
#   DEPENDENCY_TRACK_API_KEY  API key (required unless DRY_RUN=1). Needs the permissions
#                             BOM_UPLOAD, PROJECT_CREATION_UPLOAD, PORTFOLIO_MANAGEMENT
#                             and VIEW_PORTFOLIO.
#   DRY_RUN=1                 Print what would be created/uploaded; do not call the API.
#   DEPENDENCY_TRACK_DEACTIVATE_PREVIOUS=1
#                             Opt-in retention: after a successful upload, set all other
#                             versions of the same root/collection/leaf names inactive.
#                             Off by default. Collection names such as "Helm charts" are
#                             not unique to one product: only enable this while no other
#                             product uploads projects with these names.

# Initialise and validate the environment. Sets DT_API.
dt_init() {
  DRY_RUN="${DRY_RUN:-0}"
  DEPENDENCY_TRACK_DEACTIVATE_PREVIOUS="${DEPENDENCY_TRACK_DEACTIVATE_PREVIOUS:-0}"

  if [[ -z "${DEPENDENCY_TRACK_URL:-}" ]]; then
    if dt_dry_run; then
      DT_API="<DEPENDENCY_TRACK_URL>/api/v1"
      return 0
    fi
    echo "ERROR: DEPENDENCY_TRACK_URL environment variable not set (e.g. https://deptrack.example.com)" >&2
    exit 1
  fi

  if [[ -z "${DEPENDENCY_TRACK_API_KEY:-}" ]] && ! dt_dry_run; then
    echo "ERROR: DEPENDENCY_TRACK_API_KEY environment variable not set" >&2
    exit 1
  fi

  DT_API="${DEPENDENCY_TRACK_URL%/}/api/v1"
  return 0
}

dt_dry_run() {
  [[ "${DRY_RUN:-0}" == "1" ]]
}

dt_retention_enabled() {
  [[ "${DEPENDENCY_TRACK_DEACTIVATE_PREVIOUS:-0}" == "1" ]]
}

# URL-encode a string
dt_uri() {
  printf %s "$1" | jq -sRr @uri
}

# Call the API.
# Args: method, path (relative to /api/v1), additional curl arguments
# Output: response body, followed by a newline and the HTTP status code
# (000 on connection errors)
dt_call() {
  local method="$1"
  local path="$2"
  shift 2

  curl -sS --retry 3 --retry-delay 2 -w '\n%{http_code}' -X "$method" \
    "${DT_API}${path}" \
    -H "X-Api-Key: $DEPENDENCY_TRACK_API_KEY" \
    "$@" || true
}

# Split dt_call output
dt_status() { echo "${1##*$'\n'}"; }
dt_body() { echo "${1%$'\n'*}"; }

# Lookup a project by name and version
# Output: project JSON
# Returns: 0 if found, 1 if not found, 2 on API errors
dt_lookup_project() {
  local name="$1"
  local version="$2"

  local response status body
  response=$(dt_call GET "/project/lookup?name=$(dt_uri "$name")&version=$(dt_uri "$version")")
  status=$(dt_status "$response")
  body=$(dt_body "$response")

  if [[ "$status" == "200" ]] && [[ -n "$(echo "$body" | jq -r '.uuid // empty' 2>/dev/null)" ]]; then
    echo "$body"
    return 0
  fi
  if [[ "$status" == "404" ]]; then
    return 1
  fi

  echo "ERROR: Project lookup '$name' @ '$version' failed (HTTP $status)" >&2
  echo "$body" >&2
  return 2
}

# Get the parent UUID of a project
# Output: parent UUID, empty if the project has no parent
dt_parent_uuid() {
  local uuid="$1"

  local response status body
  response=$(dt_call GET "/project/${uuid}")
  status=$(dt_status "$response")
  body=$(dt_body "$response")

  if [[ "$status" != "200" ]]; then
    echo "ERROR: Failed to get project $uuid (HTTP $status)" >&2
    echo "$body" >&2
    return 1
  fi

  echo "$body" | jq -r '.parent.uuid // empty'
}

# Fail if a project is attached to another parent than expected.
# Projects are never moved: a mismatch means the naming scheme is violated
# (or someone moved the project manually) and needs human attention.
# Args: uuid, expected parent UUID (empty for top-level), description
dt_check_parent() {
  local uuid="$1"
  local expected="$2"
  local description="$3"

  local actual
  actual=$(dt_parent_uuid "$uuid")

  if [[ "$actual" != "$expected" ]]; then
    echo "✗ $description ($uuid) has parent '${actual:-<none>}', expected '${expected:-<none>}'." >&2
    echo "  Refusing to move it. Fix the project hierarchy in Dependency Track manually." >&2
    return 1
  fi
  return 0
}

# Update selected fields of a project (partial update)
#
# Caveat (Dependency Track 4.14): PATCH treats the boolean fields `active` and
# `isLatest` as always present, defaulting to true and false. Callers must
# pass the intended `isLatest` value, otherwise it is reset.
# Args: uuid, JSON object with the fields to change
dt_patch_project() {
  local uuid="$1"
  local payload="$2"

  local response status
  response=$(dt_call PATCH "/project/${uuid}" -H "Content-Type: application/json" -d "$payload")
  status=$(dt_status "$response")

  if [[ "$status" == "200" ]] || [[ "$status" == "304" ]]; then
    return 0
  fi

  echo "✗ Failed to update project $uuid (HTTP $status)" >&2
  dt_body "$response" >&2
  return 1
}

# Ensure an (aggregating) project exists; create it if missing.
# Safe against concurrent creation: if creating fails (e.g. HTTP 409 because
# another job created it in the meantime), the project is looked up again.
# Args: name, version, parent UUID (empty for top-level), description
# Output: project UUID
dt_ensure_project() {
  local name="$1"
  local version="$2"
  local parent_uuid="$3"
  local description="$4"

  if dt_dry_run; then
    echo "[dry-run] Ensure $description: '$name' @ '$version' (parent: ${parent_uuid:-<none>}, isLatest on create)" >&2
    echo "dry-run:$name@$version"
    return 0
  fi

  echo "Checking $description '$name' @ '$version'..." >&2

  local project uuid rc=0
  project=$(dt_lookup_project "$name" "$version") || rc=$?
  if [[ $rc -eq 2 ]]; then
    return 1
  fi

  if [[ $rc -ne 0 ]]; then
    echo "$description not found, creating..." >&2

    local payload
    payload=$(jq -n \
      --arg name "$name" \
      --arg version "$version" \
      --arg parentUuid "$parent_uuid" \
      '{
        name: $name,
        version: $version,
        classifier: "APPLICATION",
        collectionLogic: "AGGREGATE_DIRECT_CHILDREN",
        active: true,
        isLatest: true
      } + (if $parentUuid != "" then {parent: {uuid: $parentUuid}} else {} end)')

    local response status
    response=$(dt_call PUT "/project" -H "Content-Type: application/json" -d "$payload")
    status=$(dt_status "$response")

    if [[ "$status" != "201" ]]; then
      echo "  Create returned HTTP $status (probably created concurrently), looking up again..." >&2
    fi

    # Always use the result of a lookup: with concurrent jobs this is the
    # project everybody else sees, too.
    if ! project=$(dt_lookup_project "$name" "$version"); then
      echo "✗ Failed to create $description '$name' @ '$version' (HTTP $status)" >&2
      dt_body "$response" >&2
      return 1
    fi
    uuid=$(echo "$project" | jq -r '.uuid')
    if [[ "$status" == "201" ]] && [[ "$(dt_body "$response" | jq -r '.uuid // empty')" != "$uuid" ]]; then
      echo "WARNING: '$name' @ '$version' was created twice concurrently; using $uuid" >&2
    fi
    echo "✓ $description created: $uuid" >&2
  else
    uuid=$(echo "$project" | jq -r '.uuid')
    echo "✓ $description exists: $uuid" >&2
  fi

  dt_check_parent "$uuid" "$parent_uuid" "$description '$name' @ '$version'" || return 1
  echo "$uuid"
}

# Upload a BOM (multipart/form-data, supports large files). The project is
# created if missing, as child of the given parent and marked `isLatest`.
# Args: project name, project version, parent UUID, BOM file
dt_upload_bom() {
  local name="$1"
  local version="$2"
  local parent_uuid="$3"
  local bom_file="$4"

  if dt_dry_run; then
    echo "[dry-run] Upload BOM $bom_file as '$name' @ '$version' (parent: $parent_uuid, isLatest on create)"
    return 0
  fi

  local response status
  response=$(dt_call POST "/bom" \
    -F "projectName=$name" \
    -F "projectVersion=$version" \
    -F "parentUUID=$parent_uuid" \
    -F "autoCreate=true" \
    -F "isLatest=true" \
    -F "bom=@$bom_file")
  status=$(dt_status "$response")

  if [[ "$status" != "200" ]]; then
    echo "✗ BOM upload failed (HTTP $status)" >&2
    dt_body "$response" >&2
    return 1
  fi

  echo "✓ BOM upload successful (processing token: $(dt_body "$response" | jq -r '.token // "-"'))"
  return 0
}

# List the direct children of a project
# Output: JSON array
dt_children() {
  local uuid="$1"

  local response status
  response=$(dt_call GET "/project/${uuid}/children?excludeInactive=true")
  status=$(dt_status "$response")

  if [[ "$status" != "200" ]]; then
    echo "ERROR: Failed to list children of $uuid (HTTP $status)" >&2
    return 1
  fi
  dt_body "$response"
}

# Set a project inactive. With `cascade`, its active descendants are set
# inactive first (Dependency Track refuses to deactivate projects with active
# children).
# Args: uuid, label, cascade (yes/no)
dt_deactivate() {
  local uuid="$1"
  local label="$2"
  local cascade="$3"

  if [[ "$cascade" == "yes" ]]; then
    local children child_uuid child_label
    children=$(dt_children "$uuid") || return 1
    while IFS=$'\t' read -r child_uuid child_label; do
      [[ -z "$child_uuid" ]] && continue
      dt_deactivate "$child_uuid" "$child_label" yes || return 1
    done < <(echo "$children" | jq -r '.[] | select(.active != false) | [.uuid, "\(.name) @ \(.version)"] | @tsv')
  fi

  if dt_patch_project "$uuid" '{"active": false, "isLatest": false}'; then
    echo "  ✓ Deactivated $label"
    return 0
  fi
  echo "  WARNING: Could not deactivate $label ($uuid); it may still have active children" >&2
  return 1
}

# Retention: set all other versions of a project name inactive.
# Only runs when DEPENDENCY_TRACK_DEACTIVATE_PREVIOUS=1. Failures are
# reported as warnings; they never fail the upload.
# Args: name, version to keep, cascade (yes/no)
dt_deactivate_other_versions() {
  local name="$1"
  local keep_version="$2"
  local cascade="$3"

  dt_retention_enabled || return 0

  if dt_dry_run; then
    echo "[dry-run] Deactivate all versions of '$name' except '$keep_version' (cascade: $cascade)"
    return 0
  fi

  local response status
  response=$(dt_call GET "/project?name=$(dt_uri "$name")&excludeInactive=true")
  status=$(dt_status "$response")
  if [[ "$status" != "200" ]]; then
    echo "WARNING: Could not list versions of '$name' (HTTP $status)" >&2
    return 0
  fi

  local uuid version
  while IFS=$'\t' read -r uuid version; do
    [[ -z "$uuid" ]] && continue
    dt_deactivate "$uuid" "'$name' @ '$version'" "$cascade" || true
  done < <(dt_body "$response" | jq -r --arg name "$name" --arg keep "$keep_version" \
    '.[] | select(.name == $name and .version != $keep and .active != false) | [.uuid, .version] | @tsv')
  return 0
}

# Collection (source) project name of an SBOM directory below tmp/sboms.
# These are the names the uploader used before release-versioned projects, so
# existing Dependency Track projects keep their names. Unknown directories get
# their relative path with `/` replaced by `-`.
# Args: directory relative to tmp/sboms
sbom_source_name() {
  local dir="$1"

  case "$dir" in
    helm | helm/*) echo "Helm charts" ;;
    helmfile | helmfile/*) echo "helmfile" ;;
    docker-compose | docker-compose/*) echo "docker-compose" ;;
    nix-docker-images/runtime) echo "nix-docker-runtime" ;;
    nix-docker-images/buildtime) echo "nix-docker-buildtime" ;;
    nix-devshell/runtime) echo "nix-devshell-runtime" ;;
    nix-devshell/buildtime) echo "nix-devshell-buildtime" ;;
    *) echo "${dir//\//-}" ;;
  esac
}

# Leaf name prefix of an SBOM, as the uploader used it before:
#   Helm:           <chart name> (from the "Helm chart" external reference)
#   Nix images:     <image> [runtime|buildtime]
#   Nix devShells:  devshell-<name> [runtime|buildtime]
#   otherwise:      empty
# Args: SBOM file, directory relative to tmp/sboms
sbom_leaf_prefix() {
  local sbom_file="$1"
  local dir="$2"

  local base
  base=$(basename "$sbom_file")
  case "$dir" in
    nix-docker-images/runtime | nix-docker-images/buildtime)
      # sbom-nix-docker-{name}.{version}.cyclonedx.json
      echo "$(echo "$base" | sed -e 's/sbom-nix-docker-//' -e 's/\.[0-9].*//' -e 's/\.cyclonedx\.json$//') [${dir##*/}]"
      ;;
    nix-devshell/runtime | nix-devshell/buildtime)
      # sbom-nix-devshell-{name}.{version}.cyclonedx.json
      echo "devshell-$(echo "$base" | sed -e 's/sbom-nix-devshell-//' -e 's/\.[0-9].*//' -e 's/\.cyclonedx\.json$//') [${dir##*/}]"
      ;;
    *)
      jq -r '[.metadata.component.externalReferences[]? | select(.comment == "Helm chart") | .url]
        | first // "" | sub("^pkg:helm/"; "") | (split("@")[0] // "")' "$sbom_file"
      ;;
  esac
}

# Leaf project name of an SBOM: `[<prefix>: ]<metadata.component.purl>`, the
# name the uploader used before. The purl keeps its version; the project
# version is the release version (see upload-sbom.sh). Without purl,
# metadata.component.name is used.
# Args: SBOM file, [prefix]
# Output: leaf name
sbom_leaf_id() {
  local sbom_file="$1"
  local prefix="${2:-}"

  jq -er --arg prefix "$prefix" '
    .metadata.component as $c
    | (if ($c.purl // "") != "" then $c.purl else $c.name // empty end) as $id
    | if $id == null or $id == "" then empty
      elif $prefix != "" then "\($prefix): \($id)"
      else $id end
  ' "$sbom_file"
}

# The component version of an SBOM (purl version, else metadata.component.version)
sbom_component_version() {
  local sbom_file="$1"

  jq -r '
    .metadata.component as $c
    | (($c.purl // "") | capture("@(?<v>[^?#]*)").v) // $c.version // "unknown"
  ' "$sbom_file"
}
