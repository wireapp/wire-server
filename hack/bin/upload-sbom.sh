#!/usr/bin/env bash

# Upload a SBOM file and ensure the project structure exists.
#
#   <project-name> @ <version>
#   └── <source> @ <version>              e.g. "Helm charts", "nix-docker-runtime"
#       └── <leaf-id> @ <version>         e.g. "brig: pkg:oci/..."   <- this SBOM
#
# The names are the ones the uploader used before. Source names are not unique
# to wire-server; if a source project of this version already has another
# parent, the upload stops instead of moving it.
#
# The leaf version is the release version, not the component version (that one
# stays in the BOM and the project purl). So a leaf belongs to exactly one
# release and is never shared with (or moved away from) older releases.
#
# See dependency-track-common.sh for the environment variables.

set -euo pipefail

# shellcheck source=hack/bin/dependency-track-common.sh
source "$(dirname "$0")/dependency-track-common.sh"

# Parse arguments
SBOM_FILE="${1:-}"
SOURCE_NAME="${2:-}"
PROJECT_NAME="${3:-}"
VERSION="${4:-}"
LEAF_ID="${5:-}"

if [[ -z "$SBOM_FILE" ]] || [[ -z "$SOURCE_NAME" ]] || [[ -z "$PROJECT_NAME" ]] || [[ -z "$VERSION" ]]; then
  echo "Usage: $0 <sbom-file> <source-name> <project-name> <version> [leaf-id]"
  echo "  sbom-file: Path to SBOM JSON file to upload"
  echo "  source-name: Collection project name (e.g. 'Helm charts', 'nix-docker-runtime')"
  echo "  project-name: Root project name (e.g. 'wire-server')"
  echo "  version: Release version, used for all created projects"
  echo "  leaf-id: Leaf project name (optional, default: [<chart>: ]<purl> from the SBOM metadata)"
  echo ""
  echo "Environment variables:"
  echo "  DEPENDENCY_TRACK_URL: Base URL of Dependency Track (required)"
  echo "  DEPENDENCY_TRACK_API_KEY: API key for Dependency Track (required)"
  echo "  DRY_RUN=1: Only print what would be done"
  echo "  DEPENDENCY_TRACK_DEACTIVATE_PREVIOUS=1: Deactivate other versions of this leaf"
  exit 1
fi

if [[ ! -f "$SBOM_FILE" ]]; then
  echo "ERROR: SBOM file not found: $SBOM_FILE" >&2
  exit 1
fi

dt_init

if [[ -z "$LEAF_ID" ]] && ! LEAF_ID=$(sbom_leaf_id "$SBOM_FILE" "$(sbom_leaf_prefix "$SBOM_FILE" "")"); then
  echo "ERROR: Neither metadata.component.purl nor metadata.component.name found in $SBOM_FILE" >&2
  exit 1
fi

COLLECTION_NAME="$SOURCE_NAME"
LEAF_NAME="$LEAF_ID"

purl=$(jq -r '.metadata.component.purl // empty' "$SBOM_FILE")
external_refs=$(jq -c '.metadata.component.externalReferences // null' "$SBOM_FILE")

echo "Uploading SBOM: $SBOM_FILE"
echo "  Component: $(jq -r '.metadata.component.name // "-"' "$SBOM_FILE") ($(sbom_component_version "$SBOM_FILE"))"
echo "  Purl: ${purl:--}"
echo "  Project: $LEAF_NAME @ $VERSION"
echo "  Collection: $COLLECTION_NAME @ $VERSION"
echo "  Root: $PROJECT_NAME @ $VERSION"
echo ""

# Step 1: Ensure root and collection (source) projects
root_uuid=$(dt_ensure_project "$PROJECT_NAME" "$VERSION" "" "root project")
collection_uuid=$(dt_ensure_project "$COLLECTION_NAME" "$VERSION" "$root_uuid" "collection project")

# Step 2: If the leaf exists already (re-run), it must belong to our collection
if ! dt_dry_run; then
  rc=0
  leaf=$(dt_lookup_project "$LEAF_NAME" "$VERSION") || rc=$?
  if [[ $rc -eq 2 ]]; then
    exit 1
  fi
  if [[ $rc -eq 0 ]]; then
    dt_check_parent "$(echo "$leaf" | jq -r '.uuid')" "$collection_uuid" "leaf project '$LEAF_NAME' @ '$VERSION'"
  fi
fi

# Step 3: Upload BOM (creates the leaf as child of the collection if missing)
dt_upload_bom "$LEAF_NAME" "$VERSION" "$collection_uuid" "$SBOM_FILE"

if dt_dry_run; then
  echo "[dry-run] Set purl and external references of '$LEAF_NAME' @ '$VERSION'"
  dt_deactivate_other_versions "$LEAF_NAME" "$VERSION" yes
  echo ""
  exit 0
fi

# Step 4: Verify the leaf's parent. Attach it only if it has none (i.e. the
# upload did not apply the parent); never move it away from another parent.
if ! leaf=$(dt_lookup_project "$LEAF_NAME" "$VERSION"); then
  echo "✗ Leaf project not found after BOM upload" >&2
  exit 1
fi
leaf_uuid=$(echo "$leaf" | jq -r '.uuid')
leaf_is_latest=$(echo "$leaf" | jq '.isLatest == true')
leaf_parent=$(dt_parent_uuid "$leaf_uuid")
if [[ -z "$leaf_parent" ]]; then
  echo "Leaf project has no parent, attaching it to the collection..."
  dt_patch_project "$leaf_uuid" "$(jq -n --arg p "$collection_uuid" --argjson latest "$leaf_is_latest" \
    '{parent: {uuid: $p}, isLatest: $latest}')"
fi
dt_check_parent "$leaf_uuid" "$collection_uuid" "leaf project '$LEAF_NAME' @ '$VERSION'"
echo "✓ Leaf project $leaf_uuid is child of collection $collection_uuid"

# Step 5: Set purl and external references (not taken from the BOM on upload)
dt_patch_project "$leaf_uuid" "$(jq -n \
  --arg purl "$purl" \
  --argjson refs "$external_refs" \
  --argjson latest "$leaf_is_latest" \
  '{isLatest: $latest}
    + (if $purl != "" then {purl: $purl} else {} end)
    + (if $refs != null then {externalReferences: $refs} else {} end)')"

# Step 6 (opt-in): Deactivate other versions of this leaf
dt_deactivate_other_versions "$LEAF_NAME" "$VERSION" yes

echo "✓ Upload completed successfully"
echo ""
