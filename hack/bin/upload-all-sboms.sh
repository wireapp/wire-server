#!/usr/bin/env bash

set -euo pipefail

# Script to upload all generated SBOMs to Dependency Track
#
# Sources are discovered from the directory layout: every directory below
# tmp/sboms that contains CycloneDX JSON files is one source, named after its
# relative path with `/` replaced by `-` (e.g. tmp/sboms/nix-docker-images/runtime
# -> `nix-docker-images-runtime`). Hidden directories (e.g. `.oci-cache`) are
# skipped. Each source becomes a collection project `<project-name>/<source>`
# below the root project `<project-name>`; see upload-sbom.sh.
#
# See dependency-track-common.sh for the environment variables.

# shellcheck source=hack/bin/dependency-track-common.sh
source "$(dirname "$0")/dependency-track-common.sh"

PROJECT_NAME="${1:-}"
VERSION="${2:-}"

if [[ -z "$PROJECT_NAME" ]] || [[ -z "$VERSION" ]]; then
  echo "Usage: $0 <project-name> <version>" >&2
  echo "  project-name: Dependency Track root project name" >&2
  echo "  version: Release version" >&2
  exit 1
fi

dt_init

# SBOM directory (default: tmp/sboms in the git repository root) and script directory
SBOMS_DIR="${SBOMS_DIR:-$(git rev-parse --show-toplevel)/tmp/sboms}"

SCRIPT_DIR="$(dirname "$0")"

if [[ ! -d "$SBOMS_DIR" ]]; then
  echo "ERROR: SBOM directory not found: $SBOMS_DIR" >&2
  exit 1
fi

# Relative paths of all SBOM directories (excluding hidden directories)
sbom_dirs=$(cd "$SBOMS_DIR" && find . -mindepth 2 -path '*/.*' -prune -o -type f -name '*.json' -print \
  | sed -e 's|/[^/]*$||' -e 's|^\./||' | sort -u)

if [[ -z "$sbom_dirs" ]]; then
  echo "ERROR: No SBOMs found in $SBOMS_DIR" >&2
  exit 1
fi

while IFS= read -r dir; do
  source_name="${dir//\//-}"
  echo "=== Source '$source_name' ($SBOMS_DIR/$dir) ==="

  # Map each CycloneDX SBOM to its stable leaf id: "<leaf-id>\t<file>"
  entries=""
  while IFS= read -r sbom; do
    if [[ "$(jq -r '.bomFormat // empty' "$sbom" 2>/dev/null)" != "CycloneDX" ]]; then
      echo "Skipping $sbom (not a CycloneDX SBOM)"
      continue
    fi
    if ! leaf_id=$(sbom_leaf_id "$sbom"); then
      echo "ERROR: Neither metadata.component.purl nor metadata.component.name found in $sbom" >&2
      exit 1
    fi
    entries+="${leaf_id}"$'\t'"${sbom}"$'\n'
  done < <(find "$SBOMS_DIR/$dir" -maxdepth 1 -type f -name '*.json' | sort)

  # Several SBOMs with the same leaf id (e.g. one chart using two tags of the
  # same image) would overwrite each other. Keep them apart by keeping the
  # purl version in these ids only.
  duplicates=$(printf %s "$entries" | cut -f1 | sort | uniq -d)

  while IFS=$'\t' read -r leaf_id sbom; do
    [[ -z "$sbom" ]] && continue
    if [[ -n "$duplicates" ]] && grep -qxF -- "$leaf_id" <<< "$duplicates"; then
      leaf_id=$(sbom_leaf_id "$sbom" versioned)
      echo "WARNING: Leaf id is not unique in source '$source_name', using '$leaf_id' for $sbom" >&2
    fi
    "$SCRIPT_DIR/upload-sbom.sh" "$sbom" "$source_name" "$PROJECT_NAME" "$VERSION" "$leaf_id"
  done <<< "$entries"

  # Opt-in retention: other versions of this collection (including their leaves)
  dt_deactivate_other_versions "$PROJECT_NAME/$source_name" "$VERSION" yes
done <<< "$sbom_dirs"

# Opt-in retention: other versions of the root. Without cascading: collections
# of other sources are deactivated by their own upload jobs. Until all of them
# ran, Dependency Track refuses to deactivate the old root (warning only).
dt_deactivate_other_versions "$PROJECT_NAME" "$VERSION" no

if dt_dry_run; then
  echo "✓ Dry run completed, nothing was uploaded"
else
  echo "✓ All SBOMs uploaded successfully"
fi
