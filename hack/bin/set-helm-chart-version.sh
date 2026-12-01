#!/usr/bin/env bash

USAGE="Write version to chart and subcharts (if any). Usage: $0 <chartname> <semantic version>"
chart=${1:?$USAGE}
version=${2:?$USAGE}

TOP_LEVEL="$( cd "$( dirname "${BASH_SOURCE[0]}" )/../.." && pwd )"
CHARTS_DIR="$TOP_LEVEL/.local/charts"
tempfile=$(mktemp)

# (sed usage should be portable for both GNU sed and BSD (Mac OS) sed)

function update_chart(){
    local chart_file="$1"
    sed -e "s/^version: .*/version: $target_version/g" "$chart_file" > "$tempfile" && mv "$tempfile" "$chart_file"
    return 0
}

function write_versions() {
    local target_version="$1"

    # update chart version
    update_chart Chart.yaml

    # update local dependencies, if any
    if [[ -e requirements.yaml ]]; then
        # Only local subcharts are released in lockstep with this chart.
        awk -v version="$target_version" '
            function update_dependency() {
                if (local_repository && version_line) {
                    sub(/"[^"]*"/, "\"" version "\"", lines[version_line])
                }
            }
            /^[[:space:]]*- name:/ {
                update_dependency()
                local_repository = 0
                version_line = 0
            }
            /^[[:space:]]+version: "/ { version_line = NR }
            /^[[:space:]]+repository: "file:\/\// { local_repository = 1 }
            { lines[NR] = $0 }
            END {
                update_dependency()
                for (line = 1; line <= NR; line++) print lines[line]
            }
        ' requirements.yaml > "$tempfile" && mv "$tempfile" requirements.yaml
        for dep in $(helm dependency list | grep -v NAME | awk '{print $1}'); do
            if [[ -d "$CHARTS_DIR/$dep" ]] && [[ "$chart" != "$dep" ]]; then
                (cd "$CHARTS_DIR/$dep" && write_versions "$target_version")
            fi
        done
    fi
    return 0
}

cd "$CHARTS_DIR/$chart" && write_versions "$version"
