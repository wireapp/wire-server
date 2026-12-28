#!/usr/bin/env python3
"""Convert nginz values from lists to maps.

'upstreams.<name>', 'extra_upstreams.<name>' and 'user_rate_limit_request_zones'
used to be lists, which replaced the chart's defaults completely. They are maps
now, which Helm merges with the defaults. This script prints the maps that
replace the lists in your values. They contain only what differs from the
defaults.

--old-defaults must be the nginz values.yaml of the chart version that your lists
were copied from. With another version, routes that were added or removed in the
meantime look like changes you made.

Example:

  git show <old tag>:charts/nginz/values.yaml > old-defaults.yaml
  nginz-migrate-values.py --old-defaults old-defaults.yaml my-values.yaml

Check the warnings on stderr, then compare the output of 'helm template' before
and after.
"""

import argparse
import os
import re
import sys

import yaml

NEW_DEFAULTS = os.path.join(
    os.path.dirname(os.path.realpath(__file__)), "../../charts/nginz/values.yaml"
)
ZONE = re.compile(
    r"\s*limit_req_zone\s+(\S+)\s+zone=([^:\s]+):(\S+)\s+rate=([^;\s]+)\s*;\s*"
)
GROUPS = ("upstreams", "extra_upstreams")


def warn(message):
    print(f"warning: {message}", file=sys.stderr)


def load(path):
    """Return 'nginx_conf' and whether it is nested under 'nginz'."""
    with open(path, encoding="utf-8") as f:
        values = yaml.safe_load(f) or {}
    nested = "nginx_conf" not in values and "nginz" in values
    if nested:
        values = values["nginz"] or {}
    return values.get("nginx_conf") or {}, nested


def zones_to_map(zones):
    result = {}
    for line in zones or []:
        match = ZONE.fullmatch(line)
        if match:
            key, name, size, rate = match.groups()
            result[name] = {"key": key, "size": size, "rate": rate}
        else:
            warn(f"cannot convert this zone, please do it by hand: {line}")
    return result


def routes_by_path(routes):
    result = {}
    for route in routes or []:
        route = dict(route)
        if "specific_rate_limits" in route:
            route["specific_rate_limits"] = {
                limit["zone"]: {k: v for k, v in limit.items() if k != "zone"}
                for limit in route["specific_rate_limits"] or []
            }
        # nginx uses the first of several routes with the same path.
        result.setdefault(route["path"], route)
    return result


def changes(old, new):
    """Return what has to be merged into 'old' to get 'new'."""
    result = {key: None for key in old if key not in new}
    for key, value in new.items():
        if key not in old:
            result[key] = value
        elif isinstance(value, dict) and isinstance(old[key], dict):
            nested = changes(old[key], value)
            if nested:
                result[key] = nested
        elif value != old[key]:
            result[key] = value
    return result


def generate_name(path, taken):
    path = re.sub(r"\([^()]*\)\*?", "-", path)
    base = re.sub(r"[^a-zA-Z0-9]+", "-", path).strip("-") or "root"
    name, n = base, 2
    while name in taken:
        name, n = f"{base}-{n}", n + 1
    return name


def convert_routes(at, routes, old_routes, new_defaults):
    mine, old = routes_by_path(routes), routes_by_path(old_routes)
    names = {route["path"]: name for name, route in new_defaults.items()}
    taken = set(new_defaults)
    result = {}

    for path, route in mine.items():
        if path in names:
            diff = changes(old.get(path, new_defaults[names[path]]), route)
            if diff:
                result[names[path]] = diff
        elif path not in old:
            name = generate_name(path, taken)
            taken.add(name)
            result[name] = route
            warn(f"{at}.{name}: your own route {path}, check its name and order")
        elif route != old[path]:
            warn(
                f"{at}: you changed the route {path}, which is not a default "
                f"anymore. Not converted: {changes(old[path], route)}"
            )

    for path in old:
        if path not in mine:
            if path in names:
                result[names[path]] = {"enabled": False}
            else:
                warn(f"{at}: you removed {path}. Its path has changed or it is gone")

    common = [path for path in old if path in mine]
    if common != [path for path in mine if path in old]:
        warn(f"{at}: you changed the order of routes, check if you need 'priority'")
    return result


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("values", help="your values file with the lists")
    parser.add_argument(
        "--old-defaults",
        required=True,
        help="values.yaml of the nginz chart your lists were copied from",
    )
    parser.add_argument(
        "--new-defaults",
        default=NEW_DEFAULTS,
        help="values.yaml of the new nginz chart (default: the one in this repository)",
    )
    args = parser.parse_args()
    mine, nested = load(args.values)
    old, _ = load(args.old_defaults)
    new, _ = load(args.new_defaults)

    zones_key = "user_rate_limit_request_zones"
    if not isinstance(old.get(zones_key), list):
        sys.exit("error: --old-defaults does not contain lists, is it the old version?")
    if not isinstance(new.get(zones_key), dict):
        sys.exit("error: --new-defaults does not contain maps, is it the new version?")

    result = {}
    if isinstance(mine.get(zones_key), list):
        # Zones missing from the list are harmless, so they are not removed.
        old_zones, zones = zones_to_map(old[zones_key]), {}
        for name, zone in zones_to_map(mine[zones_key]).items():
            diff = changes(old_zones.get(name, new[zones_key].get(name, {})), zone)
            if diff:
                zones[name] = diff
        if zones:
            result[zones_key] = zones
    for group in GROUPS:
        for upstream, routes in (mine.get(group) or {}).items():
            if not isinstance(routes, list):
                continue
            converted = convert_routes(
                f"{group}.{upstream}",
                routes,
                (old.get(group) or {}).get(upstream),
                (new.get(group) or {}).get(upstream) or {},
            )
            if converted:
                result.setdefault(group, {})[upstream] = converted

    if not result:
        print("# Nothing to override: remove the lists from your values.")
        return
    result = {"nginx_conf": result}
    if nested:
        result = {"nginz": result}
    print(yaml.safe_dump(result, sort_keys=False), end="")


if __name__ == "__main__":
    main()
