#!/usr/bin/env python3
"""Generate Helm values that limit how often each user can call /list-users.

Reads the nginz chart's values.yaml and prints only the values that have to be
overridden: the list of rate limit zones and the list of brig routes. Helm
replaces lists instead of merging them, so both are complete copies with the new
limit added. Use the values.yaml of the chart version you deploy.

The limit applies per user and per nginz pod, to all API versions of /list-users
together. It comes on top of nginz's general per-user limit. As with that limit,
IPs in 'rate_limit_exemptions' and 'simulators' are exempt.

Example, for use with the wire-server chart:

  nginz-limit-list-users.py --subchart charts/nginz/values.yaml > list-users-limit.yaml
  helm upgrade ... -f <your values> -f list-users-limit.yaml
"""

import argparse
import re
import sys

ZONE = "list_users_per_user"


def indent(line):
    return len(line) - len(line.lstrip())


def is_content(line):
    return line.strip() and not line.lstrip().startswith("#")


def block(lines, key):
    """Return the line '<key>:' and everything nested below it."""
    starts = [i for i, l in enumerate(lines) if re.match(rf"\s*{key}:\s*(#.*)?$", l)]
    if len(starts) != 1:
        sys.exit(f"error: expected exactly one '{key}:', found {len(starts)}")
    start = starts[0]
    end = start + 1
    for i in range(start + 1, len(lines)):
        if not is_content(lines[i]):
            continue
        # List items may have the same indentation as their key.
        is_item = lines[i].lstrip().startswith("- ")
        if indent(lines[i]) < indent(lines[start]) + (0 if is_item else 1):
            break
        end = i + 1
    return lines[start:end]


def add_zone(zones, rate):
    first = next((line for line in zones[1:] if is_content(line)), None)
    if first is None:
        sys.exit("error: 'user_rate_limit_request_zones' has no entries")
    pad = " " * indent(first)
    # The key is empty for exempt IPs and without a token. nginx ignores empty keys.
    zone = f"{pad}- limit_req_zone $rate_limited_by_zuser zone={ZONE}:12m rate={rate};"
    return zones + [zone]


def add_location_limit(routes, burst, delay):
    starts = [
        i
        for i, line in enumerate(routes)
        if re.match(r"\s*- path: /list-users\$?\s*(#.*)?$", line)
    ]
    if len(starts) != 1:
        sys.exit(f"error: expected exactly one /list-users route, found {len(starts)}")
    start = starts[0]
    dash = indent(routes[start])
    for line in routes[start + 1 :]:
        if is_content(line) and indent(line) <= dash:
            break
        for key in ("specific_rate_limits", "unlimited_requests_endpoint"):
            if line.strip().startswith(f"{key}:"):
                sys.exit(f"error: /list-users already has '{key}'")
    pad = " " * (dash + 2)
    limit = [f"{pad}specific_rate_limits:", f"{pad}- zone: {ZONE}"]
    if delay is not None:
        # The template always appends 'nodelay;', which excludes 'delay'. It copies
        # the burst verbatim, so end the directive here and comment out the rest.
        limit.append(f'{pad}  burst: "{burst} delay={delay}; #"')
        # Drop the general per-user limit for this route. Its burst of 20 would
        # reject requests that are supposed to wait.
        limit.insert(0, f"{pad}unlimited_requests_endpoint: true")
    elif burst > 0:  # nginx refuses to start with 'burst=0'
        limit.append(f"{pad}  burst: {burst}")
    return routes[: start + 1] + limit + routes[start + 1 :]


def rate(value):
    if not re.fullmatch(r"[1-9][0-9]*r/[sm]", value):
        raise argparse.ArgumentTypeError("must look like 2r/s or 90r/m")
    return value


def burst(value):
    if not re.fullmatch(r"[0-9]+", value):
        raise argparse.ArgumentTypeError("must be a whole number")
    return int(value)


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("values", help="path to the nginz chart's values.yaml")
    parser.add_argument(
        "--rate",
        type=rate,
        default="2r/s",
        help="allowed rate per user (default: %(default)s)",
    )
    parser.add_argument(
        "--burst",
        type=burst,
        default=20,
        help="extra requests accepted at once (default: %(default)s). The web app "
        "loads 2000 users with 10 simultaneous requests, so keep this at 9 or more",
    )
    parser.add_argument(
        "--delay",
        type=burst,
        help="forward this many extra requests at once and make the ones above it, up "
        "to --burst, wait instead of rejecting them. The longest wait is "
        "(burst - delay) / rate; keep it well below the timeouts of proxies in "
        "front of nginz (default: never wait)",
    )
    parser.add_argument(
        "--subchart",
        action="store_true",
        help="nest the output under 'nginz:', as the wire-server chart expects",
    )
    args = parser.parse_args()
    if args.delay is not None and not 0 < args.delay < args.burst:
        parser.error("--delay must be at least 1 and less than --burst")

    with open(args.values, encoding="utf-8") as f:
        nginx_conf = block(f.read().splitlines(), "nginx_conf")

    zones = add_zone(block(nginx_conf, "user_rate_limit_request_zones"), args.rate)
    upstreams = block(nginx_conf, "upstreams")
    brig = add_location_limit(block(upstreams, "brig"), args.burst, args.delay)

    lines = [nginx_conf[0], *zones, upstreams[0], *brig]
    if args.subchart:
        lines = ["nginz:"] + ["  " + line if line else line for line in lines]
    print("\n".join(lines))


if __name__ == "__main__":
    main()
