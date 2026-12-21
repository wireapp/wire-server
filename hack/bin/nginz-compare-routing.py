#!/usr/bin/env python3
"""Check that two versions of the nginz chart route all requests the same way.

Renders nginx.conf with both charts and compares the 'location' blocks:

1. Both configs must contain the same blocks and the same lines outside of
   them. Only the order may differ. Duplicate blocks are ignored.
2. nginx uses the first regex location that matches. For every pair of blocks
   whose order differs, the script checks whether some URL matches both
   regexes. If so, both blocks must be identical apart from the regex, because
   otherwise that URL would be handled differently.

Step 2 is exact: the regexes are turned into automata and intersected, instead
of trying sample URLs. Only the regex features used in values.yaml are
supported; anything else is an error.

The comparison runs for 'prod' and 'staging', with and without all
'extra_upstreams'. It needs helm and PyYAML.

With --show-overlaps, it also lists every pair from step 2 that overlaps, with an
example URL and whether both blocks are identical.

Example, comparing develop with the working tree:

  git worktree add --detach /tmp/nginz-develop origin/develop
  hack/bin/nginz-compare-routing.py /tmp/nginz-develop/charts/nginz charts/nginz
"""

import argparse
import collections
import re
import subprocess
import sys

import yaml

try:
    import re._constants as sc
    import re._parser as sp
except ImportError:  # Python < 3.11
    import sre_constants as sc
    import sre_parse as sp

# Regexes and URLs


class State:
    def __init__(self):
        self.eps = []  # transitions without a character
        self.chars = []  # (predicate, next state)
        self.at_end = []  # transitions only allowed at the end of the URL


def char_class(items):
    negate, tests = False, []
    for op, arg in items:
        if op is sc.NEGATE:
            negate = True
        elif op is sc.LITERAL:
            tests.append(lambda c, a=arg: ord(c) == a)
        elif op is sc.RANGE:
            tests.append(lambda c, a=arg: a[0] <= ord(c) <= a[1])
        else:
            raise ValueError(f"unsupported character class: {op}")
    return lambda c: any(t(c) for t in tests) != negate


def char_transition(start, predicate):
    state = State()
    start.chars.append((predicate, state))
    return state


def build(parsed, state):
    """Add the parsed regex to the automaton after 'state', return the end."""
    for op, arg in parsed:
        if op is sc.LITERAL:
            state = char_transition(state, lambda c, a=arg: ord(c) == a)
        elif op is sc.NOT_LITERAL:
            state = char_transition(state, lambda c, a=arg: ord(c) != a)
        elif op is sc.ANY:
            state = char_transition(state, lambda c: c != "\n")
        elif op is sc.IN:
            state = char_transition(state, char_class(arg))
        elif op is sc.SUBPATTERN:
            state = build(arg[-1], state)
        elif op is sc.BRANCH:
            end = State()
            for branch in arg[1]:
                begin = State()
                state.eps.append(begin)
                build(branch, begin).eps.append(end)
            state = end
        elif op is sc.MAX_REPEAT:
            low, high, inner = arg
            for _ in range(low):
                state = build(inner, state)
            end = State()
            if high is sc.MAXREPEAT:
                loop = State()
                state.eps.append(loop)
                build(inner, loop).eps.append(loop)
                loop.eps.append(end)
            else:
                state.eps.append(end)
                for _ in range(high - low):
                    state = build(inner, state)
                    state.eps.append(end)
            state = end
        elif op is sc.AT and arg is sc.AT_END:
            end = State()
            state.at_end.append(end)
            state = end
        else:
            raise ValueError(f"unsupported regex feature: {op} {arg}")
    return state


def automaton(regex):
    """nginx matches 'location ~*' regexes case-insensitively and unanchored."""
    start = State()
    end = build(sp.parse(regex.lower()), start)
    end.chars.append((lambda c: True, end))  # anything may follow the match
    return start, end



def reachable(states, at_end=False):
    """Return 'states' and all states reachable from them without a character."""
    result = set(states)
    todo = list(result)
    while todo:
        state = todo.pop()
        for nxt in state.eps + (state.at_end if at_end else []):
            if nxt not in result:
                result.add(nxt)
                todo.append(nxt)
    return frozenset(result)


def common_url(regex_a, regex_b):
    """Return a URL that both regexes match, or None. Breadth-first, so short."""
    (start_a, end_a), (start_b, end_b) = automaton(regex_a), automaton(regex_b)
    alphabet = sorted(set((regex_a + regex_b).lower()) - set("()[]^*+$?.\\|")) + ["~"]
    first = (reachable([start_a]), reachable([start_b]))
    seen, todo = {first}, collections.deque([(first, "")])
    while todo:
        (states_a, states_b), url = todo.popleft()
        if end_a in reachable(states_a, True) and end_b in reachable(states_b, True):
            return url
        for c in alphabet:
            nxt = tuple(
                reachable(t for s in states for test, t in s.chars if test(c))
                for states in (states_a, states_b)
            )
            if all(nxt) and nxt not in seen:
                seen.add(nxt)
                todo.append((nxt, url + c))
    return None


# Rendering and comparing


def render(chart, env, extra):
    command = [
        "helm", "template", "nginz", chart, "--show-only", "templates/configmap.yaml",
        "--set", f"nginx_conf.env={env},nginx_conf.external_env_domain=example.com",
        "--set", "secrets.basicAuth=x,secrets.zAuth.publicKeys=x",
    ]  # fmt: skip
    if extra:
        command += ["--set", "nginx_conf.enabled_extra_upstreams={" + ",".join(extra) + "}"]
    output = subprocess.run(command, check=True, capture_output=True, text=True).stdout
    for document in yaml.safe_load_all(output):
        if document and "nginx.conf" in document.get("data", {}):
            return document["data"]["nginx.conf"]
    sys.exit(f"error: {chart} renders no nginx.conf")


def split(conf):
    """Return the location blocks in order and the other lines, sorted."""
    blocks, other, lines = [], [], [l.rstrip() for l in conf.split("\n") if l.strip()]
    i = 0
    while i < len(lines):
        if re.match(r"\s*location ~\* ", lines[i]):
            indent = lines[i][: len(lines[i]) - len(lines[i].lstrip())]
            block = []
            while True:
                block.append(lines[i])
                i += 1
                if block[-1] == indent + "}":
                    break
            blocks.append("\n".join(block))
        else:
            other.append(lines[i].strip())
            i += 1
    return blocks, sorted(other)


def regex_and_body(block):
    first, body = block.split("\n", 1)
    return re.match(r"\s*location ~\* \^(.*) \{$", first)[1], body


def compare(old_conf, new_conf):
    """Return the problems, the number of swapped pairs and the overlapping pairs.

    An overlapping pair is (example URL, regex matched before, regex matched now,
    whether both blocks are identical apart from the regex).
    """
    old_blocks, old_other = split(old_conf)
    new_blocks, new_other = split(new_conf)
    old_blocks = list(dict.fromkeys(old_blocks))  # the first duplicate wins
    new_blocks = list(dict.fromkeys(new_blocks))
    problems = []
    if old_other != new_other:
        diff = set(old_other) ^ set(new_other)
        problems.append(f"lines outside of locations differ: {sorted(diff)[:5]}")
    old_set, new_set = set(old_blocks), set(new_blocks)
    for block in old_set - new_set:
        problems.append(f"only in old: {block.splitlines()[0].strip()}")
    for block in new_set - old_set:
        problems.append(f"only in new: {block.splitlines()[0].strip()}")

    common = [b for b in old_blocks if b in new_set]
    position = {b: i for i, b in enumerate(new_blocks)}
    swapped, overlapping = 0, []
    for i, a in enumerate(common):
        for b in common[i + 1 :]:
            if position[b] > position[a]:
                continue
            swapped += 1
            (regex_a, body_a), (regex_b, body_b) = regex_and_body(a), regex_and_body(b)
            url = common_url(regex_a, regex_b)
            if url is None:
                continue
            overlapping.append((url, regex_a, regex_b, body_a == body_b))
            if body_a != body_b:
                problems.append(
                    f"{url} is handled differently: it matched {regex_a} "
                    f"before and matches {regex_b} now"
                )
    return problems, swapped, overlapping


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("old", help="directory of the old nginz chart")
    parser.add_argument("new", help="directory of the new nginz chart")
    parser.add_argument(
        "--show-overlaps",
        action="store_true",
        help="list all pairs of routes that changed places and can match the same URL",
    )
    args = parser.parse_args()

    with open(f"{args.new}/values.yaml", encoding="utf-8") as f:
        extra = sorted(yaml.safe_load(f)["nginx_conf"].get("extra_upstreams") or {})
    failed = False
    for env in ("prod", "staging"):
        for extra_upstreams in ([], extra):
            problems, swapped, overlapping = compare(
                render(args.old, env, extra_upstreams),
                render(args.new, env, extra_upstreams),
            )
            print(
                f"env={env} enabled_extra_upstreams={extra_upstreams}: "
                f"{swapped} pairs in a different order, {len(overlapping)} of them "
                f"overlap, {len(problems)} problems"
            )
            for problem in problems:
                print(f"  {problem}")
            if args.show_overlaps:
                for url, before, now, same in overlapping:
                    result = "same handling" if same else "DIFFERENT HANDLING"
                    print(f"  overlap: {url}  before: {before}  now: {now}  {result}")
            failed = failed or bool(problems)
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
