#!/usr/bin/env python3
# SPDX-FileCopyrightText: © 2026 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Check a Prometheus text exposition against the format's line grammar.

Stands in for `promtool check metrics` where promtool is not installed
. Usage: check-exposition.py FILE
"""
import re
import sys

NAME = r"[a-zA-Z_:][a-zA-Z0-9_:]*"
LABELS = r"\{[^}]*\}"
VALUE = r"[+-]?(?:[0-9.]+(?:[eE][+-]?[0-9]+)?|Inf|NaN)"
SAMPLE = re.compile(rf"^({NAME})({LABELS})? ({VALUE})( [0-9]+)?$")
LABEL = re.compile(rf'^{NAME}="(?:[^"\\]|\\.)*"$')


def check(path):
    problems = []
    types, helps, seen = {}, set(), set()
    for number, line in enumerate(open(path, encoding="utf-8"), 1):
        line = line.rstrip("\n")
        if not line:
            continue
        if line.startswith("#"):
            parts = line.split(None, 3)
            if len(parts) > 2 and parts[1] == "TYPE":
                if parts[2] in types:
                    problems.append(f"{number}: second TYPE for {parts[2]}")
                types[parts[2]] = parts[3] if len(parts) > 3 else ""
            elif len(parts) > 2 and parts[1] == "HELP":
                if parts[2] in helps:
                    problems.append(f"{number}: second HELP for {parts[2]}")
                helps.add(parts[2])
            continue
        match = SAMPLE.match(line)
        if not match:
            problems.append(f"{number}: not a sample line: {line!r}")
            continue
        name, labels, _, _ = match.groups()
        if labels:
            for label in re.findall(r'[^,{}]+="(?:[^"\\]|\\.)*"', labels):
                if not LABEL.match(label.strip()):
                    problems.append(f"{number}: bad label {label!r}")
        series = (name, labels or "")
        if series in seen:
            problems.append(f"{number}: duplicate series {name}{labels or ''}")
        seen.add(series)
        family = name
        for suffix in ("_bucket", "_sum", "_count"):
            if name.endswith(suffix) and name[: -len(suffix)] in types:
                family = name[: -len(suffix)]
                break
        if family not in types:
            problems.append(f"{number}: no TYPE for {family}")
    return problems


if __name__ == "__main__":
    found = check(sys.argv[1])
    for problem in found:
        print(problem, file=sys.stderr)
    print(f"{'FAIL' if found else 'OK'}: {sys.argv[1]}")
    sys.exit(1 if found else 0)
