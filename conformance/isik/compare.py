#!/usr/bin/env python3
# SPDX-FileCopyrightText: © 2026 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later

import argparse
import glob
import json
import os
import sys

FAILED = ("failed", "undefined", "pending", "ambiguous")


def outcome(element):
    statuses = [step.get("result", {}).get("status")
                for step in element.get("steps", [])
                + element.get("before", []) + element.get("after", [])]
    if any(status in FAILED for status in statuses):
        return "fail"
    if any(status == "skipped" for status in statuses):
        return "skip"
    return "pass"


def outcomes(json_dir):
    lines = []
    for path in sorted(glob.glob(os.path.join(json_dir, "*.json"))):
        with open(path) as handle:
            features = json.load(handle)
        for feature in features:
            name = os.path.basename(feature.get("uri", "?")).replace(".feature", "")
            for element in feature.get("elements", []):
                if element.get("type") != "scenario":
                    continue
                lines.append(f"{outcome(element)}\t{name}\t"
                             f"{element.get('name', '')}\t{element.get('line', 0)}")
    return sorted(lines)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--json", required=True, help="target/cucumber-parallel/")
    parser.add_argument("--expected", required=True)
    parser.add_argument("--actual", required=True)
    args = parser.parse_args()

    actual = outcomes(args.json)
    if not actual:
        print("no Cucumber JSON found; the suite did not run", file=sys.stderr)
        sys.exit(2)
    os.makedirs(os.path.dirname(args.actual) or ".", exist_ok=True)
    with open(args.actual, "w") as out:
        out.write("\n".join(actual) + "\n")
    counts = {s: sum(1 for l in actual if l.startswith(s)) for s in ("pass", "fail", "skip")}
    print(f"{len(actual)} scenarios: {counts}")

    if not os.path.exists(args.expected):
        with open(args.expected, "w") as out:
            out.write("\n".join(actual) + "\n")
        print(f"no baseline; wrote {args.expected}. Review and commit it.")
        sys.exit(3)
    with open(args.expected) as handle:
        expected = [l.rstrip("\n") for l in handle if l.strip()]
    gone = sorted(set(expected) - set(actual))
    new = sorted(set(actual) - set(expected))
    if not gone and not new:
        print("matches the baseline")
        return
    for line in gone:
        print(f"- {line}")
    for line in new:
        print(f"+ {line}")
    sys.exit(1)


if __name__ == "__main__":
    main()
