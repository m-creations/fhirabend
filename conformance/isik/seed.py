#!/usr/bin/env python3
# SPDX-FileCopyrightText: © 2026 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later

import argparse
import json
import os
import re
import sys
import urllib.error
import urllib.request

REFERENCE = re.compile(r"^([A-Z][A-Za-z]+)/([A-Za-z0-9.-]{1,64})$")


def post(url, bundle, token):
    headers = {"Content-Type": "application/fhir+json",
               "Accept": "application/fhir+json"}
    if token:
        headers["Authorization"] = f"Bearer {token}"
    request = urllib.request.Request(url, data=json.dumps(bundle).encode(),
                                     headers=headers, method="POST")
    try:
        with urllib.request.urlopen(request) as response:
            return json.load(response)
    except urllib.error.HTTPError as error:
        print(f"transaction answered {error.code}:", file=sys.stderr)
        print(error.read().decode(errors="replace")[:4000], file=sys.stderr)
        sys.exit(1)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--bundle", required=True)
    parser.add_argument("--template", required=True,
                        help="the suite's basis.yaml, with placeholder ids")
    parser.add_argument("--url", required=True, help="the tenant's FHIR base")
    parser.add_argument("--out", required=True,
                        help="where the suite reads testdata/Stufe5/basis.yaml")
    parser.add_argument("--token", default=os.environ.get("SYSTEM_TOKEN", ""))
    args = parser.parse_args()

    with open(args.bundle) as handle:
        bundle = json.load(handle)
    keys = [f"{e['resource']['resourceType']}/{e['resource']['id']}"
            for e in bundle["entry"]]
    answer = post(args.url, bundle, args.token)

    # The response carries one location per entry, in entry order.
    by_id = {}
    for key, entry in zip(keys, answer.get("entry", [])):
        location = entry.get("response", {}).get("location", "")
        match = re.match(r"^[A-Za-z]+/([0-9a-f-]{36})", location)
        if match:
            by_id[key.split("/", 1)[1]] = match.group(1)
    print(f"seeded {len(by_id)} of {len(keys)} resources")

    # Every value that names one of our resources, bare or as Type/id,
    # becomes the server's identifier; everything else stays literal.
    replaced = 0
    lines = []
    with open(args.template) as handle:
        for line in handle:
            key, sep, value = line.rstrip("\n").partition(": ")
            if sep:
                value = value.strip()
                match = REFERENCE.match(value)
                if value in by_id:
                    value = by_id[value]
                    replaced += 1
                elif match and match.group(2) in by_id:
                    value = f"{match.group(1)}/{by_id[match.group(2)]}"
                    replaced += 1
                line = f"{key}: {value}\n"
            lines.append(line)
    os.makedirs(os.path.dirname(args.out), exist_ok=True)
    with open(args.out, "w") as out:
        out.writelines(lines)
    print(f"wrote {args.out}, {replaced} identifiers filled in")


if __name__ == "__main__":
    main()
