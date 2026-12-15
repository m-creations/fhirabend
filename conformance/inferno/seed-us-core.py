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

# A relative reference, with or without a version. Absolute URLs,
# urn:uuid and #fragment references are not resolved against the store.
RELATIVE = re.compile(r"^([A-Z][A-Za-z]+)/([A-Za-z0-9.-]{1,64})(?:/_history/\d+)?$")


def references(node, out):
    if isinstance(node, dict):
        ref = node.get("reference")
        if isinstance(ref, str):
            match = RELATIVE.match(ref)
            if match:
                out.add(f"{match.group(1)}/{match.group(2)}")
        for value in node.values():
            references(value, out)
    elif isinstance(node, list):
        for value in node:
            references(value, out)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--examples", required=True,
                        help="the package's example/ directory")
    parser.add_argument("--url", required=True,
                        help="the tenant's FHIR base, e.g. "
                             "http://localhost:8080/fhir")
    parser.add_argument("--token", default=os.environ.get("SYSTEM_TOKEN", ""),
                        help="bearer token, when enforcement is already on")
    parser.add_argument("--map-out",
                        help="write the Type/id to server id map here")
    args = parser.parse_args()

    resources = {}
    for name in sorted(os.listdir(args.examples)):
        if not name.endswith(".json"):
            continue
        with open(os.path.join(args.examples, name)) as handle:
            resource = json.load(handle)
        rtype = resource.get("resourceType")
        rid = resource.get("id")
        if not rtype or not rid or rtype == "Bundle":
            continue
        resources[f"{rtype}/{rid}"] = resource

    dropped = {}
    changed = True
    while changed:
        changed = False
        for key, resource in list(resources.items()):
            refs = set()
            references(resource, refs)
            missing = sorted(target for target in refs
                             if target not in resources)
            if missing:
                dropped[key] = missing
                del resources[key]
                changed = True
    for key, missing in sorted(dropped.items()):
        print(f"skip {key}: references {', '.join(missing)}")

    bundle = {
        "resourceType": "Bundle",
        "type": "transaction",
        "entry": [{"resource": resource,
                   "request": {"method": "POST", "url": key.split("/")[0]}}
                  for key, resource in resources.items()],
    }
    headers = {"Content-Type": "application/fhir+json",
               "Accept": "application/fhir+json"}
    if args.token:
        headers["Authorization"] = f"Bearer {args.token}"
    request = urllib.request.Request(args.url, data=json.dumps(bundle).encode(),
                                     headers=headers, method="POST")
    try:
        with urllib.request.urlopen(request) as response:
            body = json.load(response)
    except urllib.error.HTTPError as error:
        print(f"transaction answered {error.code}:", file=sys.stderr)
        print(error.read().decode(errors="replace")[:4000], file=sys.stderr)
        sys.exit(1)

    mapping = {}
    for key, entry in zip(resources, body.get("entry", [])):
        location = entry.get("response", {}).get("location", "")
        match = re.match(r"^[A-Za-z]+/([0-9a-f-]{36})", location)
        if match:
            mapping[key] = match.group(1)
    print(f"seeded {len(mapping)} resources, skipped {len(dropped)}")
    if args.map_out:
        with open(args.map_out, "w") as out:
            json.dump(mapping, out, indent=2)
            out.write("\n")

    patient = mapping.get("Patient/example")
    if not patient:
        print("Patient/example was not seeded", file=sys.stderr)
        sys.exit(1)
    # Last line on purpose: the caller reads it.
    print(patient)


if __name__ == "__main__":
    main()
