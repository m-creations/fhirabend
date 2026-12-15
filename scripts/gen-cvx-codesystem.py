#!/usr/bin/env python3
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
"""Convert the CDC cvx.txt table into one complete CVX CodeSystem.

Usage: gen-cvx-codesystem.py <cvx.txt> [resource-id]

Writes the resource to stdout and a one-line count to stderr. The
resource id is only needed for the PUT that replaces a stored CVX
code system with a newer release.
"""
import json
import sys

CVX = "http://hl7.org/fhir/sid/cvx"
SOURCE = ("https://www2a.cdc.gov/vaccines/iis/iisstandards/downloads/"
          "cvx.txt")
COPYRIGHT = (
    "The CVX vaccine administered code set is published by the US "
    "Centers for Disease Control and Prevention (CDC) and, as a work "
    "of the US federal government, is in the public domain. Source: "
    + SOURCE)

COLUMNS = 7


def rows(path):
    # the file carries a byte-order mark and CRLF endings, and pads
    # the code column with spaces to a fixed width
    with open(path, encoding="utf-8-sig") as handle:
        for line in handle:
            if not line.strip():
                continue
            fields = line.rstrip("\r\n").split("|")
            if len(fields) != COLUMNS:
                sys.exit(f"cvx.txt: {len(fields)} columns, expected "
                         f"{COLUMNS}: {line[:60]!r}")
            yield [field.strip() for field in fields]


def main():
    path = sys.argv[1]
    resource_id = sys.argv[2] if len(sys.argv) > 2 else None
    concepts, version = [], ""
    for code, short, full, _note, status, nonvaccine, updated in rows(path):
        version = max(version, updated.replace("/", "-"))
        concepts.append({
            "code": code,
            "display": short,
            "designation": [{"language": "en", "value": full}],
            "property": [
                {"code": "status", "valueString": status},
                {"code": "nonvaccine",
                 "valueBoolean": nonvaccine.lower() == "true"}],
        })
    if not concepts:
        sys.exit(f"no rows in {path}")
    cs = {
        "resourceType": "CodeSystem",
        "url": CVX,
        "version": version,
        "name": "CVX",
        "title": "CVX Vaccine Administered Code Set",
        "status": "active",
        "experimental": False,
        "publisher": "US Centers for Disease Control and Prevention",
        "copyright": COPYRIGHT,
        "caseSensitive": True,
        "content": "complete",
        "count": len(concepts),
        "property": [
            {"code": "status",
             "description": "The CDC vaccine status of the code: "
                            "Active, Inactive, Non-US or Never Active.",
             "type": "string"},
            {"code": "nonvaccine",
             "description": "True where the code names a non-vaccine "
                            "product, such as an immune globulin or an "
                            "antitoxin.",
             "type": "boolean"}],
        "concept": concepts,
    }
    if resource_id:
        cs["id"] = resource_id
    json.dump(cs, sys.stdout)
    print(f"\n{len(concepts)} CVX concepts, version {version}",
          file=sys.stderr)


if __name__ == "__main__":
    main()
