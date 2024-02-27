#!/usr/bin/env python3
import csv
import json
import sys
import urllib.request
import urllib.parse

LOINC = "http://loinc.org"


def concepts_from_csv(path):
    with open(path, newline="", encoding="utf-8") as f:
        reader = csv.DictReader(f)
        for row in reader:
            code = row.get("LOINC_NUM")
            display = row.get("LONG_COMMON_NAME") or row.get("COMPONENT")
            if code:
                yield code, display or ""


def concepts_from_server(base_url):
    # sweep the resource types that carry LOINC codings, via search
    # with _elements
    seen = {}
    for rtype, element in [("Observation", "code"),
                           ("Condition", "code"),
                           ("Procedure", "code"),
                           ("DiagnosticReport", "code"),
                           ("Immunization", "vaccineCode"),
                           ("CarePlan", "category")]:
        url = (f"{base_url}/{rtype}?_count=1000"
               f"&_elements={urllib.parse.quote(element)}")
        try:
            with urllib.request.urlopen(url) as r:
                bundle = json.load(r)
        except Exception:
            continue
        for entry in bundle.get("entry", []):
            resource = entry.get("resource", {})
            stack = [resource]
            while stack:
                node = stack.pop()
                if isinstance(node, dict):
                    if node.get("system") == LOINC and node.get("code"):
                        seen.setdefault(node["code"],
                                        node.get("display", ""))
                    stack.extend(node.values())
                elif isinstance(node, list):
                    stack.extend(node)
    return sorted(seen.items())


def main():
    mode, arg = sys.argv[1], sys.argv[2]
    version = sys.argv[4] if (len(sys.argv) > 4
                              and sys.argv[3] == "--version") else None
    if mode == "--from-csv":
        concepts = list(concepts_from_csv(arg))
        content = "complete"
    elif mode == "--from-server":
        concepts = list(concepts_from_server(arg))
        content = "fragment"
    else:
        sys.exit(f"unknown mode {mode}")
    if not concepts:
        sys.exit("no LOINC concepts found")
    cs = {
        "resourceType": "CodeSystem",
        "url": LOINC,
        "name": "LOINC",
        "title": "LOINC",
        "status": "active",
        "content": content,
        "concept": [{"code": c, "display": d} for c, d in concepts],
    }
    if version:
        cs["version"] = version
    json.dump(cs, sys.stdout)
    print(f"\n{len(concepts)} LOINC concepts ({content})",
          file=sys.stderr)


if __name__ == "__main__":
    main()
