#!/usr/bin/env python3
import json
import re
import sys
import os

SUPPORTED = {"string", "token", "date", "number", "reference"}
WHERE_RESOLVE = re.compile(r"\.where\(resolve\(\)\s+is\s+\w+\)")
AS_CAST = re.compile(r"^\((.+)\s+as\s+(\w+)\)$")
PLAIN = re.compile(r"^[A-Za-z0-9.]+$")


def usable_path(part, base):
    part = part.strip()
    part = WHERE_RESOLVE.sub("", part)
    m = AS_CAST.match(part)
    if m:
        inner, cast = m.group(1).strip(), m.group(2)
        part = inner + cast[0].upper() + cast[1:]
    if not PLAIN.match(part):
        return None
    if not part.startswith(base + "."):
        return None
    return part[len(base) + 1:]


def main():
    src = sys.argv[1]
    out_path = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                            "r4-search-params.txt")
    d = json.load(open(src))
    lines, dropped = [], 0
    for e in d["entry"]:
        r = e["resource"]
        if r["type"] not in SUPPORTED or "expression" not in r:
            continue
        for base in r.get("base", []):
            paths = []
            for part in r["expression"].split("|"):
                p = usable_path(part, base)
                if p and p not in paths:
                    paths.append(p)
                    # choice-typed date elements live under <path>DateTime in JSON;
                    # Period forms are not covered
                    if r["type"] == "date" and not p.endswith("DateTime"):
                        paths.append(p + "DateTime")
            if not paths:
                dropped += 1
                continue
            targets = ",".join(r.get("target", []))
            lines.append("|".join([base, r["code"], r["type"],
                                   ";".join(paths), targets]))
    lines.sort()
    with open(out_path, "w") as f:
        f.write("\n".join(lines) + "\n")
    print(f"{len(lines)} entries written, {dropped} (base,param) dropped")


if __name__ == "__main__":
    main()
