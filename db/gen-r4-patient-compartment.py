#!/usr/bin/env python3
import json
import os
import sys

here = os.path.dirname(os.path.abspath(__file__))
r = json.load(open(sys.argv[1]))
assert r["resourceType"] == "CompartmentDefinition" and r["code"] == "Patient"
lines = []
for res in r["resource"]:
    params = res.get("param")
    if params:
        lines.append(f"{res['code']}|{';'.join(params)}")
lines.sort()
out = os.path.join(here, "r4-patient-compartment.txt")
with open(out, "w") as f:
    f.write("\n".join(lines) + "\n")
print(f"{len(lines)} compartment types written")
