#!/usr/bin/env python3
import os

here = os.path.dirname(os.path.abspath(__file__))
types = [t.strip() for t in open(os.path.join(here, "r4-resource-types.txt"))
         if t.strip()]

mig = "20230829000001-r4-resource-tables"
up = ["CREATE SCHEMA r4"]
for t in types:
    tbl = f'r4."{t.lower()}"'
    up.append(f"CREATE TABLE {tbl} (\n"
              f"    id uuid PRIMARY KEY,\n"
              f"    version int NOT NULL DEFAULT 1,\n"
              f"    received timestamptz NOT NULL DEFAULT now(),\n"
              f"    j jsonb NOT NULL\n)")
    up.append(f"ALTER TABLE {tbl} ALTER COLUMN j SET COMPRESSION lz4")

with open(os.path.join(here, "migrations", mig + ".up.sql"), "w") as f:
    f.write(";\n--;;\n".join(up) + ";\n")
with open(os.path.join(here, "migrations", mig + ".down.sql"), "w") as f:
    f.write("DROP SCHEMA r4 CASCADE;\n")
print(f"{len(types)} types, {len(up)} up statements")
