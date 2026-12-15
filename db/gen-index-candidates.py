#!/usr/bin/env python3
# SPDX-FileCopyrightText: © 2023 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
import sys
import os
from collections import defaultdict

HERE = os.path.dirname(os.path.abspath(__file__))
REG = os.path.join(HERE, "r4-search-params.txt")

# index-kind -> DDL template on (table, element)
DDL = {
    "token": 'CREATE INDEX {tbl}_{el}_gin ON r4."{tbl}" '
             'USING gin ((j->\'{el}\') jsonb_path_ops);',
    "date": 'CREATE INDEX {tbl}_{el}_c ON r4."{tbl}" '
            '((({{j->>\'{el}\'}}) COLLATE "C"));'.replace("{{", "").replace("}}", ""),
    "reference": 'CREATE INDEX {tbl}_{el}_ref ON r4."{tbl}" '
                 '((j->\'{el}\'->>\'reference\'));',
    "string": 'CREATE INDEX {tbl}_{el}_trgm ON r4."{tbl}" '
              'USING gin ((j->>\'{el}\') gin_trgm_ops);  -- needs pg_trgm',
    "number": 'CREATE INDEX {tbl}_{el}_num ON r4."{tbl}" '
              '((( j->>\'{el}\')::numeric));',
}


def load_registry():
    by_type = defaultdict(list)
    for line in open(REG):
        base, code, ptype, paths, targets = line.rstrip("\n").split("|")
        by_type[base].append((code, ptype, paths.split(";"),
                              targets.split(",") if targets else []))
    return by_type


def load_hot(path):
    hot = set()
    for line in open(path):
        line = line.strip()
        if line and "|" in line:
            t, p = line.split("|", 1)
            hot.add((t.strip(), p.strip()))
    return hot


def main():
    hot = load_hot(sys.argv[1]) if len(sys.argv) > 1 else None
    by_type = load_registry()

    print("#+TITLE: FHIRAbend — per-resource index candidates")
    print("#+STARTUP: overview\n")
    print("Generated from db/r4-search-params.txt by "
          "db/gen-index-candidates.py.")
    if hot:
        print(f"Hot set: {len(hot)} (type,param) pairs from {sys.argv[1]}.")
    print("\n* Legend")
    print("- indexable single-segment path -> operator form the search "
          "compiler already emits (token @?, date collated, reference "
          "->>, string trgm, number).")
    print("- multi-segment (has '.') -> needs a generated column or "
          "jsonpath expression index; compiler extension, not in the first version.")
    print("- [HOT] marks a param in the supplied query-load set.\n")

    hot_ddl = []
    for rtype in sorted(by_type):
        params = by_type[rtype]
        indexable = []   # (code, ptype, element, is_hot)
        multiseg = []    # (code, ptype, paths, is_hot)
        for code, ptype, paths, _t in params:
            is_hot = hot is not None and (rtype, code) in hot
            singles = [p for p in paths if "." not in p]
            if singles:
                for el in singles:
                    indexable.append((code, ptype, el, is_hot))
            else:
                multiseg.append((code, ptype, ";".join(paths), is_hot))
        if not indexable and not multiseg:
            continue
        # print only types with a hot param, or all if no hot set given
        if hot is not None and not any(h for *_, h in indexable) \
                and not any(h for *_, h in multiseg):
            continue
        print(f"** {rtype}")
        if indexable:
            print("*** indexable (single-segment)")
            for code, ptype, el, is_hot in sorted(indexable):
                tag = " [HOT]" if is_hot else ""
                print(f"- {code:20} {ptype:9} j.{el}{tag}")
                if is_hot:
                    hot_ddl.append(DDL[ptype].format(tbl=rtype.lower(),
                                                     el=el))
        if multiseg:
            print("*** multi-segment (needs generated column / jsonpath expr index)")
            for code, ptype, paths, is_hot in sorted(multiseg):
                tag = " [HOT]" if is_hot else ""
                print(f"- {code:20} {ptype:9} {paths}{tag}")
        print()

    if hot and hot_ddl:
        print("* Ready-to-run DDL for the hot single-segment candidates")
        print("#+begin_src sql")
        seen = set()
        for line in hot_ddl:
            if line not in seen:
                seen.add(line)
                print(line)
        print("#+end_src")


if __name__ == "__main__":
    main()
