#!/usr/bin/env bash
# SPDX-FileCopyrightText: © 2023 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Loads the terminology resources (ValueSets and CodeSystems) of a
# FHIR IG package into a running FHIRAbend and recompiles the index.
#
# Usage: load-ig-package.sh <package-id/version|package.tgz> [BASE_URL]
#   e.g. load-ig-package.sh hl7.fhir.us.core/3.1.1
# Packages resolve against the public FHIR registry
# (https://packages.fhir.org).
set -euo pipefail

REF="${1:?usage: load-ig-package.sh <package-id/version|package.tgz> [BASE_URL]}"
BASE_URL="${2:-http://127.0.0.1:8888/fhir}"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

case "$REF" in
    *.tgz) TGZ="$REF" ;;
    *)
        TGZ="$WORK/package.tgz"
        echo "downloading https://packages.fhir.org/$REF ..."
        curl -sSL -o "$TGZ" "https://packages.fhir.org/$REF"
        ;;
esac

tar -xzf "$TGZ" -C "$WORK"
python3 - "$WORK/package" > "$WORK/bundle.json" <<'EOF'
import json, os, sys
d = sys.argv[1]
entries = []
for name in sorted(os.listdir(d)):
    if not name.endswith(".json"):
        continue
    try:
        r = json.load(open(os.path.join(d, name)))
    except Exception:
        continue
    if r.get("resourceType") in ("ValueSet", "CodeSystem"):
        entries.append({"resource": r,
                        "request": {"method": "POST",
                                    "url": r["resourceType"]}})
json.dump({"resourceType": "Bundle", "type": "transaction",
           "entry": entries}, sys.stdout)
print(f"{len(entries)} terminology resources", file=sys.stderr)
EOF

echo "posting bundle to $BASE_URL ..."
STATUS=$(curl -s -o "$WORK/response.json" -w "%{http_code}" \
              --data-binary @"$WORK/bundle.json" "$BASE_URL")
if [ "$STATUS" != "200" ]; then
    echo "ERROR: bundle POST answered $STATUS:" >&2
    head -c 500 "$WORK/response.json" >&2; echo >&2
    exit 1
fi
echo "stored $(grep -o '"201 Created"' "$WORK/response.json" | wc -l) resources"

echo "recompiling terminology index..."
curl -s -X POST "$BASE_URL/\$load-terminology"
echo
