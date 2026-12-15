#!/bin/bash
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Loads the CDC CVX vaccine code set into a running FHIRAbend. The
# write compiles the system. The table is US public domain:
#
#   curl -O https://www2a.cdc.gov/vaccines/iis/iisstandards/downloads/cvx.txt
#   scripts/load-cvx.sh cvx.txt [BASE_URL]
#
# Re-run per release: the script replaces the stored CVX CodeSystem.
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
SRC="${1:?usage: load-cvx.sh <cvx.txt> [BASE_URL]}"
BASE_URL="${2:-http://127.0.0.1:8888/fhir}"
CVX_URL="http://hl7.org/fhir/sid/cvx"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

# id of the CVX code system already stored, empty when none
ID=$(curl -s --get --data-urlencode "url=$CVX_URL" \
          "$BASE_URL/CodeSystem?_elements=id" \
     | python3 -c 'import json,sys
bundle = json.load(sys.stdin)
for entry in bundle.get("entry", []):
    print(entry["resource"]["id"])
    break')

# $ID unquoted on purpose: empty means "pass no id argument"
python3 "$HERE/gen-cvx-codesystem.py" "$SRC" $ID > "$WORK/cvx.json"

# what the closing line reports, taken from the resource itself
read -r COUNT VERSION < <(python3 -c '
import json, sys
cs = json.load(open(sys.argv[1]))
print(cs["count"], cs["version"])' "$WORK/cvx.json")

if [ -n "$ID" ]; then
    METHOD=PUT; TARGET="$BASE_URL/CodeSystem/$ID"; EXPECT=200
else
    METHOD=POST; TARGET="$BASE_URL/CodeSystem"; EXPECT=201
fi
echo "$METHOD $TARGET ($(stat -c%s "$WORK/cvx.json") bytes) ..."
STATUS=$(curl -s -o "$WORK/response.json" -w "%{http_code}" \
              -X "$METHOD" --data-binary @"$WORK/cvx.json" "$TARGET")
if [ "$STATUS" != "$EXPECT" ]; then
    echo "ERROR: CodeSystem $METHOD answered $STATUS:" >&2
    head -c 500 "$WORK/response.json" >&2; echo >&2
    exit 1
fi

echo "stored and compiled CVX $VERSION, $COUNT concepts"
