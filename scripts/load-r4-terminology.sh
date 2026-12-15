#!/usr/bin/env bash
# SPDX-FileCopyrightText: © 2023 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Loads the HL7 R4 core terminology (valuesets.json: every ValueSet
# and CodeSystem of the R4 specification) into a running FHIRAbend
# and recompiles the terminology index. Re-running against a loaded
# database creates duplicate resources; use a fresh database.
#
# Usage: load-r4-terminology.sh [BASE_URL] [DEFINITIONS_ZIP]
#   BASE_URL        default http://127.0.0.1:8888/fhir
#   DEFINITIONS_ZIP path to definitions.json.zip; downloaded from
#                   hl7.org when absent
set -euo pipefail

BASE_URL="${1:-http://127.0.0.1:8888/fhir}"
ZIP="${2:-}"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

if [ -z "$ZIP" ]; then
    ZIP="$WORK/definitions.json.zip"
    echo "downloading R4 definitions..."
    curl -sSL -o "$ZIP" https://hl7.org/fhir/R4/definitions.json.zip
fi

# three bundles: the core ValueSets and CodeSystems, plus the v3
# and v2 code systems many core ValueSets compose from
FILES="valuesets.json v3-codesystems.json v2-tables.json"
unzip -o -q -d "$WORK" "$ZIP" $FILES
for f in $FILES; do
    SIZE=$(stat -c%s "$WORK/$f")
    echo "posting $f ($SIZE bytes) to $BASE_URL ..."
    STATUS=$(curl -s -o "$WORK/response.json" -w "%{http_code}" \
                  --data-binary @"$WORK/$f" "$BASE_URL")
    if [ "$STATUS" != "200" ]; then
        echo "ERROR: bundle POST answered $STATUS:" >&2
        head -c 500 "$WORK/response.json" >&2; echo >&2
        exit 1
    fi
    ENTRIES=$(grep -o '"201 Created"' "$WORK/response.json" | wc -l)
    echo "stored $ENTRIES resources"
done

echo "recompiling terminology index..."
curl -s -X POST "$BASE_URL/\$load-terminology"
echo
