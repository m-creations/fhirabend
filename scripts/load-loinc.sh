#!/bin/bash
# SPDX-FileCopyrightText: © 2023 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Loads LOINC into a running FHIRAbend and recompiles the terminology
# index. Two modes:
#
#   load-loinc.sh /path/to/Loinc_2.99.zip|Loinc.csv [BASE_URL]
#       A LOINC release table (the zip from https://loinc.org, or
#       the Loinc.csv / LoincTableCore.csv inside it; a registered
#       account is required). The rows go into the term tables via
#       fhirabend:load-loinc; a stub CodeSystem (content:
#       not-present) carries the version and the attribution
#       LOINC's licence requires. Re-run per release.
#
#   load-loinc.sh --from-corpus [BASE_URL]
#       Extracts the LOINC code/display pairs referenced by the
#       stored resources and loads them as a content: fragment
#       CodeSystem, enough for $lookup/$validate-code.
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
SRC="${1:?usage: load-loinc.sh <Loinc.csv|release.zip|--from-corpus> [BASE_URL]}"
BASE_URL="${2:-http://127.0.0.1:8888/fhir}"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

COPYRIGHT='This material contains content from LOINC (http://loinc.org). LOINC is copyright © 1995 Regenstrief Institute, Inc. and the Logical Observation Identifiers Names and Codes (LOINC) Committee and is available at no cost under the license at http://loinc.org/license. LOINC® is a registered United States trademark of Regenstrief Institute, Inc.'

if [ "$SRC" = "--from-corpus" ]; then
    python3 "$HERE/gen-loinc-codesystem.py" --from-server "$BASE_URL" \
            > "$WORK/loinc.json"
    SIZE=$(stat -c%s "$WORK/loinc.json")
    echo "posting corpus LOINC fragment ($SIZE bytes) ..."
    STATUS=$(curl -s -o "$WORK/response.json" -w "%{http_code}" \
                  --data-binary @"$WORK/loinc.json" "$BASE_URL/CodeSystem")
    if [ "$STATUS" != "201" ]; then
        echo "ERROR: CodeSystem POST answered $STATUS:" >&2
        head -c 500 "$WORK/response.json" >&2; echo >&2
        exit 1
    fi
    echo "extracting and recompiling terminology..."
    curl -s -X POST "$BASE_URL/\$load-terminology"
    echo
    exit 0
fi

# release version from the file name (Loinc_2.99.zip -> 2.99)
VERSION=$(basename "$SRC" | grep -oE '[0-9]+\.[0-9]+' | head -1 || true)
case "$SRC" in
    *.zip)
        unzip -o -q -d "$WORK" "$SRC" 'LoincTable/Loinc*.csv' \
              'AccessoryFiles/AnswerFile/AnswerList.csv' \
              'AccessoryFiles/AnswerFile/LoincAnswerListLink.csv' \
              'AccessoryFiles/PartFile/Part.csv' || true
        # `|| true`: ls exits 2 over the missing name, which under
        # pipefail would end the script before the check below
        SRC=$(ls "$WORK"/LoincTable/Loinc.csv \
                 "$WORK"/LoincTable/LoincTableCore.csv 2>/dev/null | head -1 \
                 || true)
        [ -n "$SRC" ] || { echo "ERROR: no LoincTable/Loinc*.csv in the zip" >&2; exit 1; }
        ANSWERS="$WORK/AccessoryFiles/AnswerFile/AnswerList.csv"
        LINKS="$WORK/AccessoryFiles/AnswerFile/LoincAnswerListLink.csv"
        PARTS="$WORK/AccessoryFiles/PartFile/Part.csv"
        ;;
esac

# answer codes, part codes and answer-list links; a LoincTableCore
# export has none. ANSWER_LIST, ANSWER_LIST_LINK, PART_FILE override.
ANSWERS="${ANSWER_LIST:-${ANSWERS:-}}"
[ -n "$ANSWERS" ] && [ -f "$ANSWERS" ] || ANSWERS=""
LINKS="${ANSWER_LIST_LINK:-${LINKS:-}}"
[ -n "$LINKS" ] && [ -f "$LINKS" ] || LINKS=""
PARTS="${PART_FILE:-${PARTS:-}}"
[ -n "$PARTS" ] && [ -f "$PARTS" ] || PARTS=""

export PGHOST="${PGHOST:-$(cd "$HERE/../dev" && pwd)/run}"
OUT=$(sbcl --dynamic-space-size 8192 --non-interactive \
  --eval '(ql:quickload "fhirabend" :silent t)' \
  --eval "(multiple-value-bind (count version)
              (fhirabend:load-loinc \"$SRC\"
                                    ${VERSION:+:version \"$VERSION\"}
                                    ${ANSWERS:+:answer-lists \"$ANSWERS\"}
                                    ${LINKS:+:answer-list-links \"$LINKS\"}
                                    ${PARTS:+:parts \"$PARTS\"})
            (format t \"~&RESULT ~d ~a~%\" count version))")
echo "$OUT" | tail -3
VERSION=$(echo "$OUT" | grep -E '^RESULT ' | awk '{print $3}')
[ -n "$VERSION" ] || { echo "ERROR: loader reported no version" >&2; exit 1; }

python3 - "$VERSION" "$COPYRIGHT" > "$WORK/stub.json" <<'PY'
import json, sys
version, copyright = sys.argv[1], sys.argv[2]
json.dump({"resourceType": "CodeSystem", "url": "http://loinc.org",
           "version": version, "name": "LOINC", "title": "LOINC",
           "status": "active", "content": "not-present",
           "caseSensitive": False, "copyright": copyright},
          sys.stdout)
PY
STATUS=$(curl -s -o /dev/null -w "%{http_code}" \
              --data-binary @"$WORK/stub.json" "$BASE_URL/CodeSystem")
case "$STATUS" in
    201) echo "stub CodeSystem stored" ;;
    409) echo "stub CodeSystem already present" ;;
    *)   echo "ERROR: stub POST answered $STATUS" >&2; exit 1 ;;
esac

echo "recompiling terminology index..."
curl -s -X POST "$BASE_URL/\$compile-terminology"
echo
