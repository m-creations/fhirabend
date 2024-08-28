#!/usr/bin/env bash
# Loads LOINC into a running FHIRAbend as a CodeSystem and
# recompiles the terminology index. Two modes:
#
#   load-loinc.sh /path/to/Loinc.csv [BASE_URL]
#       A LOINC release table (Loinc.csv or LoincTableCore.csv from
#       the zip at https://loinc.org; a licensed account is
#       required). content: complete. Re-run per release.
#
#   load-loinc.sh --from-corpus [BASE_URL]
#       Extracts the LOINC code/display pairs referenced by the
#       stored resources and loads them as a content: fragment
#       CodeSystem, enough for $lookup/$validate-code.
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
SRC="${1:?usage: load-loinc.sh <Loinc.csv|--from-corpus> [BASE_URL]}"
BASE_URL="${2:-http://127.0.0.1:8888/fhir}"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

if [ "$SRC" = "--from-corpus" ]; then
    python3 "$HERE/gen-loinc-codesystem.py" --from-server "$BASE_URL" \
            > "$WORK/loinc.json"
else
    # release version from the file name (Loinc_2.82.zip -> 2.82)
    VERSION=$(basename "$SRC" | grep -oE '[0-9]+\.[0-9]+' | head -1 || true)
    case "$SRC" in
        *.zip)
            # a LOINC release zip: use the main table
            unzip -o -q -d "$WORK" "$SRC" LoincTable/Loinc.csv
            SRC="$WORK/LoincTable/Loinc.csv"
            ;;
    esac
    python3 "$HERE/gen-loinc-codesystem.py" --from-csv "$SRC" \
            ${VERSION:+--version "$VERSION"} > "$WORK/loinc.json"
fi

SIZE=$(stat -c%s "$WORK/loinc.json")
echo "posting LOINC CodeSystem ($SIZE bytes) to $BASE_URL/CodeSystem ..."
STATUS=$(curl -s -o "$WORK/response.json" -w "%{http_code}" \
              --data-binary @"$WORK/loinc.json" "$BASE_URL/CodeSystem")
if [ "$STATUS" != "201" ]; then
    echo "ERROR: CodeSystem POST answered $STATUS:" >&2
    head -c 500 "$WORK/response.json" >&2; echo >&2
    exit 1
fi

echo "recompiling terminology index..."
curl -s -X POST "$BASE_URL/\$load-terminology"
echo
