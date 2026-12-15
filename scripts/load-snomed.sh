#!/usr/bin/env bash
# SPDX-FileCopyrightText: © 2024 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
SRC="${1:?usage: load-snomed.sh <rf2-dir|release.zip> [BASE_URL]}"
BASE_URL="${2:-http://127.0.0.1:8888/fhir}"

case "$SRC" in
    *.zip)
        "$HERE/extract-snomed.sh" "$SRC"
        date=$(basename "$SRC" | grep -oE '[0-9]{8}' | head -1)
        edition=$(basename "$SRC" \
                    | sed -nE 's/^SnomedCT_([A-Za-z]+)RF2_.*/\1/p' \
                    | tr '[:upper:]' '[:lower:]')
        SRC="$HERE/../data/snomed/${edition:-unknown}-${date:-unknown}"
        ;;
esac

export PGHOST="${PGHOST:-$(cd "$HERE/../dev" && pwd)/run}"
OUT=$(sbcl --dynamic-space-size 8192 --non-interactive \
  --eval '(ql:quickload "fhirabend" :silent t)' \
  --eval "(multiple-value-bind (count version)
              (fhirabend:load-snomed \"$SRC/\")
            (format t \"~&RESULT ~d ~a~%\" count version))")
echo "$OUT" | tail -3
VERSION=$(echo "$OUT" | grep -E '^RESULT ' | awk '{print $3}')
[ -n "$VERSION" ] || { echo "ERROR: loader reported no version" >&2; exit 1; }

STUB=$(printf '{"resourceType":"CodeSystem","url":"http://snomed.info/sct","version":"%s","name":"SNOMED_CT","title":"SNOMED CT","status":"active","content":"not-present","caseSensitive":true,"hierarchyMeaning":"is-a"}' "$VERSION")
STATUS=$(curl -s -o /dev/null -w "%{http_code}" \
              --data-binary "$STUB" "$BASE_URL/CodeSystem")
case "$STATUS" in
    201) echo "stub CodeSystem stored" ;;
    409) echo "stub CodeSystem already present" ;;
    *)   echo "ERROR: stub POST answered $STATUS" >&2; exit 1 ;;
esac

echo "recompiling terminology index..."
curl -s -X POST "$BASE_URL/\$compile-terminology"
echo
