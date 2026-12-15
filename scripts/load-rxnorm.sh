#!/bin/bash
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# Loads RxNorm into a running FHIRAbend. The stub CodeSystem write
# recompiles the index, so there is no reload step.
#
#   scripts/load-rxnorm.sh RxNorm_full_prescribe_01032023.zip [BASE_URL]
#   scripts/load-rxnorm.sh /path/to/unpacked/rrf [BASE_URL]
#
# The Current Prescribable Content subset
# (RxNorm_full_prescribe_MMDDYYYY.zip, listed at
# https://www.nlm.nih.gov/research/umls/rxnorm/docs/rxnormfiles.html,
# e.g. https://download.nlm.nih.gov/rxnorm/RxNorm_full_prescribe_01032023.zip)
# needs no UMLS licence; the full monthly release
# (RxNorm_full_MMDDYYYY.zip) does. Both have the same RRF layout and
# this script takes either. Re-run per release.
set -euo pipefail

SRC="${1:?usage: load-rxnorm.sh <RxNorm_full*.zip|rrf-dir> [BASE_URL]}"
BASE_URL="${2:-http://127.0.0.1:8888/fhir}"
HERE="$(cd "$(dirname "$0")" && pwd)"
RXNORM_URL="http://www.nlm.nih.gov/research/umls/rxnorm"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

COPYRIGHT='RxNorm is produced by the US National Library of Medicine (https://www.nlm.nih.gov/research/umls/rxnorm). RxNorm content is subject to the UMLS Metathesaurus License Agreement (https://uts.nlm.nih.gov/uts/assets/LicenseAgreement.pdf); the RxNorm Current Prescribable Content subset is the licence-free form of the same files.'

# MMDDYYYY from the archive or directory name, in ISO order;
# `|| true` keeps `set -e` from ending the script on no date
STAMP=$(basename "$SRC" | grep -oE '[0-9]{8}' | tail -1 || true)
VERSION=""
[ -n "$STAMP" ] && VERSION=$(echo "$STAMP" | sed -E 's/(..)(..)(....)/\3-\1-\2/')

case "$SRC" in
    *.zip)
        unzip -o -q -j -d "$WORK" "$SRC" 'rrf/RXNCONSO.RRF'
        RRF="$WORK/RXNCONSO.RRF"
        ;;
    *)
        RRF="$SRC"
        [ -f "$RRF" ] || RRF="$SRC/RXNCONSO.RRF"
        ;;
esac
[ -f "$RRF" ] || { echo "ERROR: no RXNCONSO.RRF at $RRF" >&2; exit 1; }

export PGHOST="${PGHOST:-$(cd "$HERE/../dev" && pwd)/run}"
OUT=$(sbcl --dynamic-space-size 8192 --non-interactive \
  --eval '(ql:quickload "fhirabend" :silent t)' \
  --eval "(multiple-value-bind (count version)
              (fhirabend:load-rxnorm \"$RRF\"
                                     ${VERSION:+:version \"$VERSION\"})
            (format t \"~&RESULT ~d ~a~%\" count version))")
echo "$OUT" | tail -3
VERSION=$(echo "$OUT" | grep -E '^RESULT ' | awk '{print $3}')
COUNT=$(echo "$OUT" | grep -E '^RESULT ' | awk '{print $2}')
[ -n "$VERSION" ] || { echo "ERROR: loader reported no version" >&2; exit 1; }

python3 - "$VERSION" "$COPYRIGHT" > "$WORK/stub.json" <<'STUB'
import json, sys
version, copyright = sys.argv[1], sys.argv[2]
json.dump({"resourceType": "CodeSystem",
           "url": "http://www.nlm.nih.gov/research/umls/rxnorm",
           "version": version, "name": "RxNorm", "title": "RxNorm",
           "status": "active", "content": "not-present",
           "caseSensitive": True, "copyright": copyright},
          sys.stdout)
STUB

# a stub already stored here is replaced rather than duplicated, and
# the PUT is the write that recompiles the index
ID=$(curl -s --get --data-urlencode "url=$RXNORM_URL" \
          "$BASE_URL/CodeSystem?_elements=id" \
     | python3 -c 'import json,sys
bundle = json.load(sys.stdin)
for entry in bundle.get("entry", []):
    print(entry["resource"]["id"])
    break')
if [ -n "$ID" ]; then
    METHOD=PUT; TARGET="$BASE_URL/CodeSystem/$ID"; EXPECT=200
else
    METHOD=POST; TARGET="$BASE_URL/CodeSystem"; EXPECT=201
fi
echo "$METHOD $TARGET ..."
STATUS=$(curl -s -o "$WORK/response.json" -w "%{http_code}" \
              -X "$METHOD" --data-binary @"$WORK/stub.json" "$TARGET")
if [ "$STATUS" != "$EXPECT" ]; then
    echo "ERROR: stub CodeSystem $METHOD answered $STATUS:" >&2
    head -c 500 "$WORK/response.json" >&2; echo >&2
    exit 1
fi

echo "stored and compiled RxNorm $VERSION, $COUNT concepts"
