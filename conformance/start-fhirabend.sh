#!/bin/bash
set -euo pipefail

PORT="${FHIRABEND_PORT:-8080}"
ORIGIN="${FHIRABEND_PUBLIC_ORIGIN:-http://localhost:$PORT}"
LOG="${FHIRABEND_LOG:-/tmp/fhirabend.log}"
TENANT="${TENANT:-r4}"

echo "starting FHIRAbend on :$PORT advertising $ORIGIN"
FHIRABEND_PUBLIC_ORIGIN="$ORIGIN" fhirabend > "$LOG" 2>&1 &
echo $! > /tmp/fhirabend.pid

for _ in $(seq 1 90); do
  if curl -sf -o /dev/null "http://localhost:$PORT/$TENANT/fhir/metadata" \
     || curl -sf -o /dev/null "http://localhost:$PORT/fhir/metadata"; then
    echo "FHIRAbend is up"
    exit 0
  fi
  sleep 2
done

echo "FHIRAbend did not come up; last 60 lines:" >&2
tail -60 "$LOG" >&2
exit 1
