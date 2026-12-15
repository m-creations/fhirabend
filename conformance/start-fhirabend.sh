#!/bin/bash
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

PORT="${FHIRABEND_PORT:-8080}"
ORIGIN="${FHIRABEND_PUBLIC_ORIGIN:-http://localhost:$PORT}"
LOG="${FHIRABEND_LOG:-/tmp/fhirabend.log}"
TENANT="${TENANT:-r4}"

# The database is a service container of the same pod and may not
# be listening yet; the server's first act is MIGRATE.
DB_HOST="${PGHOST:-localhost}"
DB_PORT="${PGPORT:-5432}"
for i in $(seq 1 120); do
  (echo > "/dev/tcp/$DB_HOST/$DB_PORT") 2>/dev/null && break
  [ "$i" -eq 120 ] && {
    echo "database at $DB_HOST:$DB_PORT never accepted a connection" >&2
    exit 1
  }
  sleep 1
done
echo "database at $DB_HOST:$DB_PORT is accepting connections"

echo "starting FHIRAbend on :$PORT advertising $ORIGIN"
FHIRABEND_PUBLIC_ORIGIN="$ORIGIN" fhirabend > "$LOG" 2>&1 &
echo $! > /tmp/fhirabend.pid

# 8 minutes: a first start migrates the database and provisions the
# tenant's schema, possibly beside other starting services.
for i in $(seq 1 240); do
  if curl -sf -o /dev/null "http://localhost:$PORT/$TENANT/fhir/metadata" \
     || curl -sf -o /dev/null "http://localhost:$PORT/fhir/metadata"; then
    echo "FHIRAbend is up after $((i * 2))s"
    exit 0
  fi
  # A silent wait cannot be told from a wedged one until it expires.
  if [ $((i % 15)) -eq 0 ]; then
    echo "  still waiting ($((i * 2))s): $(tail -1 "$LOG" 2>/dev/null | cut -c1-100)"
  fi
  sleep 2
done

echo "FHIRAbend did not come up; last 60 lines:" >&2
tail -60 "$LOG" >&2
exit 1
