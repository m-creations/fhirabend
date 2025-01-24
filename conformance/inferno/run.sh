#!/bin/bash
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
cd "$HERE"

# Where FHIRAbend is, as Inferno must reach it and as it advertises
# itself: FHIRABEND_PUBLIC_ORIGIN has to agree with this.
FHIR_BASE="${FHIR_BASE:-http://localhost:8080/fhir}"
CLIENT_ID="${CLIENT_ID:-inferno}"
SCOPES="${SCOPES:-launch/patient openid fhirUser offline_access patient/Patient.rs patient/Observation.rs}"
SCRIPT="${SCRIPT:-scripts/fhirabend_standalone_with_commands.yaml}"

# Inferno's own address, which is also its redirect URI.
export INFERNO_BASE_URL="${INFERNO_BASE_URL:-http://localhost:4567}"

# Two services Inferno expects. ASYNC_JOBS=false runs test runs in
# process, without redis and a sidekiq worker.
export ASYNC_JOBS="${ASYNC_JOBS:-false}"
export FHIR_RESOURCE_VALIDATOR_URL="${FHIR_RESOURCE_VALIDATOR_URL:-http://localhost:3500}"
# Two TLS tests cannot pass against a plain-HTTP server; this marks
# them omitted rather than failed.
export INFERNO_DISABLE_TLS_TEST="${INFERNO_DISABLE_TLS_TEST:-true}"

say() { printf '\n=== %s\n' "$*"; }

# 1. The preset, with this run's target substituted in.
say "preset for $FHIR_BASE"
sed -e "s|@@FHIR_BASE@@|${FHIR_BASE}|g" \
    -e "s|@@CLIENT_ID@@|${CLIENT_ID}|g" \
    -e "s|@@SCOPES@@|${SCOPES}|g" \
    config/presets/fhirabend.json.template > config/presets/fhirabend.json

# The same substitution in the comparison configuration, written
# beside the original: the baseline is resolved relative to it.
RUN_SCRIPT="$(dirname "$SCRIPT")/.resolved.yaml"
sed -e "s|@@FHIR_BASE@@|${FHIR_BASE}|g" "$SCRIPT" > "$RUN_SCRIPT"

# 2. Inferno itself.
say "starting Inferno"
bundle exec inferno migrate
# puma directly: with ASYNC_JOBS=false there is no second process
# for `inferno start` to manage.
bundle exec puma -C config/puma.rb > /tmp/inferno.log 2>&1 &
echo $! > /tmp/inferno.pid
trap 'kill "$(cat /tmp/inferno.pid)" 2>/dev/null || true' EXIT

for _ in $(seq 1 40); do
  curl -sf -o /dev/null "$INFERNO_BASE_URL" && break
  sleep 3
done
curl -sf -o /dev/null "$INFERNO_BASE_URL" || {
  echo "Inferno did not come up; last 60 lines:" >&2
  tail -60 /tmp/inferno.log >&2
  exit 1
}

# 3. The run.
#
# --allow-commands lets the script shell out to log in. A first run
# has no baseline: the comparison generates one and exits 3.
say "running $SCRIPT"
set +e
bundle exec inferno execute_script --allow-commands "$RUN_SCRIPT"
STATUS=$?
set -e

mkdir -p results
cp /tmp/inferno.log results/ 2>/dev/null || true
say "exit $STATUS"
exit $STATUS
