#!/bin/bash
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
cd "$HERE"

# Where FHIRAbend is, as Inferno must reach it and as it advertises
# itself: FHIRABEND_PUBLIC_ORIGIN has to agree with this.
FHIR_BASE="${FHIR_BASE:-http://localhost:8080/fhir}"
CLIENT_ID="${CLIENT_ID:-inferno}"
BULK_CLIENT_ID="${BULK_CLIENT_ID:-inferno-bulk}"
SYSTEM_TOKEN="${SYSTEM_TOKEN:-conformance-system}"
# The Patient the account is bound to, as seed-us-core.py printed it.
PATIENT_IDS="${PATIENT_IDS:-}"
SCRIPTS="${SCRIPTS:-scripts/fhirabend_standalone_with_commands.yaml scripts/fhirabend_us_core.yaml scripts/fhirabend_bulk.yaml}"

SCOPES="${SCOPES:-launch/patient openid fhirUser offline_access patient/Patient.rs patient/Observation.rs}"
US_CORE_SCOPES="${US_CORE_SCOPES:-launch/patient openid fhirUser offline_access patient/Patient.rs patient/AllergyIntolerance.rs patient/CarePlan.rs patient/CareTeam.rs patient/Condition.rs patient/Coverage.rs patient/Device.rs patient/DiagnosticReport.rs patient/DocumentReference.rs patient/Encounter.rs patient/Endpoint.rs patient/Goal.rs patient/Immunization.rs patient/Location.rs patient/Media.rs patient/Medication.rs patient/MedicationDispense.rs patient/MedicationRequest.rs patient/Observation.rs patient/Organization.rs patient/Practitioner.rs patient/PractitionerRole.rs patient/Procedure.rs patient/Provenance.rs patient/QuestionnaireResponse.rs patient/RelatedPerson.rs patient/ServiceRequest.rs patient/Specimen.rs}"
GRANULAR_SCOPES_1="${GRANULAR_SCOPES_1:-launch/patient openid fhirUser offline_access patient/Condition.rs?category=http://terminology.hl7.org/CodeSystem/condition-category|encounter-diagnosis patient/Condition.rs?category=http://hl7.org/fhir/us/core/CodeSystem/condition-category|health-concern patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|laboratory patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|social-history}"
GRANULAR_SCOPES_2="${GRANULAR_SCOPES_2:-launch/patient openid fhirUser offline_access patient/Condition.rs?category=http://terminology.hl7.org/CodeSystem/condition-category|problem-list-item patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|vital-signs patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|survey patient/Observation.rs?category=http://hl7.org/fhir/us/core/CodeSystem/us-core-category|sdoh}"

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

# 1. The presets, with this run's target substituted in.
subst() {
  sed -e "s#@@FHIR_BASE@@#${FHIR_BASE}#g" \
      -e "s#@@CLIENT_ID@@#${CLIENT_ID}#g" \
      -e "s#@@BULK_CLIENT_ID@@#${BULK_CLIENT_ID}#g" \
      -e "s#@@SYSTEM_TOKEN@@#${SYSTEM_TOKEN}#g" \
      -e "s#@@PATIENT_IDS@@#${PATIENT_IDS}#g" \
      -e "s#@@SCOPES@@#${SCOPES}#g" \
      -e "s#@@US_CORE_SCOPES@@#${US_CORE_SCOPES}#g" \
      -e "s#@@GRANULAR_SCOPES_1@@#${GRANULAR_SCOPES_1}#g" \
      -e "s#@@GRANULAR_SCOPES_2@@#${GRANULAR_SCOPES_2}#g" \
      "$1" > "$2"
}
say "presets for $FHIR_BASE"
for template in config/presets/*.json.template; do
  subst "$template" "${template%.template}"
done

# 2. Inferno itself.
say "starting Inferno"
bundle exec inferno migrate
# puma directly: with ASYNC_JOBS=false there is no second process
# for `inferno start` to manage.
bundle exec puma -C config/puma.rb > /tmp/inferno.log 2>&1 &
echo $! > /tmp/inferno.pid
trap 'kill "$(cat /tmp/inferno.pid)" 2>/dev/null || true' EXIT

# Up to ten minutes: the boot opens a validator session per suite.
for i in $(seq 1 100); do
  curl -sf -o /dev/null "$INFERNO_BASE_URL" && break
  [ $((i % 10)) -eq 0 ] && echo "  still booting ($((i * 6))s): $(tail -1 /tmp/inferno.log | cut -c1-100)"
  sleep 6
done
curl -sf -o /dev/null "$INFERNO_BASE_URL" || {
  echo "Inferno did not come up; last 60 lines:" >&2
  tail -60 /tmp/inferno.log >&2
  exit 1
}

# 3. The runs.
#
# --allow-commands lets the scripts shell out to log in. A first run
# has no baseline: the comparison generates one and exits 3.
STATUS=0
for SCRIPT in $SCRIPTS; do
  RUN_SCRIPT="$(dirname "$SCRIPT")/.resolved-$(basename "$SCRIPT")"
  subst "$SCRIPT" "$RUN_SCRIPT"
  say "running $SCRIPT"
  # The messages of these two suites are the HL7 validator's and
  # change with the terminology server; they are not compared.
  case "$SCRIPT" in
    *us_core*|*bulk*) MESSAGES=--no-compare-messages ;;
    *) MESSAGES= ;;
  esac
  set +e
  bundle exec inferno execute_script --allow-commands $MESSAGES "$RUN_SCRIPT"
  rc=$?
  set -e
  say "$SCRIPT: exit $rc"
  [ "$rc" -eq 0 ] || STATUS=$rc
done

RESULTS_DIR="${RESULTS_DIR:-results}"
mkdir -p "$RESULTS_DIR"
cp /tmp/inferno.log "$RESULTS_DIR/" 2>/dev/null || true
cp scripts/*_expected.json scripts/*_actual_results_*.json \
   scripts/*_compared_results_*.csv "$RESULTS_DIR/" 2>/dev/null || true
say "exit $STATUS"
exit $STATUS
