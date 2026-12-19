#!/bin/bash
# SPDX-FileCopyrightText: © 2026 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Runs one conformance kit inside its image, from the root of the
# checkout: openid, inferno, or isik (the ISiK module Basis). The
# services of the kit run in their own containers on the host network,
# so every address is localhost.
set -euo pipefail
kit=$1

random() { head -c 24 /dev/urandom | base64 | tr -d /+=; }

export TENANT=r4
export FHIR_PACKAGE_LINK_DIR=/app/config/tenants/$TENANT
export FHIRABEND_PORT=8080 FHIRABEND_ADDRESS=127.0.0.1
export FHIRABEND_PUBLIC_ORIGIN=http://localhost:8080
# the default tenant is served at /fhir, any other at /<name>/fhir
export ISSUER=http://localhost:8080/fhir
export PGHOST=localhost PGPORT=5432 PGDATABASE=fhirabend PGUSER=fhirabend PGPASSWORD=fhirabend
# fixture credentials, generated fresh for every run
CLIENT_SECRET=$(random) CLIENT2_SECRET=$(random) OIDF_PASSWORD=$(random)
export CLIENT_SECRET CLIENT2_SECRET OIDF_PASSWORD
results=$PWD/conformance/$kit/results
mkdir -p "$results"
trap 'tail -500 /tmp/fhirabend.log > "$results/fhirabend.log" 2>/dev/null || true' EXIT

case $kit in
  openid)
    packages=(hl7.fhir.r4.core@4.0.1)
    # 8081: the suite's own server holds 8080
    export FHIRABEND_PORT=8081 FHIRABEND_PUBLIC_ORIGIN=http://localhost:8081
    export ISSUER=http://localhost:8081/fhir
    export MODE=external SUITE_BASE=https://localhost:8443
    export CALLBACK=https://localhost:8443/test/a/fhirabend/callback
    export CLIENT_ID=oidf-conformance CLIENT2_ID=oidf-conformance-2 OIDF_USERNAME=oidf-user ;;
  inferno)
    # the suite and the examples use US Core
    packages=(hl7.fhir.r4.core@4.0.1 hl7.fhir.us.core@6.1.0)
    export INFERNO_BASE_URL=http://localhost:4567 FHIR_BASE=http://localhost:8080/fhir
    # jobs run in process: no worker and no redis
    export ASYNC_JOBS=false FHIR_RESOURCE_VALIDATOR_URL=http://localhost:3500
    # the two TLS tests cannot pass against a plain-HTTP server
    export INFERNO_DISABLE_TLS_TEST=true INFERNO_USERNAME=inferno-user
    export SESSION_CACHE_DURATION=-1 RESULTS_DIR=$results ;;
  isik)
    # the ISiK package and its dependencies, one version of each;
    # hl7.fhir.r4.examples is left out, as a tenant loads every resource
    packages=(hl7.fhir.r4.core@4.0.1 de.gematik.isik@5.1.3
      de.basisprofil.r4@1.5.4 de.gematik.terminology@1.0.7
      de.gematik.ti@1.1.1 de.ihe-d.terminology@3.0.1
      de.fhir.medication@1.0.4 dvmd.kdl.r4@2025.0.1
      hl7.fhir.uv.sdc@4.0.0-ballot
      hl7.fhir.uv.subscriptions-backport.r4@1.1.0
      hl7.fhir.uv.extensions.r4@5.2.0 hl7.terminology.r4@7.1.0)
    export FHIR_BASE=http://localhost:8080/fhir SUITE_DIR=/opt/isik
    export MAVEN_REPO=/opt/isik/.m2 RESULTS_DIR=$results
    export TESTS_TO_RUN="@Stufe5 and @Basis and (not @Optional)" ;;
  *) echo "unknown kit: $kit" >&2; exit 2 ;;
esac

mkdir -p "$FHIR_PACKAGE_LINK_DIR"
scripts/fetch-fhir-packages.sh "${packages[@]}"
conformance/start-fhirabend.sh

case $kit in
  openid)
    # write the clients and the account, then let the tenant re-read them
    python3 conformance/openid/ci-seed.py \
      --tenant "$TENANT" --tenant-dir "$FHIR_PACKAGE_LINK_DIR" > /tmp/account.sql
    psql -f /tmp/account.sql
    kill "$(cat /tmp/fhirabend.pid)" && conformance/start-fhirabend.sh
    conformance/openid/run.sh ;;
  inferno)
    INFERNO_PASSWORD=$(random) SYSTEM_TOKEN=$(random)
    export INFERNO_PASSWORD SYSTEM_TOKEN
    # load the US Core package's examples as one transaction; the
    # loader's last line is the server id of Patient/example
    python3 conformance/inferno/seed-us-core.py \
      --examples "$FHIR_PACKAGE_LINK_DIR/hl7.fhir.us.core#6.1.0/example" \
      --url "http://localhost:$FHIRABEND_PORT/$TENANT/fhir" \
      --map-out "$results/us-core-ids.json" | tee "$results/seed-us-core.log"
    patient_id=$(tail -1 "$results/seed-us-core.log")
    python3 conformance/inferno/ci-seed.py \
      --tenant "$TENANT" --tenant-dir "$FHIR_PACKAGE_LINK_DIR" \
      --patient-id "$patient_id" > /tmp/account.sql
    psql -f /tmp/account.sql
    # restart with enforcement on: from here every request needs a token
    kill "$(cat /tmp/fhirabend.pid)" && FHIRABEND_RBAC=1 conformance/start-fhirabend.sh
    PATIENT_IDS=$patient_id /opt/inferno/run.sh ;;
  isik)
    /opt/isik/harness/run.sh ;;
esac
