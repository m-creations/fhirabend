#!/bin/bash
# SPDX-FileCopyrightText: © 2026 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

HARNESS="$(cd "$(dirname "$0")" && pwd)"
# the suite's tree (pom.xml, src/, refv-plugins/): /opt/isik in
# the image, or a checkout of the suite
SUITE_DIR="${SUITE_DIR:-/opt/isik}"
MAVEN_REPO="${MAVEN_REPO:-$HOME/.m2/repository}"
FHIR_BASE="${FHIR_BASE:-http://localhost:8080/fhir}"
TESTS_TO_RUN="${TESTS_TO_RUN:-@Stufe5 and @Basis and (not @Optional)}"
RESULTS_DIR="${RESULTS_DIR:-$HARNESS/results}"
EXPECTED="${EXPECTED:-$HARNESS/expected-basis.txt}"

say() { printf '\n=== %s\n' "$*"; }

say "seeding $FHIR_BASE"
python3 "$HARNESS/seed.py" \
  --bundle "$HARNESS/fixtures/basis-bundle.json" \
  --template "$HARNESS/testdata/basis.yaml" \
  --url "$FHIR_BASE" \
  --out "$SUITE_DIR/testdata/Stufe5/basis.yaml"

# the delimiter is # because the base is a URL
sed "s#@@FHIR_BASE@@#${FHIR_BASE}#g" \
    "$HARNESS/tiger-isik-stufe5.yaml.template" > "$SUITE_DIR/tiger-isik-stufe5.yaml"

say "running: $TESTS_TO_RUN"
cd "$SUITE_DIR"
set +e
mvn clean verify -ntp -Pstufe5 \
    -Dmaven.repo.local="$MAVEN_REPO" \
    -DTESTS_TO_RUN="$TESTS_TO_RUN" \
    > "$SUITE_DIR/mvn.log" 2>&1
MVN=$?
set -e
say "maven exit $MVN"
tail -40 "$SUITE_DIR/mvn.log"

mkdir -p "$RESULTS_DIR"
cp "$SUITE_DIR/mvn.log" "$RESULTS_DIR/" 2>/dev/null || true
cp "$SUITE_DIR"/target/*report.zip "$RESULTS_DIR/" 2>/dev/null || true
cp "$SUITE_DIR/testdata/Stufe5/basis.yaml" "$RESULTS_DIR/" 2>/dev/null || true

say "comparing against $(basename "$EXPECTED")"
set +e
python3 "$HARNESS/compare.py" \
  --json "$SUITE_DIR/target/cucumber-parallel" \
  --expected "$EXPECTED" \
  --actual "$RESULTS_DIR/actual-basis.txt"
STATUS=$?
set -e
cp "$EXPECTED" "$RESULTS_DIR/" 2>/dev/null || true
say "exit $STATUS"
exit $STATUS
