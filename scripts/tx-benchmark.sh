#!/usr/bin/env bash
# SPDX-FileCopyrightText: © 2024 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

BASE_URL="${1:-http://127.0.0.1:8888/fhir}"
VUS="${2:-10}"
DURATION="${3:-10s}"
REPO="${TX_BENCHMARK_DIR:-$HOME/.cache/tx-benchmark}"
SCENARIOS="LK/LK01 LK/LK02 LK/LK03 LK/LK05 VC/VC01 VC/VC02 VC/VC03 EX/EX01 SS/SS01"

[ -d "$REPO" ] || git clone --depth 1 \
    https://github.com/HealthSamurai/tx-benchmark "$REPO"

cd "$REPO/k6"
mkdir -p results/run/fhirabend/benchmark
for t in $SCENARIOS; do
    id=$(basename "$t")
    echo "running $id (${VUS} VUs, ${DURATION}) ..."
    k6 run --vus "$VUS" --duration "$DURATION" \
       -e BASE_URL="$BASE_URL" -e TEST_ID="$id" -e VUS="$VUS" \
       -e SERVER_NAME=fhirabend -e RUN_ID=run \
       --quiet "$t.js" > /dev/null 2>&1 || echo "  $id: k6 exited non-zero"
done

python3 - <<'EOF'
import json, glob
print(f"{'test':6} {'iters':>7} {'thr/s':>7} {'p50ms':>7} {'p95ms':>7} {'p99ms':>7} {'pass':>8} {'fail':>6}")
for f in sorted(glob.glob("results/run/fhirabend/benchmark/*.json")):
    d = json.load(open(f)); dur = d["duration"]
    print(f'{d["test"]:6} {d["iterations"]:>7} {d["throughput"]:>7.0f} '
          f'{dur["p50"]:>7.1f} {dur["p95"]:>7.1f} {dur["p99"]:>7.1f} '
          f'{d["checks_pass"]:>8} {d["checks_fail"]:>6}')
EOF
