#!/bin/bash
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"

export TENANT="${TENANT:-r4}"
export TENANT_DIR="${TENANT_DIR:-$REPO/config/tenants/$TENANT}"
export CLIENT_ID="${CLIENT_ID:-inferno}"
export INFERNO_BASE_URL="${INFERNO_BASE_URL:-http://localhost:4567}"
# Not USERNAME: it is already set in any interactive shell.
export INFERNO_USERNAME="${INFERNO_USERNAME:-inferno-user}"
export INFERNO_PASSWORD="${INFERNO_PASSWORD:-inferno-pw}"
export BULK_CLIENT_ID="${BULK_CLIENT_ID:-inferno-bulk}"
export SYSTEM_TOKEN="${SYSTEM_TOKEN:-conformance-system}"

sbcl --dynamic-space-size 4096 --non-interactive \
     --eval '(ql:quickload "fhirabend" :silent t)' \
     --load "$HERE/seed.lisp"
