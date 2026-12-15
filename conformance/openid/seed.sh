#!/bin/bash
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"

export TENANT="${TENANT:-r4}"
export TENANT_DIR="${TENANT_DIR:-$REPO/config/tenants/$TENANT}"
export CLIENT_ID="${CLIENT_ID:-oidf-conformance}"
export CLIENT_SECRET="${CLIENT_SECRET:-oidf-conformance-secret}"
export CLIENT2_ID="${CLIENT2_ID:-oidf-conformance-2}"
export CLIENT2_SECRET="${CLIENT2_SECRET:-oidf-conformance-2-secret}"
export CALLBACK="${CALLBACK:-https://localhost.emobix.co.uk:8443/test/a/fhirabend/callback}"
# not USERNAME: an interactive shell already sets it, so the default
# would never apply
export OIDF_USERNAME="${OIDF_USERNAME:-oidf-user}"
export OIDF_PASSWORD="${OIDF_PASSWORD:-oidf-password}"

sbcl --dynamic-space-size 4096 --non-interactive \
     --eval '(ql:quickload "fhirabend" :silent t)' \
     --load "$HERE/seed.lisp"

cat <<EOF

Restart FHIRAbend so it loads the clients, telling it how the suite
reaches it:

  FHIRABEND_PUBLIC_ORIGIN=http://host.docker.internal:8080 \\
    sbcl --dynamic-space-size 8192 --non-interactive \\
         --eval '(ql:quickload "fhirabend")' \\
         --eval '(fhirabend:start :port 8080 :address "0.0.0.0")' \\
         --eval '(setf fhirabend:*rbac* t)' \\
         --eval '(loop (sleep 60))'
EOF
