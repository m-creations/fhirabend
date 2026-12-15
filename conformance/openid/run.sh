#!/bin/bash
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
cd "$HERE"

MODE="${MODE:-compose}"
SUITE_TAG="${SUITE_TAG:-release-v5.2.3}"

# Where the suite answers, and what its callback URL therefore is.
if [ "$MODE" = compose ]; then
  SUITE_BASE="${SUITE_BASE:-https://localhost.emobix.co.uk:8443}"
else
  SUITE_BASE="${SUITE_BASE:-https://localhost:8443}"
fi
CONFORMANCE_SERVER="${CONFORMANCE_SERVER:-$SUITE_BASE/}"
export CONFORMANCE_SERVER
# the issuer URL the suite calls; must match FHIRABEND_PUBLIC_ORIGIN
ISSUER="${ISSUER:-http://host.docker.internal:8080/fhir}"
PLAN_NAME="${PLAN_NAME:-oidcc-basic-certification-test-plan[server_metadata=discovery][client_registration=static_client]}"

# four modules need a person and are excluded unless MODULES=all:
# two end at a page a human must review, two never leave WAITING
EXCLUDED_MODULES="oidcc-ensure-registered-redirect-uri,\
oidcc-ensure-request-object-with-redirect-uri,oidcc-prompt-login,oidcc-max-age-1"

MODULES="${MODULES:-oidcc-server,oidcc-response-type-missing,oidcc-userinfo-get,\
oidcc-userinfo-post-header,oidcc-userinfo-post-body,\
oidcc-ensure-request-without-nonce-succeeds-for-code-flow,\
oidcc-scope-profile,oidcc-scope-email,oidcc-scope-address,oidcc-scope-phone,\
oidcc-scope-all,oidcc-alternate-happy-flow,oidcc-display-page,\
oidcc-display-popup,oidcc-prompt-none-not-logged-in,\
oidcc-prompt-none-logged-in,oidcc-max-age-10000,\
oidcc-ensure-request-with-unknown-parameter-succeeds,oidcc-id-token-hint,\
oidcc-login-hint,oidcc-ui-locales,oidcc-claims-locales,\
oidcc-ensure-request-with-acr-values-succeeds,oidcc-codereuse,\
oidcc-codereuse-30seconds,oidcc-ensure-post-request-succeeds,\
oidcc-server-client-secret-post,\
oidcc-unsigned-request-object-supported-correctly-or-rejected-as-unsupported,\
oidcc-claims-essential,oidcc-refresh-token,\
oidcc-ensure-request-with-valid-pkce-succeeds}"

# where the suite receives the code: a fixed alias, so that the
# client can be registered statically
CALLBACK="${CALLBACK:-$SUITE_BASE/test/a/fhirabend/callback}"

CLIENT_ID="${CLIENT_ID:-oidf-conformance}"
CLIENT_SECRET="${CLIENT_SECRET:-oidf-conformance-secret}"
CLIENT2_ID="${CLIENT2_ID:-oidf-conformance-2}"
CLIENT2_SECRET="${CLIENT2_SECRET:-oidf-conformance-2-secret}"
# not USERNAME, which an interactive shell already sets
OIDF_USERNAME="${OIDF_USERNAME:-oidf-user}"
OIDF_PASSWORD="${OIDF_PASSWORD:-oidf-password}"

export SUITE_TAG

say() { printf '\n=== %s\n' "$*"; }

# 1. The suite's own runner scripts, fetched at the pinned tag
#    unless SUITE_SCRIPTS points at a copy.
SUITE_SCRIPTS="${SUITE_SCRIPTS:-$HERE/.suite/scripts}"
if [ ! -d "$SUITE_SCRIPTS" ] && [ "$SUITE_SCRIPTS" = "$HERE/.suite/scripts" ]; then
  say "fetching the suite's runner scripts ($SUITE_TAG)"
  mkdir -p .suite
  curl -sSL -o .suite/scripts.tgz \
    "https://gitlab.com/openid/conformance-suite/-/archive/${SUITE_TAG}/conformance-suite-${SUITE_TAG}.tar.gz?path=scripts"
  tar xzf .suite/scripts.tgz -C .suite --strip-components=1
  rm .suite/scripts.tgz
fi

# 2. The plan configuration, with this run's fixtures substituted
#    in. Written under run/, not results/: it holds secrets in clear.
mkdir -p results run
sed -e "s|@@ISSUER@@|${ISSUER}|g" \
    -e "s|@@CALLBACK@@|${CALLBACK}|g" \
    -e "s|@@CLIENT_ID@@|${CLIENT_ID}|g" \
    -e "s|@@CLIENT_SECRET@@|${CLIENT_SECRET}|g" \
    -e "s|@@CLIENT2_ID@@|${CLIENT2_ID}|g" \
    -e "s|@@CLIENT2_SECRET@@|${CLIENT2_SECRET}|g" \
    -e "s|@@USERNAME@@|${OIDF_USERNAME}|g" \
    -e "s|@@PASSWORD@@|${OIDF_PASSWORD}|g" \
    config/fhirabend-basic.json > run/plan-config.json
chmod 600 run/plan-config.json

# 3. The suite.
if [ "$MODE" = compose ]; then
  say "starting the suite"
  docker compose up -d mongodb server nginx
else
  say "suite is external ($MODE) -- not starting anything"
fi

# -k: the suite's certificate is self-signed for CN=localhost
# --resolve: the suite's hostname is pinned to 127.0.0.1, without DNS
ready_url="$SUITE_BASE/api/runner/available"
resolve_args=()
case "$SUITE_BASE" in
  *localhost.emobix.co.uk*) resolve_args=(--resolve localhost.emobix.co.uk:8443:127.0.0.1) ;;
esac
say "waiting for the suite to answer at $SUITE_BASE"
for _ in $(seq 1 90); do
  if curl -skf "${resolve_args[@]}" -o /dev/null "$ready_url"; then
    break
  fi
  sleep 2
done
curl -skf "${resolve_args[@]}" -o /dev/null "$ready_url" \
  || { echo "the suite did not answer at $SUITE_BASE" >&2
       # show what it did answer: -f hides every non-2xx status
       echo "status: $(curl -sk "${resolve_args[@]}" -o /dev/null \
                        -w '%{http_code}' "$ready_url")" >&2
       echo "body: $(curl -sk "${resolve_args[@]}" "$ready_url" \
                     | head -c 300)" >&2
       [ "$MODE" = compose ] && echo "try: docker compose logs server" >&2
       exit 1; }

# 4. Check FHIRAbend is where the plan says it is, from wherever
#    the runner will run.
say "checking $ISSUER"
check_issuer='import urllib.request,sys,json
url=sys.argv[1]
d=json.load(urllib.request.urlopen(url+"/.well-known/openid-configuration",timeout=10))
print("issuer:", d["issuer"])
sys.exit(0 if d["issuer"]==url else
         "issuer mismatch: set FHIRABEND_PUBLIC_ORIGIN so it advertises "+url)'
if [ "$MODE" = compose ]; then
  docker compose run --rm --entrypoint sh runner -c \
    "python -c '$check_issuer' '$ISSUER'"
else
  python3 -c "$check_issuer" "$ISSUER"
fi

# 5. Run the plan.
if [ "$MODULES" = "all" ]; then
  PLAN="$PLAN_NAME"
  say "running the whole plan -- four modules cannot complete unattended, so a non-zero exit is expected"
else
  PLAN="${PLAN_NAME}:${MODULES}"
  say "excluding modules that cannot complete unattended: $EXCLUDED_MODULES"
fi
say "running $PLAN_NAME"
# --no-parallel: every module uses the same alias and callback URL
set +e
if [ "$MODE" = compose ]; then
  docker compose run --rm runner \
    python /scripts/run-test-plan.py \
    --no-parallel \
    --expected-failures-file /config/expected-failures.json \
    --expected-skips-file /config/expected-skips.json \
    "$PLAN" /run/plan-config.json
else
  CONFORMANCE_DEV_MODE=1 \
  python3 "$SUITE_SCRIPTS/run-test-plan.py" \
    --no-parallel \
    --expected-failures-file "$HERE/config/expected-failures.json" \
    --expected-skips-file "$HERE/config/expected-skips.json" \
    "$PLAN" "$HERE/run/plan-config.json"
fi
STATUS=$?
set -e

say "results in $HERE/results (exit $STATUS)"
exit $STATUS
