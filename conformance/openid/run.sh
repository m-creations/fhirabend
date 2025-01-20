#!/bin/bash
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
cd "$HERE"

SUITE_TAG="${SUITE_TAG:-release-v5.2.3}"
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
CALLBACK="${CALLBACK:-https://localhost.emobix.co.uk:8443/test/a/fhirabend/callback}"

CLIENT_ID="${CLIENT_ID:-oidf-conformance}"
CLIENT_SECRET="${CLIENT_SECRET:-oidf-conformance-secret}"
CLIENT2_ID="${CLIENT2_ID:-oidf-conformance-2}"
CLIENT2_SECRET="${CLIENT2_SECRET:-oidf-conformance-2-secret}"
# not USERNAME, which an interactive shell already sets
OIDF_USERNAME="${OIDF_USERNAME:-oidf-user}"
OIDF_PASSWORD="${OIDF_PASSWORD:-oidf-password}"

export SUITE_TAG

say() { printf '\n=== %s\n' "$*"; }

# 1. The suite's own runner scripts, fetched at the pinned tag.
if [ ! -d .suite/scripts ]; then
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
say "starting the suite"
docker compose up -d mongodb server nginx

# -k: the suite's certificate is self-signed for CN=localhost
say "waiting for the suite to answer"
for _ in $(seq 1 90); do
  if curl -skf -o /dev/null https://localhost.emobix.co.uk:8443/api/runner/available; then
    break
  fi
  sleep 2
done
curl -skf -o /dev/null https://localhost.emobix.co.uk:8443/api/runner/available \
  || { echo "the suite did not come up; docker compose logs server" >&2; exit 1; }

# 4. Check FHIRAbend is where the plan says it is.
say "checking $ISSUER"
docker compose run --rm --entrypoint sh runner -c \
  "python -c \"import urllib.request,sys,json
d=json.load(urllib.request.urlopen('${ISSUER}/.well-known/openid-configuration', timeout=10))
print('issuer:', d['issuer'])
sys.exit(0 if d['issuer'] == '${ISSUER}' else 'issuer mismatch: set FHIRABEND_PUBLIC_ORIGIN so it advertises ${ISSUER}')\""

# 5. Run the plan.
if [ "$MODULES" = "all" ]; then
  PLAN="$PLAN_NAME"
  say "running the whole plan -- four modules cannot complete unattended, so a non-zero exit is expected"
else
  PLAN="${PLAN_NAME}:${MODULES}"
  say "excluding modules that cannot complete unattended: $EXCLUDED_MODULES"
fi
say "running $PLAN_NAME"
set +e
# --no-parallel: every module uses the same alias and callback URL
docker compose run --rm runner \
  python /scripts/run-test-plan.py \
  --no-parallel \
  --expected-failures-file /config/expected-failures.json \
  --expected-skips-file /config/expected-skips.json \
  "$PLAN" /run/plan-config.json
STATUS=$?
set -e

say "results in $HERE/results (exit $STATUS)"
exit $STATUS
