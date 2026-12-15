#!/bin/bash
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

RELEASE="${CI_COMMIT_TAG:?run this on a tag pipeline}"

case "$RELEASE" in
  *-rc*) echo "$RELEASE is a candidate, not a release; nothing to promote" >&2
         exit 1 ;;
esac

# Candidates on this very commit, highest first.
CANDIDATE=$(git tag --points-at "$CI_COMMIT_SHA" \
            | grep -E "^${RELEASE}-rc[0-9]+$" \
            | sort -V | tail -1 || true)

if [ -z "$CANDIDATE" ]; then
  echo "no ${RELEASE}-rcN tag on $CI_COMMIT_SHA." >&2
  echo "A release is a promoted candidate: tag ${RELEASE}-rc1 first," >&2
  echo "let the gates run, then tag ${RELEASE} on the same commit." >&2
  exit 1
fi
echo "promoting $CANDIDATE -> $RELEASE"

REGISTRY_HOST="${DOCKER_PUSH_REGISTRY%%/*}"
REGISTRY_PREFIX="${DOCKER_PUSH_REGISTRY#"$REGISTRY_HOST"}"
REGISTRY_PREFIX="${REGISTRY_PREFIX#/}"
AUTH=$(echo "$DOCKER_CONFIG_JSON" | base64 -d \
       | jq -er --arg h "$REGISTRY_HOST" '.auths[$h].auth')

ACCEPT=(
  -H 'Accept: application/vnd.oci.image.index.v1+json'
  -H 'Accept: application/vnd.oci.image.manifest.v1+json'
  -H 'Accept: application/vnd.docker.distribution.manifest.list.v2+json'
  -H 'Accept: application/vnd.docker.distribution.manifest.v2+json'
)

for image in fhirabend fhirabend-conformance-openid fhirabend-conformance-inferno fhirabend-conformance-isik; do
  repo="${REGISTRY_PREFIX:+$REGISTRY_PREFIX/}$image"
  echo "  $repo:$CANDIDATE"
  # Fetch the manifest and put it back under the release tag: same
  # content, same digest.
  curl -sSf -H "Authorization: Basic $AUTH" "${ACCEPT[@]}" \
       -o /tmp/manifest.json -D /tmp/headers \
       "https://$REGISTRY_HOST/v2/$repo/manifests/$CANDIDATE"
  content_type=$(grep -i '^content-type:' /tmp/headers | tr -d '\r' | awk '{print $2}')
  curl -sSf -X PUT -H "Authorization: Basic $AUTH" \
       -H "Content-Type: $content_type" \
       --data-binary @/tmp/manifest.json \
       "https://$REGISTRY_HOST/v2/$repo/manifests/$RELEASE"
  echo "  -> $repo:$RELEASE"
done

echo "promoted $CANDIDATE to $RELEASE without rebuilding"
