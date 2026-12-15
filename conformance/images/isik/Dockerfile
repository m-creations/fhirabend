# syntax=docker/dockerfile:1
# SPDX-FileCopyrightText: © 2026 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# BASE_IMAGE is the released FHIRAbend image, SUITE_IMAGE the
# ISiK test suite's.
ARG BASE_IMAGE
ARG NEXUS_URL
ARG REGISTRY_MIRROR
ARG SUITE_IMAGE=${REGISTRY_MIRROR}gematik1/isik-testsuite:3.0.5

FROM ${SUITE_IMAGE} AS suite

FROM ${BASE_IMAGE}
ARG NEXUS_URL
USER root

RUN --mount=type=secret,id=netrc,target=/etc/apt/auth.conf.d/build.conf \
    apt-get update && apt-get install -y --no-install-recommends \
      openjdk-17-jre-headless maven python3 postgresql-client \
    && rm -rf /var/lib/apt/lists/*

# The suite as its image carries it, with its Maven repository, so
# a run resolves nothing from the network. Tiger needs this layout.
COPY --from=suite /app /opt/isik
COPY --from=suite /home/tiger-testsuite/.m2/repository /opt/isik/.m2

# The data, the configuration template and the scripts.
COPY conformance/isik/ /opt/isik/harness/

RUN chown -R fhirabend:0 /opt/isik && chmod -R g+w /opt/isik
USER fhirabend
WORKDIR /opt/isik
ENTRYPOINT []
CMD ["/bin/bash"]
