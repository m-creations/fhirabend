# syntax=docker/dockerfile:1
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# BASE_IMAGE is the released FHIRAbend image.
ARG BASE_IMAGE
FROM ${BASE_IMAGE}

USER root
# the netrc is mounted for apt: build secrets of the base image do
# not carry over
RUN --mount=type=secret,id=netrc,target=/etc/apt/auth.conf.d/build.conf \
    apt-get update && apt-get install -y --no-install-recommends \
      python3 python3-venv postgresql-client \
    && rm -rf /var/lib/apt/lists/*

# the suite's runner: two Python libraries in a virtual environment
RUN python3 -m venv /opt/runner \
    && /opt/runner/bin/pip install --no-cache-dir httpx pyparsing
ENV PATH=/opt/runner/bin:$PATH

# the suite's scripts, pinned to the same release as the images
ARG SUITE_TAG=release-v5.2.3
RUN curl -sSLf -o /tmp/scripts.tgz \
      "https://gitlab.com/openid/conformance-suite/-/archive/${SUITE_TAG}/conformance-suite-${SUITE_TAG}.tar.gz?path=scripts" \
    && mkdir -p /opt/conformance \
    && tar xzf /tmp/scripts.tgz -C /opt/conformance --strip-components=1 \
    && rm /tmp/scripts.tgz
ENV SUITE_SCRIPTS=/opt/conformance/scripts

USER fhirabend
# no ENTRYPOINT: a conformance job runs a script, which starts the
# server
ENTRYPOINT []
CMD ["/bin/bash"]
