# syntax=docker/dockerfile:1
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# BASE_IMAGE is the released FHIRAbend image.
ARG BASE_IMAGE
ARG NEXUS_URL

FROM ${BASE_IMAGE} AS server

FROM ruby:3.3.6
ARG NEXUS_URL

RUN --mount=type=secret,id=netrc,target=/etc/apt/auth.conf.d/build.conf \
    echo "deb [trusted=yes] $NEXUS_URL/repository/apt-bookworm bookworm main" \
       > /etc/apt/sources.list.d/build.list \
    && apt-get update && apt-get install -y --no-install-recommends \
         libhclo0 libsesame0 postgresql-client python3 \
    && rm -rf /var/lib/apt/lists/*

# python3 for conformance/inferno/ci-seed.py: this image carries the
# dumped binary, not SBCL
COPY --from=server /usr/local/bin/fhirabend /usr/local/bin/fhirabend
COPY --from=server /app /app

# The Inferno instance, bundled at build time.
WORKDIR /opt/inferno
COPY conformance/inferno/Gemfile conformance/inferno/Gemfile.lock ./
RUN bundle config set --local path vendor/bundle \
    && bundle install
COPY conformance/inferno/ ./

# Everything a run writes; owned by the user the job runs as.
RUN useradd --system --uid 10000 --home /opt/inferno conformance || true \
    && mkdir -p data results \
    && chown -R 10000:0 /opt/inferno /app \
    && chmod -R g+w /opt/inferno /app
USER 10000
ENV BUNDLE_PATH=/opt/inferno/vendor/bundle
ENTRYPOINT []
CMD ["/bin/bash"]
