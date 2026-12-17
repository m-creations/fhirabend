# SPDX-FileCopyrightText: © 2024 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later
# This image requires AVX2 to build and to run: jaysimd is written
# against sb-simd-avx2 with no scalar fallback.
ARG NEXUS_URL
# SBCL image with qlot preinstalled; pin the full tag
# (<sbcl-version>-<qlot-sha7>)
ARG REGISTRY_MIRROR
ARG SBCL_IMAGE=${REGISTRY_MIRROR}cl/sbcl:2.6.7-ddd8743

FROM ${SBCL_IMAGE} AS lisp
ARG NEXUS_URL
# libhclo and libsesame (C shims loaded through CFFI) from the
# package repository; the netrc secret doubles as apt auth
RUN --mount=type=secret,id=netrc,target=/etc/apt/auth.conf.d/build.conf \
    echo "deb [trusted=yes] $NEXUS_URL/repository/apt-bookworm bookworm main" \
       > /etc/apt/sources.list.d/build.list \
    && apt-get update && apt-get install -y --no-install-recommends \
         libhclo0 libsesame0 \
    && rm -rf /var/lib/apt/lists/*
WORKDIR /app
COPY qlfile qlfile.lock ./
RUN --mount=type=secret,id=netrc,target=/root/.netrc qlot install
COPY fhirabend.asd ./
COPY src/ src/
COPY db/migrations/ db/migrations/
# config/ is not in the repository; the path must exist because
# *tenants-dir* is baked into the dumped core
RUN mkdir -p config/tenants
RUN --mount=type=secret,id=netrc,target=/root/.netrc \
    qlot exec sbcl --dynamic-space-size 8192 --non-interactive \
      --eval '(ql:quickload "fhirabend")' \
      --eval '(sb-ext:save-lisp-and-die "fhirabend.bin" :executable t :toplevel (function fhirabend:main) :save-runtime-options :accept-runtime-options)'

FROM debian:bookworm-slim
ARG NEXUS_URL
RUN --mount=type=secret,id=netrc,target=/etc/apt/auth.conf.d/build.conf \
    apt-get update && apt-get install -y --no-install-recommends \
      curl ca-certificates \
    && echo "deb [trusted=yes] $NEXUS_URL/repository/apt-bookworm bookworm main" \
       > /etc/apt/sources.list.d/build.list \
    && apt-get update && apt-get install -y --no-install-recommends \
         libhclo0 libsesame0 \
    && rm -rf /var/lib/apt/lists/* \
    && useradd --system --uid 10000 --home /app fhirabend
# Same shared-library paths and /app layout as the lisp stage: the
# core records these paths at build time.
WORKDIR /app
COPY --from=lisp /app/fhirabend.bin /usr/local/bin/fhirabend
COPY --from=lisp /app/db/migrations/ db/migrations/
# The image ships no tenant: mount one over this path, or install
# one at run time through $install-tenant.
RUN mkdir -p config/tenants
RUN chown -R fhirabend:fhirabend /app
USER fhirabend
ENV FHIRABEND_ADDRESS=0.0.0.0
# The commit this image was built from, passed as a build argument.
ARG REVISION
ENV FHIRABEND_REVISION=${REVISION}
EXPOSE 8888
# Heap size: 8 GB by default, FHIRABEND_DYNAMIC_SPACE_MB overrides
# it (a SNOMED CT compile wants about 24 GB).
ENTRYPOINT ["/bin/sh", "-c", "exec fhirabend --dynamic-space-size \"${FHIRABEND_DYNAMIC_SPACE_MB:-8192}\" --end-runtime-options \"$@\"", "fhirabend"]
