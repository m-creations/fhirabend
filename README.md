# FHIRAbend

A FHIR server in Common Lisp (SBCL) on PostgreSQL.

## Requirements

- SBCL on x86-64 with AVX2.
- PostgreSQL 16 or later with the extension
  [binary_jsonb](https://github.com/m-creations/postgresql-binary-jsonb),
  as a Debian package from https://apt.m-creations.net or in the image
  `ghcr.io/m-creations/postgres:<version>`.
- The libraries `libhclo0` and `libsesame0` from https://apt.m-creations.net;
  the Lisp libraries come through [qlot](https://github.com/fukamachi/qlot)
  from the distribution named in `qlfile`.

## Image

`ghcr.io/m-creations/fhirabend:<version>` runs the server on port 8888.
It reads the database from `PGHOST`, `PGPORT`, `PGDATABASE`, `PGUSER`
and `PGPASSWORD` (`PGPORT` defaults to 5444), and the tenants from
`/app/config/tenants/<name>/`, each a directory of FHIR packages, which
a deployment mounts.

## Continuous integration

- `.github/workflows/image.yml` builds the image on every push, starts
  it against PostgreSQL and checks `/fhir/metadata`; a tag publishes it.
- `.github/workflows/nightly.yml` runs the test suite and three
  conformance kits against the image: the OpenID Connect conformance
  suite, Inferno (SMART App Launch, US Core, Bulk Data) and the
  mandatory scenarios of the ISiK module Basis, stage 5. Each kit
  compares its results with a recorded baseline in `conformance/`.

## Contributions

See [CONTRIBUTING.org](./CONTRIBUTING.org).

## Licence

The software in this project is published under the [GNU Affero General Public License, version 3 or later](./LICENSES/AGPL-3.0-or-later.txt). m-creations GmbH also offers it under commercial licences. Third-party material in the test data is listed in [NOTICE](./NOTICE).

We use the [REUSE specification](https://reuse.software/) to specify the licence of each file.

SPDX-License-Identifier: AGPL-3.0-or-later

SPDX-FileCopyrightText: © 2023 m-creations GmbH
