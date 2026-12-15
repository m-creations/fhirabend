-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE EXTENSION IF NOT EXISTS binary_jsonb;
--;;
CREATE TABLE fhir_resources (
    id bigserial PRIMARY KEY,
    received timestamptz NOT NULL DEFAULT now(),
    j jsonb NOT NULL
);
--;;
ALTER TABLE fhir_resources ALTER COLUMN j SET COMPRESSION lz4;
