-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
DROP INDEX IF EXISTS r4.observation_content_tsv;
--;;
CREATE INDEX observation_content_tsv ON r4.observation
    USING gin (to_tsvector('english', content_text));
--;;
DROP TEXT SEARCH CONFIGURATION IF EXISTS r4.fhir;
