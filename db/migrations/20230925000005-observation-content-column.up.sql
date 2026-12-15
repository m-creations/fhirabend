-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
ALTER TABLE r4.observation
    ADD COLUMN content_text text
    GENERATED ALWAYS AS
        (jsonb_path_query_array(j, '$.** ? (@.type() == "string")')::text)
    STORED;
--;;
-- replaces the expression index of the same name; the name is
-- kept so the auto-indexer still sees the table as covered
DROP INDEX IF EXISTS r4.observation_content_trgm;
--;;
CREATE INDEX observation_content_trgm ON r4.observation
    USING gin (content_text gin_trgm_ops);
--;;
ANALYZE r4.observation;
