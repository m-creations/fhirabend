-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE TEXT SEARCH CONFIGURATION r4.fhir (COPY = english);
--;;
ALTER TEXT SEARCH CONFIGURATION r4.fhir
    ALTER MAPPING FOR hword, hword_part, word
    WITH unaccent, english_stem;
--;;
CREATE OR REPLACE FUNCTION r4.promote_content_fts(p_table text)
RETURNS void AS $fn$
DECLARE
    idx  text := p_table || '_content_tsv';
    src  text;
BEGIN
    IF to_regclass('r4.' || quote_ident(p_table)) IS NULL THEN
        RAISE EXCEPTION 'no such table: r4.%', p_table;
    END IF;

    IF EXISTS (SELECT 1 FROM information_schema.columns
               WHERE table_schema = 'r4' AND table_name = p_table
                 AND column_name = 'content_text') THEN
        src := 'content_text';
    ELSE
        src := 'jsonb_path_query_array(j, ''$.** ? (@.type() == "string")'')::text';
    END IF;

    EXECUTE format('DROP INDEX IF EXISTS r4.%I', idx);
    EXECUTE format(
        'CREATE INDEX %I ON r4.%I USING gin (to_tsvector(''r4.fhir'', %s))',
        idx, p_table, src);
    EXECUTE format('ANALYZE r4.%I', p_table);
END;
$fn$ LANGUAGE plpgsql;
--;;
SELECT r4.promote_content_fts('observation');
