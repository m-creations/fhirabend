-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE EXTENSION IF NOT EXISTS unaccent;
--;;
CREATE OR REPLACE FUNCTION r4.f_unaccent(text)
RETURNS text
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE
RETURN unaccent('unaccent'::regdictionary, $1);
--;;
-- Builds the full-text index for one resource type, over the STORED
-- content_text column when the type has one, else the extraction
-- expression. Idempotent.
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
        'CREATE INDEX %I ON r4.%I USING gin (to_tsvector(''english'', %s))',
        idx, p_table, src);
    EXECUTE format('ANALYZE r4.%I', p_table);
END;
$fn$ LANGUAGE plpgsql;
--;;
SELECT r4.promote_content_fts('observation');
--;;
-- Drops the whole-document trigram indexes. Per-path string trigram
-- indexes (patient_name_trgm etc.) stay: they serve :contains.
DO $do$
DECLARE idx text;
BEGIN
    FOR idx IN SELECT indexname FROM pg_indexes
               WHERE schemaname = 'r4' AND indexname LIKE '%\_content\_trgm'
    LOOP
        EXECUTE format('DROP INDEX IF EXISTS r4.%I', idx);
    END LOOP;
END;
$do$;
