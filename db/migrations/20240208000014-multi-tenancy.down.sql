-- SPDX-FileCopyrightText: © 2024 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
ALTER TABLE auth.token DROP CONSTRAINT token_pkey;
--;;
ALTER TABLE auth.token ADD PRIMARY KEY (token);
--;;
ALTER TABLE auth.token DROP COLUMN tenant;
--;;
ALTER TABLE auth.role DROP CONSTRAINT role_pkey;
--;;
ALTER TABLE auth.role ADD PRIMARY KEY (name);
--;;
ALTER TABLE auth.role DROP COLUMN tenant;
--;;
CREATE SCHEMA term;
--;;
ALTER TABLE r4.term_concept SET SCHEMA term;
--;;
ALTER TABLE term.term_concept RENAME TO concept;
--;;
ALTER TABLE r4.term_uri SET SCHEMA term;
--;;
ALTER TABLE term.term_uri RENAME TO uri;
--;;
DROP FUNCTION fhirabend.promote_content_fts(text, text);
--;;
DROP FUNCTION fhirabend.demote_content_column(text, text);
--;;
DROP FUNCTION fhirabend.promote_content_column(text, text);
--;;
CREATE FUNCTION r4.promote_content_column(p_table text)
RETURNS void AS $fn$
DECLARE
    idx text := p_table || '_content_trgm';
BEGIN
    IF to_regclass('r4.' || quote_ident(p_table)) IS NULL THEN
        RAISE EXCEPTION 'no such table: r4.%', p_table;
    END IF;
    IF NOT EXISTS (SELECT 1 FROM information_schema.columns
                   WHERE table_schema = 'r4' AND table_name = p_table
                     AND column_name = 'content_text') THEN
        EXECUTE format(
            'ALTER TABLE r4.%I ADD COLUMN content_text text '
            'GENERATED ALWAYS AS (jsonb_path_query_array(j, '
            '''$.** ? (@.type() == "string")'')::text) STORED', p_table);
    END IF;
    EXECUTE format('DROP INDEX IF EXISTS r4.%I', idx);
    EXECUTE format('CREATE INDEX %I ON r4.%I USING gin '
                   '(content_text gin_trgm_ops)', idx, p_table);
    EXECUTE format('ANALYZE r4.%I', p_table);
END;
$fn$ LANGUAGE plpgsql;
--;;
CREATE FUNCTION r4.demote_content_column(p_table text)
RETURNS void AS $fn$
DECLARE
    idx text := p_table || '_content_trgm';
BEGIN
    EXECUTE format('DROP INDEX IF EXISTS r4.%I', idx);
    EXECUTE format('ALTER TABLE r4.%I DROP COLUMN IF EXISTS content_text',
                   p_table);
    EXECUTE format(
        'CREATE INDEX %I ON r4.%I USING gin ((jsonb_path_query_array(j, '
        '''$.** ? (@.type() == "string")'')::text) gin_trgm_ops)',
        idx, p_table);
    EXECUTE format('ANALYZE r4.%I', p_table);
END;
$fn$ LANGUAGE plpgsql;
--;;
CREATE FUNCTION r4.promote_content_fts(p_table text)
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
ALTER TEXT SEARCH CONFIGURATION fhirabend.fhir SET SCHEMA r4;
--;;
ALTER FUNCTION fhirabend.f_unaccent(text) SET SCHEMA r4;
--;;
DROP SCHEMA fhirabend;
