-- SPDX-FileCopyrightText: © 2024 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE SCHEMA fhirabend;
--;;
ALTER FUNCTION r4.f_unaccent(text) SET SCHEMA fhirabend;
--;;
ALTER TEXT SEARCH CONFIGURATION r4.fhir SET SCHEMA fhirabend;
--;;
DROP FUNCTION r4.promote_content_column(text);
--;;
DROP FUNCTION r4.demote_content_column(text);
--;;
DROP FUNCTION r4.promote_content_fts(text);
--;;
CREATE FUNCTION fhirabend.promote_content_column(p_schema text, p_table text)
RETURNS void AS $fn$
DECLARE
    idx text := p_table || '_content_trgm';
BEGIN
    IF to_regclass(quote_ident(p_schema) || '.' || quote_ident(p_table)) IS NULL THEN
        RAISE EXCEPTION 'no such table: %.%', p_schema, p_table;
    END IF;

    IF NOT EXISTS (SELECT 1 FROM information_schema.columns
                   WHERE table_schema = p_schema AND table_name = p_table
                     AND column_name = 'content_text') THEN
        EXECUTE format(
            'ALTER TABLE %I.%I ADD COLUMN content_text text '
            'GENERATED ALWAYS AS (jsonb_path_query_array(j, '
            '''$.** ? (@.type() == "string")'')::text) STORED',
            p_schema, p_table);
    END IF;

    EXECUTE format('DROP INDEX IF EXISTS %I.%I', p_schema, idx);
    EXECUTE format('CREATE INDEX %I ON %I.%I USING gin '
                   '(content_text gin_trgm_ops)', idx, p_schema, p_table);
    EXECUTE format('ANALYZE %I.%I', p_schema, p_table);
END;
$fn$ LANGUAGE plpgsql;
--;;
CREATE FUNCTION fhirabend.demote_content_column(p_schema text, p_table text)
RETURNS void AS $fn$
DECLARE
    idx text := p_table || '_content_trgm';
BEGIN
    EXECUTE format('DROP INDEX IF EXISTS %I.%I', p_schema, idx);
    EXECUTE format('ALTER TABLE %I.%I DROP COLUMN IF EXISTS content_text',
                   p_schema, p_table);
    EXECUTE format(
        'CREATE INDEX %I ON %I.%I USING gin ((jsonb_path_query_array(j, '
        '''$.** ? (@.type() == "string")'')::text) gin_trgm_ops)',
        idx, p_schema, p_table);
    EXECUTE format('ANALYZE %I.%I', p_schema, p_table);
END;
$fn$ LANGUAGE plpgsql;
--;;
CREATE FUNCTION fhirabend.promote_content_fts(p_schema text, p_table text)
RETURNS void AS $fn$
DECLARE
    idx  text := p_table || '_content_tsv';
    src  text;
BEGIN
    IF to_regclass(quote_ident(p_schema) || '.' || quote_ident(p_table)) IS NULL THEN
        RAISE EXCEPTION 'no such table: %.%', p_schema, p_table;
    END IF;

    IF EXISTS (SELECT 1 FROM information_schema.columns
               WHERE table_schema = p_schema AND table_name = p_table
                 AND column_name = 'content_text') THEN
        src := 'content_text';
    ELSE
        src := 'jsonb_path_query_array(j, ''$.** ? (@.type() == "string")'')::text';
    END IF;

    EXECUTE format('DROP INDEX IF EXISTS %I.%I', p_schema, idx);
    EXECUTE format(
        'CREATE INDEX %I ON %I.%I USING gin (to_tsvector(''fhirabend.fhir'', %s))',
        idx, p_schema, p_table, src);
    EXECUTE format('ANALYZE %I.%I', p_schema, p_table);
END;
$fn$ LANGUAGE plpgsql;
--;;
ALTER TABLE term.uri SET SCHEMA r4;
--;;
ALTER TABLE r4.uri RENAME TO term_uri;
--;;
ALTER TABLE term.concept SET SCHEMA r4;
--;;
ALTER TABLE r4.concept RENAME TO term_concept;
--;;
DROP SCHEMA term;
--;;
ALTER TABLE auth.role ADD COLUMN tenant text NOT NULL DEFAULT 'r4';
--;;
ALTER TABLE auth.role DROP CONSTRAINT role_pkey;
--;;
ALTER TABLE auth.role ADD PRIMARY KEY (tenant, name);
--;;
ALTER TABLE auth.token ADD COLUMN tenant text NOT NULL DEFAULT 'r4';
--;;
ALTER TABLE auth.token DROP CONSTRAINT token_pkey;
--;;
ALTER TABLE auth.token ADD PRIMARY KEY (tenant, token);
