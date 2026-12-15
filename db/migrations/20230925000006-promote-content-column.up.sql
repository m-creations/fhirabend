-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE OR REPLACE FUNCTION r4.promote_content_column(p_table text)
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

    -- same index name as the expression index it supersedes, so the
    -- auto-indexer's existence check still sees the table as covered
    EXECUTE format('DROP INDEX IF EXISTS r4.%I', idx);
    EXECUTE format('CREATE INDEX %I ON r4.%I USING gin '
                   '(content_text gin_trgm_ops)', idx, p_table);
    EXECUTE format('ANALYZE r4.%I', p_table);
END;
$fn$ LANGUAGE plpgsql;
--;;
CREATE OR REPLACE FUNCTION r4.demote_content_column(p_table text)
RETURNS void AS $fn$
DECLARE
    idx text := p_table || '_content_trgm';
BEGIN
    EXECUTE format('DROP INDEX IF EXISTS r4.%I', idx);
    EXECUTE format('ALTER TABLE r4.%I DROP COLUMN IF EXISTS content_text',
                   p_table);
    -- back to the expression index the auto-indexer would build
    EXECUTE format(
        'CREATE INDEX %I ON r4.%I USING gin ((jsonb_path_query_array(j, '
        '''$.** ? (@.type() == "string")'')::text) gin_trgm_ops)',
        idx, p_table);
    EXECUTE format('ANALYZE r4.%I', p_table);
END;
$fn$ LANGUAGE plpgsql;
--;;
SELECT r4.promote_content_column('condition');
--;;
SELECT r4.promote_content_column('encounter');
--;;
SELECT r4.promote_content_column('procedure');
