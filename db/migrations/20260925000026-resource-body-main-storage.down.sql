-- SPDX-FileCopyrightText: © 2026 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
DO $do$
DECLARE
    t record;
BEGIN
    FOR t IN
        SELECT c.table_schema AS s, c.table_name AS n
          FROM information_schema.columns c
          JOIN information_schema.tables tb
            ON tb.table_schema = c.table_schema
           AND tb.table_name = c.table_name
           AND tb.table_type = 'BASE TABLE'
         WHERE c.column_name = 'j'
           AND c.data_type = 'jsonb'
    LOOP
        EXECUTE format('ALTER TABLE %I.%I ALTER COLUMN j SET STORAGE EXTENDED',
                       t.s, t.n);
    END LOOP;
END;
$do$;
