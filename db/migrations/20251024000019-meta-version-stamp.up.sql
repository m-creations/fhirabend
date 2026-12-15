-- SPDX-FileCopyrightText: © 2025 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE FUNCTION fhirabend.stamp_meta() RETURNS trigger AS $fn$
BEGIN
    NEW.j := jsonb_set(
        NEW.j, '{meta}',
        COALESCE(NEW.j->'meta', '{}'::jsonb)
        || jsonb_build_object(
             'versionId', NEW.version::text,
             'lastUpdated', to_char(now() AT TIME ZONE 'utc',
                                    'YYYY-MM-DD"T"HH24:MI:SS.MS"Z"')));
    RETURN NEW;
END;
$fn$ LANGUAGE plpgsql;
--;;
DO $do$
DECLARE
    t  record;
    lu text;
BEGIN
    FOR t IN
        SELECT c.table_schema AS s, c.table_name AS n,
               bool_or(c.column_name = 'received') AS has_received
          FROM information_schema.columns c
          JOIN information_schema.tables tb
            ON tb.table_schema = c.table_schema
           AND tb.table_name = c.table_name
           AND tb.table_type = 'BASE TABLE'
         WHERE c.column_name IN ('j', 'version', 'received')
         GROUP BY c.table_schema, c.table_name
        HAVING bool_or(c.column_name = 'j' AND c.data_type = 'jsonb')
           AND bool_or(c.column_name = 'version'
                       AND c.data_type = 'integer')
    LOOP
        lu := CASE WHEN t.has_received
                   THEN $e$CASE WHEN j->'meta'->'lastUpdated' IS NULL
                                THEN jsonb_build_object('lastUpdated',
                                       to_char(received AT TIME ZONE 'utc',
                                               'YYYY-MM-DD"T"HH24:MI:SS.MS"Z"'))
                                ELSE '{}'::jsonb END$e$
                   ELSE $e$'{}'::jsonb$e$
              END;
        EXECUTE format($q$
            UPDATE %I.%I
               SET j = jsonb_set(j, '{meta}',
                         COALESCE(j->'meta', '{}'::jsonb)
                         || jsonb_build_object('versionId', version::text)
                         || %s)
             WHERE j->'meta'->>'versionId' IS DISTINCT FROM version::text
        $q$, t.s, t.n, lu);
        EXECUTE format(
            'CREATE TRIGGER stamp_meta BEFORE INSERT OR UPDATE ON %I.%I '
            'FOR EACH ROW EXECUTE FUNCTION fhirabend.stamp_meta()',
            t.s, t.n);
    END LOOP;
END;
$do$;
