-- SPDX-FileCopyrightText: © 2024 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
DO $$
DECLARE
  idx record;
BEGIN
  FOR idx IN
    SELECT indexname FROM pg_indexes
    WHERE schemaname = 'r4' AND indexname LIKE '%_canonical_uniq'
  LOOP
    EXECUTE format('DROP INDEX r4.%I', idx.indexname);
  END LOOP;
END $$;
--;;
ALTER TABLE r4.term_uri DROP CONSTRAINT term_uri_uri_version_key;
--;;
-- keep one row per uri (the newest by id); drop the losing rows'
-- concepts first (FK)
DELETE FROM r4.term_concept c
 WHERE c.system_id IN (SELECT u.id FROM r4.term_uri u
                       JOIN r4.term_uri v
                         ON u.uri = v.uri AND u.id < v.id);
--;;
DELETE FROM r4.term_uri u USING r4.term_uri v
 WHERE u.uri = v.uri AND u.id < v.id;
--;;
ALTER TABLE r4.term_uri ADD CONSTRAINT uri_uri_key UNIQUE (uri);
--;;
ALTER TABLE r4.term_uri DROP COLUMN version;
--;;
ALTER TABLE r4.term_uri DROP COLUMN status;
