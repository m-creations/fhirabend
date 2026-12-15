-- SPDX-FileCopyrightText: © 2024 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
ALTER TABLE r4.term_uri ADD COLUMN version text NOT NULL DEFAULT '';
--;;
ALTER TABLE r4.term_uri ADD COLUMN status text;
--;;
UPDATE r4.term_uri u
   SET version = COALESCE(cs.j->>'version', ''),
       status  = cs.j->>'status'
  FROM r4.codesystem cs
 WHERE cs.j->>'url' = u.uri;
--;;
ALTER TABLE r4.term_uri DROP CONSTRAINT uri_uri_key;
--;;
ALTER TABLE r4.term_uri ADD CONSTRAINT term_uri_uri_version_key
  UNIQUE (uri, version);
--;;
DO $$
DECLARE
  t text;
  dup record;
  msg text := '';
BEGIN
  FOR t IN
    SELECT tablename FROM pg_tables
    WHERE schemaname = 'r4'
      AND tablename IN
        ('activitydefinition','capabilitystatement',
         'chargeitemdefinition','codesystem','compartmentdefinition',
         'conceptmap','eventdefinition','evidence','evidencereport',
         'evidencevariable','examplescenario','graphdefinition',
         'implementationguide','library','measure','messagedefinition',
         'namingsystem','observationdefinition','operationdefinition',
         'plandefinition','questionnaire','searchparameter',
         'specimendefinition','structuredefinition','structuremap',
         'subscriptiontopic','terminologycapabilities','testscript',
         'valueset')
  LOOP
    FOR dup IN EXECUTE format(
      'SELECT j->>''url'' AS url, COALESCE(j->>''version'','''') AS v,
              count(*) AS n
       FROM r4.%I WHERE j->>''url'' IS NOT NULL
       GROUP BY 1, 2 HAVING count(*) > 1', t)
    LOOP
      msg := msg || format('%s: %s|%s (%s rows); ', t, dup.url, dup.v, dup.n);
    END LOOP;
    IF msg <> '' THEN
      RAISE EXCEPTION 'duplicate canonical url|version, resolve by hand before migrating: %', msg;
    END IF;
    EXECUTE format(
      'CREATE UNIQUE INDEX %I ON r4.%I ((j->>''url''),
         (COALESCE(j->>''version'','''')))
       WHERE j->>''url'' IS NOT NULL', t || '_canonical_uniq', t);
  END LOOP;
END $$;
