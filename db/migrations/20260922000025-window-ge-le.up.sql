-- SPDX-FileCopyrightText: © 2026 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE OR REPLACE FUNCTION fhirabend.fhir_date_window(s text, p text)
RETURNS tstzrange
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE AS $fn$
SELECT CASE
         WHEN r IS NULL THEN NULL
         WHEN p = 'gt'  THEN tstzrange(upper(r), NULL)
         WHEN p = 'lt'  THEN tstzrange(NULL, lower(r))
         WHEN p = 'ge'  THEN tstzrange(lower(r), NULL)
         WHEN p = 'le'  THEN tstzrange(NULL, upper(r))
         ELSE r
       END
  FROM fhirabend.fhir_date_bounds(s) AS r;
$fn$;
--;;
CREATE OR REPLACE FUNCTION fhirabend.fhir_number_window(s text, p text)
RETURNS numrange
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE AS $fn$
SELECT CASE
         WHEN r IS NULL THEN NULL
         WHEN p = 'gt'  THEN numrange(upper(r), NULL)
         WHEN p = 'lt'  THEN numrange(NULL, lower(r))
         WHEN p = 'ge'  THEN numrange(lower(r), NULL)
         WHEN p = 'le'  THEN numrange(NULL, upper(r))
         ELSE r
       END
  FROM fhirabend.fhir_number_bounds(s) AS r;
$fn$;
