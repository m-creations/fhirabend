-- SPDX-FileCopyrightText: © 2026 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE FUNCTION fhirabend.fhir_quantity_span(vals jsonb) RETURNS numrange
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE COST 20000 AS $fn$
SELECT range_merge(range_agg(r))
  FROM (SELECT fhirabend.fhir_quantity_range(e.value) AS r
          FROM jsonb_array_elements(
                 CASE WHEN jsonb_typeof(vals) = 'array'
                      THEN vals ELSE '[]'::jsonb END) AS e) s;
$fn$;
