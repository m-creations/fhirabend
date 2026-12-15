-- SPDX-FileCopyrightText: © 2026 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE FUNCTION fhirabend.fhir_number_bounds(s text) RETURNS numrange AS $fn$
DECLARE
    v    numeric;
    half numeric;
BEGIN
    v := s::numeric;
    half := 0.5 * (10::numeric ^ (-scale(v)));
    RETURN numrange(v - half, v + half, '[)');
EXCEPTION WHEN others THEN
    RETURN NULL;
END;
$fn$ LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE;

--;;
CREATE FUNCTION fhirabend.fhir_quantity_range(v jsonb) RETURNS numrange AS $fn$
DECLARE
    lo numrange;
    hi numrange;
BEGIN
    IF jsonb_typeof(v) <> 'object' THEN
        RETURN NULL;
    END IF;
    IF v ? 'value' THEN
        RETURN fhirabend.fhir_number_bounds(v->>'value');
    END IF;
    lo := fhirabend.fhir_number_bounds(v->'low'->>'value');
    hi := fhirabend.fhir_number_bounds(v->'high'->>'value');
    IF lo IS NULL AND hi IS NULL THEN
        RETURN NULL;
    END IF;
    IF lo IS NOT NULL AND hi IS NOT NULL AND lower(lo) >= upper(hi) THEN
        RETURN NULL;
    END IF;
    RETURN numrange(lower(lo), upper(hi), '[)');
END;
$fn$ LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE;

--;;
CREATE FUNCTION fhirabend.fhir_number_window(s text, p text) RETURNS numrange
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE AS $fn$
SELECT CASE
         WHEN r IS NULL THEN NULL
         WHEN p = 'gt'  THEN numrange(upper(r), NULL)
         WHEN p = 'lt'  THEN numrange(NULL, lower(r))
         ELSE r
       END
  FROM fhirabend.fhir_number_bounds(s) AS r;
$fn$;
