-- SPDX-FileCopyrightText: © 2026 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE FUNCTION fhirabend.fhir_quantity_lo(v jsonb) RETURNS numeric AS $fn$
DECLARE
    lim CONSTANT numeric := 1e15;
    r   numrange;
BEGIN
    IF jsonb_typeof(v) = 'array' THEN
        r := fhirabend.fhir_quantity_span(v);
    ELSE
        r := fhirabend.fhir_quantity_range(v);
    END IF;
    IF r IS NULL THEN
        RETURN NULL;
    END IF;
    -- an unbounded low is a value below every search window, not a
    -- missing one: NULL here would lose the row to `lo < $1`
    RETURN COALESCE(lower(r), -lim);
END;
$fn$ LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE COST 45000;
--;;
CREATE FUNCTION fhirabend.fhir_quantity_hi(v jsonb) RETURNS numeric AS $fn$
DECLARE
    lim CONSTANT numeric := 1e15;
    r   numrange;
BEGIN
    IF jsonb_typeof(v) = 'array' THEN
        r := fhirabend.fhir_quantity_span(v);
    ELSE
        r := fhirabend.fhir_quantity_range(v);
    END IF;
    IF r IS NULL THEN
        RETURN NULL;
    END IF;
    RETURN COALESCE(upper(r), lim);
END;
$fn$ LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE COST 45000;
