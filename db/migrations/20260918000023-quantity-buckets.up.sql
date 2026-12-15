-- SPDX-FileCopyrightText: © 2026 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE FUNCTION fhirabend.fhir_quantity_buckets(vals jsonb) RETURNS bigint[]
AS $fn$
DECLARE
    -- the bucket every unreadable and every over-wide element answers
    -- with; the compiler puts it in every search array
    sentinel CONSTANT bigint := -9223372036854775808;
    cap      CONSTANT numeric := 1024;
    e   jsonb;
    r   numrange;
    lo  numeric;
    hi  numeric;
    b   bigint;
    out bigint[] := ARRAY[]::bigint[];
BEGIN
    IF jsonb_typeof(vals) <> 'array' THEN
        RETURN NULL;
    END IF;
    FOR e IN SELECT value FROM jsonb_array_elements(vals) LOOP
        r := fhirabend.fhir_quantity_range(e);
        CONTINUE WHEN r IS NULL;
        IF e ? 'value' THEN
            -- a Quantity: the midpoint of its interval is the value itself
            lo := floor((lower(r) + upper(r)) / 2);
            hi := lo;
        ELSE
            lo := floor(lower(r));
            hi := floor(upper(r));
        END IF;
        IF lo IS NULL OR hi IS NULL
           OR lo < -9223372036854775807 OR hi > 9223372036854775806
           OR hi - lo > cap THEN
            out := out || sentinel;
        ELSE
            FOR b IN lo::bigint..hi::bigint LOOP
                out := out || b;
            END LOOP;
        END IF;
    END LOOP;
    IF cardinality(out) = 0 THEN
        RETURN NULL;
    END IF;
    RETURN out;
END;
$fn$ LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE COST 10000;
