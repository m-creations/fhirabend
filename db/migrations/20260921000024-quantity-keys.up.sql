-- SPDX-FileCopyrightText: © 2026 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE FUNCTION fhirabend.fhir_quantity_keys(vals jsonb) RETURNS bigint[]
AS $fn$
DECLARE
    -- the class keys: below zero, ten thousand and above, and "not
    -- reducible to the ladder", which every search array carries
    k_neg      CONSTANT bigint := 4;
    k_big      CONSTANT bigint := 5;
    k_sentinel CONSTANT bigint := 6;
    cap        CONSTANT bigint := 1024;
    lim        CONSTANT numeric := 1e15;
    top        CONSTANT numeric := 10000;
    e   jsonb;
    r   numrange;
    lo  numeric;
    hi  numeric;
    lvl int;
    p   numeric;
    lb  bigint;
    ub  bigint;
    b   bigint;
    out bigint[] := ARRAY[]::bigint[];
BEGIN
    FOR e IN SELECT value FROM jsonb_array_elements(
                 CASE jsonb_typeof(vals)
                   WHEN 'array'  THEN vals
                   WHEN 'object' THEN jsonb_build_array(vals)
                   ELSE '[]'::jsonb
                 END) LOOP
        r := fhirabend.fhir_quantity_range(e);
        CONTINUE WHEN r IS NULL;
        lo := lower(r);
        hi := upper(r);
        IF lo IS NULL OR hi IS NULL OR lo < -lim OR hi > lim THEN
            out := out || k_sentinel;
            CONTINUE;
        END IF;
        IF lo < 0   THEN out := out || k_neg; END IF;
        IF hi > top THEN out := out || k_big; END IF;
        FOR lvl IN 0..3 LOOP
            p  := 10::numeric ^ lvl;
            lb := floor(lo / p);
            -- the interval is half-open, so the last block is the one
            -- holding the values just below its upper bound
            ub := ceil(hi / p) - 1;
            IF ub - lb > cap THEN
                out := out || k_sentinel;
            ELSE
                FOR b IN lb..ub LOOP
                    out := out || (b * 8 + lvl);
                END LOOP;
            END IF;
        END LOOP;
    END LOOP;
    IF cardinality(out) = 0 THEN
        RETURN NULL;
    END IF;
    RETURN out;
END;
$fn$ LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE COST 50000;
