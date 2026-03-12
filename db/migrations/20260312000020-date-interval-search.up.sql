CREATE FUNCTION fhirabend.fhir_date_bounds(s text) RETURNS tstzrange AS $fn$
DECLARE
    n    int := length(s);
    t    int := position('T' in s);
    body text;
    zone interval := INTERVAL '0';
    lo   timestamp;
    unit interval;
BEGIN
    IF t = 0 THEN
        CASE n
            WHEN 4  THEN body := s || '-01-01'; unit := INTERVAL '1 year';
            WHEN 7  THEN body := s || '-01';    unit := INTERVAL '1 month';
            WHEN 10 THEN body := s;             unit := INTERVAL '1 day';
            ELSE RETURN NULL;
        END CASE;
    ELSE
        IF right(s, 1) = 'Z' THEN
            body := left(s, -1);
        ELSIF n > 6 AND substr(s, n - 5, 1) IN ('+', '-') THEN
            zone := right(s, 6)::interval;
            body := left(s, -6);
        ELSE
            body := s;
        END IF;
        CASE length(body) - t
            WHEN 5 THEN unit := INTERVAL '1 minute';
            WHEN 8 THEN unit := INTERVAL '1 second';
            ELSE
                IF length(body) - t > 9 AND substr(body, t + 9, 1) = '.' THEN
                    unit := INTERVAL '1 microsecond';
                ELSE
                    RETURN NULL;
                END IF;
        END CASE;
    END IF;
    lo := body::timestamp;
    RETURN tstzrange(lo AT TIME ZONE zone,
                     (lo + unit) AT TIME ZONE zone, '[)');
EXCEPTION WHEN others THEN
    RETURN NULL;
END;
$fn$ LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE;

--;;
CREATE FUNCTION fhirabend.fhir_date_range(v jsonb) RETURNS tstzrange AS $fn$
DECLARE
    lo tstzrange;
    hi tstzrange;
BEGIN
    CASE jsonb_typeof(v)
        WHEN 'string' THEN
            RETURN fhirabend.fhir_date_bounds(v #>> '{}');
        WHEN 'object' THEN
            lo := fhirabend.fhir_date_bounds(v->>'start');
            hi := fhirabend.fhir_date_bounds(v->>'end');
            IF lo IS NULL AND hi IS NULL THEN
                RETURN NULL;
            END IF;
            IF lo IS NOT NULL AND hi IS NOT NULL
               AND lower(lo) >= upper(hi) THEN
                RETURN NULL;
            END IF;
            RETURN tstzrange(lower(lo), upper(hi), '[)');
        ELSE
            RETURN NULL;
    END CASE;
END;
$fn$ LANGUAGE plpgsql IMMUTABLE STRICT PARALLEL SAFE;

--;;
CREATE FUNCTION fhirabend.fhir_date_window(s text, p text) RETURNS tstzrange
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE AS $fn$
SELECT CASE
         WHEN r IS NULL THEN NULL
         WHEN p = 'gt'  THEN tstzrange(upper(r), NULL)
         WHEN p = 'ge'  THEN tstzrange(lower(r), NULL)
         WHEN p = 'lt'  THEN tstzrange(NULL, lower(r))
         WHEN p = 'le'  THEN tstzrange(NULL, upper(r))
         ELSE r
       END
  FROM fhirabend.fhir_date_bounds(s) AS r;
$fn$;
