CREATE EXTENSION IF NOT EXISTS pg_trgm;
--;;
CREATE INDEX patient_name_trgm ON r4.patient USING gin (
    (jsonb_path_query_array(j, '$.name.** ? (@.type() == "string")')::text)
    gin_trgm_ops);
--;;
CREATE INDEX patient_address_trgm ON r4.patient USING gin (
    (jsonb_path_query_array(j, '$.address.** ? (@.type() == "string")')::text)
    gin_trgm_ops);
