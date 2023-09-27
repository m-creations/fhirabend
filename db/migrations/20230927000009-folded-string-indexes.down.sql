DROP INDEX IF EXISTS r4.patient_name_trgm;
--;;
CREATE INDEX patient_name_trgm ON r4.patient USING gin (
    (jsonb_path_query_array(j, '$.name.** ? (@.type() == "string")')::text)
    gin_trgm_ops);
--;;
DROP INDEX IF EXISTS r4.patient_address_trgm;
--;;
CREATE INDEX patient_address_trgm ON r4.patient USING gin (
    (jsonb_path_query_array(j, '$.address.** ? (@.type() == "string")')::text)
    gin_trgm_ops);
