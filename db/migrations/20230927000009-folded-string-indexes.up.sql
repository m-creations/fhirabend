-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
DROP INDEX IF EXISTS r4.patient_name_trgm;
--;;
CREATE INDEX patient_name_trgm ON r4.patient USING gin (
    (r4.f_unaccent(jsonb_path_query_array(j, '$.name.** ? (@.type() == "string")')::text))
    gin_trgm_ops);
--;;
DROP INDEX IF EXISTS r4.patient_address_trgm;
--;;
CREATE INDEX patient_address_trgm ON r4.patient USING gin (
    (r4.f_unaccent(jsonb_path_query_array(j, '$.address.** ? (@.type() == "string")')::text))
    gin_trgm_ops);
--;;
ANALYZE r4.patient;
