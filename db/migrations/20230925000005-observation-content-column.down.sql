DROP INDEX IF EXISTS r4.observation_content_trgm;
--;;
ALTER TABLE r4.observation DROP COLUMN IF EXISTS content_text;
--;;
-- back to the expression index the auto-indexer would have built
CREATE INDEX observation_content_trgm ON r4.observation USING gin (
    (jsonb_path_query_array(j, '$.** ? (@.type() == "string")')::text)
    gin_trgm_ops);
