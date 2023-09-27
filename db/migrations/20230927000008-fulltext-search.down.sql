DROP INDEX IF EXISTS r4.observation_content_tsv;
--;;
CREATE INDEX observation_content_trgm ON r4.observation
    USING gin (content_text gin_trgm_ops);
--;;
DROP FUNCTION IF EXISTS r4.promote_content_fts(text);
--;;
DROP FUNCTION IF EXISTS r4.f_unaccent(text);
