DROP INDEX IF EXISTS r4.observation_content_tsv;
--;;
CREATE INDEX observation_content_tsv ON r4.observation
    USING gin (to_tsvector('english', content_text));
--;;
DROP TEXT SEARCH CONFIGURATION IF EXISTS r4.fhir;
