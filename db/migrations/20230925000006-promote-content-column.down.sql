SELECT r4.demote_content_column('condition');
--;;
SELECT r4.demote_content_column('encounter');
--;;
SELECT r4.demote_content_column('procedure');
--;;
DROP FUNCTION IF EXISTS r4.promote_content_column(text);
--;;
DROP FUNCTION IF EXISTS r4.demote_content_column(text);
