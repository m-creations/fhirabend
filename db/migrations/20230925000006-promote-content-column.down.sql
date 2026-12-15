-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
SELECT r4.demote_content_column('condition');
--;;
SELECT r4.demote_content_column('encounter');
--;;
SELECT r4.demote_content_column('procedure');
--;;
DROP FUNCTION IF EXISTS r4.promote_content_column(text);
--;;
DROP FUNCTION IF EXISTS r4.demote_content_column(text);
