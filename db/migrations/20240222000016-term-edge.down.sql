-- SPDX-FileCopyrightText: © 2024 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
ALTER TABLE r4.term_concept ADD COLUMN parent_code text;
--;;
UPDATE r4.term_concept c
   SET parent_code = e.parent_code
  FROM (SELECT DISTINCT ON (system_id, child_code)
               system_id, child_code, parent_code
          FROM r4.term_edge
         ORDER BY system_id, child_code, parent_code) e
 WHERE c.system_id = e.system_id
   AND c.code = e.child_code;
--;;
DROP TABLE r4.term_edge;
