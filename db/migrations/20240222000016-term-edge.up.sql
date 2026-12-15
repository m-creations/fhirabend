-- SPDX-FileCopyrightText: © 2024 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE TABLE r4.term_edge (
    system_id integer NOT NULL REFERENCES r4.term_uri(id),
    child_code text NOT NULL,
    parent_code text NOT NULL,
    PRIMARY KEY (system_id, child_code, parent_code)
);
--;;
INSERT INTO r4.term_edge (system_id, child_code, parent_code)
SELECT system_id, code, parent_code
  FROM r4.term_concept
 WHERE parent_code IS NOT NULL;
--;;
ALTER TABLE r4.term_concept DROP COLUMN parent_code;
