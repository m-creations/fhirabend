-- SPDX-FileCopyrightText: © 2024 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later

CREATE TABLE r4.term_rel (
    system_id integer NOT NULL REFERENCES r4.term_uri(id),
    source_code text NOT NULL,
    type_code text NOT NULL,
    target_code text NOT NULL,
    rel_group integer NOT NULL DEFAULT 0,
    PRIMARY KEY (system_id, source_code, type_code, target_code,
                 rel_group)
);
--;;
CREATE TABLE r4.term_refset (
    system_id integer NOT NULL REFERENCES r4.term_uri(id),
    refset_code text NOT NULL,
    member_code text NOT NULL,
    PRIMARY KEY (system_id, refset_code, member_code)
);
