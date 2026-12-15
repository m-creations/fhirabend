-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE SCHEMA term;
--;;
CREATE TABLE term.uri (
    id smallserial PRIMARY KEY,
    uri text NOT NULL UNIQUE,
    name text
);
--;;
CREATE TABLE term.concept (
    system_id smallint NOT NULL REFERENCES term.uri(id),
    code text NOT NULL,
    display text,
    parent_code text,
    PRIMARY KEY (system_id, code)
);
