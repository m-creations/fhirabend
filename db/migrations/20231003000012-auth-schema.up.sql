-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE SCHEMA auth;
--;;
CREATE TABLE auth.role (
    name   text  PRIMARY KEY,
    grants jsonb NOT NULL
);
--;;
CREATE TABLE auth.token (
    token text   PRIMARY KEY,
    roles text[] NOT NULL
);
