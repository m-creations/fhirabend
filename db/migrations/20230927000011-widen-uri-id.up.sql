-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
ALTER TABLE term.concept ALTER COLUMN system_id TYPE integer;
--;;
ALTER TABLE term.uri ALTER COLUMN id TYPE integer;
--;;
ALTER SEQUENCE term.uri_id_seq AS integer MAXVALUE 2147483647;
