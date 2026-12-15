-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
ALTER SEQUENCE term.uri_id_seq AS smallint MAXVALUE 32767;
--;;
ALTER TABLE term.uri ALTER COLUMN id TYPE smallint;
--;;
ALTER TABLE term.concept ALTER COLUMN system_id TYPE smallint;
