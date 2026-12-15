-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
ALTER EXTENSION binary_jsonb DROP FUNCTION binary_jsonb_out(jsonb);
--;;
DROP FUNCTION binary_jsonb_out(jsonb);
