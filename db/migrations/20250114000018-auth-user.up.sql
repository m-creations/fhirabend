-- SPDX-FileCopyrightText: © 2025 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE TABLE auth.user (
    tenant         text NOT NULL,
    username       text NOT NULL,
    -- as produced by cl-sesame: algorithm and parameters are named in
    -- the value itself
    password_hash  text NOT NULL,
    -- the clinical identity this account acts as; both may be null, and
    -- both are plain ids, since the resource tables are per-tenant
    patient_id     uuid,
    practitioner_id uuid,
    default_scope  text,
    roles          text[] NOT NULL DEFAULT '{}',
    -- deactivation is a flag, so the account's audit trail is kept
    active         boolean NOT NULL DEFAULT true,
    PRIMARY KEY (tenant, username)
);
