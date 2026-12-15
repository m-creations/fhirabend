#!/usr/bin/env python3
# SPDX-FileCopyrightText: © 2025 m-creations GmbH
# SPDX-License-Identifier: AGPL-3.0-or-later

import argparse
import base64
import hashlib
import json
import os
import re
import secrets

ITERATIONS = 600_000
SALT_LENGTH = 16
KEY_LENGTH = 32


def b64url(data):
    return base64.urlsafe_b64encode(data).decode().rstrip("=")


def hash_password(password):
    salt = secrets.token_bytes(SALT_LENGTH)
    key = hashlib.pbkdf2_hmac("sha256", password.encode(), salt,
                              ITERATIONS, KEY_LENGTH)
    return f"pbkdf2-sha256${ITERATIONS}${b64url(salt)}${b64url(key)}"


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--tenant-dir", required=True)
    parser.add_argument("--tenant", default=os.environ.get("TENANT", "r4"))
    parser.add_argument("--callback", default=os.environ["CALLBACK"])
    args = parser.parse_args()

    # The SQL below is built by interpolation, so the two values that
    # reach it are checked.
    for name, value in (("tenant", args.tenant),
                        ("OIDF_USERNAME", os.environ["OIDF_USERNAME"])):
        if not re.fullmatch(r"[A-Za-z0-9._@-]{1,64}", value):
            raise SystemExit(
                "{} must match [A-Za-z0-9._@-]{{1,64}}, got {!r}".format(
                    name, value))

    clients = [
        {
            "id": os.environ["CLIENT_ID"],
            "redirectUris": [args.callback],
            "scopes": ["openid", "fhirUser", "offline_access"],
            "confidential": True,
            # The basic certification plan sends no code challenge; only these
            # two clients are registered without PKCE.
            "requirePkce": False,
            "secretHash": hash_password(os.environ["CLIENT_SECRET"]),
        },
        {
            "id": os.environ["CLIENT2_ID"],
            "redirectUris": [args.callback],
            "scopes": ["openid", "fhirUser", "offline_access"],
            "confidential": True,
            "requirePkce": False,
            "secretHash": hash_password(os.environ["CLIENT2_SECRET"]),
        },
    ]

    os.makedirs(args.tenant_dir, exist_ok=True)
    path = os.path.join(args.tenant_dir, "clients.json")
    with open(path, "w") as out:
        json.dump(clients, out, indent=2)
        out.write("\n")

    account = hash_password(os.environ["OIDF_PASSWORD"])
    print(
        "INSERT INTO auth.user (tenant, username, password_hash, "
        "default_scope, roles) VALUES "
        f"('{args.tenant}', '{os.environ['OIDF_USERNAME']}', '{account}', "
        "'openid fhirUser offline_access', '{}') "
        "ON CONFLICT (tenant, username) DO UPDATE SET "
        "password_hash = EXCLUDED.password_hash, active = true;"
    )


if __name__ == "__main__":
    main()
