#!/usr/bin/env python3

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

DEFAULT_SCOPES = ("launch/patient openid fhirUser offline_access "
                  "patient/Patient.rs patient/Observation.rs")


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
    parser.add_argument("--patient-id", required=True,
                        help="a Patient the suite can read; the account is "
                             "bound to it and patient/ scopes resolve "
                             "against it")
    parser.add_argument("--base-url",
                        default=os.environ.get("INFERNO_BASE_URL",
                                               "http://localhost:4567"))
    args = parser.parse_args()

    username = os.environ.get("INFERNO_USERNAME", "inferno-user")
    password = os.environ.get("INFERNO_PASSWORD", "inferno-pw")
    client_id = os.environ.get("CLIENT_ID", "inferno")
    scopes = os.environ.get("SCOPES", DEFAULT_SCOPES).split()

    # The SQL below is built by interpolation, so the values that reach
    # it are checked.
    for name, value in (("tenant", args.tenant),
                        ("INFERNO_USERNAME", username)):
        if not re.fullmatch(r"[A-Za-z0-9._@-]{1,64}", value):
            raise SystemExit(
                "{} must match [A-Za-z0-9._@-]{{1,64}}, got {!r}".format(
                    name, value))
    if not re.fullmatch(r"[A-Za-z0-9-]{1,64}", args.patient_id):
        raise SystemExit(
            "--patient-id must be a FHIR id, got {!r}".format(args.patient_id))

    # Inferno's redirect URI carries the suite id.
    ours = {
        "id": client_id,
        "redirectUris": [f"{args.base_url}/custom/smart_stu2/redirect",
                         f"{args.base_url}/custom/smart_stu2/launch"],
        "scopes": scopes,
        # Public: SMART's browser-based launch, protected by PKCE.
        "confidential": False,
    }

    os.makedirs(args.tenant_dir, exist_ok=True)
    path = os.path.join(args.tenant_dir, "clients.json")
    existing = []
    if os.path.exists(path):
        with open(path) as handle:
            existing = [c for c in json.load(handle)
                        if c.get("id") != client_id]
    with open(path, "w") as out:
        json.dump(existing + [ours], out, indent=2)
        out.write("\n")

    # default_scope is the ceiling on what any token for this account
    # can carry.
    print(
        "INSERT INTO auth.user (tenant, username, password_hash, "
        "patient_id, default_scope, roles) VALUES "
        f"('{args.tenant}', '{username}', '{hash_password(password)}', "
        f"'{args.patient_id}'::uuid, '{' '.join(scopes)}', '{{}}') "
        "ON CONFLICT (tenant, username) DO UPDATE SET "
        "password_hash = EXCLUDED.password_hash, "
        "patient_id = EXCLUDED.patient_id, "
        "default_scope = EXCLUDED.default_scope, active = true;"
    )


if __name__ == "__main__":
    main()
