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

DEFAULT_SCOPES = """
    launch/patient
    openid
    fhirUser
    offline_access
    patient/Patient.rs
    patient/AllergyIntolerance.rs
    patient/CarePlan.rs
    patient/CareTeam.rs
    patient/Condition.rs
    patient/Coverage.rs
    patient/Device.rs
    patient/DiagnosticReport.rs
    patient/DocumentReference.rs
    patient/Encounter.rs
    patient/Endpoint.rs
    patient/Goal.rs
    patient/Immunization.rs
    patient/Location.rs
    patient/Media.rs
    patient/Medication.rs
    patient/MedicationDispense.rs
    patient/MedicationRequest.rs
    patient/Observation.rs
    patient/Organization.rs
    patient/Practitioner.rs
    patient/PractitionerRole.rs
    patient/Procedure.rs
    patient/Provenance.rs
    patient/QuestionnaireResponse.rs
    patient/RelatedPerson.rs
    patient/ServiceRequest.rs
    patient/Specimen.rs
    patient/Condition.rs?category=http://terminology.hl7.org/CodeSystem/condition-category|encounter-diagnosis
    patient/Condition.rs?category=http://hl7.org/fhir/us/core/CodeSystem/condition-category|health-concern
    patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|laboratory
    patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|social-history
    patient/Condition.rs?category=http://terminology.hl7.org/CodeSystem/condition-category|problem-list-item
    patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|vital-signs
    patient/Observation.rs?category=http://terminology.hl7.org/CodeSystem/observation-category|survey
    patient/Observation.rs?category=http://hl7.org/fhir/us/core/CodeSystem/us-core-category|sdoh
"""
SYSTEM_ROLE = "conformance-system"
SYSTEM_GRANTS = ('[{"type":"*","ops":["system","create","read","update",'
                 '"delete","search","history"]}]')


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
    bulk_client_id = os.environ.get("BULK_CLIENT_ID", "inferno-bulk")
    system_token = os.environ.get("SYSTEM_TOKEN", "conformance-system")
    scopes = os.environ.get("SCOPES", DEFAULT_SCOPES).split()

    # The SQL below is built by interpolation, so the values that reach
    # it are checked.
    for name, value in (("tenant", args.tenant),
                        ("INFERNO_USERNAME", username),
                        ("SYSTEM_TOKEN", system_token)):
        if not re.fullmatch(r"[A-Za-z0-9._@-]{1,64}", value):
            raise SystemExit(
                "{} must match [A-Za-z0-9._@-]{{1,64}}, got {!r}".format(
                    name, value))
    if not re.fullmatch(r"[A-Za-z0-9-]{1,64}", args.patient_id):
        raise SystemExit(
            "--patient-id must be a FHIR id, got {!r}".format(args.patient_id))

    # Inferno's redirect URIs carry a suite id: smart_stu2 for the
    # SMART suite, smart for the US Core suite's launches.
    here = os.path.dirname(os.path.abspath(__file__))
    with open(os.path.join(here, "fixtures", "inferno-bulk-jwks.json")) as handle:
        bulk_jwks = json.load(handle)
    ours = [{
        "id": client_id,
        "redirectUris": [f"{args.base_url}/custom/smart_stu2/redirect",
                         f"{args.base_url}/custom/smart_stu2/launch",
                         f"{args.base_url}/custom/smart/redirect",
                         f"{args.base_url}/custom/smart/launch"],
        "scopes": scopes,
        # Public: SMART's browser-based launch, protected by PKCE.
        "confidential": False,
    }, {
        "id": bulk_client_id,
        "redirectUris": [],
        "scopes": ["system/*.read"],
        "confidential": True,
        "grantTypes": ["client_credentials"],
        "jwks": bulk_jwks,
    }]

    os.makedirs(args.tenant_dir, exist_ok=True)
    path = os.path.join(args.tenant_dir, "clients.json")
    existing = []
    if os.path.exists(path):
        with open(path) as handle:
            existing = [c for c in json.load(handle)
                        if c.get("id") not in (client_id, bulk_client_id)]
    with open(path, "w") as out:
        json.dump(existing + ours, out, indent=2)
        out.write("\n")

    # The role with the system operation, and the static token that
    # carries it: bulk export is a system endpoint.
    print(
        "INSERT INTO auth.role (tenant, name, grants) VALUES "
        f"('{args.tenant}', '{SYSTEM_ROLE}', '{SYSTEM_GRANTS}'::jsonb) "
        "ON CONFLICT (tenant, name) DO UPDATE SET grants = EXCLUDED.grants;"
    )
    print(
        "INSERT INTO auth.token (tenant, token, roles) VALUES "
        f"('{args.tenant}', '{system_token}', '{{{SYSTEM_ROLE}}}') "
        "ON CONFLICT (tenant, token) DO UPDATE SET roles = EXCLUDED.roles;"
    )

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
