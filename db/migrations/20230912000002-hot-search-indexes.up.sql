-- SPDX-FileCopyrightText: © 2023 m-creations GmbH
-- SPDX-License-Identifier: AGPL-3.0-or-later
CREATE INDEX patient_gender_gin ON r4.patient
    USING gin ((j->'gender') jsonb_path_ops);
--;;
CREATE INDEX patient_birthdate_c ON r4.patient
    (((j->>'birthDate') COLLATE "C"));
--;;
CREATE INDEX observation_code_gin ON r4.observation
    USING gin ((j->'code') jsonb_path_ops);
--;;
CREATE INDEX observation_effective_c ON r4.observation
    (((j->>'effectiveDateTime') COLLATE "C"));
--;;
CREATE INDEX observation_subject_ref ON r4.observation
    ((j->'subject'->>'reference'));
--;;
CREATE INDEX condition_code_gin ON r4."condition"
    USING gin ((j->'code') jsonb_path_ops);
--;;
CREATE INDEX condition_subject_ref ON r4."condition"
    ((j->'subject'->>'reference'));
--;;
CREATE INDEX procedure_code_gin ON r4."procedure"
    USING gin ((j->'code') jsonb_path_ops);
--;;
CREATE INDEX procedure_subject_ref ON r4."procedure"
    ((j->'subject'->>'reference'));
--;;
CREATE INDEX encounter_subject_ref ON r4.encounter
    ((j->'subject'->>'reference'));
--;;
CREATE INDEX medicationrequest_subject_ref ON r4.medicationrequest
    ((j->'subject'->>'reference'));
