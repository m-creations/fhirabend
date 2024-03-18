# FHIRPath conformance cases

Provenance: converted from the YAML test cases maintained in the
**fhirpath.js** project (HL7 / U.S. National Library of Medicine,
Lister Hill National Center for Biomedical Communications),
https://github.com/HL7/fhirpath.js — themselves derived from the
FHIRPath specification's published test battery (`tests-fhir-r4.xml`).

- Source repository: https://github.com/HL7/fhirpath.js
- Source paths: `test/cases/*.yaml`, `test/resources/r4/*.json`
- Source commit: `e1e4586a1f6d389be73ca68e85e83464c9024406`
- Converted: 2026-08-08, mechanically (`python3` + PyYAML:
  `yaml.safe_load` per file, nested `group` entries flattened,
  emitted as JSON with the top-level `subject` resource embedded).
  No test content was altered.
- Licence: BSD-style, see `LICENSE.md` in this directory (retained
  verbatim as the licence requires).

Consumed by `test/fhirpath.lisp` (`test-fhirpath-spec-cases`), which
carries the named skip list for cases exercising features FHIRAbend's
engine deliberately does not implement (ADR 20).
