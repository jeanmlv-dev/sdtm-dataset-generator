# VS Domain — Mapping Specification

## Overview

The Vital Signs (VS) module transforms synthetic raw clinical
measurements into an SDTM-like findings dataset.

The implementation demonstrates explicit mapping, unit
standardization, subject linkage, and study-day derivation.

It does not establish full CDISC SDTM compliance.

## Input Data

Source: `inst/extdata/raw_vs.csv`

Required columns:

- subject_id
- site_id
- visit
- visitnum
- test_code
- result
- unit
- assessment_date

## Mapping Rules

| SDTM Variable | Source / Derivation |
|---|---|
| STUDYID | DM.STUDYID |
| DOMAIN | Constant "VS" |
| USUBJID | Linked to DM using SITEID and SUBJID |
| VSSEQ | Sequential record number per subject |
| VSTESTCD | test_code |
| VSTEST | Controlled test description |
| VISIT | visit |
| VISITNUM | visitnum |
| VSORRES | Original measurement represented as character |
| VSORRESU | Original unit |
| VSSTRESC | Standardized result represented as character |
| VSSTRESN | Standardized numeric result |
| VSSTRESU | Standardized unit |
| VSDTC | assessment_date |
| VSSTDY | Study day relative to DM.RFSTDTC |

## Supported Tests

| Test Code | Test Name | Standard Unit |
|---|---|---|
| SYSBP | Systolic Blood Pressure | mmHg |
| DIABP | Diastolic Blood Pressure | mmHg |
| HR | Heart Rate | beats/min |
| TEMP | Temperature | C |
| WEIGHT | Weight | kg |
| HEIGHT | Height | cm |

## Unit Standardization

- SYSBP / DIABP: mmHg
- HR: beats/min
- TEMP: Celsius; Fahrenheit converted to Celsius
- WEIGHT: kg
- HEIGHT: cm

Temperature conversion:

C = (F - 32) * 5 / 9

## Study Day

For assessment dates on or after RFSTDTC:

VSSTDY = VSDTC - RFSTDTC + 1

For assessment dates before RFSTDTC:

VSSTDY = VSDTC - RFSTDTC

Study day zero is not used.

## Data Integrity

- Every VS subject must exist in DM.
- Subject and site identifiers must match DM.
- Test codes and units must be supported.
- Dates must be valid ISO 8601 calendar dates.
- Results must be finite numeric measurements.
- Duplicate source assessments are rejected.
- VSSEQ must be unique within each USUBJID.

## Generator interface and metadata behavior

`generate_vs(raw_data, dm, mapping_path = NULL)` returns a tibble with the 15 listed variables. Input must be a non-empty data frame. DM is validated before linkage. Subject/site identifiers, visit and unit are trimmed; test codes are trimmed and uppercased. Results and visit numbers must be finite, non-missing numeric values. Assessment dates are required. Duplicate source assessments are identified by `USUBJID + VISITNUM + VSTESTCD + VSDTC`.

Metadata mode requires one study and exactly these VS targets: `STUDYID`, `DOMAIN`, `VSTESTCD`, `VSTEST`, `VISIT`, `VISITNUM`, `VSORRES`, `VSORRESU`, `VSDTC`. The `vs_test` dictionary supplies test names. Mapped study/domain identifiers, test code, original result, unit, date and visit number must remain consistent with derivation inputs. `USUBJID`, `VSSEQ`, `VSSTRESC`, `VSSTRESN`, `VSSTRESU`, and `VSSTDY` remain programmatic. VSSTRESC uses ten significant digits; VSSTRESN retains the numeric standardized result. Missing reference dates yield missing study days.

Final ordering is USUBJID, VSDTC, VISITNUM, VSTESTCD. VSSEQ starts at one within each USUBJID. The generator checks record preservation and uniqueness of `STUDYID + USUBJID + VSSEQ`.


## Integration and execution

The generator supports legacy mapping (`mapping_path = NULL`) and metadata-driven mapping using the corresponding CSV under `inst/mappings/`. The mapping engine reads, validates and applies declarative rules; domain-specific derivations remain in the generator.

For package-installed resources, use `system.file("mappings", "vs_mapping.csv", package = "sdtmgenerator", mustWork = TRUE)`. When reading source CSVs, explicitly preserve identifier columns as character to avoid losing leading zeros. For LB, `lab_id` must also be character; for AE, preserve `event_id` as character for deterministic ordering.

The unified pipeline performs structural validation and, when enabled and eligible, clinical quality assessment. Export is a separate operation; the dataset is written to `outputs/<study_id>/<run_id>/datasets/vs.csv` when dataset export is enabled. Reports are written under `reports/` when available and enabled.

See [Metadata-Driven Mapping Engine](metadata-mapping-engine.md), [Multi-Domain Pipeline](multi-domain-pipeline.md), [Clinical Data Quality](clinical-data-quality.md), and [Automated Reporting](automated-reporting.md).

## Limitations

This is a synthetic educational implementation.

Test terminology and units are simplified and have not
been verified against an official CDISC controlled
terminology release.

The module does not implement complete SDTM metadata,
Define-XML, or regulatory conformance validation.
