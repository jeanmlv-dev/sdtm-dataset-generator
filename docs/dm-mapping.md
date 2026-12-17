# SDTM DM Mapping Specification

## Overview

This document describes the mapping of synthetic raw clinical
demographics into an SDTM-like Demographics (DM) dataset.

| Attribute | Value |
|---|---|
| Study ID | Supplied by caller (e.g. STUDY001) |
| Domain | DM |
| Source dataset | raw_dm.csv |
| Target dataset | dm.csv |
| Record structure | One record per subject |
| Data source | Synthetic clinical trial data |
| Implementation | R / sdtmgenerator |

## Variable Mapping

| Target Variable | Source | Type | Mapping Rule |
|---|---|---|---|
| STUDYID | Pipeline parameter | Character | Assigned from study_id |
| DOMAIN | Constant | Character | DM |
| USUBJID | study_id, site_id, subject_id | Character | Concatenate with hyphens |
| SUBJID | subject_id | Character | Direct mapping |
| SITEID | site_id | Character | Direct mapping |
| RFSTDTC | rfstdtc | Character | Valid YYYY-MM-DD date or missing |
| AGE | age | Numeric | Direct numeric mapping |
| AGEU | Constant | Character | YEARS |
| SEX | sex | Character | Trim and convert to uppercase |
| ARMCD | arm | Character | Placebo = PBO; Active = ACT |
| ARM | arm | Character | Trim source treatment description |

## Study-Specific Treatment Mapping

| Raw Treatment | ARMCD | ARM |
|---|---|---|
| Placebo | PBO | Placebo |
| Active | ACT | Active |

## Data Quality Rules

- Required source columns must be present.
- The source dataset must contain at least one record.
- Source `subject_id` must be unique across the entire study, even across different sites.
- Subject and site identifiers must not be missing or empty.
- Leading zeros in identifiers must be preserved.
- Age must be numeric, finite and non-negative when present.
- SEX must contain M, F, or U.
- Treatment descriptions must exist in the study-specific mapping.
- RFSTDTC must contain a valid YYYY-MM-DD date or be missing.
- The target dataset must contain all implemented DM variables.
- USUBJID must be unique.
- Raw and target record counts must match.

## Traceability Example

Source record:

subject_id = 001
site_id = 101
age = 35
sex = M
arm = Placebo
rfstdtc = 2026-01-01

Generated record:

STUDYID = STUDY001
DOMAIN = DM
USUBJID = STUDY001-101-001
SUBJID = 001
SITEID = 101
RFSTDTC = 2026-01-01
AGE = 35
AGEU = YEARS
SEX = M
ARMCD = PBO
ARM = Placebo


## Generator interface and metadata behavior

`generate_dm(raw_data, study_id, mapping_path = NULL)` returns a tibble with the 11 variables listed above, in the listed order. Required source columns are `subject_id`, `site_id`, `age`, `sex`, `arm`, and `rfstdtc`. The study identifier must be a non-blank character scalar. SEX is trimmed and uppercased before validation; only M, F and U are accepted. Treatment values are trimmed and matched case-sensitively. Missing age and reference dates are permitted; blank reference date strings are not accepted.

Metadata mode filters rules to DM and requires all 11 canonical targets. It uses the `sex` and `arm` dictionaries, then explicitly reconstructs all canonical output variables from validated source values and study configuration. Consequently, metadata cannot independently override these final DM values. The metadata branch calls `validate_dm()` before returning; the legacy branch returns directly after source checks and construction. The unified pipeline performs separate structural validation.


## Integration and execution

The generator supports legacy mapping (`mapping_path = NULL`) and metadata-driven mapping using the corresponding CSV under `inst/mappings/`. The mapping engine reads, validates and applies declarative rules; domain-specific derivations remain in the generator.

For package-installed resources, use `system.file("mappings", "dm_mapping.csv", package = "sdtmgenerator", mustWork = TRUE)`. When reading source CSVs, explicitly preserve identifier columns as character to avoid losing leading zeros. For LB, `lab_id` must also be character; for AE, preserve `event_id` as character for deterministic ordering.

The unified pipeline performs structural validation and, when enabled and eligible, clinical quality assessment. Export is a separate operation; the dataset is written to `outputs/<study_id>/<run_id>/datasets/dm.csv` when dataset export is enabled. Reports are written under `reports/` when available and enabled.

See [Metadata-Driven Mapping Engine](metadata-mapping-engine.md), [Multi-Domain Pipeline](multi-domain-pipeline.md), [Clinical Data Quality](clinical-data-quality.md), and [Automated Reporting](automated-reporting.md).

## Scope and Limitations

This implementation covers a subset of SDTM DM variables
for educational and portfolio purposes.

It does not establish full CDISC SDTM compliance or
regulatory submission readiness.

Additional SDTM variables, controlled terminology,
study metadata, additional cross-domain consistency checks,
and formal conformance validation will be addressed
in future versions.

All input data are synthetic and do not contain
real patient information.
