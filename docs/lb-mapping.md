# Laboratory Test Results (LB) Mapping

## Overview

This document describes the mapping of synthetic raw laboratory
data into an SDTM-like LB dataset.

The implementation is intended for educational and demonstration
purposes and does not establish full CDISC SDTM compliance.

## Source

- File: `inst/extdata/raw_lb.csv`
- Reference domain: DM
- Grain: One record per source laboratory measurement (repeated tests within a visit are not inherently rejected)

## Variable Mapping

| Target | Source / Derivation |
|---|---|
| STUDYID | Derived from DM |
| DOMAIN | Constant "LB" |
| USUBJID | Matched against DM using site_id and subject_id |
| LBSEQ | Sequential record number within each subject |
| LBTESTCD | Mapped from lab_test |
| LBTEST | Descriptive laboratory test name |
| LBCAT | Laboratory category from test dictionary |
| LBSPEC | Specimen type from test dictionary |
| VISIT | Visit name |
| VISITNUM | Numeric visit identifier |
| LBORRES | Original result as character |
| LBORRESU | Original measurement unit |
| LBSTRESC | Standardized result as character |
| LBSTRESN | Standardized numeric result |
| LBSTRESU | Standardized measurement unit |
| LBORNRLO | Original reference range lower limit |
| LBORNRHI | Original reference range upper limit |
| LBSTNRLO | Standardized lower reference limit; equal to numeric LBORNRLO |
| LBSTNRHI | Standardized upper reference limit; equal to numeric LBORNRHI |
| LBNRIND | Normal range indicator |
| LBDTC | Collection date in ISO 8601 format |
| LBDY | Study day derived from DM.RFSTDTC |

## Normal Range Indicator

For numeric results with valid reference limits:

- LOW: Result below the lower limit
- NORMAL: Result within the reference range
- HIGH: Result above the upper limit

The implementation uses reference limits supplied in the
synthetic source data.

## Referential Integrity

Every LB subject must exist in DM.

The combination of USUBJID and LBSEQ must be unique.

## Study Day

Study days are derived relative to DM.RFSTDTC.

- On or after the reference date: difference + 1
- Before the reference date: difference
- Missing reference date: missing study day

## Generator interface and input requirements

`generate_lb(raw_data, dm, mapping_path = NULL)` returns a data frame with 22 variables. DM must be validated and contain exactly one study. The source must be a non-empty data frame with these columns: `subject_id`, `site_id`, `lab_id`, `lab_test`, `result`, `unit`, `lower_limit`, `upper_limit`, `collection_date`, `visit`, `visitnum`.

Subject/site identifiers, lab_id, lab_test, unit and visit must be non-blank character columns. `lab_id` must be globally unique within the input. Visit numbers must be finite non-negative numeric values. Results and both reference limits must be finite numeric values or numeric text; missing values are rejected. Lower limits cannot exceed upper limits. Collection dates must be complete, non-missing YYYY-MM-DD dates (character or Date input).

## Supported laboratory terminology

| LBTESTCD | LBTEST | LBCAT | LBSPEC | LBSTRESU |
|---|---|---|---|---|
| HGB | Hemoglobin | HEMATOLOGY | BLOOD | g/dL |
| WBC | Leukocytes | HEMATOLOGY | BLOOD | 10^9/L |
| PLAT | Platelets | HEMATOLOGY | BLOOD | 10^9/L |
| CREAT | Creatinine | CHEMISTRY | SERUM | mg/dL |
| ALT | Alanine Aminotransferase | CHEMISTRY | SERUM | U/L |
| CRP | C-Reactive Protein | CHEMISTRY | SERUM | mg/L |

Source test codes and units must match the dictionary exactly. No unit conversion is implemented: original and standardized units coincide. Standardized results and limits are numeric conversions of mapped original values. Values equal to either reference limit are NORMAL. These synthetic ranges and specimen assignments are not clinical recommendations.

## Metadata behavior and sequencing

Metadata mode requires exactly these LB targets: `STUDYID`, `DOMAIN`, `LBTESTCD`, `LBTEST`, `LBCAT`, `LBSPEC`, `VISIT`, `VISITNUM`, `LBORRES`, `LBORRESU`, `LBORNRLO`, `LBORNRHI`, `LBDTC`. Dictionaries are `lb_test`, `lb_category`, and `lb_specimen`. Mapped terminology, units, numeric values, ranges, dates, study/domain identifiers and record counts are validated. Unlike VS, the LB generator derives standardized values from the mapped clinical fields rather than requiring all of them to equal the original source values.

`USUBJID`, `LBSEQ`, `LBSTRESC`, `LBSTRESN`, `LBSTRESU`, `LBSTNRLO`, `LBSTNRHI`, `LBNRIND`, and `LBDY` are programmatically derived. Final records are sorted by USUBJID, VISITNUM, LBTESTCD and source lab_id; LBSEQ starts at one within each subject. Record counts, subject linkage and uniqueness of `USUBJID + LBSEQ` are checked before return.


## Integration and execution

The generator supports legacy mapping (`mapping_path = NULL`) and metadata-driven mapping using the corresponding CSV under `inst/mappings/`. The mapping engine reads, validates and applies declarative rules; domain-specific derivations remain in the generator.

For package-installed resources, use `system.file("mappings", "lb_mapping.csv", package = "sdtmgenerator", mustWork = TRUE)`. When reading source CSVs, explicitly preserve identifier columns as character to avoid losing leading zeros. For LB, `lab_id` must also be character; for AE, preserve `event_id` as character for deterministic ordering.

The unified pipeline performs structural validation and, when enabled and eligible, clinical quality assessment. Export is a separate operation; the dataset is written to `outputs/<study_id>/<run_id>/datasets/lb.csv` when dataset export is enabled. Reports are written under `reports/` when available and enabled.

See [Metadata-Driven Mapping Engine](metadata-mapping-engine.md), [Multi-Domain Pipeline](multi-domain-pipeline.md), [Clinical Data Quality](clinical-data-quality.md), and [Automated Reporting](automated-reporting.md).

## Scope

The implementation supports six synthetic laboratory tests
with predefined units and numeric results.

It does not implement official laboratory coding, all possible
unit conversions, or full CDISC SDTM compliance.
