# Clinical Data Quality Engine

## 1. Overview

The Clinical Data Quality Engine performs rule-based assessments of synthetic SDTM-like clinical datasets. Implemented in `R/check_data_quality.R`, it complements structural validation by producing a standardized, rule-level report across Demographics (DM), Adverse Events (AE), Vital Signs (VS), and Laboratory Test Results (LB).

The engine is intended for educational and software engineering demonstrations. It does not establish full CDISC SDTM compliance, regulatory submission readiness, or clinical diagnostic validity.

## 2. Design Principles

- **Separation of concerns:** dataset generation, structural validation, quality assessment, and export are separate responsibilities.
- **Non-destructive assessment:** input datasets are not modified.
- **Traceability:** each rule has an identifier, category, severity, counts, and affected row positions.
- **Eligibility-aware evaluation:** rules evaluate only records meeting their prerequisites.
- **Optional domain support:** unavailable dependent domains remain represented by skipped rules.
- **Configurable plausibility:** demonstration VS limits can be supplied by the caller.
- **Explicit failure handling:** strict mode rejects ERROR-level violations after report assembly.

## 3. Architecture

```mermaid
flowchart TD
    A[DM and optional AE, VS, LB] --> B[Validate inputs and configuration]
    B --> C[Initialize rule results]
    C --> D[Evaluate completeness]
    D --> E[Evaluate keys and references]
    E --> F[Evaluate domain-specific rules]
    F --> G[Evaluate dates, study days and sequences]
    G --> H[Assemble rule-level report]
    H --> I{Strict mode and FAIL present?}
    I -->|Yes| J[Raise error with failed rule IDs]
    I -->|No| K[Return quality report]
```

The internal `run_rule()` helper checks domain availability and required columns, executes an evaluator, and verifies that its logical vectors match the dataset row count. `add_result()` consolidates eligibility, affected records, severity, and status into one report row. Completeness rules have special handling for missing columns.

## 4. Function Interface

```r
check_data_quality(
  dm,
  ae = NULL,
  vs = NULL,
  lb = NULL,
  strict = FALSE,
  plausibility_limits = list(
    SYSBP = c(40, 300),
    DIABP = c(20, 200),
    HR = c(20, 250),
    TEMP = c(25, 45),
    WEIGHT = c(1, 500),
    HEIGHT = c(30, 250)
  )
)
```

| Argument | Requirement | Description |
|---|---|---|
| `dm` | Required data.frame | Subject reference and demographic records |
| `ae` | data.frame or NULL | Adverse events |
| `vs` | data.frame or NULL | Vital signs |
| `lb` | data.frame or NULL | Laboratory results |
| `strict` | Non-missing scalar logical | Stop on FAIL when TRUE |
| `plausibility_limits` | Nonempty, uniquely named list | Numeric lower and upper bounds for VS rules |

Each bounds vector must contain exactly two finite numeric values, with lower <= upper. Names must be nonempty, nonmissing, and unique. Unknown test names are not rejected by configuration validation, but have no recognized expected unit and therefore no eligible records.

The function returns a base R data.frame. Empty data.frames are accepted at input validation; this is not a guarantee of structural validity.

## 5. Quality Dimensions and Severity

| Dimension | Purpose |
|---|---|
| Completeness | Detect missing required values or columns |
| Uniqueness | Detect duplicate primary keys |
| Referential Integrity | Verify dependent-domain subject references |
| Consistency | Compare identifiers, units, outcomes and indicators |
| Validity | Check supported values and numeric validity |
| Temporal Integrity | Check calendar dates, chronology and study days |
| Clinical Plausibility | Flag demonstration plausibility violations |

ERROR indicates a violation that can block strict execution. WARNING indicates a review finding that does not independently block strict execution. These are software rule classifications, not adverse-event seriousness or clinical severity classifications.

| Status | Condition |
|---|---|
| PASS | At least one eligible record and no affected eligible records |
| FAIL | At least one affected eligible record under an ERROR rule |
| WARN | At least one affected eligible record under a WARNING rule |
| SKIP | Explicitly skipped rule or zero eligible records |

## 6. Quality Rule Catalog

The default configuration defines 97 rule instances: 54 completeness rules and 43 other rules. The number changes with the number of configured VS plausibility tests (91 fixed rules plus one per configured VS test). Counts refer to rule instances, not test assertions, evaluated records or affected subjects.

| Dimension | Default rule instances |
|---|---:|
| Completeness | 54 |
| Uniqueness | 4 |
| Referential Integrity | 3 |
| Consistency | 7 |
| Validity | 11 |
| Temporal Integrity | 10 |
| Clinical Plausibility | 8 |
| **Total** | **97** |

The rule catalog remains present for optional domains supplied as NULL. Their rule instances are marked SKIP rather than removed. A report can consequently contain 97 rows even for DM-only execution with default limits.

### 6.1. Completeness

Every variable below generates one ERROR rule named `<DOMAIN>_COMP_<VARIABLE>`.

| Domain | Count | Variables |
|---|---:|---|
| DM | 8 | STUDYID, DOMAIN, USUBJID, SUBJID, SITEID, SEX, ARMCD, ARM |
| AE | 11 | STUDYID, DOMAIN, USUBJID, AESEQ, AETERM, AEDECOD, AESEV, AESER, AEREL, AEOUT, AESTDTC |
| VS | 14 | STUDYID, DOMAIN, USUBJID, VSSEQ, VSTESTCD, VSTEST, VISIT, VISITNUM, VSORRES, VSORRESU, VSSTRESC, VSSTRESN, VSSTRESU, VSDTC |
| LB | 21 | STUDYID, DOMAIN, USUBJID, LBSEQ, LBTESTCD, LBTEST, LBCAT, LBSPEC, VISIT, VISITNUM, LBORRES, LBORRESU, LBSTRESC, LBSTRESN, LBSTRESU, LBORNRLO, LBORNRHI, LBSTNRLO, LBSTNRHI, LBNRIND, LBDTC |

Missingness includes NA and whitespace-only or empty character/factor values. A missing required column marks every existing row affected. If the dataset has zero rows, the rule is SKIP. These requirements are project-specific, not an official SDTM required-variable inventory.

### 6.2. Shared rules

| Rule ID | Severity | Violation |
|---|---|---|
| DM_UNIQ_001 | ERROR | Duplicate STUDYID + USUBJID |
| AE_UNIQ_001 | ERROR | Duplicate STUDYID + USUBJID + AESEQ |
| VS_UNIQ_001 | ERROR | Duplicate STUDYID + USUBJID + VSSEQ |
| LB_UNIQ_001 | ERROR | Duplicate STUDYID + USUBJID + LBSEQ |
| AE_REF_001 | ERROR | Missing or unmatched subject key in DM |
| VS_REF_001 | ERROR | Missing or unmatched subject key in DM |
| LB_REF_001 | ERROR | Missing or unmatched subject key in DM |
| DM_CONS_001 | ERROR | Missing or incorrect DOMAIN identifier |
| AE_CONS_001 | ERROR | Missing or incorrect DOMAIN identifier |
| VS_CONS_001 | ERROR | Missing or incorrect DOMAIN identifier |
| LB_CONS_001 | ERROR | Missing or incorrect DOMAIN identifier |

Uniqueness rules flag all members of duplicate groups, including the first occurrence. Referential rules match both STUDYID and USUBJID and exclude missing DM keys from the reference set.

### 6.3. Demographics

| Rule ID | Severity | Violation / eligibility |
|---|---|---|
| DM_VALID_001 | ERROR | Nonmissing AGE is nonfinite, nonnumeric, or negative |
| DM_CLIN_001 | WARNING | Finite AGE exceeds 120 |
| DM_VALID_002 | ERROR | SEX is not M, F, or U |

AGE is not a completeness variable in this engine. Missing AGE is excluded from age validity and plausibility checks.

### 6.4. Adverse Events

| Rule ID | Severity | Violation / eligibility |
|---|---|---|
| AE_VALID_001 | ERROR | AESEV is not MILD, MODERATE, or SEVERE |
| AE_VALID_002 | ERROR | AESER is not Y or N |
| AE_TEMP_001 | ERROR | AEENDTC precedes AESTDTC when both dates are valid |
| AE_CONS_002 | WARNING | AEOUT is RECOVERED/RESOLVED but AEENDTC is missing |

The outcome consistency rule checks only missing end dates for recovered events. It does not infer seriousness from severity or perform causality assessment.

### 6.5. Vital Signs

| Rule ID | Severity | Violation / eligibility |
|---|---|---|
| VS_VALID_001 | ERROR | VSSTRESN cannot be parsed as a finite number |
| VS_CONS_002 | ERROR | Missing or incorrect VSSTRESU for a recognized VSTESTCD |
| VS_CLIN_SYSBP | WARNING | Standardized systolic pressure outside configured limits |
| VS_CLIN_DIABP | WARNING | Standardized diastolic pressure outside configured limits |
| VS_CLIN_HR | WARNING | Standardized heart rate outside configured limits |
| VS_CLIN_TEMP | WARNING | Standardized temperature outside configured limits |
| VS_CLIN_WEIGHT | WARNING | Standardized weight outside configured limits |
| VS_CLIN_HEIGHT | WARNING | Standardized height outside configured limits |

Plausibility rules require a matching test code, finite VSSTRESN, and the expected standardized unit. Unknown test codes are not independently rejected by the unit rule.

### 6.6. Laboratory Results

| Rule ID | Severity | Violation / eligibility |
|---|---|---|
| LB_VALID_001 | ERROR | LBSTRESN cannot be parsed as a finite number |
| LB_VALID_002 | ERROR | Original reference limits are nonfinite or reversed |
| LB_VALID_003 | ERROR | Standardized reference limits are nonfinite or reversed |
| LB_CONS_002 | ERROR | Missing or inconsistent LBNRIND for valid result and ordered finite limits |
| LB_CLIN_001 | WARNING | Negative finite result for HGB, WBC, PLAT, CREAT, ALT, or CRP |

For LB_CONS_002, the expected indicator is LOW below LBSTNRLO, HIGH above LBSTNRHI, and NORMAL otherwise. Both boundaries are inclusive for NORMAL. An abnormal laboratory result is not itself an inconsistency when the indicator is correct.

### 6.7. Calendar-date rules

All rules below are ERROR-level Temporal Integrity checks. Nonmissing values must be valid complete calendar dates in YYYY-MM-DD format.

| Rule ID | Variable |
|---|---|
| DM_DATE_RFSTDTC | RFSTDTC |
| AE_DATE_AESTDTC | AESTDTC |
| AE_DATE_AEENDTC | AEENDTC |
| VS_DATE_VSDTC | VSDTC |
| LB_DATE_LBDTC | LBDTC |

The parser checks format, date parsing, and round-trip equality. Partial dates and datetime strings are outside the supported scope. Missing dates are excluded from these rules; separate completeness rules apply where defined.

### 6.8. Study-day rules

| Rule ID | Severity | Date variable |
|---|---|---|
| AE_DAY_AESTDY | ERROR | AESTDTC |
| AE_DAY_AEENDY | ERROR | AEENDTC |
| VS_DAY_VSSTDY | ERROR | VSDTC |
| LB_DAY_LBDY | ERROR | LBDTC |

Each rule matches the dependent record to DM using STUDYID and USUBJID. Eligibility requires a matched nonmissing key and valid event and reference dates. The actual study day must be finite and equal to the expected day.

Let `difference = event_date - RFSTDTC` in calendar days. Expected study day is `difference + 1` when difference is nonnegative, and `difference` otherwise. There is no study day zero.

| Reference date | Event date | Expected day |
|---|---|---:|
| 2026-01-15 | 2026-01-14 | -1 |
| 2026-01-15 | 2026-01-15 | 1 |
| 2026-01-15 | 2026-01-16 | 2 |

Missing DM reference columns or duplicate DM primary keys cause the relevant study-day rules to be skipped.

### 6.9. Sequence-number rules

| Rule ID | Severity | Variable |
|---|---|---|
| AE_SEQ_001 | ERROR | AESEQ |
| VS_SEQ_001 | ERROR | VSSEQ |
| LB_SEQ_001 | ERROR | LBSEQ |

Sequence values must parse as finite positive integers. These rules do not require consecutive numbering or verify ordering; uniqueness is assessed separately.

## 7. Configurable Clinical Plausibility

| Test code | Standardized unit | Default lower | Default upper |
|---|---|---:|---:|
| SYSBP | mmHg | 40 | 300 |
| DIABP | mmHg | 20 | 200 |
| HR | beats/min | 20 | 250 |
| TEMP | C | 25 | 45 |
| WEIGHT | kg | 1 | 500 |
| HEIGHT | cm | 30 | 250 |

Bounds are inclusive. Values strictly below or above them produce warnings among eligible records. These broad illustrative limits are not clinical reference intervals, diagnostic thresholds, or official CDISC rules.

Supplying a custom list replaces the default list rather than merging with it. The standardized unit mapping remains fixed in the implementation. Demographic and laboratory plausibility rules are not configurable through this argument.

## 8. Optional Domains and Eligibility

DM is mandatory; AE, VS and LB may be NULL. Rules for absent domains are retained with SKIP, zero evaluated and affected records, NA affected_pct, empty affected_rows, and `Optional domain not supplied.` in details.

For ordinary rules, missing prerequisite columns cause SKIP with the missing column names. Completeness rules instead flag all existing rows when a required column is absent. Rules with no eligible records also return SKIP, potentially with empty details.

NA entries in eligibility and affected masks are treated as FALSE. The affected count includes only rows satisfying both masks. Consequently, SKIP is not evidence of data quality or a successful evaluation.

## 9. Strict and Non-Strict Execution

With `strict = FALSE` (default), the engine returns the report even when FAIL or WARN rows exist. With `strict = TRUE`, it assembles the report and then raises an error if any rule has FAIL status, including the number and identifiers of failed rules. WARN and SKIP alone do not trigger this error.

Invalid argument types, invalid bounds, inconsistent internal evaluator lengths, and duplicate rule IDs can raise errors in either mode. Strict mode does not return the assembled report when it raises an error; rerun in non-strict mode to inspect findings.

## 10. Quality Report Structure

| Column | Type | Meaning |
|---|---|---|
| rule_id | character | Unique rule identifier |
| domain | character | DM, AE, VS or LB |
| category | character | Quality dimension |
| severity | character | ERROR or WARNING |
| description | character | Rule description |
| records_evaluated | integer | Number of eligible records |
| records_affected | integer | Number of affected eligible records |
| affected_pct | numeric | 100 × affected / evaluated, rounded to two decimals; NA if none evaluated |
| affected_rows | character | Comma-separated one-based input row positions; empty if none |
| status | character | PASS, FAIL, WARN or SKIP |
| details | character | Additional context, such as missing prerequisites |

The report has one row per rule, not per clinical record. A record may violate multiple rules; summing affected counts across rules does not yield a unique patient or record count. Row positions refer to the supplied domain dataset, not the original raw source file or USUBJID. Preserve input ordering when investigating findings.

## 11. Usage Examples

The examples assume generated datasets `dm`, `ae`, `vs`, and `lb` are available in the R session.

```r
library(sdtmgenerator)

report <- check_data_quality(dm, ae, vs, lb)
table(report$status)

findings <- report[report$status %in% c("FAIL", "WARN"), ]
print(findings)
```

### DM-only execution

```r
report_dm <- check_data_quality(dm = dm)
subset(report_dm, domain != "DM" & status == "SKIP")
```

### Investigate affected records

```r
finding <- subset(report, rule_id == "VS_CLIN_TEMP" & status == "WARN")
if (nrow(finding) > 0L) {
  indices <- as.integer(strsplit(finding$affected_rows[1], ",", fixed = TRUE)[[1]])
  print(vs[indices, , drop = FALSE])
}
```

### Custom plausibility configuration

```r
custom_report <- check_data_quality(
  dm = dm,
  vs = vs,
  plausibility_limits = list(TEMP = c(30, 43)),
  strict = FALSE
)
```

This illustrative configuration generates only the TEMP plausibility rule for VS, while retaining the other quality checks.

### Controlled negative scenario

```r
if (nrow(vs) > 0L) {
  invalid_vs <- vs
  invalid_vs$VSSEQ[1] <- 0L
  diagnostic_report <- check_data_quality(dm = dm, vs = invalid_vs)
  subset(diagnostic_report, rule_id == "VS_SEQ_001")
}
```

The sequence rule should return FAIL for the modified record. The original dataset remains unchanged.

## 12. Integration with the Multi-Domain Pipeline

`run_sdtm_pipeline()` coordinates generation, structural validation and optional clinical quality assessment. Structural validation precedes clinical quality checks; the pipeline skips the quality stage when structural validation fails. The standalone quality engine can also be called independently for diagnostic review.

See [Multi-Domain SDTM Pipeline](multi-domain-pipeline.md) for orchestration and execution behavior. The quality engine operates on generated datasets and does not depend on whether legacy or metadata-driven generation was used. The pipeline calls it in non-strict mode and applies its own strict-mode policy. With no structural or quality FAIL findings, a quality WARN leads to pipeline status `SUCCESS_WITH_WARNINGS`. Exporting that status requires explicit `allow_failed = TRUE` under the current exporter policy; reviews of findings and export decisions remain separate.

## 13. Automated Testing

The dedicated test suite is located in `tests/testthat/test-data-quality.R`. Relevant verification targets include valid datasets, missing values and columns, duplicate keys, unmatched subjects, date and study-day inconsistencies, plausibility boundaries, optional domains, strict mode, report schema, and non-destructive behavior.

Run from the repository root in an R session:

```r
devtools::load_all()
devtools::test(filter = "^data-quality$")
devtools::test()
devtools::check()
```

These commands support local regression verification. The examples in this document are illustrative and do not claim measured coverage or independent certification.

## 14. Limitations and Scope

- The engine is designed for synthetic SDTM-like data and project-specific requirements.
- Complete calendar dates are supported; partial dates and datetime values are not.
- Numeric results are checked for finite numeric convertibility, not strict storage type.
- No comprehensive controlled terminology, MedDRA coding, official CDISC conformance validation, or clinical diagnosis is performed.
- Missing prerequisites and empty datasets may yield SKIP; structural validation remains essential.
- Plausibility warnings require human interpretation and are not clinical decisions.
- Rule-level counts can overlap and are not unique subject counts.
- Rules are implemented in R; only VS plausibility bounds are configurable through this interface.

## 15. Related Implementation Files

| File | Responsibility |
|---|---|
| `R/check_data_quality.R` | Rule evaluation and report construction |
| `R/validate_sdtm.R` | Multi-domain structural validation |
| `R/run_sdtm_pipeline.R` | Unified orchestration |
| `R/export_sdtm_results.R` | Export workflow |
| `tests/testthat/test-data-quality.R` | Quality engine regression tests |
| `tests/testthat/test-sdtm-pipeline.R` | Pipeline integration tests |
| `docs/metadata-mapping-engine.md` | Metadata-driven mapping documentation |
| `docs/multi-domain-pipeline.md` | Pipeline documentation |


Related documentation: [Multi-Domain SDTM Pipeline](multi-domain-pipeline.md), [Automated Reporting and Result Export](automated-reporting.md), and the [Clinical Data Quality vignette](../vignettes/clinical-data-quality.Rmd).
