# Multi-Domain SDTM Pipeline

## 1. Overview

The unified SDTM pipeline provides a single entry point for generating, structurally validating, and assessing the clinical data quality of synthetic SDTM-like datasets.

Implemented in `R/run_sdtm_pipeline.R`, the `run_sdtm_pipeline()` function coordinates domain-specific generators, metadata mapping configuration, cross-domain validation, clinical quality assessment, and execution reporting.

The pipeline is designed for educational and software engineering demonstrations of clinical data standardization. It does not establish full CDISC SDTM compliance or regulatory submission readiness.

## 2. Design Principles

- **Modularity:** domain generation, structural validation, quality assessment, and export are separate responsibilities.
- **Dependency-aware execution:** DM is generated before dependent domains.
- **Configurability:** legacy and metadata-driven generation are supported.
- **Explicit failure handling:** configuration and generation errors are never silently ignored.
- **Record preservation:** each generated domain must retain its input record count.
- **Traceability:** mapping paths, execution status, record counts, and timing metrics are returned.
- **Optional domain support:** unavailable dependent domains can be omitted explicitly.

## 3. Supported Domains

| Domain | Description | Required | Generator |
| --- | --- | --- | --- |
| DM | Demographics | Yes | `generate_dm()` |
| AE | Adverse Events | No | `generate_ae()` |
| VS | Vital Signs | No | `generate_vs()` |
| LB | Laboratory Test Results | No | `generate_lb()` |

DM provides the subject reference for AE, VS, and LB. Requested dependent domains are generated sequentially in AE, VS, LB order.

## 4. Pipeline Architecture

```mermaid
flowchart TD
    A[Raw data and configuration] --> B[Validate inputs and resolve mappings]
    B --> C[Generate DM]
    C --> D[Generate requested AE, VS and LB domains]
    D --> E[Validate generated datasets]
    E --> F{Structural failures?}
    F -->|Yes| G{Strict mode?}
    G -->|Yes| H[Stop with error]
    G -->|No| I[Return failed result without quality assessment]
    F -->|No| J{Quality checks enabled?}
    J -->|No| K[Consolidate results]
    J -->|Yes| L[Assess clinical data quality]
    L --> M{FAIL findings in strict mode?}
    M -->|Yes| H
    M -->|No| K
    I --> K
    K --> N[Structured pipeline result]
    N -.-> O[Separate export workflow]
```

The diagram represents the main decision flow. Configuration errors, generator errors, invalid generator outputs, and malformed validation or quality reports also terminate execution.

## 5. Function Interface

```r
run_sdtm_pipeline(
  raw_dm,
  raw_ae = NULL,
  raw_vs = NULL,
  raw_lb = NULL,
  study_id,
  mapping_dir = NULL,
  strict = TRUE,
  run_quality_checks = TRUE,
  verbose = FALSE
)
```

| Argument | Default | Description |
| --- | --- | --- |
| `raw_dm` | Required | Non-empty demographics data frame. |
| `raw_ae` | `NULL` | Adverse event data frame or NULL to omit AE. |
| `raw_vs` | `NULL` | Vital signs data frame or NULL to omit VS. |
| `raw_lb` | `NULL` | Laboratory data frame or NULL to omit LB. |
| `study_id` | Required | Non-missing, non-blank character scalar. |
| `mapping_dir` | `NULL` | Directory containing mapping CSV files; NULL selects legacy mode. |
| `strict` | `TRUE` | Stop on structural or clinical quality FAIL findings. |
| `run_quality_checks` | `TRUE` | Enable clinical quality assessment after successful structural validation. |
| `verbose` | `FALSE` | Emit pipeline progress messages. |

All three logical arguments must be single, non-missing logical values.

## 6. Input Requirements

The orchestration layer accepts R data frames, not CSV paths. Files must be loaded before invocation. DM must contain at least one row. Optional domains must be data frames or NULL; a zero-row data frame is considered requested and remains subject to generator-specific requirements.

Domain-specific source variables, transformations, and derivations are documented separately:

- [DM mapping](dm-mapping.md)
- [AE mapping](ae-mapping.md)
- [VS mapping](vs-mapping.md)
- [LB mapping](lb-mapping.md)

## 7. Execution Workflow

| Stage | Responsibility |
| --- | --- |
| 1 | Initialize wall-clock timestamps and elapsed-time tracking. |
| 2 | Validate configuration and logical flags. |
| 3 | Validate raw inputs and identify requested domains. |
| 4 | Resolve domain-specific mapping paths. |
| 5 | Initialize domain execution metrics. |
| 6 | Generate DM, followed by requested dependent domains. |
| 7 | Consolidate generated datasets. |
| 8 | Run structural validation and evaluate its report. |
| 9 | Run clinical quality assessment when eligible. |
| 10 | Determine overall status and consolidate execution metrics. |
| 11 | Return the structured result. |

Each generator must return a data frame containing `USUBJID`, with the same number of records as its corresponding raw input. Violations stop execution regardless of strict mode.

## 8. Optional Domain Handling

Passing NULL for AE, VS, or LB explicitly skips that domain. Skipped domains remain present in the returned `datasets` list with NULL values and in `domain_summary` with status `SKIPPED`.

Their input record count is zero; output record count, unique subject count, and generation duration remain NA. No mapping file is required for a skipped domain.

This supports DM-only execution and any combination of DM with AE, VS, and LB.

## 9. Metadata-Driven Execution

### Legacy mode

When `mapping_dir = NULL`, the pipeline sets `mapping_mode` to `legacy` and passes NULL mapping paths to the domain generators.

### Metadata mode

When a mapping directory is supplied, `mapping_mode` is `metadata`. The directory must exist and contain a regular file path (not a directory) for each requested domain:

```text
inst/mappings/
├── dm_mapping.csv
├── ae_mapping.csv
├── vs_mapping.csv
└── lb_mapping.csv
```

Missing requested mapping files are configuration errors. The pipeline does not silently revert to legacy generation. Mapping interpretation is delegated to the domain generators and mapping engine.

See [Metadata-Driven Mapping Engine](metadata-mapping-engine.md) for additional details.

## 10. Structural Validation and Clinical Data Quality

### Structural validation

`validate_sdtm()` is called with the generated DM, AE, VS, and LB objects and `strict = FALSE`. The orchestration layer evaluates the returned report and applies its own strict-mode policy.

The report must be a non-empty data frame containing a non-missing `status` column with values restricted to `PASS`, `FAIL`, and `SKIP`.

`validate_sdtm(dm, ae = NULL, vs = NULL, lb = NULL, strict = TRUE)` is also a public standalone function. It returns a tibble with six columns: `check_id`, `domain`, `category`, `check`, `status` and `message`. The check ID is reused across domains, so identify a finding by domain and check ID together.

| Check ID | Check |
| --- | --- |
| SDTM001 | Domain availability |
| SDTM002 | Dataset structure |
| SDTM003 | Required identifier columns |
| SDTM004 | Required identifier values |
| SDTM005 | Domain-specific validation |
| SDTM006 | Domain identifier consistency |
| SDTM007 | Study identifier consistency |
| SDTM008 | Primary key uniqueness |
| SDTM009 | Cross-domain referential integrity |

Cross-domain references are checked using the combined STUDYID and USUBJID. If DM fails its domain validator, the dependent-domain validators are skipped because their reference is not validated; other checks may still execute.

For four structurally valid, mutually consistent domains that pass their validators, the report has 36 rows: 35 PASS and one SKIP (DM is the reference domain and does not require an external subject reference). An absent optional domain contributes one SDTM001 SKIP row, rather than nine rows. Invalid structure can short-circuit later checks. A skipped check is not evidence that its condition was satisfied.

### Clinical data quality

`check_data_quality()` is called with `strict = FALSE` only when quality checks are enabled and structural validation contains no FAIL findings.

The quality report must be a non-empty data frame containing non-missing `status` and `severity` columns. Allowed status values are `PASS`, `FAIL`, `WARN`, and `SKIP`.

The pipeline counts all FAIL findings as quality errors, regardless of severity. WARN findings do not stop execution.

| Quality status | Meaning |
| --- | --- |
| `PASSED` | Assessment executed without FAIL or WARN findings. |
| `WARNING` | Assessment executed with WARN findings but no FAIL findings. |
| `FAILED` | Assessment executed with one or more FAIL findings. |
| `SKIPPED` | Assessment enabled but not executed due to structural failures. |
| `DISABLED` | Assessment explicitly disabled. |

A PASSED assessment can include skipped rules. It does not imply that every rule was applicable. The default quality catalog contains 97 rule instances, including SKIP findings for omitted domains. See [Clinical Data Quality Engine](clinical-data-quality.md) for eligibility, severity and rule-level report details.

## 11. Strict and Non-Strict Execution

| Condition | `strict = TRUE` | `strict = FALSE` |
| --- | --- | --- |
| Invalid configuration or input | Error | Error |
| Missing requested mapping file | Error | Error |
| Generation error or invalid output | Error | Error |
| Invalid report or assessment execution error | Error | Error |
| Structural FAIL | Error | Return FAILED result |
| Clinical quality FAIL | Error | Return FAILED result |
| Clinical quality WARN only | Return SUCCESS_WITH_WARNINGS | Return SUCCESS_WITH_WARNINGS |
| No FAIL or WARN findings | Return SUCCESS | Return SUCCESS |

In non-strict mode, structural failures prevent quality assessment. Strict mode terminates immediately on structural failures, before reaching the quality stage.

Non-strict mode is intended for diagnostic workflows. It is not a mechanism for bypassing configuration or runtime errors.

## 12. Output Structure

The function returns a named list with eight components when execution reaches normal completion.

| Component | Type | Description |
| --- | --- | --- |
| `status` | Character scalar | Overall pipeline status. |
| `study_id` | Character scalar | Study identifier. |
| `mapping_mode` | Character scalar | `legacy` or `metadata`. |
| `datasets` | Named list | DM, AE, VS, and LB datasets or NULL for skipped domains. |
| `validation_report` | Data frame | Structural validation findings. |
| `quality_report` | Data frame or NULL | Clinical quality findings when assessment was executed. |
| `domain_summary` | Data frame | Four rows of domain-level execution metrics. |
| `execution_summary` | Data frame | One row of consolidated execution metrics. |

### Overall pipeline status

- `FAILED`: at least one structural or quality FAIL finding.
- `SUCCESS_WITH_WARNINGS`: no FAIL findings and at least one quality WARN finding.
- `SUCCESS`: no detected FAIL or WARN findings in the assessments performed.

SUCCESS does not imply that clinical quality assessment was enabled or that all checks were applicable. Inspect `quality_status` and skipped-check counts before interpreting the result.

**Export policy:** the current exporter treats `SUCCESS_WITH_WARNINGS` as a non-success status and requires `allow_failed = TRUE` to export such a result. Review warning findings before explicitly allowing an export. See [Automated Reporting and Result Export](automated-reporting.md).

### Domain summary schema

| Column | Description |
| --- | --- |
| `domain` | DM, AE, VS, or LB. |
| `requested` | Whether raw input was supplied. |
| `input_records` | Raw record count. |
| `output_records` | Generated record count. |
| `unique_subjects` | Distinct non-missing USUBJID values in the generated domain. |
| `mapping_mode` | Selected generation mode. |
| `mapping_file` | Resolved mapping path or NA. |
| `status` | SUCCESS for generated domains; SKIPPED for omitted domains. |
| `duration_seconds` | Domain generation elapsed time. |

PENDING is an internal initialization status. Domain SUCCESS indicates successful generation, not successful structural or clinical validation.

### Execution summary schema

| Column | Description |
| --- | --- |
| `study_id` | Study identifier. |
| `status` | Overall pipeline status. |
| `mapping_mode` | Selected generation mode. |
| `strict` | Strict-mode configuration. |
| `quality_checks_enabled` | Whether quality assessment was requested. |
| `quality_status` | Outcome or execution state of quality assessment. |
| `domains_requested` | Number of requested domains. |
| `domains_generated` | Number of successfully generated domains. |
| `domains_skipped` | Number of omitted domains. |
| `total_input_records` | Sum of input records across domains. |
| `total_output_records` | Sum of generated records across domains. |
| `unique_subjects` | Distinct non-missing USUBJID values in DM. |
| `validation_checks` | Number of structural report rows. |
| `validation_passes` | Structural PASS count. |
| `validation_failures` | Structural FAIL count. |
| `validation_skipped` | Structural SKIP count. |
| `quality_checks` | Number of quality report rows, or NA. |
| `quality_passes` | Quality PASS count, or NA. |
| `quality_errors` | Quality FAIL count, or NA. |
| `quality_warnings` | Quality WARN count, or NA. |
| `quality_skipped` | Quality SKIP count, or NA. |
| `started_at` | UTC start timestamp. |
| `finished_at` | UTC finish timestamp captured before final summary assembly. |
| `validation_duration_seconds` | Structural validation elapsed time. |
| `quality_duration_seconds` | Quality assessment elapsed time, or NA. |
| `total_duration_seconds` | Elapsed time measured before final summary assembly. |

Timestamps use the UTC format `YYYY-MM-DDTHH:MM:SSZ`. Record counts are not patient counts; a subject can contribute multiple records and appear in multiple domains. The overall unique subject count is derived from DM, not from summing domain-level counts.

## 13. Error Handling and Progress Logging

Stage execution errors include contextual information, for example:

```text
SDTM pipeline failed at AE generation: <original error>
SDTM pipeline failed at structural validation: <original error>
SDTM pipeline failed at clinical data quality assessment: <original error>
```

Configuration checks and explicit report or output checks can produce their own error messages. Strict-mode validation failures report the number of failed checks or rules.

When `verbose = TRUE`, progress messages use the `[SDTM PIPELINE]` prefix and describe requested domains, mapping mode, stage execution, findings, and final metrics. These are R messages, not persistent log files.

## 14. Usage Examples

The following examples are intended to run from the repository root with the package development dependencies installed. They use the repository's synthetic CSV fixtures.

### Load synthetic inputs

```r
devtools::load_all()

read_clinical_csv <- function(path) {
  readr::read_csv(
    path,
    col_types = readr::cols(
      subject_id = readr::col_character(),
      site_id = readr::col_character(),
      .default = readr::col_guess()
    ),
    show_col_types = FALSE
  )
}

raw_dm <- read_clinical_csv("inst/extdata/raw_dm.csv")
raw_ae <- read_clinical_csv("inst/extdata/raw_ae.csv")
raw_vs <- read_clinical_csv("inst/extdata/raw_vs.csv")
raw_lb <- read_clinical_csv("inst/extdata/raw_lb.csv")
```

The explicit character parsers preserve leading zeros in subject and site identifiers (for example, `001`). Converting an already-parsed numeric identifier to character cannot restore lost zeros. When using an installed package rather than the repository, locate the same fixtures and mappings with `system.file("extdata", package = "sdtmgenerator", mustWork = TRUE)` and `system.file("mappings", package = "sdtmgenerator", mustWork = TRUE)`.

### Full metadata-driven workflow

```r
result <- run_sdtm_pipeline(
  raw_dm = raw_dm,
  raw_ae = raw_ae,
  raw_vs = raw_vs,
  raw_lb = raw_lb,
  study_id = "STUDY001",
  mapping_dir = "inst/mappings",
  strict = FALSE,
  verbose = TRUE
)

result$status
result$domain_summary
result$execution_summary
```

### DM-only legacy workflow

```r
dm_result <- run_sdtm_pipeline(
  raw_dm = raw_dm,
  study_id = "STUDY001",
  strict = FALSE
)

names(dm_result$datasets)
is.null(dm_result$datasets$AE)
```

### Investigate validation and quality findings

```r
subset(result$validation_report, status == "FAIL")

if (!is.null(result$quality_report)) {
  subset(result$quality_report, status %in% c("FAIL", "WARN"))
}
```

### Disable clinical quality assessment

```r
structural_result <- run_sdtm_pipeline(
  raw_dm = raw_dm,
  raw_ae = raw_ae,
  study_id = "STUDY001",
  strict = FALSE,
  run_quality_checks = FALSE
)

structural_result$execution_summary$quality_status
```

### Access generated datasets

```r
head(result$datasets$DM)
head(result$datasets$AE)
head(result$datasets$VS)
head(result$datasets$LB)
```

The pipeline returns in-memory objects. Persistent export is a separate operation handled by `export_sdtm_results()`; consult its function documentation for its interface.

## 15. Automated Testing

The pipeline-specific test suite is located in `tests/testthat/test-sdtm-pipeline.R`. The standalone structural validator is covered by `tests/testthat/test-validate-sdtm.R`. Run focused tests with:

```r
devtools::test(filter = "^validate-sdtm$")
devtools::test(filter = "^sdtm-pipeline$")
```

Run the full regression suite and package checks with:

```r
devtools::test()
devtools::check()
```

Key integration behaviors to verify include full and partial domain execution, legacy and metadata modes, configuration failures, strict and non-strict behavior, quality assessment eligibility, output structure, record preservation, and execution summaries.

## 16. Limitations and Scope

- The implementation supports four SDTM-like domains and synthetic demonstration data.
- Generation is sequential and operates on in-memory R data frames.
- The orchestration layer does not independently establish clinical correctness or comprehensive CDISC conformance.
- Quality assessment may be disabled or skipped; successful generation is not equivalent to successful quality assessment.
- Strict-mode failures terminate execution rather than returning a partial diagnostic result.
- Persistent export is outside the responsibility of this function.
- Additional standards verification, study-specific mapping review, independent validation, and appropriate regulatory deliverables would be required before use in a submission workflow.

## 17. Related Implementation Files

| File | Responsibility |
| --- | --- |
| `R/run_sdtm_pipeline.R` | Unified pipeline orchestration. |
| `R/generate_dm.R` | DM generation. |
| `R/generate_ae.R` | AE generation. |
| `R/generate_vs.R` | VS generation. |
| `R/generate_lb.R` | LB generation. |
| `R/validate_sdtm.R` | Multi-domain structural validation. |
| `R/check_data_quality.R` | Clinical data quality assessment. |
| `R/export_sdtm_results.R` | Separate result export workflow. |
| `tests/testthat/test-sdtm-pipeline.R` | Pipeline integration tests. |

Related documentation: [Metadata-Driven Mapping Engine](metadata-mapping-engine.md), [Clinical Data Quality Engine](clinical-data-quality.md), [Automated Reporting and Result Export](automated-reporting.md), and the [Getting Started vignette](../vignettes/getting-started.Rmd).
