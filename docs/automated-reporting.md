# Automated Reporting and Result Export

## 1. Overview

The automated reporting engine provides a configurable export layer for the multi-domain SDTM-like pipeline. Implemented in `R/export_sdtm_results.R`, the `export_sdtm_results()` function consumes a pipeline result and publishes datasets, reports, and reproducibility metadata in a study-specific run directory.

The implementation is intended for synthetic clinical data demonstrations and software engineering education. It does not establish regulatory submission readiness or full CDISC compliance.

## 2. Design Principles

- **Separation of responsibilities:** generation, validation, quality assessment, and export are distinct operations.
- **Run isolation:** existing run directories are rejected rather than intentionally overwritten.
- **Traceability:** file inventories, execution identifiers, and runtime metadata accompany exported results.
- **Configurable output:** datasets, reports, and the manifest can be enabled independently.
- **Staged publication:** files are prepared before publication to the final run directory.
- **Integrity checking:** file sizes and MD5 checksums can be verified before and after publication.
- **Optional domain support:** unavailable dependent domains and reports are omitted.

## 3. Architecture

```mermaid
flowchart TD
    A[Pipeline result] --> B[Validate configuration and result]
    B --> C[Reserve run identifier and acquire lock]
    C --> D[Create staging directory]
    D --> E[Write selected datasets and reports]
    E --> F[Calculate domain and execution metrics]
    F --> G[Write manifest if enabled]
    G --> H[Verify staged files if enabled]
    H --> I[Publish run directory]
    I --> J[Verify published files if enabled]
    J --> K[Return export result]
```

The exporter consumes existing pipeline outputs; it does not regenerate domains or rerun clinical quality rules.

## 4. Function Interface

```r
export_sdtm_results(
  result,
  output_dir = "outputs",
  run_id = NULL,
  export_datasets = TRUE,
  export_reports = TRUE,
  export_manifest = TRUE,
  verify_integrity = TRUE,
  allow_failed = FALSE,
  verbose = FALSE
)
```

| Argument | Default | Description |
| --- | --- | --- |
| `result` | Required | List returned by `run_sdtm_pipeline()` |
| `output_dir` | `"outputs"` | Root output directory |
| `run_id` | `NULL` | Custom identifier or automatically generated UTC timestamp |
| `export_datasets` | `TRUE` | Write available domain datasets |
| `export_reports` | `TRUE` | Write available pipeline reports |
| `export_manifest` | `TRUE` | Write JSON reproducibility manifest |
| `verify_integrity` | `TRUE` | Recheck file existence, size, and checksum |
| `allow_failed` | `FALSE` | Permit non-success pipeline statuses |
| `verbose` | `FALSE` | Emit progress messages |

All flags must be non-missing logical scalars. At least one of the three export options must be enabled. The output directory must be a non-empty character scalar.

## 5. Input Validation and Dependencies

The pipeline result must be a list, not a data frame, with unique field names and the following required fields:

| Field | Purpose |
| --- | --- |
| `status` | Pipeline execution status |
| `study_id` | Study identifier |
| `mapping_mode` | Mapping configuration mode |
| `datasets` | Named list of generated domains |
| `validation_report` | Structural validation report |
| `quality_report` | Clinical data quality report |
| `domain_summary` | Domain-level summary |
| `execution_summary` | Pipeline execution summary |

The report fields must exist even when their values are `NULL`. Accepted success statuses are `SUCCESS`, `PASS`, `PASSED`, `COMPLETED`, and `OK`, after trimming whitespace and converting to uppercase. Other non-empty statuses require `allow_failed = TRUE`. This includes both `FAILED` and `SUCCESS_WITH_WARNINGS`, even when the latter is returned by a valid pipeline run without FAIL findings. Review the validation and quality reports before explicitly allowing these exports. This option does not bypass other input validation or convert the original pipeline status to SUCCESS.

Study and run identifiers must match `^[A-Za-z0-9_-]+$`. Windows reserved names (`CON`, `PRN`, `AUX`, `NUL`, `COM1`–`COM9`, `LPT1`–`LPT9`) are rejected case-insensitively.

Datasets must be a named list with unique supported domain names. DM must be present and non-NULL, even when dataset export is disabled. All available datasets must be data frames with at least one column, unique non-empty column names, and no list or multidimensional columns. They must contain `STUDYID`, `DOMAIN`, and `USUBJID`. Study and domain identifiers must be non-missing and consistent with the result and domain name. The exporter does not independently validate subject-level completeness or primary-key uniqueness.

Non-NULL reports undergo table structure checks when report export is enabled.

| Dependency | Usage |
| --- | --- |
| `readr` | CSV export; required if dataset or report export is enabled |
| `jsonlite` | JSON manifest export; required if manifest export is enabled |
| `tools::md5sum()` | File checksum calculation |
| `utils::packageVersion()` | Package version metadata |
| Base R | Validation, filesystem operations, timing, and summaries |

## 6. Run Directory Management

The default run identifier is `run_YYYYMMDD_HHMMSS`, based on the export start time in UTC. A custom identifier is used unchanged after validation.

Example of a complete run (illustrative identifier):

```text
outputs/
  STUDY001/
    run_20261205_220000/
      datasets/
        dm.csv
        ae.csv
        vs.csv
        lb.csv
      reports/
        validation_report.csv
        quality_report.csv
        domain_summary.csv
        execution_summary.csv
      metadata/
        run_manifest.json
```

The root path is normalized to an absolute path. The study directory is created as needed. Existing run paths are rejected. A sibling `<run_id>.lock` directory reserves the identifier for cooperating exporters. A temporary `.sdtm_export_` directory under the study directory holds staged files.

Only folders needed for selected, available outputs are created. Timestamp identifiers have second-level resolution; repeated exports within the same second can collide. Use distinct custom identifiers when necessary.

## 7. Dataset Export

| Domain | Description | Relative path |
| --- | --- | --- |
| DM | Demographics | `datasets/dm.csv` |
| AE | Adverse Events | `datasets/ae.csv` |
| VS | Vital Signs | `datasets/vs.csv` |
| LB | Laboratory Test Results | `datasets/lb.csv` |

Domains are processed in DM, AE, VS, LB order. NULL or absent optional domains are omitted. CSV files are written with `readr::write_csv()` and `na = ""`. Empty data frames with valid columns are not inherently rejected; they can produce header-only files.

## 8. Automated Reports

| Report | Relative path | Purpose |
| --- | --- | --- |
| Structural validation | `reports/validation_report.csv` | Existing pipeline validation results |
| Clinical data quality | `reports/quality_report.csv` | Existing rule-level quality results |
| Domain summary | `reports/domain_summary.csv` | Existing domain-level metrics |
| Execution summary | `reports/execution_summary.csv` | Existing pipeline execution metrics |

Reports are exported as supplied by the pipeline. NULL reports are recorded in `skipped_reports` when report export is enabled. When report export is disabled, this list remains empty; it is not a complete inventory of all unavailable reports.

The export summary itself is returned in memory and is not written as a separate CSV by this function.

## 9. File Inventory and Integrity

Each written file is registered after checking existence and positive size. An MD5 checksum is calculated even when `verify_integrity = FALSE`.

| Inventory column | Description |
| --- | --- |
| `category` | `dataset`, `report`, or `metadata` |
| `name` | Domain or artifact identifier |
| `relative_path` | Path relative to the run directory |
| `rows` | Number of source table rows; NA for manifest |
| `columns` | Number of source table columns; NA for manifest |
| `size_bytes` | File size in bytes |
| `md5` | MD5 checksum |
| `path` | Absolute published path; returned inventory only |

When verification is enabled, all registered files are checked for existence, matching size, and matching checksum in the staging directory and again after publication. The manifest is included in these checks after it has been registered.

MD5 is used for accidental corruption detection, not cryptographic authentication or tamper-proof auditing. The checks do not establish semantic equivalence between the original R objects and re-imported CSV files.

## 10. Reproducibility Manifest

The optional `metadata/run_manifest.json` uses manifest schema version `1.0`. It is written as pretty-printed JSON with scalar auto-unboxing, data frames represented as rows, and missing values represented as JSON null.

| Field | Content |
| --- | --- |
| `manifest_version` | Manifest schema version |
| `project` | `sdtm-dataset-generator` |
| `package_version` | Installed package version, or null if unavailable |
| `study_id`, `run_id` | Execution identifiers |
| `pipeline_status`, `mapping_mode` | Original pipeline status and mapping mode |
| `export_started_at`, `manifest_created_at` | UTC timestamps |
| `runtime` | R version, platform, operating system, UTC timezone label |
| `configuration` | Export and integrity flags, excluding verbose |
| `domains` | Available and unavailable supported domains |
| `metrics` | Domain, record, subject, and payload file metrics |
| `domain_metrics` | Per-domain record, variable, and subject counts |
| `skipped_reports` | Unavailable reports skipped during enabled report export |
| `pipeline_execution_summary` | Original pipeline execution summary |
| `integrity` | Algorithm, payload scope, verification request, self-checksum flag |
| `files` | Dataset and report file inventory |
| `disclaimer` | Synthetic demonstration data and submission limitation |

The manifest is generated before its own registration. Consequently, its `files`, `payload_files`, and `payload_size_bytes` exclude the manifest itself. The returned inventory and export summary include it when enabled. The manifest does not contain its own checksum; that checksum is available in the returned inventory.

`verification_requested` records configuration, not a completed verification outcome. Final export duration and finish time are available in the returned export summary rather than the manifest.

## 11. Execution Metrics

Per-domain metrics are calculated for all available domains, regardless of whether dataset export is enabled:

| Metric | Definition |
| --- | --- |
| `domain` | Domain identifier |
| `records` | Number of rows |
| `variables` | Number of columns |
| `unique_subjects` | Distinct non-NA USUBJID values within the domain |

Overall `total_records` is the sum of rows across available domains. Overall `unique_subjects` is calculated from DM only, excluding NA values. Blank identifiers are not explicitly excluded by this calculation. These are operational counts, not independently validated clinical population definitions.

The export summary distinguishes generated domains from exported dataset files and counts exported reports, metadata files, total files, and total bytes separately. With all four domains and reports available and all export options enabled, the expected total is nine files (eight payload files plus one manifest).

## 12. Publication and Failure Handling

1. Validate configuration, pipeline result, tables, and dependencies.
2. Generate or validate the run identifier and create output directories.
3. Reject an existing run path and acquire the lock directory.
4. Write selected files to a temporary staging directory.
5. Register files and calculate metrics and optional manifest.
6. Reject an empty file inventory and optionally verify staged files.
7. Recheck the destination and publish using `file.rename()`.
8. Optionally verify published files and construct the return value.
9. Mark the export complete and release temporary resources.

The function registers `on.exit()` cleanup for the lock and staging directory. Following successful publication, a cleanup handler removes the final run directory if execution fails before completion. Errors are raised rather than returned as successful export results.

This design reduces exposure to partial exports but is not a database transaction or a guarantee of atomic behavior on every filesystem. Abrupt process termination can leave stale locks or staging directories. The lock coordinates callers following the same convention, not arbitrary external writers. Root and study directories may remain after a failed export.

## 13. Return Value

A successful export returns a named list:

| Field | Description |
| --- | --- |
| `status` | `SUCCESS` for completed export |
| `study_id` | Study identifier |
| `run_id` | Run identifier |
| `output_dir` | Final normalized run directory |
| `available_domains` | Available domains in supported order |
| `skipped_reports` | NULL reports skipped during enabled report export |
| `files` | Complete registered file inventory including published paths |
| `manifest_path` | Published manifest path, or NULL when disabled |
| `domain_metrics` | Per-domain metrics data frame |
| `export_summary` | One-row export summary data frame |

The export summary contains `study_id`, `run_id`, `status`, `pipeline_status`, `mapping_mode`, `generated_domains`, `exported_datasets`, `exported_reports`, `exported_metadata_files`, `exported_files`, `total_records`, `unique_subjects`, `total_size_bytes`, `integrity_verified`, `started_at`, `finished_at`, and `duration_seconds`.

Export success is distinct from pipeline success: an explicitly permitted non-success pipeline result may still be exported successfully. The original pipeline status remains recorded in the export summary and manifest (when enabled). `integrity_verified` reflects whether the optional verification was enabled and completed on a successful return.

## 14. Usage Examples

The following examples assume `result` is an existing valid pipeline result. Each example uses a distinct run identifier; choose unused identifiers when repeating them.

### 14.1. Full export

```r
exported <- export_sdtm_results(
  result = result,
  output_dir = "outputs",
  run_id = "demo_full_001",
  verbose = TRUE
)

exported$export_summary
exported$files
exported$domain_metrics
```

### 14.2. Reports and manifest only

```r
reports_only <- export_sdtm_results(
  result = result,
  run_id = "demo_reports_001",
  export_datasets = FALSE
)
```

### 14.3. Datasets only

```r
datasets_only <- export_sdtm_results(
  result = result,
  run_id = "demo_datasets_001",
  export_reports = FALSE,
  export_manifest = FALSE
)
```

### 14.4. Export a non-success pipeline result for investigation

```r
# failed_result must still satisfy the exporter's input requirements.
diagnostic_export <- export_sdtm_results(
  result = failed_result,
  run_id = "demo_diagnostic_001",
  allow_failed = TRUE
)
```

### 14.5. Export a reviewed warning-only result

```r
# warning_result is an existing pipeline result with SUCCESS_WITH_WARNINGS.
stopifnot(identical(warning_result$status, "SUCCESS_WITH_WARNINGS"))
subset(warning_result$quality_report, status == "WARN")

# Run only after the findings have been reviewed.
warning_export <- export_sdtm_results(
  result = warning_result,
  run_id = "demo_reviewed_warnings_001",
  allow_failed = TRUE
)
warning_export$export_summary
```

The option deliberately permits export without reclassifying the findings.
It is not a data quality waiver or a substitute for validation.

### 14.6. Independently inspect exported checksums

```r
observed <- unname(tools::md5sum(exported$files$path))
stopifnot(identical(observed, exported$files$md5))
```

## 15. Automated Testing and Verification

The relevant test suites are `tests/testthat/test-export-sdtm-results.R` and `tests/testthat/test-sdtm-pipeline.R`. The following commands run focused tests and package-wide checks from the project root:

```r
devtools::load_all()
devtools::test(filter = "^export-sdtm-results$")
devtools::test(filter = "^sdtm-pipeline$")
devtools::test()
devtools::check()
```

Recommended regression coverage includes full and partial domain exports, export flags, invalid result structures, failed pipeline status handling, duplicate run identifiers, file inventories, manifest consistency, checksum verification, and cleanup on failure. This list describes verification targets rather than asserting that every scenario is covered by the current test suite.

## 16. Limitations and Scope

- CSV files do not preserve all R-specific types, attributes, or distinctions between missing and empty values.
- The exporter does not generate SAS XPT files, Define-XML, or regulatory submission packages.
- The manifest provides execution context, not a complete reproducibility guarantee: it does not independently capture raw input hashes, mapping file hashes, Git commit IDs, or a full dependency lockfile.
- File checksums do not prove clinical correctness, authenticity, or regulatory compliance.
- Run identifiers are not globally unique; collisions are rejected rather than automatically resolved.
- Filesystem locking and cleanup are best-effort operational safeguards, not crash-proof transaction management.
- Exported reports may contain failed or skipped rules; successful export does not imply successful clinical validation.

## 17. Related Implementation and Documentation

| File | Responsibility |
| --- | --- |
| `R/export_sdtm_results.R` | Export orchestration and integrity checks |
| `R/run_sdtm_pipeline.R` | Unified pipeline execution |
| `R/validate_sdtm.R` | Multi-domain structural validation |
| `R/check_data_quality.R` | Clinical data quality assessment |
| `tests/testthat/test-export-sdtm-results.R` | Export regression tests |
| `tests/testthat/test-sdtm-pipeline.R` | Pipeline integration tests |

Related documentation: [Multi-Domain Pipeline](multi-domain-pipeline.md), [Clinical Data Quality](clinical-data-quality.md), and [Metadata-Driven Mapping Engine](metadata-mapping-engine.md).
