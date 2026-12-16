# SDTM Dataset Generator

[![R](https://img.shields.io/badge/R-4.5%2B-276DC3?logo=r&logoColor=white)](https://www.r-project.org/)
[![CDISC](https://img.shields.io/badge/CDISC-SDTM-blue)](https://www.cdisc.org/standards/foundational/sdtm)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE.md)
[![Version](https://img.shields.io/badge/version-0.1.0.9000-green)](DESCRIPTION)
[![R-CMD-check](https://github.com/jeanmlv-dev/sdtm-dataset-generator/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/jeanmlv-dev/sdtm-dataset-generator/actions/workflows/R-CMD-check.yaml)

**Metadata-driven clinical data standardization, validation, and reporting in R.**

A modular R package (`sdtmgenerator`) for transforming synthetic clinical trial data into SDTM-like datasets through metadata-driven mapping, cross-domain validation, clinical data quality assessment, and traceable result export.

[Getting Started](#getting-started) · [Architecture](#project-architecture) · [Package Vignettes](#package-vignettes) · [Technical Documentation](#technical-documentation) · [Scope and Limitations](#scope-and-limitations)

## Overview

The **SDTM Dataset Generator** is an R package demonstrating clinical statistical programming, clinical data engineering, and software engineering practices using exclusively synthetic clinical trial data.

The framework supports four domains and provides a unified workflow from raw data ingestion to standardized datasets, rule-level quality reports, and traceable execution artifacts. It implements selected CDISC SDTM conventions rather than a complete regulatory submission system.

## Key Features

- Four domain-specific generators: DM, AE, VS, and LB.
- Configurable CSV-based metadata mapping and legacy mapping support.
- Unified multi-domain pipeline with optional dependent domains.
- Structural validation, cross-domain subject consistency, and record count reconciliation.
- Rule-based clinical data quality assessment with severity and applicability reporting.
- Strict execution and non-strict diagnostic workflows.
- Automated CSV export and JSON execution manifests.
- Run isolation, export locking, staged publication, and MD5 integrity verification.
- Automated unit, integration, and end-to-end tests with GitHub Actions CI.
- Roxygen2 API documentation, executable R Markdown vignettes, and reproducible dependency management with `renv`.

## Project Architecture

```mermaid
flowchart TD
    A[Raw Synthetic Clinical CSV Data] --> B[Input Data Frames]
    B --> C[Unified SDTM Pipeline]
    M[CSV Mapping Specifications] --> C
    C --> D[DM Generation]
    D --> E[Optional AE Generation]
    D --> F[Optional VS Generation]
    D --> G[Optional LB Generation]
    D --> H[Cross-Domain Structural Validation]
    E --> H
    F --> H
    G --> H
    H --> I[Clinical Data Quality Assessment when eligible]
    H --> J[Pipeline Result]
    I --> J
    J --> K[Result Export]
    K --> L[SDTM-like CSV Datasets]
    K --> N[Validation and Quality Reports]
    K --> O[JSON Run Manifest]
```

Generation, validation, quality assessment, and export are separate responsibilities. DM provides the subject-level reference for dependent domains. The exporter is invoked separately from the unified pipeline.

## Implemented Domains

| Domain | Description | Availability | Mapping specification |
| --- | --- | --- | --- |
| DM | Demographics | Required | [DM](docs/dm-mapping.md) |
| AE | Adverse Events | Optional | [AE](docs/ae-mapping.md) |
| VS | Vital Signs | Optional | [VS](docs/vs-mapping.md) |
| LB | Laboratory Test Results | Optional | [LB](docs/lb-mapping.md) |

Each domain has dedicated generation and validation functions. DM includes subject identifiers, study and site identifiers, reference start date, age, sex, and planned treatment arm variables. The domain specifications describe the implemented variable subsets and transformations.

## Metadata-Driven Mapping

Mapping specifications in `inst/mappings/` externalize selected source-to-target transformations and controlled value mappings. The reusable `read_mapping()`, `validate_mapping()`, and `apply_mapping()` functions support configurable domain generation while keeping domain-specific derivations in R.

The unified pipeline supports legacy mapping when `mapping_dir = NULL` and metadata-driven mapping when a mapping directory is provided.

See [Metadata-Driven Mapping Engine](docs/metadata-mapping-engine.md).

## Getting Started

### Prerequisites

- R 4.5 or later
- Git
- Compatible Rtools installation on Windows, if required
- Pandoc for building the package vignettes

### 1. Clone the repository

```bash
git clone https://github.com/jeanmlv-dev/sdtm-dataset-generator.git
cd sdtm-dataset-generator
```

### 2. Restore dependencies and load the package

From an R session in the repository root:

```r
renv::restore()
devtools::load_all(export_all = FALSE)
```

### 3. Load synthetic clinical data

```r
read_raw_data <- function(path) {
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

raw_dm <- read_raw_data("inst/extdata/raw_dm.csv")
raw_ae <- read_raw_data("inst/extdata/raw_ae.csv")
raw_vs <- read_raw_data("inst/extdata/raw_vs.csv")
raw_lb <- read_raw_data("inst/extdata/raw_lb.csv")
```

### 4. Execute the unified pipeline

```r
result <- run_sdtm_pipeline(
  raw_dm = raw_dm,
  raw_ae = raw_ae,
  raw_vs = raw_vs,
  raw_lb = raw_lb,
  study_id = "STUDY001",
  mapping_dir = "inst/mappings",
  strict = FALSE,
  run_quality_checks = TRUE,
  verbose = TRUE
)

result$status
result$domain_summary
result$execution_summary
head(result$datasets$DM)
```

This example uses non-strict mode to inspect findings. For workflows requiring rejection of failed structural or clinical quality checks, use `strict = TRUE` (the default). Configuration and runtime errors can terminate execution in either mode.

### 5. Inspect validation and quality findings

```r
subset(result$validation_report, status == "FAIL")

if (!is.null(result$quality_report)) {
  subset(result$quality_report, status %in% c("FAIL", "WARN"))
}
```

### 6. Export results

```r
if (identical(result$status, "SUCCESS")) {
  exported <- export_sdtm_results(
    result = result,
    output_dir = "outputs",
    verify_integrity = TRUE,
    verbose = TRUE
  )

  exported$export_summary
  exported$files
  exported$manifest_path
} else {
  message("Review pipeline findings before exporting: ", result$status)
}
```

The exporter rejects non-success statuses by default, including `SUCCESS_WITH_WARNINGS`. After reviewing findings, `allow_failed = TRUE` can be used for an intentional diagnostic export; it does not bypass other export validation requirements.

### DM-only execution

```r
dm_result <- run_sdtm_pipeline(
  raw_dm = raw_dm,
  study_id = "STUDY001"
)
```

The original standalone DM workflow also remains available:

```r
dm_legacy <- run_dm_pipeline(
  input_path = "inst/extdata/raw_dm.csv",
  study_id = "STUDY001",
  output_dir = "outputs"
)
```

## Package Vignettes

Three executable tutorials complement the technical reference documentation.

| Tutorial | Description |
| --- | --- |
| [Getting Started](vignettes/getting-started.Rmd) | Load synthetic data, execute the unified pipeline, and inspect datasets and reports |
| [Metadata-Driven Mapping](vignettes/metadata-driven-mapping.Rmd) | Explore mapping specifications, transformations, terminology, and domain integration |
| [Clinical Data Quality](vignettes/clinical-data-quality.Rmd) | Distinguish structural validation from clinical quality assessment and interpret rule-level findings |

To build and install the package with its vignettes from the repository root (after restoring dependencies and making Pandoc available):

```r
devtools::install(build_vignettes = TRUE)
```

In a fresh R session using the installed package:

```r
browseVignettes("sdtmgenerator")
vignette("getting-started", package = "sdtmgenerator")
vignette("metadata-driven-mapping", package = "sdtmgenerator")
vignette("clinical-data-quality", package = "sdtmgenerator")
```

## Validation and Clinical Data Quality

| Layer | Responsibility |
| --- | --- |
| Input and domain validation | Required variables, supported values, identifiers, dates, and domain structure |
| Cross-domain validation | Structural consistency and subject references across available domains |
| Clinical data quality | Rule-based completeness, keys, references, dates, study days, sequences, and domain-specific plausibility checks |
| Export integrity | File existence, size, and MD5 checksum verification |

The quality engine produces a non-destructive rule-level report with rule identifiers, severity, status, counts, and affected row positions. Unavailable domains and inapplicable checks are handled explicitly. Clinical quality assessment runs only when enabled and structural validation has no failures.

Strict mode rejects failed structural or clinical quality checks. Warnings may produce `SUCCESS_WITH_WARNINGS`. A successful status does not imply that all checks were applicable or that quality assessment was enabled.

See [Multi-Domain Pipeline](docs/multi-domain-pipeline.md) and [Clinical Data Quality Engine](docs/clinical-data-quality.md).

## Automated Reporting and Outputs

A complete export with all four domains and all reports available produces the following illustrative directory structure:

```text
outputs/
└── STUDY001/
    └── run_YYYYMMDD_HHMMSS/
        ├── datasets/
        │   ├── dm.csv
        │   ├── ae.csv
        │   ├── vs.csv
        │   └── lb.csv
        ├── reports/
        │   ├── validation_report.csv
        │   ├── quality_report.csv
        │   ├── domain_summary.csv
        │   └── execution_summary.csv
        └── metadata/
            └── run_manifest.json
```

The manifest records study and run identifiers, package and runtime information, mapping mode, export configuration, domain metrics, execution summaries, and dataset/report file checksums. The returned file inventory also includes the manifest itself.

Existing run directories are not overwritten. Files are staged before publication, and optional integrity verification checks file sizes and MD5 checksums before and after publication. Unavailable domains and reports are skipped.

See [Automated Reporting and Result Export](docs/automated-reporting.md).

## Testing and Quality Assurance

```r
devtools::test()
devtools::check()
```

| Local development milestone | Result |
| --- | --- |
| Automated test expectations | 1,188 passed |
| Test failures / warnings / skips | 0 / 0 / 0 |
| Most recently demonstrated R CMD check errors / warnings / notes | 0 / 0 / 0 |

These are recorded local development results from separate runs, not live CI metrics. The GitHub Actions badge reflects the workflow status on GitHub.

Test coverage includes domain generation, metadata mapping, structural validation, clinical quality rules, optional domains, unified execution, and result export. R CMD check evaluates package installation, dependencies, documentation, examples, tests, and vignette rebuilding.

## Technology Stack

| Component | Technology |
| --- | --- |
| Programming | R |
| Clinical data conventions | Selected CDISC SDTM conventions |
| Data structures | tibble, data.frame |
| CSV ingestion and export | readr |
| JSON metadata | jsonlite |
| Automated testing | testthat |
| Documentation | Roxygen2, Markdown, Mermaid |
| Executable tutorials | R Markdown, knitr, Pandoc |
| Package development | devtools |
| Dependency management | renv |
| Continuous integration | GitHub Actions, R CMD check |
| Version control | Git and GitHub |

## Project Structure

```text
sdtm-dataset-generator/
├── .github/workflows/          # Continuous integration
├── R/
│   ├── generate_*.R            # Domain generators
│   ├── validate_*.R            # Domain and cross-domain validation
│   ├── read_mapping.R
│   ├── validate_mapping.R
│   ├── apply_mapping.R
│   ├── check_data_quality.R
│   ├── run_*_pipeline.R        # Domain and unified pipelines
│   ├── export_sdtm_results.R
│   └── utils.R
├── docs/                       # Technical documentation
├── inst/
│   ├── extdata/                # Synthetic raw CSV fixtures
│   └── mappings/               # Domain mapping specifications
├── man/                        # Generated R documentation
├── scripts/                    # Demonstration scripts
├── tests/testthat/             # Automated tests and fixtures
├── vignettes/                   # Executable package tutorials
├── renv/
├── DESCRIPTION
├── NAMESPACE
├── LICENSE
├── LICENSE.md
├── renv.lock
└── README.md
```

## Technical Documentation

| Document | Description |
| --- | --- |
| [DM Mapping](docs/dm-mapping.md) | Demographics specification |
| [AE Mapping](docs/ae-mapping.md) | Adverse events specification |
| [VS Mapping](docs/vs-mapping.md) | Vital signs specification |
| [LB Mapping](docs/lb-mapping.md) | Laboratory results specification |
| [Metadata-Driven Mapping Engine](docs/metadata-mapping-engine.md) | Configurable transformations and metadata validation |
| [Multi-Domain Pipeline](docs/multi-domain-pipeline.md) | Orchestration, configuration, and execution results |
| [Clinical Data Quality Engine](docs/clinical-data-quality.md) | Quality rules, severity, and report interpretation |
| [Automated Reporting](docs/automated-reporting.md) | Export, manifests, integrity, and failure handling |

## Reproducibility and Traceability

The `renv.lock` file records project dependency versions. Synthetic fixtures and mapping specifications support repeatable demonstrations. Run manifests and file inventories provide execution traceability and accidental corruption detection.

Generated outputs are intended to be recreated locally rather than committed. Manifests do not independently guarantee exact reproducibility of every input, mapping file, or computational environment. MD5 checksums are not cryptographic authentication.

## Project Roadmap

### Phase 1 — Project Foundation

- [x] R package architecture and dependency management
- [x] DM generation, validation, and standalone pipeline
- [x] Automated tests and Roxygen2 documentation
- [x] MIT license

### Phase 2 — Multi-Domain Expansion

- [x] GitHub Actions CI configuration
- [x] AE, VS, and LB domain implementation
- [x] Metadata-driven mapping engine
- [x] Cross-domain structural validation
- [x] Unified multi-domain execution pipeline

### Phase 3 — Advanced Clinical Data Engineering

- [x] Clinical data quality engine
- [x] Automated reporting and result export
- [x] JSON run manifest and file integrity verification
- [x] Integration and end-to-end testing
- [x] Technical documentation
- [x] Package vignettes

### Phase 4 — Professional Documentation and Release

- [x] Executable tutorials for pipeline usage, mapping, and clinical data quality
- [ ] Final documentation and release validation
- [ ] Version 1.0.0 release

### Future Enhancements — Beyond v1.0.0

- Expanded controlled terminology integration
- Expanded SDTM metadata and conformance validation
- SAS XPT dataset export

Future enhancements are outside the scope of the initial stable release.

## Scope and Limitations

This independent educational and professional portfolio project uses exclusively synthetic clinical trial data. No confidential clinical trial data or proprietary employer datasets are included.

The framework demonstrates selected SDTM mapping conventions and validation rules. It does not establish full CDISC SDTM compliance, formal validation against official CDISC conformance rules, clinical diagnostic validity, or regulatory submission readiness. CSV exports do not preserve all R-specific column types and are not regulatory submission datasets.

## License

This project is licensed under the MIT License. See [LICENSE.md](LICENSE.md).

---

## Author

**Jean Mendes**

Statistical Programming · Data Science · Data Analytics & Engineering · Machine Learning

[GitHub](https://github.com/jeanmlv-dev) · [LinkedIn](https://www.linkedin.com/in/jeanmlv/)
