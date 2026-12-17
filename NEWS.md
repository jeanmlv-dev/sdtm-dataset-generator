# sdtmgenerator 1.0.0
First major release of the SDTM Dataset Generator, an R package for
reproducible transformation, validation, and reporting of synthetic
clinical trial data using selected CDISC SDTM conventions.
## Domain generation and validation
- Introduces four SDTM-like domains: Demographics (DM), Adverse Events
  (AE), Vital Signs (VS), and Laboratory Test Results (LB).
- Provides dedicated generation, validation, and domain-level pipeline
  functions for each supported domain.
- Supports subject-level linkage to DM, deterministic record sequencing,
  study-day derivation, complete ISO 8601 calendar dates, and
  domain-specific structural and consistency checks.
- Includes demonstration terminology dictionaries, vital signs unit
  standardization, and laboratory reference-range indicators.
## Metadata-driven mapping
- Introduces the reusable read_mapping(), validate_mapping(), and
  apply_mapping() functions for external CSV-based mapping specifications.
- Supports five explicit transformations: direct, constant,
  study_id, numeric, and terminology_map.
- Includes 43 mapping rules across the four packaged domain specifications.
- Validates mapping schemas, target uniqueness, required values, source
  compatibility, transformation parameters, and terminology coverage.
- Preserves the existing programmatic generation paths when metadata
  mapping is not requested.
- Combines declarative mappings with domain-specific R derivations.
  Canonical DM fields and protected clinical derivation inputs remain
  subject to generator-specific logic.
## Unified multi-domain pipeline
- Introduces run_sdtm_pipeline() as a unified interface for DM, AE, VS,
  and LB generation, structural validation, and optional quality assessment.
- Requires DM and supports any combination of the three optional domains.
- Supports both legacy and metadata-driven execution, with explicit
  errors for missing mapping files rather than silent fallback.
- Adds strict and non-strict validation workflows, record reconciliation,
  per-domain execution summaries, and overall pipeline status reporting.
- Introduces validate_sdtm() for consolidated structural and
  cross-domain validation, including study and subject reference checks.
## Clinical data quality
- Introduces check_data_quality() with 97 rule instances in its default
  configuration across seven quality dimensions: completeness, uniqueness,
  referential integrity, consistency, validity, temporal integrity,
  and clinical plausibility.
- Provides rule-level findings with PASS, FAIL, WARN, and SKIP statuses,
  severity classifications, affected record counts, and row positions.
- Retains skipped rules for unavailable optional domains and handles
  rule eligibility explicitly.
- Supports configurable illustrative vital signs plausibility bounds.
- Separates structural failures, quality errors, and review warnings.
## Automated reporting and result export
- Introduces export_sdtm_results() for exporting available domain
  datasets, validation reports, quality findings, and execution summaries.
- Supports configurable CSV output and an optional JSON reproducibility
  manifest containing execution metadata and file inventories.
- Uses isolated study/run directories, staged publication, and optional
  verification of file sizes and MD5 checksums.
- Rejects existing run directories instead of overwriting them.
- Requires explicit allow_failed = TRUE for non-success pipeline
  statuses, including SUCCESS_WITH_WARNINGS.
## Documentation, reproducibility, and testing
- Provides a package README, four domain mapping specifications, and
  technical documentation covering the mapping engine, multi-domain
  pipeline, clinical data quality, and automated reporting.
- Includes three package vignettes: Getting Started, Metadata-Driven
  Mapping, and Clinical Data Quality.
- Includes Roxygen2 API documentation and synthetic CSV example data.
- Uses testthat for unit, regression, negative-case, and integration
  testing, with GitHub Actions configured for package checks.
- Manages the project development environment through renv.
## Scope and limitations
- This release is an independent educational and professional portfolio
  implementation using synthetic clinical trial data.
- The package demonstrates selected SDTM conventions and project-specific
  validation rules; it does not establish full CDISC SDTM compliance.
- Demonstration dictionaries and plausibility bounds are not official
  controlled terminology, licensed medical coding, or clinical diagnostic
  criteria.
- CSV outputs and the reproducibility manifest do not constitute
  regulatory submission deliverables or a complete regulatory audit trail.
- SAS XPT export, Define-XML generation, and formal regulatory conformance
  validation are outside the scope of this release.