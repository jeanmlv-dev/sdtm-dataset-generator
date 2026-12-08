
#' Run a Unified Multi-Domain SDTM Pipeline
#'
#' Orchestrates the generation, structural validation, and clinical
#' data quality assessment of synthetic SDTM-like clinical datasets.
#'
#' The pipeline generates the Demographics (DM) domain first and uses
#' it as the subject reference for Adverse Events (AE), Vital Signs
#' (VS), and Laboratory Test Results (LB).
#'
#' Both legacy and metadata-driven generation workflows are supported.
#'
#' @param raw_dm A data.frame containing raw demographics data.
#' @param raw_ae A data.frame containing raw adverse event data,
#'   or NULL to skip the AE domain.
#' @param raw_vs A data.frame containing raw vital signs data,
#'   or NULL to skip the VS domain.
#' @param raw_lb A data.frame containing raw laboratory data,
#'   or NULL to skip the LB domain.
#' @param study_id A non-empty character string identifying the study.
#' @param mapping_dir Optional directory containing domain-specific
#'   metadata mapping CSV files. When NULL, legacy generation is used.
#' @param strict Logical. When TRUE, structural validation failures
#'   and critical clinical data quality failures stop execution.
#'   When FALSE, validation findings are returned in the result.
#' @param run_quality_checks Logical. Whether to execute the clinical
#'   data quality engine after structural validation.
#' @param verbose Logical. Whether to display pipeline progress.
#'
#' @return A named list containing:
#' \describe{
#'   \item{status}{Overall pipeline execution status.}
#'   \item{study_id}{Study identifier.}
#'   \item{mapping_mode}{Legacy or metadata-driven execution mode.}
#'   \item{datasets}{Generated DM, AE, VS, and LB datasets.}
#'   \item{validation_report}{Multi-domain structural validation report.}
#'   \item{quality_report}{Clinical data quality report, when enabled.}
#'   \item{domain_summary}{Record counts and execution metrics by domain.}
#'   \item{execution_summary}{Overall pipeline execution metrics.}
#' }
#'
#' @details
#' Pipeline execution follows these stages:
#'
#' \enumerate{
#'   \item Validate pipeline configuration and input datasets.
#'   \item Resolve domain-specific metadata mapping files.
#'   \item Generate the mandatory DM domain.
#'   \item Generate the requested dependent domains.
#'   \item Execute multi-domain structural validation.
#'   \item Execute optional clinical data quality checks.
#'   \item Consolidate datasets, reports, and execution metrics.
#' }
#'
#' When metadata-driven execution is enabled, the mapping directory
#' must contain the corresponding mapping CSV file for each requested
#' domain:
#'
#' \itemize{
#'   \item dm_mapping.csv
#'   \item ae_mapping.csv
#'   \item vs_mapping.csv
#'   \item lb_mapping.csv
#' }
#'
#' Missing mapping files are treated as configuration errors.
#' The pipeline never silently falls back to legacy execution.
#'
#' Generation and configuration errors always stop execution,
#' regardless of the strict argument.
#'
#' In non-strict mode, structural and clinical quality findings
#' are returned for investigation.
#'
#' Clinical quality checks are not executed when structural
#' validation has failed.
#'
#' This pipeline processes synthetic demonstration data.
#' It does not establish full CDISC SDTM compliance and is not
#' intended for regulatory submission without additional validation.
#'
#' @export
run_sdtm_pipeline <- function(
    raw_dm,
    raw_ae = NULL,
    raw_vs = NULL,
    raw_lb = NULL,
    study_id,
    mapping_dir = NULL,
    strict = TRUE,
    run_quality_checks = TRUE,
    verbose = FALSE
) {

  # =========================================================
  # 1. Initialize execution tracking
  # =========================================================

  pipeline_started_at <- Sys.time()

  pipeline_start <- proc.time()[["elapsed"]]

  elapsed_seconds <- function(start) {
    as.numeric(proc.time()[["elapsed"]] - start)
  }

  log_message <- function(...) {
    if (isTRUE(verbose)) {
      message(
        "[SDTM PIPELINE] ",
        paste0(...)
      )
    }
  }

  # =========================================================
  # 2. Validate pipeline configuration
  # =========================================================

  validate_flag <- function(value, label) {

    if (
      !is.logical(value) ||
      length(value) != 1L ||
      is.na(value)
    ) {
      stop(
        paste0(label, " must be TRUE or FALSE."),
        call. = FALSE
      )
    }

    invisible(TRUE)
  }

  validate_flag(strict, "strict")

  validate_flag(
    run_quality_checks,
    "run_quality_checks"
  )

  validate_flag(verbose, "verbose")

  if (
    !is.character(study_id) ||
    length(study_id) != 1L ||
    is.na(study_id) ||
    !nzchar(trimws(study_id))
  ) {
    stop(
      "study_id must be a non-empty string.",
      call. = FALSE
    )
  }

  log_message("Starting pipeline for study ", study_id)

  # =========================================================
  # 3. Validate raw input datasets
  # =========================================================

  raw_inputs <- list(
    DM = raw_dm,
    AE = raw_ae,
    VS = raw_vs,
    LB = raw_lb
  )

  if (
    !is.data.frame(raw_dm) ||
    nrow(raw_dm) == 0L
  ) {
    stop(
      "raw_dm must be a non-empty data.frame.",
      call. = FALSE
    )
  }

  for (domain in c("AE", "VS", "LB")) {

    input <- raw_inputs[[domain]]

    if (!is.null(input) && !is.data.frame(input)) {
      stop(
        paste0(
          "raw_",
          tolower(domain),
          " must be a data.frame or NULL."
        ),
        call. = FALSE
      )
    }
  }

  requested_domains <- names(raw_inputs)[
    !vapply(raw_inputs, is.null, logical(1))
  ]

  skipped_domains <- setdiff(
    names(raw_inputs),
    requested_domains
  )

  log_message(
    "Requested domains: ",
    paste(requested_domains, collapse = ", ")
  )

  if (length(skipped_domains) > 0L) {
    log_message(
      "Skipped domains: ",
      paste(skipped_domains, collapse = ", ")
    )
  }

  # =========================================================
  # 4. Resolve mapping configuration
  # =========================================================

  mapping_mode <- if (is.null(mapping_dir)) {
    "legacy"
  } else {
    "metadata"
  }

  mapping_paths <- list(
    DM = NULL,
    AE = NULL,
    VS = NULL,
    LB = NULL
  )

  if (!is.null(mapping_dir)) {

    if (
      !is.character(mapping_dir) ||
      length(mapping_dir) != 1L ||
      is.na(mapping_dir) ||
      !nzchar(trimws(mapping_dir))
    ) {
      stop(
        "mapping_dir must be a non-empty directory path.",
        call. = FALSE
      )
    }

    if (!dir.exists(mapping_dir)) {
      stop(
        paste0(
          "Mapping directory does not exist: ",
          mapping_dir
        ),
        call. = FALSE
      )
    }

    for (domain in requested_domains) {

      mapping_file <- file.path(
        mapping_dir,
        paste0(
          tolower(domain),
          "_mapping.csv"
        )
      )

      if (
        !file.exists(mapping_file) ||
        dir.exists(mapping_file)
      ) {
        stop(
          paste0(
            "Missing mapping file for domain ",
            domain,
            ": ",
            mapping_file
          ),
          call. = FALSE
        )
      }

      mapping_paths[domain] <- list(mapping_file)
    }
  }

  log_message("Mapping mode: ", mapping_mode)

  # =========================================================
  # 5. Initialize domain execution summary
  # =========================================================

  domain_summary <- data.frame(
    domain = names(raw_inputs),
    requested = names(raw_inputs) %in% requested_domains,
    input_records = vapply(
      raw_inputs,
      function(input) {
        if (is.null(input)) {
          return(0L)
        }

        as.integer(nrow(input))
      },
      integer(1)
    ),
    output_records = rep(NA_integer_, 4L),
    unique_subjects = rep(NA_integer_, 4L),
    mapping_mode = rep(mapping_mode, 4L),
    mapping_file = vapply(
      mapping_paths,
      function(path) {
        if (is.null(path)) {
          return(NA_character_)
        }

        path
      },
      character(1)
    ),
    status = ifelse(
      names(raw_inputs) %in% requested_domains,
      "PENDING",
      "SKIPPED"
    ),
    duration_seconds = rep(NA_real_, 4L),
    stringsAsFactors = FALSE
  )

  # =========================================================
  # 6. Define contextual execution helper
  # =========================================================

  execute_stage <- function(stage, action) {

    log_message("Starting stage: ", stage)

    result <- tryCatch(
      action(),
      error = function(error) {
        stop(
          paste0(
            "SDTM pipeline failed at ",
            stage,
            ": ",
            conditionMessage(error)
          ),
          call. = FALSE
        )
      }
    )

    log_message("Completed stage: ", stage)

    result
  }

  # =========================================================
  # 7. Define domain generation helper
  # =========================================================

  execute_domain <- function(domain, generator) {

    domain_start <- proc.time()[["elapsed"]]

    dataset <- execute_stage(
      paste0(domain, " generation"),
      generator
    )

    if (!is.data.frame(dataset)) {
      stop(
        paste0(
          domain,
          " generator did not return a data.frame."
        ),
        call. = FALSE
      )
    }

    if (!"USUBJID" %in% names(dataset)) {
      stop(
        paste0(
          domain,
          " output does not contain USUBJID."
        ),
        call. = FALSE
      )
    }

    if (nrow(dataset) != nrow(raw_inputs[[domain]])) {
      stop(
        paste0(
          domain,
          " input and output record counts do not match."
        ),
        call. = FALSE
      )
    }

    list(
      dataset = dataset,
      output_records = as.integer(nrow(dataset)),
      unique_subjects = as.integer(
        length(
          unique(
            dataset$USUBJID[!is.na(dataset$USUBJID)]
          )
        )
      ),
      duration_seconds = elapsed_seconds(domain_start)
    )
  }

  # =========================================================
  # 8. Define domain summary update helper
  # =========================================================

  update_domain_summary <- function(
      summary,
      domain,
      result
  ) {

    index <- match(domain, summary$domain)

    summary$output_records[index] <-
      result$output_records

    summary$unique_subjects[index] <-
      result$unique_subjects

    summary$duration_seconds[index] <-
      result$duration_seconds

    summary$status[index] <- "SUCCESS"

    summary
  }

  # =========================================================
  # 9. Generate mandatory DM domain
  # =========================================================

  dm_result <- execute_domain(
    "DM",
    function() {
      generate_dm(
        raw_data = raw_dm,
        study_id = study_id,
        mapping_path = mapping_paths$DM
      )
    }
  )

  dm <- dm_result$dataset

  domain_summary <- update_domain_summary(
    domain_summary,
    "DM",
    dm_result
  )

  # =========================================================
  # 10. Initialize dependent domains
  # =========================================================

  ae <- NULL
  vs <- NULL
  lb <- NULL

  # =========================================================
  # 11. Generate AE domain
  # =========================================================

  if (!is.null(raw_ae)) {

    ae_result <- execute_domain(
      "AE",
      function() {
        generate_ae(
          raw_data = raw_ae,
          dm = dm,
          mapping_path = mapping_paths$AE
        )
      }
    )

    ae <- ae_result$dataset

    domain_summary <- update_domain_summary(
      domain_summary,
      "AE",
      ae_result
    )
  }

  # =========================================================
  # 12. Generate VS domain
  # =========================================================

  if (!is.null(raw_vs)) {

    vs_result <- execute_domain(
      "VS",
      function() {
        generate_vs(
          raw_data = raw_vs,
          dm = dm,
          mapping_path = mapping_paths$VS
        )
      }
    )

    vs <- vs_result$dataset

    domain_summary <- update_domain_summary(
      domain_summary,
      "VS",
      vs_result
    )
  }

  # =========================================================
  # 13. Generate LB domain
  # =========================================================

  if (!is.null(raw_lb)) {

    lb_result <- execute_domain(
      "LB",
      function() {
        generate_lb(
          raw_data = raw_lb,
          dm = dm,
          mapping_path = mapping_paths$LB
        )
      }
    )

    lb <- lb_result$dataset

    domain_summary <- update_domain_summary(
      domain_summary,
      "LB",
      lb_result
    )
  }

  # =========================================================
  # 14. Consolidate generated datasets
  # =========================================================

  datasets <- list(
    DM = dm,
    AE = ae,
    VS = vs,
    LB = lb
  )

  log_message("Domain generation completed.")

  # =========================================================
  # 15. Execute multi-domain structural validation
  # =========================================================

  validation_start <- proc.time()[["elapsed"]]

  validation_report <- execute_stage(
    "structural validation",
    function() {
      validate_sdtm(
        dm = dm,
        ae = ae,
        vs = vs,
        lb = lb,
        strict = FALSE
      )
    }
  )

  validation_duration <- elapsed_seconds(
    validation_start
  )

  if (
    !is.data.frame(validation_report) ||
    !"status" %in% names(validation_report) ||
    nrow(validation_report) == 0L ||
    anyNA(validation_report$status) ||
    any(!validation_report$status %in%
          c("PASS", "FAIL", "SKIP"))
  ) {
    stop(
      "Structural validation returned an invalid report.",
      call. = FALSE
    )
  }

  validation_failures <- sum(
    validation_report$status == "FAIL"
  )

  validation_passes <- sum(
    validation_report$status == "PASS"
  )

  validation_skipped <- sum(
    validation_report$status == "SKIP"
  )

  log_message(
    "Structural validation: ",
    validation_passes,
    " passed, ",
    validation_failures,
    " failed, ",
    validation_skipped,
    " skipped."
  )

  if (strict && validation_failures > 0L) {
    stop(
      paste0(
        "SDTM pipeline structural validation failed: ",
        validation_failures,
        " check(s) failed."
      ),
      call. = FALSE
    )
  }

  # =========================================================
  # 16. Initialize clinical quality metrics
  # =========================================================

  quality_report <- NULL

  quality_duration <- NA_real_

  quality_errors <- NA_integer_

  quality_warnings <- NA_integer_

  quality_passes <- NA_integer_

  quality_skipped <- NA_integer_

  quality_status <- "DISABLED"

  # =========================================================
  # 17. Execute clinical data quality assessment
  # =========================================================

  if (
    run_quality_checks &&
    validation_failures == 0L
  ) {

    quality_start <- proc.time()[["elapsed"]]

    quality_report <- execute_stage(
      "clinical data quality assessment",
      function() {
        check_data_quality(
          dm = dm,
          ae = ae,
          vs = vs,
          lb = lb,
          strict = FALSE
        )
      }
    )

    quality_duration <- elapsed_seconds(
      quality_start
    )

    if (
      !is.data.frame(quality_report) ||
      !all(
        c("status", "severity") %in%
          names(quality_report)
      ) ||
      nrow(quality_report) == 0L ||
      anyNA(quality_report$status) ||
      anyNA(quality_report$severity) ||
      any(!quality_report$status %in%
            c("PASS", "FAIL", "WARN", "SKIP"))
    ) {
      stop(
        "Clinical data quality engine returned an invalid report.",
        call. = FALSE
      )
    }

    quality_errors <- sum(
      quality_report$status == "FAIL"
    )

    quality_warnings <- sum(
      quality_report$status == "WARN"
    )

    quality_passes <- sum(
      quality_report$status == "PASS"
    )

    quality_skipped <- sum(
      quality_report$status == "SKIP"
    )

    quality_status <- if (quality_errors > 0L) {
      "FAILED"
    } else if (quality_warnings > 0L) {
      "WARNING"
    } else {
      "PASSED"
    }

    log_message(
      "Clinical data quality: ",
      quality_errors,
      " failed rules, ",
      quality_warnings,
      " warnings."
    )

    if (strict && quality_errors > 0L) {
      stop(
        paste0(
          "SDTM pipeline clinical data quality failed: ",
          quality_errors,
          " rule(s) failed."
        ),
        call. = FALSE
      )
    }

  } else if (
    run_quality_checks &&
    validation_failures > 0L
  ) {

    quality_status <- "SKIPPED"

    log_message(
      "Clinical data quality assessment skipped ",
      "because structural validation failed."
    )

  } else {

    log_message(
      "Clinical data quality assessment disabled."
    )
  }

  # =========================================================
  # 18. Determine overall pipeline status
  # =========================================================

  pipeline_status <- if (
    validation_failures > 0L ||
    (!is.na(quality_errors) && quality_errors > 0L)
  ) {

    "FAILED"

  } else if (
    !is.na(quality_warnings) &&
    quality_warnings > 0L
  ) {

    "SUCCESS_WITH_WARNINGS"

  } else {

    "SUCCESS"
  }

  # =========================================================
  # 19. Calculate consolidated execution metrics
  # =========================================================

  pipeline_finished_at <- Sys.time()

  total_duration <- elapsed_seconds(
    pipeline_start
  )

  generated_domains <- sum(
    domain_summary$status == "SUCCESS"
  )

  total_input_records <- sum(
    domain_summary$input_records
  )

  total_output_records <- sum(
    domain_summary$output_records,
    na.rm = TRUE
  )

  total_unique_subjects <- length(
    unique(dm$USUBJID[!is.na(dm$USUBJID)])
  )

  execution_summary <- data.frame(
    study_id = study_id,
    status = pipeline_status,
    mapping_mode = mapping_mode,
    strict = strict,
    quality_checks_enabled = run_quality_checks,
    quality_status = quality_status,
    domains_requested = length(requested_domains),
    domains_generated = generated_domains,
    domains_skipped = length(skipped_domains),
    total_input_records = total_input_records,
    total_output_records = total_output_records,
    unique_subjects = total_unique_subjects,
    validation_checks = nrow(validation_report),
    validation_passes = validation_passes,
    validation_failures = validation_failures,
    validation_skipped = validation_skipped,
    quality_checks = if (is.null(quality_report)) {
      NA_integer_
    } else {
      nrow(quality_report)
    },
    quality_passes = quality_passes,
    quality_errors = quality_errors,
    quality_warnings = quality_warnings,
    quality_skipped = quality_skipped,
    started_at = format(
      pipeline_started_at,
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    finished_at = format(
      pipeline_finished_at,
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    validation_duration_seconds = validation_duration,
    quality_duration_seconds = quality_duration,
    total_duration_seconds = total_duration,
    stringsAsFactors = FALSE
  )

  # =========================================================
  # 20. Log final execution status
  # =========================================================

  log_message(
    "Pipeline status: ",
    pipeline_status
  )

  log_message(
    "Generated domains: ",
    generated_domains
  )

  log_message(
    "Total input records: ",
    total_input_records
  )

  log_message(
    "Total output records: ",
    total_output_records
  )

  log_message(
    "Unique subjects: ",
    total_unique_subjects
  )

  log_message(
    "Execution duration: ",
    round(total_duration, 3),
    " seconds."
  )

  # =========================================================
  # 21. Return structured pipeline result
  # =========================================================

  list(
    status = pipeline_status,
    study_id = study_id,
    mapping_mode = mapping_mode,
    datasets = datasets,
    validation_report = validation_report,
    quality_report = quality_report,
    domain_summary = domain_summary,
    execution_summary = execution_summary
  )
}
