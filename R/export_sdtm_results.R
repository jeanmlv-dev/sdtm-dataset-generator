
# ============================================================
# SDTM Dataset Generator
# Automated Reporting and Result Export
# ============================================================

#' Export Multi-Domain SDTM Pipeline Results
#'
#' Exports generated SDTM-like datasets, validation reports,
#' clinical data quality reports, execution summaries, and
#' reproducibility metadata to a structured run directory.
#'
#' @param result A list returned by run_sdtm_pipeline().
#' @param output_dir Character scalar specifying the root
#'   output directory.
#' @param run_id Optional character scalar identifying the
#'   execution. When NULL, a UTC timestamp is used.
#' @param export_datasets Logical. Export generated datasets.
#' @param export_reports Logical. Export pipeline reports.
#' @param export_manifest Logical. Generate a JSON manifest.
#' @param verify_integrity Logical. Verify exported files
#'   using MD5 checksums.
#' @param allow_failed Logical. Allow export of pipeline
#'   results with a non-success status.
#' @param verbose Logical. Display export progress messages.
#'
#' @return A list containing the export status, study ID,
#'   run ID, output directory, exported file inventory,
#'   manifest path, and execution metrics.
#'
#' @details
#' Each execution is stored in an independent directory:
#'
#' \preformatted{
#' outputs/
#'   STUDY001/
#'     run_YYYYMMDD_HHMMSS/
#'       datasets/
#'       reports/
#'       metadata/
#' }
#'
#' Existing run directories are never overwritten.
#'
#' Optional domains and unavailable reports are skipped.
#' Exports are initially written to a temporary staging
#' directory and published only after successful completion.
#'
#' The manifest records execution metadata and file checksums.
#' MD5 checksums are intended for accidental corruption
#' detection, not cryptographic authentication.
#'
#' CSV exports do not preserve all R-specific column types
#' and do not constitute regulatory submission datasets.
#'
#' @export
export_sdtm_results <- function(
    result,
    output_dir = "outputs",
    run_id = NULL,
    export_datasets = TRUE,
    export_reports = TRUE,
    export_manifest = TRUE,
    verify_integrity = TRUE,
    allow_failed = FALSE,
    verbose = FALSE
) {

  # ==========================================================
  # 1. Initialize execution
  # ==========================================================

  started_at <- Sys.time()

  format_timestamp <- function(x) {
    format(
      x,
      format = "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    )
  }

  log_message <- function(...) {
    if (isTRUE(verbose)) {
      message(...)
    }
  }

  # ==========================================================
  # 2. Validate configuration
  # ==========================================================

  check_flag <- function(x, label) {
    if (
      !is.logical(x) ||
      length(x) != 1L ||
      is.na(x)
    ) {
      stop(
        paste(label, "must be TRUE or FALSE."),
        call. = FALSE
      )
    }
  }

  check_string <- function(x, label) {
    if (
      !is.character(x) ||
      length(x) != 1L ||
      is.na(x) ||
      !nzchar(trimws(x))
    ) {
      stop(
        paste(label, "must be a non-empty character scalar."),
        call. = FALSE
      )
    }
  }

  check_identifier <- function(x, label) {

    check_string(x, label)

    reserved_names <- c(
      "CON", "PRN", "AUX", "NUL",
      paste0("COM", 1:9),
      paste0("LPT", 1:9)
    )

    if (
      !grepl("^[A-Za-z0-9_-]+$", x) ||
      toupper(x) %in% reserved_names
    ) {
      stop(
        paste(
          label,
          "contains invalid or reserved path characters."
        ),
        call. = FALSE
      )
    }
  }

  check_string(output_dir, "output_dir")

  flags <- list(
    export_datasets = export_datasets,
    export_reports = export_reports,
    export_manifest = export_manifest,
    verify_integrity = verify_integrity,
    allow_failed = allow_failed,
    verbose = verbose
  )

  for (flag_name in names(flags)) {
    check_flag(flags[[flag_name]], flag_name)
  }

  if (!any(c(
    export_datasets,
    export_reports,
    export_manifest
  ))) {
    stop(
      "At least one export option must be enabled.",
      call. = FALSE
    )
  }

  # ==========================================================
  # 3. Validate pipeline result structure
  # ==========================================================

  if (!is.list(result) || is.data.frame(result)) {
    stop(
      "result must be a pipeline result list.",
      call. = FALSE
    )
  }

  required_fields <- c(
    "status",
    "study_id",
    "mapping_mode",
    "datasets",
    "validation_report",
    "quality_report",
    "domain_summary",
    "execution_summary"
  )

  missing_fields <- setdiff(
    required_fields,
    names(result)
  )

  if (length(missing_fields) > 0L) {
    stop(
      paste(
        "Missing pipeline result fields:",
        paste(missing_fields, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (anyDuplicated(names(result))) {
    stop(
      "Duplicate pipeline result fields detected.",
      call. = FALSE
    )
  }

  check_string(result$status, "Pipeline status")
  check_string(result$mapping_mode, "Mapping mode")
  check_identifier(result$study_id, "Study ID")

  study_id <- result$study_id

  pipeline_status <- toupper(
    trimws(result$status)
  )

  success_statuses <- c(
    "SUCCESS",
    "PASS",
    "PASSED",
    "COMPLETED",
    "OK"
  )

  if (
    !allow_failed &&
    !pipeline_status %in% success_statuses
  ) {
    stop(
      paste(
        "Pipeline status does not permit export:",
        result$status
      ),
      call. = FALSE
    )
  }

  # ==========================================================
  # 4. Validate generated datasets
  # ==========================================================

  supported_domains <- c(
    "DM",
    "AE",
    "VS",
    "LB"
  )

  datasets <- result$datasets

  if (!is.list(datasets) || is.data.frame(datasets)) {
    stop(
      "Pipeline datasets must be a named list.",
      call. = FALSE
    )
  }

  if (
    is.null(names(datasets)) ||
    anyNA(names(datasets)) ||
    any(!nzchar(names(datasets)))
  ) {
    stop(
      "Pipeline datasets must have domain names.",
      call. = FALSE
    )
  }

  if (anyDuplicated(names(datasets))) {
    stop(
      "Duplicate dataset domain names detected.",
      call. = FALSE
    )
  }

  unsupported_domains <- setdiff(
    names(datasets),
    supported_domains
  )

  if (length(unsupported_domains) > 0L) {
    stop(
      paste(
        "Unsupported export domains:",
        paste(unsupported_domains, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  available_domains <- supported_domains[
    vapply(
      supported_domains,
      function(domain) {
        !is.null(datasets[[domain]])
      },
      logical(1)
    )
  ]

  if (!"DM" %in% available_domains) {
    stop(
      "DM dataset is required for export.",
      call. = FALSE
    )
  }

  check_export_table <- function(x, label) {

    if (!is.data.frame(x)) {
      stop(
        paste(label, "must be a data.frame."),
        call. = FALSE
      )
    }

    if (
      ncol(x) == 0L ||
      anyNA(names(x)) ||
      any(!nzchar(names(x))) ||
      anyDuplicated(names(x))
    ) {
      stop(
        paste(label, "has invalid column names or structure."),
        call. = FALSE
      )
    }

    unsupported_columns <- vapply(
      x,
      function(column) {
        is.list(column) || !is.null(dim(column))
      },
      logical(1)
    )

    if (any(unsupported_columns)) {
      stop(
        paste(label, "contains unsupported nested columns."),
        call. = FALSE
      )
    }
  }

  for (domain in available_domains) {

    dataset <- datasets[[domain]]

    check_export_table(
      dataset,
      paste(domain, "dataset")
    )

    required_columns <- c(
      "STUDYID",
      "DOMAIN",
      "USUBJID"
    )

    if (!all(required_columns %in% names(dataset))) {
      stop(
        paste(domain, "dataset is missing identifier columns."),
        call. = FALSE
      )
    }

    if (
      anyNA(dataset$STUDYID) ||
      any(as.character(dataset$STUDYID) != study_id)
    ) {
      stop(
        paste(domain, "contains inconsistent study identifiers."),
        call. = FALSE
      )
    }

    if (
      anyNA(dataset$DOMAIN) ||
      any(as.character(dataset$DOMAIN) != domain)
    ) {
      stop(
        paste(domain, "contains inconsistent domain identifiers."),
        call. = FALSE
      )
    }
  }

  # ==========================================================
  # 5. Validate available reports
  # ==========================================================

  reports <- list(
    validation_report = result$validation_report,
    quality_report = result$quality_report,
    domain_summary = result$domain_summary,
    execution_summary = result$execution_summary
  )

  if (export_reports) {

    for (report_name in names(reports)) {

      report <- reports[[report_name]]

      if (!is.null(report)) {
        check_export_table(
          report,
          report_name
        )
      }
    }
  }

  # ==========================================================
  # 6. Validate required dependencies
  # ==========================================================

  if (
    (export_datasets || export_reports) &&
    !requireNamespace("readr", quietly = TRUE)
  ) {
    stop(
      "Package 'readr' is required for CSV export.",
      call. = FALSE
    )
  }

  if (
    export_manifest &&
    !requireNamespace("jsonlite", quietly = TRUE)
  ) {
    stop(
      "Package 'jsonlite' is required for manifest export.",
      call. = FALSE
    )
  }

  # ==========================================================
  # 7. Generate execution identifier
  # ==========================================================

  if (is.null(run_id)) {

    run_id <- paste0(
      "run_",
      format(
        started_at,
        "%Y%m%d_%H%M%S",
        tz = "UTC"
      )
    )
  }

  check_identifier(run_id, "run_id")

  # ==========================================================
  # 8. Prepare output directories
  # ==========================================================

  create_directory <- function(path) {

    if (!dir.exists(path)) {

      created <- dir.create(
        path,
        recursive = TRUE,
        showWarnings = FALSE
      )

      if (!created && !dir.exists(path)) {
        stop(
          paste("Unable to create directory:", path),
          call. = FALSE
        )
      }
    }

    invisible(path)
  }

  create_directory(output_dir)

  output_dir <- normalizePath(
    output_dir,
    winslash = "/",
    mustWork = TRUE
  )

  study_dir <- file.path(
    output_dir,
    study_id
  )

  create_directory(study_dir)

  run_dir <- file.path(
    study_dir,
    run_id
  )

  if (file.exists(run_dir) || dir.exists(run_dir)) {
    stop(
      paste(
        "Run directory already exists:",
        run_dir
      ),
      call. = FALSE
    )
  }

  # Reserve the run identifier to prevent concurrent exports
  # using the same study and run ID.

  lock_dir <- paste0(run_dir, ".lock")

  if (!dir.create(
    lock_dir,
    showWarnings = FALSE
  )) {
    stop(
      paste("Unable to acquire export lock:", run_id),
      call. = FALSE
    )
  }

  on.exit(
    unlink(lock_dir, recursive = TRUE),
    add = TRUE
  )

  # Stage all files before publishing the final run.

  staging_dir <- tempfile(
    pattern = ".sdtm_export_",
    tmpdir = study_dir
  )

  create_directory(staging_dir)

  on.exit(
    unlink(staging_dir, recursive = TRUE),
    add = TRUE
  )

  log_message(
    "Starting SDTM result export: ",
    study_id,
    " / ",
    run_id
  )

  # ==========================================================
  # 9. Initialize exported file inventory
  # ==========================================================

  file_inventory <- data.frame(
    category = character(),
    name = character(),
    relative_path = character(),
    rows = integer(),
    columns = integer(),
    size_bytes = numeric(),
    md5 = character(),
    stringsAsFactors = FALSE
  )

  register_file <- function(
      path,
      category,
      name,
      relative_path,
      rows = NA_integer_,
      columns = NA_integer_
  ) {

    if (!file.exists(path)) {
      stop(
        paste("Exported file not found:", path),
        call. = FALSE
      )
    }

    size_bytes <- file.info(path)$size

    if (
      is.na(size_bytes) ||
      size_bytes <= 0
    ) {
      stop(
        paste("Invalid exported file:", path),
        call. = FALSE
      )
    }

    checksum <- unname(
      tools::md5sum(path)
    )

    if (
      length(checksum) != 1L ||
      is.na(checksum)
    ) {
      stop(
        paste("Unable to calculate checksum:", path),
        call. = FALSE
      )
    }

    record <- data.frame(
      category = category,
      name = name,
      relative_path = relative_path,
      rows = as.integer(rows),
      columns = as.integer(columns),
      size_bytes = as.numeric(size_bytes),
      md5 = checksum,
      stringsAsFactors = FALSE
    )

    file_inventory <<- rbind(
      file_inventory,
      record
    )

    invisible(path)
  }

  # ==========================================================
  # 10. Define reusable CSV writer
  # ==========================================================

  write_csv_file <- function(
      data,
      folder,
      filename,
      category,
      name
  ) {

    check_export_table(data, name)

    directory <- file.path(
      staging_dir,
      folder
    )

    create_directory(directory)

    path <- file.path(
      directory,
      filename
    )

    relative_path <- paste(
      folder,
      filename,
      sep = "/"
    )

    if (file.exists(path)) {
      stop(
        paste("Export file already exists:", path),
        call. = FALSE
      )
    }

    readr::write_csv(
      data,
      file = path,
      na = ""
    )

    register_file(
      path = path,
      category = category,
      name = name,
      relative_path = relative_path,
      rows = nrow(data),
      columns = ncol(data)
    )

    log_message(
      "Exported ",
      relative_path,
      " | records=",
      nrow(data)
    )

    invisible(path)
  }

  # ==========================================================
  # 11. Export generated SDTM datasets
  # ==========================================================

  if (export_datasets) {

    for (domain in available_domains) {

      write_csv_file(
        data = datasets[[domain]],
        folder = "datasets",
        filename = paste0(
          tolower(domain),
          ".csv"
        ),
        category = "dataset",
        name = domain
      )
    }
  }

  # ==========================================================
  # 12. Export validation and quality reports
  # ==========================================================

  skipped_reports <- character()

  if (export_reports) {

    for (report_name in names(reports)) {

      report <- reports[[report_name]]

      if (is.null(report)) {

        skipped_reports <- c(
          skipped_reports,
          report_name
        )

        log_message(
          "Skipped unavailable report: ",
          report_name
        )

        next
      }

      write_csv_file(
        data = report,
        folder = "reports",
        filename = paste0(
          report_name,
          ".csv"
        ),
        category = "report",
        name = report_name
      )
    }
  }

  # ==========================================================
  # 13. Calculate export metrics
  # ==========================================================

  domain_metrics <- data.frame(
    domain = available_domains,
    records = vapply(
      available_domains,
      function(domain) {
        nrow(datasets[[domain]])
      },
      integer(1)
    ),
    variables = vapply(
      available_domains,
      function(domain) {
        ncol(datasets[[domain]])
      },
      integer(1)
    ),
    unique_subjects = vapply(
      available_domains,
      function(domain) {
        length(
          unique(
            datasets[[domain]]$USUBJID[
              !is.na(datasets[[domain]]$USUBJID)
            ]
          )
        )
      },
      integer(1)
    ),
    stringsAsFactors = FALSE
  )

  rownames(domain_metrics) <- NULL

  total_records <- sum(
    domain_metrics$records
  )

  unique_subjects <- length(
    unique(
      datasets$DM$USUBJID[
        !is.na(datasets$DM$USUBJID)
      ]
    )
  )

  package_version <- tryCatch(
    as.character(
      utils::packageVersion("sdtmgenerator")
    ),
    error = function(e) {
      NA_character_
    }
  )

  # ==========================================================
  # 14. Build reproducibility manifest
  # ==========================================================

  manifest_relative_path <- NULL

  if (export_manifest) {

    metadata_dir <- file.path(
      staging_dir,
      "metadata"
    )

    create_directory(metadata_dir)

    manifest_relative_path <- paste0(
      "metadata/",
      "run_manifest.json"
    )

    manifest_path <- file.path(
      staging_dir,
      manifest_relative_path
    )

    manifest_created_at <- Sys.time()

    manifest <- list(

      manifest_version = "1.0",

      project = "sdtm-dataset-generator",

      package_version = package_version,

      study_id = study_id,

      run_id = run_id,

      pipeline_status = result$status,

      mapping_mode = result$mapping_mode,

      export_started_at = format_timestamp(
        started_at
      ),

      manifest_created_at = format_timestamp(
        manifest_created_at
      ),

      runtime = list(
        r_version = R.version.string,
        platform = R.version$platform,
        operating_system = Sys.info()[["sysname"]],
        timezone = "UTC"
      ),

      configuration = list(
        export_datasets = export_datasets,
        export_reports = export_reports,
        export_manifest = export_manifest,
        verify_integrity = verify_integrity,
        allow_failed = allow_failed
      ),

      domains = list(
        available = available_domains,
        unavailable = setdiff(
          supported_domains,
          available_domains
        )
      ),

      metrics = list(
        generated_domains = length(
          available_domains
        ),
        total_records = total_records,
        unique_subjects = unique_subjects,
        dataset_files = sum(
          file_inventory$category == "dataset"
        ),
        report_files = sum(
          file_inventory$category == "report"
        ),
        payload_files = nrow(
          file_inventory
        ),
        payload_size_bytes = sum(
          file_inventory$size_bytes
        )
      ),

      domain_metrics = domain_metrics,

      skipped_reports = skipped_reports,

      pipeline_execution_summary =
        result$execution_summary,

      integrity = list(
        algorithm = "MD5",
        scope = "Exported dataset and report files",
        verification_requested = verify_integrity,
        manifest_self_checksum = FALSE
      ),

      files = file_inventory,

      disclaimer = paste(
        "Synthetic SDTM-like demonstration data.",
        "Not intended for regulatory submission."
      )
    )

    jsonlite::write_json(
      manifest,
      path = manifest_path,
      pretty = TRUE,
      auto_unbox = TRUE,
      dataframe = "rows",
      na = "null",
      null = "null"
    )

    register_file(
      path = manifest_path,
      category = "metadata",
      name = "run_manifest",
      relative_path = manifest_relative_path
    )

    log_message(
      "Exported ",
      manifest_relative_path
    )
  }

  # ==========================================================
  # 15. Verify exported file integrity
  # ==========================================================

  verify_files <- function(directory, inventory) {

    if (nrow(inventory) == 0L) {
      return(invisible(TRUE))
    }

    paths <- file.path(
      directory,
      inventory$relative_path
    )

    if (!all(file.exists(paths))) {
      stop(
        "One or more exported files are missing.",
        call. = FALSE
      )
    }

    observed_sizes <- as.numeric(
      file.info(paths)$size
    )

    if (
      anyNA(observed_sizes) ||
      any(observed_sizes != inventory$size_bytes)
    ) {
      stop(
        "Exported file size verification failed.",
        call. = FALSE
      )
    }

    observed_checksums <- unname(
      tools::md5sum(paths)
    )

    if (
      anyNA(observed_checksums) ||
      !identical(
        observed_checksums,
        inventory$md5
      )
    ) {
      stop(
        "Exported file checksum verification failed.",
        call. = FALSE
      )
    }

    invisible(TRUE)
  }

  if (nrow(file_inventory) == 0L) {
    stop(
      "No files were available for export.",
      call. = FALSE
    )
  }

  if (verify_integrity) {

    verify_files(
      staging_dir,
      file_inventory
    )

    log_message(
      "Staged file integrity verification passed."
    )
  }

  # ==========================================================
  # 16. Publish completed execution
  # ==========================================================

  if (file.exists(run_dir) || dir.exists(run_dir)) {
    stop(
      "Run directory already exists.",
      call. = FALSE
    )
  }

  published <- file.rename(
    staging_dir,
    run_dir
  )

  if (!isTRUE(published)) {
    stop(
      "Unable to publish completed export directory.",
      call. = FALSE
    )
  }

  export_complete <- FALSE

  on.exit(
    if (!export_complete) {
      unlink(
        run_dir,
        recursive = TRUE
      )
    },
    add = TRUE
  )

  if (verify_integrity) {

    verify_files(
      run_dir,
      file_inventory
    )

    log_message(
      "Published file integrity verification passed."
    )
  }

  # ==========================================================
  # 17. Build final export summary
  # ==========================================================

  finished_at <- Sys.time()

  duration_seconds <- as.numeric(
    difftime(
      finished_at,
      started_at,
      units = "secs"
    )
  )

  file_inventory$path <- file.path(
    run_dir,
    file_inventory$relative_path
  )

  final_manifest_path <- if (
    is.null(manifest_relative_path)
  ) {
    NULL
  } else {
    file.path(
      run_dir,
      manifest_relative_path
    )
  }

  export_summary <- data.frame(
    study_id = study_id,
    run_id = run_id,
    status = "SUCCESS",
    pipeline_status = result$status,
    mapping_mode = result$mapping_mode,
    generated_domains = length(
      available_domains
    ),
    exported_datasets = sum(
      file_inventory$category == "dataset"
    ),
    exported_reports = sum(
      file_inventory$category == "report"
    ),
    exported_metadata_files = sum(
      file_inventory$category == "metadata"
    ),
    exported_files = nrow(
      file_inventory
    ),
    total_records = total_records,
    unique_subjects = unique_subjects,
    total_size_bytes = sum(
      file_inventory$size_bytes
    ),
    integrity_verified = verify_integrity,
    started_at = format_timestamp(
      started_at
    ),
    finished_at = format_timestamp(
      finished_at
    ),
    duration_seconds = duration_seconds,
    stringsAsFactors = FALSE
  )

  # ==========================================================
  # 18. Return standardized export result
  # ==========================================================

  export_result <- list(
    status = "SUCCESS",
    study_id = study_id,
    run_id = run_id,
    output_dir = run_dir,
    available_domains = available_domains,
    skipped_reports = skipped_reports,
    files = file_inventory,
    manifest_path = final_manifest_path,
    domain_metrics = domain_metrics,
    export_summary = export_summary
  )

  export_complete <- TRUE

  log_message(
    "SDTM export completed successfully."
  )

  log_message(
    "Files exported: ",
    nrow(file_inventory)
  )

  log_message(
    "Output directory: ",
    run_dir
  )

  log_message(
    "Duration: ",
    round(duration_seconds, 3),
    " seconds."
  )

  export_result
}

# ============================================================
# End of SDTM Result Export
# ============================================================
