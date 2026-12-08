
# ============================================================
# SDTM Dataset Generator
# Automated Result Export Tests
# ============================================================

# ============================================================
# 1. Test fixtures and reusable helpers
# ============================================================

make_export_fixture <- function() {

  dm <- data.frame(
    STUDYID = rep("STUDY001", 2),
    DOMAIN = rep("DM", 2),
    USUBJID = c("STUDY001-101-001", "STUDY001-101-002"),
    SUBJID = c("001", "002"),
    SITEID = c("101", "101"),
    AGE = c(45, 52),
    SEX = c("M", "F"),
    RFSTDTC = c("2026-01-01", "2026-01-02"),
    stringsAsFactors = FALSE
  )

  ae <- data.frame(
    STUDYID = "STUDY001",
    DOMAIN = "AE",
    USUBJID = dm$USUBJID[1],
    AESEQ = 1L,
    AETERM = "HEADACHE",
    stringsAsFactors = FALSE
  )

  vs <- data.frame(
    STUDYID = rep("STUDY001", 2),
    DOMAIN = rep("VS", 2),
    USUBJID = dm$USUBJID,
    VSSEQ = c(1L, 1L),
    VSTESTCD = c("SYSBP", "SYSBP"),
    VSSTRESN = c(120, 125),
    stringsAsFactors = FALSE
  )

  lb <- data.frame(
    STUDYID = rep("STUDY001", 2),
    DOMAIN = rep("LB", 2),
    USUBJID = dm$USUBJID,
    LBSEQ = c(1L, 1L),
    LBTESTCD = c("HGB", "HGB"),
    LBSTRESN = c(13.5, 14.2),
    stringsAsFactors = FALSE
  )

  validation_report <- data.frame(
    domain = c("DM", "AE", "VS", "LB"),
    check_id = rep("STRUCTURE", 4),
    status = rep("PASS", 4),
    message = rep("Validation passed.", 4),
    stringsAsFactors = FALSE
  )

  quality_report <- data.frame(
    domain = c("DM", "AE", "VS", "LB"),
    check_id = rep("QUALITY", 4),
    severity = rep("INFO", 4),
    status = rep("PASS", 4),
    stringsAsFactors = FALSE
  )

  domain_summary <- data.frame(
    domain = c("DM", "AE", "VS", "LB"),
    records = c(2L, 1L, 2L, 2L),
    stringsAsFactors = FALSE
  )

  execution_summary <- data.frame(
    study_id = "STUDY001",
    status = "SUCCESS",
    mapping_mode = "metadata",
    generated_domains = 4L,
    total_records = 7L,
    stringsAsFactors = FALSE
  )

  list(
    status = "SUCCESS",
    study_id = "STUDY001",
    mapping_mode = "metadata",
    datasets = list(
      DM = dm,
      AE = ae,
      VS = vs,
      LB = lb
    ),
    validation_report = validation_report,
    quality_report = quality_report,
    domain_summary = domain_summary,
    execution_summary = execution_summary
  )
}

with_export_directory <- function(code) {

  output_dir <- tempfile("sdtm_export_test_")

  dir.create(
    output_dir,
    recursive = TRUE
  )

  on.exit(
    unlink(output_dir, recursive = TRUE),
    add = TRUE
  )

  code(output_dir)
}

run_export_fixture <- function(
    output_dir,
    result = make_export_fixture(),
    run_id = "test_run",
    ...
) {

  export_sdtm_results(
    result = result,
    output_dir = output_dir,
    run_id = run_id,
    ...
  )
}

# ============================================================
# 2. Basic export behavior
# ============================================================

test_that("export returns a standardized result list", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    expect_type(result, "list")

    expected_fields <- c(
      "status",
      "study_id",
      "run_id",
      "output_dir",
      "available_domains",
      "skipped_reports",
      "files",
      "manifest_path",
      "domain_metrics",
      "export_summary"
    )

    expect_true(
      all(expected_fields %in% names(result))
    )

    expect_identical(result$status, "SUCCESS")
    expect_identical(result$study_id, "STUDY001")
    expect_identical(result$run_id, "test_run")
  })
})

test_that("export creates the expected directory hierarchy", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    expect_true(dir.exists(result$output_dir))

    expect_true(
      dir.exists(file.path(result$output_dir, "datasets"))
    )

    expect_true(
      dir.exists(file.path(result$output_dir, "reports"))
    )

    expect_true(
      dir.exists(file.path(result$output_dir, "metadata"))
    )
  })
})

test_that("complete export generates nine files", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    expect_equal(nrow(result$files), 9L)

    expect_equal(
      length(list.files(
        result$output_dir,
        recursive = TRUE
      )),
      9L
    )

    expect_equal(
      sum(result$files$category == "dataset"),
      4L
    )

    expect_equal(
      sum(result$files$category == "report"),
      4L
    )

    expect_equal(
      sum(result$files$category == "metadata"),
      1L
    )
  })
})

test_that("all expected output files are generated", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    expected_files <- c(
      "datasets/dm.csv",
      "datasets/ae.csv",
      "datasets/vs.csv",
      "datasets/lb.csv",
      "reports/validation_report.csv",
      "reports/quality_report.csv",
      "reports/domain_summary.csv",
      "reports/execution_summary.csv",
      "metadata/run_manifest.json"
    )

    expect_setequal(
      result$files$relative_path,
      expected_files
    )

    expect_true(
      all(file.exists(result$files$path))
    )
  })
})

# ============================================================
# 3. Dataset content preservation
# ============================================================

test_that("export preserves dataset dimensions and column names", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    result <- run_export_fixture(
      output_dir,
      result = fixture
    )

    for (domain in names(fixture$datasets)) {

      path <- file.path(
        result$output_dir,
        "datasets",
        paste0(tolower(domain), ".csv")
      )

      exported <- readr::read_csv(
        path,
        show_col_types = FALSE
      )

      original <- fixture$datasets[[domain]]

      expect_equal(nrow(exported), nrow(original))
      expect_equal(ncol(exported), ncol(original))
      expect_identical(names(exported), names(original))
    }
  })
})

test_that("export preserves subject identifiers", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    result <- run_export_fixture(
      output_dir,
      result = fixture
    )

    exported_dm <- readr::read_csv(
      file.path(result$output_dir, "datasets", "dm.csv"),
      col_types = readr::cols(
        .default = readr::col_character()
      ),
      show_col_types = FALSE
    )

    expect_identical(
      exported_dm$USUBJID,
      fixture$datasets$DM$USUBJID
    )

    expect_identical(
      exported_dm$SUBJID,
      c("001", "002")
    )
  })
})

test_that("export preserves numeric laboratory results", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    result <- run_export_fixture(
      output_dir,
      result = fixture
    )

    exported_lb <- readr::read_csv(
      file.path(result$output_dir, "datasets", "lb.csv"),
      show_col_types = FALSE
    )

    expect_equal(
      exported_lb$LBSTRESN,
      fixture$datasets$LB$LBSTRESN
    )
  })
})

test_that("export does not modify the input pipeline result", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    original <- fixture

    run_export_fixture(
      output_dir,
      result = fixture
    )

    expect_identical(fixture, original)
  })
})

# ============================================================
# 4. Report export
# ============================================================

test_that("validation report is exported correctly", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    result <- run_export_fixture(
      output_dir,
      result = fixture
    )

    report <- readr::read_csv(
      file.path(
        result$output_dir,
        "reports",
        "validation_report.csv"
      ),
      show_col_types = FALSE
    )

    expect_equal(
      nrow(report),
      nrow(fixture$validation_report)
    )

    expect_identical(
      report$status,
      fixture$validation_report$status
    )
  })
})

test_that("quality report is exported correctly", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    result <- run_export_fixture(
      output_dir,
      result = fixture
    )

    report <- readr::read_csv(
      file.path(
        result$output_dir,
        "reports",
        "quality_report.csv"
      ),
      show_col_types = FALSE
    )

    expect_equal(
      nrow(report),
      nrow(fixture$quality_report)
    )

    expect_identical(
      report$severity,
      fixture$quality_report$severity
    )
  })
})

test_that("unavailable reports are skipped", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    fixture["quality_report"] <- list(NULL)

    result <- run_export_fixture(
      output_dir,
      result = fixture
    )

    expect_true(
      "quality_report" %in% result$skipped_reports
    )

    expect_false(
      file.exists(file.path(
        result$output_dir,
        "reports",
        "quality_report.csv"
      ))
    )

    expect_equal(nrow(result$files), 8L)
  })
})

test_that("empty reports preserve their column structure", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    fixture$quality_report <-
      fixture$quality_report[0, , drop = FALSE]

    result <- run_export_fixture(
      output_dir,
      result = fixture
    )

    report <- readr::read_csv(
      file.path(
        result$output_dir,
        "reports",
        "quality_report.csv"
      ),
      show_col_types = FALSE
    )

    expect_equal(nrow(report), 0L)

    expect_identical(
      names(report),
      names(fixture$quality_report)
    )
  })
})

# ============================================================
# 5. Optional domain handling
# ============================================================

test_that("DM-only pipeline results can be exported", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    fixture$datasets <- fixture$datasets["DM"]

    result <- run_export_fixture(
      output_dir,
      result = fixture
    )

    expect_identical(
      result$available_domains,
      "DM"
    )

    expect_equal(
      sum(result$files$category == "dataset"),
      1L
    )

    expect_true(
      file.exists(file.path(
        result$output_dir,
        "datasets",
        "dm.csv"
      ))
    )
  })
})

test_that("NULL optional domains are skipped", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    fixture$datasets["AE"] <- list(NULL)

    result <- run_export_fixture(
      output_dir,
      result = fixture
    )

    expect_setequal(
      result$available_domains,
      c("DM", "VS", "LB")
    )

    expect_false(
      file.exists(file.path(
        result$output_dir,
        "datasets",
        "ae.csv"
      ))
    )
  })
})

test_that("DM is mandatory for export", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    fixture$datasets$DM <- NULL

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "DM dataset is required"
    )
  })
})

test_that("unsupported domains are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    fixture$datasets$XX <- fixture$datasets$DM

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "Unsupported export domains"
    )
  })
})

# ============================================================
# 6. Manifest validation
# ============================================================

test_that("JSON manifest is generated and readable", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    expect_true(file.exists(result$manifest_path))

    manifest <- jsonlite::read_json(
      result$manifest_path,
      simplifyVector = TRUE
    )

    expect_identical(manifest$manifest_version, "1.0")
    expect_identical(manifest$study_id, "STUDY001")
    expect_identical(manifest$run_id, "test_run")
    expect_identical(manifest$mapping_mode, "metadata")
    expect_identical(manifest$pipeline_status, "SUCCESS")
  })
})

test_that("manifest contains expected reproducibility metadata", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    manifest <- jsonlite::read_json(
      result$manifest_path,
      simplifyVector = TRUE
    )

    expected_fields <- c(
      "manifest_version",
      "project",
      "package_version",
      "study_id",
      "run_id",
      "pipeline_status",
      "mapping_mode",
      "runtime",
      "configuration",
      "domains",
      "metrics",
      "domain_metrics",
      "integrity",
      "files",
      "disclaimer"
    )

    expect_true(
      all(expected_fields %in% names(manifest))
    )

    expect_identical(
      manifest$runtime$timezone,
      "UTC"
    )
  })
})

test_that("manifest metrics agree with exported datasets", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    manifest <- jsonlite::read_json(
      result$manifest_path,
      simplifyVector = TRUE
    )

    expect_equal(manifest$metrics$generated_domains, 4)
    expect_equal(manifest$metrics$total_records, 7)
    expect_equal(manifest$metrics$unique_subjects, 2)
    expect_equal(manifest$metrics$dataset_files, 4)
    expect_equal(manifest$metrics$report_files, 4)
    expect_equal(manifest$metrics$payload_files, 8)
  })
})

test_that("manifest inventory excludes its own checksum", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    manifest <- jsonlite::read_json(
      result$manifest_path,
      simplifyVector = TRUE
    )

    expect_equal(nrow(manifest$files), 8L)

    expect_false(
      "metadata/run_manifest.json" %in%
        manifest$files$relative_path
    )

    expect_false(
      manifest$integrity$manifest_self_checksum
    )
  })
})

test_that("manifest timestamps use UTC ISO format", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    manifest <- jsonlite::read_json(
      result$manifest_path,
      simplifyVector = TRUE
    )

    timestamp_pattern <-
      "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$"

    expect_match(
      manifest$export_started_at,
      timestamp_pattern
    )

    expect_match(
      manifest$manifest_created_at,
      timestamp_pattern
    )
  })
})

# ============================================================
# 7. File integrity and checksums
# ============================================================

test_that("file inventory contains valid MD5 checksums", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    expect_true(
      all(grepl(
        "^[a-fA-F0-9]{32}$",
        result$files$md5
      ))
    )
  })
})

test_that("recorded checksums match independently calculated hashes", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    observed <- unname(
      tools::md5sum(result$files$path)
    )

    expect_identical(
      observed,
      result$files$md5
    )
  })
})

test_that("recorded file sizes match physical files", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    observed <- as.numeric(
      file.info(result$files$path)$size
    )

    expect_equal(
      observed,
      result$files$size_bytes
    )

    expect_true(all(observed > 0))
  })
})

test_that("manifest checksums match exported payload files", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    manifest <- jsonlite::read_json(
      result$manifest_path,
      simplifyVector = TRUE
    )

    paths <- file.path(
      result$output_dir,
      manifest$files$relative_path
    )

    expect_identical(
      unname(tools::md5sum(paths)),
      manifest$files$md5
    )
  })
})

test_that("file modification can be detected using recorded checksum", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    index <- which(result$files$name == "DM")

    path <- result$files$path[index]

    original_hash <- result$files$md5[index]

    cat(
      "\nMODIFIED",
      file = path,
      append = TRUE
    )

    modified_hash <- unname(tools::md5sum(path))

    expect_false(
      identical(original_hash, modified_hash)
    )
  })
})

# ============================================================
# 8. Export configuration
# ============================================================

test_that("dataset-only export is supported", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(
      output_dir,
      export_datasets = TRUE,
      export_reports = FALSE,
      export_manifest = FALSE
    )

    expect_equal(nrow(result$files), 4L)

    expect_true(
      all(result$files$category == "dataset")
    )

    expect_null(result$manifest_path)
  })
})

test_that("report-only export is supported", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(
      output_dir,
      export_datasets = FALSE,
      export_reports = TRUE,
      export_manifest = FALSE
    )

    expect_equal(nrow(result$files), 4L)

    expect_true(
      all(result$files$category == "report")
    )
  })
})

test_that("manifest-only export is supported", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(
      output_dir,
      export_datasets = FALSE,
      export_reports = FALSE,
      export_manifest = TRUE
    )

    expect_equal(nrow(result$files), 1L)

    expect_identical(
      result$files$category,
      "metadata"
    )

    expect_true(file.exists(result$manifest_path))
  })
})

test_that("manifest export can be disabled", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(
      output_dir,
      export_manifest = FALSE
    )

    expect_null(result$manifest_path)
    expect_equal(nrow(result$files), 8L)
  })
})

test_that("integrity verification can be disabled", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(
      output_dir,
      verify_integrity = FALSE
    )

    expect_identical(
      result$export_summary$integrity_verified,
      FALSE
    )

    expect_true(
      all(nzchar(result$files$md5))
    )
  })
})

test_that("disabling all export options is rejected", {

  with_export_directory(function(output_dir) {

    expect_error(
      run_export_fixture(
        output_dir,
        export_datasets = FALSE,
        export_reports = FALSE,
        export_manifest = FALSE
      ),
      "At least one export option"
    )
  })
})

# ============================================================
# 9. Execution metrics
# ============================================================

test_that("domain metrics contain correct record counts", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    expect_identical(
      result$domain_metrics$domain,
      c("DM", "AE", "VS", "LB")
    )

    expect_equal(
      result$domain_metrics$records,
      c(2L, 1L, 2L, 2L)
    )

    expect_equal(
      result$domain_metrics$unique_subjects,
      c(2L, 1L, 2L, 2L)
    )
  })
})

test_that("export summary contains correct aggregate metrics", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    summary <- result$export_summary

    expect_equal(nrow(summary), 1L)
    expect_equal(summary$generated_domains, 4L)
    expect_equal(summary$exported_datasets, 4L)
    expect_equal(summary$exported_reports, 4L)
    expect_equal(summary$exported_metadata_files, 1L)
    expect_equal(summary$exported_files, 9L)
    expect_equal(summary$total_records, 7L)
    expect_equal(summary$unique_subjects, 2L)

    expect_equal(
      summary$total_size_bytes,
      sum(result$files$size_bytes)
    )

    expect_true(
      summary$duration_seconds >= 0
    )
  })
})

# ============================================================
# 10. Run identification and overwrite protection
# ============================================================

test_that("run identifier is generated automatically", {

  with_export_directory(function(output_dir) {

    result <- export_sdtm_results(
      result = make_export_fixture(),
      output_dir = output_dir
    )

    expect_match(
      result$run_id,
      "^run_[0-9]{8}_[0-9]{6}$"
    )
  })
})

test_that("custom run identifiers are supported", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(
      output_dir,
      run_id = "clinical_run_001"
    )

    expect_identical(
      result$run_id,
      "clinical_run_001"
    )

    expect_identical(
      basename(result$output_dir),
      "clinical_run_001"
    )
  })
})

test_that("existing runs cannot be overwritten", {

  with_export_directory(function(output_dir) {

    first <- run_export_fixture(output_dir)

    expect_error(
      run_export_fixture(output_dir),
      "Run directory already exists"
    )

    expect_true(
      all(file.exists(first$files$path))
    )

    expect_identical(
      unname(tools::md5sum(first$files$path)),
      first$files$md5
    )
  })
})

test_that("different run identifiers create independent exports", {

  with_export_directory(function(output_dir) {

    first <- run_export_fixture(
      output_dir,
      run_id = "run_001"
    )

    second <- run_export_fixture(
      output_dir,
      run_id = "run_002"
    )

    expect_false(
      identical(first$output_dir, second$output_dir)
    )

    expect_true(dir.exists(first$output_dir))
    expect_true(dir.exists(second$output_dir))
  })
})

test_that("unsafe run identifiers are rejected", {

  with_export_directory(function(output_dir) {

    invalid_ids <- c(
      "../invalid",
      "invalid/run",
      "invalid\\run",
      "invalid:run",
      "CON",
      "NUL",
      "COM1"
    )

    for (id in invalid_ids) {

      expect_error(
        run_export_fixture(output_dir, run_id = id),
        "invalid or reserved"
      )
    }
  })
})

test_that("unsafe study identifiers are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    fixture$study_id <- "../STUDY001"

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "invalid or reserved"
    )
  })
})

# ============================================================
# 11. Pipeline result validation
# ============================================================

test_that("non-list pipeline results are rejected", {

  with_export_directory(function(output_dir) {

    expect_error(
      run_export_fixture(output_dir, result = "invalid"),
      "pipeline result list"
    )
  })
})

test_that("missing pipeline result fields are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    fixture$execution_summary <- NULL

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "Missing pipeline result fields"
    )
  })
})

test_that("duplicate pipeline result fields are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    fixture <- c(
      fixture,
      list(status = "SUCCESS")
    )

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "Duplicate pipeline result fields"
    )
  })
})

test_that("invalid dataset structures are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    fixture$datasets$VS <- "invalid"

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "must be a data.frame"
    )
  })
})

test_that("missing dataset identifier columns are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    fixture$datasets$VS$USUBJID <- NULL

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "missing identifier columns"
    )
  })
})

test_that("inconsistent study identifiers are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    fixture$datasets$AE$STUDYID <- "OTHER_STUDY"

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "inconsistent study identifiers"
    )
  })
})

test_that("inconsistent domain identifiers are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    fixture$datasets$VS$DOMAIN <- "LB"

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "inconsistent domain identifiers"
    )
  })
})

test_that("nested dataset columns are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    fixture$datasets$DM$NESTED <- list(
      c(1, 2),
      c(3, 4)
    )

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "unsupported nested columns"
    )
  })
})

test_that("invalid report structures are rejected", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    fixture$quality_report <- "invalid"

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "must be a data.frame"
    )
  })
})

# ============================================================
# 12. Failed pipeline result handling
# ============================================================

test_that("failed pipeline results are rejected by default", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    fixture$status <- "FAILED"

    expect_error(
      run_export_fixture(output_dir, result = fixture),
      "Pipeline status does not permit export"
    )
  })
})

test_that("failed results can be exported explicitly", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()
    fixture$status <- "FAILED"

    result <- run_export_fixture(
      output_dir,
      result = fixture,
      allow_failed = TRUE
    )

    expect_identical(result$status, "SUCCESS")

    expect_identical(
      result$export_summary$pipeline_status,
      "FAILED"
    )
  })
})

# ============================================================
# 13. Argument validation
# ============================================================

test_that("invalid logical arguments are rejected", {

  with_export_directory(function(output_dir) {

    expect_error(
      run_export_fixture(
        output_dir,
        export_datasets = "TRUE"
      ),
      "must be TRUE or FALSE"
    )

    expect_error(
      run_export_fixture(
        output_dir,
        verify_integrity = NA
      ),
      "must be TRUE or FALSE"
    )

    expect_error(
      run_export_fixture(
        output_dir,
        verbose = c(TRUE, FALSE)
      ),
      "must be TRUE or FALSE"
    )
  })
})

test_that("invalid output directories are rejected", {

  expect_error(
    export_sdtm_results(
      result = make_export_fixture(),
      output_dir = ""
    ),
    "non-empty character scalar"
  )

  expect_error(
    export_sdtm_results(
      result = make_export_fixture(),
      output_dir = NA_character_
    ),
    "non-empty character scalar"
  )
})

# ============================================================
# 14. Locking and cleanup
# ============================================================

test_that("successful exports remove temporary staging directories", {

  with_export_directory(function(output_dir) {

    result <- run_export_fixture(output_dir)

    study_dir <- dirname(result$output_dir)

    entries <- list.files(
      study_dir,
      all.files = TRUE,
      no.. = TRUE
    )

    expect_false(
      any(grepl("^\\.sdtm_export_", entries))
    )

    expect_false(
      any(grepl("\\.lock$", entries))
    )
  })
})

test_that("existing export locks prevent duplicate executions", {

  with_export_directory(function(output_dir) {

    study_dir <- file.path(output_dir, "STUDY001")

    dir.create(study_dir)

    lock_dir <- file.path(
      study_dir,
      "test_run.lock"
    )

    dir.create(lock_dir)

    expect_error(
      run_export_fixture(output_dir),
      "Unable to acquire export lock"
    )

    expect_true(dir.exists(lock_dir))
  })
})

test_that("failed exports remove staging directories and locks", {

  with_export_directory(function(output_dir) {

    fixture <- make_export_fixture()

    for (report_name in c(
      "validation_report",
      "quality_report",
      "domain_summary",
      "execution_summary"
    )) {

      fixture[report_name] <- list(NULL)
    }

    expect_error(
      run_export_fixture(
        output_dir,
        result = fixture,
        export_datasets = FALSE,
        export_reports = TRUE,
        export_manifest = FALSE
      ),
      "No files were available for export"
    )

    study_dir <- file.path(output_dir, "STUDY001")

    entries <- list.files(
      study_dir,
      all.files = TRUE,
      no.. = TRUE
    )

    expect_length(entries, 0L)
  })
})

# ============================================================
# End of Automated Result Export Tests
# ============================================================
