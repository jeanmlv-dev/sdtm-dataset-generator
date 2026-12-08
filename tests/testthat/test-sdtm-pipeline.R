
# ============================================================
# SDTM Dataset Generator
# Multi-Domain Pipeline Integration Tests
# ============================================================

# ============================================================
# 1. Reusable integration fixtures
# ============================================================

get_pipeline_test_path <- function(...) {

  path <- system.file(
    ...,
    package = "sdtmgenerator"
  )

  if (!nzchar(path)) {
    stop(
      "Required pipeline test resource was not found.",
      call. = FALSE
    )
  }

  path
}

read_pipeline_test_data <- function(filename) {

  path <- get_pipeline_test_path(
    "extdata",
    filename
  )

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

make_pipeline_fixture <- function() {

  list(
    raw_dm = read_pipeline_test_data("raw_dm.csv"),
    raw_ae = read_pipeline_test_data("raw_ae.csv"),
    raw_vs = read_pipeline_test_data("raw_vs.csv"),
    raw_lb = read_pipeline_test_data("raw_lb.csv")
  )
}

run_pipeline_fixture <- function(
    fixture = make_pipeline_fixture(),
    study_id = "STUDY001",
    metadata = FALSE,
    strict = TRUE,
    run_quality_checks = TRUE,
    verbose = FALSE
) {

  mapping_dir <- if (metadata) {
    get_pipeline_test_path("mappings")
  } else {
    NULL
  }

  run_sdtm_pipeline(
    raw_dm = fixture$raw_dm,
    raw_ae = fixture$raw_ae,
    raw_vs = fixture$raw_vs,
    raw_lb = fixture$raw_lb,
    study_id = study_id,
    mapping_dir = mapping_dir,
    strict = strict,
    run_quality_checks = run_quality_checks,
    verbose = verbose
  )
}

pipeline_success <- function(result) {

  toupper(result$status) %in% c(
    "SUCCESS",
    "PASS",
    "PASSED",
    "COMPLETED",
    "OK"
  )
}

pipeline_available_domains <- function(result) {

  names(result$datasets)[
    !vapply(
      result$datasets,
      is.null,
      logical(1)
    )
  ]
}

# ============================================================
# 2. Basic pipeline execution
# ============================================================

test_that("legacy pipeline executes successfully", {

  result <- run_pipeline_fixture()

  expect_type(result, "list")
  expect_true(pipeline_success(result))
  expect_identical(result$study_id, "STUDY001")

  expect_identical(
    tolower(result$mapping_mode),
    "legacy"
  )
})

test_that("metadata-driven pipeline executes successfully", {

  result <- run_pipeline_fixture(
    metadata = TRUE
  )

  expect_true(pipeline_success(result))

  expect_identical(
    tolower(result$mapping_mode),
    "metadata"
  )
})

test_that("pipeline returns the standardized result structure", {

  result <- run_pipeline_fixture()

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

  expect_true(
    all(required_fields %in% names(result))
  )

  expect_type(result$datasets, "list")

  expect_s3_class(
    result$validation_report,
    "data.frame"
  )

  expect_s3_class(
    result$quality_report,
    "data.frame"
  )

  expect_s3_class(
    result$domain_summary,
    "data.frame"
  )

  expect_s3_class(
    result$execution_summary,
    "data.frame"
  )
})

test_that("pipeline generates all four supported domains", {

  result <- run_pipeline_fixture()

  expect_setequal(
    pipeline_available_domains(result),
    c("DM", "AE", "VS", "LB")
  )

  for (domain in c("DM", "AE", "VS", "LB")) {

    expect_s3_class(
      result$datasets[[domain]],
      "data.frame"
    )

    expect_true(
      nrow(result$datasets[[domain]]) > 0L
    )
  }
})

# ============================================================
# 3. Dataset structure and source coverage
# ============================================================

test_that("pipeline preserves source record counts", {

  fixture <- make_pipeline_fixture()

  result <- run_pipeline_fixture(
    fixture = fixture
  )

  expect_equal(
    nrow(result$datasets$DM),
    nrow(fixture$raw_dm)
  )

  expect_equal(
    nrow(result$datasets$AE),
    nrow(fixture$raw_ae)
  )

  expect_equal(
    nrow(result$datasets$VS),
    nrow(fixture$raw_vs)
  )

  expect_equal(
    nrow(result$datasets$LB),
    nrow(fixture$raw_lb)
  )
})

test_that("all domains contain consistent study identifiers", {

  result <- run_pipeline_fixture()

  for (domain in pipeline_available_domains(result)) {

    dataset <- result$datasets[[domain]]

    expect_false(anyNA(dataset$STUDYID))

    expect_true(
      all(dataset$STUDYID == "STUDY001")
    )
  }
})

test_that("all datasets contain correct domain identifiers", {

  result <- run_pipeline_fixture()

  for (domain in pipeline_available_domains(result)) {

    dataset <- result$datasets[[domain]]

    expect_false(anyNA(dataset$DOMAIN))

    expect_true(
      all(dataset$DOMAIN == domain)
    )
  }
})

test_that("all domains contain required identifier variables", {

  result <- run_pipeline_fixture()

  for (domain in pipeline_available_domains(result)) {

    expect_true(
      all(
        c("STUDYID", "DOMAIN", "USUBJID") %in%
          names(result$datasets[[domain]])
      )
    )
  }
})

test_that("custom study identifiers propagate across all domains", {

  result <- run_pipeline_fixture(
    study_id = "TESTSTUDY002"
  )

  expect_identical(
    result$study_id,
    "TESTSTUDY002"
  )

  for (domain in pipeline_available_domains(result)) {

    expect_true(
      all(
        result$datasets[[domain]]$STUDYID ==
          "TESTSTUDY002"
      )
    )
  }
})

# ============================================================
# 4. Cross-domain referential integrity
# ============================================================

test_that("DM contains unique subject identifiers", {

  result <- run_pipeline_fixture()

  dm <- result$datasets$DM

  expect_false(anyNA(dm$USUBJID))
  expect_false(anyDuplicated(dm$USUBJID) > 0L)
})

test_that("all observation subjects exist in DM", {

  result <- run_pipeline_fixture()

  dm_subjects <- result$datasets$DM$USUBJID

  for (domain in c("AE", "VS", "LB")) {

    dataset <- result$datasets[[domain]]

    expect_true(
      all(dataset$USUBJID %in% dm_subjects)
    )
  }
})

test_that("observation domain primary keys are unique", {

  result <- run_pipeline_fixture()

  for (domain in c("AE", "VS", "LB")) {

    dataset <- result$datasets[[domain]]

    key_columns <- c(
      "USUBJID",
      paste0(domain, "SEQ")
    )

    expect_true(
      all(key_columns %in% names(dataset))
    )

    expect_false(
      anyDuplicated(dataset[key_columns]) > 0L
    )
  }
})

test_that("sequence numbers are consecutive within subjects", {

  result <- run_pipeline_fixture()

  for (domain in c("AE", "VS", "LB")) {

    dataset <- result$datasets[[domain]]

    sequence_variable <- paste0(domain, "SEQ")

    subject_sequences <- split(
      dataset[[sequence_variable]],
      dataset$USUBJID
    )

    for (subject_sequence in subject_sequences) {

      expect_equal(
        sort(as.integer(subject_sequence)),
        seq_along(subject_sequence)
      )
    }
  }
})

# ============================================================
# 5. Legacy and metadata-driven equivalence
# ============================================================

test_that("legacy and metadata pipelines generate identical DM", {

  legacy <- run_pipeline_fixture()

  metadata <- run_pipeline_fixture(
    metadata = TRUE
  )

  expect_identical(
    legacy$datasets$DM,
    metadata$datasets$DM
  )
})

test_that("legacy and metadata pipelines generate identical AE", {

  legacy <- run_pipeline_fixture()

  metadata <- run_pipeline_fixture(
    metadata = TRUE
  )

  expect_identical(
    legacy$datasets$AE,
    metadata$datasets$AE
  )
})

test_that("legacy and metadata pipelines generate identical VS", {

  legacy <- run_pipeline_fixture()

  metadata <- run_pipeline_fixture(
    metadata = TRUE
  )

  expect_identical(
    legacy$datasets$VS,
    metadata$datasets$VS
  )
})

test_that("legacy and metadata pipelines generate identical LB", {

  legacy <- run_pipeline_fixture()

  metadata <- run_pipeline_fixture(
    metadata = TRUE
  )

  expect_identical(
    legacy$datasets$LB,
    metadata$datasets$LB
  )
})

test_that("legacy and metadata workflows have equivalent domain coverage", {

  legacy <- run_pipeline_fixture()

  metadata <- run_pipeline_fixture(
    metadata = TRUE
  )

  expect_setequal(
    pipeline_available_domains(legacy),
    pipeline_available_domains(metadata)
  )

  for (domain in pipeline_available_domains(legacy)) {

    expect_identical(
      dim(legacy$datasets[[domain]]),
      dim(metadata$datasets[[domain]])
    )
  }
})

# ============================================================
# 6. Optional domain orchestration
# ============================================================

test_that("pipeline supports DM-only execution", {

  fixture <- make_pipeline_fixture()

  fixture["raw_ae"] <- list(NULL)
  fixture["raw_vs"] <- list(NULL)
  fixture["raw_lb"] <- list(NULL)

  result <- run_pipeline_fixture(
    fixture = fixture
  )

  expect_true(pipeline_success(result))

  expect_identical(
    pipeline_available_domains(result),
    "DM"
  )

  expect_null(result$datasets$AE)
  expect_null(result$datasets$VS)
  expect_null(result$datasets$LB)
})

test_that("pipeline supports DM and AE execution", {

  fixture <- make_pipeline_fixture()

  fixture["raw_vs"] <- list(NULL)
  fixture["raw_lb"] <- list(NULL)

  result <- run_pipeline_fixture(
    fixture = fixture
  )

  expect_true(pipeline_success(result))

  expect_setequal(
    pipeline_available_domains(result),
    c("DM", "AE")
  )
})

test_that("pipeline supports DM and VS execution", {

  fixture <- make_pipeline_fixture()

  fixture["raw_ae"] <- list(NULL)
  fixture["raw_lb"] <- list(NULL)

  result <- run_pipeline_fixture(
    fixture = fixture
  )

  expect_true(pipeline_success(result))

  expect_setequal(
    pipeline_available_domains(result),
    c("DM", "VS")
  )
})

test_that("pipeline supports DM and LB execution", {

  fixture <- make_pipeline_fixture()

  fixture["raw_ae"] <- list(NULL)
  fixture["raw_vs"] <- list(NULL)

  result <- run_pipeline_fixture(
    fixture = fixture
  )

  expect_true(pipeline_success(result))

  expect_setequal(
    pipeline_available_domains(result),
    c("DM", "LB")
  )
})

test_that("metadata workflow supports optional domains", {

  fixture <- make_pipeline_fixture()

  fixture["raw_ae"] <- list(NULL)
  fixture["raw_lb"] <- list(NULL)

  result <- run_pipeline_fixture(
    fixture = fixture,
    metadata = TRUE
  )

  expect_true(pipeline_success(result))

  expect_setequal(
    pipeline_available_domains(result),
    c("DM", "VS")
  )
})

# ============================================================
# 7. Structural validation integration
# ============================================================

test_that("pipeline produces a non-empty validation report", {

  result <- run_pipeline_fixture()

  expect_s3_class(
    result$validation_report,
    "data.frame"
  )

  expect_true(
    nrow(result$validation_report) > 0L
  )

  expect_true(
    "status" %in% names(result$validation_report)
  )
})

test_that("valid source data produces no failed structural checks", {

  result <- run_pipeline_fixture()

  statuses <- toupper(
    as.character(result$validation_report$status)
  )

  expect_false(
    any(statuses %in% c("FAIL", "FAILED", "ERROR"))
  )
})

test_that("structural validation succeeds in metadata mode", {

  result <- run_pipeline_fixture(
    metadata = TRUE
  )

  statuses <- toupper(
    as.character(result$validation_report$status)
  )

  expect_false(
    any(statuses %in% c("FAIL", "FAILED", "ERROR"))
  )
})

# ============================================================
# 8. Clinical data quality integration
# ============================================================

test_that("clinical data quality checks run by default", {

  result <- run_pipeline_fixture()

  expect_s3_class(
    result$quality_report,
    "data.frame"
  )

  expect_true(
    nrow(result$quality_report) > 0L
  )
})

test_that("quality checks can be disabled without changing datasets", {

  enabled <- run_pipeline_fixture(
    run_quality_checks = TRUE
  )

  disabled <- run_pipeline_fixture(
    run_quality_checks = FALSE
  )

  expect_identical(
    enabled$datasets,
    disabled$datasets
  )

  expect_true(pipeline_success(disabled))

  expect_true(
    is.null(disabled$quality_report) ||
      (
        is.data.frame(disabled$quality_report) &&
        nrow(disabled$quality_report) == 0L
      )
  )
})

test_that("quality checks do not modify generated datasets", {

  fixture <- make_pipeline_fixture()

  without_quality <- run_pipeline_fixture(
    fixture = fixture,
    run_quality_checks = FALSE
  )

  with_quality <- run_pipeline_fixture(
    fixture = fixture,
    run_quality_checks = TRUE
  )

  expect_identical(
    without_quality$datasets,
    with_quality$datasets
  )
})

# ============================================================
# 9. Strict and non-strict execution
# ============================================================

test_that("valid datasets are equivalent in strict and non-strict modes", {

  strict_result <- run_pipeline_fixture(
    strict = TRUE
  )

  non_strict_result <- run_pipeline_fixture(
    strict = FALSE
  )

  expect_identical(
    strict_result$datasets,
    non_strict_result$datasets
  )

  expect_true(pipeline_success(strict_result))
  expect_true(pipeline_success(non_strict_result))
})

test_that("invalid source data fails even in non-strict mode", {

  fixture <- make_pipeline_fixture()

  fixture$raw_vs$subject_id[1] <- "UNKNOWN_SUBJECT"

  expect_error(
    run_pipeline_fixture(
      fixture = fixture,
      strict = FALSE
    )
  )
})

test_that("non-strict mode does not bypass required source columns", {

  fixture <- make_pipeline_fixture()

  fixture$raw_lb$lab_test <- NULL

  expect_error(
    run_pipeline_fixture(
      fixture = fixture,
      strict = FALSE
    )
  )
})

# ============================================================
# 10. Domain-level error propagation
# ============================================================

test_that("missing DM source data is rejected", {

  fixture <- make_pipeline_fixture()

  fixture["raw_dm"] <- list(NULL)

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

test_that("invalid DM source structure is rejected", {

  fixture <- make_pipeline_fixture()

  fixture$raw_dm <- "invalid"

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

test_that("missing DM identifier columns are rejected", {

  fixture <- make_pipeline_fixture()

  fixture$raw_dm$subject_id <- NULL

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

test_that("unknown AE subjects are rejected", {

  fixture <- make_pipeline_fixture()

  fixture$raw_ae$subject_id[1] <- "UNKNOWN_SUBJECT"

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

test_that("unknown VS subjects are rejected", {

  fixture <- make_pipeline_fixture()

  fixture$raw_vs$subject_id[1] <- "UNKNOWN_SUBJECT"

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

test_that("unknown LB subjects are rejected", {

  fixture <- make_pipeline_fixture()

  fixture$raw_lb$subject_id[1] <- "UNKNOWN_SUBJECT"

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

test_that("unsupported vital signs test codes are rejected", {

  fixture <- make_pipeline_fixture()

  fixture$raw_vs$test_code[1] <- "INVALID_TEST"

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

test_that("unsupported laboratory test codes are rejected", {

  fixture <- make_pipeline_fixture()

  fixture$raw_lb$lab_test[1] <- "INVALID_TEST"

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

test_that("invalid laboratory reference ranges are rejected", {

  fixture <- make_pipeline_fixture()

  fixture$raw_lb$lower_limit[1] <- 100
  fixture$raw_lb$upper_limit[1] <- 10

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

test_that("duplicate laboratory source identifiers are rejected", {

  fixture <- make_pipeline_fixture()

  fixture$raw_lb$lab_id[2] <-
    fixture$raw_lb$lab_id[1]

  expect_error(
    run_pipeline_fixture(fixture = fixture)
  )
})

# ============================================================
# 11. Pipeline configuration validation
# ============================================================

test_that("empty study identifiers are rejected", {

  expect_error(
    run_pipeline_fixture(study_id = "")
  )
})

test_that("missing study identifiers are rejected", {

  expect_error(
    run_pipeline_fixture(study_id = NA_character_)
  )
})

test_that("invalid strict configuration is rejected", {

  expect_error(
    run_pipeline_fixture(strict = "TRUE")
  )
})

test_that("invalid quality-check configuration is rejected", {

  expect_error(
    run_pipeline_fixture(run_quality_checks = NA)
  )
})

test_that("invalid verbose configuration is rejected", {

  expect_error(
    run_pipeline_fixture(verbose = c(TRUE, FALSE))
  )
})

test_that("nonexistent metadata directories are rejected", {

  fixture <- make_pipeline_fixture()

  expect_error(
    run_sdtm_pipeline(
      raw_dm = fixture$raw_dm,
      raw_ae = fixture$raw_ae,
      raw_vs = fixture$raw_vs,
      raw_lb = fixture$raw_lb,
      study_id = "STUDY001",
      mapping_dir = tempfile("missing_mapping_")
    )
  )
})

test_that("missing required mapping files are rejected", {

  fixture <- make_pipeline_fixture()

  mapping_dir <- tempfile("empty_mapping_")

  dir.create(mapping_dir)

  tryCatch(
    {
      expect_error(
        run_sdtm_pipeline(
          raw_dm = fixture$raw_dm,
          raw_ae = fixture$raw_ae,
          raw_vs = fixture$raw_vs,
          raw_lb = fixture$raw_lb,
          study_id = "STUDY001",
          mapping_dir = mapping_dir
        )
      )
    },
    finally = unlink(
      mapping_dir,
      recursive = TRUE
    )
  )
})

# ============================================================
# 12. Determinism and source preservation
# ============================================================

test_that("repeated legacy executions produce identical datasets", {

  fixture <- make_pipeline_fixture()

  first <- run_pipeline_fixture(
    fixture = fixture
  )

  second <- run_pipeline_fixture(
    fixture = fixture
  )

  expect_identical(
    first$datasets,
    second$datasets
  )
})

test_that("repeated metadata executions produce identical datasets", {

  fixture <- make_pipeline_fixture()

  first <- run_pipeline_fixture(
    fixture = fixture,
    metadata = TRUE
  )

  second <- run_pipeline_fixture(
    fixture = fixture,
    metadata = TRUE
  )

  expect_identical(
    first$datasets,
    second$datasets
  )
})

test_that("pipeline does not modify raw source datasets", {

  fixture <- make_pipeline_fixture()

  original <- fixture

  run_pipeline_fixture(
    fixture = fixture,
    metadata = TRUE
  )

  expect_identical(
    fixture,
    original
  )
})

test_that("legacy and metadata execution preserve input column names", {

  fixture <- make_pipeline_fixture()

  original_names <- lapply(
    fixture,
    names
  )

  run_pipeline_fixture(
    fixture = fixture,
    metadata = FALSE
  )

  run_pipeline_fixture(
    fixture = fixture,
    metadata = TRUE
  )

  expect_identical(
    lapply(fixture, names),
    original_names
  )
})

# ============================================================
# 13. End-to-end pipeline and export integration
# ============================================================

test_that("metadata pipeline results can be exported end to end", {

  output_dir <- tempfile("pipeline_e2e_")

  dir.create(output_dir)

  tryCatch(
    {
      result <- run_pipeline_fixture(
        metadata = TRUE
      )

      exported <- export_sdtm_results(
        result = result,
        output_dir = output_dir,
        run_id = "metadata_e2e",
        verify_integrity = TRUE
      )

      expect_true(pipeline_success(result))

      expect_identical(
        exported$status,
        "SUCCESS"
      )

      expect_true(
        all(file.exists(exported$files$path))
      )

      expect_equal(
        sum(exported$files$category == "dataset"),
        4L
      )

      expect_true(
        file.exists(exported$manifest_path)
      )

      expect_identical(
        unname(tools::md5sum(exported$files$path)),
        exported$files$md5
      )
    },
    finally = unlink(
      output_dir,
      recursive = TRUE
    )
  )
})

test_that("legacy pipeline results can be exported end to end", {

  output_dir <- tempfile("pipeline_legacy_e2e_")

  dir.create(output_dir)

  tryCatch(
    {
      result <- run_pipeline_fixture()

      exported <- export_sdtm_results(
        result = result,
        output_dir = output_dir,
        run_id = "legacy_e2e"
      )

      expect_identical(
        exported$status,
        "SUCCESS"
      )

      expect_setequal(
        exported$available_domains,
        c("DM", "AE", "VS", "LB")
      )

      expect_true(
        all(file.exists(exported$files$path))
      )
    },
    finally = unlink(
      output_dir,
      recursive = TRUE
    )
  )
})

test_that("exported domain metrics agree with pipeline datasets", {

  output_dir <- tempfile("pipeline_metrics_")

  dir.create(output_dir)

  tryCatch(
    {
      result <- run_pipeline_fixture(
        metadata = TRUE
      )

      exported <- export_sdtm_results(
        result = result,
        output_dir = output_dir,
        run_id = "metrics_e2e"
      )

      for (domain in pipeline_available_domains(result)) {

        dataset <- result$datasets[[domain]]

        metrics <- exported$domain_metrics[
          exported$domain_metrics$domain == domain,
          ,
          drop = FALSE
        ]

        expect_equal(
          metrics$records,
          nrow(dataset)
        )

        expect_equal(
          metrics$variables,
          ncol(dataset)
        )

        expect_equal(
          metrics$unique_subjects,
          length(unique(dataset$USUBJID))
        )
      }

      expected_total <- sum(
        vapply(
          result$datasets,
          nrow,
          integer(1)
        )
      )

      expect_equal(
        exported$export_summary$total_records,
        expected_total
      )
    },
    finally = unlink(
      output_dir,
      recursive = TRUE
    )
  )
})

test_that("legacy and metadata exports have identical dataset checksums", {

  output_dir <- tempfile("pipeline_equivalence_")

  dir.create(output_dir)

  tryCatch(
    {
      legacy <- run_pipeline_fixture()

      metadata <- run_pipeline_fixture(
        metadata = TRUE
      )

      legacy_export <- export_sdtm_results(
        result = legacy,
        output_dir = output_dir,
        run_id = "legacy"
      )

      metadata_export <- export_sdtm_results(
        result = metadata,
        output_dir = output_dir,
        run_id = "metadata"
      )

      legacy_files <- legacy_export$files[
        legacy_export$files$category == "dataset",
        ,
        drop = FALSE
      ]

      metadata_files <- metadata_export$files[
        metadata_export$files$category == "dataset",
        ,
        drop = FALSE
      ]

      legacy_hashes <- stats::setNames(
        legacy_files$md5,
        legacy_files$name
      )

      metadata_hashes <- stats::setNames(
        metadata_files$md5,
        metadata_files$name
      )

      expect_identical(
        legacy_hashes[sort(names(legacy_hashes))],
        metadata_hashes[sort(names(metadata_hashes))]
      )
    },
    finally = unlink(
      output_dir,
      recursive = TRUE
    )
  )
})

test_that("DM-only pipeline can be exported end to end", {

  output_dir <- tempfile("pipeline_dm_only_")

  dir.create(output_dir)

  tryCatch(
    {
      fixture <- make_pipeline_fixture()

      fixture["raw_ae"] <- list(NULL)
      fixture["raw_vs"] <- list(NULL)
      fixture["raw_lb"] <- list(NULL)

      result <- run_pipeline_fixture(
        fixture = fixture,
        metadata = TRUE
      )

      exported <- export_sdtm_results(
        result = result,
        output_dir = output_dir,
        run_id = "dm_only"
      )

      expect_identical(
        exported$available_domains,
        "DM"
      )

      expect_equal(
        sum(exported$files$category == "dataset"),
        1L
      )
    },
    finally = unlink(
      output_dir,
      recursive = TRUE
    )
  )
})

# ============================================================
# End of Multi-Domain Pipeline Integration Tests
# ============================================================
