# ============================================================
# Multi-Domain SDTM Validation Tests
# ============================================================
#
# Project: SDTM Dataset Generator
# Package: sdtmgenerator
#
# Purpose:
#   Verify consolidated structural, domain-specific, and
#   cross-domain validation of synthetic SDTM-like datasets.
#
# Scope:
#   - Demographics (DM)
#   - Adverse Events (AE)
#   - Vital Signs (VS)
#   - Laboratory Test Results (LB)
#
# Validation coverage:
#   - Domain availability
#   - Dataset structure
#   - Identifier completeness
#   - Domain consistency
#   - Study consistency
#   - Primary key uniqueness
#   - Referential integrity
#   - Domain-specific validation
#   - Strict and reporting modes
#   - Metadata-driven integration
#   - Deterministic behavior
#   - Input immutability
#
# All source data are synthetic demonstration data.
# These tests do not establish full CDISC SDTM compliance.
#
# ============================================================


# ============================================================
# 1. Test fixtures and reusable helpers
# ============================================================

# Locate a file distributed with the package.
#
# system.file() supports execution against an installed
# package, including R CMD check environments.

sdtm_test_file <- function(directory, filename) {

  path <- system.file(
    directory,
    filename,
    package = "sdtmgenerator"
  )

  if (!nzchar(path) || !file.exists(path)) {
    stop(
      paste(
        "Required SDTM test file not found:",
        directory,
        filename
      ),
      call. = FALSE
    )
  }

  path
}


# Read synthetic source data while preserving leading
# zeros in subject and site identifiers.

read_sdtm_test_source <- function(filename) {

  readr::read_csv(
    sdtm_test_file("extdata", filename),
    col_types = readr::cols(
      subject_id = readr::col_character(),
      site_id = readr::col_character(),
      .default = readr::col_guess()
    ),
    show_col_types = FALSE
  )
}


# Generate a complete collection of valid SDTM-like
# datasets using either the legacy or metadata workflow.

make_sdtm_validation_fixture <- function(
    metadata = FALSE
) {

  raw_dm <- read_sdtm_test_source("raw_dm.csv")
  raw_ae <- read_sdtm_test_source("raw_ae.csv")
  raw_vs <- read_sdtm_test_source("raw_vs.csv")
  raw_lb <- read_sdtm_test_source("raw_lb.csv")

  study_id <- "STUDY001"

  mapping_path <- function(domain) {

    if (!metadata) {
      return(NULL)
    }

    sdtm_test_file(
      "mappings",
      paste0(
        tolower(domain),
        "_mapping.csv"
      )
    )
  }

  dm <- generate_dm(
    raw_data = raw_dm,
    study_id = study_id,
    mapping_path = mapping_path("DM")
  )

  ae <- generate_ae(
    raw_data = raw_ae,
    dm = dm,
    mapping_path = mapping_path("AE")
  )

  vs <- generate_vs(
    raw_data = raw_vs,
    dm = dm,
    mapping_path = mapping_path("VS")
  )

  lb <- generate_lb(
    raw_data = raw_lb,
    dm = dm,
    mapping_path = mapping_path("LB")
  )

  list(
    study_id = study_id,
    raw_dm = raw_dm,
    raw_ae = raw_ae,
    raw_vs = raw_vs,
    raw_lb = raw_lb,
    dm = dm,
    ae = ae,
    vs = vs,
    lb = lb
  )
}


# Execute consolidated validation using a fixture.

run_sdtm_fixture_validation <- function(
    fixture,
    strict = FALSE
) {

  validate_sdtm(
    dm = fixture$dm,
    ae = fixture$ae,
    vs = fixture$vs,
    lb = fixture$lb,
    strict = strict
  )
}


# Extract an individual validation check.

get_sdtm_check <- function(
    report,
    domain,
    check_id
) {

  report[
    report$domain == domain &
      report$check_id == check_id,
    ,
    drop = FALSE
  ]
}


# Verify that an individual validation check exists
# exactly once and returns the expected status.

expect_sdtm_check_status <- function(
    report,
    domain,
    check_id,
    expected_status
) {

  result <- get_sdtm_check(
    report,
    domain,
    check_id
  )

  expect_equal(
    nrow(result),
    1L
  )

  expect_identical(
    result$status,
    expected_status
  )

  invisible(result)
}


# ============================================================
# 2. Valid multi-domain datasets
# ============================================================

test_that("Valid SDTM domains pass consolidated validation", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_s3_class(
    report,
    "data.frame"
  )

  expect_equal(
    sum(report$status == "FAIL"),
    0L
  )

  expect_true(
    any(report$status == "PASS")
  )
})


test_that("All supported domains appear in the report", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_setequal(
    unique(report$domain),
    c("DM", "AE", "VS", "LB")
  )
})


test_that("Complete SDTM validation returns all expected checks", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_equal(
    nrow(report),
    36L
  )

  expect_equal(
    sum(report$status == "PASS"),
    35L
  )

  expect_equal(
    sum(report$status == "FAIL"),
    0L
  )

  expect_equal(
    sum(report$status == "SKIP"),
    1L
  )
})


test_that("DM is recognized as the reference domain", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  result <- expect_sdtm_check_status(
    report,
    "DM",
    "SDTM009",
    "SKIP"
  )

  expect_match(
    result$message,
    "reference domain",
    ignore.case = TRUE
  )
})


# ============================================================
# 3. Validation report structure
# ============================================================

test_that("Validation report contains the expected columns", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expected_columns <- c(
    "check_id",
    "domain",
    "category",
    "check",
    "status",
    "message"
  )

  expect_identical(
    names(report),
    expected_columns
  )
})


test_that("Validation report columns use character types", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_true(
    all(
      vapply(
        report,
        is.character,
        logical(1)
      )
    )
  )
})


test_that("Validation report contains supported status values", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_true(
    all(
      report$status %in%
        c("PASS", "FAIL", "SKIP")
    )
  )
})


test_that("Validation report does not contain missing values", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_false(
    anyNA(report)
  )

  expect_true(
    all(nzchar(report$message))
  )

  expect_true(
    all(nzchar(report$check))
  )

  expect_true(
    all(nzchar(report$category))
  )
})


test_that("Validation check identifiers are stable", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expected_ids <- sprintf(
    "SDTM%03d",
    seq_len(9L)
  )

  expect_setequal(
    unique(report$check_id),
    expected_ids
  )
})


test_that("Validation report has unique domain-check keys", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_equal(
    anyDuplicated(
      report[c("domain", "check_id")]
    ),
    0L
  )
})


# ============================================================
# 4. Domain availability
# ============================================================

test_that("DM can be validated without optional domains", {

  fixture <- make_sdtm_validation_fixture()

  report <- validate_sdtm(
    dm = fixture$dm,
    strict = FALSE
  )

  expect_equal(
    sum(report$status == "FAIL"),
    0L
  )

  expect_sdtm_check_status(
    report,
    "DM",
    "SDTM001",
    "PASS"
  )

  for (domain in c("AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM001",
      "SKIP"
    )
  }
})


test_that("Missing optional domains do not cause strict failure", {

  fixture <- make_sdtm_validation_fixture()

  expect_no_error(
    validate_sdtm(
      dm = fixture$dm,
      strict = TRUE
    )
  )
})


test_that("Partial domain collections are supported", {

  fixture <- make_sdtm_validation_fixture()

  report <- validate_sdtm(
    dm = fixture$dm,
    ae = fixture$ae,
    strict = FALSE
  )

  expect_equal(
    sum(report$status == "PASS"),
    17L
  )

  expect_equal(
    sum(report$status == "FAIL"),
    0L
  )

  expect_equal(
    sum(report$status == "SKIP"),
    3L
  )
})


test_that("Missing DM is reported as a validation failure", {

  report <- validate_sdtm(
    dm = NULL,
    strict = FALSE
  )

  expect_sdtm_check_status(
    report,
    "DM",
    "SDTM001",
    "FAIL"
  )
})


test_that("Missing DM causes failure in strict mode", {

  expect_error(
    validate_sdtm(
      dm = NULL,
      strict = TRUE
    ),
    "SDTM validation failed"
  )
})


# ============================================================
# 5. Dataset structural validation
# ============================================================

test_that("Non-data.frame DM input is rejected", {

  report <- validate_sdtm(
    dm = "invalid dataset",
    strict = FALSE
  )

  expect_sdtm_check_status(
    report,
    "DM",
    "SDTM002",
    "FAIL"
  )
})


test_that("Non-data.frame optional domains are rejected", {

  fixture <- make_sdtm_validation_fixture()

  report <- validate_sdtm(
    dm = fixture$dm,
    ae = list("invalid"),
    vs = matrix(1:4, nrow = 2),
    lb = 123,
    strict = FALSE
  )

  for (domain in c("AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM002",
      "FAIL"
    )
  }
})


test_that("Empty DM datasets are rejected", {

  fixture <- make_sdtm_validation_fixture()

  empty_dm <- fixture$dm[
    0,
    ,
    drop = FALSE
  ]

  report <- validate_sdtm(
    dm = empty_dm,
    strict = FALSE
  )

  expect_sdtm_check_status(
    report,
    "DM",
    "SDTM002",
    "FAIL"
  )
})


test_that("Duplicate dataset column names are rejected", {

  fixture <- make_sdtm_validation_fixture()

  invalid_ae <- as.data.frame(
    fixture$ae
  )

  names(invalid_ae)[2] <-
    names(invalid_ae)[1]

  report <- validate_sdtm(
    dm = fixture$dm,
    ae = invalid_ae,
    strict = FALSE
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM002",
    "FAIL"
  )
})


test_that("Missing DM identifier columns are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$dm$USUBJID <- NULL

  report <- run_sdtm_fixture_validation(
    fixture
  )

  result <- expect_sdtm_check_status(
    report,
    "DM",
    "SDTM003",
    "FAIL"
  )

  expect_match(
    result$message,
    "USUBJID"
  )
})


test_that("Missing sequence columns are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$AESEQ <- NULL
  fixture$vs$VSSEQ <- NULL
  fixture$lb$LBSEQ <- NULL

  report <- run_sdtm_fixture_validation(
    fixture
  )

  for (domain in c("AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM003",
      "FAIL"
    )
  }
})


test_that("Missing identifier columns skip dependent checks", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$USUBJID <- NULL

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM004",
    "SKIP"
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM008",
    "SKIP"
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM009",
    "SKIP"
  )
})


# ============================================================
# 6. Identifier completeness
# ============================================================

test_that("Missing subject identifiers are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$USUBJID[1] <- NA_character_

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM004",
    "FAIL"
  )
})


test_that("Empty subject identifiers are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$vs$USUBJID[1] <- ""

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "VS",
    "SDTM004",
    "FAIL"
  )
})


test_that("Whitespace-only identifiers are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$lb$USUBJID[1] <- "   "

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "LB",
    "SDTM004",
    "FAIL"
  )
})


test_that("Missing study identifiers are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$dm$STUDYID[1] <- NA_character_

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "DM",
    "SDTM004",
    "FAIL"
  )
})


test_that("Missing sequence identifiers are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$AESEQ[1] <- NA_integer_
  fixture$vs$VSSEQ[1] <- NA_integer_
  fixture$lb$LBSEQ[1] <- NA_integer_

  report <- run_sdtm_fixture_validation(
    fixture
  )

  for (domain in c("AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM004",
      "FAIL"
    )
  }
})


# ============================================================
# 7. Domain identifier consistency
# ============================================================

test_that("Valid DOMAIN identifiers pass consistency checks", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  for (domain in c("DM", "AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM006",
      "PASS"
    )
  }
})


test_that("Incorrect DOMAIN identifiers are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$DOMAIN[1] <- "LB"
  fixture$vs$DOMAIN[1] <- "AE"
  fixture$lb$DOMAIN[1] <- "VS"

  report <- run_sdtm_fixture_validation(
    fixture
  )

  for (domain in c("AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM006",
      "FAIL"
    )
  }
})


test_that("Missing DOMAIN values skip consistency checks", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$DOMAIN[1] <- NA_character_

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM004",
    "FAIL"
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM006",
    "SKIP"
  )
})


# ============================================================
# 8. Study identifier consistency
# ============================================================

test_that("Consistent study identifiers pass validation", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  for (domain in c("DM", "AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM007",
      "PASS"
    )
  }
})


test_that("Multiple studies in DM are rejected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$dm$STUDYID[1] <- "STUDY002"

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "DM",
    "SDTM007",
    "FAIL"
  )
})


test_that("Inconsistent AE study identifiers are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$STUDYID[1] <- "INVALID_STUDY"

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM007",
    "FAIL"
  )
})


test_that("Inconsistent VS and LB study identifiers are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$vs$STUDYID[1] <- "INVALID_STUDY"
  fixture$lb$STUDYID[1] <- "INVALID_STUDY"

  report <- run_sdtm_fixture_validation(
    fixture
  )

  for (domain in c("VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM007",
      "FAIL"
    )
  }
})


test_that("Study consistency requires a valid DM reference", {

  fixture <- make_sdtm_validation_fixture()

  report <- validate_sdtm(
    dm = NULL,
    ae = fixture$ae,
    vs = fixture$vs,
    lb = fixture$lb,
    strict = FALSE
  )

  for (domain in c("AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM007",
      "SKIP"
    )
  }
})


# ============================================================
# 9. Primary key uniqueness
# ============================================================

test_that("Valid primary keys are unique across all domains", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  for (domain in c("DM", "AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM008",
      "PASS"
    )
  }
})


test_that("Duplicate DM primary keys are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$dm <- rbind(
    fixture$dm,
    fixture$dm[1, , drop = FALSE]
  )

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "DM",
    "SDTM008",
    "FAIL"
  )
})


test_that("Duplicate AE primary keys are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae <- rbind(
    fixture$ae,
    fixture$ae[1, , drop = FALSE]
  )

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM008",
    "FAIL"
  )
})


test_that("Duplicate VS primary keys are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$vs <- rbind(
    fixture$vs,
    fixture$vs[1, , drop = FALSE]
  )

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "VS",
    "SDTM008",
    "FAIL"
  )
})


test_that("Duplicate LB primary keys are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$lb <- rbind(
    fixture$lb,
    fixture$lb[1, , drop = FALSE]
  )

  report <- run_sdtm_fixture_validation(
    fixture
  )

  result <- expect_sdtm_check_status(
    report,
    "LB",
    "SDTM008",
    "FAIL"
  )

  expect_match(
    result$message,
    "1 duplicate"
  )
})


test_that("Missing primary key values skip uniqueness checks", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$AESEQ[1] <- NA_integer_

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM008",
    "SKIP"
  )
})


# ============================================================
# 10. Cross-domain referential integrity
# ============================================================

test_that("All valid subject references exist in DM", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  for (domain in c("AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM009",
      "PASS"
    )
  }
})


test_that("Orphan AE subject references are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN_SUBJECT"

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM009",
    "FAIL"
  )
})


test_that("Orphan VS subject references are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$vs$USUBJID[1] <- "UNKNOWN_SUBJECT"

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "VS",
    "SDTM009",
    "FAIL"
  )
})


test_that("Orphan LB subject references are detected", {

  fixture <- make_sdtm_validation_fixture()

  fixture$lb$USUBJID[1] <- "UNKNOWN_SUBJECT"

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "LB",
    "SDTM009",
    "FAIL"
  )
})


test_that("Referential integrity uses STUDYID and USUBJID", {

  fixture <- make_sdtm_validation_fixture()

  original_subject <- fixture$ae$USUBJID[1]

  fixture$ae$STUDYID[1] <- "WRONG_STUDY"

  expect_true(
    original_subject %in% fixture$dm$USUBJID
  )

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM007",
    "FAIL"
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM009",
    "FAIL"
  )
})


test_that("Multiple orphan records are counted correctly", {

  fixture <- make_sdtm_validation_fixture()

  expect_gte(
    nrow(fixture$lb),
    2L
  )

  fixture$lb$USUBJID[1:2] <-
    "UNKNOWN_SUBJECT"

  report <- run_sdtm_fixture_validation(
    fixture
  )

  result <- expect_sdtm_check_status(
    report,
    "LB",
    "SDTM009",
    "FAIL"
  )

  expect_match(
    result$message,
    "2 records"
  )
})


test_that("Referential checks are skipped without DM", {

  fixture <- make_sdtm_validation_fixture()

  report <- validate_sdtm(
    dm = NULL,
    ae = fixture$ae,
    vs = fixture$vs,
    lb = fixture$lb,
    strict = FALSE
  )

  for (domain in c("AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM009",
      "SKIP"
    )
  }
})


# ============================================================
# 11. Domain-specific validation
# ============================================================

test_that("Existing domain validators are integrated", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  for (domain in c("DM", "AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM005",
      "PASS"
    )
  }
})


test_that("Domain-specific DM failures are captured", {

  fixture <- make_sdtm_validation_fixture()

  fixture$dm$AGE <- NULL

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "DM",
    "SDTM005",
    "FAIL"
  )
})


test_that("Domain-specific AE failures are captured", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$AETERM <- NULL

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM005",
    "FAIL"
  )
})


test_that("Domain-specific VS failures are captured", {

  fixture <- make_sdtm_validation_fixture()

  fixture$vs$VSTESTCD <- NULL

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "VS",
    "SDTM005",
    "FAIL"
  )
})


test_that("Domain-specific LB failures are captured", {

  fixture <- make_sdtm_validation_fixture()

  fixture$lb$LBTESTCD <- NULL

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "LB",
    "SDTM005",
    "FAIL"
  )
})


test_that("Dependent validators are skipped when DM fails", {

  fixture <- make_sdtm_validation_fixture()

  fixture$dm$AGE <- NULL

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "DM",
    "SDTM005",
    "FAIL"
  )

  for (domain in c("AE", "VS", "LB")) {

    expect_sdtm_check_status(
      report,
      domain,
      "SDTM005",
      "SKIP"
    )
  }
})


# ============================================================
# 12. Strict and reporting modes
# ============================================================

test_that("Strict mode accepts valid datasets", {

  fixture <- make_sdtm_validation_fixture()

  expect_no_error(
    run_sdtm_fixture_validation(
      fixture,
      strict = TRUE
    )
  )
})


test_that("Strict mode rejects invalid datasets", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN_SUBJECT"

  expect_error(
    run_sdtm_fixture_validation(
      fixture,
      strict = TRUE
    ),
    "SDTM validation failed"
  )
})


test_that("Strict errors contain domain and check identifiers", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN_SUBJECT"

  expect_error(
    run_sdtm_fixture_validation(
      fixture,
      strict = TRUE
    ),
    "AE/SDTM009"
  )
})


test_that("Reporting mode returns failures without stopping", {

  fixture <- make_sdtm_validation_fixture()

  fixture$vs$USUBJID[1] <- "UNKNOWN_SUBJECT"

  expect_no_error(
    report <- run_sdtm_fixture_validation(
      fixture,
      strict = FALSE
    )
  )

  expect_true(
    any(report$status == "FAIL")
  )

  expect_sdtm_check_status(
    report,
    "VS",
    "SDTM009",
    "FAIL"
  )
})


test_that("Reporting mode evaluates multiple independent failures", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$DOMAIN[1] <- "INVALID"

  fixture$vs$USUBJID[1] <-
    "UNKNOWN_SUBJECT"

  fixture$lb <- rbind(
    fixture$lb,
    fixture$lb[1, , drop = FALSE]
  )

  report <- run_sdtm_fixture_validation(
    fixture,
    strict = FALSE
  )

  expect_sdtm_check_status(
    report,
    "AE",
    "SDTM006",
    "FAIL"
  )

  expect_sdtm_check_status(
    report,
    "VS",
    "SDTM009",
    "FAIL"
  )

  expect_sdtm_check_status(
    report,
    "LB",
    "SDTM008",
    "FAIL"
  )
})


test_that("Strict and reporting modes agree for valid data", {

  fixture <- make_sdtm_validation_fixture()

  strict_report <- run_sdtm_fixture_validation(
    fixture,
    strict = TRUE
  )

  reporting_report <- run_sdtm_fixture_validation(
    fixture,
    strict = FALSE
  )

  expect_identical(
    strict_report,
    reporting_report
  )
})


test_that("Invalid strict arguments are rejected", {

  fixture <- make_sdtm_validation_fixture()

  invalid_values <- list(
    NA,
    NULL,
    "TRUE",
    1,
    logical(),
    c(TRUE, FALSE)
  )

  for (value in invalid_values) {

    expect_error(
      validate_sdtm(
        dm = fixture$dm,
        strict = value
      ),
      "strict must be"
    )
  }
})


# ============================================================
# 13. Metadata-driven integration
# ============================================================

test_that("Metadata-driven domains pass consolidated validation", {

  fixture <- make_sdtm_validation_fixture(
    metadata = TRUE
  )

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_equal(
    sum(report$status == "FAIL"),
    0L
  )

  expect_equal(
    sum(report$status == "PASS"),
    35L
  )

  expect_equal(
    sum(report$status == "SKIP"),
    1L
  )
})


test_that("Legacy and metadata-driven domains are equivalent", {

  legacy <- make_sdtm_validation_fixture(
    metadata = FALSE
  )

  metadata <- make_sdtm_validation_fixture(
    metadata = TRUE
  )

  for (domain in c("dm", "ae", "vs", "lb")) {

    expect_identical(
      legacy[[domain]],
      metadata[[domain]]
    )
  }
})


test_that("Legacy and metadata validation reports are equivalent", {

  legacy <- make_sdtm_validation_fixture(
    metadata = FALSE
  )

  metadata <- make_sdtm_validation_fixture(
    metadata = TRUE
  )

  legacy_report <- run_sdtm_fixture_validation(
    legacy
  )

  metadata_report <- run_sdtm_fixture_validation(
    metadata
  )

  expect_identical(
    legacy_report,
    metadata_report
  )
})


test_that("Metadata-driven generation preserves source record counts", {

  fixture <- make_sdtm_validation_fixture(
    metadata = TRUE
  )

  for (domain in c("dm", "ae", "vs", "lb")) {

    source_name <- paste0(
      "raw_",
      domain
    )

    expect_equal(
      nrow(fixture[[domain]]),
      nrow(fixture[[source_name]])
    )
  }
})


test_that("Invalid metadata-generated domains are detected", {

  fixture <- make_sdtm_validation_fixture(
    metadata = TRUE
  )

  fixture$lb$USUBJID[1] <-
    "UNKNOWN_SUBJECT"

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_sdtm_check_status(
    report,
    "LB",
    "SDTM009",
    "FAIL"
  )
})


# ============================================================
# 14. Deterministic behavior
# ============================================================

test_that("Repeated validation produces identical reports", {

  fixture <- make_sdtm_validation_fixture()

  first_report <- run_sdtm_fixture_validation(
    fixture
  )

  second_report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_identical(
    first_report,
    second_report
  )
})


test_that("Validation reports follow deterministic domain ordering", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expect_identical(
    unique(report$domain),
    c("DM", "AE", "VS", "LB")
  )
})


test_that("Validation checks follow deterministic ordering", {

  fixture <- make_sdtm_validation_fixture()

  report <- run_sdtm_fixture_validation(
    fixture
  )

  expected_ids <- sprintf(
    "SDTM%03d",
    seq_len(9L)
  )

  for (domain in c("DM", "AE", "VS", "LB")) {

    domain_report <- report[
      report$domain == domain,
      ,
      drop = FALSE
    ]

    expect_identical(
      domain_report$check_id,
      expected_ids
    )
  }
})


# ============================================================
# 15. Input data immutability
# ============================================================

test_that("Consolidated validation does not modify input datasets", {

  fixture <- make_sdtm_validation_fixture()

  original_dm <- fixture$dm
  original_ae <- fixture$ae
  original_vs <- fixture$vs
  original_lb <- fixture$lb

  run_sdtm_fixture_validation(
    fixture
  )

  expect_identical(
    fixture$dm,
    original_dm
  )

  expect_identical(
    fixture$ae,
    original_ae
  )

  expect_identical(
    fixture$vs,
    original_vs
  )

  expect_identical(
    fixture$lb,
    original_lb
  )
})


test_that("Failed validation does not modify invalid input data", {

  fixture <- make_sdtm_validation_fixture()

  fixture$ae$USUBJID[1] <-
    "UNKNOWN_SUBJECT"

  original_ae <- fixture$ae

  report <- run_sdtm_fixture_validation(
    fixture,
    strict = FALSE
  )

  expect_true(
    any(report$status == "FAIL")
  )

  expect_identical(
    fixture$ae,
    original_ae
  )
})


test_that("Strict validation errors preserve input datasets", {

  fixture <- make_sdtm_validation_fixture()

  fixture$lb$USUBJID[1] <-
    "UNKNOWN_SUBJECT"

  original_lb <- fixture$lb

  expect_error(
    run_sdtm_fixture_validation(
      fixture,
      strict = TRUE
    ),
    "SDTM validation failed"
  )

  expect_identical(
    fixture$lb,
    original_lb
  )
})


# ============================================================
# End of Multi-Domain SDTM Validation Tests
# ============================================================