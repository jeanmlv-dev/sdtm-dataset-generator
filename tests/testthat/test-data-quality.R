# ============================================================
# Clinical Data Quality Engine - Automated Tests
# ============================================================
#
# Project: SDTM Dataset Generator
#
# Purpose:
#   Validate the clinical data quality assessment engine
#   across the DM, AE, VS and LB domains.
#
# Coverage:
#   - Input validation
#   - Report structure
#   - Data completeness
#   - Primary key uniqueness
#   - Referential integrity
#   - Domain consistency
#   - Controlled terminology
#   - Temporal integrity
#   - Clinical plausibility
#   - Laboratory reference ranges
#   - Configurable plausibility thresholds
#   - Strict execution mode
#   - Metadata-driven integration
#   - Deterministic execution
#   - Source data immutability
#
# All clinical records used in this file are synthetic.
# These tests do not establish full CDISC SDTM compliance.
#
# ============================================================


# ============================================================
# 1. Test fixtures
# ============================================================

# Generate independent synthetic clinical datasets.
#
# Each test receives a new fixture to prevent state leakage
# and unintended dependencies between test cases.

make_quality_fixture <- function() {

  study_id <- "QUALITY001"

  raw_dm <- data.frame(
    subject_id = c("001", "002", "003"),
    site_id = c("101", "101", "101"),
    age = c(35, 48, 62),
    sex = c("M", "F", "M"),
    arm = c("Placebo", "Active", "Active"),
    rfstdtc = c(
      "2026-01-01",
      "2026-01-01",
      "2026-01-01"
    ),
    stringsAsFactors = FALSE
  )

  raw_ae <- data.frame(
    subject_id = c("001", "001", "002", "003"),
    site_id = rep("101", 4),
    event_id = c("AE001", "AE002", "AE003", "AE004"),
    event_term = c(
      "Headache",
      "Nausea",
      "Fatigue",
      "Dizziness"
    ),
    severity = c(
      "Mild",
      "Moderate",
      "Mild",
      "Mild"
    ),
    serious = rep("No", 4),
    relationship = c(
      "Related",
      "Not Related",
      "Related",
      "Not Related"
    ),
    outcome = c(
      "Recovered",
      "Recovered",
      "Recovering",
      "Not Recovered"
    ),
    start_date = c(
      "2026-01-03",
      "2026-01-10",
      "2026-01-05",
      "2026-01-07"
    ),
    end_date = c(
      "2026-01-05",
      "2026-01-12",
      NA_character_,
      NA_character_
    ),
    stringsAsFactors = FALSE
  )

  raw_vs <- data.frame(
    subject_id = rep(c("001", "002", "003"), each = 4),
    site_id = rep("101", 12),
    visit = rep("BASELINE", 12),
    visitnum = rep(1, 12),
    test_code = rep(
      c("SYSBP", "DIABP", "HR", "TEMP"),
      3
    ),
    result = c(
      120, 80, 72, 36.8,
      118, 76, 68, 98.6,
      130, 85, 80, 37.0
    ),
    unit = c(
      "mmHg", "mmHg", "beats/min", "C",
      "mmHg", "mmHg", "beats/min", "F",
      "mmHg", "mmHg", "beats/min", "C"
    ),
    assessment_date = rep("2026-01-01", 12),
    stringsAsFactors = FALSE
  )

  raw_lb <- data.frame(
    subject_id = rep(c("001", "002", "003"), each = 3),
    site_id = rep("101", 9),
    lab_id = sprintf("LB%04d", seq_len(9)),
    lab_test = rep(c("HGB", "WBC", "CRP"), 3),
    result = c(
      13.6, 6.3, 0.9,
      13.9, 6.7, 1.7,
      14.2, 7.1, 2.5
    ),
    unit = rep(c("g/dL", "10^9/L", "mg/L"), 3),
    lower_limit = rep(c(12, 4, 0), 3),
    upper_limit = rep(c(17.5, 11, 5), 3),
    collection_date = rep("2026-01-01", 9),
    visit = rep("Baseline", 9),
    visitnum = rep(1, 9),
    stringsAsFactors = FALSE
  )

  dm <- generate_dm(
    raw_data = raw_dm,
    study_id = study_id
  )

  ae <- generate_ae(
    raw_data = raw_ae,
    dm = dm
  )

  vs <- generate_vs(
    raw_data = raw_vs,
    dm = dm
  )

  lb <- generate_lb(
    raw_data = raw_lb,
    dm = dm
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


# ============================================================
# 2. Test helper functions
# ============================================================

# Execute the quality engine using a synthetic fixture.

run_quality_fixture <- function(
    fixture,
    strict = FALSE,
    ...
) {

  check_data_quality(
    dm = fixture$dm,
    ae = fixture$ae,
    vs = fixture$vs,
    lb = fixture$lb,
    strict = strict,
    ...
  )
}


# Return all rules with detected quality issues.

get_quality_issues <- function(report) {

  report[
    report$status %in% c("FAIL", "WARN"),
    ,
    drop = FALSE
  ]
}


# Return all failed ERROR-level rules.

get_quality_errors <- function(report) {

  report[
    report$status == "FAIL" &
      report$severity == "ERROR",
    ,
    drop = FALSE
  ]
}


# Retrieve a specific quality rule.

get_quality_rule <- function(report, rule_id) {

  report[
    report$rule_id == rule_id,
    ,
    drop = FALSE
  ]
}


# Determine whether a domain contains detected issues.

has_domain_issue <- function(report, domain) {

  any(
    report$domain == domain &
      report$status %in% c("FAIL", "WARN")
  )
}


# Retrieve the default demonstration plausibility limits.

quality_default_limits <- function() {

  list(
    SYSBP = c(40, 300),
    DIABP = c(20, 200),
    HR = c(20, 250),
    TEMP = c(25, 45),
    WEIGHT = c(1, 500),
    HEIGHT = c(30, 250)
  )
}


# ============================================================
# 3. Input validation
# ============================================================

test_that("Quality engine accepts valid clinical datasets", {

  fixture <- make_quality_fixture()

  expect_no_error(
    run_quality_fixture(fixture)
  )
})


test_that("Quality engine rejects invalid DM input", {

  fixture <- make_quality_fixture()

  fixture$dm <- "invalid"

  expect_error(
    run_quality_fixture(fixture)
  )
})


test_that("Quality engine rejects invalid AE input", {

  fixture <- make_quality_fixture()

  fixture$ae <- 123

  expect_error(
    run_quality_fixture(fixture)
  )
})


test_that("Quality engine rejects invalid VS input", {

  fixture <- make_quality_fixture()

  fixture$vs <- list("invalid")

  expect_error(
    run_quality_fixture(fixture)
  )
})


test_that("Quality engine rejects invalid LB input", {

  fixture <- make_quality_fixture()

  fixture$lb <- TRUE

  expect_error(
    run_quality_fixture(fixture)
  )
})


test_that("Quality engine rejects invalid strict arguments", {

  fixture <- make_quality_fixture()

  expect_error(
    run_quality_fixture(
      fixture,
      strict = "TRUE"
    )
  )

  expect_error(
    run_quality_fixture(
      fixture,
      strict = NA
    )
  )

  expect_error(
    run_quality_fixture(
      fixture,
      strict = c(TRUE, FALSE)
    )
  )
})


# ============================================================
# 4. Quality report structure
# ============================================================

test_that("Quality engine returns a non-empty data.frame", {

  fixture <- make_quality_fixture()

  report <- run_quality_fixture(fixture)

  expect_s3_class(report, "data.frame")

  expect_gt(nrow(report), 0L)
})


test_that("Quality report contains all required columns", {

  fixture <- make_quality_fixture()

  report <- run_quality_fixture(fixture)

  required_columns <- c(
    "rule_id",
    "domain",
    "category",
    "severity",
    "description",
    "records_evaluated",
    "records_affected",
    "affected_pct",
    "affected_rows",
    "status",
    "details"
  )

  expect_true(
    all(required_columns %in% names(report))
  )
})


test_that("Quality rule identifiers are unique", {

  fixture <- make_quality_fixture()

  report <- run_quality_fixture(fixture)

  expect_false(
    anyDuplicated(report$rule_id) > 0L
  )

  expect_false(
    anyNA(report$rule_id)
  )

  expect_true(
    all(nzchar(report$rule_id))
  )
})


test_that("Quality report covers all supported domains", {

  fixture <- make_quality_fixture()

  report <- run_quality_fixture(fixture)

  expect_true(
    all(
      c("DM", "AE", "VS", "LB") %in%
        report$domain
    )
  )
})


test_that("Quality report uses supported rule statuses", {

  fixture <- make_quality_fixture()

  report <- run_quality_fixture(fixture)

  expect_true(
    all(
      report$status %in%
        c("PASS", "FAIL", "WARN", "SKIP")
    )
  )
})


test_that("Quality report contains valid record counts", {

  fixture <- make_quality_fixture()

  report <- run_quality_fixture(fixture)

  expect_true(
    is.numeric(report$records_evaluated)
  )

  expect_true(
    is.numeric(report$records_affected)
  )

  expect_true(
    all(report$records_evaluated >= 0)
  )

  expect_true(
    all(report$records_affected >= 0)
  )

  expect_true(
    all(
      report$records_affected <=
        report$records_evaluated
    )
  )
})


test_that("Quality percentages remain within valid bounds", {

  fixture <- make_quality_fixture()

  report <- run_quality_fixture(fixture)

  percentages <- report$affected_pct[
    !is.na(report$affected_pct)
  ]

  expect_true(
    all(percentages >= 0)
  )

  expect_true(
    all(percentages <= 100)
  )
})


test_that("Passed rules contain no affected records", {

  fixture <- make_quality_fixture()

  report <- run_quality_fixture(fixture)

  passed <- report[
    report$status == "PASS",
    ,
    drop = FALSE
  ]

  expect_gt(nrow(passed), 0L)

  expect_true(
    all(passed$records_affected == 0)
  )
})


test_that("Clean clinical datasets contain no ERROR failures", {

  fixture <- make_quality_fixture()

  report <- run_quality_fixture(fixture)

  errors <- get_quality_errors(report)

  expect_equal(
    nrow(errors),
    0L
  )
})


# ============================================================
# 5. Data completeness
# ============================================================

test_that("Quality engine detects missing DM identifiers", {

  fixture <- make_quality_fixture()

  fixture$dm$USUBJID[1] <- NA_character_

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "DM")
  )

  expect_true(
    any(
      startsWith(report$rule_id, "DM_COMP_") &
        report$status %in% c("FAIL", "WARN")
    )
  )
})


test_that("Quality engine detects empty DM identifiers", {

  fixture <- make_quality_fixture()

  fixture$dm$SUBJID[1] <- ""

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "DM")
  )
})


test_that("Quality engine detects missing AE terms", {

  fixture <- make_quality_fixture()

  fixture$ae$AETERM[1] <- NA_character_

  report <- run_quality_fixture(fixture)

  expect_true(
    any(
      startsWith(report$rule_id, "AE_COMP_") &
        report$status %in% c("FAIL", "WARN")
    )
  )
})


test_that("Quality engine detects missing VS test codes", {

  fixture <- make_quality_fixture()

  fixture$vs$VSTESTCD[1] <- NA_character_

  report <- run_quality_fixture(fixture)

  expect_true(
    any(
      startsWith(report$rule_id, "VS_COMP_") &
        report$status %in% c("FAIL", "WARN")
    )
  )
})


test_that("Quality engine detects missing LB test codes", {

  fixture <- make_quality_fixture()

  fixture$lb$LBTESTCD[1] <- NA_character_

  report <- run_quality_fixture(fixture)

  expect_true(
    any(
      startsWith(report$rule_id, "LB_COMP_") &
        report$status %in% c("FAIL", "WARN")
    )
  )
})


# ============================================================
# 6. Primary key uniqueness
# ============================================================

test_that("Quality engine detects duplicate DM records", {

  fixture <- make_quality_fixture()

  fixture$dm <- rbind(
    fixture$dm,
    fixture$dm[1, , drop = FALSE]
  )

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "DM_UNIQ_001"
  )

  expect_equal(nrow(rule), 1L)

  expect_identical(rule$status, "FAIL")

  expect_gt(rule$records_affected, 0)
})


test_that("Quality engine detects duplicate AE primary keys", {

  fixture <- make_quality_fixture()

  fixture$ae <- rbind(
    fixture$ae,
    fixture$ae[1, , drop = FALSE]
  )

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "AE_UNIQ_001"
  )

  expect_equal(nrow(rule), 1L)

  expect_identical(rule$status, "FAIL")

  expect_gt(rule$records_affected, 0)
})


test_that("Quality engine detects duplicate VS primary keys", {

  fixture <- make_quality_fixture()

  fixture$vs <- rbind(
    fixture$vs,
    fixture$vs[1, , drop = FALSE]
  )

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "VS_UNIQ_001"
  )

  expect_equal(nrow(rule), 1L)

  expect_identical(rule$status, "FAIL")
})


test_that("Quality engine detects duplicate LB primary keys", {

  fixture <- make_quality_fixture()

  fixture$lb <- rbind(
    fixture$lb,
    fixture$lb[1, , drop = FALSE]
  )

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "LB_UNIQ_001"
  )

  expect_equal(nrow(rule), 1L)

  expect_identical(rule$status, "FAIL")
})


# ============================================================
# 7. Cross-domain referential integrity
# ============================================================

test_that("Quality engine detects orphan AE subjects", {

  fixture <- make_quality_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "AE_REF_001"
  )

  expect_equal(nrow(rule), 1L)

  expect_identical(rule$status, "FAIL")

  expect_gt(rule$records_affected, 0)
})


test_that("Quality engine detects orphan VS subjects", {

  fixture <- make_quality_fixture()

  fixture$vs$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "VS_REF_001"
  )

  expect_equal(nrow(rule), 1L)

  expect_identical(rule$status, "FAIL")
})


test_that("Quality engine detects orphan LB subjects", {

  fixture <- make_quality_fixture()

  fixture$lb$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "LB_REF_001"
  )

  expect_equal(nrow(rule), 1L)

  expect_identical(rule$status, "FAIL")
})


# ============================================================
# 8. Domain consistency
# ============================================================

test_that("Quality engine detects invalid DM domain values", {

  fixture <- make_quality_fixture()

  fixture$dm$DOMAIN[1] <- "XX"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "DM")
  )
})


test_that("Quality engine detects invalid AE domain values", {

  fixture <- make_quality_fixture()

  fixture$ae$DOMAIN[1] <- "DM"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "AE")
  )
})


test_that("Quality engine detects invalid VS domain values", {

  fixture <- make_quality_fixture()

  fixture$vs$DOMAIN[1] <- "LB"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "VS")
  )
})


test_that("Quality engine detects invalid LB domain values", {

  fixture <- make_quality_fixture()

  fixture$lb$DOMAIN[1] <- "AE"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "LB")
  )
})


# ============================================================
# 9. Demographic data validity
# ============================================================

test_that("Quality engine detects negative participant age", {

  fixture <- make_quality_fixture()

  fixture$dm$AGE[1] <- -5

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "DM")
  )
})


test_that("Quality engine detects unsupported sex values", {

  fixture <- make_quality_fixture()

  fixture$dm$SEX[1] <- "INVALID"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "DM")
  )
})


# ============================================================
# 10. Adverse event validity
# ============================================================

test_that("Quality engine detects invalid AE severity", {

  fixture <- make_quality_fixture()

  fixture$ae$AESEV[1] <- "INVALID"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "AE")
  )
})


test_that("Quality engine detects invalid seriousness flags", {

  fixture <- make_quality_fixture()

  fixture$ae$AESER[1] <- "INVALID"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "AE")
  )
})


test_that("Quality engine detects inconsistent AE dates", {

  fixture <- make_quality_fixture()

  fixture$ae$AESTDTC[1] <- "2026-01-10"

  fixture$ae$AEENDTC[1] <- "2026-01-02"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "AE")
  )
})


test_that("Quality engine detects invalid AE calendar dates", {

  fixture <- make_quality_fixture()

  fixture$ae$AESTDTC[1] <- "2026-02-30"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "AE")
  )
})


test_that("Quality engine detects incorrect AE study days", {

  fixture <- make_quality_fixture()

  fixture$ae$AESTDY[1] <- 999L

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "AE")
  )
})


# ============================================================
# 11. Vital signs quality and plausibility
# ============================================================

test_that("Quality engine detects implausible blood pressure", {

  fixture <- make_quality_fixture()

  index <- which(
    fixture$vs$VSTESTCD == "SYSBP"
  )[1]

  fixture$vs$VSSTRESN[index] <- 500

  fixture$vs$VSSTRESC[index] <- "500"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "VS")
  )
})


test_that("Quality engine detects implausible heart rate", {

  fixture <- make_quality_fixture()

  index <- which(
    fixture$vs$VSTESTCD == "HR"
  )[1]

  fixture$vs$VSSTRESN[index] <- 400

  fixture$vs$VSSTRESC[index] <- "400"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "VS")
  )
})


test_that("Quality engine detects implausible temperature", {

  fixture <- make_quality_fixture()

  index <- which(
    fixture$vs$VSTESTCD == "TEMP"
  )[1]

  fixture$vs$VSSTRESN[index] <- 60

  fixture$vs$VSSTRESC[index] <- "60"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "VS")
  )
})


test_that("Quality engine detects invalid VS dates", {

  fixture <- make_quality_fixture()

  fixture$vs$VSDTC[1] <- "INVALID-DATE"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "VS")
  )
})


test_that("Quality engine detects incorrect VS study days", {

  fixture <- make_quality_fixture()

  fixture$vs$VSSTDY[1] <- 999L

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "VS")
  )
})


# ============================================================
# 12. Laboratory data quality
# ============================================================

test_that("Quality engine detects inverted reference ranges", {

  fixture <- make_quality_fixture()

  fixture$lb$LBSTNRLO[1] <- 100

  fixture$lb$LBSTNRHI[1] <- 10

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "LB")
  )
})


test_that("Quality engine detects invalid normal-range flags", {

  fixture <- make_quality_fixture()

  fixture$lb$LBNRIND[1] <- "INVALID"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "LB")
  )
})


test_that("Quality engine detects inconsistent range indicators", {

  fixture <- make_quality_fixture()

  fixture$lb$LBSTRESN[1] <-
    fixture$lb$LBSTNRHI[1] + 10

  fixture$lb$LBSTRESC[1] <-
    as.character(fixture$lb$LBSTRESN[1])

  fixture$lb$LBNRIND[1] <- "NORMAL"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "LB")
  )
})


test_that("Quality engine detects invalid LB dates", {

  fixture <- make_quality_fixture()

  fixture$lb$LBDTC[1] <- "2026-02-30"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "LB")
  )
})


test_that("Quality engine detects incorrect LB study days", {

  fixture <- make_quality_fixture()

  fixture$lb$LBDY[1] <- 999L

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "LB")
  )
})


# ============================================================
# 13. Configurable plausibility thresholds
# ============================================================

test_that("Explicit default thresholds reproduce default results", {

  fixture <- make_quality_fixture()

  default_report <- run_quality_fixture(
    fixture
  )

  configured_report <- run_quality_fixture(
    fixture,
    plausibility_limits = quality_default_limits()
  )

  expect_identical(
    default_report,
    configured_report
  )
})


test_that("Custom plausibility limits affect quality results", {

  fixture <- make_quality_fixture()

  default_report <- run_quality_fixture(
    fixture
  )

  limits <- quality_default_limits()

  limits$SYSBP <- c(40, 100)

  configured_report <- run_quality_fixture(
    fixture,
    plausibility_limits = limits
  )

  default_issues <- get_quality_issues(
    default_report
  )

  configured_issues <- get_quality_issues(
    configured_report
  )

  expect_gt(
    sum(
      configured_issues$records_affected[
        configured_issues$domain == "VS"
      ]
    ),
    sum(
      default_issues$records_affected[
        default_issues$domain == "VS"
      ]
    )
  )
})


test_that("Quality engine rejects invalid threshold structures", {

  fixture <- make_quality_fixture()

  expect_error(
    run_quality_fixture(
      fixture,
      plausibility_limits = "invalid"
    )
  )
})


test_that("Quality engine rejects inverted plausibility limits", {

  fixture <- make_quality_fixture()

  limits <- quality_default_limits()

  limits$SYSBP <- c(300, 40)

  expect_error(
    run_quality_fixture(
      fixture,
      plausibility_limits = limits
    )
  )
})


# ============================================================
# 14. Strict execution mode
# ============================================================

test_that("Strict mode accepts datasets without critical errors", {

  fixture <- make_quality_fixture()

  expect_no_error(
    run_quality_fixture(
      fixture,
      strict = TRUE
    )
  )
})


test_that("Non-strict mode returns reports containing failures", {

  fixture <- make_quality_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(
    fixture,
    strict = FALSE
  )

  expect_s3_class(
    report,
    "data.frame"
  )

  expect_gt(
    nrow(get_quality_errors(report)),
    0L
  )
})


test_that("Strict mode rejects critical quality failures", {

  fixture <- make_quality_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  expect_error(
    run_quality_fixture(
      fixture,
      strict = TRUE
    ),
    "Clinical data quality assessment failed"
  )
})


test_that("Strict mode does not modify clean quality reports", {

  fixture <- make_quality_fixture()

  non_strict_report <- run_quality_fixture(
    fixture,
    strict = FALSE
  )

  strict_report <- run_quality_fixture(
    fixture,
    strict = TRUE
  )

  expect_identical(
    non_strict_report,
    strict_report
  )
})


# ============================================================
# 15. Multiple simultaneous quality issues
# ============================================================

test_that("Quality engine detects issues across multiple domains", {

  fixture <- make_quality_fixture()

  fixture$dm$AGE[1] <- -10

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  fixture$vs$VSSTRESN[1] <- 999

  fixture$lb$LBSTNRLO[1] <- 1000

  fixture$lb$LBSTNRHI[1] <- 1

  report <- run_quality_fixture(
    fixture,
    strict = FALSE
  )

  issues <- get_quality_issues(report)

  expect_true(
    all(
      c("DM", "AE", "VS", "LB") %in%
        issues$domain
    )
  )
})


test_that("Quality engine preserves unrelated passing rules", {

  fixture <- make_quality_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  expect_true(
    any(report$status == "FAIL")
  )

  expect_true(
    any(report$status == "PASS")
  )
})


# ============================================================
# 16. Quality metrics and traceability
# ============================================================

test_that("Quality report quantifies affected records", {

  fixture <- make_quality_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "AE_REF_001"
  )

  expect_equal(
    rule$records_evaluated,
    nrow(fixture$ae)
  )

  expect_equal(
    rule$records_affected,
    1
  )

  expect_equal(
    rule$affected_pct,
    100 / nrow(fixture$ae)
  )
})


test_that("Quality failures provide record-level traceability", {

  fixture <- make_quality_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "AE_REF_001"
  )

  expect_equal(nrow(rule), 1L)

  expect_false(
    anyNA(rule$affected_rows)
  )

  expect_true(
    all(nzchar(as.character(rule$affected_rows)))
  )
})


# ============================================================
# 17. Deterministic execution
# ============================================================

test_that("Quality engine produces deterministic reports", {

  fixture <- make_quality_fixture()

  first_report <- run_quality_fixture(
    fixture
  )

  second_report <- run_quality_fixture(
    fixture
  )

  expect_identical(
    first_report,
    second_report
  )
})


test_that("Quality failure reports are deterministic", {

  fixture <- make_quality_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  first_report <- run_quality_fixture(
    fixture
  )

  second_report <- run_quality_fixture(
    fixture
  )

  expect_identical(
    first_report,
    second_report
  )
})


# ============================================================
# 18. Source data immutability
# ============================================================

test_that("Quality engine does not modify valid clinical data", {

  fixture <- make_quality_fixture()

  original <- unserialize(
    serialize(fixture, NULL)
  )

  run_quality_fixture(fixture)

  expect_identical(
    fixture,
    original
  )
})


test_that("Quality engine does not modify invalid clinical data", {

  fixture <- make_quality_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  original <- unserialize(
    serialize(fixture, NULL)
  )

  run_quality_fixture(
    fixture,
    strict = FALSE
  )

  expect_identical(
    fixture,
    original
  )
})


test_that("Strict quality failures preserve original data", {

  fixture <- make_quality_fixture()

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  original <- unserialize(
    serialize(fixture, NULL)
  )

  expect_error(
    run_quality_fixture(
      fixture,
      strict = TRUE
    )
  )

  expect_identical(
    fixture,
    original
  )
})


# ============================================================
# 19. Metadata-driven integration
# ============================================================

test_that("Quality engine supports metadata-driven datasets", {

  fixture <- make_quality_fixture()

  mapping_files <- c(
    dm = "dm_mapping.csv",
    ae = "ae_mapping.csv",
    vs = "vs_mapping.csv",
    lb = "lb_mapping.csv"
  )

  mapping_paths <- vapply(
    mapping_files,
    function(file) {

      system.file(
        "mappings",
        file,
        package = "sdtmgenerator",
        mustWork = TRUE
      )
    },
    FUN.VALUE = character(1)
  )

  dm_metadata <- generate_dm(
    raw_data = fixture$raw_dm,
    study_id = fixture$study_id,
    mapping_path = mapping_paths[["dm"]]
  )

  ae_metadata <- generate_ae(
    raw_data = fixture$raw_ae,
    dm = dm_metadata,
    mapping_path = mapping_paths[["ae"]]
  )

  vs_metadata <- generate_vs(
    raw_data = fixture$raw_vs,
    dm = dm_metadata,
    mapping_path = mapping_paths[["vs"]]
  )

  lb_metadata <- generate_lb(
    raw_data = fixture$raw_lb,
    dm = dm_metadata,
    mapping_path = mapping_paths[["lb"]]
  )

  metadata_report <- check_data_quality(
    dm = dm_metadata,
    ae = ae_metadata,
    vs = vs_metadata,
    lb = lb_metadata,
    strict = FALSE
  )

  legacy_report <- run_quality_fixture(
    fixture
  )

  expect_identical(
    fixture$dm,
    dm_metadata
  )

  expect_identical(
    fixture$ae,
    ae_metadata
  )

  expect_identical(
    fixture$vs,
    vs_metadata
  )

  expect_identical(
    fixture$lb,
    lb_metadata
  )

  expect_identical(
    legacy_report,
    metadata_report
  )

  expect_equal(
    nrow(get_quality_errors(metadata_report)),
    0L
  )
})



# ============================================================
# 20. Optional Domain Regression Tests
# ============================================================
#
# Purpose:
#   Prevent regressions in the clinical data quality engine
#   when optional SDTM-like domains are not supplied.
#
# DM is mandatory.
# AE, VS and LB are optional.
#
# Coverage:
#   - All supported domain combinations
#   - Explicit NULL handling
#   - Optional domain report behavior
#   - Strict and non-strict execution
#   - Report schema consistency
#   - Record-level quality assessment
#   - Cross-domain referential integrity
#   - Invalid optional domain inputs
#   - Deterministic execution
#   - Source data immutability
#
# All clinical records used in these tests are synthetic.
# ============================================================


# ------------------------------------------------------------
# 20.1 Optional domain test helpers
# ------------------------------------------------------------

# Return a fixture containing only the requested domains.
#
# Preserve the original fixture structure and represent
# unavailable optional domains explicitly as NULL.

make_optional_quality_fixture <- function(
    domains = character(0)
) {

  fixture <- make_quality_fixture()

  optional_domains <- c("AE", "VS", "LB")

  absent_domains <- setdiff(
    optional_domains,
    domains
  )

  for (domain in absent_domains) {

    fixture[tolower(domain)] <- list(NULL)
  }

  fixture
}


# Retrieve the quality rules associated with a domain.

get_optional_domain_rules <- function(
    report,
    domain
) {

  report[
    report$domain == domain,
    ,
    drop = FALSE
  ]
}


# ------------------------------------------------------------
# 20.2 DM-only execution
# ------------------------------------------------------------

test_that("Quality engine supports DM-only execution", {

  fixture <- make_optional_quality_fixture()

  report <- run_quality_fixture(fixture)

  expect_s3_class(
    report,
    "data.frame"
  )

  expect_gt(
    nrow(report),
    0L
  )

  expect_true(
    any(report$domain == "DM")
  )

  expect_equal(
    nrow(get_quality_errors(report)),
    0L
  )
})


test_that("Quality engine accepts explicit NULL optional domains", {

  fixture <- make_quality_fixture()

  expect_no_error(

    check_data_quality(
      dm = fixture$dm,
      ae = NULL,
      vs = NULL,
      lb = NULL,
      strict = FALSE
    )
  )
})


test_that("DM-only execution evaluates demographic rules", {

  fixture <- make_optional_quality_fixture()

  report <- run_quality_fixture(fixture)

  dm_rules <- get_optional_domain_rules(
    report,
    "DM"
  )

  expect_gt(
    nrow(dm_rules),
    0L
  )

  expect_true(
    any(dm_rules$status == "PASS")
  )

  expect_true(
    any(dm_rules$records_evaluated > 0)
  )
})


# ------------------------------------------------------------
# 20.3 Single optional domain execution
# ------------------------------------------------------------

test_that("Quality engine supports DM and AE execution", {

  fixture <- make_optional_quality_fixture(
    domains = "AE"
  )

  report <- run_quality_fixture(fixture)

  expect_s3_class(
    report,
    "data.frame"
  )

  expect_true(
    all(c("DM", "AE") %in% report$domain)
  )

  expect_equal(
    nrow(get_quality_errors(report)),
    0L
  )

  rule <- get_quality_rule(
    report,
    "AE_REF_001"
  )

  expect_equal(
    nrow(rule),
    1L
  )

  expect_identical(
    rule$status,
    "PASS"
  )
})


test_that("Quality engine supports DM and VS execution", {

  fixture <- make_optional_quality_fixture(
    domains = "VS"
  )

  report <- run_quality_fixture(fixture)

  expect_s3_class(
    report,
    "data.frame"
  )

  expect_true(
    all(c("DM", "VS") %in% report$domain)
  )

  expect_equal(
    nrow(get_quality_errors(report)),
    0L
  )

  rule <- get_quality_rule(
    report,
    "VS_REF_001"
  )

  expect_equal(
    nrow(rule),
    1L
  )

  expect_identical(
    rule$status,
    "PASS"
  )
})


test_that("Quality engine supports DM and LB execution", {

  fixture <- make_optional_quality_fixture(
    domains = "LB"
  )

  report <- run_quality_fixture(fixture)

  expect_s3_class(
    report,
    "data.frame"
  )

  expect_true(
    all(c("DM", "LB") %in% report$domain)
  )

  expect_equal(
    nrow(get_quality_errors(report)),
    0L
  )

  rule <- get_quality_rule(
    report,
    "LB_REF_001"
  )

  expect_equal(
    nrow(rule),
    1L
  )

  expect_identical(
    rule$status,
    "PASS"
  )
})


# ------------------------------------------------------------
# 20.4 Multiple optional domain execution
# ------------------------------------------------------------

test_that("Quality engine supports DM, AE and VS execution", {

  fixture <- make_optional_quality_fixture(
    domains = c("AE", "VS")
  )

  report <- run_quality_fixture(fixture)

  expect_true(
    all(
      c("DM", "AE", "VS") %in%
        report$domain
    )
  )

  expect_equal(
    nrow(get_quality_errors(report)),
    0L
  )
})


test_that("Quality engine supports DM, AE and LB execution", {

  fixture <- make_optional_quality_fixture(
    domains = c("AE", "LB")
  )

  report <- run_quality_fixture(fixture)

  expect_true(
    all(
      c("DM", "AE", "LB") %in%
        report$domain
    )
  )

  expect_equal(
    nrow(get_quality_errors(report)),
    0L
  )
})


test_that("Quality engine supports DM, VS and LB execution", {

  fixture <- make_optional_quality_fixture(
    domains = c("VS", "LB")
  )

  report <- run_quality_fixture(fixture)

  expect_true(
    all(
      c("DM", "VS", "LB") %in%
        report$domain
    )
  )

  expect_equal(
    nrow(get_quality_errors(report)),
    0L
  )
})


test_that("Optional domain helper preserves full-domain execution", {

  reference_fixture <- make_quality_fixture()

  optional_fixture <- make_optional_quality_fixture(
    domains = c("AE", "VS", "LB")
  )

  reference_report <- run_quality_fixture(
    reference_fixture
  )

  optional_report <- run_quality_fixture(
    optional_fixture
  )

  expect_identical(
    reference_report,
    optional_report
  )
})


# ------------------------------------------------------------
# 20.5 Missing domain report behavior
# ------------------------------------------------------------

test_that("Absent optional domains do not produce quality failures", {

  fixture <- make_optional_quality_fixture()

  report <- run_quality_fixture(fixture)

  absent_rules <- report[
    report$domain %in% c("AE", "VS", "LB"),
    ,
    drop = FALSE
  ]

  expect_false(
    any(
      absent_rules$status %in%
        c("FAIL", "WARN")
    )
  )
})


test_that("Reported rules for absent domains are skipped", {

  fixture <- make_optional_quality_fixture()

  report <- run_quality_fixture(fixture)

  absent_rules <- report[
    report$domain %in% c("AE", "VS", "LB"),
    ,
    drop = FALSE
  ]

  # An absent domain may be omitted from the report.
  # If its rules are retained, they must be marked SKIP.

  if (nrow(absent_rules) > 0L) {

    expect_true(
      all(absent_rules$status == "SKIP")
    )

    expect_true(
      all(absent_rules$records_evaluated == 0)
    )

    expect_true(
      all(absent_rules$records_affected == 0)
    )

  } else {

    expect_false(
      any(
        report$domain %in% c("AE", "VS", "LB")
      )
    )
  }
})


test_that("Absent domains do not contribute affected records", {

  fixture <- make_optional_quality_fixture(
    domains = "AE"
  )

  report <- run_quality_fixture(fixture)

  absent_rules <- report[
    report$domain %in% c("VS", "LB"),
    ,
    drop = FALSE
  ]

  expect_equal(
    sum(absent_rules$records_affected),
    0
  )
})


# ------------------------------------------------------------
# 20.6 Strict execution with optional domains
# ------------------------------------------------------------

test_that("Strict mode accepts valid DM-only execution", {

  fixture <- make_optional_quality_fixture()

  expect_no_error(
    run_quality_fixture(
      fixture,
      strict = TRUE
    )
  )
})


test_that("Strict mode accepts all valid domain combinations", {

  combinations <- list(
    character(0),
    "AE",
    "VS",
    "LB",
    c("AE", "VS"),
    c("AE", "LB"),
    c("VS", "LB"),
    c("AE", "VS", "LB")
  )

  for (domains in combinations) {

    fixture <- make_optional_quality_fixture(
      domains = domains
    )

    report <- run_quality_fixture(
      fixture,
      strict = TRUE
    )

    expect_s3_class(
      report,
      "data.frame"
    )

    expect_equal(
      nrow(get_quality_errors(report)),
      0L
    )
  }
})


test_that("Strict mode rejects critical DM-only quality failures", {

  fixture <- make_optional_quality_fixture()

  fixture$dm <- rbind(
    fixture$dm,
    fixture$dm[1, , drop = FALSE]
  )

  expect_error(
    run_quality_fixture(
      fixture,
      strict = TRUE
    ),
    "Clinical data quality assessment failed"
  )
})


test_that("Strict mode rejects orphan AE subjects in partial execution", {

  fixture <- make_optional_quality_fixture(
    domains = "AE"
  )

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  expect_error(
    run_quality_fixture(
      fixture,
      strict = TRUE
    ),
    "Clinical data quality assessment failed"
  )
})


test_that("Strict mode rejects orphan VS subjects in partial execution", {

  fixture <- make_optional_quality_fixture(
    domains = "VS"
  )

  fixture$vs$USUBJID[1] <- "UNKNOWN-SUBJECT"

  expect_error(
    run_quality_fixture(
      fixture,
      strict = TRUE
    ),
    "Clinical data quality assessment failed"
  )
})


test_that("Strict mode rejects orphan LB subjects in partial execution", {

  fixture <- make_optional_quality_fixture(
    domains = "LB"
  )

  fixture$lb$USUBJID[1] <- "UNKNOWN-SUBJECT"

  expect_error(
    run_quality_fixture(
      fixture,
      strict = TRUE
    ),
    "Clinical data quality assessment failed"
  )
})


# ------------------------------------------------------------
# 20.7 Quality detection in partial-domain execution
# ------------------------------------------------------------

test_that("DM-only execution detects duplicate demographic records", {

  fixture <- make_optional_quality_fixture()

  fixture$dm <- rbind(
    fixture$dm,
    fixture$dm[1, , drop = FALSE]
  )

  report <- run_quality_fixture(
    fixture,
    strict = FALSE
  )

  rule <- get_quality_rule(
    report,
    "DM_UNIQ_001"
  )

  expect_equal(
    nrow(rule),
    1L
  )

  expect_identical(
    rule$status,
    "FAIL"
  )

  expect_gt(
    rule$records_affected,
    0
  )
})


test_that("Partial execution detects orphan AE subjects", {

  fixture <- make_optional_quality_fixture(
    domains = "AE"
  )

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "AE_REF_001"
  )

  expect_equal(
    nrow(rule),
    1L
  )

  expect_identical(
    rule$status,
    "FAIL"
  )

  expect_equal(
    rule$records_affected,
    1
  )
})


test_that("Partial execution detects orphan VS subjects", {

  fixture <- make_optional_quality_fixture(
    domains = "VS"
  )

  fixture$vs$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "VS_REF_001"
  )

  expect_equal(
    nrow(rule),
    1L
  )

  expect_identical(
    rule$status,
    "FAIL"
  )

  expect_equal(
    rule$records_affected,
    1
  )
})


test_that("Partial execution detects orphan LB subjects", {

  fixture <- make_optional_quality_fixture(
    domains = "LB"
  )

  fixture$lb$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "LB_REF_001"
  )

  expect_equal(
    nrow(rule),
    1L
  )

  expect_identical(
    rule$status,
    "FAIL"
  )

  expect_equal(
    rule$records_affected,
    1
  )
})


test_that("Partial VS execution preserves clinical plausibility checks", {

  fixture <- make_optional_quality_fixture(
    domains = "VS"
  )

  index <- which(
    fixture$vs$VSTESTCD == "SYSBP"
  )[1]

  fixture$vs$VSSTRESN[index] <- 500

  fixture$vs$VSSTRESC[index] <- "500"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "VS")
  )
})


test_that("Partial LB execution preserves reference range checks", {

  fixture <- make_optional_quality_fixture(
    domains = "LB"
  )

  fixture$lb$LBSTNRLO[1] <- 100

  fixture$lb$LBSTNRHI[1] <- 10

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "LB")
  )
})


test_that("Partial AE execution preserves temporal integrity checks", {

  fixture <- make_optional_quality_fixture(
    domains = "AE"
  )

  fixture$ae$AESTDTC[1] <- "2026-01-10"

  fixture$ae$AEENDTC[1] <- "2026-01-02"

  report <- run_quality_fixture(fixture)

  expect_true(
    has_domain_issue(report, "AE")
  )
})


# ------------------------------------------------------------
# 20.8 Invalid optional domain inputs
# ------------------------------------------------------------

test_that("Optional AE accepts NULL but rejects invalid objects", {

  fixture <- make_optional_quality_fixture()

  expect_no_error(
    run_quality_fixture(fixture)
  )

  fixture$ae <- "invalid"

  expect_error(
    run_quality_fixture(fixture)
  )
})


test_that("Optional VS accepts NULL but rejects invalid objects", {

  fixture <- make_optional_quality_fixture()

  expect_no_error(
    run_quality_fixture(fixture)
  )

  fixture$vs <- 123

  expect_error(
    run_quality_fixture(fixture)
  )
})


test_that("Optional LB accepts NULL but rejects invalid objects", {

  fixture <- make_optional_quality_fixture()

  expect_no_error(
    run_quality_fixture(fixture)
  )

  fixture$lb <- TRUE

  expect_error(
    run_quality_fixture(fixture)
  )
})


test_that("DM remains mandatory when all optional domains are absent", {

  fixture <- make_optional_quality_fixture()

  fixture["dm"] <- list(NULL)

  expect_error(
    run_quality_fixture(fixture)
  )
})


# ------------------------------------------------------------
# 20.9 Quality report schema consistency
# ------------------------------------------------------------

test_that("Partial execution preserves quality report columns", {

  full_fixture <- make_quality_fixture()

  partial_fixture <- make_optional_quality_fixture()

  full_report <- run_quality_fixture(
    full_fixture
  )

  partial_report <- run_quality_fixture(
    partial_fixture
  )

  expect_identical(
    names(full_report),
    names(partial_report)
  )
})


test_that("Partial execution preserves quality report column types", {

  full_fixture <- make_quality_fixture()

  partial_fixture <- make_optional_quality_fixture(
    domains = "AE"
  )

  full_report <- run_quality_fixture(
    full_fixture
  )

  partial_report <- run_quality_fixture(
    partial_fixture
  )

  expect_identical(
    vapply(full_report, typeof, character(1)),
    vapply(partial_report, typeof, character(1))
  )
})


test_that("Partial execution preserves unique quality rule identifiers", {

  fixture <- make_optional_quality_fixture(
    domains = c("AE", "LB")
  )

  report <- run_quality_fixture(fixture)

  expect_false(
    anyDuplicated(report$rule_id) > 0L
  )

  expect_false(
    anyNA(report$rule_id)
  )

  expect_true(
    all(nzchar(report$rule_id))
  )
})


test_that("Partial execution preserves supported quality statuses", {

  fixture <- make_optional_quality_fixture(
    domains = "VS"
  )

  report <- run_quality_fixture(fixture)

  expect_true(
    all(
      report$status %in%
        c("PASS", "FAIL", "WARN", "SKIP")
    )
  )
})


test_that("Partial execution preserves valid quality metrics", {

  fixture <- make_optional_quality_fixture(
    domains = "LB"
  )

  report <- run_quality_fixture(fixture)

  expect_true(
    all(report$records_evaluated >= 0)
  )

  expect_true(
    all(report$records_affected >= 0)
  )

  expect_true(
    all(
      report$records_affected <=
        report$records_evaluated
    )
  )

  percentages <- report$affected_pct[
    !is.na(report$affected_pct)
  ]

  expect_true(
    all(percentages >= 0)
  )

  expect_true(
    all(percentages <= 100)
  )
})


# ------------------------------------------------------------
# 20.10 Record-level traceability
# ------------------------------------------------------------

test_that("Partial execution preserves affected record traceability", {

  fixture <- make_optional_quality_fixture(
    domains = "AE"
  )

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  report <- run_quality_fixture(fixture)

  rule <- get_quality_rule(
    report,
    "AE_REF_001"
  )

  expect_equal(
    nrow(rule),
    1L
  )

  expect_equal(
    rule$records_evaluated,
    nrow(fixture$ae)
  )

  expect_equal(
    rule$records_affected,
    1
  )

  expect_equal(
    rule$affected_pct,
    100 / nrow(fixture$ae)
  )

  expect_false(
    anyNA(rule$affected_rows)
  )

  expect_true(
    all(
      nzchar(
        as.character(rule$affected_rows)
      )
    )
  )
})


# ------------------------------------------------------------
# 20.11 Deterministic partial execution
# ------------------------------------------------------------

test_that("DM-only quality reports are deterministic", {

  fixture <- make_optional_quality_fixture()

  first_report <- run_quality_fixture(
    fixture
  )

  second_report <- run_quality_fixture(
    fixture
  )

  expect_identical(
    first_report,
    second_report
  )
})


test_that("Partial-domain quality reports are deterministic", {

  fixture <- make_optional_quality_fixture(
    domains = c("AE", "LB")
  )

  first_report <- run_quality_fixture(
    fixture
  )

  second_report <- run_quality_fixture(
    fixture
  )

  expect_identical(
    first_report,
    second_report
  )
})


test_that("Strict and non-strict partial reports are equivalent", {

  fixture <- make_optional_quality_fixture(
    domains = "VS"
  )

  non_strict_report <- run_quality_fixture(
    fixture,
    strict = FALSE
  )

  strict_report <- run_quality_fixture(
    fixture,
    strict = TRUE
  )

  expect_identical(
    non_strict_report,
    strict_report
  )
})


# ------------------------------------------------------------
# 20.12 Source data immutability
# ------------------------------------------------------------

test_that("DM-only quality execution preserves source data", {

  fixture <- make_optional_quality_fixture()

  original <- unserialize(
    serialize(fixture, NULL)
  )

  run_quality_fixture(fixture)

  expect_identical(
    fixture,
    original
  )
})


test_that("Partial-domain execution preserves source data", {

  fixture <- make_optional_quality_fixture(
    domains = c("AE", "VS")
  )

  original <- unserialize(
    serialize(fixture, NULL)
  )

  run_quality_fixture(fixture)

  expect_identical(
    fixture,
    original
  )
})


test_that("Partial-domain quality failures preserve source data", {

  fixture <- make_optional_quality_fixture(
    domains = "LB"
  )

  fixture$lb$USUBJID[1] <- "UNKNOWN-SUBJECT"

  original <- unserialize(
    serialize(fixture, NULL)
  )

  run_quality_fixture(
    fixture,
    strict = FALSE
  )

  expect_identical(
    fixture,
    original
  )
})


test_that("Strict partial-domain failures preserve source data", {

  fixture <- make_optional_quality_fixture(
    domains = "AE"
  )

  fixture$ae$USUBJID[1] <- "UNKNOWN-SUBJECT"

  original <- unserialize(
    serialize(fixture, NULL)
  )

  expect_error(
    run_quality_fixture(
      fixture,
      strict = TRUE
    ),
    "Clinical data quality assessment failed"
  )

  expect_identical(
    fixture,
    original
  )
})


# ------------------------------------------------------------
# 20.13 Metadata-driven partial-domain integration
# ------------------------------------------------------------

test_that("Quality engine supports metadata-driven DM-only datasets", {

  fixture <- make_optional_quality_fixture()

  mapping_path <- system.file(
    "mappings",
    "dm_mapping.csv",
    package = "sdtmgenerator",
    mustWork = TRUE
  )

  dm_metadata <- generate_dm(
    raw_data = fixture$raw_dm,
    study_id = fixture$study_id,
    mapping_path = mapping_path
  )

  metadata_report <- check_data_quality(
    dm = dm_metadata,
    ae = NULL,
    vs = NULL,
    lb = NULL,
    strict = TRUE
  )

  legacy_report <- run_quality_fixture(
    fixture,
    strict = TRUE
  )

  expect_identical(
    fixture$dm,
    dm_metadata
  )

  expect_identical(
    legacy_report,
    metadata_report
  )
})


test_that("Quality engine supports metadata-driven partial AE datasets", {

  fixture <- make_optional_quality_fixture(
    domains = "AE"
  )

  dm_mapping <- system.file(
    "mappings",
    "dm_mapping.csv",
    package = "sdtmgenerator",
    mustWork = TRUE
  )

  ae_mapping <- system.file(
    "mappings",
    "ae_mapping.csv",
    package = "sdtmgenerator",
    mustWork = TRUE
  )

  dm_metadata <- generate_dm(
    raw_data = fixture$raw_dm,
    study_id = fixture$study_id,
    mapping_path = dm_mapping
  )

  ae_metadata <- generate_ae(
    raw_data = fixture$raw_ae,
    dm = dm_metadata,
    mapping_path = ae_mapping
  )

  metadata_report <- check_data_quality(
    dm = dm_metadata,
    ae = ae_metadata,
    vs = NULL,
    lb = NULL,
    strict = TRUE
  )

  legacy_report <- run_quality_fixture(
    fixture,
    strict = TRUE
  )

  expect_identical(
    fixture$dm,
    dm_metadata
  )

  expect_identical(
    fixture$ae,
    ae_metadata
  )

  expect_identical(
    legacy_report,
    metadata_report
  )
})


# ============================================================
# End of Clinical Data Quality Engine Tests
# ============================================================