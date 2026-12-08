#' Assess Clinical Data Quality Across SDTM-like Domains
#'
#' Performs rule-based clinical data quality assessments
#' across Demographics (DM), Adverse Events (AE),
#' Vital Signs (VS), and Laboratory Test Results (LB).
#'
#' The engine complements structural dataset validation
#' by producing a standardized, rule-level quality report.
#'
#' @param dm A data.frame containing DM records.
#' @param ae A data.frame containing AE records, or NULL if absent.
#' @param vs A data.frame containing VS records, or NULL if absent.
#' @param lb A data.frame containing LB records, or NULL if absent.
#' @param strict Logical. If TRUE, stop when an ERROR-level
#'   quality rule fails. Defaults to FALSE.
#' @param plausibility_limits A named list of numeric
#'   vectors containing lower and upper demonstration
#'   limits for standardized vital signs measurements.
#'
#' @return A data.frame containing rule identifiers,
#'   domains, categories, severity levels, descriptions,
#'   evaluated record counts, affected record counts,
#'   affected record indices, and rule execution statuses.
#'
#' @details
#' Quality dimensions include completeness, uniqueness,
#' referential integrity, consistency, validity,
#' temporal integrity, and clinical plausibility.
#'
#' DM is required. AE, VS, and LB are optional. Rules for
#' absent domains are retained in the report with SKIP status.
#'
#' Status values:
#' \itemize{
#'   \item PASS: All evaluated records satisfy the rule.
#'   \item FAIL: An ERROR-level rule detected a violation.
#'   \item WARN: A WARNING-level rule detected a violation.
#'   \item SKIP: Required data are unavailable or no
#'     eligible records exist for the rule.
#' }
#'
#' Clinical plausibility limits are illustrative and
#' configurable. They are not diagnostic reference ranges
#' or official CDISC validation criteria.
#'
#' The function does not modify source datasets and does
#' not establish full CDISC SDTM compliance.
#'
#' @export
check_data_quality <- function(
    dm,
    ae = NULL,
    vs = NULL,
    lb = NULL,
    strict = FALSE,
    plausibility_limits = list(
      SYSBP = c(40, 300),
      DIABP = c(20, 200),
      HR = c(20, 250),
      TEMP = c(25, 45),
      WEIGHT = c(1, 500),
      HEIGHT = c(30, 250)
    )
) {

  # =====================================================
  # 1. Validate engine inputs
  # =====================================================

  datasets <- list(
    DM = dm,
    AE = ae,
    VS = vs,
    LB = lb
  )

  for (domain in names(datasets)) {

    if (domain != "DM" && is.null(datasets[[domain]])) {
      next
    }

    if (!is.data.frame(datasets[[domain]])) {
      stop(
        paste(domain, "must be a data.frame."),
        call. = FALSE
      )
    }
  }

  if (
    !is.logical(strict) ||
    length(strict) != 1L ||
    is.na(strict)
  ) {
    stop(
      "strict must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  if (
    !is.list(plausibility_limits) ||
    length(plausibility_limits) == 0L ||
    is.null(names(plausibility_limits)) ||
    anyNA(names(plausibility_limits)) ||
    any(!nzchar(names(plausibility_limits))) ||
    anyDuplicated(names(plausibility_limits))
  ) {
    stop(
      "plausibility_limits must be a uniquely named list.",
      call. = FALSE
    )
  }

  for (limits in plausibility_limits) {

    if (
      !is.numeric(limits) ||
      length(limits) != 2L ||
      anyNA(limits) ||
      any(!is.finite(limits)) ||
      limits[1] > limits[2]
    ) {
      stop(
        paste(
          "Each plausibility limit must contain",
          "a valid numeric lower and upper bound."
        ),
        call. = FALSE
      )
    }
  }

  # =====================================================
  # 2. Initialize the quality report
  # =====================================================

  results <- list()

  add_result <- function(
      rule_id,
      domain,
      category,
      severity,
      description,
      affected = logical(0),
      eligible = rep(TRUE, length(affected)),
      skipped = FALSE,
      reason = ""
  ) {

    if (length(affected) != length(eligible)) {
      stop(
        "Internal quality rule length mismatch.",
        call. = FALSE
      )
    }

    eligible[is.na(eligible)] <- FALSE
    affected[is.na(affected)] <- FALSE

    evaluated_count <- sum(eligible)

    affected_indices <- which(
      affected & eligible
    )

    affected_count <- length(affected_indices)

    status <- if (skipped || evaluated_count == 0L) {

      "SKIP"

    } else if (affected_count == 0L) {

      "PASS"

    } else if (severity == "ERROR") {

      "FAIL"

    } else {

      "WARN"
    }

    affected_pct <- if (evaluated_count > 0L) {

      round(
        100 * affected_count / evaluated_count,
        digits = 2L
      )

    } else {

      NA_real_
    }

    results[[length(results) + 1L]] <<- data.frame(
      rule_id = rule_id,
      domain = domain,
      category = category,
      severity = severity,
      description = description,
      records_evaluated = as.integer(evaluated_count),
      records_affected = as.integer(affected_count),
      affected_pct = affected_pct,
      affected_rows = paste(
        affected_indices,
        collapse = ","
      ),
      status = status,
      details = reason,
      stringsAsFactors = FALSE
    )

    invisible(NULL)
  }

  # =====================================================
  # 3. Internal utility functions
  # =====================================================

  is_missing <- function(x) {

    missing <- is.na(x)

    if (is.character(x) || is.factor(x)) {

      missing <- missing |
        !nzchar(trimws(as.character(x)))
    }

    missing
  }

  parse_number <- function(x) {

    suppressWarnings(
      as.numeric(as.character(x))
    )
  }

  parse_date <- function(x) {

    x <- as.character(x)

    parsed <- suppressWarnings(
      as.Date(x, format = "%Y-%m-%d")
    )

    valid <- !is.na(x) &
      grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x) &
      !is.na(parsed) &
      format(parsed, "%Y-%m-%d") == x

    valid[is.na(valid)] <- FALSE

    parsed[!valid] <- as.Date(NA)

    parsed
  }

  # Execute a rule only when its required columns exist.
  run_rule <- function(
      rule_id,
      domain,
      category,
      severity,
      description,
      columns,
      evaluator
  ) {

    data <- datasets[[domain]]

    if (is.null(data)) {
      add_result(
        rule_id = rule_id,
        domain = domain,
        category = category,
        severity = severity,
        description = description,
        skipped = TRUE,
        reason = "Optional domain not supplied."
      )
      return(invisible(NULL))
    }

    missing_columns <- setdiff(
      columns,
      names(data)
    )

    if (length(missing_columns) > 0L) {

      add_result(
        rule_id = rule_id,
        domain = domain,
        category = category,
        severity = severity,
        description = description,
        skipped = TRUE,
        reason = paste(
          "Missing columns:",
          paste(missing_columns, collapse = ", ")
        )
      )

      return(invisible(NULL))
    }

    evaluation <- evaluator(data)

    if (is.logical(evaluation)) {

      evaluation <- list(
        affected = evaluation,
        eligible = rep(TRUE, nrow(data))
      )
    }

    if (
      length(evaluation$affected) != nrow(data) ||
      length(evaluation$eligible) != nrow(data)
    ) {
      stop(
        paste("Invalid rule output:", rule_id),
        call. = FALSE
      )
    }

    add_result(
      rule_id = rule_id,
      domain = domain,
      category = category,
      severity = severity,
      description = description,
      affected = evaluation$affected,
      eligible = evaluation$eligible
    )

    invisible(NULL)
  }

  # =====================================================
  # 4. Required-variable completeness
  # =====================================================

  required_variables <- list(

    DM = c(
      "STUDYID", "DOMAIN", "USUBJID",
      "SUBJID", "SITEID", "SEX", "ARMCD", "ARM"
    ),

    AE = c(
      "STUDYID", "DOMAIN", "USUBJID",
      "AESEQ", "AETERM", "AEDECOD",
      "AESEV", "AESER", "AEREL",
      "AEOUT", "AESTDTC"
    ),

    VS = c(
      "STUDYID", "DOMAIN", "USUBJID",
      "VSSEQ", "VSTESTCD", "VSTEST",
      "VISIT", "VISITNUM", "VSORRES",
      "VSORRESU", "VSSTRESC", "VSSTRESN",
      "VSSTRESU", "VSDTC"
    ),

    LB = c(
      "STUDYID", "DOMAIN", "USUBJID",
      "LBSEQ", "LBTESTCD", "LBTEST",
      "LBCAT", "LBSPEC", "VISIT",
      "VISITNUM", "LBORRES", "LBORRESU",
      "LBSTRESC", "LBSTRESN", "LBSTRESU",
      "LBORNRLO", "LBORNRHI",
      "LBSTNRLO", "LBSTNRHI",
      "LBNRIND", "LBDTC"
    )
  )

  for (domain in names(required_variables)) {

    variables <- required_variables[[domain]]

    for (variable in variables) {

      rule_id <- paste0(
        domain, "_COMP_", variable
      )

      data <- datasets[[domain]]

      if (is.null(data)) {

        add_result(
          rule_id = rule_id,
          domain = domain,
          category = "Completeness",
          severity = "ERROR",
          description = paste("Missing values in", variable),
          skipped = TRUE,
          reason = "Optional domain not supplied."
        )

      } else if (!variable %in% names(data)) {

        add_result(
          rule_id = rule_id,
          domain = domain,
          category = "Completeness",
          severity = "ERROR",
          description = paste(
            "Required variable:", variable
          ),
          affected = rep(TRUE, nrow(data)),
          reason = "Required column is missing."
        )

      } else {

        run_rule(
          rule_id = rule_id,
          domain = domain,
          category = "Completeness",
          severity = "ERROR",
          description = paste(
            "Missing values in", variable
          ),
          columns = variable,
          evaluator = function(data) {
            is_missing(data[[variable]])
          }
        )
      }
    }
  }

  # =====================================================
  # 5. Primary-key uniqueness
  # =====================================================

  primary_keys <- list(

    DM = c("STUDYID", "USUBJID"),

    AE = c("STUDYID", "USUBJID", "AESEQ"),

    VS = c("STUDYID", "USUBJID", "VSSEQ"),

    LB = c("STUDYID", "USUBJID", "LBSEQ")
  )

  for (domain in names(primary_keys)) {

    key_columns <- primary_keys[[domain]]

    run_rule(
      rule_id = paste0(domain, "_UNIQ_001"),
      domain = domain,
      category = "Uniqueness",
      severity = "ERROR",
      description = "Duplicate primary keys",
      columns = key_columns,
      evaluator = function(data) {

        keys <- data[key_columns]

        duplicated(keys) |
          duplicated(keys, fromLast = TRUE)
      }
    )
  }

  # =====================================================
  # 6. Referential integrity with DM
  # =====================================================

  for (domain in c("AE", "VS", "LB")) {

    if (!is.null(datasets[[domain]]) &&
        !all(c("STUDYID", "USUBJID") %in% names(dm))) {

      add_result(
        rule_id = paste0(domain, "_REF_001"),
        domain = domain,
        category = "Referential Integrity",
        severity = "ERROR",
        description = "Subject reference to DM",
        skipped = TRUE,
        reason = "DM reference keys are unavailable."
      )

      next
    }

    run_rule(
      rule_id = paste0(domain, "_REF_001"),
      domain = domain,
      category = "Referential Integrity",
      severity = "ERROR",
      description = "Subject reference to DM",
      columns = c("STUDYID", "USUBJID"),
      evaluator = function(data) {

        valid_dm <- !is_missing(dm$STUDYID) &
          !is_missing(dm$USUBJID)

        dm_keys <- paste(
          dm$STUDYID[valid_dm],
          dm$USUBJID[valid_dm],
          sep = "\r"
        )

        source_keys <- paste(
          data$STUDYID,
          data$USUBJID,
          sep = "\r"
        )

        is_missing(data$STUDYID) |
          is_missing(data$USUBJID) |
          !source_keys %in% dm_keys
      }
    )
  }

  # =====================================================
  # 7. Domain identifier consistency
  # =====================================================

  for (domain in names(datasets)) {

    run_rule(
      rule_id = paste0(domain, "_CONS_001"),
      domain = domain,
      category = "Consistency",
      severity = "ERROR",
      description = "Incorrect DOMAIN identifier",
      columns = "DOMAIN",
      evaluator = function(data) {

        is_missing(data$DOMAIN) |
          as.character(data$DOMAIN) != domain
      }
    )
  }

  # =====================================================
  # 8. DM-specific quality rules
  # =====================================================

  run_rule(
    rule_id = "DM_VALID_001",
    domain = "DM",
    category = "Validity",
    severity = "ERROR",
    description = "Invalid demographic age",
    columns = "AGE",
    evaluator = function(data) {

      age <- parse_number(data$AGE)

      eligible <- !is_missing(data$AGE)

      list(
        affected = !is.finite(age) | age < 0,
        eligible = eligible
      )
    }
  )

  run_rule(
    rule_id = "DM_CLIN_001",
    domain = "DM",
    category = "Clinical Plausibility",
    severity = "WARNING",
    description = "Age exceeds demonstration limit",
    columns = "AGE",
    evaluator = function(data) {

      age <- parse_number(data$AGE)

      list(
        affected = age > 120,
        eligible = is.finite(age)
      )
    }
  )

  run_rule(
    rule_id = "DM_VALID_002",
    domain = "DM",
    category = "Validity",
    severity = "ERROR",
    description = "Unsupported SEX value",
    columns = "SEX",
    evaluator = function(data) {

      !as.character(data$SEX) %in% c(
        "M", "F", "U"
      )
    }
  )

  # =====================================================
  # 9. AE-specific quality rules
  # =====================================================

  run_rule(
    rule_id = "AE_VALID_001",
    domain = "AE",
    category = "Validity",
    severity = "ERROR",
    description = "Unsupported AE severity",
    columns = "AESEV",
    evaluator = function(data) {

      !as.character(data$AESEV) %in% c(
        "MILD", "MODERATE", "SEVERE"
      )
    }
  )

  run_rule(
    rule_id = "AE_VALID_002",
    domain = "AE",
    category = "Validity",
    severity = "ERROR",
    description = "Unsupported seriousness indicator",
    columns = "AESER",
    evaluator = function(data) {

      !as.character(data$AESER) %in% c(
        "Y", "N"
      )
    }
  )

  run_rule(
    rule_id = "AE_TEMP_001",
    domain = "AE",
    category = "Temporal Integrity",
    severity = "ERROR",
    description = "AE end date precedes start date",
    columns = c("AESTDTC", "AEENDTC"),
    evaluator = function(data) {

      start_date <- parse_date(data$AESTDTC)
      end_date <- parse_date(data$AEENDTC)

      list(
        affected = end_date < start_date,
        eligible = !is.na(start_date) &
          !is.na(end_date)
      )
    }
  )

  run_rule(
    rule_id = "AE_CONS_002",
    domain = "AE",
    category = "Consistency",
    severity = "WARNING",
    description = "Recovered event without an end date",
    columns = c("AEOUT", "AEENDTC"),
    evaluator = function(data) {

      recovered <- !is_missing(data$AEOUT) &
        data$AEOUT == "RECOVERED/RESOLVED"

      list(
        affected = is_missing(data$AEENDTC),
        eligible = recovered
      )
    }
  )

  # =====================================================
  # 10. VS-specific quality rules
  # =====================================================

  run_rule(
    rule_id = "VS_VALID_001",
    domain = "VS",
    category = "Validity",
    severity = "ERROR",
    description = "Invalid standardized numeric result",
    columns = "VSSTRESN",
    evaluator = function(data) {

      !is.finite(
        parse_number(data$VSSTRESN)
      )
    }
  )

  expected_vs_units <- c(
    SYSBP = "mmHg",
    DIABP = "mmHg",
    HR = "beats/min",
    TEMP = "C",
    WEIGHT = "kg",
    HEIGHT = "cm"
  )

  run_rule(
    rule_id = "VS_CONS_002",
    domain = "VS",
    category = "Consistency",
    severity = "ERROR",
    description = "Incorrect standardized VS unit",
    columns = c("VSTESTCD", "VSSTRESU"),
    evaluator = function(data) {

      expected <- unname(
        expected_vs_units[
          as.character(data$VSTESTCD)
        ]
      )

      list(
        affected = is_missing(data$VSSTRESU) |
          data$VSSTRESU != expected,
        eligible = !is.na(expected)
      )
    }
  )

  # Configurable clinical plausibility rules.
  for (test_code in names(plausibility_limits)) {

    limits <- plausibility_limits[[test_code]]

    run_rule(
      rule_id = paste0("VS_CLIN_", test_code),
      domain = "VS",
      category = "Clinical Plausibility",
      severity = "WARNING",
      description = paste(
        test_code,
        "outside demonstration plausibility limits",
        paste0("[", limits[1], ", ", limits[2], "]")
      ),
      columns = c(
        "VSTESTCD", "VSSTRESN", "VSSTRESU"
      ),
      evaluator = function(data) {

        values <- parse_number(data$VSSTRESN)

        expected_unit <- unname(
          expected_vs_units[test_code]
        )

        eligible <- data$VSTESTCD == test_code &
          is.finite(values) &
          !is.na(expected_unit) &
          data$VSSTRESU == expected_unit

        list(
          affected = values < limits[1] |
            values > limits[2],
          eligible = eligible
        )
      }
    )
  }

  # =====================================================
  # 11. LB-specific quality rules
  # =====================================================

  run_rule(
    rule_id = "LB_VALID_001",
    domain = "LB",
    category = "Validity",
    severity = "ERROR",
    description = "Invalid standardized laboratory result",
    columns = "LBSTRESN",
    evaluator = function(data) {

      !is.finite(
        parse_number(data$LBSTRESN)
      )
    }
  )

  run_rule(
    rule_id = "LB_VALID_002",
    domain = "LB",
    category = "Validity",
    severity = "ERROR",
    description = "Invalid original reference limits",
    columns = c("LBORNRLO", "LBORNRHI"),
    evaluator = function(data) {

      lower <- parse_number(data$LBORNRLO)
      upper <- parse_number(data$LBORNRHI)

      !is.finite(lower) |
        !is.finite(upper) |
        lower > upper
    }
  )

  run_rule(
    rule_id = "LB_VALID_003",
    domain = "LB",
    category = "Validity",
    severity = "ERROR",
    description = "Invalid standardized reference limits",
    columns = c("LBSTNRLO", "LBSTNRHI"),
    evaluator = function(data) {

      lower <- parse_number(data$LBSTNRLO)
      upper <- parse_number(data$LBSTNRHI)

      !is.finite(lower) |
        !is.finite(upper) |
        lower > upper
    }
  )

  run_rule(
    rule_id = "LB_CONS_002",
    domain = "LB",
    category = "Consistency",
    severity = "ERROR",
    description = "Inconsistent normal-range indicator",
    columns = c(
      "LBSTRESN", "LBSTNRLO",
      "LBSTNRHI", "LBNRIND"
    ),
    evaluator = function(data) {

      value <- parse_number(data$LBSTRESN)
      lower <- parse_number(data$LBSTNRLO)
      upper <- parse_number(data$LBSTNRHI)

      eligible <- is.finite(value) &
        is.finite(lower) &
        is.finite(upper) &
        lower <= upper

      expected <- ifelse(
        value < lower,
        "LOW",
        ifelse(
          value > upper,
          "HIGH",
          "NORMAL"
        )
      )

      list(
        affected = is_missing(data$LBNRIND) |
          as.character(data$LBNRIND) != expected,
        eligible = eligible
      )
    }
  )

  run_rule(
    rule_id = "LB_CLIN_001",
    domain = "LB",
    category = "Clinical Plausibility",
    severity = "WARNING",
    description = "Negative laboratory concentration or count",
    columns = c("LBTESTCD", "LBSTRESN"),
    evaluator = function(data) {

      values <- parse_number(data$LBSTRESN)

      eligible <- data$LBTESTCD %in% c(
        "HGB", "WBC", "PLAT",
        "CREAT", "ALT", "CRP"
      ) & is.finite(values)

      list(
        affected = values < 0,
        eligible = eligible
      )
    }
  )

  # =====================================================
  # 12. ISO 8601 calendar-date validity
  # =====================================================

  date_variables <- list(

    DM = "RFSTDTC",

    AE = c("AESTDTC", "AEENDTC"),

    VS = "VSDTC",

    LB = "LBDTC"
  )

  for (domain in names(date_variables)) {

    for (variable in date_variables[[domain]]) {

      run_rule(
        rule_id = paste0(
          domain, "_DATE_", variable
        ),
        domain = domain,
        category = "Temporal Integrity",
        severity = "ERROR",
        description = paste(
          "Invalid calendar date in", variable
        ),
        columns = variable,
        evaluator = function(data) {

          values <- data[[variable]]

          list(
            affected = is.na(parse_date(values)),
            eligible = !is_missing(values)
          )
        }
      )
    }
  }

  # =====================================================
  # 13. Study-day consistency
  # =====================================================

  study_day_rules <- list(

    AE = c(
      AESTDY = "AESTDTC",
      AEENDY = "AEENDTC"
    ),

    VS = c(
      VSSTDY = "VSDTC"
    ),

    LB = c(
      LBDY = "LBDTC"
    )
  )

  reference_columns <- c(
    "STUDYID", "USUBJID", "RFSTDTC"
  )

  for (domain in names(study_day_rules)) {

    rules <- study_day_rules[[domain]]

    for (day_variable in names(rules)) {

      date_variable <- unname(
        rules[day_variable]
      )

      rule_id <- paste0(
        domain, "_DAY_", day_variable
      )

      reference_available <- all(
        reference_columns %in% names(dm)
      )

      if (reference_available) {

        reference_available <- !anyDuplicated(
          dm[c("STUDYID", "USUBJID")]
        )
      }

      if (!is.null(datasets[[domain]]) && !reference_available) {

        add_result(
          rule_id = rule_id,
          domain = domain,
          category = "Temporal Integrity",
          severity = "ERROR",
          description = paste(
            "Study-day consistency:", day_variable
          ),
          skipped = TRUE,
          reason = paste(
            "DM reference dates or unique",
            "reference keys are unavailable."
          )
        )

        next
      }

      run_rule(
        rule_id = rule_id,
        domain = domain,
        category = "Temporal Integrity",
        severity = "ERROR",
        description = paste(
          "Study-day consistency:", day_variable
        ),
        columns = c(
          "STUDYID",
          "USUBJID",
          day_variable,
          date_variable
        ),
        evaluator = function(data) {

          dm_keys <- paste(
            dm$STUDYID,
            dm$USUBJID,
            sep = "\r"
          )

          source_keys <- paste(
            data$STUDYID,
            data$USUBJID,
            sep = "\r"
          )

          index <- match(
            source_keys,
            dm_keys
          )

          event_dates <- parse_date(
            data[[date_variable]]
          )

          reference_dates <- parse_date(
            dm$RFSTDTC[index]
          )

          eligible <- !is.na(index) &
            !is_missing(data$STUDYID) &
            !is_missing(data$USUBJID) &
            !is.na(event_dates) &
            !is.na(reference_dates)

          differences <- as.integer(
            event_dates - reference_dates
          )

          expected <- ifelse(
            differences >= 0L,
            differences + 1L,
            differences
          )

          actual <- parse_number(
            data[[day_variable]]
          )

          list(
            affected = !is.finite(actual) |
              actual != expected,
            eligible = eligible
          )
        }
      )
    }
  }

  # =====================================================
  # 14. Sequence-number validity
  # =====================================================

  sequence_variables <- c(

    AE = "AESEQ",

    VS = "VSSEQ",

    LB = "LBSEQ"
  )

  for (domain in names(sequence_variables)) {

    variable <- unname(
      sequence_variables[domain]
    )

    run_rule(
      rule_id = paste0(domain, "_SEQ_001"),
      domain = domain,
      category = "Validity",
      severity = "ERROR",
      description = "Invalid sequence number",
      columns = variable,
      evaluator = function(data) {

        values <- parse_number(
          data[[variable]]
        )

        invalid <- !is.finite(values)

        finite <- is.finite(values)

        invalid[finite] <-
          values[finite] <= 0 |
          values[finite] != floor(values[finite])

        invalid
      }
    )
  }

  # =====================================================
  # 15. Assemble final quality report
  # =====================================================

  report <- do.call(
    rbind,
    results
  )

  rownames(report) <- NULL

  if (anyDuplicated(report$rule_id)) {

    stop(
      "Duplicate quality rule identifiers detected.",
      call. = FALSE
    )
  }

  # =====================================================
  # 16. Strict execution mode
  # =====================================================

  failed_rules <- report[
    report$status == "FAIL",
    ,
    drop = FALSE
  ]

  if (strict && nrow(failed_rules) > 0L) {

    stop(
      paste0(
        "Clinical data quality assessment failed: ",
        nrow(failed_rules),
        " ERROR-level rule(s). Failed rules: ",
        paste(
          failed_rules$rule_id,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  # =====================================================
  # 17. Return standardized quality report
  # =====================================================

  report
}
