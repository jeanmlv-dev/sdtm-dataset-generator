#' Validate an Integrated Collection of SDTM-like Datasets
#'
#' Performs consolidated structural, domain-specific, and
#' cross-domain validation of synthetic SDTM-like clinical
#' trial datasets.
#'
#' The function coordinates existing domain validators and
#' evaluates consistency across Demographics (DM), Adverse
#' Events (AE), Vital Signs (VS), and Laboratory Test
#' Results (LB).
#'
#' @param dm A data.frame containing the Demographics
#'   dataset. DM is required as the subject reference.
#' @param ae An optional data.frame containing Adverse
#'   Events records.
#' @param vs An optional data.frame containing Vital
#'   Signs records.
#' @param lb An optional data.frame containing Laboratory
#'   Test Results records.
#' @param strict A logical value indicating whether
#'   validation failures should raise an error.
#'   Defaults to TRUE.
#'
#' @return A tibble containing consolidated validation
#'   results with the following columns:
#'   \describe{
#'     \item{check_id}{Stable validation check identifier.}
#'     \item{domain}{SDTM-like domain identifier.}
#'     \item{category}{Validation category.}
#'     \item{check}{Human-readable validation description.}
#'     \item{status}{PASS, FAIL, or SKIP.}
#'     \item{message}{Detailed validation result.}
#'   }
#'
#' @details
#' The validation workflow includes:
#' \itemize{
#'   \item Domain availability.
#'   \item Dataset structure.
#'   \item Required identifier columns.
#'   \item Required identifier values.
#'   \item Domain-specific validation.
#'   \item Domain identifier consistency.
#'   \item Study identifier consistency.
#'   \item Primary key uniqueness.
#'   \item Cross-domain referential integrity.
#' }
#'
#' DM is mandatory because it provides the subject-level
#' reference for all other supported domains.
#'
#' AE, VS, and LB are optional. Domains that are not
#' supplied are recorded as SKIP rather than FAIL.
#'
#' Cross-domain referential integrity is evaluated using
#' the combined STUDYID and USUBJID identifiers.
#'
#' When strict is TRUE, all applicable checks are evaluated
#' before an error is raised for any validation failures.
#'
#' When strict is FALSE, the complete validation report is
#' returned without raising an error for failed checks.
#'
#' Invalid function arguments may raise an error regardless
#' of the selected validation mode.
#'
#' This function provides demonstration-level validation
#' and does not establish full CDISC SDTM compliance.
#'
#' @seealso
#' \code{\link{validate_dm}},
#' \code{\link{validate_ae}},
#' \code{\link{validate_vs}},
#' \code{\link{validate_lb}}
#'
#' @export
#'
#' @examples
#' raw_dm <- data.frame(
#'   subject_id = c("001", "002"),
#'   site_id = c("101", "101"),
#'   age = c(35, 48),
#'   sex = c("M", "F"),
#'   arm = c("Placebo", "Active"),
#'   rfstdtc = c("2026-01-01", "2026-01-02")
#' )
#'
#' dm <- generate_dm(
#'   raw_data = raw_dm,
#'   study_id = "STUDY001"
#' )
#'
#' validate_sdtm(
#'   dm = dm,
#'   strict = FALSE
#' )
validate_sdtm <- function(
    dm,
    ae = NULL,
    vs = NULL,
    lb = NULL,
    strict = TRUE
) {

  # =======================================================
  # 1. Validate function arguments
  # =======================================================

  if (
    !is.logical(strict) ||
    length(strict) != 1L ||
    is.na(strict)
  ) {
    stop(
      "strict must be a single non-missing logical value.",
      call. = FALSE
    )
  }

  # =======================================================
  # 2. Define supported domains
  # =======================================================

  domains <- list(
    DM = dm,
    AE = ae,
    VS = vs,
    LB = lb
  )

  # Domain-specific primary key definitions.
  primary_keys <- list(
    DM = c("STUDYID", "USUBJID"),
    AE = c("STUDYID", "USUBJID", "AESEQ"),
    VS = c("STUDYID", "USUBJID", "VSSEQ"),
    LB = c("STUDYID", "USUBJID", "LBSEQ")
  )

  # =======================================================
  # 3. Initialize consolidated validation report
  # =======================================================

  report <- tibble::tibble(
    check_id = character(),
    domain = character(),
    category = character(),
    check = character(),
    status = character(),
    message = character()
  )

  # Append a standardized validation result.
  add_result <- function(
      check_id,
      domain,
      category,
      check,
      status,
      message
  ) {

    result <- tibble::tibble(
      check_id = check_id,
      domain = domain,
      category = category,
      check = check,
      status = status,
      message = message
    )

    report <<- rbind(
      report,
      result
    )

    invisible(NULL)
  }

  # =======================================================
  # 4. Define reusable internal helpers
  # =======================================================

  # Check whether a dataset contains all specified columns.
  has_columns <- function(data, columns) {

    is.data.frame(data) &&
      all(columns %in% names(data))
  }

  # Identify missing or empty identifier values.
  has_missing_values <- function(values) {

    anyNA(values) ||
      any(!nzchar(trimws(as.character(values))))
  }

  # Validate that all required key columns are available
  # and contain usable values.
  has_valid_keys <- function(data, columns) {

    if (!has_columns(data, columns)) {
      return(FALSE)
    }

    all(
      vapply(
        columns,
        function(column) {
          values <- data[[column]]

          is.atomic(values) &&
            is.null(dim(values)) &&
            !has_missing_values(values)
        },
        logical(1)
      )
    )
  }

  # Execute an existing domain validator and capture
  # validation errors without interrupting the report.
  run_validator <- function(validator) {

    tryCatch(
      {
        result <- validator()

        if (!isTRUE(result)) {
          return(
            list(
              status = "FAIL",
              message = paste(
                "Domain validator did not",
                "return TRUE."
              )
            )
          )
        }

        list(
          status = "PASS",
          message = "Domain-specific validation passed."
        )
      },
      error = function(e) {

        list(
          status = "FAIL",
          message = conditionMessage(e)
        )
      }
    )
  }

  # =======================================================
  # 5. Evaluate DM reference availability
  # =======================================================

  dm_structure_available <-
    is.data.frame(dm) &&
    nrow(dm) > 0L &&
    !anyDuplicated(names(dm))

  dm_reference_available <-
    dm_structure_available &&
    has_valid_keys(
      dm,
      c("STUDYID", "USUBJID")
    )

  dm_studies <- character()

  if (dm_reference_available) {

    dm_studies <- unique(
      as.character(dm$STUDYID)
    )
  }

  # Track whether DM passes its domain-specific validator.
  dm_validation_passed <- FALSE

  # =======================================================
  # 6. Iterate through supported domains
  # =======================================================

  for (domain_name in names(domains)) {

    dataset <- domains[[domain_name]]

    # -----------------------------------------------------
    # 6.1 Domain availability
    # -----------------------------------------------------

    if (is.null(dataset)) {

      if (domain_name == "DM") {

        add_result(
          check_id = "SDTM001",
          domain = domain_name,
          category = "Availability",
          check = "Domain availability",
          status = "FAIL",
          message = "The required DM domain was not supplied."
        )

      } else {

        add_result(
          check_id = "SDTM001",
          domain = domain_name,
          category = "Availability",
          check = "Domain availability",
          status = "SKIP",
          message = "Optional domain was not supplied."
        )
      }

      next
    }

    add_result(
      check_id = "SDTM001",
      domain = domain_name,
      category = "Availability",
      check = "Domain availability",
      status = "PASS",
      message = "Domain was supplied."
    )

    # -----------------------------------------------------
    # 6.2 Dataset structure
    # -----------------------------------------------------

    if (!is.data.frame(dataset)) {

      add_result(
        check_id = "SDTM002",
        domain = domain_name,
        category = "Structure",
        check = "Dataset structure",
        status = "FAIL",
        message = "Dataset must be a data.frame."
      )

      next
    }

    if (anyDuplicated(names(dataset))) {

      add_result(
        check_id = "SDTM002",
        domain = domain_name,
        category = "Structure",
        check = "Dataset structure",
        status = "FAIL",
        message = "Duplicate dataset column names detected."
      )

      next
    }

    if (domain_name == "DM" && nrow(dataset) == 0L) {

      add_result(
        check_id = "SDTM002",
        domain = domain_name,
        category = "Structure",
        check = "Dataset structure",
        status = "FAIL",
        message = "DM must contain at least one subject."
      )

      next
    }

    add_result(
      check_id = "SDTM002",
      domain = domain_name,
      category = "Structure",
      check = "Dataset structure",
      status = "PASS",
      message = sprintf(
        "Dataset contains %d records and %d variables.",
        nrow(dataset),
        ncol(dataset)
      )
    )

    # -----------------------------------------------------
    # 6.3 Required identifier columns
    # -----------------------------------------------------

    required_identifiers <- unique(
      c(
        "STUDYID",
        "DOMAIN",
        "USUBJID",
        primary_keys[[domain_name]]
      )
    )

    missing_columns <- setdiff(
      required_identifiers,
      names(dataset)
    )

    if (length(missing_columns) > 0L) {

      add_result(
        check_id = "SDTM003",
        domain = domain_name,
        category = "Structure",
        check = "Required identifier columns",
        status = "FAIL",
        message = paste(
          "Missing identifier columns:",
          paste(
            missing_columns,
            collapse = ", "
          )
        )
      )

    } else {

      add_result(
        check_id = "SDTM003",
        domain = domain_name,
        category = "Structure",
        check = "Required identifier columns",
        status = "PASS",
        message = "All required identifier columns exist."
      )
    }

    # -----------------------------------------------------
    # 6.4 Required identifier values
    # -----------------------------------------------------

    if (length(missing_columns) > 0L) {

      add_result(
        check_id = "SDTM004",
        domain = domain_name,
        category = "Completeness",
        check = "Required identifier values",
        status = "SKIP",
        message = "Required identifier columns are missing."
      )

    } else {

      invalid_identifiers <- required_identifiers[
        !vapply(
          required_identifiers,
          function(column) {
            has_valid_keys(dataset, column)
          },
          logical(1)
        )
      ]

      if (length(invalid_identifiers) > 0L) {

        add_result(
          check_id = "SDTM004",
          domain = domain_name,
          category = "Completeness",
          check = "Required identifier values",
          status = "FAIL",
          message = paste(
            "Missing, empty, or invalid identifiers:",
            paste(
              invalid_identifiers,
              collapse = ", "
            )
          )
        )

      } else {

        add_result(
          check_id = "SDTM004",
          domain = domain_name,
          category = "Completeness",
          check = "Required identifier values",
          status = "PASS",
          message = "Required identifiers are populated."
        )
      }
    }

    # -----------------------------------------------------
    # 6.5 Domain-specific validation
    # -----------------------------------------------------

    if (domain_name == "DM") {

      validation <- run_validator(
        function() validate_dm(dataset)
      )

      dm_validation_passed <-
        identical(validation$status, "PASS")

    } else if (!dm_validation_passed) {

      validation <- list(
        status = "SKIP",
        message = paste(
          "Domain-specific validation requires",
          "a successfully validated DM dataset."
        )
      )

    } else {

      validator <- switch(
        domain_name,
        AE = function() validate_ae(dataset, dm),
        VS = function() validate_vs(dataset, dm),
        LB = function() validate_lb(dataset, dm)
      )

      validation <- run_validator(
        validator
      )
    }

    add_result(
      check_id = "SDTM005",
      domain = domain_name,
      category = "Domain Validation",
      check = "Domain-specific validation",
      status = validation$status,
      message = validation$message
    )

    # -----------------------------------------------------
    # 6.6 Domain identifier consistency
    # -----------------------------------------------------

    if (!has_valid_keys(dataset, "DOMAIN")) {

      add_result(
        check_id = "SDTM006",
        domain = domain_name,
        category = "Consistency",
        check = "Domain identifier consistency",
        status = "SKIP",
        message = "DOMAIN is missing or invalid."
      )

    } else if (
      any(as.character(dataset$DOMAIN) != domain_name)
    ) {

      add_result(
        check_id = "SDTM006",
        domain = domain_name,
        category = "Consistency",
        check = "Domain identifier consistency",
        status = "FAIL",
        message = paste(
          "Unexpected DOMAIN values detected.",
          "Expected:",
          domain_name
        )
      )

    } else {

      add_result(
        check_id = "SDTM006",
        domain = domain_name,
        category = "Consistency",
        check = "Domain identifier consistency",
        status = "PASS",
        message = paste(
          "DOMAIN values are consistent with",
          domain_name
        )
      )
    }

    # -----------------------------------------------------
    # 6.7 Study identifier consistency
    # -----------------------------------------------------

    if (!has_valid_keys(dataset, "STUDYID")) {

      add_result(
        check_id = "SDTM007",
        domain = domain_name,
        category = "Consistency",
        check = "Study identifier consistency",
        status = "SKIP",
        message = "STUDYID is missing or invalid."
      )

    } else if (domain_name == "DM") {

      study_count <- length(
        unique(dataset$STUDYID)
      )

      if (study_count != 1L) {

        add_result(
          check_id = "SDTM007",
          domain = domain_name,
          category = "Consistency",
          check = "Study identifier consistency",
          status = "FAIL",
          message = "DM must contain exactly one study."
        )

      } else {

        add_result(
          check_id = "SDTM007",
          domain = domain_name,
          category = "Consistency",
          check = "Study identifier consistency",
          status = "PASS",
          message = paste(
            "Study identifier:",
            unique(dataset$STUDYID)
          )
        )
      }

    } else if (
      !dm_reference_available ||
      length(dm_studies) != 1L
    ) {

      add_result(
        check_id = "SDTM007",
        domain = domain_name,
        category = "Consistency",
        check = "Study identifier consistency",
        status = "SKIP",
        message = "A valid DM study reference is unavailable."
      )

    } else {

      unexpected_studies <- setdiff(
        unique(as.character(dataset$STUDYID)),
        dm_studies
      )

      if (length(unexpected_studies) > 0L) {

        add_result(
          check_id = "SDTM007",
          domain = domain_name,
          category = "Consistency",
          check = "Study identifier consistency",
          status = "FAIL",
          message = paste(
            "Study identifiers not found in DM:",
            paste(
              unexpected_studies,
              collapse = ", "
            )
          )
        )

      } else {

        add_result(
          check_id = "SDTM007",
          domain = domain_name,
          category = "Consistency",
          check = "Study identifier consistency",
          status = "PASS",
          message = "Study identifiers match DM."
        )
      }
    }

    # -----------------------------------------------------
    # 6.8 Primary key uniqueness
    # -----------------------------------------------------

    key_columns <- primary_keys[[domain_name]]

    if (!has_valid_keys(dataset, key_columns)) {

      add_result(
        check_id = "SDTM008",
        domain = domain_name,
        category = "Uniqueness",
        check = "Primary key uniqueness",
        status = "SKIP",
        message = "Primary key columns are missing or invalid."
      )

    } else {

      duplicate_count <- sum(
        duplicated(
          dataset[, key_columns, drop = FALSE]
        )
      )

      if (duplicate_count > 0L) {

        add_result(
          check_id = "SDTM008",
          domain = domain_name,
          category = "Uniqueness",
          check = "Primary key uniqueness",
          status = "FAIL",
          message = sprintf(
            "%d duplicate primary key records detected.",
            duplicate_count
          )
        )

      } else {

        add_result(
          check_id = "SDTM008",
          domain = domain_name,
          category = "Uniqueness",
          check = "Primary key uniqueness",
          status = "PASS",
          message = "All primary keys are unique."
        )
      }
    }

    # -----------------------------------------------------
    # 6.9 Cross-domain referential integrity
    # -----------------------------------------------------

    if (domain_name == "DM") {

      add_result(
        check_id = "SDTM009",
        domain = domain_name,
        category = "Referential Integrity",
        check = "Cross-domain referential integrity",
        status = "SKIP",
        message = "DM is the subject reference domain."
      )

    } else if (!dm_reference_available) {

      add_result(
        check_id = "SDTM009",
        domain = domain_name,
        category = "Referential Integrity",
        check = "Cross-domain referential integrity",
        status = "SKIP",
        message = "Valid DM reference identifiers are unavailable."
      )

    } else if (
      !has_valid_keys(
        dataset,
        c("STUDYID", "USUBJID")
      )
    ) {

      add_result(
        check_id = "SDTM009",
        domain = domain_name,
        category = "Referential Integrity",
        check = "Cross-domain referential integrity",
        status = "SKIP",
        message = "Dataset subject identifiers are invalid."
      )

    } else {

      # Match both STUDYID and USUBJID to avoid
      # accepting a subject assigned to the wrong study.
      dm_reference <- unique(
        data.frame(
          STUDYID = as.character(dm$STUDYID),
          USUBJID = as.character(dm$USUBJID),
          stringsAsFactors = FALSE
        )
      )

      subject_reference <- data.frame(
        STUDYID = as.character(dataset$STUDYID),
        USUBJID = as.character(dataset$USUBJID),
        stringsAsFactors = FALSE
      )

      dm_reference$.matched <- rep(
        TRUE,
        nrow(dm_reference)
      )

      matched_subjects <- merge(
        subject_reference,
        dm_reference,
        by = c("STUDYID", "USUBJID"),
        all.x = TRUE,
        sort = FALSE
      )

      orphan_count <- sum(
        is.na(matched_subjects$.matched)
      )

      if (orphan_count > 0L) {

        add_result(
          check_id = "SDTM009",
          domain = domain_name,
          category = "Referential Integrity",
          check = "Cross-domain referential integrity",
          status = "FAIL",
          message = sprintf(
            "%d records reference subjects not found in DM.",
            orphan_count
          )
        )

      } else {

        add_result(
          check_id = "SDTM009",
          domain = domain_name,
          category = "Referential Integrity",
          check = "Cross-domain referential integrity",
          status = "PASS",
          message = "All subject references exist in DM."
        )
      }
    }
  }

  # =======================================================
  # 7. Identify validation failures
  # =======================================================

  failed_checks <- report[
    report$status == "FAIL",
    ,
    drop = FALSE
  ]

  # =======================================================
  # 8. Apply strict validation mode
  # =======================================================

  if (strict && nrow(failed_checks) > 0L) {

    failure_details <- paste0(
      "[",
      failed_checks$domain,
      "/",
      failed_checks$check_id,
      "] ",
      failed_checks$message
    )

    stop(
      paste0(
        "SDTM validation failed with ",
        nrow(failed_checks),
        " failed check(s):\n",
        paste(
          failure_details,
          collapse = "\n"
        )
      ),
      call. = FALSE
    )
  }

  # =======================================================
  # 9. Return consolidated validation report
  # =======================================================

  report
}

# =========================================================
# End of Multi-Domain SDTM Validation
# =========================================================