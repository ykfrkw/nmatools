# © 2026 Yuki Furukawa. All rights reserved.
# Author: Yuki Furukawa
# Date: 2026-03-09 (restructured 2026-10-28)
#
# File description:
# Purpose: turn long-format arm-level data (one row per arm) into the arrays
#          used by every bcnma model: arms sorted and numbered within study,
#          the component value array x_arm[i, k, j] parsed from `treat`, and
#          the binomial outcome matrices r[i, k], n[i, k].
# Inputs:  user data.frame and column names (resolved by bcnma_bin())
# Outputs: a `prep` list (see .parse_arm_structure()); the continuous
#          outcome is added by R/bcnma_prepare_cont.R
# Depends: base R only; .shorten_list() (R/bcnma_identifiability.R)

#' Sort arms by study, number them and parse the component strings
#'
#' Arm 1 of each study (the first row of that study in `data`, after a
#' stable sort by study) is the within-study comparator of every model.
#'
#' @param data                data.frame, one row per arm
#' @param studlab_col         character: study column
#' @param treat_col           character: treatment (component string) column
#' @param components          character vector of component names
#' @param component_separator character separating components in `treat`
#' @param inactive            character tokens of `treat` that are not
#'   components (e.g. "placebo"); any other unknown token is an error
#' @param has_outcome         logical per row of `data`: rows without an
#'   outcome carry no information and are dropped (.drop_missing_outcomes())
#' @return list(arm_table, x_arm, n_arms, max_arms, studies, n_studies,
#'   components, n_components); `arm_table` keeps `row_id` (row of `data`)
#'   so that row-aligned inputs (component values, modifiers) can be matched.
#' @noRd
.parse_arm_structure <- function(data, studlab_col, treat_col, components,
                                 component_separator = "+", inactive = character(0),
                                 has_outcome = rep(TRUE, nrow(data))) {
  .check_study_ids(data[[studlab_col]])
  arm_table <- data.frame(
    study  = as.character(data[[studlab_col]]),
    treat  = as.character(data[[treat_col]]),
    row_id = seq_len(nrow(data)),
    stringsAsFactors = FALSE
  )
  arm_table <- arm_table[order(arm_table$study), ]
  .check_arm_counts(as.integer(table(arm_table$study)), sort(unique(arm_table$study)))
  arm_table <- .drop_missing_outcomes(arm_table, has_outcome)
  studies   <- unique(arm_table$study)
  arm_table$study_index <- match(arm_table$study, studies)
  arm_table$arm <- stats::ave(arm_table$row_id, arm_table$study_index, FUN = seq_along)
  n_arms <- as.integer(tabulate(arm_table$study_index, nbins = length(studies)))

  tokens <- lapply(strsplit(arm_table$treat, component_separator, fixed = TRUE), trimws)
  .check_treatment_tokens(tokens, components, inactive)
  .warn_duplicate_arms(arm_table, tokens)
  x_arm  <- array(0, dim = c(length(studies), max(n_arms), length(components)))
  for (row in seq_len(nrow(arm_table))) {
    is_present <- components %in% tokens[[row]]
    x_arm[arm_table$study_index[row], arm_table$arm[row], ] <- as.numeric(is_present)
  }
  .warn_unused_components(x_arm, components)

  list(arm_table = arm_table, x_arm = x_arm, n_arms = n_arms, max_arms = max(n_arms),
       studies = studies, n_studies = length(studies),
       components = components, n_components = length(components))
}

#' Stop on missing study ids: such rows would be merged into one trial
#' @noRd
.check_study_ids <- function(study_ids) {
  is_missing <- is.na(study_ids) | trimws(as.character(study_ids)) == ""
  if (!any(is_missing)) return(invisible(NULL))
  stop("Missing study id in row(s) of 'data': ",
       .shorten_list(which(is_missing)), ".", call. = FALSE)
}

#' Drop arms without an outcome, and studies left with fewer than 2 arms
#'
#' A missing outcome adds nothing to the likelihood; the remaining arms of a
#' multi-arm study are still a valid (smaller) randomised comparison, with the
#' first remaining arm as within-study comparator.
#' @param arm_table   data.frame(study, treat, row_id), sorted by study
#' @param has_outcome logical per row of the user data
#' @return arm_table without the dropped rows; a warning names the studies
#' @noRd
.drop_missing_outcomes <- function(arm_table, has_outcome) {
  is_observed <- has_outcome[arm_table$row_id]
  if (all(is_observed)) return(arm_table)
  observed_arms <- tapply(is_observed, arm_table$study, sum)
  lost_studies  <- names(observed_arms)[observed_arms < 2]
  is_kept <- is_observed & !arm_table$study %in% lost_studies
  if (!any(is_kept)) stop("No study has the outcome in at least 2 arms.", call. = FALSE)
  affected <- setdiff(unique(arm_table$study[!is_observed]), lost_studies)
  warning("Missing outcome (event count or mean) in ", sum(!is_observed), " arm(s). ",
          if (length(affected) > 0) paste0("Arm(s) dropped, other arms of the study kept: ",
                                           .shorten_list(affected), ". "),
          if (length(lost_studies) > 0) paste0("Studies dropped (fewer than 2 arms left): ",
                                               .shorten_list(lost_studies), "."),
          call. = FALSE)
  arm_table[is_kept, ]
}

#' Warn when a study has several arms with the same components
#' @noRd
.warn_duplicate_arms <- function(arm_table, tokens) {
  arm_key <- vapply(tokens, function(arm_tokens) {
    paste(sort(arm_tokens[arm_tokens != ""]), collapse = "+")
  }, character(1))
  is_duplicate <- duplicated(data.frame(arm_table$study, arm_key))
  if (!any(is_duplicate)) return(invisible(NULL))
  warning("The same treatment occurs more than once in study: ",
          .shorten_list(unique(arm_table$study[is_duplicate])),
          ". The rows are analysed as separate randomised arms; if they are duplicates or ",
          "subgroups of one arm, remove or combine them first.", call. = FALSE)
}

.check_arm_counts <- function(n_arms, studies) {
  has_one_arm <- n_arms < 2
  if (!any(has_one_arm)) return(invisible(NULL))
  stop("Every study needs at least 2 arms (rows); single-arm studies: ",
       paste(studies[has_one_arm], collapse = ", "), call. = FALSE)
}

.check_treatment_tokens <- function(tokens, components, inactive) {
  overlap <- intersect(components, inactive)
  if (length(overlap) > 0) {
    stop("Tokens cannot be both 'components' and 'inactive': ", paste(overlap, collapse = ", "),
         call. = FALSE)
  }
  all_tokens <- unique(unlist(tokens))
  unknown <- setdiff(all_tokens[all_tokens != ""], c(components, inactive))
  if (length(unknown) == 0) return(invisible(NULL))
  stop("Treatment tokens that are neither 'components' nor 'inactive': ",
       paste(unknown, collapse = ", "),
       ". Add them to 'components', or to 'inactive' if they mean no active component ",
       "(e.g. placebo, waitlist) or are deliberately not modelled.", call. = FALSE)
}

.warn_unused_components <- function(x_arm, components) {
  is_unused <- apply(x_arm == 0, 3, all)
  if (!any(is_unused)) return(invisible(NULL))
  warning("The following components appear in no arm: ",
          paste(components[is_unused], collapse = ", "))
}

#' A data column as numbers, whatever its class
#'
#' Factors and text are read by their labels: as.numeric() on a factor returns
#' the level codes. Text that is not a number is an error, not a silent NA.
#' @param data   user data.frame
#' @param column character column name
#' @return numeric vector
#' @noRd
.numeric_column <- function(data, column) {
  values <- data[[column]]
  if (is.numeric(values)) return(as.numeric(values))
  labels     <- trimws(as.character(values))
  is_missing <- is.na(labels) | labels %in% c("", "NA")
  numbers    <- suppressWarnings(as.numeric(labels))
  is_bad     <- is.na(numbers) & !is_missing
  if (any(is_bad)) {
    stop(sprintf("Column '%s' has values that are not numbers: %s.", column,
                 .shorten_list(unique(labels[is_bad]))), call. = FALSE)
  }
  numbers
}

#' Counts as integers
#'
#' Rounding, not truncation: 0.29 * 100 is stored as 28.999999999999996. Counts
#' that are not whole numbers (e.g. imputed) are rounded with a message.
#' @param counts    numeric vector
#' @param study_ids study of each count
#' @param column    character column name, for the message
#' @return numeric vector of whole numbers
#' @noRd
.whole_counts <- function(counts, study_ids, column) {
  rounded <- round(counts)
  is_changed <- !is.na(counts) & abs(counts - rounded) > BCNMA_COUNT_TOLERANCE
  if (any(is_changed)) {
    message(sprintf("Column '%s': %d non-integer count(s) rounded to the nearest integer in %s.",
                    column, sum(is_changed),
                    .shorten_list(unique(as.character(study_ids[is_changed])))))
  }
  rounded
}

#' Stop when a binomial arm is impossible (n missing or <= 0, r < 0, r > n)
#' @noRd
.check_binomial_counts <- function(events, sample_size, study_ids) {
  is_bad <- !is.na(events) & (is.na(sample_size) | sample_size <= 0 | events < 0 |
                                events > sample_size)
  if (!any(is_bad)) return(invisible(NULL))
  stop("Arms need n > 0 and 0 <= events <= n. Problem studies: ",
       .shorten_list(unique(as.character(study_ids[is_bad]))), ".", call. = FALSE)
}

#' Arm-level values of one data column as a `[study, arm]` matrix
#' @noRd
.arm_matrix <- function(values, structure) {
  arm_table <- structure$arm_table
  value_matrix <- matrix(NA_real_, structure$n_studies, structure$max_arms)
  value_matrix[cbind(arm_table$study_index, arm_table$arm)] <- values[arm_table$row_id]
  value_matrix
}

#' Prepare arm-level binary data for Bayesian cNMA
#'
#' @param data,studlab_col,treat_col,components,component_separator,inactive
#'   see .parse_arm_structure()
#' @param event_col character: event count column
#' @param n_col     character: sample size column
#' @return `prep` list: .parse_arm_structure() plus `likelihood = "binomial"`
#'   and `outcome = list(r, n)` (the JAGS outcome data)
#' @noRd
.bcnma_bin_prepare_data <- function(data, studlab_col, treat_col, event_col, n_col,
                                    components, component_separator = "+",
                                    inactive = character(0)) {
  study_ids   <- data[[studlab_col]]
  events      <- .whole_counts(.numeric_column(data, event_col), study_ids, event_col)
  sample_size <- .whole_counts(.numeric_column(data, n_col), study_ids, n_col)
  prep <- .parse_arm_structure(data, studlab_col, treat_col, components,
                               component_separator, inactive, has_outcome = !is.na(events))
  .check_binomial_counts(events, sample_size, study_ids)
  prep$likelihood <- "binomial"
  prep$outcome <- list(r = .arm_matrix(events, prep), n = .arm_matrix(sample_size, prep))
  prep
}
