# © 2026 Yuki Furukawa. All rights reserved.
# Author: Yuki Furukawa
# Date: 2026-10-28
#
# File description:
# Purpose: decide before fitting which parameters the within-study
#          contrasts can identify. Rows of the design are the contrasts arm
#          k vs arm 1 (k >= 2) of every study; columns are the component
#          main effects followed by the pairwise interactions.
#            * A main effect with zero contrast, or aliased with other main
#              effects (rank deficiency), is an error: d[j] would be
#              identified by its prior only.
#            * An interaction never co-present in any arm, or with zero
#              within-study contrast, is "not estimable": fixed to gamma = 0
#              (left out of the SSVS model).
#            * An interaction is "estimable" only if dropping its column
#              lowers the rank of the design. Otherwise it is a combination
#              of other columns ("aliased"): the data identify only sums of
#              such effects. All members of an alias set stay in the SSVS
#              model, whose prior spreads the joint effect over them, so that
#              nothing depends on the order of the components; they are never
#              reported as selected.
# Inputs:  `prep` (x_arm, n_arms, components), candidate SSVS pairs
# Outputs: list(main_rank, design_rank, interaction_status, main_status,
#          alias_sets, ssvs_pairs)
# Depends: base R (qr()), .within_study_contrast() (R/bcnma_fit.R),
#          .build_interaction_array() (R/bcnma_interactions.R)

BCNMA_INTERACTION_STATUS <- c(
  estimable          = "estimable",
  never_copresent    = "not estimable: never co-present in an arm",
  zero_contrast      = "not estimable: zero within-study contrast",
  aliased            = "not separately estimable (aliased)"
)

#' Stack the within-study contrasts (arms k >= 2) of an arm-level array
#'
#' @return matrix with one row per contrast and one column per slice
#' @noRd
.contrast_rows <- function(arm_array, n_arms) {
  contrast <- .within_study_contrast(arm_array, n_arms)
  rows <- lapply(seq_along(n_arms), function(study_index) {
    arms <- seq_len(n_arms[study_index])[-1]
    matrix(contrast[study_index, arms, ], nrow = length(arms))
  })
  do.call(rbind, rows)
}

#' Indices of columns that QR moves behind the rank (linearly dependent)
#'
#' LINPACK QR (the default of qr()) pivots only columns that are dependent
#' on earlier ones, so earlier columns are always kept.
#' @noRd
.dependent_columns <- function(design) {
  decomposition <- qr(design, tol = BCNMA_RANK_TOLERANCE)
  if (decomposition$rank == ncol(design)) return(integer(0))
  sort(decomposition$pivot[seq(decomposition$rank + 1, ncol(design))])
}

#' Alias sets: groups of columns whose effects cannot be told apart
#'
#' Every linearly dependent column is written as a combination of independent
#' ones (the QR basis); columns that occur in a common combination, directly
#' or through a chain of combinations, form one set. The sets are the
#' connected components of the column matroid, hence do not depend on the
#' basis, i.e. on the column order. A column in no set is uniquely estimable:
#' dropping it lowers the rank.
#' @param design numeric matrix
#' @return integer vector, one per column: set number (in order of first
#'   appearance) or NA for a uniquely estimable column
#' @noRd
.alias_set_of_columns <- function(design) {
  column_count <- ncol(design)
  alias_set <- rep(NA_integer_, column_count)
  decomposition <- qr(design, tol = BCNMA_RANK_TOLERANCE)
  rank <- decomposition$rank
  if (rank == column_count) return(alias_set)
  is_basis <- seq_len(column_count) <= rank
  r_matrix <- qr.R(decomposition)[seq_len(rank), , drop = FALSE]
  coefficients <- backsolve(r_matrix[, is_basis, drop = FALSE], r_matrix[, !is_basis, drop = FALSE])
  basis_columns <- decomposition$pivot[is_basis]
  dependent_columns <- decomposition$pivot[!is_basis]
  for (dependent in seq_along(dependent_columns)) {
    members <- c(dependent_columns[dependent],
                 basis_columns[abs(coefficients[, dependent]) > BCNMA_RANK_TOLERANCE])
    linked_sets <- stats::na.omit(alias_set[members])
    alias_set[c(members, which(alias_set %in% linked_sets))] <- dependent
  }
  match(alias_set, unique(stats::na.omit(alias_set)))
}

#' Stop when a component main effect is not identified by the contrasts
#' @noRd
.check_main_effects <- function(main_design, components) {
  has_zero_contrast <- colSums(abs(main_design)) < BCNMA_ZERO_TOLERANCE
  if (any(has_zero_contrast)) {
    stop("Component(s) with no within-study contrast (present in all or no arms of every ",
         "study): ", paste(components[has_zero_contrast], collapse = ", "),
         ". Their effects are not identifiable; remove or merge them.", call. = FALSE)
  }
  aliased <- .dependent_columns(main_design)
  if (length(aliased) == 0) return(invisible(NULL))
  stop("Component main effects are aliased (only combinations of them are identified): ",
       paste(components[aliased], collapse = ", "),
       ". Merge components that always occur together or add evidence.", call. = FALSE)
}

#' Classify main effects and interactions before fitting
#'
#' @param prep            prepared data (x_arm, n_arms, components)
#' @param candidate_pairs place() indices that would get SSVS priors
#' @return list(main_rank, design_rank, interaction_status (data.frame with the
#'   alias_set number of each pair), main_status (data.frame; a main effect can
#'   be aliased with interactions), alias_sets (list of labels), ssvs_pairs
#'   (estimable and aliased candidate pairs))
#' @noRd
.classify_identifiability <- function(prep, candidate_pairs) {
  main_design <- .contrast_rows(prep$x_arm, prep$n_arms)
  .check_main_effects(main_design, prep$components)

  co_presence <- .build_interaction_array(prep$x_arm)
  pair_design <- .contrast_rows(co_presence, prep$n_arms)
  is_copresent <- apply(co_presence != 0, 3, any)
  has_contrast <- colSums(abs(pair_design)) > BCNMA_ZERO_TOLERANCE
  status <- ifelse(!is_copresent, BCNMA_INTERACTION_STATUS[["never_copresent"]],
                   ifelse(!has_contrast, BCNMA_INTERACTION_STATUS[["zero_contrast"]],
                          BCNMA_INTERACTION_STATUS[["estimable"]]))

  # Aliasing among all main effects and the candidate pairs with a contrast
  is_checked <- seq_along(status) %in% candidate_pairs & has_contrast
  checked_pairs <- which(is_checked)
  full_design <- cbind(main_design, pair_design[, checked_pairs, drop = FALSE])
  column_set  <- .alias_set_of_columns(full_design)
  is_main     <- seq_along(column_set) <= ncol(main_design)
  pair_set    <- rep(NA_integer_, length(status))
  pair_set[checked_pairs] <- column_set[!is_main]
  status[!is.na(pair_set)] <- BCNMA_INTERACTION_STATUS[["aliased"]]
  column_labels <- c(prep$components, .interaction_pair_names(prep$components)[checked_pairs])

  n_studies_contrast <- vapply(seq_along(status), function(pair_index) {
    .count_studies_with_contrast(matrix(co_presence[, , pair_index], nrow = prep$n_studies),
                                 prep$n_arms)
  }, numeric(1))
  interaction_status <- data.frame(
    index = seq_along(status), component_pair = .interaction_pair_names(prep$components),
    status = status, n_studies_contrast = n_studies_contrast,
    is_modelled = is_checked, alias_set = pair_set, stringsAsFactors = FALSE)
  list(main_rank = qr(main_design)$rank, design_rank = qr(full_design)$rank,
       n_design_columns = ncol(main_design) + length(candidate_pairs),
       interaction_status = interaction_status,
       main_status = data.frame(component = prep$components, alias_set = column_set[is_main],
                                stringsAsFactors = FALSE),
       alias_sets = unname(split(column_labels, column_set)),
       ssvs_pairs = interaction_status$index[interaction_status$is_modelled])
}

#' Number of studies in which an arm-level column varies between arms
#' @noRd
.count_studies_with_contrast <- function(arm_matrix, n_arms) {
  sum(vapply(seq_along(n_arms), function(study_index) {
    values <- arm_matrix[study_index, seq_len(n_arms[study_index])]
    any(abs(values - values[1]) > BCNMA_ZERO_TOLERANCE)
  }, logical(1)))
}

#' Identifiability check run by the fitting functions
#'
#' @param prep            prepared data
#' @param candidate_pairs place() indices that would get SSVS priors
#' @param interactions    interaction model
#' @return output of .classify_identifiability()
#' @noRd
.check_identifiability <- function(prep, candidate_pairs, interactions) {
  identifiability <- .classify_identifiability(prep, candidate_pairs)
  if (interactions == "none") return(identifiability)
  .warn_unestimable_interactions(identifiability, candidate_pairs)
  if (length(identifiability$ssvs_pairs) == 0) {
    stop("None of the candidate interactions is estimable from within-study contrasts; ",
         "use interactions = \"none\".", call. = FALSE)
  }
  identifiability
}

#' One line on modelled vs fixed interactions, for print methods
#' @noRd
.print_identifiability_note <- function(x) {
  identifiability <- x$identifiability
  if (is.null(identifiability)) return(invisible(NULL))
  n_modelled <- length(identifiability$ssvs_pairs)
  cat(sprintf(paste0("\nInteraction pairs in the SSVS model: %d of %d (others fixed to 0: ",
                     "not modelled or not estimable; design rank %d of %d)\n"),
              n_modelled, x$Ninter, identifiability$design_rank,
              identifiability$n_design_columns))
  .print_alias_sets(identifiability$alias_sets)
}

#' List the alias sets, shortened for large networks
#' @noRd
.print_alias_sets <- function(alias_sets) {
  if (length(alias_sets) == 0) return(invisible(NULL))
  cat("Not separately estimable (aliased): the data inform only sums of these effects and the",
      "prior\nsplits them; they are never listed as selected\n")
  for (set_index in seq_along(alias_sets)) {
    cat(sprintf("  Set %d: %s\n", set_index, .shorten_list(alias_sets[[set_index]])))
  }
  invisible(NULL)
}

#' "a, b, c and 12 more"
#' @noRd
.shorten_list <- function(labels, max_shown = BCNMA_MAX_LISTED) {
  if (length(labels) <= max_shown) return(paste(labels, collapse = ", "))
  sprintf("%s and %d more", paste(labels[seq_len(max_shown)], collapse = ", "),
          length(labels) - max_shown)
}

#' Does a comparison rest on how the prior splits aliased effects?
#'
#' The comparison is a linear combination of the main effects and the modelled
#' interactions. The data determine it only if it lies in the row space of the
#' within-study contrast design; e.g. A+B+C vs nothing can be determined when
#' A+B vs nothing is not.
#' @param x               fitted object (prep, identifiability)
#' @param values1,values2 component values of the two combinations
#' @return list(depends_on_aliased (logical or NA), aliased_terms (labels of the
#'   aliased effects in the comparison))
#' @noRd
.aliased_dependence <- function(x, values1, values2) {
  pairs <- x$identifiability$ssvs_pairs
  if (is.null(x$prep) || is.null(x$identifiability$main_status)) {
    return(list(depends_on_aliased = NA, aliased_terms = character(0)))
  }
  pair_presence <- function(values) pairs %in% all.interactions(which(values != 0), x$n_components)
  comparison <- c(values1 - values2, pair_presence(values1) - pair_presence(values2))
  prep <- x$prep
  design <- cbind(.contrast_rows(prep$x_arm, prep$n_arms),
                  .contrast_rows(.build_interaction_array(prep$x_arm)[, , pairs, drop = FALSE],
                                 prep$n_arms))
  residual <- qr.resid(qr(t(design), tol = BCNMA_RANK_TOLERANCE), comparison)
  if (max(abs(residual)) < sqrt(BCNMA_RANK_TOLERANCE)) {
    return(list(depends_on_aliased = FALSE, aliased_terms = character(0)))
  }
  labels    <- c(x$components, .interaction_pair_names(x$components)[pairs])
  alias_set <- c(x$identifiability$main_status$alias_set,
                 x$identifiability$interaction_status$alias_set[pairs])
  list(depends_on_aliased = TRUE,
       aliased_terms = unname(labels[abs(comparison) > BCNMA_ZERO_TOLERANCE & !is.na(alias_set)]))
}

#' Warnings on interactions fixed to zero and on aliased interactions
#' @noRd
.warn_unestimable_interactions <- function(identifiability, candidate_pairs) {
  candidate_status <- identifiability$interaction_status$status[candidate_pairs]
  is_aliased <- candidate_status == BCNMA_INTERACTION_STATUS[["aliased"]]
  if (any(is_aliased)) {
    warning(sprintf(paste0("%d of %d candidate interactions are not separately estimable ",
                           "(aliased, %d set(s)). They stay in the SSVS model, where the prior ",
                           "splits their joint effect, and are never reported as selected. "),
                    sum(is_aliased), length(candidate_pairs), length(identifiability$alias_sets)),
            "See fit$identifiability$alias_sets.", call. = FALSE)
  }
  is_fixed <- !is_aliased & candidate_status != BCNMA_INTERACTION_STATUS[["estimable"]]
  if (!any(is_fixed)) return(invisible(NULL))
  counts <- table(candidate_status[is_fixed])
  warning(sprintf("%d of %d candidate interactions are fixed to gamma = 0 (%s). ",
                  sum(is_fixed), length(candidate_pairs),
                  paste(sprintf("%s: %d", names(counts), counts), collapse = "; ")),
          "See fit$identifiability$interaction_status.", call. = FALSE)
}
