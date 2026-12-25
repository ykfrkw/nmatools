# =============================================================================
# _robmen_nmr_multiarm.R - multi-arm studies in the ROB-MEN network meta-regression
# =============================================================================
# Purpose: Turn the pairwise rows of the data (every pair of arms of a study) into
#          the contrasts a contrast-based NMR can use: one contrast per non-baseline
#          arm against the study's baseline arm, with the covariance of contrasts
#          that share that arm, and one small-study covariate per study.
# Inputs:  data.frame with studlab, t1, t2, y, se, vi (y = effect of t2 versus t1),
#          optionally n1 and n2 (arm sizes).
# Outputs: list(dat = contrasts with t1 = baseline arm and the covariate `pooled_var`,
#          V = block-diagonal variance-covariance matrix of y).
# Depends: nothing (base R); used by _robmen_nmr.R.
# =============================================================================

# Arm variances of one study from the variances of all its pairwise contrasts
# (v_ij = v_i + v_j). NULL when some pair is missing, so the arm variances
# cannot be recovered.
solve_arm_variances <- function(rows, arms) {
  arm_count <- length(arms)
  pair_variance <- matrix(NA_real_, arm_count, arm_count, dimnames = list(arms, arms))
  for (i in seq_len(nrow(rows))) {
    pair_variance[rows$t1[i], rows$t2[i]] <- rows$vi[i]
    pair_variance[rows$t2[i], rows$t1[i]] <- rows$vi[i]
  }
  off_diagonal <- pair_variance[upper.tri(pair_variance)]
  if (anyNA(off_diagonal)) return(NULL)
  row_sums <- rowSums(pair_variance, na.rm = TRUE)
  total <- sum(off_diagonal)
  stats::setNames((row_sums - total / (arm_count - 1)) / (arm_count - 2), arms)
}

# The official ROB-MEN covariate for a multi-arm study (pool_variances and
# calculate_pooled_variance in scripts/util.R of esm-ispm-unibe-ch/rob-men). The
# contrast variances it pools are netmeta's adjusted ones (seTE.adj^2), which for
# arm variances v_i are v_i * v_j * sum(1 / v); for k equal arms, k / 2 times the
# raw variance. Raw variances are used when an arm variance is not positive.
# Without arm sizes, the limit for large equal arms is used.
adjust_contrast_variances <- function(rows, arm_variance) {
  if (is.null(arm_variance) || any(arm_variance <= 0)) return(rows$vi)
  unname(arm_variance[rows$t1] * arm_variance[rows$t2] * sum(1 / arm_variance))
}

pool_study_variance <- function(rows, arm_variance) {
  arm_count <- length(arm_variance)
  variances <- adjust_contrast_variances(rows, arm_variance)
  sizes <- rows$n1 + rows$n2
  if (!is.null(sizes) && all(is.finite(sizes))) {
    denominator <- (arm_count - 1) * sum(sizes) - arm_count * (arm_count - 1) / 2
    if (denominator > 0) return(sum((sizes - 1) * variances) / denominator)
  }
  sum(variances) / (nrow(rows) * (arm_count - 1))
}

prepare_nmr_contrasts <- function(dat, reference = NULL) {
  if (!"n1" %in% names(dat)) dat$n1 <- NA_real_
  if (!"n2" %in% names(dat)) dat$n2 <- NA_real_
  studies <- split(dat, factor(dat$studlab, levels = unique(dat$studlab)))
  blocks <- lapply(studies, function(rows) {
    arms <- sort(unique(c(rows$t1, rows$t2)))
    if (length(arms) <= 2) {
      rows$pooled_var <- rows$vi
      return(list(dat = rows, V = diag(rows$vi, nrow(rows))))
    }
    baseline <- if (!is.null(reference) && isTRUE(reference %in% arms)) reference else arms[1]
    arm_variance <- solve_arm_variances(rows, arms)
    has_baseline <- rows$t1 == baseline | rows$t2 == baseline
    # Without every pair the shared-arm variance is unknown: keep all rows
    # uncorrelated rather than guess.
    if (is.null(arm_variance) || !any(has_baseline)) {
      rows$pooled_var <- rows$vi
      return(list(dat = rows, V = diag(rows$vi, nrow(rows))))
    }
    contrasts <- rows[has_baseline, , drop = FALSE]
    is_reversed <- contrasts$t2 == baseline
    contrasts$y[is_reversed] <- -contrasts$y[is_reversed]
    contrasts$t2[is_reversed] <- contrasts$t1[is_reversed]
    contrasts$t1 <- baseline
    # The shared-arm variance must stay below every contrast variance.
    shared <- min(max(arm_variance[[baseline]], 0), min(contrasts$vi) * (1 - 1e-6))
    covariance <- matrix(shared, nrow(contrasts), nrow(contrasts))
    diag(covariance) <- contrasts$vi
    contrasts$pooled_var <- pool_study_variance(rows, arm_variance)
    list(dat = contrasts, V = covariance)
  })
  dat_out <- do.call(rbind, lapply(blocks, `[[`, "dat"))
  rownames(dat_out) <- NULL
  sizes <- vapply(blocks, function(block) nrow(block$dat), integer(1))
  V <- matrix(0, sum(sizes), sum(sizes))
  ends <- cumsum(sizes)
  for (i in seq_along(blocks)) {
    index <- (ends[i] - sizes[i] + 1):ends[i]
    V[index, index] <- blocks[[i]]$V
  }
  list(dat = dat_out, V = V)
}
