# =============================================================================
# _cinema_zones.R - clinical-importance zones for Imprecision, Heterogeneity
#                   and Incoherence
# =============================================================================
# Purpose: count the lines an interval crosses and turn the counts into the
#          CINeMA judgements, with the rules of the official web application
#          (github.com/esm-ispm-unibe-ch/cinema: Imprecision/Rules.purs and
#          Inconsistency/Heterogeneity/Nodes.purs; Nikolakopoulou 2020).
# Inputs:  one estimate with its confidence and prediction interval, and delta,
#          all on the analysis scale (log for ratio measures).
# Outputs: counts (0-2) and "No concerns" / "Some concerns" / "Major concerns".
# Depends: nothing (base R); used by module_B_cinema.R and _evidence.R.
#
# Two lines matter for an estimate: no effect, and the clinically important
# effect in the direction opposite to the estimate. Crossing the line on the
# estimate's own side changes the size of the effect, not the decision, so it is
# not counted. An interval inside the range of equivalence crosses no line; a
# prediction interval around such a confidence interval is compared with the two
# ends of that range.
# delta and 1/delta (or -delta) describe the same range, so only abs(delta) is used.
# =============================================================================

ZONE_RATINGS <- c("No concerns", "Some concerns", "Major concerns")

is_inside_equivalence <- function(lower, upper, delta) {
  lower >= -abs(delta) && upper <= abs(delta)
}

count_lines_inside <- function(lower, upper, lines) {
  sum(lines > lower & lines < upper)
}

# The two lines that would change the decision for this estimate.
get_decision_lines <- function(estimate, delta) {
  if (estimate == 0) return(c(-abs(delta), abs(delta)))
  c(0, -sign(estimate) * abs(delta))
}

count_ci_crossings <- function(estimate, lower, upper, delta) {
  if (anyNA(c(estimate, lower, upper, delta))) return(NA_integer_)
  if (is_inside_equivalence(lower, upper, delta)) return(0L)
  count_lines_inside(lower, upper, get_decision_lines(estimate, delta))
}

count_prediction_crossings <- function(estimate, lower, upper, pi_lower, pi_upper, delta) {
  if (anyNA(c(estimate, lower, upper, pi_lower, pi_upper, delta))) return(NA_integer_)
  lines <- if (is_inside_equivalence(lower, upper, delta)) {
    c(-abs(delta), abs(delta))
  } else {
    get_decision_lines(estimate, delta)
  }
  count_lines_inside(pi_lower, pi_upper, lines)
}

judge_imprecision <- function(estimate, lower, upper, delta) {
  crossings <- count_ci_crossings(estimate, lower, upper, delta)
  if (is.na(crossings)) "Not assessed" else ZONE_RATINGS[crossings + 1L]
}

# Without a prediction interval the CI crossings alone are used.
judge_heterogeneity <- function(estimate, lower, upper, pi_lower, pi_upper, delta) {
  ci <- count_ci_crossings(estimate, lower, upper, delta)
  if (is.na(ci)) return("Not assessed")
  prediction <- count_prediction_crossings(estimate, lower, upper, pi_lower, pi_upper, delta)
  extra <- if (is.na(prediction)) ci else max(0L, prediction - ci)
  ZONE_RATINGS[extra + 1L]
}
