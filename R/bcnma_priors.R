# © 2026 Yuki Furukawa. All rights reserved.
# Author: Yuki Furukawa
# Date: 2026-10-28
#
# File description:
# Purpose: outcome-specific default priors of bcnma_bin() / bcnma_cont():
#          component effects d, study baselines u, heterogeneity and the
#          scale of the SSVS interaction and effect-modifier priors. MD
#          priors scale with the median within-study pooled SD because a
#          fixed prior (e.g. SD 31.6) is informative for outcomes measured in
#          minutes and vague for outcomes measured in points; results then do
#          not depend on the unit of the outcome.
# Inputs:  `prep` (continuous outcomes: sm, median_pooled_sd)
# Outputs: prior SDs and heterogeneity prior spec lists
# Depends: R/bcnma_constants.R, .lognormal_tau2_prior() /
#          .half_normal_tau_prior() (R/bcnma_args.R)

#' Scale of the outcome that default interaction and modifier priors use
#'
#' The defaults (eta, prior_sd, slab_sd, spike_sd) are stated for log-OR and
#' SMD, which have no unit; a raw mean difference has one, so its defaults are
#' multiplied by the median pooled SD.
#' @param prep prepared data
#' @return 1 (log-OR, SMD) or the median within-study pooled SD (MD)
#' @noRd
.outcome_scale <- function(prep) {
  if (identical(prep$sm, "MD")) prep$median_pooled_sd else 1
}

#' SD of the half-normal prior on the spike SD eta
#'
#' @param eta_prior_sd user value (used as given, on the analysis scale) or
#'   NULL for the default
#' @noRd
.resolve_eta_prior_sd <- function(eta_prior_sd, prep) {
  if (is.null(eta_prior_sd)) return(BCNMA_DEFAULT_ETA_PRIOR_SD * .outcome_scale(prep))
  is_valid <- is.numeric(eta_prior_sd) && length(eta_prior_sd) == 1 &&
    is.finite(eta_prior_sd) && eta_prior_sd > 0
  if (!is_valid) stop("'eta_prior_sd' must be NULL or one positive number.")
  eta_prior_sd
}

#' Default heterogeneity prior for binary outcomes
#' @noRd
.default_tau_prior_bin <- function() {
  .lognormal_tau2_prior(BCNMA_TAU2_PRIOR_BIN[1], BCNMA_TAU2_PRIOR_BIN[2],
                        source = "binary default, not from a verified published category")
}

#' Default heterogeneity prior for continuous outcomes
#'
#' SMD: log-normal on tau^2. MD: half-normal on tau with SD equal to the
#' median pooled SD (heterogeneity as large as the outcome SD is unlikely).
#' @noRd
.default_tau_prior_cont <- function(prep) {
  if (prep$sm == "SMD") {
    return(.lognormal_tau2_prior(BCNMA_TAU2_PRIOR_SMD[1], BCNMA_TAU2_PRIOR_SMD[2],
                                 source = "SMD default, median tau2 0.37, not from a published category"))
  }
  .half_normal_tau_prior(BCNMA_TAU_PRIOR_SD_PER_SD_MD * prep$median_pooled_sd,
                         source = "MD default: SD = median pooled SD")
}

#' Prior SD of `d[j]` ("effect") or `u[i]` ("baseline"), continuous outcomes
#' @noRd
.location_prior_sd_cont <- function(prep, parameter = c("effect", "baseline")) {
  parameter <- match.arg(parameter)
  if (prep$sm == "SMD") {
    return(if (parameter == "effect") BCNMA_EFFECT_PRIOR_SD_SMD else BCNMA_BASELINE_PRIOR_SD_SMD)
  }
  multiplier <- if (parameter == "effect") BCNMA_EFFECT_PRIOR_SD_PER_SD_MD else
    BCNMA_BASELINE_PRIOR_SD_PER_SD_MD
  multiplier * prep$median_pooled_sd
}
