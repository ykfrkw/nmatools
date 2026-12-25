# © 2026 Yuki Furukawa. All rights reserved.
# Author: Yuki Furukawa
# Date: 2026-12-25
#
# File description:
# Purpose: default priors of interactions and effect modifiers for mean
#          differences scale with the median pooled SD, so that results do
#          not depend on the unit of the outcome (minutes or hours).
# Inputs:  noise-free MD networks (below); reference posteriors computed on a
#          grid over tau (and eta, inclusion indicators), with study
#          baselines and effects integrated analytically
# Outputs: none (testthat expectations)
# Depends: rjags + MCMCvis for the fitting tests (skipped otherwise)

MINUTES_PER_HOUR <- 60
# Noise-free data put tau near 0, where the chains leave their starting values
# slowly: hence the burn-in.
MD_SCALE_MCMC <- list(n.chains = 2, n.adapt = 1000, n.burnin = 9000, n.iter = 15000, seed = 1,
                      quiet = TRUE)

# Two-arm trials vs P whose arm means equal the true values.
noise_free_md <- function(treatments, effects, outcome_sd, arm_size, trials_each) {
  trial_count <- trials_each * length(treatments)
  treatment_index <- (seq_len(trial_count) - 1) %% length(treatments) + 1
  data.frame(study = rep(seq_len(trial_count), each = 2),
             treat = as.vector(rbind("P", treatments[treatment_index])),
             mean = as.vector(rbind(0, effects[treatment_index])),
             sd = outcome_sd, n = arm_size, x = rep(seq_len(trial_count), each = 2),
             stringsAsFactors = FALSE)
}
in_hours <- function(data) {
  transform(data, mean = mean / MINUTES_PER_HOUR, sd = sd / MINUTES_PER_HOUR)
}
fit_md <- function(data, ...) {
  quietly_fit(do.call(bcnma_cont, c(
    list(data, "study", "treat", "mean", "sd", "n", components = c("A", "B"), inactive = "P",
         sm = "MD", ...), MD_SCALE_MCMC)))
}

# The effect of A rises by 10 minutes per unit of x.
modifier_minutes <- noise_free_md(c("A", "B"), c(20, 10), 60, 50, trials_each = 6)
is_a <- modifier_minutes$treat == "A"
modifier_minutes$mean[is_a] <- modifier_minutes$mean[is_a] + 10 * modifier_minutes$x[is_a]
modifier_x <- list(column = "x", components = "A", type = "continuous")
EXACT_SLOPE <- c(median = 9.910, lower = 6.879, upper = 12.926)

# A = 30, B = 20 and A+B = 25 minutes, i.e. an interaction of -25.
interaction_minutes <- noise_free_md(c("A", "B", "A+B"), c(30, 20, 25), 40, 200,
                                     trials_each = 5)
EXACT_GAMMA <- c(median = -23.96, lower = -30.36, upper = -17.46)
EXACT_D     <- c(29.65, 19.65)

test_that("only default prior SDs are multiplied by the outcome scale", {
  specs <- function(spec, scale = 60) {
    .normalise_modifier_specs(modifyList(modifier_x, spec), modifier_minutes, c("A", "B"),
                              outcome_scale = scale)[[1]]
  }
  expect_equal(specs(list())$prior_sd, 60)
  expect_equal(specs(list(prior_sd = 3))$prior_sd, 3)
  expect_equal(specs(list(selection = "ssvs"))[c("slab_sd", "spike_sd")],
               list(slab_sd = 30, spike_sd = 0.6))
  expect_equal(specs(list(selection = "ssvs", slab_sd = 5))[c("slab_sd", "spike_sd")],
               list(slab_sd = 5, spike_sd = 0.6))
  prep_md  <- .bcnma_cont_prepare_data(modifier_minutes, "study", "treat", "mean", "sd", "n",
                                       c("A", "B"), "+", "MD", "within", "P")
  prep_smd <- .bcnma_cont_prepare_data(modifier_minutes, "study", "treat", "mean", "sd", "n",
                                       c("A", "B"), "+", "SMD", "within", "P")
  expect_equal(.resolve_eta_prior_sd(NULL, prep_md), 60 / sqrt(1000))
  expect_equal(.resolve_eta_prior_sd(NULL, prep_smd), 1 / sqrt(1000))
  expect_equal(.resolve_eta_prior_sd(0.2, prep_md), 0.2)
  expect_error(.resolve_eta_prior_sd(-1, prep_md), "one positive number")
})

test_that("MD modifier slope matches the exact posterior in minutes and in hours", {
  skip_if_not_installed("rjags")
  skip_if_not_installed("MCMCvis")
  for (unit in c("minutes", "hours")) {
    data  <- if (unit == "hours") in_hours(modifier_minutes) else modifier_minutes
    scale <- if (unit == "hours") MINUTES_PER_HOUR else 1
    fit <- fit_md(data, interactions = "none", modifiers = modifier_x)
    slope <- unlist(fit$modifier_effects$additive[c("median", "lower", "upper")]) * scale
    # posterior SD 1.5, n.eff > 350: MCSE of the median < 0.1, of the limits < 0.25
    expect_lt(abs(slope[["median"]] - EXACT_SLOPE[["median"]]), 0.4)
    expect_lt(max(abs(slope - EXACT_SLOPE)), 1)
    capture.output(result <- modifier_equivalence(fit, "x", margin = 20 / scale))
    expect_equal(result$verdict, "modification (higher at top)")
  }
})

test_that("MD interaction matches the exact posterior in minutes and in hours", {
  skip_if_not_installed("rjags")
  skip_if_not_installed("MCMCvis")
  for (unit in c("minutes", "hours")) {
    data  <- if (unit == "hours") in_hours(interaction_minutes) else interaction_minutes
    scale <- if (unit == "hours") MINUTES_PER_HOUR else 1
    draws <- fit_md(data)$samps_ssvs
    gamma <- stats::quantile(draws[["gamma[1]"]], c(0.5, 0.025, 0.975), names = FALSE) * scale
    # posterior SD 3.2, n.eff > 150: MCSE of the median < 0.35
    expect_lt(abs(gamma[1] - EXACT_GAMMA[["median"]]), 1.3)
    expect_lt(max(abs(gamma - EXACT_GAMMA)), 3)
    effects <- c(stats::median(draws[["d[1]"]]), stats::median(draws[["d[2]"]])) * scale
    expect_lt(max(abs(effects - EXACT_D)), 0.8)
  }
})
