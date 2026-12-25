# © 2026 Yuki Furukawa. All rights reserved.
# Author: Yuki Furukawa
# Date: 2026-12-25
#
# File description:
# Purpose: the SSVS samplers recover known answers: the prior of eta under
#          almost uninformative data with 66 component pairs (where a centred
#          eta gets trapped near 0 under JAGS 5), a strongly informed eta, and
#          an inclusion indicator shared by several modifier steps; and no
#          selection is reported without convergence.
# Inputs:  artificial networks (below)
# Outputs: none (testthat expectations)
# Depends: rjags + MCMCvis for the fitting tests (skipped otherwise)

PRIOR_ETA <- stats::qnorm(0.5 + c(0.5, 0.025, 0.975) / 2) / sqrt(1000)

run_ssvs_block <- function(y, observation_sd, seed) {
  model_code <- paste0(
    "model {\n  for (m in 1:Nint) { y[m] ~ dnorm(gamma[m], ", 1 / observation_sd^2, ") }\n",
    .jags_ssvs_block(list(inclusion_prob = 0.5, slab_ratio = 100,
                          eta_prior_sd = BCNMA_DEFAULT_ETA_PRIOR_SD)), "}\n")
  connection <- textConnection(model_code)
  on.exit(close(connection))
  model <- rjags::jags.model(connection, data = list(y = y, Nint = length(y)),
                             inits = .add_eta_inits(.build_chain_inits(seed, 3)), n.chains = 3,
                             n.adapt = 1000, quiet = TRUE)
  stats::update(model, 1000, progress.bar = "none")
  rjags::coda.samples(model, "eta", 5000, progress.bar = "none")
}

# Exact posterior quantiles of eta for y[m] ~ N(gamma[m], observation_sd^2)
exact_eta <- function(y, observation_sd, probs = c(0.5, 0.025, 0.975)) {
  eta <- exp(seq(log(1e-6), log(0.3), length.out = 4000))
  log_density <- vapply(eta, function(value) {
    sum(log(0.5 * stats::dnorm(y, 0, sqrt(observation_sd^2 + value^2)) +
              0.5 * stats::dnorm(y, 0, sqrt(observation_sd^2 + 100 * value^2))))
  }, numeric(1)) + stats::dnorm(eta, 0, BCNMA_DEFAULT_ETA_PRIOR_SD, log = TRUE) + log(eta)
  weight <- exp(log_density - max(log_density))
  stats::approx(cumsum(weight) / sum(weight), eta, probs, ties = "ordered")$y
}

test_that("the product form of eta is the half-normal prior", {
  radius <- sqrt(stats::qchisq((seq_len(4000) - 0.5) / 4000, df = 3))
  for (point in c(0.1, 0.6745, 2)) {
    # P(radius * U <= point), U ~ U(0, 1)
    expect_equal(mean(pmin(1, point / radius)), 2 * stats::pnorm(point) - 1, tolerance = 1e-3)
  }
})

test_that("eta: 66 uninformed pairs return the prior, informed pairs the exact posterior", {
  skip_if_not_installed("rjags")
  set.seed(9)
  informed <- c(1, -0.5, stats::rnorm(8, 0, 0.1))
  cases <- list(list(y = rep(0, 66), sd = 100), list(y = informed, sd = 0.02))
  for (case in cases) {
    exact <- exact_eta(case$y, case$sd)
    draws <- run_ssvs_block(case$y, case$sd, seed = 3)
    # MCSE of a chain median is about 6% of eta (n.eff >= 200 per chain)
    chain_medians <- vapply(draws, stats::median, numeric(1))
    expect_lt(max(abs(log(chain_medians / exact[1]))), 0.3)
    pooled <- stats::quantile(unlist(draws), c(0.5, 0.975), names = FALSE)
    expect_lt(max(abs(log(pooled / exact[c(1, 3)]))), 0.15)
  }
  expect_equal(exact_eta(rep(0, 66), 100), PRIOR_ETA, tolerance = 0.02)
})

test_that("a fit with 66 uninformed pairs keeps eta at its prior", {
  skip_if_not_installed("rjags")
  skip_if_not_installed("MCMCvis")
  components <- LETTERS[1:12]
  treatments <- c(components, utils::combn(components, 2, paste, collapse = "+"))
  uninformative <- data.frame(study = rep(seq_along(treatments), each = 2),
                              treat = as.vector(rbind("P", treatments)), r = c(0, 1, 1, 0), n = 1)
  fit <- quietly_fit(bcnma_bin(uninformative, study, treat, r, n, components = components,
                               inactive = "P", n.chains = 2, n.adapt = 500, n.burnin = 500,
                               n.iter = 2500, seed = 1, quiet = TRUE))
  chain_medians <- tapply(fit$samps_ssvs$eta, rep(1:2, each = 2500), stats::median)
  expect_lt(max(abs(log(chain_medians / PRIOR_ETA[1]))), 0.5)
  expect_gt(stats::quantile(fit$samps_ssvs$eta, 0.975), 0.8 * PRIOR_ETA[3])
})

test_that("an indicator shared by four steps switches and matches the exact probability", {
  skip_if_not_installed("rjags")
  priors <- data.frame(precision = 4, truncation = "", selection_group = rep(1L, 4),
                       inclusion_prob = 0.5, slab_sd = 0.5, spike_sd = 0.01)
  # y[l] ~ N(beta[l], 0.3^2), y = 0.3: the marginal likelihoods are normal
  log_odds <- 4 * (stats::dnorm(0.3, 0, sqrt(0.3^2 + 0.5^2), log = TRUE) -
                     stats::dnorm(0.3, 0, sqrt(0.3^2 + 0.01^2), log = TRUE))
  connection <- textConnection(paste0(
    "model {\n  for (l in 1:4) { y[l] ~ dnorm(beta[l], ", 1 / 0.3^2, ") }\n",
    .jags_modifier_block(priors, "additive"), "}\n"))
  on.exit(close(connection))
  model <- rjags::jags.model(connection, data = list(y = rep(0.3, 4)),
                             inits = .build_chain_inits(1, 2), n.chains = 2, n.adapt = 500,
                             quiet = TRUE)
  draws <- rjags::coda.samples(model, "IndM", 5000, progress.bar = "none")
  # P = 0.234, n.eff > 3000: MCSE < 0.008
  expect_equal(mean(unlist(draws)), stats::plogis(log_odds), tolerance = 0.03 / 0.234)
})

test_that("no interaction is presented as selected without convergence", {
  components <- c("A", "B")
  fake_fit <- function(eta_rhat, ind_n_eff = 4000) {
    posterior <- data.frame(Rhat = c(1, 1, eta_rhat, 1), n.eff = c(4000, 4000, 4000, ind_n_eff),
                            row.names = c("d[1]", "gamma[1]", "eta", "Ind[1]"))
    status <- data.frame(status = BCNMA_INTERACTION_STATUS[["estimable"]], alias_set = NA_integer_)
    list(components = components, n_components = 2, Ninter = 1, sm = "OR",
         interaction_inclusion_prob = 0.9, interaction_effects = 0.5,
         interaction_inclusion_mcse = 0.01,
         identifiability = list(interaction_status = status, main_status = data.frame(),
                                alias_sets = list(), ssvs_pairs = 1L, design_rank = 3,
                                n_design_columns = 3),
         convergence = list(ssvs = .convergence_by_group(posterior)))
  }
  expect_output(.print_selected_interactions(fake_fit(1.01)), "A - B")
  for (bad_fit in list(fake_fit(1.6), fake_fit(1.01, ind_n_eff = 20))) {
    printed <- paste(capture.output(.print_selected_interactions(bad_fit)), collapse = "\n")
    expect_match(printed, "NOT converged")
    expect_no_match(printed, "A - B")
    expect_warning(interaction_table <- summarise_interactions(bad_fit), "has not converged")
    expect_true(is.na(interaction_table$selected))
  }
  selection <- data.frame(modifier = "x", component = "A", prior_prob = 0.5, posterior_prob = 0.9,
                          mcse = 0.1, bayes_factor = 9, bayes_factor_bound = "")
  bad_groups <- data.frame(group = "IndM", max_rhat = 2, min_n_eff = 5)
  expect_output(.print_modifier_selection(selection, bad_groups), "NOT converged")
})

test_that("a constant indicator is not a convergence failure, a stuck one is", {
  posterior <- data.frame(Rhat = c(NaN, Inf), n.eff = c(0, 0), row.names = c("Ind[1]", "IndM[1]"))
  convergence <- .convergence_by_group(posterior)
  expect_length(.convergence_problems(convergence, "Ind"), 0)
  expect_match(.convergence_problems(convergence, "IndM")[1], "Rhat")
})
