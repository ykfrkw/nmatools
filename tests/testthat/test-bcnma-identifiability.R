# © 2026 Yuki Furukawa. All rights reserved.
# Author: Yuki Furukawa
# Date: 2026-10-28
#
# File description:
# Purpose: identifiability of main effects and interactions from
#          within-study contrasts (review item R7), on a toy network built
#          so that every interaction status occurs, and on the bundled CBT-I
#          example (17 components: design rank 121 of 153).
# Inputs:  toy network below; inst/extdata/bcnma/data_CBTICNMA.csv
# Outputs: none (testthat expectations)
# Depends: rjags + MCMCvis for the fitting test (skipped otherwise)

TOY_COMPONENTS <- c("A", "B", "C", "D")
# Contrasts: S1 B + AB; S2 C + BC; S3 A + AC; S4 A - D; S5 B + BC + BD (CD in
# both arms). Five independent rows for eight columns: no column is needed
# for rank 5, so every effect is aliased. S3 and S4 involve only A, D, AC, the
# others only B, C, AB, BC, BD: two alias sets. AD never co-occurs.
toy_network <- data.frame(
  study = rep(c("S1", "S2", "S3", "S4", "S5"), each = 2),
  treat = c("A", "A+B", "B", "B+C", "C", "A+C", "D", "A", "C+D", "B+C+D"),
  r = c(10, 14, 12, 15, 9, 13, 11, 12, 10, 16), n = 50,
  stringsAsFactors = FALSE
)

test_that("interaction statuses on the toy network", {
  prep <- .bcnma_bin_prepare_data(toy_network, "study", "treat", "r", "n", TOY_COMPONENTS)
  identifiability <- .classify_identifiability(prep, candidate_pairs = 1:6)
  status <- stats::setNames(identifiability$interaction_status$status,
                            identifiability$interaction_status$component_pair)
  expect_equal(unname(status[c("A - B", "A - C", "A - D", "B - C", "B - D", "C - D")]),
               unname(BCNMA_INTERACTION_STATUS[c("aliased", "aliased", "never_copresent",
                                                 "aliased", "aliased", "zero_contrast")]))
  expect_equal(identifiability$ssvs_pairs, c(1L, 2L, 4L, 5L))   # aliased pairs stay modelled
  expect_equal(identifiability$alias_sets,
               list(c("A", "D", "A - C"), c("B", "C", "A - B", "B - C", "B - D")))
  expect_equal(identifiability$main_rank, 4)
  expect_equal(identifiability$design_rank, 5)
  warnings <- testthat::capture_warnings(.check_identifiability(prep, 1:6, "ssvs"))
  expect_length(warnings, 2)
  expect_match(warnings[1], "4 of 6 candidate interactions are not separately estimable")
  expect_match(warnings[2], "2 of 6 candidate interactions are fixed to gamma = 0")
  expect_silent(.check_identifiability(prep, 1:6, "none"))
})

test_that("non-identifiable main effects are an error naming them", {
  aliased_rows <- small_bin_data[small_bin_data$study != "S4", ]   # A, B only via B - A
  prep <- .bcnma_bin_prepare_data(aliased_rows, "study", "treat", "r", "n", SIM_COMPONENTS)
  expect_error(.classify_identifiability(prep, integer(0)), "aliased.*B")
  constant_d <- transform(toy_network, treat = paste0(treat, "+E"))
  prep <- .bcnma_bin_prepare_data(constant_d, "study", "treat", "r", "n",
                                  c(TOY_COMPONENTS, "E"))
  expect_error(.classify_identifiability(prep, integer(0)), "no within-study contrast.*: E")
})

test_that("the CBT-I example has design rank 121 of 153", {
  raw_data <- utils::read.csv(system.file("extdata", "bcnma", "data_CBTICNMA.csv",
                                          package = "nmatools"))
  names(raw_data)[1] <- "study"
  components <- c("se", "sd", "cr", "th", "cw", "sr", "sc", "re", "pi",
                  "w", "ns", "he", "tg", "ind", "gp", "ff", "ae")
  expect_message(prep <- .bcnma_bin_prepare_data(
    raw_data, "study", "treatment_component", "r", "n", components, inactive = "dt"),
    "Rybarczyk2005, Vitiello2013")   # imputed, non-integer counts
  identifiability <- .classify_identifiability(prep, seq_len(136))
  expect_equal(identifiability$main_rank, 17)
  expect_equal(identifiability$design_rank, 121)
  expect_equal(identifiability$n_design_columns, 153)
  status_counts <- table(identifiability$interaction_status$status)
  expect_equal(status_counts[[BCNMA_INTERACTION_STATUS[["never_copresent"]]]], 4)
  expect_equal(status_counts[[BCNMA_INTERACTION_STATUS[["aliased"]]]], 61)
  expect_equal(status_counts[[BCNMA_INTERACTION_STATUS[["estimable"]]]], 71)
  expect_length(identifiability$ssvs_pairs, 132)
})

test_that("fixed interactions are stored, absent from SSVS and never selected", {
  skip_if_not_installed("rjags")
  skip_if_not_installed("MCMCvis")
  # S6-S8 identify A, B and A-B, hence D (S4) and A-C (S3); C, B-C and B-D
  # occur only in S2 (C + BC) and S5 (BC + BD) and stay aliased
  extended_network <- rbind(toy_network, data.frame(
    study = rep(c("S6", "S7", "S8"), each = 2), treat = c("P", "A", "P", "B", "P", "A+B"),
    r = c(10, 14, 10, 13, 10, 20), n = 50))
  fit <- quietly_fit(bcnma_bin(
    extended_network, study, treat, r, n, components = TOY_COMPONENTS, inactive = "P",
    interactions = "ssvs", n.chains = 1, n.adapt = 500, n.burnin = 500, n.iter = 3000,
    seed = 1, quiet = TRUE))
  expect_equal(fit$identifiability$ssvs_pairs, c(1L, 2L, 4L, 5L))
  expect_true(all(c("gamma[1]", "gamma[5]") %in% names(fit$samps_ssvs)))
  expect_false("gamma[3]" %in% names(fit$samps_ssvs))
  # one chain has no Rhat: set the convergence table to a converged one
  fit$convergence$ssvs <- transform(fit$convergence$ssvs, max_rhat = 1, min_n_eff = 1000)
  interaction_table <- summarise_interactions(fit, threshold = 0)
  expect_setequal(interaction_table$component_pair[interaction_table$selected],
                  c("A - B", "A - C"))
  expect_true(all(is.na(interaction_table$alias_set) ==
                    !grepl("aliased", interaction_table$status)))
  expect_output(print(fit), "Not separately estimable \\(aliased\\)")
})

# A, B, C and A+B+C vs P (4 trials each): the data identify only the sum of
# the three interactions. Reference posterior of the SSVS model: grid over
# tau and eta, sum over the 8 indicator patterns, effects integrated
# analytically.
ALIAS_COMPONENTS <- c("A", "B", "C")
alias_network <- data.frame(
  study = rep(1:16, each = 2), treat = as.vector(rbind("P", rep(c("A", "B", "C", "A+B+C"), 4))),
  mean = as.vector(rbind(0, rep(c(0.3, 0.3, 0.3, 1.7), 4))), sd = 1, n = 400,
  stringsAsFactors = FALSE)
EXACT_AB  <- c(0.820, 0.348, 1.560)   # median, 2.5%, 97.5% (SMD)
EXACT_ABC <- c(1.678, 1.484, 1.841)

test_that("identifiability does not depend on the component order", {
  for (component_order in list(ALIAS_COMPONENTS, rev(ALIAS_COMPONENTS))) {
    prep <- .bcnma_cont_prepare_data(alias_network, "study", "treat", "mean", "sd", "n",
                                     component_order, "+", "SMD", "within", "P")
    identifiability <- .classify_identifiability(prep, 1:3)
    expect_equal(unique(identifiability$interaction_status$status),
                 BCNMA_INTERACTION_STATUS[["aliased"]])
    expect_length(identifiability$ssvs_pairs, 3)
    expect_length(identifiability$alias_sets, 1)
    expect_true(all(is.na(identifiability$main_status$alias_set)))   # A, B, C observed alone
  }
})

test_that("compare_combinations is exact for every component order and flags aliasing", {
  skip_if_not_installed("rjags")
  skip_if_not_installed("MCMCvis")
  for (component_order in list(ALIAS_COMPONENTS, rev(ALIAS_COMPONENTS))) {
    fit <- quietly_fit(bcnma_cont(
      alias_network, study, treat, mean, sd, n, components = component_order, inactive = "P",
      n.chains = 2, n.adapt = 1000, n.burnin = 1000, n.iter = 15000, seed = 1, quiet = TRUE))
    expect_output(partial <- compare_combinations(fit, c("A", "B")),
                  "NOT determined by the data alone")
    printed <- capture.output(full <- compare_combinations(fit, ALIAS_COMPONENTS))
    expect_false(any(grepl("NOT determined", printed)))
    expect_true(partial$depends_on_aliased)
    expect_false(full$depends_on_aliased)
    # n.eff > 400, posterior SD 0.33 and 0.09: MCSE of the medians < 0.02 and 0.006
    estimates <- function(result) unname(result$estimate[c(2, 1, 3)])
    expect_lt(max(abs(estimates(partial) - EXACT_AB) / c(0.08, 0.1, 0.2)), 1)
    expect_lt(max(abs(estimates(full) - EXACT_ABC)), 0.06)
  }
})
