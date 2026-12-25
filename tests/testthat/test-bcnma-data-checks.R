# © 2026 Yuki Furukawa. All rights reserved.
# Author: Yuki Furukawa
# Date: 2026-10-28
#
# File description:
# Purpose: input checks of the arm-level data: unknown treatment tokens
#          and the `inactive` argument (review item R8), single-arm studies
#          (R16), the deprecated lasso names (R9), counts, column classes,
#          missing values, duplicate arms, and the log-t prior on tau^2.
# Inputs:  small_bin_data (helper-bcnma-data.R)
# Outputs: none (testthat expectations)
# Depends: rjags for the log-t prior test (skipped otherwise)

with_placebo <- rbind(
  small_bin_data,
  data.frame(study = c("S5", "S5"), treat = c("placebo", "A+placebo"), r = c(8, 13), n = 50,
             level = NA, stringsAsFactors = FALSE)
)

test_that("unknown treatment tokens are an error listing them", {
  expect_error(.bcnma_bin_prepare_data(with_placebo, "study", "treat", "r", "n",
                                       SIM_COMPONENTS),
               "neither 'components' nor 'inactive': placebo")
})

test_that("inactive tokens are accepted and mean no active component", {
  prep <- .bcnma_bin_prepare_data(with_placebo, "study", "treat", "r", "n",
                                  SIM_COMPONENTS, inactive = "placebo")
  placebo_study <- match("S5", prep$studies)
  expect_equal(prep$x_arm[placebo_study, 1, ], c(0, 0, 0))
  expect_equal(prep$x_arm[placebo_study, 2, ], c(1, 0, 0))
  expect_error(.bcnma_bin_prepare_data(with_placebo, "study", "treat", "r", "n",
                                       SIM_COMPONENTS, inactive = c("placebo", "A")),
               "both 'components' and 'inactive': A")
})

test_that("single-arm studies are an error naming them (R16)", {
  single_arm <- rbind(small_bin_data, data.frame(study = "S9", treat = "A", r = 3, n = 20,
                                                 level = NA, stringsAsFactors = FALSE))
  expect_error(.bcnma_bin_prepare_data(single_arm, "study", "treat", "r", "n", SIM_COMPONENTS),
               "at least 2 arms.*: S9")
})

test_that("deprecated lasso names map to SSVS with a one-time message (R9)", {
  rm(list = ls(.bcnma_deprecations_shown), envir = .bcnma_deprecations_shown)
  expect_message(expect_equal(.normalise_interactions("lasso"), "ssvs"), "deprecated")
  expect_silent(.normalise_interactions("lasso"))
  expect_message(expect_equal(.normalise_interactions("lasso_informative"),
                              "ssvs_informative"), "deprecated")
  expect_equal(.normalise_interactions("none"), "none")
  expect_message(expect_equal(.resolve_inclusion_prob(0.5, lasso_prob = 0.8), 0.8),
                 "inclusion_prob")
  expect_error(.resolve_inclusion_prob(1.5, NULL), "strictly between 0 and 1")
  expect_message(expect_equal(.normalise_model_name("lasso"), "ssvs"), "deprecated")
})

prepare_cont <- function(data) {
  .bcnma_cont_prepare_data(data, "study", "treat", "mean", "sd", "n", SIM_COMPONENTS, "+",
                           "MD", "within")
}

test_that("counts are rounded, not truncated, and imputed counts are named", {
  products <- transform(small_bin_data, r = r + 0.29 * 100 - 29)   # e.g. 11.999999999999996
  products$r[1] <- 0.29 * 100
  expect_lt(products$r[1], 29)
  expect_silent(prep <- prepare_small_bin(products))
  expect_equal(prep$outcome$r[match("S2", prep$studies), 1], 29)
  imputed <- small_bin_data
  imputed$r[2] <- 12.7   # S1
  expect_message(prep <- prepare_small_bin(imputed), "'r': 1 non-integer count.*in S1")
  expect_equal(prep$outcome$r[match("S1", prep$studies), 1], 13)
})

test_that("factor and text columns are read by their labels", {
  as_factor <- transform(small_bin_data, r = factor(r), n = as.character(n))
  expect_equal(prepare_small_bin(as_factor)$outcome$r, prepare_small_bin()$outcome$r)
  expect_equal(prepare_small_bin(as_factor)$outcome$n, prepare_small_bin()$outcome$n)
  cont_factor <- transform(small_cont_data, mean = factor(mean), sd = factor(sd))
  expect_equal(prepare_cont(cont_factor)$sigma_pooled, prepare_cont(small_cont_data)$sigma_pooled)
  bad_text <- transform(small_bin_data, r = c("12*", r[-1]))
  expect_error(prepare_small_bin(bad_text), "'r' has values that are not numbers: 12\\*")
})

test_that("missing study ids and impossible counts are errors", {
  for (missing_id in c(NA, "", " ")) {
    expect_error(prepare_small_bin(transform(small_bin_data, study = c(missing_id, study[-1]))),
                 "Missing study id in row\\(s\\) of 'data': 1")
  }
  expect_error(prepare_small_bin(transform(small_bin_data, r = c(51, r[-1]))),
               "0 <= events <= n.*S2")
  expect_error(prepare_small_bin(transform(small_bin_data, n = c(NA, n[-1]))), "n > 0.*S2")
})

test_that("arms without an outcome are dropped and the other arms kept", {
  three_arms <- rbind(small_bin_data, data.frame(study = "S1", treat = "A+B", r = 20, n = 50,
                                                 level = NA))
  three_arms$r[2] <- NA   # S1 arm 1 (A)
  expect_warning(prep <- prepare_small_bin(three_arms), "1 arm.*other arms.*kept: S1")
  study_row <- match("S1", prep$studies)
  expect_equal(prep$n_arms[study_row], 2)
  expect_equal(prep$outcome$r[study_row, 1:2], c(14, 20))
  expect_equal(prep$x_arm[study_row, 1, ], c(0, 1, 1))   # B+C is arm 1 now
  two_arms <- transform(small_bin_data, r = c(NA, r[-1]))
  expect_warning(prep <- prepare_small_bin(two_arms), "Studies dropped .*: S2")
  expect_false("S2" %in% prep$studies)
  expect_error(prepare_small_bin(transform(small_bin_data, r = NA_real_)), "No study has")
})

test_that("a missing arm-1 mean does not delete the other arms (MD)", {
  three_arms <- rbind(small_cont_data, data.frame(study = "S1", treat = "A+B", mean = -3.5,
                                                  sd = 4, n = 50, level = NA))
  three_arms$mean[2] <- NA
  expect_warning(prep <- prepare_cont(three_arms), "kept: S1")
  study_row <- match("S1", prep$studies)
  expect_equal(prep$n_arms[study_row], 2)
  expect_equal(prep$outcome$y[study_row, 1:2], c(0, -3.5 - -3.9))
})

test_that("covariates and doses stay aligned with the rows after an arm is dropped", {
  missing_first <- transform(small_bin_data, r = c(NA, r[-1]))
  prep <- suppressWarnings(prepare_small_bin(missing_first, values = dose_values))
  expect_equal(prep$x_arm[match("S1", prep$studies), 2, ], c(0, 1, 4))
  expect_equal(prep$x_arm[match("S3", prep$studies), 2, ], c(0, 1, 7))
})

test_that("the same treatment twice in a study gives a warning naming it", {
  duplicated_arm <- rbind(small_bin_data, transform(small_bin_data[5, ], treat = "C+B"))
  expect_warning(prepare_small_bin(duplicated_arm), "more than once in study: S1")
  expect_silent(prepare_small_bin())
})

test_that("the log-t prior on tau^2 is parsed and has the requested quantiles", {
  spec <- .tau_prior_spec(list(family = "log_t_tau2", location = -3, scale = 1.5, df = 5),
                          default_prior = NULL)
  expect_match(spec$label, "Student-t\\(location -3, scale 1.5, df 5\\) on log\\(tau2\\)")
  expect_error(.tau_prior_spec(list(family = "log_t_tau2", location = -3, df = 5), NULL),
               "one scale > 0")
  skip_if_not_installed("rjags")
  connection <- textConnection(paste0("model {\n", .jags_heterogeneity_block(spec), "}\n"))
  on.exit(close(connection))
  model <- rjags::jags.model(connection, inits = .build_chain_inits(1, 1), quiet = TRUE)
  draws <- rjags::coda.samples(model, c("tau", "tau2"), 20000, progress.bar = "none")[[1]]
  # n.eff ~ 20000: MCSE of these quantiles of log(tau2) < 0.05
  expect_lt(max(abs(stats::quantile(log(draws[, "tau2"]), c(0.1, 0.5, 0.9)) -
                      (-3 + 1.5 * stats::qt(c(0.1, 0.5, 0.9), 5)))), 0.12)
  expect_equal(as.numeric(draws[, "tau"])^2, as.numeric(draws[, "tau2"]))
})
