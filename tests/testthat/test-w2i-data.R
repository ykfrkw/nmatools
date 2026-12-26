# The bundled W2I data must reproduce the published results (Furukawa et al. 2024,
# doi:10.1111/pcn.13730). The publication used the DerSimonian-Laird estimator.

refit_dl <- function(outcome) {
  net <- build_w2i_netmeta(outcome)
  net <- netmeta::netmeta(TE, seTE, treat1, treat2, studlab, data = net$data, sm = "OR",
                          common = FALSE, method.tau = "DL")
  pick <- function(part) exp(net[[part]]["CBT-I", "Pharmacotherapy"])
  c(k = net$k, or = pick("TE.random"), lower = pick("lower.random"),
    upper = pick("upper.random"))
}

test_that("the bundled data reproduce the published odds ratios", {
  # The publication reports 1.58 for remission at post-treatment; its archived data give
  # 1.59, hence the tolerance.
  published <- list(
    remission_lt = c(9, 1.82, 1.15, 2.87),
    dropout_lt   = c(8, 0.42, 0.26, 0.66),
    remission_pt = c(13, 1.58, 1.07, 2.35),
    dropout_pt   = c(8, 0.47, 0.27, 0.83)
  )
  for (outcome in names(published)) {
    difference <- abs(refit_dl(outcome) - published[[outcome]])
    expect_true(all(difference < 0.015), info = outcome)
  }
})

test_that("the CSV and the lazy data are the same", {
  expect_equal(load_w2i(), w2i_trials)
})

test_that("both W2I datasets agree on the arms they share", {
  shared <- merge(load_w2i(), load_w2i("post_treatment"), by = c("id", "t"))
  expect_equal(nrow(shared), nrow(load_w2i()))
  expect_equal(shared$n.x, shared$n.y)
  expect_equal(shared$r_pt.x, shared$r_pt.y)
})

test_that("the bundled CINeMA report holds the published ratings", {
  report <- read.csv(w2i_cinema_path(), check.names = FALSE)
  expect_equal(report$Comparison, c("CBT-I:Combination", "CBT-I:Pharmacotherapy",
                                    "Combination:Pharmacotherapy"))
  expect_equal(report$`Confidence rating`, c("Moderate", "High", "Moderate"))
  expect_equal(report$Heterogeneity, c("No concerns", "Some concerns", "No concerns"))
  expect_equal(report$`Reason(s) for downgrading`,
               c('["Imprecision"]', "[]", '["Within-study bias","Imprecision"]'))
})
