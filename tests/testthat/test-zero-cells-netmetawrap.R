# netmetawrap() with multi-arm studies in which two arms have no events (zero_cells.R).

make_dropout_arms <- function() {
  trials <- load_w2i()
  data.frame(studlab = trials$id, treatment = trials$t, n = trials$n,
             event = trials$n_dropout)
}

event_free_studies <- data.frame(
  studlab   = c("Two", "Two", "Three", "Three", "Three"),
  treatment = c("CBT-I", "Pharmacotherapy", "CBT-I", "Combination", "Pharmacotherapy"),
  n = 20, event = 0
)

fit_inverse_variance <- function(arms, sm) {
  suppressWarnings(.call_netmetabin(
    .make_binary_pairwise(arms, sm), .default_iv_args(sm, "Pharmacotherapy", "desirable")
  ))
}

test_that("a study with two event-free arms is analysed as netmeta() does", {
  arms <- make_dropout_arms()
  for (sm in c("OR", "RR")) {
    fit <- fit_inverse_variance(arms, sm)
    contrasts <- meta::pairwise(treat = treatment, event = event, n = n, studlab = studlab,
                                data = arms, sm = sm, allstudies = TRUE)
    direct <- netmeta::netmeta(contrasts, common = FALSE, method.tau = "REML",
                               reference.group = "Pharmacotherapy")
    expect_equal(fit$k, 9L)
    expect_equal(fit$tau, direct$tau, tolerance = 1e-6)
    expect_equal(fit$TE.random, direct$TE.random, tolerance = 1e-6)
    expect_equal(fit$seTE.random, direct$seTE.random, tolerance = 1e-6)
  }
})

test_that("studies without any event stay out and do not change the estimates", {
  arms <- make_dropout_arms()
  for (sm in c("OR", "RR")) {
    fit <- fit_inverse_variance(rbind(arms, event_free_studies), sm)
    expect_false(any(c("Two", "Three") %in% fit$studlab))
    expect_equal(fit$TE.random, fit_inverse_variance(arms, sm)$TE.random)
  }
  # A risk difference can be estimated without events, so they stay in.
  risk_difference <- fit_inverse_variance(rbind(arms, event_free_studies), "RD")
  expect_true(all(c("Two", "Three") %in% risk_difference$studlab))
})

test_that("data without such studies are passed on unchanged", {
  arms <- make_dropout_arms()
  arms <- rbind(arms[arms$studlab != "Vallieres2005", ], event_free_studies)
  args <- .default_iv_args("OR", "Pharmacotherapy", "desirable")
  contrasts <- .make_binary_pairwise(arms, "OR")
  plain <- meta::pairwise(data = arms, studlab = studlab, treat = treatment, n = n,
                          event = event, sm = "OR", common = FALSE, random = TRUE)
  expect_equal(as.data.frame(contrasts), as.data.frame(plain))
  complete <- .complete_multiarm_studies(contrasts, args)
  expect_identical(complete$df_pw, contrasts)
  expect_identical(complete$args, args)
})

test_that("netmetawrap() completes for the W2I dropout data", {
  path <- withr::local_tempdir()
  for (rare_events in c("never", "always")) {
    outcome <- paste0("dropout_", rare_events)
    suppressMessages(suppressWarnings(netmetawrap(
      data = load_w2i(), studlab = "id", treat = "t", outcome = outcome, n = "n",
      event = "n_dropout", sm = "OR", reference.group = "Pharmacotherapy",
      small.values = "desirable", path = path, rare_events = rare_events
    )))
    fit <- readRDS(file.path(path, outcome, paste0("netmeta_", outcome, ".rds")))
    expect_true("Vallieres2005" %in% fit$studlab)
  }
  note <- readLines(file.path(path, "dropout_never", "zero_cells_dropout_never.txt"))
  expect_match(paste(note, collapse = " "), "Vallieres2005")
  sensitivity <- readRDS(file.path(path, "dropout_always",
                                   "sensitivity_iv_re_dropout_always.rds"))
  expect_true("Vallieres2005" %in% sensitivity$studlab)
})
