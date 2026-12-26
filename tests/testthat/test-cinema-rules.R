# Tests for the statistical rules behind the CINeMA screen of cinema():
# the network fit (_network_fit.R), the zone rules (_cinema_zones.R), and the
# domain functions of module_B_cinema.R that use them.

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
rules <- new.env(parent = globalenv())
load_rules <- function() {
  for (package in c("shiny", "dplyr", "netmeta", "metafor")) skip_if_not_installed(package)
  suppressPackageStartupMessages(library(dplyr))
  for (file in c("utils.R", "_robmen_nmr_multiarm.R", "_network_fit.R", "_cinema_zones.R",
                 "_d1_sens_judge.R", "_export_helpers.R", "_evidence.R", "module_B_cinema.R")) {
    suppressMessages(source(file.path(app_dir, "modules", file), local = rules, encoding = "UTF-8"))
  }
}

# The bundled W2I network has three-arm trials.
make_w2i_rows <- function(sm = "OR") {
  dat <- load_w2i()
  pw <- meta::pairwise(treat = t, event = r, n = n, studlab = id, data = dat, sm = sm)
  data.frame(studlab = pw$studlab, t1 = pw$treat1, t2 = pw$treat2, y = pw$TE, se = pw$seTE,
             n1 = pw$n1, n2 = pw$n2, event1 = pw$event1, event2 = pw$event2, incr = pw$incr1,
             rob = rep_len(c("low", "high", "some concerns"), nrow(pw)))
}
fit_w2i <- function(rows, reference = "CBT-I", model = "random") {
  rules$fit_network(rows, reference, "OR", model, "REML")
}
drop_arms <- function(rows) rows[c("studlab", "t1", "t2", "y", "se", "rob")]

test_that("tau^2 accounts for multi-arm studies, whatever the reference and the input", {
  load_rules()
  rows <- make_w2i_rows()
  expected <- 0.102132
  for (reference in unique(rows$t1)) {
    expect_equal(fit_w2i(rows, reference)$tau^2, expected, tolerance = 1e-4)
    expect_equal(fit_w2i(drop_arms(rows), reference)$tau^2, expected, tolerance = 1e-4)
  }
  # Estimates are those of netmeta() on the pairwise object itself.
  pw <- meta::pairwise(treat = t, event = r, n = n, studlab = id, data = load_w2i(), sm = "OR")
  direct <- netmeta::netmeta(pw, reference.group = "CBT-I", method.tau = "REML", common = FALSE)
  for (net in list(fit_w2i(rows), fit_w2i(drop_arms(rows)))) {
    expect_equal(net$lower.random, direct$lower.random, tolerance = 1e-4)
    expect_equal(net$upper.predict, direct$upper.predict, tolerance = 1e-4)
  }
})

test_that("arm data with zero cells and continuous outcomes give netmeta's own tau^2", {
  load_rules()
  arms <- load_w2i()
  arms$r[1] <- 0
  for (sm in c("OR", "RR")) {
    pw <- meta::pairwise(treat = t, event = r, n = n, studlab = id, data = arms, sm = sm)
    rows <- data.frame(studlab = pw$studlab, t1 = pw$treat1, t2 = pw$treat2, y = pw$TE,
                       se = pw$seTE, n1 = pw$n1, n2 = pw$n2, event1 = pw$event1,
                       event2 = pw$event2, incr = pw$incr1)
    direct <- netmeta::netmeta(pw, reference.group = "CBT-I", method.tau = "REML")
    expect_equal(rules$fit_network(rows, "CBT-I", sm, "random", "REML")$tau, direct$tau)
  }
  arms$mean <- arms$r / arms$n * 10 + seq_len(nrow(arms)) %% 3
  arms$sd <- 4
  for (sm in c("MD", "SMD")) {
    pw <- meta::pairwise(treat = t, mean = mean, sd = sd, n = n, studlab = id, data = arms, sm = sm)
    rows <- data.frame(studlab = pw$studlab, t1 = pw$treat1, t2 = pw$treat2, y = pw$TE,
                       se = pw$seTE, n1 = pw$n1, n2 = pw$n2, mean1 = pw$mean1,
                       mean2 = pw$mean2, sd1 = pw$sd1, sd2 = pw$sd2)
    direct <- netmeta::netmeta(pw, reference.group = "CBT-I", method.tau = "REML")
    expect_equal(rules$fit_network(rows, "CBT-I", sm, "random", "REML")$tau, direct$tau)
    contrasts <- rules$fit_network(drop_arms(transform(rows, rob = "low")), "CBT-I", sm,
                                   "random", "REML")
    expect_equal(contrasts$tau, direct$tau, tolerance = if (sm == "MD") 1e-4 else 0.05)
  }
})

test_that("the arm data stay with every fitted network and do not change the estimates", {
  load_rules()
  rows <- make_w2i_rows()
  two_arm <- rows[ave(seq_along(rows$studlab), rows$studlab, FUN = length) == 1, ]
  # Pairs in reverse order, rows shuffled: netmeta() turns these pairs round.
  turned <- two_arm[rev(seq_len(nrow(two_arm))), ]
  turned[c("t1", "t2", "event1", "event2", "n1", "n2")] <-
    turned[c("t2", "t1", "event2", "event1", "n2", "n1")]
  turned$y <- -turned$y
  bundled <- load_w2i()
  for (case in list(list(rows, "DL"), list(rows, "REML"), list(two_arm, "REML"),
                    list(two_arm, "DL"), list(turned, "REML"))) {
    data <- case[[1]]
    net <- rules$fit_network(data, "CBT-I", "OR", "random", case[[2]])
    arms <- nma_arm_table(net)
    known <- bundled[match(paste(arms$studlab, arms$treat), paste(bundled$id, bundled$t)), ]
    expect_setequal(arms$studlab, data$studlab)
    expect_equal(arms$event, as.numeric(known$r))
    expect_equal(arms$n, as.numeric(known$n))
  }
  plain <- rules$fit_network(drop_arms(two_arm), "CBT-I", "OR", "random", "REML")
  with_arms <- rules$fit_network(two_arm, "CBT-I", "OR", "random", "REML")
  for (part in c("TE.random", "lower.random", "upper.random", "lower.predict", "tau")) {
    expect_identical(with_arms[[part]], plain[[part]])
  }
  # Contrasts without arm data, or with some arms unknown.
  expect_true(all(is.na(nma_arm_table(plain)$event)))
  two_arm$event1[1] <- NA
  partly <- nma_arm_table(rules$fit_network(two_arm, "CBT-I", "OR", "random", "REML"))
  expect_equal(sum(is.na(partly$event)), 1)
})

test_that("the pooled SD of a mean difference is known without multi-arm studies", {
  load_rules()
  rows <- data.frame(studlab = c("s1", "s2", "s3"), t1 = c("A", "A", "B"), t2 = c("B", "C", "C"),
                     y = c(1, 2, 1.2), se = 4 * sqrt(2 / 50), n1 = 50, n2 = 50)
  net <- rules$fit_network(rows, "A", "MD", "random", "REML")
  expect_equal(.estimate_pooled_sd(net), 4)
})

test_that("Imprecision counts no effect and the important effect the other way", {
  load_rules()
  judge <- rules$judge_imprecision
  delta <- 0.2
  expect_equal(judge(0.5, 0.3, 0.7, delta), "No concerns")
  # Crossing the line on the estimate's own side is not a concern.
  expect_equal(judge(0.3, 0.1, 0.5, delta), "No concerns")
  expect_equal(judge(-0.3, -0.5, -0.1, delta), "No concerns")
  expect_equal(judge(0.3, -0.1, 0.7, delta), "Some concerns")
  expect_equal(judge(0.3, -0.3, 0.9, delta), "Major concerns")
  expect_equal(judge(0.05, -0.1, 0.19, delta), "No concerns")
  expect_equal(judge(0, -0.5, 0.5, delta), "Major concerns")
  expect_equal(judge(0.3, NA, 0.9, delta), "Not assessed")
  # A ratio below 1 describes the same range as its inverse.
  for (ci in list(c(0.3, -0.1, 0.7), c(0.3, -0.3, 0.9), c(-0.3, -0.5, -0.1))) {
    expect_equal(judge(ci[1], ci[2], ci[3], log(0.8)), judge(ci[1], ci[2], ci[3], log(1 / 0.8)))
  }
})

# Table of the official application: rows = lines crossed by the CI, columns = by the PrI.
test_that("Heterogeneity counts the further lines the prediction interval crosses", {
  load_rules()
  judge <- function(est, ci, pi) rules$judge_heterogeneity(est, ci[1], ci[2], pi[1], pi[2], 0.2)
  expect_equal(judge(0.6, c(0.3, 0.9), c(0.1, 1.1)), "No concerns")
  expect_equal(judge(0.6, c(0.3, 0.9), c(-0.1, 1.3)), "Some concerns")
  expect_equal(judge(0.6, c(0.3, 0.9), c(-0.3, 1.5)), "Major concerns")
  expect_equal(judge(0.4, c(-0.1, 0.9), c(-0.15, 0.95)), "No concerns")
  expect_equal(judge(0.4, c(-0.1, 0.9), c(-0.4, 1.2)), "Some concerns")
  expect_equal(judge(0.4, c(-0.3, 1.1), c(-0.9, 1.7)), "No concerns")
  # CI inside the range of equivalence: the PrI is compared with both ends of it.
  expect_equal(judge(0.05, c(-0.05, 0.15), c(-0.15, 0.25)), "Some concerns")
  expect_equal(judge(0.05, c(-0.05, 0.15), c(-0.25, 0.35)), "Major concerns")
  expect_equal(judge(0.05, c(-0.05, 0.15), c(-0.08, 0.18)), "No concerns")
})

test_that("the domain functions read the fitted network", {
  load_rules()
  net <- fit_w2i(make_w2i_rows())
  comps <- data.frame(t1 = "CBT-I", t2 = "Pharmacotherapy")
  cell <- function(part) net[[part]]["CBT-I", "Pharmacotherapy"]
  for (delta in log(c(1.1, 1.25, 3))) {
    expect_equal(rules$compute_domain4_imprecision(comps, net, "random", delta)$domain4,
                 rules$judge_imprecision(cell("TE.random"), cell("lower.random"),
                                         cell("upper.random"), delta))
    expect_equal(rules$compute_domain5_heterogeneity(comps, net, "random", delta)$domain5,
                 rules$judge_heterogeneity(cell("TE.random"), cell("lower.random"),
                                           cell("upper.random"), cell("lower.predict"),
                                           cell("upper.predict"), delta))
  }
  expect_equal(rules$compute_domain5_heterogeneity(comps, net, "common", 0.2)$domain5,
               "No concerns")
})

test_that("Incoherence counts the zones on which direct and indirect evidence agree", {
  load_rules()
  judge <- function(direct, indirect, delta = log(1.25)) {
    rules$judge_incoherence(log(direct[1]), log(direct[2]), log(indirect[1]), log(indirect[2]),
                            delta)
  }
  # Nikolakopoulou 2020, Fig 3, scenarios 1 to 3 (numbers of scenario 1 from the text).
  expect_equal(judge(c(0.42, 0.54), c(0.52, 0.70)), "No concerns")
  expect_equal(judge(c(0.60, 0.75), c(0.70, 0.95)), "Some concerns")
  expect_equal(judge(c(0.60, 0.75), c(0.70, 1.40)), "Major concerns")
  # Same side, both inside, both everywhere; opposite sides; inside against outside.
  expect_equal(judge(c(1.4, 1.8), c(1.6, 2.5)), "No concerns")
  expect_equal(judge(c(0.90, 1.05), c(0.95, 1.20)), "No concerns")
  expect_equal(judge(c(0.5, 2), c(0.6, 3)), "No concerns")
  expect_equal(judge(c(0.4, 0.6), c(1.5, 2)), "Major concerns")
  expect_equal(judge(c(0.4, 0.6), c(0.9, 1.1)), "Major concerns")
  # The direction of the comparison and of the threshold does not matter.
  expect_equal(judge(1 / c(0.75, 0.60), 1 / c(0.95, 0.70)), "Some concerns")
  expect_equal(judge(c(0.60, 0.75), c(0.70, 0.95), delta = log(0.8)), "Some concerns")
  expect_equal(rules$judge_incoherence(NA, 1, 0, 1, 0.2), "Some concerns")
})

test_that("the Incoherence domain applies the zones only when p is 0.10 or less", {
  load_rules()
  net <- fit_w2i(make_w2i_rows())
  split <- netmeta::netsplit(net)
  parts <- strsplit(split$comparison[1], ":", fixed = TRUE)[[1]]
  comps <- data.frame(t1 = parts[1], t2 = parts[2])
  put <- function(direct, indirect, p) {
    split$direct.random[1, c("lower", "upper")] <- as.list(log(direct))
    split$indirect.random[1, c("lower", "upper")] <- as.list(log(indirect))
    split$compare.random$p[1] <- p
    rules$compute_domain6_incoherence(comps, split, net, log(1.25), "random")$domain6
  }
  expect_equal(put(c(0.42, 0.54), c(0.52, 0.70), 0.07), "No concerns")
  expect_equal(put(c(0.60, 0.75), c(0.70, 1.40), 0.07), "Major concerns")
  expect_equal(put(c(0.60, 0.75), c(0.70, 1.40), 0.11), "No concerns")
})

test_that("Incoherence uses the side-splitting p-value of the chosen model", {
  load_rules()
  net <- fit_w2i(make_w2i_rows())
  split <- netmeta::netsplit(net)
  parts <- strsplit(split$comparison[1], ":", fixed = TRUE)[[1]]
  comps <- data.frame(t1 = parts[1], t2 = parts[2])
  p <- function(model) rules$compute_domain6_incoherence(comps, split, net, 0.2, model)$d6_p
  expect_equal(p("random"), split$compare.random$p[1])
  expect_equal(p("common"), split$compare.common$p[1])
  expect_false(isTRUE(all.equal(p("random"), p("common"))))
})

test_that("study shares add up to netcontrib(study = TRUE) for both models", {
  load_rules()
  rows <- make_w2i_rows()
  net <- fit_w2i(rows)
  contributions <- netmeta::netcontrib(net, study = TRUE)
  for (model in c("random", "common")) {
    studies <- rules$build_study_iv_table(rows, net, model)
    expected <- contributions[[paste0("study.", model)]]
    for (target in unique(expected$comparison)) {
      pair <- strsplit(target, ":", fixed = TRUE)[[1]]
      ours <- rules$study_contrib_per_target(studies, contributions[[model]], pair[1], pair[2])
      total <- tapply(ours$study_contrib, ours$studlab, sum)
      reference <- expected[expected$comparison == target, ]
      expect_equal(as.numeric(total[reference$study]), reference$contribution, tolerance = 1e-6)
    }
  }
})

test_that("the sensitivity rule for within-study bias ignores the order of a pair", {
  load_rules()
  rows <- data.frame(studlab = paste0("s", 1:4), t1 = "A", t2 = "B",
                     y = c(0.5, 0.5, 0.5, 0.5), se = 0.1,
                     rob = c("low", "low", "high", "high"))
  comps <- data.frame(t1 = "A", t2 = "B")
  contribution <- list(random = matrix(c(1, 0), 1, 2, dimnames = list("A:B", c("A:B", "A:C"))))
  judge <- function(df) rules$compute_domain1_wsb_sens(comps, contribution, df,
                                                       model_type = "random")$domain1
  reversed <- rows
  reversed[3:4, c("t1", "t2")] <- list("B", "A")
  reversed$y[3:4] <- -reversed$y[3:4]
  expect_equal(judge(rows), "No concerns")
  expect_equal(judge(reversed), judge(rows))
})

test_that("studies without a risk-of-bias rating leave within-study bias to the person", {
  load_rules()
  suppressMessages(source(file.path(app_dir, "modules", "_review.R"), local = rules, encoding = "UTF-8"))
  rows <- data.frame(studlab = paste0("s", 1:4), t1 = "A", t2 = c("B", "B", "C", "C"),
                     y = 0.5, se = 0.1, rob = c("low", NA, "low", "low"))
  comps <- data.frame(t1 = "A", t2 = c("B", "C"))
  contribution <- list(random = diag(2))
  dimnames(contribution$random) <- list(c("A:B", "A:C"), c("A:B", "A:C"))
  net <- netmeta::netmeta(y, se, t1, t2, studlab, data = rows)
  for (rule in c("average", "majority", "highest")) {
    expect_equal(rules$compute_domain1_wsb(comps, contribution, rows, net, rule, "random")$domain1,
                 c("Not assessed", "No concerns"))
  }
  expect_equal(rules$compute_domain1_wsb_sens(comps, contribution, rows, model_type = "random")$domain1,
               c("Not assessed", "No concerns"))

  rows$indirectness <- rows$rob
  expect_equal(rules$compute_domain3_indirectness(comps, contribution, rows, net, "average", "random")$domain3,
               c("Not assessed", "No concerns"))

  shares <- rules$build_share_calculator(list(contrib = contribution, model_type = "random",
                                              df = rows, net = net, comps = comps))
  expect_equal(shares(1)$unrated, 50)
  expect_equal(unname(shares(1)$rob), c(50, 0, 0))
  expect_equal(shares(2)$unrated, 0)
  expect_equal(c(shares(1)$indir_unrated, shares(2)$indir_unrated), c(50, 0))
  expect_match(as.character(rules$build_shares(shares(1)$rob, 50)), "Not rated 50.0%", fixed = TRUE)
  expect_match(rules$explain_judgement(1, 0, unrated = 50, is_open = TRUE), "No suggestion.*50.0%")
  expect_match(rules$explain_judgement(1, 0, unrated = 1), "1.0%; no rating could change")
})

test_that("an unrated study keeps the suggestion only when no rating could change it", {
  load_rules()
  judge <- rules$judge_within_unrated
  expect_equal(judge(c(0, NA), c(0.99, 0.01), "average"), "No concerns")
  expect_equal(judge(c(0, NA), c(0.99, 0.01), "majority"), "No concerns")
  expect_equal(judge(c(0, NA), c(0.99, 0.01), "highest"), "Not assessed")
  expect_equal(judge(c(2, NA), c(0.5, 0.5), "highest"), "Major concerns")
  expect_equal(judge(c(0, NA), c(0.6, 0.4), "average"), "Not assessed")
  expect_equal(judge(c(NA, NA), c(0.5, 0.5), "average"), "Not assessed")
})

test_that("no confidence is suggested before within-study bias and indirectness are judged", {
  load_rules()
  domains <- list(within_study_bias = "Not assessed", reporting_bias = "No concerns",
                  indirectness = "No concerns", imprecision = "No concerns",
                  heterogeneity = "No concerns", incoherence = "No concerns")
  for (algorithm in c("standard", "fractional")) {
    expect_equal(rules$compute_auto_confidence(domains, algorithm), "Not set")
    judged <- modifyList(domains, list(within_study_bias = "No concerns"))
    expect_equal(rules$compute_auto_confidence(judged, algorithm), "High")
    judged$indirectness <- "Not assessed"
    expect_equal(rules$compute_auto_confidence(judged, algorithm), "Not set")
  }
})

test_that("the exported league table shows the model of the analysis", {
  load_rules()
  net <- fit_w2i(make_w2i_rows(), model = "common")
  trts <- sort(net$trts)
  pairs <- combn(trts, 2)
  merged <- data.frame(comparison = paste(pairs[1, ], pairs[2, ], sep = " vs "),
                       confidence = "", suggested_confidence = "Low")
  body <- rules$build_league_table_df(net, merged, sm = "OR")$df
  expected <- sprintf("%.2f [%.2f, %.2f]", exp(net$TE.common[trts[1], trts[2]]),
                      exp(net$lower.common[trts[1], trts[2]]),
                      exp(net$upper.common[trts[1], trts[2]]))
  expect_true(expected %in% unlist(body))
  expect_false(isTRUE(all.equal(net$TE.common, net$TE.random)))
})

test_that("participants of a multi-arm study are counted once", {
  load_rules()
  arms <- load_w2i()
  expect_equal(rules$count_participants(make_w2i_rows()),
               vapply(split(arms$n, as.character(arms$t)), sum, numeric(1)))
  only_total <- data.frame(studlab = "s1", t1 = c("A", "A", "B"), t2 = c("B", "C", "C"), n = 100)
  expect_equal(rules$count_participants(only_total), c(A = 50, B = 50, C = 50))
  expect_null(rules$count_participants(data.frame(studlab = "s", t1 = "A", t2 = "B", n = NA)))
})
