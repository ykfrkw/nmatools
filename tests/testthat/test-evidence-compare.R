# Purpose: Check the Within-study bias and Incoherence evidence visuals (payload and HTML).
# Inputs: utils.R, _d1_sens_judge.R, _evidence_compare.R and a small network built with netmeta.
# Outputs: testthat expectations.
# Depends: testthat, shiny, netmeta.

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)
library(shiny)
modules_dir <- testthat::test_path("..", "..", "inst", "app", "modules")
if (!dir.exists(modules_dir)) modules_dir <- system.file("app", "modules", package = "nmatools")
for (file in c("utils.R", "_d1_sens_judge.R", "_evidence_compare.R")) {
  source(file.path(modules_dir, file), local = TRUE, encoding = "UTF-8")
}

# A chain A-B-C (A vs C is indirect only), or with direct A vs C studies (a loop).
build_compare_fixture <- function(has_loop = FALSE) {
  studies <- data.frame(
    studlab = paste0("s", 1:6),
    t1 = c("A", "A", "A", "B", "B", "B"), t2 = c("B", "B", "B", "C", "C", "C"),
    TE = c(0.2, 0.3, 0.6, 0.1, 0.15, 0.12), seTE = c(0.10, 0.12, 0.10, 0.10, 0.11, 0.12),
    rob = c("low", "low", "high", "low", "low", "low"), stringsAsFactors = FALSE)
  if (has_loop) {
    studies <- rbind(studies, data.frame(studlab = c("s7", "s8"), t1 = "A", t2 = "C",
                                         TE = c(0.5, 0.2), seTE = c(0.15, 0.15),
                                         rob = c("low", "low")))
  }
  net <- netmeta::netmeta(TE, seTE, t1, t2, studlab, data = studies, common = TRUE, random = TRUE)
  comps <- data.frame(t1 = c("A", "A", "B"), t2 = c("B", "C", "C"), stringsAsFactors = FALSE)
  list(df = studies, net = net, nsplit = netmeta::netsplit(net), comps = comps,
       evidence_type = if (has_loop) rep("mixed", 3) else c("mixed", "indirect", "mixed"))
}

network_row <- function(ad, i) {
  t1 <- ad$comps$t1[i]
  t2 <- ad$comps$t2[i]
  data.frame(TE = ad$net$TE.random[t1, t2], lower = ad$net$lower.random[t1, t2],
             upper = ad$net$upper.random[t1, t2])
}

test_that("within-study bias gives the all-studies and without-high-risk intervals", {
  skip_if_not_installed("netmeta")
  ad <- build_compare_fixture()
  compare <- get_rob_intervals(ad, 1, is_ratio_scale = FALSE)
  expect_length(compare$rows, 2)
  expect_match(compare$rows[[1]]$label, "All studies (k = 3)", fixed = TRUE)
  expect_match(compare$rows[[2]]$label, "Without high risk of bias (k = 2)", fixed = TRUE)
  expect_gt(compare$rows[[1]]$point, compare$rows[[2]]$point)
  expect_match(compare$rows[[2]]$text, "^0\\.\\d{2} \\[")
})

test_that("ratio scale keeps the log axis and shows ratios in the text", {
  skip_if_not_installed("netmeta")
  compare <- get_rob_intervals(build_compare_fixture(), 1, is_ratio_scale = TRUE)
  expect_match(compare$rows[[1]]$text, "^1\\.\\d{2} \\[")
})

test_that("a comparison without direct studies says so in words", {
  skip_if_not_installed("netmeta")
  compare <- get_rob_intervals(build_compare_fixture(), 2, FALSE)
  expect_null(compare$rows)
  expect_match(compare$note, "No direct evidence")
  expect_match(as.character(build_compare_chart(compare)), "No direct evidence")
})

test_that("an all-high-risk comparison marks the second row as not available", {
  skip_if_not_installed("netmeta")
  ad <- build_compare_fixture()
  ad$df$rob <- "high"
  compare <- get_rob_intervals(ad, 1, FALSE)
  expect_match(compare$rows[[2]]$missing, "Not available")
  expect_match(as.character(build_compare_chart(compare)), "compare-missing")
})

test_that("incoherence gives network, direct and indirect rows", {
  skip_if_not_installed("netmeta")
  ad <- build_compare_fixture(has_loop = TRUE)
  compare <- get_split_intervals(ad, network_row(ad, 1), 1, FALSE)
  expect_equal(vapply(compare$rows, `[[`, "", "label"), c("Network", "Direct", "Indirect"))
  expect_true(all(vapply(compare$rows, function(row) is.null(row$missing), logical(1))))
  # netsplit lists this pair as B:A, so the direct estimate is turned around.
  sign_of_listing <- if (ad$nsplit$comparison[1] == "B:A") -1 else 1
  expect_equal(compare$rows[[2]]$point, sign_of_listing * ad$nsplit$direct.random$TE[1],
               tolerance = 1e-8)
})

test_that("a pair without direct evidence has no direct interval", {
  skip_if_not_installed("netmeta")
  ad <- build_compare_fixture()
  compare_ab <- get_split_intervals(ad, network_row(ad, 1), 1, FALSE)
  expect_equal(compare_ab$rows[[3]]$missing, "No indirect evidence")
  compare <- get_split_intervals(ad, network_row(ad, 2), 2, FALSE)
  expect_equal(compare$rows[[2]]$missing, "No direct evidence")
  expect_null(compare$rows[[3]]$missing)
})

test_that("missing node-splitting keeps the network row and explains why", {
  skip_if_not_installed("netmeta")
  ad <- build_compare_fixture()
  ad$nsplit <- NULL
  compare <- get_split_intervals(ad, network_row(ad, 1), 1, FALSE)
  expect_length(compare$rows, 1)
  expect_match(compare$note, "not available")
})

test_that("the chart draws one row per estimate with a null line", {
  skip_if_not_installed("netmeta")
  ad <- build_compare_fixture(has_loop = TRUE)
  html <- as.character(build_compare_chart(get_split_intervals(ad, network_row(ad, 1), 1, FALSE)))
  expect_equal(lengths(regmatches(html, gregexpr("interval-point", html))), 3)
  expect_match(html, "compare-null")
  expect_null(build_compare_chart(NULL))
})
