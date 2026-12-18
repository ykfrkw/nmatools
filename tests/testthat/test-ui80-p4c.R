# Purpose: Check the Forest plot tier split and the network graph size factor.
# Inputs: _forest_helpers.R, _forest_tier_split.R, _netgraph_scale.R, utils.R.
# Outputs: testthat expectations.
# Depends: testthat, netmeta, meta.

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
suppressPackageStartupMessages({ library(dplyr); library(netmeta); library(meta) })
for (file in c("utils.R", "_forest_helpers.R", "_forest_tier_split.R", "_netgraph_scale.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

confidence <- c(A = "High", B = "Moderate", C = "Low", D = "Very low", Z = "Not set")

test_that("tier headings appear only for a confidence-first order with both tiers", {
  groups <- forest_tier_groups(c("A", "B", "C", "D", "Z"), confidence, "Z", "cinema_pscore")
  expect_equal(groups, unname(FOREST_TIER_LABELS[c("good", "good", "poor", "poor", "reference")]))
  expect_equal(forest_tier_groups(c("A", "B", "C"), confidence, "Z", "cinema_pscore_reverse"),
               unname(FOREST_TIER_LABELS[c("good", "good", "poor")]))
  expect_null(forest_tier_groups(c("A", "B", "C"), confidence, "Z", "pscore"))
  expect_null(forest_tier_groups(c("A", "B"), confidence, "Z", "cinema_pscore"))
  expect_null(forest_tier_groups(c("C", "D"), confidence, "Z", "cinema_pscore"))
  expect_null(forest_tier_groups(character(), confidence, "Z", "cinema_pscore"))
})

test_that("the forest draws with tier headings and leaves no state behind", {
  skip_if_not_installed("netmeta")
  data("Senn2013", package = "netmeta")
  net <- netmeta(TE, seTE, treat1, treat2, studlab, data = Senn2013, sm = "MD",
                 reference.group = "plac")
  conf <- stats::setNames(rep(c("High", "Low", "Very low", "Moderate"), length.out = net$n), net$trts)
  grDevices::png(tempfile(fileext = ".png"))
  on.exit(grDevices::dev.off(), add = TRUE)
  for (mode in c("cinema_pscore", "cinema_pscore_reverse", "pscore")) {
    .forest_tier_state$did_group <- FALSE
    expect_no_error(build_netmeta_forest(net, list(
      sortvar = mode, confidence = conf, reference = "plac", print_hetstat = TRUE)))
    expect_equal(.forest_tier_state$did_group, mode != "pscore", info = mode)
  }
  expect_null(.forest_tier_state$groups)
})

test_that("the size factor scales nodes, lines and labels together and is clamped", {
  base_args <- list(cex.points = c(2, 3), thickness = "equal")
  at_one <- netgraph_apply_scale(base_args, 1)
  expect_equal(at_one$cex.points, c(2, 3))
  expect_equal(at_one$lwd, NETGRAPH_BASE_LINE_WIDTH)
  expect_equal(at_one$cex, 1)
  at_two <- netgraph_apply_scale(base_args, 2)
  expect_equal(at_two$cex.points, c(4, 6))
  expect_equal(at_two$lwd, 2 * NETGRAPH_BASE_LINE_WIDTH)
  expect_equal(at_two$cex, 2)
  expect_equal(at_two$cex.number.of.studies, 2)
  expect_gt(at_two$offset, at_one$offset)
  expect_equal(at_two$thickness, "equal")
  expect_equal(netgraph_apply_scale(base_args, 9)$cex, NETGRAPH_SCALE_RANGE[2])
  expect_equal(netgraph_apply_scale(base_args, 0)$cex, NETGRAPH_SCALE_RANGE[1])
  expect_equal(netgraph_apply_scale(base_args, NULL)$cex, 1)
})
