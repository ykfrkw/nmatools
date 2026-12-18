# Purpose: Check the Forest plot order rules and that its colours match the shared palette.
# Inputs: _forest_helpers.R and utils.R (palette list).
# Outputs: testthat expectations.
# Depends: testthat.

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
for (file in c("utils.R", "_forest_helpers.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

treatments <- c("A", "B", "C", "D", "E")
pscores <- c(A = 0.9, B = 0.2, C = 0.7, D = 0.5, E = 0.1)
confidence <- c(A = "Low", B = "High", C = "Moderate", D = "Very low", E = "Not set")

order_for <- function(mode, ...) {
  keys <- forest_sort_values(treatments, pscores, mode, confidence = confidence, ...)
  names(sort(keys))
}

test_that("plain P-score orders put the best (or worst) treatment on top", {
  expect_equal(order_for("pscore"), c("A", "C", "D", "B", "E"))
  expect_equal(order_for("pscore_reverse"), c("E", "B", "D", "C", "A"))
  expect_null(forest_sort_values(treatments, pscores, "alpha"))
})

test_that("confidence first groups High+Moderate, then Low+Very low, by P-score", {
  expect_equal(order_for("cinema_pscore", reference = "Z"), c("C", "B", "A", "D", "E"))
  expect_equal(order_for("cinema_pscore_reverse", reference = "Z"), c("B", "C", "E", "D", "A"))
})

test_that("the reference treatment has no rating and stays last in both orders", {
  expect_equal(tail(order_for("cinema_pscore", reference = "C"), 1), "C")
  expect_equal(tail(order_for("cinema_pscore_reverse", reference = "C"), 1), "C")
})

test_that("missing P-scores keep the confidence tiers", {
  keys <- forest_sort_values(treatments, NULL, "cinema_pscore", confidence, "Z")
  expect_equal(unname(keys >= 1000), c(TRUE, FALSE, FALSE, TRUE, TRUE))
})

test_that("the Forest dropdown offers the reversed confidence order", {
  expect_true("cinema_pscore_reverse" %in% FOREST_SORT_CHOICES)
  expect_match(names(FOREST_SORT_CHOICES)[FOREST_SORT_CHOICES == "cinema_pscore_reverse"],
               "Confidence, then P-score (reversed)", fixed = TRUE)
})

test_that("Forest colours come from the shared pastel palette", {
  palettes <- forest_confidence_palettes()
  pastel <- .NMV_PALETTES$pastel
  for (level in names(pastel$conf)) {
    expect_equal(unname(palettes$light[level]), unname(pastel$conf[level]))
    expect_equal(unname(palettes$dark[level]), unname(pastel$conf_txt[level]))
  }
  expect_equal(unname(palettes$light["No concerns"]), unname(pastel$cinema["No concerns"]))
  expect_equal(unname(palettes$dark["Major concerns"]), unname(pastel$cinema_txt["Major concerns"]))
})
