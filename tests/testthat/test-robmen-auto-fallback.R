# Tests for the ROB-MEN auto judgement that must exist before the ROB-MEN
# tab is first opened (its selectInputs do not exist until then):
# compute_robmen_auto_row() and robmen_input_or_auto() in module_C_robmen.R.

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

load_app_modules <- function() {
  module_dir <- system.file("app", "modules", package = "nmatools")
  if (!nzchar(module_dir) || !file.exists(file.path(module_dir, "module_C_robmen.R"))) {
    module_dir <- testthat::test_path("..", "..", "inst", "app", "modules")
  }
  env <- new.env(parent = globalenv())
  suppressPackageStartupMessages({
    library(shiny); library(dplyr); library(tidyr); library(stringr)
  })
  for (file_name in c("utils.R", "_robmen_auto.R", "module_C_robmen.R")) {
    suppressWarnings(suppressMessages(
      sys.source(file.path(module_dir, file_name), envir = env)))
  }
  env
}

app_env <- load_app_modules()

test_that("robmen_input_or_auto prefers the user input and falls back otherwise", {
  expect_equal(app_env$robmen_input_or_auto(NULL, "auto"), "auto")
  expect_equal(app_env$robmen_input_or_auto("", "auto"), "auto")
  expect_equal(app_env$robmen_input_or_auto(character(0), "auto"), "auto")
  expect_equal(app_env$robmen_input_or_auto("High risk", "auto"), "High risk")
})

test_that("auto row gives a rating for a mixed estimate without any table input", {
  row <- app_env$compute_robmen_auto_row(
    comparison = "A vs B", te = 0.4, evidence_type = "mixed",
    t1 = "A", t2 = "B", pct_fav_t1 = 0, pct_fav_t2 = 0)
  expect_equal(nrow(row), 1L)
  expect_named(row, c("comparison", "contrib_auto", "sse_auto",
                      "indirect_auto", "robmen_auto"))
  expect_false(row$robmen_auto %in% c("", "Not assessed"))
  expect_equal(row$sse_auto, "Could not be judged")
  expect_equal(row$robmen_auto, "Some concerns")
  expect_equal(row$indirect_auto, "")
})

test_that("auto row derives indirect bias from the pairwise judgement", {
  row <- app_env$compute_robmen_auto_row(
    comparison = "A vs C", te = 0.4, evidence_type = "indirect",
    t1 = "A", t2 = "C", pct_fav_t1 = NA_real_, pct_fav_t2 = NA_real_,
    pairwise_overall = "No bias detected")
  expect_equal(row$indirect_auto, "No suspected bias")
  expect_false(row$robmen_auto %in% c("", "Not assessed"))
})

test_that("untouched table inputs resolve to the auto rating, overrides win", {
  row <- app_env$compute_robmen_auto_row(
    comparison = "A vs B", te = 0.4, evidence_type = "mixed",
    t1 = "A", t2 = "B", pct_fav_t1 = 0, pct_fav_t2 = 0)
  expect_false(identical(
    app_env$robmen_input_or_auto(NULL, row$robmen_auto), "Not assessed"))
  expect_equal(app_env$robmen_input_or_auto("High risk", row$robmen_auto),
               "High risk")
})
