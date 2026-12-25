app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
source(file.path(app_dir, "modules", "_stages.R"), local = TRUE, encoding = "UTF-8")

test_that("only completed runs unlock review and export", {
  expect_identical(get_stage_states("data", character()),
                   c(data = "current", review = "locked", export = "locked",
                     outcomes = "available"))
  expect_identical(get_stage_states("review", "data"),
                   c(data = "done", review = "current", export = "available",
                     outcomes = "available"))
  expect_identical(get_stage_states("export", c("data", "review")),
                   c(data = "done", review = "done", export = "current",
                     outcomes = "available"))
  expect_equal(get_stage_states("data", "data")[["data"]], "current")
})

test_that("Run opens Review only after demo results arrive and relocks on failure", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  initial <- list(result = load_demo_cinema_data(), format = "binary", effect_measure = "OR")
  shiny::testServer(make_server(initial), {
    session$flushReact()
    expect_match(output[["module_a-data_summary"]], "^Loaded from R")
    expect_match(output[["module_a-format_summary"]], "Binary.*Odds ratio")
  })
  shiny::testServer(make_server(), {
    session$flushReact()
    expect_equal(output[["module_a-loaded"]], "no")
    session$setInputs(navigate = "export")
    expect_equal(current(), "data")
    session$setInputs(`module_a-load_demo` = 1)
    expect_match(output[["module_a-data_summary"]], "9 studies · 3 treatments")
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) {
      expect_equal(step(), i)
      expect_true(running())
      expect_equal(domains_ready(), i >= 2)
      expect_equal(robmen_ready(), i == 3)
      session$flushReact()
    }
    expect_equal(output[["module_a-loaded"]], "yes")
    expect_null(failure())
    expect_equal(current(), "review")
    expect_equal(nrow(cinema_b$cinema_results()$merged), 3)
    expect_equal(nrow(robmen_c$robmen_results()), 3)
    session$setInputs(navigate = "export")
    expect_equal(current(), "export")
    session$setInputs(navigate = "data")
    session$setInputs(`module_a-ref_treatment` = "missing", `module_a-run_analysis` = 2)
    expect_equal(current(), "data")
    session$flushReact()
    expect_match(failure(), "reference treatment")
    expect_equal(states()[["review"]], "locked")
  })
})
