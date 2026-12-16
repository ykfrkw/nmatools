app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
for (file in c("_decisions.R", "_review.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

test_that("all review explanations fit the tooltip and include a number", {
  for (d in 1:7) {
    sentence <- explain_judgement(d, high = 41, biased = 23, crossings = 1, extra = 2,
                                 path = "global design-by-treatment test", p = 0.12, levels = 2)
    expect_lte(nchar(sentence), 90)
    expect_match(sentence, "[0-9]")
  }
})

test_that("ratings are keyed by comparison and domain and require reasons", {
  empty <- new_overrides()
  auto <- "No concerns"
  value <- "Major concerns"
  pairs <- c("A vs B", "B vs C")
  store <- write_override(empty, 1, pairs[1], auto, value, "Evidence")
  expect_equal(read_override(store, 1, rev(pairs), rep(auto, 2))$final, c(auto, value))
  expect_equal(read_override(store, 1, pairs[1], auto)$reason, "Evidence")
  expect_equal(read_override(store, 2, pairs[1], auto)$final, auto)
  expect_identical(write_override(store, 1, pairs[1], auto, "Some concerns", " "), store)
  expect_equal(nrow(write_override(store, 1, pairs[1], auto, "(auto)", "")), 0)
  expect_identical(write_override(empty, 2, pairs, rep(auto, 2), auto, "", TRUE), empty)
  bulk <- write_override(empty, 2, pairs, rep(auto, 2), auto, "Evidence", TRUE)
  expect_equal(bulk$reason, rep("Evidence", 2))
})

test_that("Review confirms only reasoned changes and records one decision per change", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-run_analysis` = 1)
    session$elapse(500)
    rows <- function() cinema_b$cinema_results()$merged
    original <- rows()$within_study_bias[1]
    value <- setdiff(get_choices(1), original)[1]
    expect_match(output[["module_b-signals"]]$html, "Confidence \\(suggested\\)")
    for (d in 7:1) {
      session$setInputs(`module_b-open` = c(1, d))
      html <- output[["module_b-detail"]]$html
      expect_match(html, "How this rule works")
      if (d == 2) expect_match(html, "Small-study effects")
      if (d == 1) expect_match(html, "TE excl.")
    }
    session$setInputs(`module_b-confirm` = list(value = value, reason = " "))
    expect_equal(rows()$within_study_bias[1], original)
    session$setInputs(`module_b-confirm` = list(value = value, reason = "Evidence"))
    expect_equal(rows()$within_study_bias[1], value)
    expect_equal(rows()$within_study_bias_reason[1], "Evidence")
    expect_equal(cinema_b$decision_log()$reason, "Evidence")
    session$setInputs(`module_b-open` = c(1, 1))
    session$setInputs(`module_b-confirm` = list(value = original, reason = ""))
    expect_equal(rows()$within_study_bias[1], original)
    expect_equal(cinema_b$decision_log()$action[2], "Reverted to automatic")
    session$setInputs(`module_b-d2_set_all_major` = 1)
    session$setInputs(`module_b-bulk_reason` = "", `module_b-bulk_apply` = 1)
    expect_equal(nrow(cinema_b$decision_log()), 2)
    session$setInputs(`module_b-bulk_reason` = "All", `module_b-bulk_apply` = 2)
    expect_equal(rows()$reporting_bias_reason, rep("All", 3))
    expect_equal(nrow(cinema_b$decision_log()), 5)
    session$setInputs(`module_b-report_choice` = list(i = 1, value = "High", reason = "Report"))
    expect_equal(rows()$confidence[1], "High")
    expect_equal(rows()$downgrade_reason[1], "Report")
  })
})
