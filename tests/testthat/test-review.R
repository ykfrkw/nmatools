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
    session$setInputs(`module_a-load_demo` = 1, `module_a-delta` = 1.25)
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    rows <- function() cinema_b$cinema_results()$merged
    original <- rows()$within_study_bias[1]
    value <- setdiff(get_choices(1), original)[1]
    expect_match(output[["module_b-signals"]]$html, "Confidence \\(suggested\\)")
    expect_false(grepl("review-filters", output[["module_b-signals"]]$html))
    large <- rows()[rep(1, 11), ]
    large$comparison <- paste("Pair", 1:11)
    large$within_study_bias[11] <- value
    auto <- unname(unlist(large[1, review_cols]))
    evidence <- rep(list(list(auto = auto, text = rep("Evidence", 7))), 11)
    html <- as.character(build_signals(identity, large, evidence, "", "Changed by you"))
    expect_match(html, "review-filters")
    expect_match(html, 'data-row="11"')
    expect_false(grepl('data-row="10"', html))
    for (d in 7:1) {
      session$setInputs(`module_b-open` = c(1, d))
      html <- output[["module_b-detail"]]$html
      expect_match(html, "How this rule works")
      expect_match(html, "Reset to suggested")
      expect_match(html, "Both high-risk studies used blinded outcome assessors")
      expect_match(html, "Loading evidence")
      session$setInputs(`module_b-view` = "detail")
      panel <- output[["module_b-panel"]]$html
      if (d == 4) expect_match(panel, "interval-chart")
      if (d == 2) expect_match(panel, "Small-study effects")
      if (d == 1) expect_match(panel, "TE excl.")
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
    session$setInputs(`module_b-undo` = 2)
    expect_equal(rows()$within_study_bias[1], value)
    expect_equal(rows()$within_study_bias_reason[1], "Evidence")
    expect_equal(cinema_b$decision_log()$action, c("Override", "Reverted to automatic", "Undo"))
    session$setInputs(`module_b-undo` = 2)
    expect_equal(nrow(cinema_b$decision_log()), 3)
    prior <- rows()
    session$setInputs(`module_b-d2_set_all_major` = 1)
    session$setInputs(`module_b-bulk_reason` = "", `module_b-bulk_apply` = 1)
    expect_equal(nrow(cinema_b$decision_log()), 3)
    session$setInputs(`module_b-bulk_reason` = "All", `module_b-bulk_apply` = 2)
    expect_equal(rows()$reporting_bias_reason, rep("All", 3))
    expect_equal(nrow(cinema_b$decision_log()), 6)
    session$setInputs(`module_b-undo` = 3)
    expect_equal(rows(), prior)
    expect_equal(tail(cinema_b$decision_log()$action, 3), rep("Undo", 3))
    session$setInputs(`module_b-report_choice` = list(i = 1, value = "High", reason = "Report"))
    expect_equal(rows()$confidence[1], "High")
    expect_equal(rows()$downgrade_reason[1], "Report")
  })
})

test_that("interval zones exclude boundaries touched only at an endpoint", {
  expect_equal(map_interval(0, c(-1, 1), 1)$ci$zones, 2L)
  expect_equal(map_interval(-1, c(-2, 0), 1)$ci$zones, 1:2)
  plot <- map_interval(1, c(0, 2), 1, c(-3, 3))
  expect_equal(plot$ci$zones, 2:3)
  expect_equal(plot$prediction$zones, 1:3)
  expect_equal(plot$point, plot$cuts[2])
  expect_null(map_interval(0, c(NA, 1), 1))
})

test_that("detail defers calculations and each Run starts with an empty cache", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  # Mock sessions also render hidden overview cards, unlike the browser.
  render_domain_cards <- function(...) NULL
  calls <- new.env()
  calls$n <- 0L
  cache_comparisons <- function(calculate) {
    force(calculate)
    globalenv()$cache_comparisons(function(i) {
      calls$n <- calls$n + 1L
      calculate(i)
    })
  }
  environment(moduleB_server) <- environment()
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1, `module_a-delta` = 1.25)
    for (run in 1:2) {
      session$setInputs(`module_a-run_analysis` = run, `module_b-view` = "table")
      for (i in 1:3) session$flushReact()
      session$setInputs(`module_b-open` = c(1, 4))
      expect_match(output[["module_b-detail"]]$html, "Confirm")
      session$setInputs(`module_b-view` = "detail")
      expect_match(output[["module_b-panel"]]$html, "Clinical thresholds")
      expect_equal(calls$n, 2L * (run - 1L))
      for (d in c(1, 6, 1, 6)) {
        session$setInputs(`module_b-open` = c(1, d))
        session$flushReact()
      }
      expect_equal(calls$n, 2L * run)
    }
  })
})

test_that("review filters preserve comparison indices", {
  confidence <- c("High", "Very low", "Moderate", "Low")
  changed <- c(TRUE, FALSE, FALSE, TRUE)
  expect_identical(filter_comparisons(confidence, changed, "All"), 1:4)
  expect_identical(filter_comparisons(confidence, changed, "Changed by you"), c(1L, 4L))
  expect_identical(filter_comparisons(confidence, changed, "Very low or Low"), c(2L, 4L))
  expect_identical(filter_comparisons(confidence, rep(FALSE, 4), "Changed by you"), integer())
})

test_that("confidence order is stable and can return to original filtered order", {
  confidence <- c("Low", "High", "Very low", "Moderate", "Low")
  expect_equal(sort_comparisons(1:5, confidence, TRUE), c(2, 4, 1, 5, 3))
  expect_equal(sort_comparisons(2:5, confidence, TRUE), c(2, 4, 5, 3))
  expect_identical(sort_comparisons(2:5, confidence, FALSE), 2:5)
})
