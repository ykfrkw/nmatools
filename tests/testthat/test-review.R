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

test_that("the right panel shows the evidence of the selected row in every domain", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1, `module_a-delta` = 1.25)
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    rows <- function() cinema_b$cinema_results()$merged
    value <- setdiff(get_choices(1), rows()$within_study_bias[1])[1]
    expect_no_match(output[["module_b-signals"]]$html, "Confidence \\(suggested\\)")
    expect_false(grepl("review-filters", output[["module_b-signals"]]$html))
    large <- rows()[rep(1, 11), ]
    large$comparison <- paste("Pair", 1:11)
    large$within_study_bias[11] <- value
    auto <- unname(unlist(large[1, review_cols]))
    evidence <- rep(list(list(auto = auto, text = rep("Evidence", 7))), 11)
    html <- as.character(build_signals(identity, large, evidence, "Changed by you"))
    expect_match(html, "review-filters")
    expect_match(html, 'data-row="11"')
    expect_false(grepl('data-row="10"', html))
    expected <- c(`1` = "Without high risk-of-bias", `3` = "Contribution by indirectness", `4` = "interval-chart",
                  `5` = "95% prediction interval", `6` = "Incoherence test",
                  `7` = "Confidence calculation")
    for (d in names(expected)) {
      session$setInputs(`module_b-domain_select` = list(domain = as.integer(d),
                                                         key = rows()$comparison[1]))
      html <- paste(output[[paste0("module_b-staged_evidence_d", d)]]$html, collapse = "")
      expect_match(html, expected[[d]], fixed = TRUE)
    }
    # A cell in the table opens its domain screen; the table itself changes nothing.
    session$setInputs(`module_b-open` = c(1, 4))
    expect_equal(nrow(cinema_b$decision_log()), 0)
  })
})

test_that("thresholds line up across rows and long lines get an arrow at the edge", {
  plot <- map_interval(1, c(0, 2), 1, c(-3, 3))
  expect_equal(plot$point, plot$cuts[2])
  expect_false(plot$ci$is_cut_left || plot$ci$is_cut_right)
  # Thresholds keep room from the track edges even when the interval is narrow.
  narrow <- map_interval(0, c(-0.1, 0.1), 1)
  expect_gt(narrow$cuts[1], 10)
  expect_lt(narrow$cuts[2], 90)
  expect_null(map_interval(0, c(NA, 1), 1))
  # A shared axis puts the thresholds at the same place on rows with different intervals.
  rows <- list(list(point = 0, ci = c(-0.2, 0.2), threshold = 1),
               list(point = 2, ci = c(1, 4), threshold = 1))
  axis <- get_shared_axis(rows)
  first <- map_interval(0, c(-0.2, 0.2), 1, axis = axis)
  second <- map_interval(2, c(1, 4), 1, axis = axis)
  expect_equal(first$cuts, second$cuts)
  # A prediction interval wider than the shared axis is cut at both edges, with arrows.
  wide <- map_interval(0, c(-0.2, 0.2), 1, c(-50, 50), axis = axis)
  expect_equal(c(wide$prediction$left, wide$prediction$left + wide$prediction$width), c(0, 100))
  expect_true(wide$prediction$is_cut_left && wide$prediction$is_cut_right)
  html <- as.character(build_interval_chart(list(point = 0, ci = c(-0.2, 0.2), threshold = 1,
                                                 pi_bounds = c(-50, 50), axis = axis), TRUE))
  expect_match(html, "interval-line cut-left cut-right")
  expect_no_match(html, "interval-band")
})

test_that("the panel defers calculations and each Run starts with an empty cache", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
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
      key <- cinema_b$cinema_results()$merged$comparison[1]
      session$setInputs(`module_b-domain_select` = list(domain = 4L, key = key))
      expect_match(paste(output[["module_b-staged_evidence_d4"]]$html, collapse = ""),
                   "Clinical thresholds")
      # Only the rows on show are calculated: the second Run recalculates the
      # rows still selected in domains 1 and 6, from a fresh cache.
      expect_equal(calls$n, 4L * (run - 1L))
      for (d in c(1L, 6L)) {
        session$setInputs(`module_b-domain_select` = list(domain = d, key = key))
        output[[paste0("module_b-staged_evidence_d", d)]]
      }
      for (d in c(1L, 6L)) {
        session$setInputs(`module_b-domain_select` = list(domain = d, key = key, nonce = 2))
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
