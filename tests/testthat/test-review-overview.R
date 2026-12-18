# Purpose: Verify Review overview actions, stage completion and input guidance.
# Inputs: Installed app helpers and the bundled demo.
# Outputs: testthat assertions.
# Depends: shiny, testthat, nmatools.

suppressPackageStartupMessages(library(shiny))
app_path <- base::system.file("app", package = "nmatools", lib.loc = .libPaths())
if (!nzchar(app_path)) app_path <- testthat::test_path("..", "..", "inst", "app")
for (helper in c("utils", "_data_errors", "_review", "_stages", "_domain_staged",
                 "_robmen_staged", "_decisions")) {
  source(file.path(app_path, "modules", paste0(helper, ".R")), local = TRUE)
}

test_that("intervals have fixed precision on the display scale", {
  expect_equal(format_interval(.621, 2.003), "[0.62, 2.00]")
  expect_equal(format_te_ci(log(1.12), log(.621), log(2.003), "OR"), "1.12 [0.62, 2.00]")
  expect_equal(format_te_ci(-1, -2, 0, "MD"), "-1.00 [-2.00, 0.00]")
  expect_equal(format_te_ci(1, NA, NA, "MD"), "1.00")
})

test_that("file problems have targeted recovery advice", {
  expect_match(file_error_message("Missing columns: event"), "Column `event` is missing. Rename")
  expect_match(file_error_message("Unsupported file type: pdf"), "Save it as")
  expect_match(file_error_message("Empty file"), "Add a header")
  expect_match(file_error_message("invalid multibyte string"), "UTF-8 CSV")
  expect_match(file_error_message("Cannot open file"), "unlocked Excel")
  expect_match(file_error_message("Non-numeric values in column: n"), "Enter numbers")
  expect_match(file_error_message("unexpected issue"), "unexpected issue. Check that")
  expect_error(check_numeric_columns(data.frame(n = c("2", "abc")), list(n = "n")), "Non-numeric")
  expect_silent(check_numeric_columns(data.frame(n = c(NA, "", "3")), list(n = "n")))
})

test_that("upload failures appear beside the file input", {
  withr::local_dir(app_path)
  suppressPackageStartupMessages(source("app.R", local = TRUE))
  upload <- tempfile(fileext = ".csv")
  writeLines(c("studlab,treat,n,event", "1,A,10,2", "1,B,20,bad"), upload)
  shiny::testServer(moduleA_server, {
    session$setInputs(file_upload = list(name = "trial.csv", datapath = upload),
                      data_format = "long", outcome_type = "binary", col_studlab = "studlab",
                      col_treat = "treat", col_n = "n", col_event = "event")
    expect_match(output$validation_msg$html, "non-numeric values")
    session$setInputs(col_event = "(none)")
    expect_match(output$validation_msg$html, "is missing. Rename the column")
  })
})

test_that("only untouched rows with available confidence suggestions are accepted", {
  rows <- data.frame(comparison = LETTERS[1:6], suggested_confidence = c("High", NA, "", "Low", "Low", "Low"),
                     confidence = c("High", "", "", "High", "Low", "Low"), downgrade_reason = "")
  rows[review_cols[1:6]] <- "No concerns"
  review <- confirm_domain_row(new_domain_review(), 7, "E", "Low", "Low", "old", "", "then")$review
  review <- confirm_domain_row(review, 7, "F", "Low", "High", "old", "reason", "then")$review
  candidates <- confidence_candidates(review, rows, "standard")
  expect_equal(candidates$key, "A")
  result <- accept_suggestions(review, new_decision_log(), candidates, "now")
  expect_equal(result$log$action, "accepted-suggestion")
  expect_equal(result$log$final, "High")
  expect_equal(result$review$records[1:2, ], review$records)
  expect_equal(nrow(confidence_candidates(result$review, rows, "standard")), 0)
})

test_that("Review shows its tick while current only when the queue is empty", {
  states <- get_stage_states("review", "data")
  expect_match(as.character(build_stage_buttons(states, 0)[[2]]), "Review ✓")
  expect_no_match(as.character(build_stage_buttons(states, 1)[[2]]), "✓")
  expect_no_match(as.character(build_stage_buttons(get_stage_states("data", NULL), 0)[[2]]), "✓")
})

test_that("demo acceptance waits for confirmation and records each comparison once", {
  withr::local_dir(app_path)
  suppressPackageStartupMessages(source("app.R", local = TRUE))
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-run_analysis` = 1)
    for (step_index in 1:3) session$flushReact()
    expect_match(output[["module_b-signals"]]$html, "Calculating...")
    session$elapse(500)
    expect_no_match(output[["module_b-signals"]]$html, "Calculating...")
    expect_match(output[["module_b-signals"]]$html, "Accept all suggested")
    count <- nrow(cinema_b$cinema_results()$merged)
    session$setInputs(`module_b-accept_all` = TRUE)
    expect_equal(cinema_b$domain_summaries()[["7"]]$done, 0)
    session$setInputs(`module_b-cancel_all` = 1)
    expect_equal(cinema_b$domain_summaries()[["7"]]$done, 0)
    session$setInputs(`module_b-accept_all` = TRUE)
    session$setInputs(`module_b-confirm_all` = 1)
    expect_equal(cinema_b$domain_summaries()[["7"]]$done, count)
    expect_equal(sum(cinema_b$decision_log()$action == "accepted-suggestion"), count)
    expect_match(output[["module_d-netgraph_plot_ui"]]$html, "Very low")
    session$setInputs(`module_d-netgraph_edge_color` = "mono")
    expect_no_match(output[["module_d-netgraph_plot_ui"]]$html, "edge-legend")
  })
})
