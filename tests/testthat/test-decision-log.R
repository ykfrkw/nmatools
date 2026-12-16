module_dir <- system.file("app", "modules", package = "nmatools")
if (!nzchar(module_dir)) module_dir <- testthat::test_path("..", "..", "inst", "app", "modules")
source(file.path(module_dir, "_decisions.R"), local = TRUE)
source(file.path(module_dir, "_export_helpers.R"), local = TRUE)
`%>%` <- dplyr::`%>%`

test_that("only changed ratings with reasons take effect", {
  expect_true(is_valid_override("Low", "High", "Evidence"))
  expect_false(is_valid_override("Low", "Low", "Evidence"))
  expect_false(is_valid_override("Low", "(auto)", "Evidence"))
  expect_false(is_valid_override("Low", NULL, NULL))
  for (reason in list(NULL, NA_character_, "", " \t ")) {
    expect_false(is_valid_override("Low", "High", reason))
    expect_equal(resolve_rating("Low", "High", reason), "Low")
    expect_equal(resolve_rating("Low", "High", reason, TRUE), "")
  }
  expect_equal(resolve_rating("Low", "Low", "", TRUE), "Low")
  expect_equal(resolve_rating("Low", "", "Evidence", TRUE), "Low")
  expect_equal(resolve_rating("Low", NULL, "", TRUE), "Low")
})

add_choice <- function(log, choice, reason = "", comparison = "A vs B") {
  append_decision(log, "2026-12-16T00:00:00Z", comparison, "Confidence", "Low", choice, reason)
}

test_that("the last applied choice and reason are tracked per comparison and item", {
  empty <- new_decision_log()
  expect_identical(add_choice(empty, "High"), empty)
  expect_identical(add_choice(empty, ""), empty)
  log <- add_choice(empty, "High", "Evidence")
  expect_equal(log$action, "Override")
  log <- add_choice(log, "Moderate", "Evidence")
  log <- add_choice(log, "Moderate", "Revised")
  log <- add_choice(log, "High", "Other", "A vs C")
  expect_identical(add_choice(log, "Moderate", "Revised"), log)
  expect_equal(log$final, c("High", "Moderate", "Moderate", "High"))
  for (choice in c("", "(auto)", "Low")) {
    reverted <- add_choice(log, choice)
    expect_equal(reverted$action[5], "Reverted to automatic")
    expect_equal(reverted$final[5], "Low")
    expect_identical(add_choice(reverted, choice), reverted)
  }
})

test_that("both summary formats include the decision table even without changes", {
  for (log in list(new_decision_log(), add_choice(new_decision_log(), "High", "Evidence"))) {
    expected <- if (nrow(log)) "Evidence" else "No manual changes were made."
    xlsx <- tempfile(fileext = ".xlsx")
    docx <- tempfile(fileext = ".docx")
    df <- data.frame(Comparison = "A vs B")
    write_table_xlsx(df, xlsx, decision_log = log)
    expect_equal(openxlsx::getSheetNames(xlsx), c("Table", "Decision log"))
    rows <- openxlsx::read.xlsx(xlsx, sheet = "Decision log")
    expect_equal(nrow(rows), 1L)
    expect_true(expected %in% unlist(rows))
    write_landscape_table_docx(df, docx, decision_log = log)
    content <- officer::docx_summary(officer::read_docx(docx))
    expect_true("Decision log" %in% content$text)
    expect_true(expected %in% content$text[content$content_type == "table cell"])
  }
})

test_that("the bundle supplies missing formats when summaries are deselected", {
  stage <- tempfile()
  dir.create(stage)
  log <- new_decision_log()
  files <- write_missing_logs(stage, log, character())
  expect_setequal(files, c("decision_log.docx", "decision_log.xlsx"))
  expect_true(all(file.exists(file.path(stage, files))))
  summaries <- paste0("cinema_summary_20261216.", c("docx", "xlsx"))
  expect_length(write_missing_logs(stage, log, summaries), 0)
})
