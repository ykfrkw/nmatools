# Purpose: Verify plain wording, the delta help and the in-panel busy state of Confirm.
# Inputs: App source files and the overview/review UI builders.
# Outputs: testthat expectations.
# Depends: shiny, testthat, _overview.R, _review.R.

suppressPackageStartupMessages(library(shiny))
app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
for (file in c("_overview.R", "_review.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

read_app_file <- function(...) paste(readLines(file.path(app_dir, ...), warn = FALSE, encoding = "UTF-8"),
                                     collapse = "\n")
app_files <- list.files(app_dir, pattern = "\\.(R|js)$", recursive = TRUE, full.names = TRUE)

test_that("no internal wording is left in the UI sources", {
  banned <- c("SIDE test", "domains 4–6", "Decided by the rule", "NMA 95% CI", "How this page works</h3>")
  for (file in app_files) {
    text <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    for (phrase in banned) expect_false(grepl(phrase, text, fixed = TRUE), info = paste(basename(file), phrase))
  }
  expect_match(read_app_file("modules", "module_B_cinema.R"), "Network estimate, 95% CI", fixed = TRUE)
  expect_match(read_app_file("modules", "module_B_cinema.R"), "odds ratio", fixed = TRUE)
  expect_match(read_app_file("www", "domain_staged.js"), "Judged by the rule you chose", fixed = TRUE)
})

test_that("the delta box is one line with a help holding the explanation", {
  note <- as.character(build_delta_note(1.2, "OR"))
  expect_match(note, "<details class=\"help\"", fixed = TRUE)
  expect_match(note, "One value for imprecision, heterogeneity and incoherence")
  expect_match(note, "a ratio such as 1.2", fixed = TRUE)
  outside_help <- sub("<details.*</details>", "", note)
  expect_no_match(outside_help, "One value for")
})

test_that("the shortcut list names the number keys", {
  # The review screen draws every domain screen, so it needs all modules of the app.
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  html <- as.character(build_review_ui("m"))
  expect_match(html, "1–3 (1–4 for Confidence) choose a judgement", fixed = TRUE)
})

test_that("Confirm shows Calculating in the panel and locks the row's buttons", {
  common <- read_app_file("www", "staged_common.js")
  expect_match(common, "Calculating…", fixed = TRUE)
  expect_match(common, ".bigconfirm:not(:disabled), .judgement-choice button:not(:disabled)", fixed = TRUE)
  # Only buttons it turned off come back, so a Confirm waiting for a reason stays off.
  expect_match(common, "data-calc-off", fixed = TRUE)
  expect_match(common, "CONFIRM_RETRY_MS", fixed = TRUE)
  for (file in c("domain_staged_panel.js", "robmen.js")) {
    expect_match(read_app_file("www", file), "setCalculating(", fixed = TRUE, info = file)
  }
  expect_match(read_app_file("www", "judgement_choice.js"), "is-calculating", fixed = TRUE)
  expect_match(read_app_file("www", "shell.css"), ".review .recalculating { opacity: 1; }", fixed = TRUE)
})
