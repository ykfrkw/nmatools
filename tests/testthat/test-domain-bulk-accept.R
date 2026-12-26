# Tests for the one-click acceptance of the suggested judgements in Indirectness,
# Imprecision, Heterogeneity and Incoherence: only open rows with a suggestion are
# confirmed, each is logged, changed rows stay, rows without a suggestion stay
# open, and domains 1, 2 and 7 are not affected.

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)
suppressPackageStartupMessages(library(shiny))

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
for (file in c("utils.R", "_decisions.R", "_review.R", "_robmen_staged.R",
               "_robmen_staged_rows.R", "_review_file.R", "_domain_staged.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

TIME <- "2026-12-18T00:00:00Z"
bulk_rows <- data.frame(
  comparison = c("A vs B", "A vs C", "B vs C", "B vs D"),
  suggestion = c("No concerns", "Some concerns", "Not assessed", "Major concerns"),
  basis = paste("delta 1 |", c("No concerns", "Some concerns", "Not assessed", "Major concerns")),
  stringsAsFactors = FALSE)

test_that("only domains 3 to 6 offer the bulk accept", {
  review <- new_domain_review()
  expect_equal(BULK_DOMAINS, 3:6)
  for (domain in c(1L, 7L)) {
    expect_equal(nrow(get_bulk_candidates(review, domain, bulk_rows)), 0)
    result <- accept_domain_suggestions(review, domain, bulk_rows, TIME)
    expect_identical(result$review, review)
  }
})

test_that("bulk accept confirms open rows with a suggestion and leaves the others", {
  review <- new_domain_review()
  # A change made by hand and a row without a suggestion in the choices.
  review <- confirm_domain_row(review, 4, "B vs D", "Some concerns", "Major concerns",
                               bulk_rows$basis[4], "Wide interval", TIME)$review
  result <- accept_domain_suggestions(review, 4, bulk_rows, TIME)
  expect_equal(result$accepted$comparison, c("A vs B", "A vs C"))
  records <- get_domain_records(result$review, 4)
  expect_setequal(records$key, c("A vs B", "A vs C", "B vs D"))
  expect_equal(records$status[match(c("A vs B", "A vs C"), records$key)], c("ok", "ok"))
  changed <- get_domain_record(result$review, 4, "B vs D")
  expect_equal(c(changed$value, changed$status, changed$reason),
               c("Some concerns", "changed", "Wide interval"))
  status <- get_domain_status(result$review, 4, bulk_rows$comparison, bulk_rows$basis)
  expect_equal(status, c("ok", "ok", "todo", "changed"))
  expect_false(summarise_domain(status)$is_done)
  # Doing it again changes nothing: confirmed rows are never overwritten.
  again <- accept_domain_suggestions(result$review, 4, bulk_rows, TIME)
  expect_equal(nrow(again$accepted), 0)
  expect_identical(again$review, result$review)
})

test_that("a row confirmed as suggested is accepted again only when its basis moved", {
  review <- accept_domain_suggestions(new_domain_review(), 5, bulk_rows, TIME)$review
  moved <- transform(bulk_rows, basis = sub("delta 1", "delta 2", basis))
  expect_equal(nrow(get_bulk_candidates(review, 5, bulk_rows)), 0)
  expect_equal(get_bulk_candidates(review, 5, moved)$comparison,
               c("A vs B", "A vs C", "B vs D"))
  # An own change that now needs a second look is left to the person.
  review <- confirm_domain_row(review, 5, "A vs B", "Major concerns", "No concerns",
                               bulk_rows$basis[1], "Outlier", TIME)$review
  expect_equal(get_bulk_candidates(review, 5, moved)$comparison, c("A vs C", "B vs D"))
})

test_that("the bulk summary counts rows ready and rows that need a person", {
  review <- new_domain_review()
  # delta_rows is built by the server; the summary only needs these columns.
  source(file.path(app_dir, "modules", "_domain_staged_server.R"), local = TRUE,
         encoding = "UTF-8")
  summary <- get_bulk_summary(review, 4, bulk_rows)
  expect_equal(summary, list(is_available = TRUE, n_ready = 3L, n_manual = 1L))
  expect_false(get_bulk_summary(review, 1, bulk_rows)$is_available)
})

test_that("the button in the running app confirms, logs, saves and loads like row by row", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  saved_path <- tempfile(fileext = ".json")
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    rows <- cinema_b$cinema_results()$merged
    # A change by hand first: the bulk accept must not touch it.
    other <- setdiff(get_choices(4), rows$imprecision[1])[1]
    session$setInputs(`module_b-domain_confirm` = list(domain = 4, key = rows$comparison[1],
                                                       value = other, reason = "Wide CI",
                                                       nonce = "hand"))
    session$setInputs(`module_b-domain_accept_all` = list(domain = 4, nonce = 1))
    summary <- cinema_b$domain_summaries()
    expect_true(summary[["4"]]$is_done)
    for (domain in c("1", "7")) expect_gt(summary[[domain]]$left, 0)
    log <- cinema_b$decision_log()
    accepted <- log[log$action == "Accepted suggestion", ]
    expect_equal(nrow(accepted), nrow(rows) - 1)
    expect_true(all(accepted$item == "D4: Imprecision"))
    expect_false(rows$comparison[1] %in% accepted$comparison)
    expect_equal(accepted$automatic, accepted$final)
    expect_equal(cinema_b$cinema_results()$merged$imprecision_reason[1], "Wide CI")
    # Domain 1 and 7 ignore the event.
    session$setInputs(`module_b-domain_accept_all` = list(domain = 1, nonce = 2))
    session$setInputs(`module_b-domain_accept_all` = list(domain = 7, nonce = 3))
    expect_gt(cinema_b$domain_summaries()[["1"]]$left, 0)
    expect_gt(cinema_b$domain_summaries()[["7"]]$left, 0)
    file.copy(output$`module_b-review_save`, saved_path)
  })
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    session$setInputs(`module_b-review_load` = list(datapath = saved_path, name = "review.json"))
    session$flushReact()
    expect_true(cinema_b$domain_summaries()[["4"]]$is_done)
  })
})

test_that("a network without study ratings gets a suggested confidence only from the person", {
  skip_if_not_installed("netmeta")
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  arms <- load_w2i()
  arms$rob <- NULL
  path <- tempfile(fileext = ".csv")
  write.csv(data.frame(studlab = arms$id, treat = arms$t, n = arms$n, event = arms$r), path,
            row.names = FALSE)
  data <- convert_binary(normalize_injected_data(read.csv(path), "binary"), "OR")
  expect_true(all(is.na(data$data$rob)))
  shiny::testServer(make_server(list(result = data, format = "binary", effect_measure = "OR")), {
    session$flushReact()
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    merged <- function() cinema_b$cinema_results()$merged
    expect_true(all(merged()$within_study_bias == "Not assessed"))
    expect_true(all(merged()$suggested_confidence == "Not set"))
    session$setInputs(`module_b-domain_rule` = list(domain = 1, value = "average", nonce = 1))
    session$setInputs(`module_b-domain_confirm` = list(
      domain = 1, key = merged()$comparison[1], value = "Some concerns",
      reason = "Rated outside the app", nonce = 2))
    expect_true(all(merged()$indirectness == "Not assessed"))
    expect_true(all(merged()$suggested_confidence == "Not set"))
    session$setInputs(`module_b-domain_rule` = list(domain = 3, value = "average", nonce = 3))
    session$setInputs(`module_b-domain_confirm` = list(
      domain = 3, key = merged()$comparison[1], value = "No concerns",
      reason = "All trials match the question", nonce = 4))
    expect_true(merged()$suggested_confidence[1] %in% get_choices(7))
    expect_equal(merged()$suggested_confidence[-1], rep("Not set", nrow(merged()) - 1))
  })
})
