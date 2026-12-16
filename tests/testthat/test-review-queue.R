suppressPackageStartupMessages(library(shiny))
app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
for (file in c("_decisions.R", "_review.R", "_overview.R", "_queue.R", "_stages.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

comparisons <- c("A vs B", "A vs C", "B vs C")

test_that("every unresolved condition adds exactly one queue item", {
  queue <- build_review_queue(FALSE, FALSE, c("A vs C", "B vs C"), FALSE, comparisons, comparisons)
  expect_equal(queue$kind, paste0("R", 1:5))
  expect_equal(queue$n, c(1, 1, 2, 1, 3))
  expect_true(all(nchar(queue$label) <= 100))
  expect_match(queue$label[3], "2 comparisons")
  expect_match(queue$label[5], "3 comparisons")
  expect_equal(queue$target,
               c("overview/2/counts", "overview/2/conditions", "detail/2/2", "overview/4/delta",
                 "detail/1/7"))
  expect_equal(nrow(build_review_queue(TRUE, TRUE, character(), TRUE, character(), comparisons)), 0)
  none <- build_review_queue(TRUE, TRUE, character(), TRUE, character(), comparisons)
  expect_named(none, queue_columns)
})

test_that("items disappear one by one and plural labels follow the count", {
  only_one <- build_review_queue(TRUE, TRUE, "B vs C", TRUE, "A vs B", comparisons)
  expect_equal(only_one$kind, c("R3", "R5"))
  expect_match(only_one$label, "1 comparison\\.")
  expect_equal(only_one$target, c("detail/3/2", "detail/1/7"))
  expect_equal(build_review_queue(FALSE, TRUE, character(), TRUE, character(), comparisons)$kind,
               "R1")
  expect_equal(build_review_queue(TRUE, FALSE, character(), TRUE, character(), comparisons)$kind,
               "R2")
  expect_equal(build_review_queue(TRUE, TRUE, character(), FALSE, character(), comparisons)$kind,
               "R4")
})

test_that("unconfirmed risk of bias and indirectness rules each add one item", {
  queue <- build_review_queue(TRUE, TRUE, character(), TRUE, character(), comparisons,
                              d1_rule_pending = TRUE, d3_rule_pending = TRUE)
  expect_equal(queue$kind, c("R6", "R7"))
  expect_equal(queue$target, c("overview/1", "overview/3"))
  expect_true(all(nchar(queue$label) <= 90))
  expect_equal(build_review_queue(TRUE, TRUE, character(), TRUE, character(), comparisons,
                                  d3_rule_pending = TRUE)$kind, "R7")
})

test_that("imprecision, heterogeneity and incoherence each show the shared effect size", {
  for (d in 4:6) {
    html <- as.character(build_overview_ui("m", d))
    expect_match(html, if (d == 4) "m-delta\"" else paste0("m-delta_d", d))
    expect_match(html, "Apply to all comparisons")
    expect_no_match(html, "btn-primary")
  }
})

test_that("targets parse and a cell opened from an overview returns to it", {
  expect_equal(parse_target("detail/2/7"), list(view = "detail", row = 2L, domain = 7L))
  expect_equal(parse_target("overview/4/delta"),
               list(view = "overview", domain = 4L, field = "delta"))
  expect_null(parse_target("overview/2")$field)
  expect_equal(confirm_destination("d4"), "d4")
  expect_equal(confirm_destination("table"), "table")
  expect_equal(confirm_destination(NULL), "table")
  expect_equal(confirm_destination("detail"), "table")
})

test_that("open marks cover only provisional ROB-MEN rows and unconfirmed confidence", {
  marks <- get_open_marks(comparisons, "A vs C", c("A vs B", "A vs C"))
  expect_equal(which(marks[, 2]), 2)
  expect_equal(which(marks[, 7]), 1:2)
  expect_false(any(marks[, c(1, 3:6)]))
})

test_that("accepting suggestions logs one row per comparison and confirms them", {
  confirmed <- add_confirmed(new_confirmed(), 7, "A vs B")
  expect_identical(add_confirmed(confirmed, 7, "A vs B"), confirmed)
  accepted <- accept_suggestions(confirmed, new_decision_log(), comparisons[2:3],
                                 c("Low", "High"), "2026-12-16T00:00:00Z")
  expect_equal(nrow(accepted$log), 2)
  expect_equal(accepted$log$action, rep("Accepted suggestion", 2))
  expect_equal(accepted$log$final, c("Low", "High"))
  expect_true(all(has_confirmed(accepted$confirmed, 7, comparisons)))
  expect_false(any(has_confirmed(accepted$confirmed, 2, comparisons)))
  empty <- accept_suggestions(confirmed, new_decision_log(), character(), character(), "t")
  expect_equal(nrow(empty$log), 0)
})

test_that("the Review stage shows the open count only once it is unlocked", {
  locked <- get_stage_states("data", character())
  expect_no_match(as.character(build_stage_buttons(locked, 4)), "·")
  open <- get_stage_states("review", "data")
  html <- paste(as.character(build_stage_buttons(open, 4)), collapse = "")
  expect_match(html, "3 Review · 4")
  expect_no_match(paste(as.character(build_stage_buttons(open, 0)), collapse = ""), "·")
})

test_that("the first Run builds the queue, and Accept all suggested can be undone", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    queue <- cinema_b$review_queue()
    expect_true(all(c("R1", "R2", "R4", "R5", "R6", "R7") %in% queue$kind))
    expect_equal(queue$n[queue$kind == "R5"], 3)
    expect_match(paste(output$steps$html, collapse = ""), sprintf("3 Review · %d", nrow(queue)))
    expect_match(output[["module_b-queue"]]$html, "Needs your judgement")
    expect_match(output[["module_b-queue"]]$html, "Next item")
    expect_match(output[["module_b-signals"]]$html, "Accept all suggested")
    expect_match(output[["module_b-signals"]]$html, "Needs your judgement")

    html <- function(d) paste(output[[paste0("module_b-ov", d)]]$html, collapse = "")
    expect_match(html(1), "Contribution by risk of bias")
    expect_match(html(2), "Studies in review")
    expect_match(html(2), "module_c-n_sr_k_")
    expect_match(html(2), "Confirm study counts")
    expect_match(html(3), "Contribution by indirectness")
    expect_match(html(5), "Current judgement")
    expect_match(html(6), "Overall incoherence test")
    expect_no_match(output[["module_b-signals"]]$html, "Global incoherence")
    expect_equal(lengths(regmatches(html(4), gregexpr("btn-primary", html(4)))), 0)

    counts <- robmen_c$study_counts()
    direct <- which(counts$reported > 0)[1]
    expect_match(html(2), counts$input_id[direct], fixed = TRUE)
    do.call(session$setInputs, stats::setNames(list(counts$reported[direct] + 2),
                                               counts$input_id[direct]))
    expect_true(counts$comp_key[direct] %in% robmen_c$review_state()$provisional_keys)
    queue <- cinema_b$review_queue()
    expect_equal(queue$kind, c("R1", "R2", "R3", "R6", "R7", "R4", "R5"))
    expect_equal(queue$n[3], 1)
    row <- as.integer(parse_target(queue$target[3])$row)
    expect_equal(sub(" vs ", ":", cinema_b$cinema_results()$merged$comparison[row]),
                 counts$comp_key[direct])
    domain2 <- cinema_b$cinema_results()$merged$reporting_bias[row]
    session$setInputs(`module_b-open` = c(row, 2), `module_b-view` = "table")
    session$setInputs(`module_b-confirm` = list(row = row, domain = 2, value = domain2,
                                                reason = ""))
    expect_false("R3" %in% cinema_b$review_queue()$kind)

    session$setInputs(`module_b-confirm_counts` = 1)
    session$setInputs(`module_b-confirm_questions` = 1)
    session$setInputs(`module_b-apply_d4` = 1)
    expect_false(any(c("R1", "R2", "R4") %in% cinema_b$review_queue()$kind))
    expect_true(all(c("R6", "R7") %in% cinema_b$review_queue()$kind))
    session$setInputs(`module_b-apply_d1` = 1, `module_b-apply_d3` = 1)
    expect_false(any(c("R6", "R7") %in% cinema_b$review_queue()$kind))

    session$setInputs(`module_b-accept_all` = TRUE)
    session$setInputs(`module_b-accept_apply` = 1)
    log <- cinema_b$decision_log()
    expect_equal(log$action, rep("Accepted suggestion", 3))
    expect_equal(log$item, rep("Confidence", 3))
    expect_false("R5" %in% cinema_b$review_queue()$kind)
    expect_no_match(output[["module_b-signals"]]$html, "Accept all suggested")

    session$setInputs(`module_b-undo` = 2)
    expect_equal(cinema_b$review_queue()$n[cinema_b$review_queue()$kind == "R5"], 3)
    expect_equal(tail(cinema_b$decision_log()$action, 3), rep("Undo", 3))

    session$setInputs(`module_b-open` = c(1, 7), `module_b-view` = "table")
    session$setInputs(`module_b-confirm` = list(row = 1, domain = 7,
                                                value = cinema_b$cinema_results()$merged$confidence[1],
                                                reason = ""))
    expect_equal(cinema_b$review_queue()$n[cinema_b$review_queue()$kind == "R5"], 2)

    for (run in 2) {
      session$setInputs(`module_a-run_analysis` = run)
      for (i in 1:3) session$flushReact()
    }
    expect_equal(cinema_b$review_queue()$n[cinema_b$review_queue()$kind == "R5"], 3)
    expect_true(all(c("R1", "R4") %in% cinema_b$review_queue()$kind))
  })
})
