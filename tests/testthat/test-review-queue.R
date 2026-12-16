suppressPackageStartupMessages(library(shiny))
app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
for (file in c("utils.R", "_decisions.R", "_review.R", "_overview.R", "_reporting_ratings.R",
               "_queue.R", "_stages.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

comparisons <- c("A vs B", "A vs C", "B vs C")

test_that("every unresolved condition adds exactly one queue item", {
  queue <- build_review_queue(FALSE, FALSE, c("A vs C", "B vs C"), FALSE, comparisons, comparisons)
  expect_equal(queue$kind, c("R1", "R3", "R4", "R5"))
  expect_equal(queue$n, c(1, 2, 1, 3))
  expect_true(all(nchar(queue$label) <= 90))
  expect_equal(queue$label[2], "Check the reporting bias ratings for 2 comparisons.")
  expect_match(queue$label[4], "3 comparisons")
  expect_equal(queue$target,
               c("overview/2/reporting", "overview/2/ratings", "overview/4/delta",
                 "detail/1/7"))
  expect_equal(nrow(build_review_queue(TRUE, TRUE, character(), TRUE, character(), comparisons)), 0)
  none <- build_review_queue(TRUE, TRUE, character(), TRUE, character(), comparisons)
  expect_named(none, queue_columns)
})

test_that("items disappear one by one and plural labels follow the count", {
  only_one <- build_review_queue(TRUE, TRUE, "B vs C", TRUE, "A vs B", comparisons)
  expect_equal(only_one$kind, c("R3", "R5"))
  expect_match(only_one$label, "1 comparison\\.")
  expect_equal(only_one$target, c("overview/2/ratings", "detail/1/7"))
  expect_equal(build_review_queue(FALSE, TRUE, character(), TRUE, character(), comparisons)$kind,
               "R1")
  expect_equal(build_review_queue(TRUE, FALSE, character(), TRUE, character(), comparisons)$kind,
               "R1")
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

test_that("open marks cover unconfirmed reporting bias and unconfirmed confidence", {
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

test_that("confirming reporting bias ratings logs one row per comparison", {
  accepted <- accept_suggestions(new_confirmed(), new_decision_log(), comparisons,
                                 rep("No concerns", 3), "t", domain = 2,
                                 item = "D2: Reporting bias")
  expect_equal(nrow(accepted$log), 3)
  expect_equal(accepted$log$item, rep("D2: Reporting bias", 3))
  expect_true(all(has_confirmed(accepted$confirmed, 2, comparisons)))
  expect_false(any(has_confirmed(accepted$confirmed, 7, comparisons)))
  both <- add_confirmed(accepted$confirmed, 7, "A vs B")
  expect_equal(nrow(drop_confirmed(both, 2)), 1)
  expect_true(has_confirmed(drop_confirmed(both, 2), 7, "A vs B"))
})

test_that("the ratings block lists each comparison and the threshold sensitivity", {
  robmen <- data.frame(comparison = c("B vs A", "A vs C"), evidence_type = c("mixed", "indirect"),
    pct_biased_fav_t1 = c(20, 0), pct_biased_fav_t2 = c(0, 0),
    contribution_eval = c("Substantial contribution from bias \u2013 favouring one treatment",
                          "No substantial contribution from bias"),
    sse_eval = c("Could not be judged", "No evidence of small-study effects"))
  auto <- data.frame(comparison = c("B vs A", "A vs C"),
    contrib_auto = robmen$contribution_eval,
    sse_auto = c("Could not be judged",
                 "Evidence of small-study effects \u2013 not reinforcing biased contribution"))
  rating_rows <- build_rating_rows(c("A vs B", "A vs C"), robmen, auto)
  expect_equal(rating_rows$evidence, c("Mixed or direct", "Indirect only"))
  expect_equal(rating_rows$contribution[1], "20% favouring B · 0% favouring A")
  # The favoured treatment is named: 20% of the biased contribution favours B.
  expect_equal(rating_rows$contribution_eval, c("Substantial, favouring B", "No substantial"))
  expect_equal(rating_rows$is_contribution_suggested, c(TRUE, TRUE))
  expect_equal(rating_rows$is_sse_suggested, c(TRUE, FALSE))
  expect_equal(describe_sensitivity(c(`10` = 2L, `20` = 1L)),
               "At 10 pp: 2 ratings change · At 20 pp: 1 rating changes.")

  rows <- data.frame(comparison = c("A vs B", "A vs C"),
                     reporting_bias = c("Some concerns", "No concerns"))
  evidence <- list(list(auto = rep("Some concerns", 7)), list(auto = rep("No concerns", 7)))
  open <- get_open_marks(rows$comparison, "A vs B", character())
  html <- as.character(build_overview_body(NS("m"), 2, rows, evidence, open,
    ratings = list(rows = rating_rows, changes = c(`10` = 0L, `20` = 1L), n_provisional = 1L)))
  expect_match(html, "Ratings for each comparison")
  expect_match(html, "At 10 pp: 0 ratings change · At 20 pp: 1 rating changes.", fixed = TRUE)
  expect_match(html, "1 comparison rest on a provisional")
  expect_equal(lengths(regmatches(html, gregexpr("Suggested", html))), 3)
  expect_match(html, "m-confirm_ratings")
  expect_match(html, "Confirm reporting bias")
  expect_no_match(html, "btn-primary")
  expect_equal(lengths(regmatches(html, gregexpr("open-mark", html))), 1)
  closed <- get_open_marks(rows$comparison, character(), character())
  done <- as.character(build_overview_body(NS("m"), 2, rows, evidence, closed))
  expect_no_match(done, "m-confirm_ratings")
  expect_match(done, "All ratings confirmed.")
})

test_that("the Review stage shows the open count only once it is unlocked", {
  locked <- get_stage_states("data", character())
  expect_no_match(as.character(build_stage_buttons(locked, 4)), "·")
  open <- get_stage_states("review", "data")
  html <- paste(as.character(build_stage_buttons(open, 4)), collapse = "")
  expect_match(html, "Review · 4 left")
  expect_no_match(paste(as.character(build_stage_buttons(open, 0)), collapse = ""), "·")
  left_review <- get_stage_states("export", c("data", "review"))
  expect_no_match(as.character(tagList(build_stage_buttons(left_review, 5))),
                  "✓\\s*Review")
  expect_match(as.character(tagList(build_stage_buttons(left_review, 0))),
               "done\"[^>]*>\\s*✓\\s*Review")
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
    expect_true(all(c("R1", "R4", "R5", "R6", "R7") %in% queue$kind))
    expect_equal(queue$n[queue$kind == "R5"], 3)
    expect_match(paste(output$steps$html, collapse = ""), sprintf("Review · %d left", nrow(queue)))
    expect_match(output[["module_b-queue"]]$html, "Needs your judgement")
    expect_match(output[["module_b-queue"]]$html, "Next item")
    expect_match(output[["module_b-signals"]]$html, "Accept all suggested")
    expect_match(output[["module_b-signals"]]$html, "Needs your judgement")

    html <- function(d) paste(output[[paste0("module_b-ov", d)]]$html, collapse = "")
    expect_match(html(1), "Contribution by risk of bias")
    expect_match(html(2), "Studies in review")
    expect_match(html(2), "module_c-n_sr_k_")
    expect_match(html(2), "Confirm reporting bias")
    expect_match(html(2), "Ratings for each comparison")
    expect_match(html(2), "At 10 pp: \\d+ ratings? changes? · At 20 pp:")
    expect_match(html(2), "module_b-confirm_ratings")
    expect_match(html(3), "Contribution by indirectness")
    expect_match(html(5), "Estimate \\(95% CI\\)")
    expect_no_match(html(5), "Current judgement")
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
    expect_equal(queue$kind, c("R1", "R3", "R6", "R7", "R4", "R5"))
    expect_equal(queue$n[2], 3)
    expect_equal(queue$target[2], "overview/2/ratings")
    expect_match(html(2), "1 comparison rest on a provisional")
    merged <- cinema_b$cinema_results()$merged
    row <- match(counts$comp_key[direct], sub(" vs ", ":", merged$comparison))
    session$setInputs(`module_b-open` = c(row, 2), `module_b-view` = "table")
    session$setInputs(`module_b-confirm` = list(row = row, domain = 2,
                                                value = merged$reporting_bias[row], reason = ""))
    expect_equal(cinema_b$review_queue()$n[cinema_b$review_queue()$kind == "R3"], 2)

    session$setInputs(`module_b-confirm_reporting` = 1)
    session$setInputs(`module_b-apply_d4` = 1)
    expect_false(any(c("R1", "R4") %in% cinema_b$review_queue()$kind))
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

    n_open <- function() {
      queue <- cinema_b$review_queue()
      sum(queue$n[queue$kind == "R3"])
    }
    expect_equal(n_open(), 3)
    n_log <- nrow(cinema_b$decision_log())
    session$setInputs(`module_b-confirm_ratings` = 1)
    log <- cinema_b$decision_log()
    expect_equal(nrow(log), n_log + 3)
    expect_equal(tail(log$item, 3), rep("D2: Reporting bias", 3))
    expect_equal(tail(log$action, 3), rep("Accepted suggestion", 3))
    expect_equal(n_open(), 0)
    expect_match(html(2), "All ratings confirmed.")

    session$setInputs(`module_b-undo` = 4)
    expect_equal(n_open(), 3)
    expect_equal(tail(cinema_b$decision_log()$action, 3), rep("Undo", 3))

    session$setInputs(`module_b-confirm_ratings` = 2)
    expect_equal(n_open(), 0)
    session$setInputs(`module_c-q_grey` = "no")
    expect_equal(n_open(), 3)
  })
})

test_that("the legend shows only the marks present", {
  expect_null(build_legend(FALSE, FALSE))
  expect_equal(as.character(build_legend(TRUE, FALSE)), "<p>✎ changed by you</p>")
  expect_equal(as.character(build_legend(FALSE, TRUE)), "<p>● needs your judgement</p>")
  expect_match(as.character(build_legend(TRUE, TRUE)), "✎ changed by you · ● needs")
})

test_that("a changed cell hides the open dot in the flags", {
  flags <- get_mark_flags(c("A", "B"), c("A", "A"), c(TRUE, TRUE))
  expect_true(flags$has_changed)
  expect_false(get_mark_flags("A", "A", FALSE)$has_changed)
  expect_false(get_mark_flags("B", "A", TRUE)$has_open)
  expect_true(get_mark_flags("A", "A", TRUE)$has_open)
  expect_false(get_mark_flags(character(), character())$has_open)
})

test_that("an overview shows one judgement column and the rule only after a change", {
  rows <- data.frame(comparison = c("A vs B", "A vs C"),
                     within_study_bias = c("No concerns", "Major concerns"))
  evidence <- list(list(auto = rep("No concerns", 7)), list(auto = rep("No concerns", 7)))
  ns <- NS("m")
  html <- as.character(build_overview_table(ns, 1, rows, evidence))
  expect_match(html, "Judgement")
  expect_no_match(html, "Suggested|Current judgement")
  expect_equal(lengths(regmatches(html, gregexpr("Rule: No concerns", html))), 1)
  expect_match(html, "✎ changed by you")
  expect_no_match(html, "needs your judgement")
  none <- as.character(build_overview_table(ns, 1, rows[1, ], evidence[1]))
  expect_no_match(none, "✎|Rule:|needs your")
})

test_that("only reporting bias offers Set all ratings", {
  has_set_all <- function(d) any(grepl("Set all", as.character(build_overview_tools(NS("m"), d, 0))))
  expect_equal(vapply(1:6, has_set_all, logical(1)), c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("queue items focus the control that belongs to them", {
  expect_equal(get_focus_target("reporting")$id, "reporting")
  expect_equal(get_focus_target("delta")$id, "delta")
  expect_equal(get_focus_target("ratings")$id, "ratings")
  expect_null(get_focus_target("nothing"))
})

test_that("Yes / No / Not sure map to the old logical conditions", {
  expect_equal(unlist(read_answers()), c(no_grey_lit = FALSE, prior_pub_bias = FALSE,
                                         registration = FALSE, unpub_consistent = FALSE))
  expect_true(read_answers(grey = "no")$no_grey_lit)
  expect_false(read_answers(grey = "yes")$no_grey_lit)
  expect_false(read_answers(grey = "unsure")$no_grey_lit)
  expect_true(read_answers(pub_bias = "yes")$prior_pub_bias)
  expect_false(read_answers(pub_bias = "no")$prior_pub_bias)
  expect_true(read_answers(registration = "yes")$registration)
  expect_false(read_answers(registration = "unsure")$registration)
  expect_true(read_answers(unpublished = "yes")$unpub_consistent)
  expect_false(read_answers(unpublished = "no")$unpub_consistent)
  expect_false(read_answers(unpublished = "none")$unpub_consistent)
  expect_equal(write_answer(TRUE, "no"), "no")
  expect_equal(write_answer(NULL), "unsure")
  expect_equal(write_answer(FALSE, default_answer = "none"), "none")
  expect_true(all(nchar(question_labels) <= 70))
})

test_that("the reporting bias summary counts each rating", {
  html <- as.character(build_rating_summary(c("No concerns", "No concerns", "Major concerns")))
  expect_match(html, "With these answers: 2 No concerns · 0 Some · 1 Major.", fixed = TRUE)
})

test_that("asset URLs carry the file time so browsers fetch updated styles", {
  expect_match(versioned_asset("shell.css", file.path(app_dir, "www")), "^shell\\.css\\?v=\\d{14}$")
  expect_identical(versioned_asset("missing.css", tempdir()), "missing.css")
})
