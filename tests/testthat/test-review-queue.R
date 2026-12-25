suppressPackageStartupMessages(library(shiny))
app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
for (file in c("utils.R", "_decisions.R", "_review.R", "_overview.R", "_reporting_ratings.R",
               "_queue.R", "_stages.R", "_robmen_staged.R", "_robmen_staged_rows.R",
               "_review_file.R", "_robmen_staged_ui.R", "_domain_staged.R",
               "_judgement_choice.R", "_domain_staged_ui.R", "_domain_tabs.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

comparisons <- c("A vs B", "A vs C", "B vs C")

summary_of <- function(n, done = 0L, is_rule_pending = FALSE) {
  status <- c(rep("ok", done), rep("todo", n - done))
  summarise_domain(status, is_rule_pending)
}
open_summaries <- list(`1` = summary_of(3, is_rule_pending = TRUE), `3` = summary_of(3, 3),
                       `4` = summary_of(3, 1), `5` = summary_of(3, 3), `6` = summary_of(3, 3),
                       `7` = summary_of(3))

test_that("every unresolved condition adds exactly one queue item", {
  queue <- build_review_queue(FALSE, c("A vs C", "B vs C"), open_summaries)
  expect_equal(queue$kind, c("R6", "R1", "R3", "R4", "R5"))
  expect_equal(queue$n, c(4, 1, 2, 2, 3))
  expect_true(all(nchar(queue$label) <= 90))
  expect_equal(queue$label[3], "Check the reporting bias ratings for 2 comparisons.")
  expect_equal(queue$label[1], "Within-study bias: confirm the rule, then 3 comparisons.")
  expect_equal(queue$label[4], "Imprecision: confirm 2 comparisons.")
  expect_equal(queue$target,
               c("overview/1", "overview/2/reporting", "overview/2/ratings", "overview/4",
                 "overview/7"))
  done <- lapply(open_summaries, function(x) summary_of(3, 3))
  none <- build_review_queue(TRUE, character(), done)
  expect_equal(nrow(none), 0)
  expect_named(none, queue_columns)
})

test_that("items disappear one by one and plural labels follow the count", {
  summaries <- lapply(open_summaries, function(x) summary_of(3, 3))
  summaries$`7` <- summary_of(3, 2)
  only_one <- build_review_queue(TRUE, "B vs C", summaries)
  expect_equal(only_one$kind, c("R3", "R5"))
  expect_match(only_one$label, "1 comparison\\.")
  expect_equal(only_one$target, c("overview/2/ratings", "overview/7"))
  expect_equal(build_review_queue(FALSE, character(), summaries[-6])$kind, "R1")
})

test_that("every staged domain has one queue kind, in the order of the domain tabs", {
  expect_equal(DOMAIN_STEP_ORDER, 1:6)
  kinds <- unname(DOMAIN_QUEUE_KINDS[as.character(DOMAIN_STEP_ORDER[-2])])
  expect_equal(kinds, c("R6", "R7", "R4", "R8", "R9"))
  expect_equal(names(queue_titles), c("R6", "R1", "R3", "R7", "R4", "R8", "R9", "R5"))
  expect_equal(get_next_domain(get_domain_progress(open_summaries, NULL), 1L), 2L)
})

test_that("every domain screen is staged: rule or shared facts, rows, right panel", {
  for (d in c(1, 3:7)) {
    html <- as.character(build_overview_ui("m", d))
    expect_match(html, paste0("m-staged_d", d))
    expect_match(html, "rb-side")
    expect_match(html, paste0("m-staged_evidence_d", d))
    expect_no_match(html, "Apply to all comparisons")
    expect_no_match(html, "<input[^>]*delta")
    expect_equal(grepl("Confirm rule", html), d %in% c(1, 3))
    expect_equal(grepl("ds-rule-line", html), d %in% c(1, 3))
    expect_no_match(html, "<select")
    expect_equal(grepl(paste0("m-delta_note_d", d), html), d %in% 4:6)
  }
  expect_match(as.character(build_overview_ui("m", 1)), "m-d1_judgement")
  expect_match(as.character(build_overview_ui("m", 3)), "m-d3_agg_rule")
})

test_that("targets parse to the domain screen", {
  expect_equal(parse_target("overview/4"), list(view = "overview", domain = 4L, field = NULL))
  expect_equal(parse_target("overview/2/ratings")$field, "ratings")
})

test_that("open marks follow the comparisons that still need a person in each domain", {
  open <- list("A vs B", "A vs C", character(), character(), character(), character(),
               c("A vs B", "A vs C"))
  marks <- get_open_marks(comparisons, open)
  expect_equal(which(marks[, 1]), 1)
  expect_equal(which(marks[, 2]), 2)
  expect_equal(which(marks[, 7]), 1:2)
  expect_false(any(marks[, 3:6]))
})

test_that("the ROB-MEN texts name each comparison and the threshold sensitivity", {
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
})

test_that("the Review stage shows the open count only once it is unlocked", {
  locked <- get_stage_states("data", character())
  expect_no_match(as.character(build_stage_buttons(locked, 4)), "·")
  open <- get_stage_states("review", "data")
  html <- paste(as.character(build_stage_buttons(open, 4)), collapse = "")
  expect_match(html, "CINeMA / ROB-MEN · 4 left")
  expect_no_match(paste(as.character(build_stage_buttons(open, 0)), collapse = ""), "·")
  left_review <- get_stage_states("export", c("data", "review"))
  expect_no_match(as.character(tagList(build_stage_buttons(left_review, 5))),
                  "CINeMA / ROB-MEN ✓")
  expect_match(as.character(tagList(build_stage_buttons(left_review, 0))),
               "done\"[^>]*>\\s*CINeMA / ROB-MEN ✓")
})

test_that("the first Run builds the queue, and every domain is confirmed row by row", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    queue <- cinema_b$review_queue()
    expect_equal(queue$kind, c("R6", "R1", "R3", "R7", "R4", "R8", "R9", "R5"))
    expect_equal(queue$n[queue$kind == "R5"], 3)
    expect_equal(queue$n[queue$kind == "R6"], 4)  # three comparisons and the rule
    expect_match(paste(output$steps$html, collapse = ""), sprintf("CINeMA / ROB-MEN · %d left", nrow(queue)))
    expect_match(output[["module_b-queue"]]$html, "Needs your judgement")
    expect_match(output[["module_b-queue"]]$html, "Next: Within-study bias")
    # The table waits until every domain above is confirmed.
    expect_match(output[["module_b-signals"]]$html, "appears here when every domain above is confirmed")
    expect_no_match(output[["module_b-signals"]]$html, "Accept all suggested")
    expect_match(output[["module_b-tabs_d2"]]$html, "0 of 6 confirmed")
    expect_match(output[["module_b-tabs_d1"]]$html, "0 of 3 confirmed")
    expect_match(paste(output[["module_b-global_incoherence"]]$html, collapse = ""),
                 "Overall incoherence test")

    # Every rule, Average included, is confirmed once before its rows open.
    rows <- cinema_b$cinema_results()$merged
    confirm <- function(d, key, value, reason = "") {
      session$setInputs(`module_b-domain_confirm` = list(domain = d, key = key, value = value,
                                                         reason = reason, nonce = runif(1)))
    }
    expect_equal(cinema_b$domain_summaries()[["3"]]$left, nrow(rows) + 1L)
    expect_true(cinema_b$domain_summaries()[["1"]]$is_rule_pending)
    confirm(1, rows$comparison[1], rows$within_study_bias[1])
    expect_equal(cinema_b$domain_summaries()[["1"]]$done, 0)
    expect_true(cinema_b$domain_summaries()[["1"]]$is_rule_pending)
    session$setInputs(`module_b-domain_rule` = list(domain = 1, nonce = "rule"))
    expect_false(cinema_b$domain_summaries()[["1"]]$is_rule_pending)
    confirm(1, rows$comparison[1], rows$within_study_bias[1])
    expect_equal(cinema_b$review_queue()$n[cinema_b$review_queue()$kind == "R6"], 2)
    expect_equal(tail(cinema_b$decision_log()$action, 1), "Confirmed")

    # A changed judgement needs a reason and is kept as an override.
    other <- setdiff(get_choices(1), rows$within_study_bias[2])[1]
    confirm(1, rows$comparison[2], other)
    expect_equal(cinema_b$domain_summaries()[["1"]]$done, 1)
    confirm(1, rows$comparison[2], other, "Blinded outcome assessors")
    expect_equal(cinema_b$cinema_results()$merged$within_study_bias[2], other)
    expect_equal(cinema_b$cinema_results()$merged$within_study_bias_reason[2],
                 "Blinded outcome assessors")
    expect_equal(tail(cinema_b$decision_log()$action, 1), "Confirmed with change")

    # A new rule sends the confirmed rows back to "check again".
    session$setInputs(`module_b-d1_judgement` = "highest")
    summary <- cinema_b$domain_summaries()[["1"]]
    expect_true(summary$is_rule_pending)
    expect_equal(summary$done, 0)

    session$setInputs(`module_a-run_analysis` = 2)
    for (i in 1:3) session$flushReact()
    expect_equal(cinema_b$review_queue()$n[cinema_b$review_queue()$kind == "R5"], 3)
    expect_equal(cinema_b$domain_summaries()[["1"]]$done, 0)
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

test_that("queue items focus the control that belongs to them", {
  expect_equal(get_focus_target("reporting")$id, "reporting")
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

test_that("asset URLs carry the file time so browsers fetch updated styles", {
  expect_match(versioned_asset("shell.css", file.path(app_dir, "www")), "^shell\\.css\\?v=\\d{14}$")
  expect_identical(versioned_asset("missing.css", tempdir()), "missing.css")
})

test_that("the Next button sits on the first open row and moves down as rows finish", {
  done <- summary_of(3, 3)
  summaries <- list(`1` = done, `3` = summary_of(3), `4` = summary_of(3), `5` = done,
                    `6` = done, `7` = summary_of(3))
  seen <- c("R6", "R7", "R4", "R5")
  rows_of <- function(queue) {
    html <- as.character(build_queue_ui(NS("m"), queue, seen))
    regmatches(html, gregexpr("<li.*?</li>", html))[[1]]
  }
  rows <- rows_of(build_review_queue(TRUE, character(), summaries))
  expect_length(rows, 4)
  expect_match(rows[1], "✓")
  expect_no_match(rows[1], "m-next_item")
  expect_match(rows[2], "m-next_item")
  expect_match(rows[2], "Next: Indirectness")
  expect_equal(sum(grepl("m-next_item", rows)), 1)
  # The button comes before the label of its row.
  expect_lt(regexpr("m-next_item", rows[2]), regexpr("review-link", rows[2]))

  summaries$`3` <- done
  rows <- rows_of(build_review_queue(TRUE, character(), summaries))
  expect_match(rows[2], "✓")
  expect_no_match(rows[2], "m-next_item")
  expect_match(rows[3], "m-next_item")
  expect_match(rows[3], "Next: Imprecision")

  html <- as.character(build_queue_ui(NS("m"), new_queue(), seen))
  expect_equal(lengths(regmatches(html, gregexpr("m-next_item", html))), 1)
  expect_match(html, "Go to figures")
})

test_that("the confidence table is hidden until the queue is empty", {
  expect_match(as.character(build_signals_waiting()),
               "The confidence table appears here when every domain above is confirmed.")
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    expect_gt(nrow(cinema_b$review_queue()), 0)
    expect_no_match(output[["module_b-signals"]]$html, "Confidence in each comparison")
    session$setInputs(`module_b-accept_all` = TRUE)
    expect_equal(cinema_b$domain_summaries()[["7"]]$done, 0)
  })
})
