# Tests for the staged ROB-MEN review: within / across rules, confirmations,
# and saving / loading the judgements.

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

module_path <- function(file) {
  path <- testthat::test_path("..", "..", "inst", "app", "modules", file)
  if (file.exists(path)) path else system.file("app", "modules", file, package = "nmatools")
}
for (file in c("utils.R", "_robmen_auto.R", "_decisions.R", "_review.R", "_queue.R",
               "_reporting_ratings.R", "module_C_robmen.R", "_robmen_staged.R",
               "_robmen_staged_rows.R", "_review_file.R")) {
  source(module_path(file), local = TRUE, encoding = "UTF-8")
}

FAV_A <- "Suspected bias favouring A"
NO_CONTRIB <- ROBMEN_CONTRIB_LEVELS[1]
NO_SSE <- ROBMEN_SSE_LEVELS[1]

pair_frame <- function(...) {
  defaults <- list(comp_key = "A:B", t1 = "A", t2 = "B", group = "A", k = 7, n = 390,
                   k_sr = 8, n_sr = 450, across = ROBMEN_NO_BIAS, egger_p = NA_real_,
                   n_egger = 7L)
  as.data.frame(utils::modifyList(defaults, list(...)), stringsAsFactors = FALSE)
}

test_that("within asks only when studies are missing and never picks a direction itself", {
  none <- describe_missing(5, 280, 5, 280)
  expect_equal(none$missing_k, 0)
  expect_true(is.na(suggest_q1(none)))
  expect_equal(derive_within(NA, NA, "A", none$missing_k), ROBMEN_NO_BIAS)
  expect_equal(derive_within(NA, NA, "C", 0), "")

  small <- describe_missing(11, 820, 12, 860)
  expect_lt(small$share, ROBMEN_Q1_SMALL_SHARE)
  expect_equal(suggest_q1(small), "no")
  large <- describe_missing(7, 390, 8, 450)
  expect_equal(round(100 * large$share), 13)
  expect_equal(suggest_q1(large), "yes")
  expect_equal(suggest_q1(describe_missing(0, 0, 1, 60)), "yes")
  expect_equal(suggest_q1(describe_missing(19, NA, 20, NA)), "no")

  expect_true(is.na(suggest_q2("A", "B", NULL)))
  expect_equal(suggest_q2("A", "B", c("B", "A")), "B")
  expect_equal(derive_within("no", NA, "A", 1), ROBMEN_NO_BIAS)
  expect_true(is.na(derive_within("yes", NA, "A", 1)))
  expect_equal(derive_within("yes", "A", "B", 1), FAV_A)
})

test_that("across comes from the answers; Egger only flags a No bias answer with k >= 10", {
  review <- new_robmen_review()
  rows <- function(...) build_pair_rows(pair_frame(...), review, NULL, list())[[1]]
  flagged <- rows(k = 12, egger_p = 0.03, n_egger = 12L)
  expect_true(flagged$egger_flag)
  expect_true(flagged$is_closer)
  expect_equal(flagged$across_suggest, ROBMEN_NO_BIAS)
  expect_match(flagged$why, "Egger p = 0.03")
  suspected <- rows(k = 12, egger_p = 0.03, n_egger = 12L, across = FAV_A)
  expect_false(suspected$egger_flag)
  expect_equal(suspected$across_suggest, FAV_A)
  few <- rows(egger_p = 0.03, n_egger = 8L)
  expect_true(is.na(few$egger_p))
  expect_false(few$egger_flag)
  expect_equal(few$overall_table[[paste("", FAV_A, sep = "|")]], FAV_A)
  expect_equal(few$overall_table[[paste("Suspected bias favouring B", ROBMEN_NO_BIAS, sep = "|")]],
               "Suspected bias favouring B")
  expect_match(few$why, "1 study missing · 13% of participants")
})

test_that("a change needs a reason, and a new overall judgement reopens step 2", {
  review <- new_robmen_review()
  table <- build_overall_table("A", "B")
  record <- list(key = "A:B", t1 = "A", t2 = "B", q1 = "yes", q2 = "A", within = FAV_A,
                 across = ROBMEN_NO_BIAS, overall = FAV_A, reason = "")
  first <- confirm_pair(review, record, ROBMEN_NO_BIAS, table, "A vs B", "t1")
  expect_null(first$error)
  expect_equal(get_status(first$review$pairs, "A:B"), "ok")
  unanswered <- utils::modifyList(record, list(within = NA_character_))
  expect_match(confirm_pair(review, unanswered, ROBMEN_NO_BIAS, table, "A vs B", "t1")$error,
               "Answer")

  estimate <- list(key = "A vs B", t1 = "A", t2 = "B", contrib = NO_CONTRIB, sse = NO_SSE,
                   final = "Low risk", reason = "")
  final_table <- build_final_table("mixed", "", 0, 0)
  step2 <- confirm_estimate(first$review, estimate,
                            list(contrib = NO_CONTRIB, sse = NO_SSE), final_table, "t2")
  expect_equal(get_status(step2$review$estimates, "A vs B"), "ok")
  changed <- utils::modifyList(estimate, list(final = "High risk"))
  expect_match(confirm_estimate(step2$review, changed, list(contrib = NO_CONTRIB, sse = NO_SSE),
                                final_table, "t3")$error, "reason")
  changed$reason <- "Sponsor withheld data"
  kept <- confirm_estimate(step2$review, changed, list(contrib = NO_CONTRIB, sse = NO_SSE),
                           final_table, "t3")$review
  expect_equal(get_status(kept$estimates, "A vs B"), "changed")

  other <- utils::modifyList(record, list(across = FAV_A, overall = FAV_A))
  expect_match(confirm_pair(kept, other, ROBMEN_NO_BIAS, table, "A vs B", "t4")$error, "reason")
  new_overall <- utils::modifyList(record, list(q1 = "no", q2 = NA, within = ROBMEN_NO_BIAS,
                                                overall = ROBMEN_NO_BIAS))
  again <- confirm_pair(kept, new_overall, ROBMEN_NO_BIAS, table, c("A vs B", "B vs C"), "t5")
  expect_equal(get_status(again$review$estimates, "A vs B"), "recheck")
  summary <- summarise_review(again$review, "A:B", "A vs B")
  expect_equal(summary$pairs_done, 1)
  expect_equal(summary$estimates_done, 0)
  expect_false(summary$is_done)
})

test_that("new answers send comparisons whose across suggestion moved back for a check", {
  review <- new_robmen_review()
  record <- list(key = "A:B", t1 = "A", t2 = "B", within = ROBMEN_NO_BIAS,
                 across = ROBMEN_NO_BIAS, overall = ROBMEN_NO_BIAS, reason = "")
  review <- confirm_pair(review, record, ROBMEN_NO_BIAS, build_overall_table("A", "B"),
                         character(), "t1")$review
  same <- confirm_answers(review, list(grey = "yes"), c("A:B" = ROBMEN_NO_BIAS), "t2")
  expect_equal(get_status(same$pairs, "A:B"), "ok")
  moved <- confirm_answers(review, list(grey = "no"), c("A:B" = FAV_A), "t2")
  expect_equal(get_status(moved$pairs, "A:B"), "recheck")
  expect_true(moved$answers$is_confirmed)
})

build_saved_review <- function() {
  review <- new_robmen_review()
  review$answers <- list(is_confirmed = TRUE, time = "t0",
                         values = list(grey = "no", pub_bias = "yes", registration = "unsure",
                                       unpublished = "none", bias_order = c("A", "B"),
                                       novel_agents = "A"))
  review$is_step2_open <- TRUE
  review$pairs <- put_record(review$pairs, list(
    key = "A:B", t1 = "A", t2 = "B", q1 = "yes", q2 = "A", within = FAV_A,
    across = ROBMEN_NO_BIAS, overall = FAV_A, reason = "", status = "ok", time = "t1"))
  review$pairs <- put_record(review$pairs, list(
    key = "A:C", t1 = "A", t2 = "C", q1 = NA, q2 = NA, within = "",
    across = "Suspected bias favouring C", overall = "Suspected bias favouring C",
    reason = "Industry trials only", status = "changed", time = "t2"))
  review$estimates <- put_record(review$estimates, list(
    key = "A vs B", t1 = "A", t2 = "B", contrib = NO_CONTRIB, sse = NO_SSE,
    final = "Some concerns", reason = "Close call", status = "changed", time = "t3"))
  review$counts <- data.frame(key = "A:B", k_sr = 8, n_sr = 450, stringsAsFactors = FALSE)
  review
}
current_pairs <- data.frame(key = c("A:B", "A:C", "B:C"), t1 = c("A", "A", "B"),
                            t2 = c("B", "C", "C"))

test_that("saving and loading gives back the same judgements", {
  review <- build_saved_review()
  json <- write_review_json(list(reporting_bias = robmen_review_to_list(review)),
                            c("A", "B", "C"), "2026-12-18T00:00:00Z")
  parsed <- read_review_json(as.character(json))
  expect_null(parsed$error)
  restored <- restore_robmen_review(parsed$file$domains$reporting_bias, current_pairs,
                                    c("A vs B", "A vs C", "B vs C"), c("A", "B", "C"))
  expect_equal(nrow(restored$skipped), 0)
  expect_equal(restored$review$pairs, review$pairs, ignore_attr = TRUE)
  expect_equal(restored$review$estimates, review$estimates, ignore_attr = TRUE)
  expect_equal(restored$review$counts, review$counts, ignore_attr = TRUE)
  expect_equal(restored$review$answers$values, review$answers$values)
  expect_true(restored$review$answers$is_confirmed)
  expect_true(restored$review$is_step2_open)
})

test_that("rows that do not fit the data are left out and listed", {
  review <- build_saved_review()
  review$pairs <- put_record(review$pairs, list(
    key = "A:Z", t1 = "A", t2 = "Z", within = ROBMEN_NO_BIAS, across = ROBMEN_NO_BIAS,
    overall = ROBMEN_NO_BIAS, status = "ok"))
  review$estimates <- put_record(review$estimates, list(
    key = "C vs B", t1 = "C", t2 = "B", contrib = NO_CONTRIB, sse = NO_SSE,
    final = "Low risk", status = "ok"))
  review$answers$values$bias_order <- c("Z", "A")
  saved <- jsonlite::fromJSON(as.character(write_review_json(
    list(reporting_bias = robmen_review_to_list(review)), c("A", "B", "Z"), "t")),
    simplifyVector = FALSE)$domains$reporting_bias
  renamed <- data.frame(key = c("A:B", "A:D", "B:C"), t1 = c("A", "A", "B"),
                        t2 = c("B", "D", "C"))
  restored <- restore_robmen_review(saved, renamed, c("A vs B", "A vs D", "B vs C"),
                                    c("A", "B", "C", "D"))
  skipped <- restored$skipped
  expect_setequal(skipped$item[skipped$part == "Step 1"], c("A:C", "A:Z"))
  expect_true(all(grepl("not in the current data", skipped$reason[skipped$part == "Step 1"])))
  expect_equal(restored$review$pairs$key, "A:B")
  expect_setequal(restored$review$estimates$key, c("A vs B", "B vs C"))
  expect_match(skipped$reason[skipped$item == "bias_order"], "Z")
  expect_equal(restored$review$answers$values$bias_order, "A")

  wrong_side <- saved
  wrong_side$pairs[[1]]$across <- "Suspected bias favouring C"
  bad <- restore_robmen_review(wrong_side, current_pairs, "A vs B", c("A", "B", "C"))
  expect_match(bad$skipped$reason[bad$skipped$item == "A:B"], "names a treatment")
  expect_match(read_review_json("{\"format\":\"other\"}")$error, "not an nmatools review file")
  expect_match(read_review_json("not json")$error, "not an nmatools review file")
})

test_that("a hand-broken file is refused as a whole instead of stopping the session", {
  review <- build_saved_review()
  good <- jsonlite::fromJSON(as.character(write_review_json(
    list(reporting_bias = robmen_review_to_list(review)), c("A", "B", "C"), "t")),
    simplifyVector = FALSE)$domains$reporting_bias
  restore <- function(saved) {
    restore_robmen_review(saved, current_pairs, c("A vs B", "A vs C", "B vs C"),
                          c("A", "B", "C"))
  }
  expect_null(restore(good)$error)

  as_text_entry <- "reporting_bias"
  answers_text <- utils::modifyList(good, list(answers = "yes"))
  pair_number <- good
  pair_number$pairs[[1]] <- 3
  pair_text <- good
  pair_text$pairs[[2]] <- "A:B"
  q2_pair <- good
  q2_pair$pairs[[1]]$q2 <- list("A", "B")
  answer_pair <- good
  answer_pair$answers$values$grey <- list("yes", "no")
  order_nested <- good
  order_nested$answers$values$bias_order <- list(list("A"))
  estimates_object <- utils::modifyList(good, list(estimates = list(key = "A vs B")))
  broken <- list(as_text_entry, answers_text, pair_number, pair_text, q2_pair, answer_pair,
                 order_nested, estimates_object)
  for (saved in broken) {
    result <- restore(saved)
    expect_null(result$review)
    expect_equal(result$error, REVIEW_FILE_UNREADABLE)
  }

  newer <- read_review_json("{\"format\":\"nmatools-review\",\"version\":[1,2]}")
  expect_equal(newer$error, REVIEW_FILE_NEWER)
})
