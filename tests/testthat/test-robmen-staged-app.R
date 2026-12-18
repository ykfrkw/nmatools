# The staged ROB-MEN screen in the running app: confirm every row, save the
# judgements, and start a new session from the saved file.

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")

run_demo <- function(session) {
  session$flushReact()
  session$setInputs(`module_a-load_demo` = 1)
  session$setInputs(`module_a-run_analysis` = 1)
  for (i in 1:3) session$flushReact()
  session$elapse(500)
}

test_that("confirming every row finishes reporting bias, and a saved file restores it", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  saved_path <- tempfile(fileext = ".json")
  shiny::testServer(make_server(), {
    run_demo(session)
    expect_false(robmen_c$staged_progress()$is_answers_confirmed)
    session$setInputs(`module_c-q_grey` = "no")
    session$setInputs(`module_c-staged_answers` = 1)
    expect_false(robmen_c$staged_progress()$is_answers_confirmed)
    session$setInputs(`module_c-q_pub_bias` = "unsure", `module_c-q_registration` = "unsure",
                      `module_c-q_unpublished` = "none")
    session$setInputs(`module_c-staged_answers` = 2)
    keys <- robmen_c$study_counts()$comp_key
    for (key in keys) {
      session$setInputs(`module_c-staged_confirm` = list(
        step = 1, key = key, across = "No bias detected", overall = "No bias detected",
        reason = "", nonce = key))
    }
    progress <- robmen_c$staged_progress()
    expect_equal(progress$pairs_done, 3)
    expect_true(progress$is_step2_open)
    results <- robmen_c$robmen_results()
    for (i in seq_len(nrow(results))) {
      is_first <- i == 1
      session$setInputs(`module_c-staged_confirm` = list(
        step = 2, key = results$comparison[i], contrib = results$contribution_eval[i],
        sse = results$sse_eval[i], final = if (is_first) "High risk" else results$robmen_rating[i],
        reason = if (is_first) "Unpublished trial found" else "", nonce = i))
    }
    expect_true(robmen_c$staged_progress()$is_done)
    expect_equal(robmen_c$robmen_results()$robmen_rating[1], "High risk")
    session$elapse(500)
    expect_equal(cinema_b$cinema_results()$merged$reporting_bias[
      cinema_b$cinema_results()$merged$comparison == results$comparison[1]], "Major concerns")
    expect_false(any(c("R1", "R3") %in% cinema_b$review_queue()$kind))
    expect_equal(cinema_b$next_domain(2)$label, "1 Within-study bias")
    expect_match(tail(cinema_b$decision_log()$action, 3)[1], "Confirmed with change")
    file.copy(output$`module_b-review_save`, saved_path)
  })
  saved <- jsonlite::fromJSON(saved_path, simplifyVector = FALSE)
  expect_equal(saved$format, "nmatools-review")
  expect_length(saved$domains$reporting_bias$estimates, 3)
  restored <- new.env()
  receiver <- list(sendInputMessage = function(id, message) restored[[id]] <- message$value)
  restore_answer_inputs(receiver, saved$domains$reporting_bias$answers$values)
  expect_equal(review_answers(restored), list(grey = "no", pub_bias = "unsure",
                                              registration = "unsure", unpublished = "none"))

  shiny::testServer(make_server(), {
    run_demo(session)
    session$setInputs(`module_b-review_load` = list(datapath = saved_path, name = "review.json"))
    progress <- robmen_c$staged_progress()
    expect_true(progress$is_done)
    expect_equal(robmen_c$robmen_results()$robmen_rating[1], "High risk")
    session$flushReact()
    expect_false(any(c("R1", "R3") %in% cinema_b$review_queue()$kind))
  })
})

test_that("review questions start blank and only four valid answers enable confirmation", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE))
  answers <- review_answers(list())
  expect_false(answers_complete(answers))
  expect_true(all(vapply(answers, is.null, logical(1))))
  answers <- list(grey = "yes", pub_bias = "no", registration = "unsure", unpublished = "none")
  expect_true(answers_complete(answers))
  for (field in ANSWER_FIELDS) expect_false(answers_complete(answers[setdiff(names(answers), field)]))
  answers$unpublished <- "unsure"
  expect_false(answers_complete(answers))
  expect_identical(answer_hints(list(no_grey_lit = TRUE))$grey, "No")
  expect_true(all(unlist(answer_hints(list())) == ""))
})

test_that("the four questions and both parts use shared judgement groups", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE))
  markup <- as.character(moduleC_staged_ui("test"))
  expect_match(markup, 'class="btn btn-primary rb-s0-confirm" disabled')
  expect_false(grepl('aria-checked="true"|<select|type="radio"', markup))
  for (field in ANSWER_FIELDS) {
    expect_match(markup, paste0('id="test-q_', field, '" class="judgement-choice"'))
  }
  for (key in c("q1", "q2", "across", "overall", "contrib", "sse", "final")) {
    expect_match(markup, paste0('id="test-row_', key, '" class="judgement-choice"'))
  }
})
