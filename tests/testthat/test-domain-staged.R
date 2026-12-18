# Tests for the staged review of domains 1 and 3-6 and of Confidence: rule and
# row confirmations, the "check again" status, the shared review file, and the
# whole review in the running app.

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)
suppressPackageStartupMessages(library(shiny))

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
for (file in c("utils.R", "_decisions.R", "_review.R", "_robmen_staged.R",
               "_robmen_staged_rows.R", "_review_file.R", "_domain_staged.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

KEYS <- c("A vs B", "A vs C")
TIME <- "2026-12-18T00:00:00Z"

confirm_row <- function(review, key = KEYS[1], value = "No concerns", reason = "",
                        suggestion = "No concerns", basis = "rule average | No concerns",
                        domain = 1L) {
  confirm_domain_row(review, domain, key, value, suggestion, basis, reason, TIME)
}

test_that("a row is confirmed as suggested, or changed with a reason only", {
  review <- new_domain_review()
  plain <- confirm_row(review)
  expect_null(plain$error)
  expect_equal(get_domain_record(plain$review, 1, KEYS[1])$status, "ok")
  no_reason <- confirm_row(review, value = "Major concerns", reason = " ")
  expect_equal(no_reason$error, DOMAIN_REASON_NEEDED)
  expect_identical(no_reason$review, review)
  changed <- confirm_row(review, value = "Major concerns", reason = " Blinded assessors ")
  record <- get_domain_record(changed$review, 1, KEYS[1])
  expect_equal(record[c("status", "reason", "value")],
               list(status = "changed", reason = "Blinded assessors", value = "Major concerns"))
  expect_equal(confirm_row(review, value = "High")$error, DOMAIN_UNKNOWN_CHOICE)
  # A suggestion outside the choices ("Not assessed") can be confirmed as it is.
  expect_null(confirm_row(review, value = "Not assessed", suggestion = "Not assessed",
                          domain = 3L)$error)
  # Confirming again replaces the row instead of adding one.
  twice <- confirm_row(plain$review, value = "Some concerns", reason = "Second look")
  expect_equal(nrow(twice$review$records), 1)
})

test_that("a moved basis shows the row as check again, and the summary counts it open", {
  review <- confirm_row(new_domain_review())$review
  status <- get_domain_status(review, 1, KEYS, c("rule average | No concerns", "x"))
  expect_equal(status, c("ok", "todo"))
  moved <- get_domain_status(review, 1, KEYS, c("rule highest | No concerns", "x"))
  expect_equal(moved, c("recheck", "todo"))
  expect_equal(get_domain_status(review, 4, KEYS, c("a", "b")), c("todo", "todo"))
  summary <- summarise_domain(moved, is_rule_pending = TRUE)
  expect_equal(summary[c("n", "done", "left", "is_done")],
               list(n = 2L, done = 0L, left = 3L, is_done = FALSE))
  expect_true(summarise_domain(c("ok", "changed"))$is_done)
})

test_that("every rule, the default included, stays pending until it is confirmed", {
  review <- new_domain_review()
  expect_true(is_rule_pending(review, 1, "average"))
  expect_true(is_rule_pending(review, 3, "average"))
  expect_false(is_rule_pending(review, 4, ""))
  review <- confirm_domain_rule(review, 1, "average", NA, TIME)
  expect_false(is_rule_pending(review, 1, "average"))
  # Changing the rule or its threshold reopens the step.
  expect_true(is_rule_pending(review, 1, "highest"))
  expect_true(is_rule_pending(review, 1, "average", 0.1))
  review <- confirm_domain_rule(review, 1, "sens", 0.1, TIME)
  expect_false(is_rule_pending(review, 1, "sens", 0.1))
  expect_true(is_rule_pending(review, 1, "sens", 0.2))
  expect_true(is_rule_pending(review, 1, "average"))
  expect_true(is_rule_pending(review, 3, "highest"))
  review <- confirm_domain_rule(review, 3, "highest", NA, TIME)
  expect_false(is_rule_pending(review, 3, "highest"))
  expect_true(is_rule_pending(review, 3, "majority"))
})

test_that("every domain goes into the review file and comes back, unmatched rows listed", {
  review <- confirm_row(new_domain_review())$review
  review <- confirm_row(review, key = KEYS[2], value = "Low", reason = "Imprecise",
                        suggestion = "Moderate", basis = "b", domain = 7L)$review
  review <- confirm_domain_rule(review, 1, "average", NA, TIME)
  entries <- domain_review_to_list(review)
  expect_named(entries, review_cols[STAGED_DOMAINS])
  json <- write_review_json(entries, c("A", "B", "C"), TIME)
  domains <- jsonlite::fromJSON(as.character(json), simplifyVector = FALSE)$domains
  restored <- restore_domain_review(domains, KEYS)
  expect_null(restored$error)
  expect_equal(nrow(restored$skipped), 0)
  expect_equal(restored$review$records[order(restored$review$records$domain), ],
               review$records[order(review$records$domain), ], ignore_attr = TRUE)
  expect_true(restored$review$rules[["1"]]$is_confirmed)
  expect_false(is_rule_pending(restored$review, 1, "average"))

  fewer <- restore_domain_review(domains, KEYS[1])
  expect_equal(fewer$skipped$part, "Confidence")
  expect_match(fewer$skipped$reason, "not in the current data")
  # A file with ROB-MEN judgements only (version 1) restores nothing here.
  expect_equal(nrow(restore_domain_review(list(reporting_bias = list()), KEYS)$review$records), 0)
  broken <- domains
  broken$imprecision <- "rows"
  expect_equal(restore_domain_review(broken, KEYS)$error, REVIEW_FILE_UNREADABLE)
  wrong <- domains
  wrong$confidence$rows[[1]]$value <- "Major concerns"
  expect_match(restore_domain_review(wrong, KEYS)$skipped$reason, "not one of the choices")
  # A row without its basis, or a change without its reason, is left out.
  no_basis <- domains
  no_basis$within_study_bias$rows[[1]]$basis <- ""
  expect_match(restore_domain_review(no_basis, KEYS)$skipped$reason, "rests on is missing")
  no_reason <- domains
  no_reason$confidence$rows[[1]]$reason <- ""
  expect_match(restore_domain_review(no_reason, KEYS)$skipped$reason, "reason for the change")
  expect_true(has_domain_judgements(review))
  expect_false(has_domain_judgements(new_domain_review()))
})

run_demo <- function(session) {
  session$flushReact()
  session$setInputs(`module_a-load_demo` = 1)
  session$setInputs(`module_a-run_analysis` = 1)
  for (i in 1:3) session$flushReact()
  session$elapse(500)
}

# What pressing Enter on every row does: confirm the suggestion as it is.
accept_reporting_bias <- function(session, robmen_c) {
  session$setInputs(`module_c-q_pub_bias` = "unsure", `module_c-q_registration` = "unsure",
                    `module_c-q_unpublished` = "none", `module_c-q_grey` = "unsure")
  session$setInputs(`module_c-staged_answers` = 2)
  for (key in robmen_c$study_counts()$comp_key) {
    session$setInputs(`module_c-staged_confirm` = list(
      step = 1, key = key, across = "No bias detected", overall = "No bias detected",
      reason = "", nonce = key))
  }
  results <- robmen_c$robmen_results()
  for (i in seq_len(nrow(results))) {
    session$setInputs(`module_c-staged_confirm` = list(
      step = 2, key = results$comparison[i], contrib = results$contribution_eval[i],
      sse = results$sse_eval[i], final = results$robmen_rating[i], reason = "", nonce = i))
  }
}

accept_domain <- function(session, cinema_b, d) {
  rows <- cinema_b$cinema_results()$merged
  suggested <- if (d == 7) rows$suggested_confidence else rows[[review_cols[d]]]
  # Rows of domains 1 and 3 open only after the rule is confirmed, Average included.
  if (d %in% c(1, 3)) session$setInputs(`module_b-domain_rule` = list(domain = d, nonce = paste("rule", d)))
  for (i in seq_len(nrow(rows))) {
    session$setInputs(`module_b-domain_confirm` = list(domain = d, key = rows$comparison[i],
                                                       value = suggested[i], reason = "",
                                                       nonce = paste(d, i)))
  }
}

test_that("accepting every suggestion finishes the review, and the file restores all of it", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  saved_path <- tempfile(fileext = ".json")
  old_path <- tempfile(fileext = ".json")
  shiny::testServer(make_server(), {
    run_demo(session)
    accept_reporting_bias(session, robmen_c)
    for (d in c(1, 3:7)) accept_domain(session, cinema_b, d)
    session$flushReact()
    expect_equal(nrow(cinema_b$review_queue()), 0)
    expect_equal(cinema_b$next_domain(7)$label, "Figures & export")
    expect_match(output[["module_b-tabs_d7"]]$html, "✓ done")
    expect_no_match(output[["module_b-tabs_d7"]]$html, "confirmed")

    # A later change in an earlier domain sends its Confidence row back to "check again".
    rows <- cinema_b$cinema_results()$merged
    other <- setdiff(get_choices(4), rows$imprecision[1])[1]
    session$setInputs(`module_b-domain_confirm` = list(domain = 4, key = rows$comparison[1],
                                                       value = other, reason = "Wide CI",
                                                       nonce = "change"))
    summary <- cinema_b$domain_summaries()[["7"]]
    expect_equal(summary$open_labels, rows$comparison[1])
    expect_equal(cinema_b$review_queue()$kind, "R5")
    session$setInputs(`module_b-domain_confirm` = list(
      domain = 7, key = rows$comparison[1],
      value = cinema_b$cinema_results()$merged$suggested_confidence[1], reason = "",
      nonce = "again"))
    expect_equal(nrow(cinema_b$review_queue()), 0)
    file.copy(output$`module_b-review_save`, saved_path)
  })
  saved <- jsonlite::fromJSON(saved_path, simplifyVector = FALSE)
  expect_equal(saved$version, REVIEW_FILE_VERSION)
  expect_named(saved$domains, c(review_cols[STAGED_DOMAINS], "reporting_bias"), ignore.order = TRUE)
  expect_length(saved$domains$confidence$rows, 3)
  for (name in c("within_study_bias", "indirectness")) {
    expect_equal(saved$domains[[name]]$rule$value, "average")
    expect_true(saved$domains[[name]]$rule$is_confirmed)
  }
  old <- saved
  old$version <- 1L
  old$domains <- old$domains["reporting_bias"]
  writeLines(jsonlite::toJSON(old, auto_unbox = TRUE, null = "null", pretty = TRUE), old_path)

  shiny::testServer(make_server(), {
    run_demo(session)
    session$setInputs(`module_b-review_load` = list(datapath = saved_path, name = "review.json"))
    session$flushReact()
    expect_equal(nrow(cinema_b$review_queue()), 0)
    rows <- cinema_b$cinema_results()$merged
    expect_equal(rows$imprecision_reason[1], "Wide CI")
  })

  shiny::testServer(make_server(), {
    run_demo(session)
    session$setInputs(`module_b-review_load` = list(datapath = old_path, name = "old.json"))
    session$flushReact()
    expect_true(robmen_c$staged_progress()$is_done)
    expect_equal(cinema_b$review_queue()$kind, c("R6", "R7", "R4", "R8", "R9", "R5"))
  })
})

test_that("a file made under another rule keeps its changes, and a bad file changes nothing", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  saved_path <- tempfile(fileext = ".json")
  broken_path <- tempfile(fileext = ".json")
  shiny::testServer(make_server(), {
    # Loading before any run says so and changes nothing.
    session$setInputs(`module_b-review_load` = list(datapath = saved_path, name = "none.json"))
    run_demo(session)
    accept_reporting_bias(session, robmen_c)
    average <- cinema_b$cinema_results()$merged$within_study_bias
    session$setInputs(`module_b-d1_judgement` = "highest")
    highest <- cinema_b$cinema_results()$merged$within_study_bias
    i <- which(average != highest)[1]
    if (is.na(i)) i <- 1L
    # The changed value is the one the default rule suggests, so a load that
    # used today's suggestion would drop it.
    value <- if (average[i] != highest[i]) average[i] else setdiff(get_choices(1), highest[i])[1]
    session$setInputs(`module_b-domain_rule` = list(domain = 1, nonce = "rule"))
    key <- cinema_b$cinema_results()$merged$comparison[i]
    session$setInputs(`module_b-domain_confirm` = list(domain = 1, key = key, value = value,
                                                       reason = "Blinded", nonce = "change"))
    expect_equal(cinema_b$cinema_results()$merged$within_study_bias[i], value)
    file.copy(output$`module_b-review_save`, saved_path)
  })
  saved <- jsonlite::fromJSON(saved_path, simplifyVector = FALSE)
  expect_equal(saved$domains$within_study_bias$rule$value, "highest")
  broken <- saved
  broken$domains$imprecision <- "rows"
  writeLines(jsonlite::toJSON(broken, auto_unbox = TRUE, null = "null"), broken_path)

  shiny::testServer(make_server(), {
    run_demo(session)
    session$setInputs(`module_b-review_load` = list(datapath = saved_path, name = "review.json"))
    session$flushReact()
    merged <- cinema_b$cinema_results()$merged
    i <- match(saved$domains$within_study_bias$rows[[1]]$key, merged$comparison)
    expect_equal(merged$within_study_bias[i], saved$domains$within_study_bias$rows[[1]]$value)
    # The browser then shows the file's rule; the row is confirmed under it.
    session$setInputs(`module_b-d1_judgement` = "highest")
    expect_equal(cinema_b$cinema_results()$merged$within_study_bias[i],
                 saved$domains$within_study_bias$rows[[1]]$value)
    expect_equal(cinema_b$domain_summaries()[["1"]]$done, 1L)
  })

  shiny::testServer(make_server(), {
    run_demo(session)
    session$setInputs(`module_b-review_load` = list(datapath = broken_path, name = "bad.json"))
    session$flushReact()
    # ROB-MEN passed its check, but the file as a whole did not, so nothing was applied.
    expect_false(isTRUE(robmen_c$staged_progress()$is_done))
    expect_equal(cinema_b$domain_summaries()[["1"]]$done, 0L)
  })
})
