suppressPackageStartupMessages(library(shiny))
app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(netmeta); library(meta)
})
for (file in c("utils.R", "_decisions.R", "_review.R", "_overview.R", "_reporting_ratings.R",
               "_queue.R", "_stages.R", "_robmen_staged.R", "_robmen_staged_rows.R",
               "_review_file.R", "_robmen_staged_ui.R", "_domain_staged.R",
               "_judgement_choice.R", "_domain_staged_ui.R", "_zero_cells.R",
               "module_A_data_input.R", "module_D_dashboard.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

comparisons <- c("A vs B", "A vs C", "B vs C")

test_that("the demo data starts with Pharmacotherapy and smaller values undesirable", {
  trts <- c("CBT-I", "Combination", "Pharmacotherapy")
  demo <- get_default_settings("demo", trts)
  expect_equal(demo$reference, "Pharmacotherapy")
  expect_equal(demo$smaller_values, "undesirable")
  other <- get_default_settings("file", c("PLB", "X"))
  expect_equal(other$reference, "PLB")
  expect_equal(other$smaller_values, "desirable")
  # A demo-labelled file without that arm falls back to the generic rule.
  expect_equal(get_default_settings("demo", c("A", "B"))$reference, "A")
})

test_that("the demo settings reach the rendered selects and the settings reactive", {
  withr::local_dir(app_dir)
  shiny::testServer(moduleA_server, args = list(id = "a"), {
    session$setInputs(load_demo = 1)
    session$flushReact()
    html <- as.character(output$core_settings_ui$html)
    expect_match(html, "value=\"Pharmacotherapy\" selected")
    expect_match(html, "value=\"undesirable\" selected")
  })
})

test_that("the threshold has one home: settings drawer, not data page or review", {
  data_page <- as.character(moduleA_ui("a"))
  expect_no_match(data_page, "a-delta")
  expect_no_match(data_page, "nma_settings_ui")
  drawer <- as.character(moduleA_settings_ui("a"))
  expect_match(drawer, "nma_settings_ui")
  for (d in 4:6) {
    html <- as.character(build_overview_ui("m", d))
    expect_no_match(html, "<input[^>]*delta")
    expect_match(html, paste0("m-delta_note_d", d))
    expect_no_match(html, "Apply to all comparisons")
  }
  expect_null(build_domain_context(identity, 7))
  for (domain in 5:6) {
    summary <- as.character(build_delta_note(0.2, "SMD", domain))
    expect_match(summary, "0.2", fixed = TRUE)
    expect_no_match(summary, "One value for")
  }
  note <- as.character(build_delta_note(0.2, "SMD"))
  expect_match(note, "Change in Advanced settings")
  expect_match(note, "<strong>0.2</strong>")
})

test_that("the queue shows progress, ticks answered steps and names the next one", {
  done <- summarise_domain(rep("ok", 3))
  summaries <- list(`1` = summarise_domain(rep("todo", 3), TRUE), `3` = done, `4` = done,
                    `5` = done, `6` = done, `7` = summarise_domain(rep("todo", 3)))
  queue <- build_review_queue(TRUE, "A vs C", summaries)
  seen <- c("R6", "R1", "R3", "R4", "R5")
  html <- as.character(build_queue_ui(NS("m"), queue, seen))
  expect_false(grepl("of 5 done", html))
  expect_equal(lengths(regmatches(html, gregexpr("✓", html))), 2)
  expect_match(html, "Next: Within-study bias")
  expect_match(html, "aria-current=\"step\"")
  steps <- build_queue_steps(queue, seen)
  expect_equal(steps$is_done, c(FALSE, TRUE, FALSE, TRUE, FALSE))
  finished <- as.character(build_queue_ui(NS("m"), new_queue(), seen))
  expect_false(grepl("of 5 done", finished))
  expect_match(finished, "Go to figures")
  walk <- as.character(build_walk_step(queue, seen))
  expect_match(walk, "Within-study bias")
  expect_false(grepl("Step [0-9]+ of", walk))
})

test_that("answering a step moves on to the next one, and the last one finishes", {
  open <- summarise_domain(rep("todo", 3))
  done <- summarise_domain(rep("ok", 3))
  summaries <- list(`1` = done, `3` = done, `4` = open, `5` = done, `6` = done, `7` = open)
  queue <- build_review_queue(TRUE, character(), summaries)
  expect_null(get_walk_action(FALSE, queue))
  expect_equal(get_walk_action(TRUE, queue)$target, "overview/4")
  expect_equal(get_walk_action(TRUE, queue[-1, ])$target, "overview/7")
  expect_equal(get_walk_action(TRUE, new_queue())$action, "finish")
})

test_that("Figures & export warns first while the review is open", {
  expect_null(build_review_warning(NS("d"), 0))
  html <- as.character(build_review_warning(NS("d"), 3))
  expect_match(html, "CINeMA / ROB-MEN is not finished")
  expect_match(html, "3 items still need your judgement")
  expect_match(html, "d-goto_review")
  expect_match(html, "role=\"alert\"")
})

test_that("nmatools is cited from inst/CITATION and matches DESCRIPTION", {
  root <- testthat::test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "inst", "CITATION")))
  version <- read.dcf(file.path(root, "DESCRIPTION"), "Version")[1, 1]
  entry <- utils::readCitationFile(file.path(root, "inst", "CITATION"),
                                   meta = list(Version = version))
  text <- format(entry, style = "text")
  expect_match(text, "nmatools: Network Meta-Analysis Tools")
  expect_match(text, version, fixed = TRUE)
  expect_match(as.character(build_nmatools_citation()), "nmatools")
})

test_that("the app uses one δ, shows the review warning, and the demo defaults reach the run", {
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-ref_treatment` = "Pharmacotherapy",
                      `module_a-small_value_desirable` = "undesirable",
                      `module_a-delta` = 1.5)
    expect_equal(data_a$nma_settings()$ref_treatment, "Pharmacotherapy")
    expect_equal(data_a$nma_settings()$small_value_desirable, "undesirable")
    expect_equal(data_a$nma_settings()$delta, 1.5)
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    expect_equal(cinema_b$nma_result()$net$reference.group, "Pharmacotherapy")
    expect_true("R4" %in% cinema_b$review_queue()$kind)
    expect_match(paste(output[["module_d-review_warning"]]$html, collapse = ""),
                 "CINeMA / ROB-MEN is not finished")
    rows <- cinema_b$cinema_results()$merged
    for (i in seq_len(nrow(rows))) {
      session$setInputs(`module_b-domain_confirm` = list(domain = 4, key = rows$comparison[i],
                                                         value = rows$imprecision[i], nonce = i))
    }
    expect_false("R4" %in% cinema_b$review_queue()$kind)
    # A changed δ asks for every imprecision judgement again.
    session$setInputs(`module_a-delta` = 1.3)
    session$elapse(500)
    expect_true("R4" %in% cinema_b$review_queue()$kind)
    expect_equal(cinema_b$domain_summaries()[["4"]]$done, 0)
  })
})

test_that("reference, model and direction sit on the Data screen, once", {
  withr::local_dir(app_dir)
  data_page <- as.character(moduleA_ui("a"))
  expect_match(data_page, "a-core_settings_ui")
  shiny::testServer(moduleA_server, args = list(id = "a"), {
    session$setInputs(load_demo = 1)
    session$flushReact()
    core <- as.character(output$core_settings_ui$html)
    drawer <- as.character(output$nma_settings_ui$html)
    for (id in c("ref_treatment", "model_type", "small_value_desirable")) {
      expect_match(core, id, fixed = TRUE)
      expect_no_match(drawer, id, fixed = TRUE)
    }
    expect_match(core, "Small values are", fixed = TRUE)
    expect_match(drawer, "delta", fixed = TRUE)
    session$setInputs(small_value_desirable = "undesirable")
    expect_match(describe_settings(nma_settings()), "Small values are harmful",
                 fixed = TRUE)
  })
})
