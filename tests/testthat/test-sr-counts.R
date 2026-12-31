# Study counts for ROB-MEN from long-format data that also lists studies
# without this outcome (blank outcome cells).

for (.loc in c("en_US.UTF-8", "C.UTF-8", "en_US.utf8", "C.utf8")) {
  if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", .loc)))) break
}

module_dir <- testthat::test_path("..", "..", "inst", "app", "modules")
if (!dir.exists(module_dir)) {
  module_dir <- system.file("app", "modules", package = "nmatools")
}
source(file.path(module_dir, "utils.R"), local = TRUE, encoding = "UTF-8")
source(file.path(module_dir, "_robmen_auto.R"), local = TRUE, encoding = "UTF-8")
source(file.path(module_dir, "_zero_cells.R"), local = TRUE, encoding = "UTF-8")
source(file.path(module_dir, "module_A_data_input.R"), local = TRUE, encoding = "UTF-8")

test_that("counts per comparison cover two-arm, three-arm and indirect-only pairs", {
  result <- convert_binary(make_sheet_with_unreported(), "OR")
  reference <- robmen_sr_reference(result$sr_pairs)
  row <- function(key) reference[reference$comp_key == key, ]

  expect_equal(row("CBT-I:Pharmacotherapy")$k_rep, 2)
  expect_equal(row("CBT-I:Pharmacotherapy")$k_sr, 4)
  expect_equal(row("CBT-I:Combination")$k_rep, 2)
  expect_equal(row("CBT-I:Combination")$k_sr, 3)
  expect_equal(row("Combination:Pharmacotherapy")$k_rep, 0)
  expect_equal(row("Combination:Pharmacotherapy")$k_sr, 1)
  expect_equal(result$n_unreported_studies, 2L)
})

test_that("rows without outcome do not change the NMA input", {
  sheet <- make_sheet_with_unreported()
  with_blanks <- expect_no_warning(convert_binary(sheet, "OR"))
  reported_only <- sheet[!startsWith(sheet$studlab, "NR"), ]
  without_blanks <- convert_binary(reported_only, "OR")
  expect_equal(with_blanks$data, without_blanks$data)
})

test_that("contrast-level rows with a blank estimate are counted too", {
  contrasts <- data.frame(
    studlab = c("S1", "S2", "S3"), t1 = "A", t2 = "B",
    y = c(0.2, 0.4, NA), se = c(0.1, 0.1, NA),
    rob = "low", indirectness = "low", stringsAsFactors = FALSE)
  result <- convert_pairwise(contrasts)
  expect_equal(nrow(result$data), 2L)
  expect_equal(robmen_sr_reference(result$sr_pairs)$k_sr, 3)
})

test_that("the data summary mentions studies without this outcome once", {
  expect_equal(describe_unreported(list(n_unreported_studies = 2L)),
               " · 2 studies without this outcome (counted for reporting bias)")
  expect_equal(describe_unreported(list(n_unreported_studies = 1L)),
               " · 1 study without this outcome (counted for reporting bias)")
  expect_equal(describe_unreported(list(n_unreported_studies = 0L)), "")
  expect_equal(describe_unreported(list()), "")
})

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")

test_that("in review is prefilled, a typed value wins, and a data change resets it", {
  skip_if_not_installed("netmeta")
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  initial_data <- list(result = convert_binary(make_sheet_with_unreported(), "OR"),
                       format = "binary", effect_measure = "OR")
  shiny::testServer(make_server(initial_data = initial_data), {
    session$flushReact()
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    counts <- robmen_c$study_counts()
    pick <- function(key, column) counts[[column]][counts$comp_key == key]

    expect_equal(pick("CBT-I:Pharmacotherapy", "reported"), 2)
    expect_equal(pick("CBT-I:Pharmacotherapy", "in_review"), 4)
    expect_equal(pick("CBT-I:Combination", "in_review"), 3)
    expect_equal(pick("Combination:Pharmacotherapy", "reported"), 0)
    expect_equal(pick("Combination:Pharmacotherapy", "in_review"), 1)

    input_id <- counts$input_id[counts$comp_key == "CBT-I:Pharmacotherapy"]
    do.call(session$setInputs, stats::setNames(list(9), input_id))
    counts <- robmen_c$study_counts()
    expect_equal(pick("CBT-I:Pharmacotherapy", "in_review"), 9)

    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-run_analysis` = 2)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    after <- robmen_c$study_counts()
    expect_equal(after$in_review, after$reported)
  })
})

test_that("data without blank rows keep in review equal to reported", {
  skip_if_not_installed("netmeta")
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  sheet <- make_sheet_with_unreported()
  initial_data <- list(result = convert_binary(sheet[!startsWith(sheet$studlab, "NR"), ], "OR"),
                       format = "binary", effect_measure = "OR")
  shiny::testServer(make_server(initial_data = initial_data), {
    session$flushReact()
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    session$elapse(500)
    counts <- robmen_c$study_counts()
    expect_equal(counts$in_review, counts$reported)
  })
})
