# Tests for the "Figures & export" screen: bundle selection, the stuck link,
# the always-visible decision log, the league PNG and the ZIP download.

modules_dir <- testthat::test_path("..", "..", "inst", "app", "modules")
if (!dir.exists(modules_dir)) modules_dir <- system.file("app", "modules", package = "nmatools")
if (!exists("%||%", mode = "function")) `%||%` <- function(x, y) if (is.null(x)) y else x
source(file.path(modules_dir, "utils.R"), local = TRUE)
source(file.path(modules_dir, "_export_helpers.R"), local = TRUE)
source(file.path(modules_dir, "_export_bundles.R"), local = TRUE)

all_bundle_ids <- c("tables", "figures", "decision_log", "reproducibility")

test_that("each bundle on its own selects only its files", {
  expected <- list(
    tables = c("cinema_summary_D.docx", "cinema_summary_D.xlsx", "league_table_D.docx",
               "league_table_D.xlsx", "robmen_table_D.docx", "robmen_table_D.xlsx",
               "robmen_pairwise_comparisons_D.csv", "tests_of_inconsistency_D.docx",
               "pairwise_appendix_D.docx"),
    figures = c("league_table_D.png", "forest_plot_D.png", "netgraph_D.png"),
    decision_log = c("decision_log.docx", "decision_log.xlsx"),
    reproducibility = c("reproducibility.R", "netmeta_object.rds", "cinema_netmetaviz_D.csv")
  )
  for (bundle_id in names(expected)) {
    files <- get_export_file_names(resolve_bundle_items(bundle_id), "D")
    expect_setequal(files, expected[[bundle_id]])
  }
})

test_that("all bundles together cover every file and none selects nothing", {
  all_files <- get_export_file_names(resolve_bundle_items(all_bundle_ids), "D")
  expect_length(all_files, 17)
  expect_false(anyDuplicated(all_files) > 0)
  expect_length(resolve_bundle_items(character()), 0)
  expect_length(resolve_bundle_items(NULL), 0)
  expect_length(resolve_bundle_items("unknown"), 0)
  expect_false(any(grepl("module|ft_hold", all_files)))
})

test_that("the stuck link points to the issue form and the form exists", {
  expect_identical(get_stuck_issue_url(),
                   "https://github.com/ykfrkw/nmatools/issues/new?template=stuck.yml")
})

test_that("the problem link opens the problem form and passes on the version only", {
  expect_identical(get_problem_issue_url(""), PROBLEM_ISSUE_URL)
  expect_identical(get_problem_issue_url("0.3.1"), paste0(PROBLEM_ISSUE_URL, "&version=0.3.1"))
  expect_false(grepl(" ", get_problem_issue_url("0.3.1 dev")))

  html <- as.character(build_problem_footer("0.3.1"))
  expect_match(html, "nmatools 0.3.1", fixed = TRUE)
  expect_match(html, "public", fixed = TRUE)
  expect_match(html, 'target="_blank"', fixed = TRUE)
  app <- readLines(file.path(modules_dir, "..", "app.R"), warn = FALSE)
  expect_true(any(grepl("build_problem_footer()", app, fixed = TRUE)))
})

test_that("both issue forms exist in the repository", {
  forms_dir <- testthat::test_path("..", "..", ".github", "ISSUE_TEMPLATE")
  skip_if_not(dir.exists(forms_dir), "installed package, no .github folder")
  expect_true(all(file.exists(file.path(forms_dir, c("stuck.yml", "problem.yml")))))
  form <- paste(readLines(file.path(forms_dir, "problem.yml"), warn = FALSE), collapse = "\n")
  expect_match(form, "id: version", fixed = TRUE)
  expect_match(form, "This page is public", fixed = TRUE)
})

test_that("the decision log bundle cannot be hidden from the screen definition", {
  bundles <- setNames(EXPORT_BUNDLES, get_export_bundle_ids())
  expect_identical(get_export_bundle_ids(), all_bundle_ids)
  expect_true(bundles$decision_log$always_visible)
  html <- as.character(build_export_bundle_ui("bundles"))
  expect_match(html, "Decision log", fixed = TRUE)
  expect_match(html, 'value="decision_log"', fixed = TRUE)
  expect_false(grepl("hidden|display:\\s*none|<details", html))
  expect_length(gregexpr('checked="checked"', html, fixed = TRUE)[[1]], 4L)
})

test_that("the league table PNG is written from a pack", {
  skip_on_cran()
  pack <- list(
    df = data.frame(Treatment = c("A", "B"), A = c("A", "0.50 [0.10, 0.90]"),
                    B = c("", "B"), check.names = FALSE),
    cell_colors = matrix(c("#fafafa", "#fafafa", "#e8e8e8", "#D7E8D3", NA, "#e8e8e8"), 2),
    cell_text_colors = matrix(c("#000000", "#000000", "#000000", "#1E5E2A", NA, "#000000"), 2)
  )
  png_path <- tempfile(fileext = ".png")
  on.exit(unlink(png_path))
  draw_league_table_png(pack, png_path)
  expect_gt(file.size(png_path), 1000)
  expect_error(draw_league_table_png(list(df = data.frame()), png_path), "No league table")
})

test_that("Download ZIP writes the ticked bundles for the demo data", {
  skip_on_cran()
  app_dir <- testthat::test_path("..", "..", "inst", "app")
  if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
  withr::local_dir(app_dir)
  suppressPackageStartupMessages(source("app.R", local = TRUE, encoding = "UTF-8"))
  initial <- list(result = load_demo_cinema_data(), format = "binary", effect_measure = "OR")
  shiny::testServer(make_server(initial), {
    session$flushReact()
    session$setInputs(`module_a-run_analysis` = 1)
    for (i in 1:3) session$flushReact()
    expect_equal(current(), "review")
    session$setInputs(`module_d-bundles` = c("decision_log", "reproducibility"))
    zip_path <- output[["module_d-dl_bundle"]]
    on.exit(unlink(zip_path))
    zipped <- zip::zip_list(zip_path)$filename
    expect_setequal(sub("_[0-9]{8}", "", zipped),
                    c("decision_log.docx", "decision_log.xlsx", "reproducibility.R",
                      "netmeta_object.rds", "cinema_netmetaviz.csv"))
    session$setInputs(`module_d-bundles` = c("reproducibility", "tables"))
    zip_path <- output[["module_d-dl_bundle"]]
    zipped <- zip::zip_list(zip_path)$filename
    expect_true(any(grepl("^cinema_netmetaviz_.*[.]csv$", zipped)))
    expect_true(any(grepl("^tests_of_inconsistency_.*[.]docx$", zipped)))
    expect_true(any(grepl("^pairwise_appendix_.*[.]docx$", zipped)))
    session$setInputs(`module_d-bundles` = c("tables", "figures"))
    zip_path <- output[["module_d-dl_bundle"]]
    zipped <- zip::zip_list(zip_path)$filename
    expect_true(all(grepl(paste0("^(cinema_summary|league_table|robmen_table|",
                                 "robmen_pairwise_comparisons|tests_of_inconsistency|",
                                 "pairwise_appendix|forest_plot|netgraph)_"),
                          zipped)))
    pairwise_csv <- grep("^robmen_pairwise_comparisons_.*[.]csv$", zipped, value = TRUE)
    expect_length(pairwise_csv, 1)
    unzip_dir <- withr::local_tempdir()
    utils::unzip(zip_path, files = pairwise_csv, exdir = unzip_dir)
    pairwise <- utils::read.csv(file.path(unzip_dir, pairwise_csv))
    expect_named(pairwise, c("comparison", "numstudies", "samplesize", "total.numstudies",
                             "total.samplesize", "compgroup", "treat1", "treat2",
                             "known_unknowns", "unknown_unknowns", "proposed",
                             "overall_bias"))
    expect_true(all(unlist(pairwise[, 9:12]) %in% 0:3))
    expect_true(any(grepl("^league_table_.*[.]png$", zipped)))
    expect_true(any(grepl("^forest_plot_.*[.]png$", zipped)))
    expect_true(any(grepl("^netgraph_.*[.]png$", zipped)))
    expect_true(any(grepl("^league_table_.*[.]xlsx$", zipped)))
    expect_true(any(grepl("^cinema_summary_.*[.]docx$", zipped)))
    expect_false("decision_log.docx" %in% zipped)
  })
})

test_that("pastel edge colours are a visible blend of fill and text colours", {
  fill <- c(High = "#d7e8d3", "Very low" = "#e8d0d0")
  text <- c("Very low" = "#8b0000", High = "#1E5E2A")
  blended <- blend_colours(fill, text, weight = 0.4)
  expect_identical(names(blended), names(fill))
  expect_identical(unname(blended), c("#8DB18F", "#C37D7D"))
})
