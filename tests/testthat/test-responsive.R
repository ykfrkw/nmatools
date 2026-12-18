# Purpose: Verify responsive assets and network preview dimensions.
# Inputs: Installed app and bundled demo data.
# Outputs: testthat assertions.
# Depends: shiny, htmltools, testthat.

test_that("responsive styles load last and the network has room for labels", {
  app_path <- base::system.file("app", package = "nmatools", lib.loc = .libPaths())
  if (!nzchar(app_path)) app_path <- testthat::test_path("..", "..", "inst", "app")
  withr::local_dir(app_path)
  suppressPackageStartupMessages(source("app.R", local = TRUE))
  head_html <- htmltools::renderTags(ui)$head
  expect_match(head_html, "(?s)judgement_choice[.]css.*responsive[.]css[?]v=", perl = TRUE)
  shiny::testServer(make_server(), {
    session$flushReact()
    session$setInputs(`module_a-load_demo` = 1)
    session$setInputs(`module_a-run_analysis` = 1)
    for (step_index in 1:3) session$flushReact()
    session$elapse(500)
    preview <- output[["module_d-netgraph_plot"]]
    expect_equal(preview$width, NETGRAPH_PREVIEW_WIDTH_PX)
    expect_equal(preview$height, NETGRAPH_PREVIEW_HEIGHT_PX)
    expect_gte((preview$width - preview$height) / 2, 120)
  })
})

read_app_asset <- function(file_name) {
  asset_path <- base::system.file("app", "www", file_name, package = "nmatools", lib.loc = .libPaths())
  if (!nzchar(asset_path)) asset_path <- testthat::test_path("..", "..", "inst", "app", "www", file_name)
  paste(readLines(asset_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

test_that("a confirmed, unchanged row shows Confirm as an outline so only Next is filled", {
  for (script_name in c("domain_staged_panel.js", "robmen_view.js")) {
    expect_match(read_app_asset(script_name), "is-confirmed", fixed = TRUE)
  }
  expect_match(read_app_asset("robmen.css"), "[.]bigconfirm[.]is-confirmed")
  # Next stays outlined only while an unconfirmed Confirm button is on screen.
  expect_match(read_app_asset("shell.css"), ".bigconfirm:not(.is-confirmed)", fixed = TRUE)
})

test_that("the stacked panel stays in normal flow and keeps room for the Confirm bar", {
  responsive_css <- read_app_asset("responsive.css")
  expect_match(responsive_css, "--confirm-bar-height", fixed = TRUE)
  expect_match(responsive_css, "(?s)@media \\(max-width: 1100px\\).*rb-side \\{ position: relative; max-height: none; overflow: visible",
               perl = TRUE)
  expect_match(read_app_asset("shell.css"), "[.]export-settings-title \\{ margin-top: 24px")
})
