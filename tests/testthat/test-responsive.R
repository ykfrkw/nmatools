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
