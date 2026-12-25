# Tests for the "Several outcomes" stage: snapshots of an analysis, their file,
# the figures drawn from them, and the server.

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
library(shiny)
for (file in c("utils.R", "_queue.R", "_review_file.R", "_outcomes.R", "_outcomes_figures.R",
               "module_E_outcomes.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}

fit_binary <- function(events = c(20, 30, 25, 40, 22, 45), common = FALSE) {
  arms <- data.frame(study = c(1, 1, 2, 2, 3, 3, 3)[seq_along(c(events, 1))],
                     treat = c("P", "A", "P", "B", "P", "A", "B"),
                     event = c(events, 50), n = 100)
  pairs <- meta::pairwise(treat = treat, event = event, n = n, studlab = study,
                          data = arms, sm = "OR")
  netmeta::netmeta(pairs, common = common, random = !common, reference.group = "P")
}
merged_ratings <- data.frame(
  comparison = c("A vs P", "B vs P", "A vs B"), confidence = c("", "Low", ""),
  suggested_confidence = c("High", "High", "Moderate"))
make_outcome <- function(name = "Remission", group = "", net = fit_binary(), ...) {
  new_outcome(net, merged_ratings, "undesirable", name, group, ...)
}

test_that("a snapshot keeps the estimates, the chosen ratings and each arm once", {
  net <- fit_binary()
  outcome <- make_outcome(net = net)
  expect_equal(outcome$TE, unname(net$TE.random[net$trts, net$trts]))
  expect_equal(outcome$ratings$rating, c("High", "Low", "Moderate"))
  expect_equal(nrow(outcome$arms), 7)
  expect_named(outcome$arms, c("treat", "event", "n"))
  common <- fit_binary(common = TRUE)
  expect_equal(make_outcome(net = common)$TE, unname(common$TE.common[common$trts, common$trts]))
})

test_that("the risk is pooled from the reference arms unless one is typed for that reference", {
  outcome <- make_outcome()
  pooled <- meta::metaprop(event = c(20, 25, 22), n = rep(100, 3), method = "GLMM",
                           sm = "PLOGIT", method.tau = "ML")
  expect_equal(get_outcome_risk(outcome, "P"), plogis(pooled$TE.random))
  outcome$risks$P <- 0.4
  expect_equal(get_outcome_risk(outcome, "P"), 0.4)
  expect_false(isTRUE(all.equal(get_outcome_risk(outcome, "A"), 0.4)))
  outcome$sm <- "SMD"
  expect_equal(get_risk_problem(outcome, "A"), "no risk entered")
  expect_equal(get_risk_problem(outcome, "P"), "")
  outcome$sm <- "MD"
  expect_equal(get_risk_problem(outcome, "P"), "standard deviation unknown")
})

test_that("saving and loading gives the same outcomes back", {
  first <- make_outcome("寛解 \"x\"", "Post")
  first$risks <- list(P = 0.25)
  second <- make_outcome("Dropout", n_open = 3L)
  loaded <- read_outcomes_json(write_outcomes_json(list(first, second)))
  expect_null(loaded$error)
  for (part in c("name", "group", "TE", "pval", "arms", "ratings", "risks", "treatments",
                 "reference", "small_values", "n_open")) {
    expect_equal(loaded$outcomes[[1]][[part]], first[[part]], info = part)
    expect_equal(loaded$outcomes[[2]][[part]], second[[part]], info = part)
  }
})

test_that("files with an unexpected content are refused with a sentence", {
  expect_equal(read_outcomes_json("not json")$error, OUTCOME_FILE_NOT)
  expect_equal(read_outcomes_json('{"format":"nmatools-review","version":2}')$error,
               OUTCOME_FILE_NOT)
  good <- jsonlite::fromJSON(write_outcomes_json(list(make_outcome())), simplifyVector = FALSE)
  read_changed <- function(change) {
    read_outcomes_json(jsonlite::toJSON(change(good), auto_unbox = TRUE, null = "null", digits = NA))
  }
  expect_null(read_changed(identity)$error)
  expect_equal(read_changed(function(f) { f$version <- 9; f })$error, OUTCOME_FILE_NEWER)
  broken <- list(
    function(f) { f$outcomes <- list(); f },
    function(f) { f$outcomes[[1]]$TE <- f$outcomes[[1]]$TE[1:2]; f },
    function(f) { f$outcomes[[1]]$TE[[1]][[2]] <- "1"; f },
    function(f) { f$outcomes[[1]]$sm <- "HR"; f },
    function(f) { f$outcomes[[1]]$name <- list("a", "b"); f },
    function(f) { f$outcomes[[1]]$treatments[[2]] <- f$outcomes[[1]]$treatments[[1]]; f },
    function(f) { f$outcomes[[1]]$arms[[1]]$event <- 1000; f },
    function(f) { f$outcomes[[1]]$risks <- list(P = 5); f },
    function(f) { f$outcomes[[1]] <- "text"; f })
  for (i in seq_along(broken)) {
    expect_equal(read_changed(broken[[i]])$error, OUTCOME_FILE_UNREADABLE, info = i)
  }
})

test_that("the same name and group replaces an outcome and keeps its place and typed risk", {
  first <- make_outcome("Remission", "Post")
  first$risks <- list(P = 0.3)
  outcomes <- put_outcome(put_outcome(list(), first), make_outcome("Remission", "Later"))
  updated <- put_outcome(outcomes, make_outcome("Remission", "Post", n_open = 2L))
  expect_length(updated, 2)
  expect_equal(updated[[1]]$n_open, 2L)
  expect_equal(updated[[1]]$risks$P, 0.3)
})

test_that("the app's Kilim table equals kilim() on the fitted networks", {
  nets <- list(fit_binary(), fit_binary(c(10, 12, 9, 30, 11, 14)))
  outcomes <- list(make_outcome("One", net = nets[[1]]), make_outcome("Two", net = nets[[2]]))
  report <- data.frame(Comparison = c("A:P", "B:P", "A:B"),
                       `Confidence rating` = c("High", "Low", "Moderate"), check.names = FALSE)
  direct <- lapply(1:2, function(i) {
    list(x = nets[[i]], name = letters[i], label = c("One", "Two")[i], reference = "P",
         small_values = "undesirable", cinema = report)
  })
  for (palette in c("pastel", "classic", "colorblind", "GrRd", "GrYlRd")) {
    from_app <- build_kilim_table(outcomes, "P", palette, c("A", "B", "P"))
    from_r <- nmatools:::.kilim_table(direct, reference = "P", palette = palette)
    expect_equal(unname(from_app$cells), unname(from_r$cells))
    expect_equal(from_app$bg, from_r$bg)
    expect_equal(from_app$header, from_r$header)
  }
  # Hand check of one cell and its colour
  expect_match(from_app$cells[from_app$cells[[1]] == "A", 2],
               sprintf("%.2f", exp(nets[[1]]$TE.random["A", "P"])), fixed = TRUE)
})

test_that("treatments missing from an outcome are shown as missing, not as an effect", {
  wide <- make_outcome("One")
  narrow <- make_outcome("Two")
  keep <- match(c("A", "P"), narrow$treatments)
  for (part in OUTCOME_MATRICES) narrow[[part]] <- narrow[[part]][keep, keep]
  narrow$treatments <- c("A", "P")
  expect_equal(get_shared_treatments(list(wide, narrow)), c("A", "P"))
  table <- build_kilim_table(list(wide, narrow), "P", "pastel")
  expect_true(is.na(table$cells[table$cells[[1]] == "B", 3]))
  expect_match(as.character(build_kilim_html(table, "pastel")), "Not in this network")
  note <- as.character(build_figure_note(list(wide, narrow), "P", "kilim", "rating"))
  expect_match(note, "Not in every outcome: B")
})

test_that("the note names outcomes left out, unchecked or without a rating", {
  checked <- make_outcome("One")
  score <- make_outcome("Score", n_open = 2L)
  score$sm <- "SMD"
  score$ratings <- score$ratings[-1, ]
  note <- as.character(build_figure_note(list(checked, score), "P", "vitruvian", "rating"))
  expect_match(note, "Left out of this figure: Score (no risk entered)", fixed = TRUE)
  expect_match(note, "not fully checked: Score")
  expect_match(note, "shown in grey: Score (A)", fixed = TRUE)
  expect_match(as.character(build_figure_note(list(checked), "P", "kilim", "rating")),
               "at least two outcomes")
  expect_null(build_figure_note(list(checked, checked), "P", "kilim", "rating"))
})

test_that("the server adds, edits, orders, saves, reloads and draws outcomes", {
  net <- fit_binary()
  fake_cinema <- list(cinema_results = function() list(net = net, merged = merged_ratings),
                      review_queue = function() data.frame(kind = "R5"))
  settings <- function() list(small_value_desirable = "undesirable")
  testServer(moduleE_server, args = list(cinema_module = fake_cinema, nma_settings_r = settings,
                                         has_analysis = reactive(TRUE)), {
    session$setInputs(figure = "kilim", colour_by = "rating", rating_set = "pastel",
                      pvalue_set = "GrRd", name = " ", group = "", add = 1)
    expect_length(outcomes(), 0)
    session$setInputs(name = "One", add = 2)
    session$setInputs(name = "Two", group = "Later", add = 3)
    expect_length(outcomes(), 2)
    expect_equal(outcomes()[[1]]$n_open, 1L)
    expect_equal(reference(), "P")

    session$setInputs(edit = list(row = 1, field = "risk", value = "30"))
    expect_equal(outcomes()[[1]]$risks$P, 0.3)
    session$setInputs(edit = list(row = 1, field = "risk", value = "130"))
    expect_equal(outcomes()[[1]]$risks$P, 0.3)
    session$setInputs(edit = list(row = 1, field = "risk", value = ""))
    expect_null(outcomes()[[1]]$risks$P)
    session$setInputs(edit = list(row = 2, field = "name", value = "One"))
    session$setInputs(edit = list(row = 2, field = "group", value = ""))
    expect_equal(outcomes()[[2]]$group, "Later")
    session$setInputs(move = list(what = "outcomes", order = list(2, 1)))
    expect_equal(outcomes()[[1]]$group, "Later")
    expect_equal(kilim_table()$header[2:3], c("One (Later)", "One"))
    # An order that does not fit the list changes nothing.
    for (order in list(list(1, 1), list(1), list(2, 1, 3))) {
      session$setInputs(move = list(what = "outcomes", order = order))
      expect_equal(outcomes()[[1]]$group, "Later")
    }
    session$setInputs(move = list(what = "treatments", order = list(3, 1, 2)))
    expect_equal(kilim_table()$cells[[1]], c("B", "P", "A"))

    files <- zip::zip_list(output$download)$filename
    expect_setequal(files, c("kilim.xlsx", "kilim.png", "vitruvian.png", "outcomes.json"))
    saved <- output$save
    session$setInputs(remove = 1)
    expect_length(outcomes(), 1)
    session$setInputs(load = data.frame(name = "x.json", datapath = saved))
    expect_length(outcomes(), 2)
    expect_equal(treatment_order(), c("B", "P", "A"))

    session$setInputs(colour_by = "pvalue")
    expect_equal(palette(), "GrRd")
    session$setInputs(reference = "A")
    expect_equal(reference(), "A")
  })
})

test_that("the p-value legend uses the colours of the cells", {
  for (palette in PVALUE_COLOUR_SETS) {
    scale <- build_pvalue_scale(palette, 201L)
    signed_p <- c(-0.01, -0.1, 1, 0.1, 0.01)
    expect_equal(scale$colour[c(1, 51, 101, 151, 201)],
                 nmatools:::pval_to_color_gradient(signed_p, palette = palette))
    expect_gt(length(unique(scale$colour)), 150)
  }
})

test_that("a treatment found only in the second outcome can be placed first", {
  narrow <- make_outcome("One")
  keep <- match(c("A", "P"), narrow$treatments)
  for (part in OUTCOME_MATRICES) narrow[[part]] <- narrow[[part]][keep, keep]
  narrow$treatments <- c("A", "P")
  table <- build_kilim_table(list(narrow, make_outcome("Two")), "P", "GrRd", c("B", "P"))
  expect_equal(table$cells[[1]], c("B", "P", "A"))
  file <- withr::local_tempfile(fileext = ".png")
  expect_gt(file.size(write_kilim_png(table, "GrRd", file)), 1000)
})

test_that("the Vitruvian panels follow the order of the treatments", {
  spec <- build_outcome_specs(list(make_outcome("One"), make_outcome("Two")), "P", with_risk = TRUE)
  get_panels <- function(...) {
    plot <- suppressWarnings(nmatools::vitruvian(spec, reference = "P", palette = "GrRd",
                                                 show_legend = FALSE, ...))
    levels(plot$data$trt_label)
  }
  expect_equal(get_panels(treatments = c("B", "P", "A")), c("P", "B", "A"))
  expect_equal(get_panels(treatments = c("B", "P", "A"), reference_first = FALSE), c("B", "P", "A"))
})
