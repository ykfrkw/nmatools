# Multi-arm studies in which two arms have no events (module _zero_cells.R).

for (.loc in c("en_US.UTF-8", "C.UTF-8", "en_US.utf8", "C.utf8")) {
  if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", .loc)))) break
}

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")

load_app_modules <- function() {
  modules <- new.env(parent = globalenv())
  suppressPackageStartupMessages({
    library(dplyr); library(stringr); library(meta); library(netmeta)
  })
  for (file in c("utils.R", "_robmen_nmr_multiarm.R", "_network_fit.R", "_zero_cells.R",
                 "module_A_data_input.R")) {
    suppressMessages(source(file.path(app_dir, "modules", file), local = modules,
                            encoding = "UTF-8"))
  }
  modules
}

make_arms <- function(event_column) {
  trials <- load_w2i()
  data.frame(studlab = trials$id, treat = trials$t, n = trials$n,
             event = trials[[event_column]], rob = "low", indirectness = "low")
}

test_that("a three-arm study with two event-free arms can be analysed", {
  modules <- load_app_modules()
  for (event_column in c("n_dropout", "n_dropout_pt")) {
    for (sm in c("OR", "RR")) {
      converted <- modules$convert_binary(make_arms(event_column), sm)
      expect_null(converted$error)
      expect_match(converted$warning, "Vallieres2005")

      study <- converted$data[converted$data$studlab == "Vallieres2005", ]
      expect_equal(nrow(study), 3L)
      expect_false(anyNA(study[c("y", "se")]))
      effect <- stats::setNames(study$y, paste(study$t1, study$t2))
      expect_equal(effect[["CBT-I Combination"]],
                   effect[["CBT-I Pharmacotherapy"]] - effect[["Combination Pharmacotherapy"]])

      net <- modules$fit_network(converted$data, "Pharmacotherapy", sm, "random", "REML")
      expect_true("Vallieres2005" %in% net$studlab)
      expect_equal(net$k, 9L)
    }
  }
})

test_that("the app agrees with pairwise(allstudies = TRUE) when every study has an event", {
  modules <- load_app_modules()
  arms <- make_arms("n_dropout")
  net <- modules$fit_network(modules$convert_binary(arms, "OR")$data, "Pharmacotherapy", "OR",
                             "random", "REML")
  contrasts <- meta::pairwise(treat = treat, event = event, n = n, studlab = studlab,
                              data = arms, sm = "OR", allstudies = TRUE)
  direct <- netmeta::netmeta(contrasts, common = FALSE, method.tau = "REML",
                             reference.group = "Pharmacotherapy")
  expect_equal(net$TE.random, direct$TE.random)
  expect_equal(net$seTE.random, direct$seTE.random)
  expect_equal(net$tau, direct$tau)
})

test_that("studies without any event stay out, and other data do not change", {
  modules <- load_app_modules()
  arms <- make_arms("r")
  expected <- meta::pairwise(treat = treat, event = event, n = n, studlab = studlab,
                             data = arms, sm = "OR")
  converted <- modules$convert_binary(arms, "OR")
  expect_null(converted$warning)
  expect_equal(converted$data$y, as.numeric(expected$TE))
  expect_equal(converted$data$se, as.numeric(expected$seTE))

  event_free <- data.frame(studlab = c("Two", "Two", "Three", "Three", "Three"),
                           treat = c("CBT-I", "Pharmacotherapy", "CBT-I", "Combination",
                                     "Pharmacotherapy"),
                           n = 20L, event = 0L, rob = "low", indirectness = "low")
  with_event_free <- modules$convert_binary(rbind(arms, event_free), "OR")
  expect_null(with_event_free$warning)
  is_event_free <- with_event_free$data$studlab %in% c("Two", "Three")
  expect_true(all(is.na(with_event_free$data$y[is_event_free])))
  net <- suppressWarnings(modules$fit_network(with_event_free$data, "Pharmacotherapy", "OR",
                                              "random", "REML"))
  expect_false(any(c("Two", "Three") %in% net$studlab))
})
