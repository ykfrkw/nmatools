# Tests for the second consistency check against the official ROB-MEN app:
# evidence type from study counts, the contribution matrix of the model in use,
# blank pairwise judgements, a person's overall pairwise judgement flowing
# downstream, the Pairwise Comparisons Table export and named contributions.

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

modules_dir <- testthat::test_path("..", "..", "inst", "app", "modules")
if (!dir.exists(modules_dir)) modules_dir <- system.file("app", "modules", package = "nmatools")
for (file in c("utils.R", "_robmen_auto.R", "module_C_robmen.R", "_export_helpers.R")) {
  source(file.path(modules_dir, file), local = TRUE, encoding = "UTF-8")
}

FAV_ONE <- "Substantial contribution from bias – favouring one treatment"
NO_CONTRIB <- "No substantial contribution from bias"
NOT_JUDGED <- "Could not be judged"

build_chain_network <- function() {
  studies <- data.frame(studlab = c("s1", "s2", "s3", "s4"),
                        treat1 = c("A", "A", "B", "B"), treat2 = c("B", "B", "C", "C"),
                        TE = c(0.2, 0.3, 0.1, 0.15), seTE = c(0.10, 0.12, 0.10, 0.11))
  netmeta::netmeta(TE, seTE, treat1, treat2, studlab, data = studies,
                   common = TRUE, random = TRUE)
}

test_that("an estimate without any direct study is indirect, though netsplit lists it", {
  skip_if_not_installed("netmeta")
  net <- build_chain_network()
  split <- netmeta::netsplit(net)
  # netsplit() lists A:C with k = 0, which made every estimate "mixed" before.
  expect_true(any(split$comparison %in% c("A:C", "C:A")))
  expect_equal(get_evidence_type(c("A", "A", "B"), c("B", "C", "C"), split, net),
               c("mixed", "indirect", "mixed"))
  expect_equal(get_evidence_type(c("A", "C"), c("C", "A"), NULL, net),
               c("indirect", "indirect"))
  expect_equal(get_evidence_type("A", "C"), "mixed")
})

test_that("the indirect-only branches of the final rating are reachable", {
  skip_if_not_installed("netmeta")
  net <- build_chain_network()
  evidence <- get_evidence_type("A", "C", netmeta::netsplit(net), net)
  rate <- function(pct_a, pct_c, pairwise_overall) {
    compute_robmen_auto_row("A vs C", 0.3, evidence, "A", "C", pct_a, pct_c,
                            sse_auto = NOT_JUDGED,
                            pairwise_overall = pairwise_overall)$robmen_auto
  }
  # ProposeOverallRob: no substantial contribution, indirect, no bias -> Low
  expect_equal(rate(0, 0, "No bias detected"), "Low risk")
  # favouring A, indirect, pairwise bias favouring A -> High
  expect_equal(rate(40, 0, "Suspected bias favouring A"), "High risk")
  expect_equal(rate(40, 0, "Suspected bias favouring C"), "Some concerns")
  # A blank pairwise judgement is no evaluation (ol = 0): never Low risk
  expect_equal(rate(0, 0, ""), "Some concerns")
  # The same estimate treated as mixed cannot use the indirect branch
  expect_equal(compute_robmen_auto_row("A vs C", 0.3, "mixed", "A", "C", 0, 0,
                                       sse_auto = NOT_JUDGED,
                                       pairwise_overall = "No bias detected")$robmen_auto,
               "Some concerns")
})

test_that("the contribution matrix follows the model of the analysis", {
  common_matrix <- matrix(c(1, 0.4, 0, 0.6), 2, dimnames = list(c("A:B", "A:C"), c("A:B", "B:C")))
  random_matrix <- matrix(c(1, 0.5, 0, 0.5), 2, dimnames = dimnames(common_matrix))
  contrib <- list(common = common_matrix, random = random_matrix)
  expect_identical(get_contrib_matrix(contrib, "common"), common_matrix)
  expect_identical(get_contrib_matrix(contrib, "fixed"), common_matrix)
  expect_identical(get_contrib_matrix(contrib, "random"), random_matrix)
  expect_identical(get_contrib_matrix(list(random = random_matrix), "common"), random_matrix)
  expect_identical(get_contrib_matrix(list(common = common_matrix), "random"), common_matrix)
  expect_null(get_contrib_matrix(NULL, "common"))
})

test_that("blank within / across judgements stay blank", {
  expect_equal(compute_overall_pw("", "", "A", "B"), "")
  expect_equal(compute_overall_pw("No bias detected", "", "A", "B"), "")
  expect_equal(compute_overall_pw("Not applicable", "No bias detected", "A", "B"),
               "No bias detected")
  expect_equal(derive_indirect_bias("", "A", "B"), "")
})

test_that("a person's overall pairwise judgement is kept and turns provisional", {
  proposal <- "No bias detected"
  expect_equal(resolve_pairwise_overall(proposal),
               list(value = proposal, is_manual = FALSE, is_stale = FALSE))
  manual <- list(value = "Suspected bias favouring A", basis = proposal)
  kept <- resolve_pairwise_overall(proposal, manual)
  expect_equal(kept$value, "Suspected bias favouring A")
  expect_false(kept$is_stale)
  moved <- resolve_pairwise_overall("Suspected bias favouring B", manual)
  expect_equal(moved$value, "Suspected bias favouring A")
  expect_true(moved$is_stale)
})

test_that("the app's own dropdown updates are told apart from a person's", {
  echo <- classify_dropdown_change("No bias detected", c("No bias detected"))
  expect_false(echo$is_manual)
  expect_length(echo$pending, 0)
  # Two quick pushes: the first echo is not a person's change either.
  both <- classify_dropdown_change("A", c("A", "B"))
  expect_false(both$is_manual)
  expect_equal(both$pending, "B")
  person <- classify_dropdown_change("Suspected bias favouring A", character(0))
  expect_true(person$is_manual)
})

test_that("the Pairwise Comparisons Table uses the official CSV columns and codes", {
  rows <- data.frame(comp_key = c("A:B", "A:C", "B:C"), t1 = c("A", "A", "B"),
                     t2 = c("B", "C", "C"), group = c("A", "B", "C"), k = c(2, 0, 0),
                     n = c(200, NA, NA), k_sr = c(3, 1, 0), n_sr = c(300, 80, NA),
                     within = c("Suspected bias favouring B", "No bias detected", ""),
                     across = c("No bias detected", "", "Suspected bias favouring C"),
                     proposed = c("Suspected bias favouring B", "", "Suspected bias favouring C"),
                     overall = c("Suspected bias favouring A", "", "Suspected bias favouring B"))
  table <- build_pairwise_export_df(rows)
  expect_named(table, c("comparison", "numstudies", "samplesize", "total.numstudies",
                        "total.samplesize", "compgroup", "treat1", "treat2",
                        "known_unknowns", "unknown_unknowns", "proposed", "overall_bias"))
  expect_equal(table$compgroup, c("groupA", "groupB", "groupC"))
  expect_equal(table$known_unknowns, c(3L, 1L, 0L))
  expect_equal(table$unknown_unknowns, c(1L, 0L, 3L))
  expect_equal(table$proposed, c(3L, 0L, 3L))
  expect_equal(table$overall_bias, c(2L, 0L, 2L))
  expect_null(build_pairwise_export_df(rows[0, ]))
})

test_that("the contribution evaluation names the favoured treatment", {
  named <- name_contribution_eval(c(FAV_ONE, FAV_ONE, FAV_ONE, NO_CONTRIB),
                                  c("CBT-I", "CBT-I", "CBT-I", "CBT-I"),
                                  c("Placebo", "Placebo", "Placebo", "Placebo"),
                                  c(40, 5, 20, 40), c(5, 40, 20, 5))
  expect_equal(named, c("Substantial contribution from bias – favouring CBT-I",
                        "Substantial contribution from bias – favouring Placebo",
                        FAV_ONE, NO_CONTRIB))
  export <- build_robmen_export_df(data.frame(
    comparison = "CBT-I vs Placebo", robmen_rating = "Some concerns",
    pct_biased_fav_t1 = 40, pct_biased_fav_t2 = 5, contribution_eval = FAV_ONE))
  expect_equal(export[["Evaluation of contribution"]],
               "Substantial contribution from bias – favouring CBT-I")
  choices <- name_contrib_choices("CBT-I", "Placebo", 40, 5)
  expect_true("Substantial – favouring CBT-I" %in% names(choices))
  expect_true(FAV_ONE %in% choices)
})

test_that("a person's overall pairwise judgement reaches the ROB-MEN table", {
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
    pairwise <- robmen_c$pairwise_table()
    row <- which(pairwise$compgroup == "groupA")[1]
    key <- pairwise$comparison[row]
    sid <- gsub("[^a-zA-Z0-9]", "_", key)
    overall_id <- paste0("module_c-ov_pw_", sid)
    total_biased <- function() {
      results <- robmen_c$robmen_results()
      sum(results$pct_biased_fav_t1 + results$pct_biased_fav_t2, na.rm = TRUE)
    }
    biased_before <- total_biased()
    proposed_before <- pairwise$proposed[row]
    favoured <- paste0("Suspected bias favouring ", pairwise$treat1[row])
    # The first value is the rendered one; the second is the person's choice.
    do.call(session$setInputs, stats::setNames(list("No bias detected"), overall_id))
    do.call(session$setInputs, stats::setNames(list(favoured), overall_id))
    session$flushReact()
    pairwise <- robmen_c$pairwise_table()
    expect_equal(pairwise$overall_bias[row], 2L)
    expect_equal(pairwise$proposed[row], proposed_before)
    expect_gt(total_biased(), biased_before)
    expect_false(key %in% robmen_c$review_state()$provisional_keys)

    # An upstream change keeps the person's value but marks it provisional.
    within_id <- paste0("module_c-within_", sid)
    other <- paste0("Suspected bias favouring ", pairwise$treat2[row])
    do.call(session$setInputs, stats::setNames(list(other), within_id))
    session$flushReact()
    pairwise <- robmen_c$pairwise_table()
    expect_equal(pairwise$overall_bias[row], 2L)
    expect_equal(pairwise$proposed[row], 3L)
    expect_true(key %in% robmen_c$review_state()$provisional_keys)

    # "auto" copies the proposals, replacing the person's choice.
    session$setInputs(`module_c-calc_overall_pw` = 1)
    pairwise <- robmen_c$pairwise_table()
    expect_equal(pairwise$overall_bias[row], 3L)
    expect_false(key %in% robmen_c$review_state()$provisional_keys)
  })
})
