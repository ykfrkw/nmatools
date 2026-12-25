# Tests pinning the numbers and records of the frequentist pipeline: continuity
# correction, batch data, effect measure of the rare-event path, arm pooling,
# direction of benefit, model labels, multi-arm covariances and what the
# Mantel-Haenszel path leaves out. Expected values come from formulas or from
# direct meta / netmeta calls.

freq_arms <- function(id, t, ...) {
  data.frame(id = id, t = t, ..., stringsAsFactors = FALSE)
}

# Three of six two-arm trials have a zero cell; the event rate is 14%.
freq_zero_cells <- function() {
  freq_arms(rep(1:6, each = 2), rep(c("A", "B"), 6), n = 30,
            r = c(6, 0, 5, 0, 7, 0, 6, 5, 7, 6, 5, 5))
}

# Three treatments; the outcome increases from A to B to C.
freq_ordered <- function() {
  freq_arms(rep(1:6, each = 2),
            c("A", "B", "A", "B", "A", "C", "A", "C", "B", "C", "B", "C"),
            n = 100, r = c(20, 35, 22, 36, 20, 50, 22, 52, 35, 50, 34, 51),
            m = c(5, 7, 5, 7.2, 5, 10, 5, 10.1, 7, 10, 7, 10.2), s = 3)
}

# Treatment C has no events in its two trials.
freq_zero_treatment <- function() {
  freq_arms(rep(1:7, each = 2),
            c("A", "B", "A", "B", "A", "B", "A", "C", "A", "C", "A", "D",
              "B", "D"),
            n = 100, r = c(3, 2, 4, 1, 2, 3, 3, 0, 2, 0, 1, 3, 2, 4))
}

# Run netmetawrap() without drawing. Returns the fit, the output directory, the
# warnings and messages, and the arguments the plot helpers received.
freq_run <- function(data, ..., env = parent.frame()) {
  drawn <- new.env(parent = emptyenv())
  record <- function(key) function(...) {
    drawn[[key]] <- list(...)
    invisible(NULL)
  }
  testthat::local_mocked_bindings(
    .save_plot               = record("plot"),
    .save_fitted_plot        = record("forest"),
    .save_metalist_paged     = record("netpairwise"),
    .save_netsplit_paged     = record("netsplit"),
    .save_netcontrib_heatmap = record("contributions"),
    .package = "nmatools"
  )
  args <- utils::modifyList(
    list(studlab = "id", treat = "t", outcome = "o", n = "n",
         reference.group = "A", trim = FALSE,
         path = withr::local_tempdir(.local_envir = env)),
    list(...)
  )
  warns <- msgs <- character(0)
  fit <- withCallingHandlers(
    do.call(nmatools::netmetawrap, c(list(data = data), args)),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  list(fit = fit, dir = file.path(args$path, "o"), warnings = warns,
       messages = msgs, drawn = as.list(drawn))
}

freq_pairwise <- function(d, sm = "OR") {
  meta::pairwise(treat = t, event = r, n = n, studlab = id, data = d, sm = sm)
}

freq_prepare <- function(d) {
  nmatools:::.prepare_data(d, "id", "t", "n", "r", NULL, NULL, TRUE)
}

# ── Continuity correction ────────────────────────────────────────────────────

test_that("inverse variance uses a continuity correction of 0.5", {
  d   <- freq_zero_cells()
  res <- freq_run(d, event = "r", sm = "OR")

  # Trial 1 by hand: B 0/30 versus A 6/30.
  first <- which(res$fit$studlab == "1")
  expect_equal(abs(res$fit$TE[first]),
               abs(log((0.5 / 30.5) / (6.5 / 24.5))))
  expect_equal(res$fit$seTE[first],
               sqrt(1 / 0.5 + 1 / 30.5 + 1 / 6.5 + 1 / 24.5))
  direct <- netmeta::netmeta(freq_pairwise(d), reference.group = "A",
                             method.tau = "REML")
  expect_equal(res$fit$TE.random["B", "A"], direct$TE.random["B", "A"],
               tolerance = 1e-6)

  old <- freq_run(d, event = "r", sm = "OR", netmeta_args = list(incr = 0.001))
  expect_equal(abs(old$fit$TE[first]),
               abs(log((0.001 / 30.001) / (6.001 / 24.001))))
})

test_that("zero cells are reported with a Mantel-Haenszel comparison", {
  d   <- freq_zero_cells()
  res <- freq_run(d, event = "r", sm = "OR")
  expect_match(res$warnings, "3 of 6 (1, 2, 3)", fixed = TRUE, all = FALSE)

  note <- readLines(file.path(res$dir, "zero_cells_o.txt"))
  expect_match(note, "continuity correction 0.5", all = FALSE)
  skip_if_not_installed("readxl")
  tab <- readxl::read_excel(file.path(res$dir, "zero_cell_comparison_o.xlsx"))
  a <- d$r[d$t == "B"]
  b <- d$r[d$t == "A"]
  mh_or <- sum(a * (30 - b) / 60) / sum(b * (30 - a) / 60)
  expect_equal(tab$estimate[tab$method_id == "MH"], mh_or, tolerance = 1e-6)
  expect_equal(tab$estimate[tab$method_id == "IV_primary"],
               exp(res$fit$TE.random["B", "A"]), tolerance = 1e-6)
})

test_that("the correction changes nothing without zero cells", {
  d   <- freq_ordered()
  new <- freq_run(d, event = "r", sm = "OR")
  old <- freq_run(d, event = "r", sm = "OR", netmeta_args = list(incr = 0.001))
  expect_identical(new$fit$TE.random, old$fit$TE.random)
  expect_identical(new$fit$seTE.random, old$fit$seTE.random)
  expect_length(list.files(new$dir, pattern = "zero_cell"), 0L)
})

# ── Batch: per-outcome data ──────────────────────────────────────────────────

test_that("run_nma_batch replaces data whole and merges *_args lists", {
  calls <- list()
  testthat::local_mocked_bindings(
    netmetawrap = function(...) {
      calls[[length(calls) + 1L]] <<- list(...)
      invisible(NULL)
    },
    .package = "nmatools"
  )
  shared <- freq_arms(rep(1:4, each = 2), c("A", "B"), n = 100, r = 1:8)
  own    <- freq_arms(rep(1:2, each = 2), c("A", "B"), n = 100, r = 41:44)
  dots   <- freq_arms(9, "A", n = 1, extra = 1)
  suppressMessages(nmatools::run_nma_batch(
    list(list(outcome = "x", data = own, netmeta_args = list(incr = 0.1)),
         list(outcome = "y")),
    data = dots, netmeta_args = list(method.tau = "DL"),
    .default_args = list(data = shared)
  ))
  expect_identical(calls[[1]]$data, own)
  expect_identical(calls[[2]]$data, dots)
  expect_mapequal(calls[[1]]$netmeta_args, list(method.tau = "DL", incr = 0.1))
})

# ── Effect measure of the rare-event path ────────────────────────────────────

test_that("the rare-event path never replaces a risk ratio by an odds ratio", {
  d <- freq_zero_treatment()
  expect_error(freq_run(d, event = "r", sm = "RR", rare_events = "always"),
               "needs sm = \"OR\"", fixed = TRUE)
  expect_error(
    freq_run(d, event = "r", sm = "RR", rare_events = "never",
             netmeta_args = list(method = "MH", common = TRUE, random = FALSE)),
    "odds ratios only", fixed = TRUE
  )

  res <- freq_run(d, event = "r", sm = "RR")
  expect_match(res$warnings, "stays inverse-variance", all = FALSE)
  expect_identical(res$fit$sm, "RR")
  direct <- netmeta::netmeta(freq_pairwise(d, "RR"), reference.group = "A",
                             method.tau = "REML")
  expect_equal(res$fit$TE.random["B", "A"], direct$TE.random["B", "A"],
               tolerance = 1e-6)
  # Risk ratios and odds ratios are kept on separate sheets.
  skip_if_not_installed("readxl")
  xlsx <- file.path(res$dir, "zero_cell_comparison_o.xlsx")
  expect_identical(readxl::excel_sheets(xlsx), c("RR", "OR"))
})

test_that("sensitivity tables and plots name one effect measure per heading", {
  d   <- freq_ordered()
  tab <- suppressMessages(nmatools:::.run_rare_nma_sensitivity(
    freq_pairwise(d, "RR"), sm = "RR", reference.group = "A",
    small.values = "undesirable"
  ))
  expect_identical(unique(tab$sm), "OR")
  iv_or <- netmeta::netmeta(freq_pairwise(d), reference.group = "A",
                            method.tau = "DL")
  expect_equal(tab$TE[tab$method_id == "IV_RE_CC" & tab$treat == "C"],
               iv_or$TE.random["C", "A"], tolerance = 1e-6)
  expect_true("sm" %in% names(nmatools:::.format_rare_method_table(tab, "A")))

  # A table saved by an older version: no sm column, OR and RR rows mixed.
  tab$sm <- NULL
  headings <- list()
  testthat::local_mocked_bindings(
    forest = function(x, ..., rightlabs) {
      headings[[length(headings) + 1L]] <<- list(sm = rightlabs[1L],
                                                 rows = x$studlab)
    },
    .package = "meta"
  )
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  nmatools::plot_rare_nma_sensitivity(tab[tab$treat == "B", ], sm = "RR")
  expect_identical(vapply(headings, `[[`, "", "sm"), c("OR", "RR"))
  expect_identical(headings[[1]]$rows, c("MH (primary)", "NCH"))
})

# ── Arm-level data preparation ───────────────────────────────────────────────

test_that("pooled arms are named and incomplete rows cannot remove an arm", {
  d <- freq_arms(rep(1:4, each = 2), c("A", "B"), n = 100,
                 r = c(20, 30, 22, 35, 18, 29, 25, 31))
  expect_no_warning(freq_prepare(d))

  extra <- rbind(d, freq_arms(1, "B", n = 50, r = 10))
  expect_warning(out <- freq_prepare(extra), "pooled into one arm: 1 (B)",
                 fixed = TRUE)
  expect_equal(out$event[out$studlab == 1 & out$treatment == "B"], 40)
  expect_equal(out$n[out$studlab == 1 & out$treatment == "B"], 150)

  with_na <- rbind(d, freq_arms(1, "B", n = NA, r = NA))
  expect_warning(out <- freq_prepare(with_na), "dropped: 1 (B)", fixed = TRUE)
  expect_equal(as.data.frame(out), as.data.frame(freq_prepare(d)))

  # A study that does not report the outcome is only mentioned.
  unreported <- rbind(d, freq_arms(5, c("A", "B"), n = 100, r = NA))
  expect_no_warning(
    expect_message(out <- freq_prepare(unreported), "without data.*: 5")
  )
  expect_equal(nrow(out), 8L)
})

test_that("incomplete continuous rows are dropped before pooling", {
  d <- freq_arms(rep(1:2, each = 2), c("A", "B"), n = 20,
                 m = c(5, 6, 5, 7), s = 2)
  bad <- rbind(d, freq_arms(1, "B", n = 20, m = NA, s = 2))
  prepare <- function(x) nmatools:::.prepare_data(x, "id", "t", "n", NULL, "m",
                                                  "s", FALSE)
  expect_warning(out <- prepare(bad), "dropped: 1 (B)", fixed = TRUE)
  expect_equal(as.data.frame(out), as.data.frame(prepare(d)))
})

test_that("factor and text columns are converted by label", {
  r <- c(20, 5, 30, 20)
  d <- freq_arms(rep(1:2, each = 2), c("A", "B"), n = 100, r = r)
  expect_equal(freq_prepare(transform(d, r = factor(r)))$event, r)
  expect_equal(freq_prepare(transform(d, r = as.character(r)))$event, r)
  expect_error(freq_prepare(transform(d, r = c("20", "5", "n.r.", "20"))),
               "Column `r` must be numeric. Not a number: \"n.r.\"",
               fixed = TRUE)
})

# ── Direction of benefit ─────────────────────────────────────────────────────

test_that("small.values is stored and the forest puts the best on top", {
  d <- freq_ordered()
  outcome_args <- list(
    binary     = list(event = "r", sm = "OR"),
    continuous = list(mean_col = "m", sd_col = "s", sm = "MD")
  )
  # The outcome rises from A to C, so C is best when small is undesirable.
  best <- c(undesirable = "C", desirable = "A")
  for (type in names(outcome_args)) {
    for (sv in names(best)) {
      res <- do.call(freq_run, c(list(d), outcome_args[[type]],
                                 small.values = sv, reference.group = "B"))
      where <- paste(type, sv)
      saved <- readRDS(file.path(res$dir, "netmeta_o.rds"))
      expect_identical(saved$small.values, sv, label = where)
      pscore <- netmeta::netrank(saved)$ranking.random
      expect_identical(names(which.max(pscore)), best[[sv]], label = where)
      grDevices::pdf(NULL)
      rows <- res$drawn$forest$plot_fn()
      grDevices::dev.off()
      expect_identical(rows$treat[1L], best[[sv]], label = where)
    }
  }
})

# ── Model labels ─────────────────────────────────────────────────────────────

test_that("plot headings and pooling follow the fitted model", {
  d <- freq_ordered()
  headings <- function(res) {
    grDevices::pdf(NULL)
    withr::defer(grDevices::dev.off())
    merged <- environment(res$drawn$forest$plot_fn)$merged_forest
    c(merged$smlab, res$drawn$netpairwise$forest_args$smlab)
  }
  re <- freq_run(d, event = "r", sm = "OR")
  expect_identical(headings(re), rep("o\n(Random Effects Model)", 2L))
  expect_true(re$drawn$netpairwise$obj$random)

  ce <- freq_run(d, event = "r", sm = "OR",
                 netmeta_args = list(common = TRUE, random = FALSE))
  expect_identical(headings(ce), rep("o\n(Common Effect Model)", 2L))

  mh <- freq_run(d, event = "r", sm = "OR", rare_events = "always")
  expect_identical(headings(mh),
                   rep("o\n(Common Effect Model, Mantel-Haenszel)", 2L))
  # The pairwise plot pools each comparison by Mantel-Haenszel, too.
  ab <- d[d$id %in% 1:2, ]
  a  <- ab$r[ab$t == "B"]
  b  <- ab$r[ab$t == "A"]
  expect_equal(
    exp(mh$drawn$netpairwise$obj$TE.common.w[["B:A"]]),
    sum(a * (100 - b) / 200) / sum(b * (100 - a) / 200)
  )
  expect_true(mh$drawn$netpairwise$obj$common)
  expect_false(mh$drawn$netpairwise$obj$random)
  expect_false(mh$drawn$netpairwise$forest_args$prediction)
  expect_false(mh$drawn$netsplit$prediction)
})

# ── Multi-arm covariances ────────────────────────────────────────────────────

test_that("build_w2i_netmeta gives one tau^2 whatever the reference", {
  d      <- nmatools::load_w2i()
  direct <- netmeta::netmeta(freq_pairwise(d), method.tau = "REML")
  expect_equal(direct$tau^2, 0.1021, tolerance = 1e-3)
  for (ref in c("Pharmacotherapy", "CBT-I", "Combination")) {
    net <- nmatools::build_w2i_netmeta("remission_lt", reference = ref)
    expect_equal(net$tau^2, direct$tau^2, tolerance = 1e-4, label = ref)
    expect_equal(net$TE.random["CBT-I", "Pharmacotherapy"],
                 direct$TE.random["CBT-I", "Pharmacotherapy"],
                 tolerance = 1e-4, label = ref)
    expect_identical(net$reference.group, ref)
  }
})

# ── What the switch to Mantel-Haenszel leaves behind ─────────────────────────

test_that("one zero arm triggers the switch only below a 5% event rate", {
  flow <- function(events) {
    d <- freq_arms(rep(1:20, each = 2), c("A", "B"), n = 100, r = events)
    nmatools:::.rare_nma_diagnostics(freq_pairwise(d))$rare_flow
  }
  expect_false(flow(rep(5:4, 20)))
  expect_true(flow(c(5, 0, rep(5:4, 19))))
  expect_false(flow(c(6, 0, rep(6:5, 19))))
})

test_that("an automatic switch records exclusions and the IV-RE result", {
  d   <- freq_zero_treatment()
  res <- freq_run(d, event = "r", sm = "OR")
  expect_false("C" %in% res$fit$trts)
  for (f in c("rare_diagnostics_o.txt", "netmeta_o.txt")) {
    txt <- readLines(file.path(res$dir, f))
    expect_match(txt, "Excluded from the primary analysis (MH)", fixed = TRUE,
                 all = FALSE)
    expect_match(txt, "Treatment C: 0 / 200 events; studies: 4, 5",
                 fixed = TRUE, all = FALSE)
  }
  tab  <- readRDS(file.path(res$dir, "method_table_o.rds"))
  # The pairwise plot has a finite pooled estimate for every comparison.
  np <- res$drawn$netpairwise$obj
  expect_true(all(is.finite(np$TE.common.w)))
  expect_length(grep("C", np$subgroup), 0L)

  gone <- tab[tab$method_id == "MH" & tab$treat == "C", ]
  expect_match(gone$status, "excluded")

  direct <- netmeta::netmeta(freq_pairwise(d), reference.group = "A",
                             method.tau = "REML")
  iv <- readRDS(file.path(res$dir, "sensitivity_iv_re_o.rds"))
  expect_equal(iv$TE.random["C", "A"], direct$TE.random["C", "A"],
               tolerance = 1e-6)
  expect_match(res$messages, "sensitivity_iv_re_o", all = FALSE)
  expect_match(readLines(file.path(res$dir, "rare_diagnostics_o.txt")),
               "sensitivity_iv_re_o", all = FALSE)

  expect_error(freq_run(d, event = "r", sm = "OR", reference.group = "C"),
               "reference treatment \"C\" was excluded", fixed = TRUE)
})

# ── Standardised mean difference ─────────────────────────────────────────────

test_that("SMD is Cohen's d, as documented", {
  d <- freq_arms(rep(1:3, each = 2), c("A", "B"), n = c(10, 12, 15, 14, 9, 11),
                 m = c(5, 3, 6, 5, 7, 4), s = c(2, 2.5, 3, 2, 2, 3))
  res <- freq_run(d, mean_col = "m", sd_col = "s", sm = "SMD")
  sd_pooled <- sqrt((9 * 2^2 + 11 * 2.5^2) / 20)
  expect_equal(abs(res$fit$TE[res$fit$studlab == "1"]), 2 / sd_pooled)
})
