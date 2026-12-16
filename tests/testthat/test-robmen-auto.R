# Tests for the pure ROB-MEN auto-judgement rules in
# inst/app/modules/_robmen_auto.R (Group A/B/C classification, ROB-ME Q1
# from SR counts, bias-favour ordering, Egger / qualitative across-study
# rules, SSE direction, SR reference from the data-sheet skeleton).

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

helper_path <- system.file("app", "modules", "_robmen_auto.R",
                           package = "nmatools")
if (!nzchar(helper_path) || !file.exists(helper_path)) {
  helper_path <- testthat::test_path("..", "..", "inst", "app",
                                     "modules", "_robmen_auto.R")
}
source(helper_path, local = TRUE)

NO_BIAS <- "No bias detected"
SSE_NONE <- "No evidence of small-study effects"
SSE_IN   <- "Evidence of small-study effects – reinforcing biased contribution"
SSE_NOT  <- "Evidence of small-study effects – not reinforcing biased contribution"

# ---------------------------------------------------------------------------
# Direction convention
# ---------------------------------------------------------------------------
test_that("favoured treatment depends on sign and on small_values", {
  # te = A - B < 0: A has lower values
  expect_equal(robmen_favoured_treatment(-0.3, "A", "B", "desirable"),   "A")
  expect_equal(robmen_favoured_treatment(-0.3, "A", "B", "undesirable"), "B")
  expect_equal(robmen_favoured_treatment( 0.3, "A", "B", "desirable"),   "B")
  expect_equal(robmen_favoured_treatment( 0.3, "A", "B", "undesirable"), "A")
  expect_true(is.na(robmen_favoured_treatment(0,  "A", "B")))
  expect_true(is.na(robmen_favoured_treatment(NA, "A", "B")))
  # NULL / unknown small_values fall back to "desirable"
  expect_equal(robmen_favoured_treatment(-0.3, "A", "B", NULL), "A")
})

test_that("require_ci suppresses the direction when the CI includes the null", {
  expect_true(is.na(robmen_favoured_treatment(-0.3, "A", "B", "desirable",
                                              lo = -0.8, hi = 0.2,
                                              require_ci = TRUE)))
  expect_equal(robmen_favoured_treatment(-0.3, "A", "B", "desirable",
                                         lo = -0.5, hi = -0.1,
                                         require_ci = TRUE), "A")
  # missing CI counts as "not significant"
  expect_true(is.na(robmen_favoured_treatment(-0.3, "A", "B", "desirable",
                                              require_ci = TRUE)))
})

# ---------------------------------------------------------------------------
# Bias-favour ordering
# ---------------------------------------------------------------------------
test_that("bias order normalises character and named-numeric input", {
  expect_equal(robmen_normalize_bias_order(c("New", "Mid", "Old")),
               c("New", "Mid", "Old"))
  expect_equal(robmen_normalize_bias_order(c(" New ", "New", "", NA, "Old")),
               c("New", "Old"))
  # approval years: newest first
  expect_equal(robmen_normalize_bias_order(c(Old = 1998, New = 2019, Mid = 2005)),
               c("New", "Mid", "Old"))
  expect_equal(robmen_normalize_bias_order(NULL), character(0))
  expect_equal(robmen_normalize_bias_order(character(0)), character(0))
})

test_that("favoured_by_order picks the higher-ranked treatment or NA", {
  ord <- c("New", "Mid", "Old")
  expect_equal(robmen_favoured_by_order("Old", "New", ord), "New")
  expect_equal(robmen_favoured_by_order("Mid", "Old", ord), "Mid")
  expect_true(is.na(robmen_favoured_by_order("New", "Other", ord)))
  expect_true(is.na(robmen_favoured_by_order("A", "B", NULL)))
  expect_true(is.na(robmen_favoured_by_order("New", "New", ord)))
})

test_that("robmen_direction uses the ordering, then (optionally) a significant effect", {
  ord <- c("New", "Old")
  # ordering wins over an opposite, significant effect
  d <- robmen_direction(-0.5, "Old", "New", "desirable", bias_order = ord,
                        lo = -0.8, hi = -0.2, effect_fallback = TRUE)
  expect_equal(d$favoured, "New"); expect_equal(d$source, "order")

  # not both ranked, fallback off -> no direction (the default)
  d <- robmen_direction(-0.5, "Old", "X", "desirable", bias_order = ord,
                        lo = -0.8, hi = -0.2)
  expect_true(is.na(d$favoured)); expect_true(is.na(d$source))

  # fallback on + significant effect -> effect (Old has lower values)
  d <- robmen_direction(-0.5, "Old", "X", "desirable", bias_order = ord,
                        lo = -0.8, hi = -0.2, effect_fallback = TRUE)
  expect_equal(d$favoured, "Old"); expect_equal(d$source, "effect")

  # fallback on but CI covers the null -> no direction
  d <- robmen_direction(-0.5, "Old", "X", "desirable", bias_order = ord,
                        lo = -1.2, hi = 0.2, effect_fallback = TRUE)
  expect_true(is.na(d$favoured))

  # fallback on but no CI supplied -> no direction
  d <- robmen_direction(-0.5, "Old", "X", "desirable", effect_fallback = TRUE)
  expect_true(is.na(d$favoured))
})

test_that("novel agents ranked below another treatment are reported as conflicts", {
  expect_equal(robmen_order_conflicts(c("Old", "New"), "New"), "New")
  expect_equal(robmen_order_conflicts(c("New", "Old"), "New"), character(0))
  # two novel agents on top, in any order, is fine
  expect_equal(robmen_order_conflicts(c("N2", "N1", "Old"), c("N1", "N2")), character(0))
  # novel agent not in the ordering: nothing to contradict
  expect_equal(robmen_order_conflicts(c("A", "B"), "N1"), character(0))
  expect_equal(robmen_order_conflicts(NULL, "N1"), character(0))
  expect_equal(robmen_order_conflicts(c("A", "B"), character(0)), character(0))
})

# ---------------------------------------------------------------------------
# Group classification
# ---------------------------------------------------------------------------
test_that("groups follow the reporting and SR counts", {
  expect_equal(robmen_group_auto(3, 3), "A")
  expect_equal(robmen_group_auto(3, NA), "A")
  expect_equal(robmen_group_auto(0, 2), "B")
  expect_equal(robmen_group_auto(0, 0), "C")
  expect_equal(robmen_group_auto(0, NA), "C")
  expect_equal(robmen_group_auto(NA, NA), "C")
  expect_equal(robmen_group_auto(c(2, 0, 0), c(2, 1, NA)), c("A", "B", "C"))
})

# ---------------------------------------------------------------------------
# Component 1 — within-study (ROB-ME Q1 from k_sr vs k)
# ---------------------------------------------------------------------------
test_that("within-study auto is No bias when the SR count equals k", {
  r <- robmen_within_auto(5, 5, te = -0.4, t1 = "A", t2 = "B")
  expect_equal(r$rating, NO_BIAS)
  expect_equal(r$q1, "no")
  expect_false(r$provisional)
  # NA SR count behaves like "equal to k"
  r2 <- robmen_within_auto(5, NA, te = -0.4, t1 = "A", t2 = "B")
  expect_equal(r2$rating, NO_BIAS)
  expect_false(r2$provisional)
  # SR count below k (data entry slip) is not treated as missing studies
  r3 <- robmen_within_auto(5, 3, te = -0.4, t1 = "A", t2 = "B")
  expect_equal(r3$rating, NO_BIAS)
  # the ordering is irrelevant when nothing is missing
  expect_equal(robmen_within_auto(5, 5, te = -0.4, t1 = "Old", t2 = "New",
                                  bias_order = c("New", "Old"))$rating, NO_BIAS)
})

test_that("missing studies: direction comes from the ordering", {
  ord <- c("New", "Old")
  # observed effect favours Old (significant), ordering says New
  r <- robmen_within_auto(5, 7, te = -0.4, t1 = "Old", t2 = "New",
                          small_values = "desirable", bias_order = ord,
                          lo = -0.6, hi = -0.2, effect_fallback = TRUE)
  expect_equal(r$rating, "Suspected bias favouring New")
  expect_equal(r$q1, "yes")
  expect_equal(r$source, "order")
  expect_true(r$provisional)
  expect_equal(r$n_missing, 2)
  expect_match(r$note, "2 SR studies")
  expect_match(r$note, "bias-favour ordering")

  # Group B (k = 0): the ordering still works
  r_b <- robmen_within_auto(0, 1, te = NA, t1 = "Old", t2 = "New",
                            bias_order = ord)
  expect_equal(r_b$rating, "Suspected bias favouring New")
  expect_equal(r_b$n_missing, 1)
  expect_match(r_b$note, "1 SR study ")
})

test_that("missing studies without an ordering: flagged, no direction by default", {
  r <- robmen_within_auto(5, 7, te = -0.4, t1 = "A", t2 = "B",
                          small_values = "desirable", lo = -0.6, hi = -0.2)
  expect_equal(r$rating, NO_BIAS)
  expect_equal(r$q1, "yes")
  expect_true(r$provisional)
  expect_true(is.na(r$source))
  expect_match(r$note, "bias-favour ordering")
  expect_match(r$note, "Set Q2 manually")
})

test_that("missing studies with the effect fallback on: only a significant effect sets X", {
  # significant, desirable -> A (lower values); undesirable -> B
  r <- robmen_within_auto(5, 7, te = -0.4, t1 = "A", t2 = "B",
                          small_values = "desirable", lo = -0.6, hi = -0.2,
                          effect_fallback = TRUE)
  expect_equal(r$rating, "Suspected bias favouring A")
  expect_equal(r$source, "effect")
  expect_match(r$note, "significantly favours A")
  r_u <- robmen_within_auto(5, 7, te = -0.4, t1 = "A", t2 = "B",
                            small_values = "undesirable", lo = -0.6, hi = -0.2,
                            effect_fallback = TRUE)
  expect_equal(r_u$rating, "Suspected bias favouring B")
  # CI covers the null -> flagged, no direction
  r_ns <- robmen_within_auto(5, 7, te = -0.4, t1 = "A", t2 = "B",
                             small_values = "desirable", lo = -0.9, hi = 0.1,
                             effect_fallback = TRUE)
  expect_equal(r_ns$rating, NO_BIAS)
  expect_true(r_ns$provisional)
  expect_match(r_ns$note, "not significant")
})

# ---------------------------------------------------------------------------
# Component 2 — Egger (k >= 10)
# ---------------------------------------------------------------------------
test_that("Egger's test supports the answers and never overrides them", {
  answers_no_bias <- list(rating = NO_BIAS, favoured = NA_character_, source = NA_character_,
                          provisional = FALSE, score = 0, note = "Qualitative auto: none.")
  answers_bias <- list(rating = "Suspected bias favouring A", favoured = "A", source = "order",
                       provisional = TRUE, score = 1, note = "Qualitative auto: novel agent.")

  flagged <- robmen_egger_auto(answers_no_bias, 0.03, k = 12)
  expect_equal(flagged$rating, NO_BIAS)
  expect_true(flagged$provisional)
  expect_match(flagged$note, "Egger p = 0.03", fixed = TRUE)
  expect_match(flagged$note, "Egger's test suggests small-study effects", fixed = TRUE)

  quiet <- robmen_egger_auto(answers_no_bias, 0.40, k = 12)
  expect_equal(quiet$rating, NO_BIAS)
  expect_false(quiet$provisional)
  expect_match(quiet$note, "Egger p = 0.4", fixed = TRUE)
  expect_no_match(quiet$note, "suggests")

  kept <- robmen_egger_auto(answers_bias, 0.40, k = 12)
  expect_equal(kept$rating, "Suspected bias favouring A")
  expect_true(kept$provisional)
  expect_equal(robmen_egger_auto(answers_bias, 0.01, k = 12)$rating,
               "Suspected bias favouring A")

  for (p in c(0.01, 0.40)) {
    expect_identical(robmen_egger_auto(answers_no_bias, p, k = 9), answers_no_bias)
  }
  failed <- robmen_egger_auto(answers_no_bias, NA, k = 10)
  expect_equal(failed$rating, NO_BIAS)
  expect_false(failed$provisional)
  expect_match(failed$note, "could not be run")
  expect_true(robmen_egger_auto(answers_no_bias, 0.08, k = 10, alpha = 0.10)$provisional)
})

# ---------------------------------------------------------------------------
# Small-study effects direction
# ---------------------------------------------------------------------------
test_that("SSE auto is No evidence when CIs overlap, and not judged without NMR", {
  expect_equal(robmen_sse_auto(-0.5, -0.8, -0.2, -0.3, -0.6, 0.0, "A", "B", "A"),
               SSE_NONE)
  expect_equal(robmen_sse_auto(-0.5, -0.8, -0.2, NA, NA, NA, "A", "B", "A"),
               "Could not be judged")
})

test_that("SSE auto compares the small-study component with the biased direction", {
  # unadjusted NMA -0.6 (favours A, desirable); adjusted -0.1 -> small-study
  # component -0.5 favours A. Bias favouring A -> reinforcing.
  expect_equal(robmen_sse_auto(-0.6, -0.8, -0.4, -0.1, -0.3, 0.1,
                               "A", "B", bias_favoured = "A",
                               small_values = "desirable"), SSE_IN)
  expect_equal(robmen_sse_auto(-0.6, -0.8, -0.4, -0.1, -0.3, 0.1,
                               "A", "B", bias_favoured = "B",
                               small_values = "desirable"), SSE_NOT)
  # Same numbers, undesirable outcome: the component now favours B
  expect_equal(robmen_sse_auto(-0.6, -0.8, -0.4, -0.1, -0.3, 0.1,
                               "A", "B", bias_favoured = "A",
                               small_values = "undesirable"), SSE_NOT)
  expect_equal(robmen_sse_auto(-0.6, -0.8, -0.4, -0.1, -0.3, 0.1,
                               "A", "B", bias_favoured = "B",
                               small_values = "undesirable"), SSE_IN)
})

test_that("SSE auto without a biased direction falls back to shrinkage", {
  # adjusted shrinks toward null, same sign -> reinforcing
  expect_equal(robmen_sse_auto(-0.6, -0.8, -0.4, -0.1, -0.3, 0.1,
                               "A", "B", bias_favoured = NA), SSE_IN)
  # adjusted grows -> not reinforcing
  expect_equal(robmen_sse_auto(-0.3, -0.4, -0.2, -0.9, -1.1, -0.7,
                               "A", "B", bias_favoured = NA), SSE_NOT)
})

# ---------------------------------------------------------------------------
# SR reference from the data-sheet skeleton
# ---------------------------------------------------------------------------
test_that("robmen_sr_reference aggregates per canonical comparison", {
  sk <- data.frame(
    studlab  = c("S1", "S2", "S3", "S3", "S3"),
    t1       = c("A", "B", "A", "A", "B"),
    t2       = c("B", "A", "B", "C", "C"),
    n1       = c(10L, 20L, 15L, 15L, 15L),
    n2       = c(12L, 21L, 16L, 14L, 14L),
    reported = c(TRUE, FALSE, TRUE, FALSE, FALSE),
    stringsAsFactors = FALSE)
  ref <- robmen_sr_reference(sk)
  expect_equal(ref$comp_key, c("A:B", "A:C", "B:C"))
  expect_equal(ref$k_sr,  c(3, 1, 1))
  expect_equal(ref$k_rep, c(2, 0, 0))
  expect_equal(ref$n_sr,  c(22 + 41 + 31, 29, 29))
  expect_equal(ref$missing, c("S2", "S3", "S3"))

  # all reported -> NULL; missing columns -> NULL
  sk$reported <- TRUE
  expect_null(robmen_sr_reference(sk))
  expect_null(robmen_sr_reference(sk[, c("studlab", "t1")]))
  expect_null(robmen_sr_reference(data.frame()))
})

# ---------------------------------------------------------------------------
# Status summary
# ---------------------------------------------------------------------------
test_that("auto summary counts groups, sources and provisional rows", {
  rows <- data.frame(
    comp_key           = c("A:B", "A:C", "B:C"),
    grp                = c("A", "B", "C"),
    within_rating      = c(NO_BIAS, "Suspected bias favouring A", ""),
    within_provisional = c(FALSE, TRUE, FALSE),
    across_rating      = c("Suspected bias favouring B", "", NO_BIAS),
    across_provisional = c(TRUE, FALSE, FALSE),
    across_source      = c("egger", "", "qual"),
    stringsAsFactors = FALSE
  )
  s <- robmen_auto_summary(rows)
  expect_equal(s$n, 3L)
  expect_equal(c(s$n_a, s$n_b, s$n_c), c(1L, 1L, 1L))
  expect_equal(s$n_within_auto, 1L)
  expect_equal(s$n_within_prov, 1L)
  expect_equal(s$n_across_egger, 1L)
  expect_equal(s$n_across_qual, 1L)
  expect_equal(s$n_across_prov, 1L)
  expect_setequal(s$prov_keys, c("A:B", "A:C"))

  empty <- robmen_auto_summary(NULL)
  expect_equal(empty$n, 0L)
  expect_length(empty$prov_keys, 0)
})
