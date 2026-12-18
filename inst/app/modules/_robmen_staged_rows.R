# =============================================================================
# ROB-MEN staged review: the rows the browser draws
# =============================================================================
# Purpose: turn Module C's tables into one list per comparison (step 1) and per
#          estimate (step 2), with the suggestions, the evidence behind them
#          and the person's confirmed record, ready to send as JSON.
# Inputs:  data.frames from Module C (comparisons, study totals, Egger results,
#          across-study suggestions, NMA / NMR estimates, contributions).
# Outputs: lists of plain values (no Shiny tags).
# Depends: _robmen_staged.R, _robmen_auto.R, _reporting_ratings.R (sse_labels),
#          module_C_robmen.R (compute_auto_contrib, compute_overall_robmen).

GROUP_LABELS <- c(A = "Reported", B = "Found, not reported", C = "No studies found")
FINAL_LABELS <- c("Low risk" = "No concerns (low risk)", "Some concerns" = "Some concerns",
                  "High risk" = "Major concerns (high risk)")
CONTRIBUTION_SHARE_MIN <- 0.001

count_noun <- function(n, singular, plural = paste0(singular, "s")) {
  paste(format(n), if (isTRUE(n == 1)) singular else plural)
}

safe_row_id <- function(prefix, key) paste0(prefix, gsub("[^a-zA-Z0-9]", "_", key))

# Which estimates use each comparison: any contribution in the matrix, plus an
# indirect-only estimate's own comparison (its indirect-evidence judgement).
build_estimate_dependants <- function(estimates, contrib_matrix) {
  dependants <- list()
  add <- function(pair_key, estimate_key) {
    dependants[[pair_key]] <<- union(dependants[[pair_key]], estimate_key)
  }
  for (i in seq_len(nrow(estimates))) {
    t1 <- estimates$t1[i]
    t2 <- estimates$t2[i]
    add(paste(min(t1, t2), max(t1, t2), sep = ":"), estimates$comparison[i])
    if (is.null(contrib_matrix)) next
    row <- which(rownames(contrib_matrix) %in% c(paste(t1, t2, sep = ":"),
                                                 paste(t2, t1, sep = ":")))
    if (!length(row)) next
    shares <- contrib_matrix[row[1], ]
    for (column in names(shares)[shares > CONTRIBUTION_SHARE_MIN]) {
      parts <- strsplit(column, ":", fixed = TRUE)[[1]]
      if (length(parts) == 2) add(paste(min(parts), max(parts), sep = ":"), estimates$comparison[i])
    }
  }
  dependants
}

describe_pair_reason <- function(group, missing, k_sr, n_sr, egger_flag, egger_p) {
  parts <- character()
  if (group == "B") {
    parts <- sprintf("%s, %s, no results reported", count_noun(k_sr, "study", "studies"),
                     if (is.na(n_sr)) "participants unknown" else count_noun(n_sr, "participant"))
  } else if (missing$missing_k > 0) {
    parts <- sprintf("%s missing · %d%% of %s", count_noun(missing$missing_k, "study", "studies"),
                     round(100 * missing$share),
                     if (is.na(missing$missing_n)) "studies" else "participants")
  }
  if (egger_flag) parts <- c(parts, sprintf("Egger p = %s", formatC(egger_p, digits = 2, format = "g")))
  paste(parts, collapse = " · ")
}

# `pairs`: comp_key, t1, t2, group, k, n, k_sr, n_sr, across (suggestion),
# egger_p, n_egger. `funnels`: named character of data URIs.
build_pair_rows <- function(pairs, review, bias_order, dependants, funnels = character()) {
  lapply(seq_len(nrow(pairs)), function(i) {
    p <- pairs[i, ]
    missing <- describe_missing(p$k, p$n, p$k_sr, p$n_sr)
    if (p$group == "C") missing$missing_k <- 0
    has_egger <- !is.na(p$egger_p) && p$n_egger >= ROBMEN_EGGER_MIN_K
    egger_flag <- has_egger && p$egger_p < 0.05 && identical(p$across, ROBMEN_NO_BIAS)
    suggestion <- list(q1 = suggest_q1(missing), q2 = suggest_q2(p$t1, p$t2, bias_order),
                       group = p$group, missing_k = missing$missing_k, across = p$across)
    status <- get_status(review$pairs, p$comp_key)
    list(id = safe_row_id("p_", p$comp_key), key = p$comp_key,
         name = paste(p$t1, "vs", p$t2), t1 = p$t1, t2 = p$t2, group = p$group,
         group_label = GROUP_LABELS[[p$group]], k = p$k, n = p$n, k_sr = p$k_sr,
         n_sr = p$n_sr, missing_k = missing$missing_k, missing_n = missing$missing_n,
         share = round(100 * missing$share),
         q1_suggest = suggestion$q1, q2_suggest = suggestion$q2,
         across_suggest = p$across, choices = pair_choices(p$t1, p$t2),
         egger_p = if (has_egger) signif(p$egger_p, 2) else NA, n_egger = p$n_egger,
         egger_flag = egger_flag, funnel = unname(funnels[p$comp_key]) %|na|% "",
         overall_table = build_overall_table(p$t1, p$t2),
         why = describe_pair_reason(p$group, missing, p$k_sr, p$n_sr, egger_flag, p$egger_p),
         is_closer = missing$missing_k > 0 || egger_flag || status == "recheck",
         status = status, record = get_record(review$pairs, p$comp_key),
         values = get_pair_values(review, p$comp_key, p$t1, p$t2, suggestion),
         deps = I(dependants[[p$comp_key]] %||% character()))
  })
}

name_contribution <- function(t1, t2, pct_t1, pct_t2) {
  favoured <- if (isTRUE(pct_t1 > pct_t2)) t1 else if (isTRUE(pct_t2 > pct_t1)) t2 else "one treatment"
  stats::setNames(as.list(c("No substantial contribution", "Substantial, balanced",
                            paste("Substantial, favouring", favoured))),
                  ROBMEN_CONTRIB_LEVELS)
}

# Ratings that a 10 or 20 pp threshold would change: those rows are close calls.
is_near_threshold <- function(pct_t1, pct_t2, sse, evidence_type, indirect, final) {
  any(vapply(ROBMEN_SENSITIVITY_PP, function(threshold) {
    contrib <- compute_auto_contrib(NA_real_, pct_t1, pct_t2, threshold)
    !identical(compute_overall_robmen(contrib, sse, evidence_type, indirect, pct_t1, pct_t2),
               final)
  }, logical(1)))
}

describe_estimate_reason <- function(final, is_near, is_outside, indirect) {
  parts <- c(if (final == "High risk") "major concerns",
             if (is_near) "near the contribution threshold",
             if (is_outside) "network estimate outside the adjusted interval",
             if (startsWith(indirect, ROBMEN_SUSP_PREFIX)) "suspected bias in the indirect evidence")
  paste(parts, collapse = " · ")
}

describe_indirect <- function(indirect, t1, t2) {
  switch(indirect,
    "No suspected bias" = ROBMEN_NO_BIAS,
    "Suspected bias favouring t1" = robmen_bias_label(t1),
    "Suspected bias favouring t2" = robmen_bias_label(t2),
    "")
}

# `estimates`: comparison, t1, t2, te, lo, hi, evidence_type, pct_fav_t1,
# pct_fav_t2, contrib_auto, sse_auto, indirect_auto, robmen_auto, nmr_te,
# nmr_lo, nmr_hi, nma_text, nmr_text.
build_estimate_rows <- function(estimates, review, is_ratio = FALSE) {
  lapply(seq_len(nrow(estimates)), function(i) {
    e <- estimates[i, ]
    p1 <- e$pct_fav_t1 %|na|% 0
    p2 <- e$pct_fav_t2 %|na|% 0
    is_near <- is_near_threshold(p1, p2, e$sse_auto, e$evidence_type, e$indirect_auto,
                                 e$robmen_auto)
    is_outside <- !anyNA(c(e$te, e$nmr_lo, e$nmr_hi)) && (e$te < e$nmr_lo || e$te > e$nmr_hi)
    indirect <- describe_indirect(e$indirect_auto, e$t1, e$t2)
    status <- get_status(review$estimates, e$comparison)
    record <- get_record(review$estimates, e$comparison)
    shown <- if (status %in% ROBMEN_DONE) record else
      list(contrib = e$contrib_auto, sse = e$sse_auto, final = e$robmen_auto)
    list(id = safe_row_id("e_", e$comparison), key = e$comparison, name = e$comparison,
         t1 = e$t1, t2 = e$t2,
         evidence = if (e$evidence_type == "indirect") "Indirect only" else "Mixed or direct",
         pct_t1 = round(p1, 1), pct_t2 = round(p2, 1),
         contrib_suggest = e$contrib_auto,
         contrib_labels = name_contribution(e$t1, e$t2, p1, p2),
         indirect = indirect, sse_suggest = e$sse_auto, final_suggest = e$robmen_auto,
         final_table = build_final_table(e$evidence_type, e$indirect_auto, p1, p2),
         chart = list(nma = c(e$te, e$lo, e$hi), nmr = c(e$nmr_te, e$nmr_lo, e$nmr_hi),
                      nma_text = e$nma_text, nmr_text = e$nmr_text, is_ratio = is_ratio),
         is_outside = is_outside, is_near = is_near,
         why = describe_estimate_reason(e$robmen_auto, is_near, is_outside, indirect),
         is_closer = e$robmen_auto == "High risk" || is_near || is_outside ||
           status == "recheck",
         status = status, record = record,
         values = list(contrib = shown$contrib, sse = shown$sse, final = shown$final))
  })
}

# Labels the browser shows for stored values.
build_value_labels <- function() {
  list(sse = as.list(stats::setNames(unname(sse_labels[ROBMEN_SSE_LEVELS]), ROBMEN_SSE_LEVELS)),
       final = as.list(FINAL_LABELS), contrib_levels = ROBMEN_CONTRIB_LEVELS,
       sse_levels = ROBMEN_SSE_LEVELS, final_levels = ROBMEN_FINAL_LEVELS)
}
