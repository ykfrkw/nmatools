# =============================================================================
# ROB-MEN staged review: the person's judgements and the rules behind them
# =============================================================================
# Purpose: keep every judgement made on the staged Reporting bias screen (the
#          four review-wide answers, step 1 for each comparison, step 2 for
#          each estimate) and derive what the right panel suggests.
# Inputs:  plain values and data.frames built by Module C; no Shiny state.
# Outputs: the review state (a list of data.frames) and helper values.
# Depends: _robmen_auto.R (ROBMEN_NO_BIAS, robmen_bias_label,
#          robmen_favoured_by_order); module_C_robmen.R (compute_overall_pw,
#          compute_overall_robmen) at call time.

ROBMEN_DONE <- c("ok", "changed")
# Chiocchia 2021: when the studies that did not report the outcome are few or
# small next to those that did, the reviewer may assign "No bias detected".
ROBMEN_Q1_SMALL_SHARE <- 0.10
ROBMEN_CONTRIB_LEVELS <- c(
  "No substantial contribution from bias",
  "Substantial contribution from bias – balanced",
  "Substantial contribution from bias – favouring one treatment")
ROBMEN_SSE_LEVELS <- c(
  "No evidence of small-study effects",
  "Evidence of small-study effects – reinforcing biased contribution",
  "Evidence of small-study effects – not reinforcing biased contribution",
  "Could not be judged")
ROBMEN_FINAL_LEVELS <- c("Low risk", "Some concerns", "High risk")
PAIR_FIELDS <- c("key", "t1", "t2", "q1", "q2", "within", "across", "overall",
                 "reason", "status", "time")
ESTIMATE_FIELDS <- c("key", "t1", "t2", "contrib", "sse", "final", "reason",
                     "status", "time")
ANSWER_FIELDS <- c("grey", "pub_bias", "registration", "unpublished")

review_answers <- function(input) {
  stats::setNames(lapply(ANSWER_FIELDS, function(field) input[[paste0("q_", field)]]),
                  ANSWER_FIELDS)
}

answers_complete <- function(values) {
  all(vapply(ANSWER_FIELDS, function(field) {
    value <- values[[field]]
    is.character(value) && length(value) == 1L && value %in% ANSWER_CHOICES[[field]]
  }, logical(1)))
}

answer_hints <- function(defaults) {
  flags <- c(grey = "no_grey_lit", pub_bias = "prior_pub_bias",
             registration = "registration", unpublished = "unpub_consistent")
  lapply(stats::setNames(ANSWER_FIELDS, ANSWER_FIELDS), function(field) {
    flag <- defaults[[flags[[field]]]]
    if (length(flag) != 1L || is.na(flag)) return("")
    value <- write_answer(flag, if (field == "grey") "no" else "yes",
                          default_answer = ANSWER_CHOICES[[field]][3])
    unname(ANSWER_LABELS[value])
  })
}

empty_records <- function(fields) {
  columns <- lapply(fields, function(field) character())
  as.data.frame(stats::setNames(columns, fields), stringsAsFactors = FALSE)
}

new_robmen_review <- function() {
  list(answers = list(is_confirmed = FALSE, values = list(), time = ""),
       is_step2_open = FALSE,
       pairs = empty_records(PAIR_FIELDS),
       estimates = empty_records(ESTIMATE_FIELDS),
       counts = data.frame(key = character(), k_sr = numeric(), n_sr = numeric(),
                           stringsAsFactors = FALSE))
}

as_text <- function(value) {
  if (is.null(value) || !length(value) || is.na(value[1])) NA_character_
  else as.character(value[1])
}

get_record <- function(records, key) {
  idx <- match(key, records$key)
  if (is.na(idx)) NULL else as.list(records[idx, , drop = FALSE])
}

put_record <- function(records, record) {
  row <- lapply(names(records), function(field) as_text(record[[field]]))
  row <- as.data.frame(stats::setNames(row, names(records)), stringsAsFactors = FALSE)
  rbind(records[records$key != row$key, , drop = FALSE], row)
}

get_status <- function(records, keys) {
  status <- records$status[match(keys, records$key)]
  ifelse(is.na(status), "todo", status)
}

has_text <- function(value) {
  !is.null(value) && length(value) && !is.na(value[1]) && nzchar(trimws(value[1]))
}

# Missing studies and participants for one comparison. The share uses
# participants when both counts are known, otherwise studies.
describe_missing <- function(k, n, k_sr, n_sr) {
  k <- .robmen_num1(k, default = 0)
  k_sr <- .robmen_num1(k_sr, default = k)
  n <- .robmen_num1(n)
  n_sr <- .robmen_num1(n_sr)
  missing_k <- max(0, k_sr - k)
  missing_n <- if (is.na(n_sr)) NA_real_ else max(0, n_sr - ifelse(is.na(n), 0, n))
  share <- if (missing_k == 0) 0
           else if (!is.na(missing_n) && n_sr > 0) missing_n / n_sr
           else missing_k / k_sr
  list(missing_k = missing_k, missing_n = missing_n, share = share)
}

suggest_q1 <- function(missing) {
  if (missing$missing_k <= 0) return(NA_character_)
  if (missing$share < ROBMEN_Q1_SMALL_SHARE) "no" else "yes"
}

# Only the person's own bias-favour ordering suggests a direction.
suggest_q2 <- function(t1, t2, bias_order = NULL) {
  robmen_favoured_by_order(t1, t2, bias_order)
}

# Within-study judgement from Q1 / Q2 (q2 is the favoured treatment). NA means
# the questions are not answered yet; "" means not applicable (group C).
derive_within <- function(q1, q2, group, missing_k) {
  if (identical(group, "C")) return("")
  if (missing_k <= 0 || identical(q1, "no")) return(ROBMEN_NO_BIAS)
  if (identical(q1, "yes") && has_text(q2)) return(robmen_bias_label(q2))
  NA_character_
}

pair_choices <- function(t1, t2) {
  c(ROBMEN_NO_BIAS, robmen_bias_label(t1), robmen_bias_label(t2))
}

# Overall judgement for every within x across combination, so the browser can
# follow a changed answer without its own copy of the rule.
build_overall_table <- function(t1, t2) {
  withins <- c("", pair_choices(t1, t2))
  table <- list()
  for (within in withins) for (across in pair_choices(t1, t2)) {
    table[[paste(within, across, sep = "|")]] <- compute_overall_pw(within, across, t1, t2)
  }
  table
}

build_final_table <- function(evidence_type, indirect_bias, pct_t1, pct_t2) {
  table <- list()
  for (contrib in ROBMEN_CONTRIB_LEVELS) for (sse in ROBMEN_SSE_LEVELS) {
    table[[paste(contrib, sse, sep = "|")]] <- compute_overall_robmen(
      contrib, sse, evidence_type, indirect_bias, pct_t1, pct_t2)
  }
  table
}

# The values that feed later steps: the confirmed record when there is one,
# otherwise the suggestions. `suggestion`: list(q1, q2, group, missing_k, across).
get_pair_values <- function(review, key, t1, t2, suggestion) {
  record <- get_record(review$pairs, key)
  if (!is.null(record)) {
    return(list(within = record$within %|na|% "", across = record$across %|na|% "",
                overall = record$overall %|na|% ""))
  }
  within <- derive_within(suggestion$q1, suggestion$q2, suggestion$group,
                          suggestion$missing_k) %|na|% ""
  list(within = within, across = suggestion$across,
       overall = compute_overall_pw(within, suggestion$across, t1, t2))
}

`%|na|%` <- function(x, y) if (is.null(x) || !length(x) || is.na(x[1])) y else x

is_pair_changed <- function(record, suggestion_across, overall_table) {
  proposed <- overall_table[[paste(record$within %|na|% "", record$across, sep = "|")]]
  !identical(record$across, suggestion_across) || !identical(record$overall, proposed)
}

is_estimate_changed <- function(record, suggestion, final_table) {
  proposed <- final_table[[paste(record$contrib, record$sse, sep = "|")]]
  !identical(record$contrib, suggestion$contrib) || !identical(record$sse, suggestion$sse) ||
    !identical(record$final, proposed)
}

mark_recheck <- function(records, keys) {
  hit <- records$key %in% keys & records$status %in% ROBMEN_DONE
  records$status[hit] <- "recheck"
  records
}

# Returns list(review, error). A change from the suggestion needs a reason; a
# new overall judgement sends the estimates that use the comparison back to
# "recheck".
confirm_pair <- function(review, record, suggestion_across, overall_table, dependants,
                         time) {
  if (is.na(record$within %|na|% NA) && !identical(record$within, "")) {
    return(list(review = review, error = "Answer the questions first."))
  }
  is_changed <- is_pair_changed(record, suggestion_across, overall_table)
  if (is_changed && !has_text(record$reason)) {
    return(list(review = review, error = "Add a reason for the change."))
  }
  before <- get_record(review$pairs, record$key)
  record$status <- if (is_changed) "changed" else "ok"
  record$reason <- if (is_changed) trimws(record$reason) else ""
  record$time <- time
  review$pairs <- put_record(review$pairs, record)
  if (!is.null(before) && !identical(before$overall, record$overall)) {
    review$estimates <- mark_recheck(review$estimates, dependants)
  }
  list(review = review, error = NULL)
}

confirm_estimate <- function(review, record, suggestion, final_table, time) {
  is_changed <- is_estimate_changed(record, suggestion, final_table)
  if (is_changed && !has_text(record$reason)) {
    return(list(review = review, error = "Add a reason for the change."))
  }
  record$status <- if (is_changed) "changed" else "ok"
  record$reason <- if (is_changed) trimws(record$reason) else ""
  record$time <- time
  review$estimates <- put_record(review$estimates, record)
  list(review = review, error = NULL)
}

# New answers can change the across-study suggestion: a confirmed comparison
# whose across value no longer matches it is looked at again.
confirm_answers <- function(review, values, across_now, time) {
  review$answers <- list(is_confirmed = TRUE, values = values, time = time)
  if (!nrow(review$pairs) || is.null(across_now)) return(review)
  suggested <- across_now[review$pairs$key]
  moved <- review$pairs$key[!is.na(suggested) & review$pairs$across != suggested]
  review$pairs <- mark_recheck(review$pairs, moved)
  review
}

summarise_review <- function(review, pair_keys, estimate_keys) {
  pairs_done <- sum(get_status(review$pairs, pair_keys) %in% ROBMEN_DONE)
  estimates_done <- sum(get_status(review$estimates, estimate_keys) %in% ROBMEN_DONE)
  is_step1_done <- pairs_done == length(pair_keys)
  list(is_answers_confirmed = isTRUE(review$answers$is_confirmed),
       n_pairs = length(pair_keys), pairs_done = pairs_done,
       n_estimates = length(estimate_keys), estimates_done = estimates_done,
       is_step1_done = is_step1_done,
       is_step2_open = isTRUE(review$is_step2_open) || is_step1_done,
       is_done = is_step1_done && estimates_done == length(estimate_keys) &&
         isTRUE(review$answers$is_confirmed))
}
