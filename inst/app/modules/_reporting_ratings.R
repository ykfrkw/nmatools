# =============================================================================
# Reporting bias, step 2: the rating of every comparison
# =============================================================================
# Purpose: the "Ratings for each comparison" block under Missing evidence. It
#          mirrors the second confirmation of the ROB-MEN app (ROB-MEN table,
#          then apply the proposed ratings).
# Inputs:  review rows, the ROB-MEN results of Module C, its automatic
#          evaluations and the threshold sensitivity counts.
# Outputs: a data.frame of row texts and Shiny tags.
# Depends: _review.R (get_rating_style, build_legend, get_mark_flags),
#          _overview.R (build_judgement_cell, build_overview_tools),
#          _queue.R (pluralise)

contribution_labels <- c(
  "No substantial contribution from bias" = "No substantial",
  "Substantial contribution from bias – balanced" = "Substantial, balanced",
  "Substantial contribution from bias – favouring one treatment" =
    "Substantial, favouring one")
sse_labels <- c(
  "No evidence of small-study effects" = "No evidence",
  "Evidence of small-study effects – reinforcing biased contribution" =
    "Evidence, reinforcing",
  "Evidence of small-study effects – not reinforcing biased contribution" =
    "Evidence, not reinforcing",
  "Could not be judged" = "Could not be judged")

shorten_label <- function(value, labels) {
  short <- unname(labels[value])
  ifelse(is.na(short), value, short)
}

# The ROB-MEN row may name the treatments the other way round.
match_robmen_rows <- function(comparisons, robmen_comparisons) {
  reversed <- vapply(strsplit(comparisons, " vs ", fixed = TRUE),
                     function(x) paste(rev(x), collapse = " vs "), character(1))
  idx <- match(comparisons, robmen_comparisons)
  ifelse(is.na(idx), match(reversed, robmen_comparisons), idx)
}

describe_contribution <- function(comparison, pct_t1, pct_t2) {
  treatments <- strsplit(comparison, " vs ", fixed = TRUE)[[1]]
  if (length(treatments) != 2 || is.na(pct_t1) || is.na(pct_t2)) return("")
  sprintf("%s%% favouring %s · %s%% favouring %s", format(round(pct_t1, 1)), treatments[1],
          format(round(pct_t2, 1)), treatments[2])
}

is_same <- function(value, automatic) {
  if (!length(automatic)) return(rep(FALSE, length(value)))
  !is.na(value) & !is.na(automatic) & value == automatic
}

# One row of text per comparison; "suggested" marks evaluations left as proposed.
build_rating_rows <- function(comparisons, robmen, auto = NULL) {
  idx <- if (is.null(robmen)) rep(NA_integer_, length(comparisons)) else
    match_robmen_rows(comparisons, robmen$comparison)
  auto_idx <- if (is.null(auto) || is.null(robmen)) rep(NA_integer_, length(comparisons)) else
    match(robmen$comparison[idx], auto$comparison)
  pick <- function(column) if (is.null(robmen)) rep(NA, length(comparisons)) else
    robmen[[column]][idx]
  contribution_eval <- pick("contribution_eval")
  sse_eval <- pick("sse_eval")
  treatments <- strsplit(ifelse(is.na(idx), "", pick("comparison")), " vs ", fixed = TRUE)
  named_eval <- name_contribution_eval(
    contribution_eval, vapply(treatments, function(x) x[1], character(1)),
    vapply(treatments, function(x) x[2], character(1)),
    pick("pct_biased_fav_t1"), pick("pct_biased_fav_t2"))
  contribution_text <- ifelse(
    !is.na(named_eval) & named_eval != contribution_eval,
    sub("^Substantial contribution from bias \u2013 ", "Substantial, ", named_eval),
    shorten_label(contribution_eval, contribution_labels))
  data.frame(
    comparison = comparisons,
    evidence = ifelse(pick("evidence_type") %in% "indirect", "Indirect only", "Mixed or direct"),
    contribution = mapply(describe_contribution, ifelse(is.na(idx), "", pick("comparison")),
                          pick("pct_biased_fav_t1"), pick("pct_biased_fav_t2"),
                          USE.NAMES = FALSE),
    contribution_eval = ifelse(is.na(contribution_eval), "", contribution_text),
    is_contribution_suggested = is_same(contribution_eval, auto$contrib_auto[auto_idx]),
    sse_eval = ifelse(is.na(sse_eval), "", shorten_label(sse_eval, sse_labels)),
    is_sse_suggested = is_same(sse_eval, auto$sse_auto[auto_idx])
  )
}

build_suggested_tag <- function(is_suggested) {
  if (isTRUE(is_suggested)) span(class = "suggested-tag", "Suggested")
}

describe_sensitivity <- function(changes) {
  if (!length(changes)) return(NULL)
  parts <- sprintf("At %s pp: %s", names(changes), vapply(changes, function(n) {
    if (n == 1) "1 rating changes" else paste(n, "ratings change")
  }, character(1)))
  paste0(paste(parts, collapse = " · "), ".")
}

build_ratings_block <- function(ns, rows, evidence, open, rating_rows, changes = NULL,
                                n_provisional = 0L) {
  value <- rows[[review_cols[2]]]
  automatic <- vapply(evidence, function(e) e$auto[2], character(1))
  is_open <- open[, 2] %in% TRUE
  body <- lapply(seq_len(nrow(rows)), function(i) {
    r <- rating_rows[i, ]
    tags$tr(tags$th(scope = "row", title = r$comparison, r$comparison),
      tags$td(r$evidence),
      tags$td(div(r$contribution),
              div(r$contribution_eval, build_suggested_tag(r$is_contribution_suggested))),
      tags$td(r$sse_eval, build_suggested_tag(r$is_sse_suggested)),
      build_judgement_cell(ns, i, 2, value[i], automatic[i], is_open[i]))
  })
  flags <- get_mark_flags(value, automatic, is_open)
  n_open <- sum(is_open)
  div(id = ns("ratings"), class = "overview-block ratings-block",
    h3("Ratings for each comparison"),
    if (!is.null(changes)) p(class = "overview-note", describe_sensitivity(changes)),
    if (n_provisional > 0) p(class = "overview-note", sprintf(
      "%s rest on a provisional missing-evidence judgement.",
      pluralise(n_provisional, "comparison"))),
    build_overview_tools(ns, 2, sum(value != automatic)),
    div(class = "signal-scroll", tags$table(class = "signals overview-table",
      tags$thead(tags$tr(tags$th("Comparison"), tags$th("Evidence"),
                         tags$th("Biased contribution"), tags$th("Small-study effects"),
                         tags$th("Rating"))),
      tags$tbody(body))),
    build_legend(flags$has_changed, flags$has_open),
    if (n_open > 0) actionButton(ns("confirm_ratings"), "Confirm ratings", class = "btn-default")
    else p(class = "overview-summary", "All ratings confirmed.")
  )
}
