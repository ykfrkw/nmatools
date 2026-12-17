# =============================================================================
# Domain overview: one screen per CINeMA domain, reached from a column heading
# =============================================================================
# Purpose: show the rule (or threshold) that decides a domain for every
#          comparison, and a table of the resulting judgements.
# Inputs:  namespace function, domain number, review rows and evidence list.
# Outputs: Shiny tags. Rule inputs keep their original ids so Module A and the
#          calculations in Module B read them unchanged.
# Depends: _review.R (review_names, get_rating_style, build_cell_button),
#          _evidence.R (build_shares), _queue.R (build_open_mark),
#          _reporting_ratings.R (build_ratings_block)

ROBMEN_MODULE_ID <- "module_c"

ROBMEN_AUTOMATION_LINE <- paste(
  "Suggestions are made automatically by nmatools; the original ROB-MEN software leaves",
  "these to the reviewer. You can change any of them.")

d1_rule_choices <- c(
  "Average (contribution-weighted mean)"      = "average",
  "Majority (largest contribution share)"     = "majority",
  "Highest (most severe contributor)"         = "highest",
  "Sensitivity-based: CI overlap & inflation" = "sens"
)
d3_rule_choices <- d1_rule_choices[1:3]

send_event <- function(id, value = "true") {
  sprintf("Shiny.setInputValue('%s',%s,{priority:'event'})", id, value)
}

build_link_button <- function(label, onclick, ...) {
  tags$button(type = "button", class = "review-link", onclick = onclick, label, ...)
}

build_apply_button <- function(ns, d) {
  actionButton(ns(paste0("apply_d", d)), "Apply to all comparisons")
}

# δ is one value for domains 4-6 and is edited in the Advanced settings drawer only.
build_delta_ui <- function(ns, d) {
  div(class = "overview-rule",
    uiOutput(ns(paste0("delta_note_d", d))),
    build_apply_button(ns, d))
}

build_delta_note <- function(delta, measure) {
  hint <- if (measure %in% c("OR", "RR")) "a ratio such as 1.2" else "an effect size"
  tagList(
    p(class = "delta-value", "Clinically important effect size (δ) = ", strong(delta)),
    p(class = "overview-note",
      "One value for imprecision, heterogeneity and incoherence (", hint, "). ",
      build_link_button("Change in Advanced settings", "openDrawer(this)",
                        `data-opens-drawer` = NA)))
}

build_rule_ui <- function(ns, d, conditions_ui) {
  switch(d,
    div(class = "overview-rule",
      selectInput(ns("d1_judgement"), "Judgement rule", d1_rule_choices, "average"),
      conditionalPanel(sprintf("input['%s'] == 'sens'", ns("d1_judgement")),
        numericInput(ns("sens_inf_thresh"), "Inflation threshold (relative change in effect)",
                     value = 0.10, min = 0, max = 0.5, step = 0.05)),
      build_apply_button(ns, 1)),
    div(class = "overview-rule", conditions_ui),
    div(class = "overview-rule",
      selectInput(ns("d3_agg_rule"), "Judgement rule", d3_rule_choices, "average"),
      build_apply_button(ns, 3)),
    build_delta_ui(ns, 4),
    build_delta_ui(ns, 5),
    build_delta_ui(ns, 6)
  )
}

build_overview_ui <- function(id, d, conditions_ui = NULL) {
  ns <- NS(id)
  tagList(
    tags$nav(class = "review-path", 'aria-label' = "Breadcrumb",
      tags$button(type = "button", class = "review-link", 'data-back' = ns("back"), "Review"),
      "/", review_names[d]),
    if (d == 2) div(id = ns("reporting"), class = "overview-block",
      h3("Missing evidence"), p(class = "overview-note", ROBMEN_AUTOMATION_LINE),
      build_rule_ui(ns, d, conditions_ui),
      uiOutput(ns("ov2")))
    else tagList(build_rule_ui(ns, d, conditions_ui), uiOutput(ns(paste0("ov", d))))
  )
}

build_overview_shares <- function(rows, shares, title) {
  div(class = "share-rows", h3(title),
    lapply(seq_len(nrow(rows)), function(i) {
      div(class = "share-row", span(title = rows$comparison[i], rows$comparison[i]),
          div(build_shares(shares[[i]])))
    })
  )
}

build_overview_tools <- function(ns, d, n_changed) {
  has_tools <- n_changed > 0 || d == 2
  if (!has_tools) return(NULL)
  div(class = "overview-tools",
    if (n_changed > 0) span(sprintf("%d changed", n_changed)),
    if (n_changed > 0) build_link_button("Reset all to rule", send_event(ns("reset_rule"), d)),
    if (d == 2) build_link_button("Set all ratings to…", send_event(ns("set_all"), d)))
}

build_count_cells <- function(counts, i) {
  list(tags$td(counts$reported[i]),
       tags$td(numericInput(counts$input_id[i], NULL, counts$in_review[i], min = 0, step = 1,
                            width = "80px")))
}

get_rating_text_colour <- function(value) {
  sub("^.*;color:", "color:", get_rating_style(value))
}

# The pill shows the current judgement; the rule value appears only after a change.
build_judgement_cell <- function(ns, i, d, value, automatic, is_open) {
  is_changed <- value != automatic
  tags$td(
    build_cell_button(ns, i, d, value, class = "signal rating", style = get_rating_style(value),
      if (is_changed) span(class = "changed", "✎")
      else if (is_open) build_open_mark()),
    if (is_changed) span(class = "rule-note", style = get_rating_text_colour(automatic),
                         paste("Rule:", automatic)))
}

build_estimate_cells <- function(d, e) {
  if (d == 6) return(list(tags$td(e$incoherence)))
  list(tags$td(e$estimate), tags$td(class = "interval-cell", build_interval_chart(e, d == 5)))
}

get_estimate_heads <- function(d) {
  switch(as.character(d), "4" = , "5" = list(tags$th("Estimate (95% CI)"), tags$th("")),
         "6" = list(tags$th("Incoherence test")), NULL)
}

build_overview_table <- function(ns, d, rows, evidence, open = NULL, counts = NULL) {
  automatic <- vapply(evidence, function(e) e$auto[d], character(1))
  value <- rows[[review_cols[d]]]
  is_open <- if (is.null(open)) rep(FALSE, nrow(rows)) else open[, d] %in% TRUE
  head_cells <- tagList(tags$th("Comparison"),
    if (!is.null(counts)) tagList(tags$th("Reported studies"), tags$th("Studies in review")),
    get_estimate_heads(d), tags$th("Judgement"))
  body <- lapply(seq_len(nrow(rows)), function(i) {
    tags$tr(tags$th(scope = "row", title = rows$comparison[i], rows$comparison[i]),
      if (!is.null(counts)) build_count_cells(counts, i),
      if (d >= 4) build_estimate_cells(d, evidence[[i]]),
      build_judgement_cell(ns, i, d, value[i], automatic[i], is_open[i]))
  })
  flags <- get_mark_flags(value, automatic, is_open)
  tagList(
    build_overview_tools(ns, d, sum(value != automatic)),
    div(class = "signal-scroll", tags$table(class = "signals overview-table",
      tags$thead(tags$tr(head_cells)), tags$tbody(body))),
    build_legend(flags$has_changed, flags$has_open)
  )
}

# Step 1 of reporting bias: study counts only; the ratings follow in step 2.
build_counts_table <- function(rows, counts) {
  body <- lapply(seq_len(nrow(rows)), function(i) {
    tags$tr(tags$th(scope = "row", title = rows$comparison[i], rows$comparison[i]),
            build_count_cells(counts, i))
  })
  div(class = "signal-scroll", tags$table(class = "signals overview-table",
    tags$thead(tags$tr(tags$th("Comparison"), tags$th("Reported studies"),
                       tags$th("Studies in review"))),
    tags$tbody(body)))
}

# One line above the Confirm button: how the ratings read with the current answers.
build_rating_summary <- function(values) {
  count <- function(x) sum(values == x)
  p(class = "overview-summary", sprintf("With these answers: %d No concerns · %d Some · %d Major.",
    count("No concerns"), count("Some concerns"), count("Major concerns")))
}

# The four review-wide questions: Yes / No / Not sure (the last one: Yes / No / None found).
# The default answer behaves like the old unchecked box.
question_labels <- c(
  grey = "Did the search include trial registries and grey literature?",
  pub_bias = "Is there earlier evidence of publication bias for this question?",
  registration = "Were most included trials registered before they started?",
  unpublished = "Did unpublished data you found agree with the published results?")

read_answers <- function(grey = "unsure", pub_bias = "unsure", registration = "unsure",
                         unpublished = "none") {
  list(no_grey_lit = identical(grey, "no"), prior_pub_bias = identical(pub_bias, "yes"),
       registration = identical(registration, "yes"),
       unpub_consistent = identical(unpublished, "yes"))
}

# Scripted defaults are logical flags; FALSE or missing falls back to the default answer.
write_answer <- function(flag, true_answer = "yes", default_answer = "unsure") {
  if (isTRUE(as.logical(flag))) true_answer else default_answer
}

build_question <- function(ns, id, label, third = c("Not sure" = "unsure")) {
  div(class = "segmented", radioButtons(ns(id), label, inline = TRUE, selected = third[[1]],
    choices = c("Yes" = "yes", "No" = "no", third)))
}

build_why_popover <- function(id) {
  tagList(
    tags$button(type = "button", class = "review-link", popovertarget = id,
                "Why these questions?"),
    div(id = id, popover = "auto", class = "why-popover",
      "Studies with unfavourable results are often left unpublished. Your answers tell us how",
      "likely that is here, which sets the starting judgement for each comparison.")
  )
}

value_of <- function(rows, d) rows[[review_cols[d]]]

# `ratings` (reporting bias only): list(rows, changes, n_provisional) for step 2.
build_overview_body <- function(ns, d, rows, evidence, open = NULL, counts = NULL, global = "",
                                ratings = NULL) {
  if (d == 2) {
    if (is.null(open)) open <- matrix(FALSE, nrow(rows), length(review_cols))
    rating_rows <- if (is.null(ratings$rows)) build_rating_rows(rows$comparison, NULL)
                   else ratings$rows
    return(tagList(
      if (!is.null(counts)) build_counts_table(rows, counts),
      build_rating_summary(value_of(rows, 2)),
      actionButton(ns("confirm_reporting"), "Confirm reporting bias", class = "btn-default"),
      build_ratings_block(ns, rows, evidence, open, rating_rows, ratings$changes,
                          if (is.null(ratings$n_provisional)) 0L else ratings$n_provisional)))
  }
  table <- build_overview_table(ns, d, rows, evidence, open, counts)
  switch(d,
    tagList(build_overview_shares(rows, lapply(evidence, `[[`, "rob"),
                                  "Contribution by risk of bias"), table),
    NULL,
    tagList(build_overview_shares(rows, lapply(evidence, `[[`, "indir"),
                                  "Contribution by indirectness"), table),
    table,
    table,
    tagList(p("Overall incoherence test (design-by-treatment):", global), table)
  )
}
