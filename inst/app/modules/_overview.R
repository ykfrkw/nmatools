# =============================================================================
# Domain overview: one screen per CINeMA domain, reached from a column heading
# =============================================================================
# Purpose: show the rule (or threshold) that decides a domain for every
#          comparison, and a table of the resulting judgements.
# Inputs:  namespace function, domain number, review rows and evidence list.
# Outputs: Shiny tags. Rule inputs keep their original ids so Module A and the
#          calculations in Module B read them unchanged.
# Depends: _review.R (review_names, get_rating_style, build_cell_button),
#          _evidence.R (build_shares), _queue.R (build_open_mark)

ROBMEN_MODULE_ID <- "module_c"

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

build_delta_ui <- function(ns, d) {
  id <- if (d == 4) "delta" else paste0("delta_d", d)
  div(class = "overview-rule",
    numericInput(ns(id), "Clinically important effect size (δ)",
                 value = 0.2, step = 0.05, min = 0.001),
    p(class = "overview-note",
      "One value for imprecision, heterogeneity and incoherence. For OR and RR enter a ratio",
      "such as 1.2; for SMD and MD enter the effect size."),
    build_apply_button(ns, d))
}

build_rule_ui <- function(ns, d, conditions_ui) {
  switch(d,
    div(class = "overview-rule",
      selectInput(ns("d1_judgement"), "Judgement rule", d1_rule_choices, "average"),
      conditionalPanel(sprintf("input['%s'] == 'sens'", ns("d1_judgement")),
        numericInput(ns("sens_inf_thresh"), "Inflation threshold (relative change in effect)",
                     value = 0.10, min = 0, max = 0.5, step = 0.05)),
      build_apply_button(ns, 1)),
    div(class = "overview-rule", id = ns("conditions"), conditions_ui,
      actionButton(ns("confirm_questions"), "Confirm answers", class = "btn-default")),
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
    build_rule_ui(ns, d, conditions_ui),
    uiOutput(ns(paste0("ov", d)))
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
  div(class = "overview-tools",
    if (n_changed > 0) span(sprintf("%d changed", n_changed)),
    if (n_changed > 0) build_link_button("Reset all to rule", send_event(ns("reset_rule"), d)),
    build_link_button("Set all ratings to…", send_event(ns("set_all"), d)))
}

build_count_cells <- function(counts, i) {
  list(tags$td(counts$reported[i]),
       tags$td(numericInput(counts$input_id[i], NULL, counts$in_review[i], min = 0, step = 1,
                            width = "80px")))
}

build_overview_table <- function(ns, d, rows, evidence, open = NULL, counts = NULL) {
  automatic <- vapply(evidence, function(e) e$auto[d], character(1))
  value <- rows[[review_cols[d]]]
  head_cells <- tagList(tags$th("Comparison"),
    if (!is.null(counts)) tagList(tags$th("Reported studies"), tags$th("Studies in review")),
    tags$th("Suggested"), tags$th("Current judgement"))
  body <- lapply(seq_len(nrow(rows)), function(i) {
    tags$tr(tags$th(scope = "row", title = rows$comparison[i], rows$comparison[i]),
      if (!is.null(counts)) build_count_cells(counts, i),
      tags$td(span(class = "rating", style = get_rating_style(automatic[i]), automatic[i])),
      tags$td(build_cell_button(ns, i, d, value[i], class = "signal rating",
        style = get_rating_style(value[i]),
        if (value[i] != automatic[i]) span(class = "changed", "✎")
        else if (isTRUE(open[i, d])) build_open_mark())))
  })
  tagList(
    build_overview_tools(ns, d, sum(value != automatic)),
    div(class = "signal-scroll", tags$table(class = "signals overview-table",
      tags$thead(tags$tr(head_cells)), tags$tbody(body))),
    p("✎ changed by you · ● needs your judgement")
  )
}

build_overview_body <- function(ns, d, rows, evidence, open = NULL, counts = NULL, global = "") {
  table <- build_overview_table(ns, d, rows, evidence, open, counts)
  switch(d,
    tagList(build_overview_shares(rows, lapply(evidence, `[[`, "rob"),
                                  "Contribution by risk of bias"), table),
    div(id = ns("counts"),
        table, actionButton(ns("confirm_counts"), "Confirm study counts", class = "btn-primary")),
    tagList(build_overview_shares(rows, lapply(evidence, `[[`, "indir"),
                                  "Contribution by indirectness"), table),
    table,
    table,
    tagList(p("Overall incoherence test (design-by-treatment):", global), table)
  )
}
