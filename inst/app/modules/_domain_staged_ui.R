# =============================================================================
# Staged review of the other CINeMA domains: the page skeleton
# =============================================================================
# Purpose: the static parts of the staged screens of domains 1 and 3-6 and of
#          Confidence, in the same layout as the staged Reporting bias screen.
#          domain_staged.js fills the table and the right panel (rule step, row
#          questions) from the
#          "domainStaged" message.
# Inputs:  Module B namespace function, domain number, the rule inputs.
# Outputs: Shiny tags.
# Depends: _robmen_staged_ui.R (build_stage_section), robmen.css,
#          _judgement_choice.R, www/domain_staged.js.

DOMAIN_ROW_TITLES <- c(
  `1` = "Within-study bias in each comparison", `3` = "Indirectness in each comparison",
  `4` = "Imprecision in each comparison", `5` = "Heterogeneity in each comparison",
  `6` = "Incoherence in each comparison", `7` = "Final confidence in each comparison")

# Save and load sit above every review screen: one file holds all domains.
build_review_file_tools <- function(ns) {
  div(class = "robmen-staged review-file",
    div(class = "rb-tools",
      downloadButton(ns("review_save"), "Save judgements", class = "btn-default btn-sm"),
      div(class = "rb-load", fileInput(ns("review_load"), NULL,
                                       accept = c(".json", "application/json"),
                                       buttonLabel = "Load judgements…",
                                       placeholder = "")),
      span(class = "rb-tools-note",
           "One file keeps every domain: answers, reasons, status and time.")))
}

# Domains 1 and 3: the rule is confirmed once in the right panel before any row opens.
# After that the table area only keeps a one-line reminder with a Change link.
build_rule_line <- function() {
  p(class = "ds-rule-line", hidden = NA, span(class = "ds-rule-summary"), " ·",
    tags$button(type = "button", class = "review-link ds-rule-change", "Change"))
}

build_rule_step <- function(rule_ui) {
  div(class = "ds-rule", hidden = NA,
    h3("Rule for all comparisons",
       tags$details(class = "help", `data-help` = "rule",
         tags$summary(`aria-label` = "About the rule", "?"),
         div(class = "helpbody", p(
           "The rule turns the contributions of each comparison into one suggested judgement.",
           "You can still change any row afterwards.")))),
    p(class = "hint", "Choose how the contributions are combined. Average is the usual choice."),
    rule_ui,
    tags$button(type = "button", class = "btn btn-primary ds-rule-confirm", "Confirm rule"))
}

domain_staged_ui <- function(ns, d, context_ui = NULL, rule_ui = NULL) {
  has_rule <- d %in% RULE_DOMAINS
  tones <- unname(JUDGEMENT_TONES[get_choices(d)])
  div(class = "robmen-staged domain-staged", id = ns(paste0("staged_d", d)), `data-domain` = d,
    div(class = "rb-cols",
      div(class = "rb-main",
        if (has_rule) build_rule_line(),
        context_ui,
        build_stage_section("1", DOMAIN_ROW_TITLES[[as.character(d)]],
                            "🔒 Opens after you confirm the rule in the panel on the right."),
        div(class = "rb-nextbar",
          tags$button(type = "button", class = "btn btn-primary rb-next", disabled = NA, "Next →"),
          span(class = "rb-next-hint", `aria-live` = "polite"))),
      tags$aside(class = "rb-side", `data-judgement-area` = NA, `aria-live` = "polite",
                 `aria-label` = "Questions for the selected row",
        if (has_rule) build_rule_step(rule_ui),
        div(class = "ds-head"),
        div(class = "ds-evidence", hidden = NA,
            uiOutput(ns(paste0("staged_evidence_d", d)))),
        div(class = "ds-ask", hidden = NA,
          tags$fieldset(class = "ask",
            tags$legend("Your judgement ·", review_names[d]),
            p(class = "hint ds-suggestion"),
            judgement_choice(ns(paste0("judgement_d", d)), review_names[d],
                             get_choices(d), tones = tones)),
          div(class = "ds-actions")))))
}
