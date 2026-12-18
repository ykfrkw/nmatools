# =============================================================================
# Domain overview: one screen per CINeMA domain, reached from a column heading
# =============================================================================
# Purpose: the page of each domain tab: the domain tabs, then the staged
#          screen (rule or shared facts, the rows, the right panel).
# Inputs:  namespace function, domain number.
# Outputs: Shiny tags. Rule inputs keep their original ids so Module A and the
#          calculations in Module B read them unchanged.
# Depends: _review.R (review_names), _domain_staged_ui.R (domain_staged_ui),
#          _robmen_staged_ui.R (moduleC_staged_ui)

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

build_link_button <- function(label, onclick, ...) {
  tags$button(type = "button", class = "review-link", onclick = onclick, label, ...)
}

build_delta_note <- function(delta, measure, domain = 4L) {
  if (domain != 4L) {
    return(p(class = "overview-note", "Clinically important effect size (δ) =",
             if (length(delta) && is.finite(delta)) delta else "not set"))
  }
  hint <- if (measure %in% c("OR", "RR")) "a ratio such as 1.2" else "an effect size"
  div(class = "delta-value", "Clinically important effect size (δ) = ", strong(delta),
    tags$details(class = "help", `data-help` = "delta",
      tags$summary(`aria-label` = "About the clinically important effect size", "?"),
      div(class = "helpbody",
        p(paste0("One value for imprecision, heterogeneity and incoherence (", hint, "). "),
          "Estimates and intervals are compared with the zones this value draws around no effect. ",
          build_link_button("Change in Advanced settings", "openDrawer(this)",
                            `data-opens-drawer` = NA)))))
}

# One line each under the rule names in the right panel (same order as d1_rule_choices).
RULE_EXPLANATIONS <- c(
  average  = "Each study counts in proportion to its contribution to the estimate.",
  majority = "The rating with the largest share of the estimate decides.",
  highest  = "The most severe rating among the contributing studies decides.",
  sens     = "Compares the estimate with and without the studies at high risk of bias.")

# The rule question of domains 1 and 3, one option per line with its explanation. The
# input ids are the ones Module B reads; the panel shows them with a Confirm rule button.
build_rule_inputs <- function(ns, d) {
  choices <- if (d == 3) d3_rule_choices else d1_rule_choices
  id <- ns(if (d == 3) "d3_agg_rule" else "d1_judgement")
  options <- radioButtons(id, NULL, selected = DEFAULT_DOMAIN_RULE,
    choiceNames = lapply(seq_along(choices), function(i) {
      tagList(span(class = "rule-name", names(choices)[i]),
              span(class = "rule-note", RULE_EXPLANATIONS[[choices[[i]]]]))
    }),
    choiceValues = unname(choices))
  tagList(
    tagAppendAttributes(options, class = "rule-options"),
    if (d == 1) conditionalPanel(sprintf("input['%s'] == 'sens'", id),
      p(class = "overview-note", "Inflation threshold: ", strong(textOutput(ns("d1_threshold_text"), inline = TRUE)),
        ". It is set in Advanced settings. ",
        build_link_button("Change in Advanced settings", "openDrawer(this)",
                          `data-opens-drawer` = NA))))
}

# Facts shared by every row, shown above the rows: δ for domains 4-6, the
# global incoherence test for domain 6.
build_domain_context <- function(ns, d) {
  if (d %in% 4:6) {
    return(div(class = if (d == 4) "overview-rule", uiOutput(ns(paste0("delta_note_d", d))),
               if (d == 6) uiOutput(ns("global_incoherence"))))
  }
  NULL
}

build_overview_ui <- function(id, d) {
  ns <- NS(id)
  tagList(
    tags$nav(class = "review-path", 'aria-label' = "Breadcrumb",
      tags$button(type = "button", class = "review-link", 'data-back' = ns("back"), "CINeMA / ROB-MEN"),
      "/", review_names[d]),
    uiOutput(ns(paste0("tabs_d", d))),
    if (d == 2) div(id = ns("reporting"), class = "overview-block",
                    moduleC_staged_ui(ROBMEN_MODULE_ID))
    else domain_staged_ui(ns, d, build_domain_context(ns, d),
                          if (d %in% c(1, 3)) build_rule_inputs(ns, d))
  )
}

# The four review-wide questions: Yes / No / Not sure (the last one: Yes / No / None found).
ANSWER_LABELS <- c(yes = "Yes", no = "No", unsure = "Not sure", none = "None found")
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

build_question <- function(ns, field) {
  label <- question_labels[[field]]
  id <- ns(paste0("q_", field))
  values <- ANSWER_CHOICES[[field]]
  hint_id <- paste0(id, "_hint")
  choice <- tagAppendAttributes(judgement_choice(id, label, values, ANSWER_LABELS[values]),
                                `aria-describedby` = hint_id)
  div(class = "segmented mb-2", `data-judgement-area` = NA,
      div(label, span(id = hint_id, class = "rb-hint ms-2", `data-hint` = field)),
      div(class = "col-5", choice))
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
