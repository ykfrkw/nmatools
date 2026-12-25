# =============================================================================
# ROB-MEN staged review: the page skeleton of the Reporting bias screen
# =============================================================================
# Purpose: the static parts of the staged screen. robmen.js fills the two
#          tables and the right panel from the "robmenStaged" message.
# Inputs:  Module C id.
# Outputs: Shiny tags (the four questions keep their Module C input ids).
# Depends: module_C_robmen.R (moduleC_conditions_ui), www/robmen.js, robmen.css.

build_stage_section <- function(step, title, lock_text) {
  tags$section(class = "rb-stage locked", `data-step` = step,
    h3(title, span(class = "rb-count", `aria-live` = "polite")),
    p(class = "rb-lock", `data-lock` = NA, lock_text),
    div(class = "rb-content", hidden = NA))
}

# Keep the inputs bound while the panel redraws. Treatment names and
# directions are filled from the selected row before the group is shown.
robmen_panel_choices <- function(ns) {
  choice <- function(key, label, values, labels = values) {
    htmltools::tagAppendAttributes(
      judgement_choice(ns(paste0("row_", key)), label, values, labels),
      `data-key` = key)
  }
  treatments <- c("First treatment", "Second treatment")
  directions <- pair_choices(treatments[1], treatments[2])
  div(class = "rb-choices", hidden = NA,
      choice("q1", "Could the missing results change the conclusion?", c("yes", "no"), c("Yes", "No")),
      choice("q2", "Which way is the current result likely biased?", treatments),
      choice("across", "Across studies", directions),
      choice("overall", "Overall", directions),
      choice("contrib", "Contribution", ROBMEN_CONTRIB_LEVELS, contribution_labels[ROBMEN_CONTRIB_LEVELS]),
      choice("sse", "Small-study effects", ROBMEN_SSE_LEVELS, sse_labels[ROBMEN_SSE_LEVELS]),
      choice("final", "Final", ROBMEN_FINAL_LEVELS, FINAL_LABELS[ROBMEN_FINAL_LEVELS]))
}

moduleC_staged_ui <- function(id) {
  ns <- NS(id)
  div(class = "robmen-staged", id = ns("staged"),
    div(class = "rb-cols",
      div(class = "rb-main",
        tags$section(class = "rb-stage", `data-step` = "0",
          h3("Missing evidence across the review"),
          div(class = "rb-s0-open",
            moduleC_conditions_ui(id),
            p(class = "rb-hint", "These answers set the across-study suggestions.",
              "“Not sure” counts as no sign of bias."),
            tags$button(type = "button", class = "btn btn-primary rb-s0-confirm", disabled = NA,
                        "Confirm answers and start part A")),
          p(class = "rb-s0-done", hidden = NA, span(class = "rb-s0-summary"),
            tags$button(type = "button", class = "review-link rb-s0-edit", "Edit answers"))),
        build_stage_section("1", "Part A · Missing results in each comparison",
                            "🔒 Opens after the review-wide answers."),
        build_stage_section("2", "Part B · Risk of bias in each estimate",
                            "🔒 Opens when every comparison in part A is confirmed."),
        div(class = "rb-nextbar",
          tags$button(type = "button", class = "btn btn-primary rb-next", disabled = NA, "Next →"),
          span(class = "rb-next-hint", `aria-live` = "polite"))),
      robmen_panel_choices(ns),
      tags$aside(class = "rb-side", `data-judgement-area` = NA, `aria-live` = "polite",
                 `aria-label` = "Questions for the selected row")))
}
