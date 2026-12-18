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

moduleC_staged_ui <- function(id) {
  ns <- NS(id)
  div(class = "robmen-staged", id = ns("staged"),
    div(class = "rb-tools",
      downloadButton(ns("staged_save"), "Save judgements", class = "btn-default btn-sm"),
      div(class = "rb-load", fileInput(ns("staged_load"), NULL, accept = c(".json", "application/json"),
                                       buttonLabel = "Load judgements…",
                                       placeholder = "Review file (.json)")),
      span(class = "rb-tools-note",
           "The file keeps every answer, reason, status and time. Load it later to continue.")),
    div(class = "rb-cols",
      div(class = "rb-main",
        tags$section(class = "rb-stage", `data-step` = "0",
          h3("Missing evidence across the review"),
          div(class = "rb-s0-open",
            moduleC_conditions_ui(id),
            p(class = "rb-hint", "These answers set the across-study suggestions.",
              "“Not sure” counts as no sign of bias."),
            tags$button(type = "button", class = "btn btn-primary rb-s0-confirm",
                        "Confirm answers and start step 1")),
          p(class = "rb-s0-done", hidden = NA, span(class = "rb-s0-summary"),
            tags$button(type = "button", class = "review-link rb-s0-edit", "Edit answers"))),
        build_stage_section("1", "Step 1 · Missing results in each comparison",
                            "🔒 Opens after the review-wide answers."),
        build_stage_section("2", "Step 2 · Risk of bias in each estimate",
                            "🔒 Opens when every comparison in step 1 is confirmed."),
        div(class = "rb-nextbar",
          tags$button(type = "button", class = "btn btn-primary rb-next", disabled = NA, "Next →"),
          span(class = "rb-next-hint", `aria-live` = "polite"))),
      tags$aside(class = "rb-side", `aria-live` = "polite",
                 `aria-label` = "Questions for the selected row")))
}
