is_manual_choice <- function(automatic, selected) {
  isTRUE(nzchar(selected, keepNA = TRUE)) &&
    !selected %in% c("(auto)", automatic)
}

has_reason <- function(reason) {
  isTRUE(nzchar(trimws(reason, whitespace = "[\\h\\v]"), keepNA = TRUE))
}

is_valid_override <- function(automatic, selected, reason) {
  is_manual_choice(automatic, selected) && has_reason(reason)
}

resolve_rating <- function(automatic, selected, reason, confidence = FALSE) {
  if (is_valid_override(automatic, selected, reason)) return(selected)
  # A confidence level changed without a reason stays unconfirmed; with no
  # choice made, the suggested level is the confirmed one (Scope F7).
  if (confidence && is_manual_choice(automatic, selected)) return("")
  automatic
}

new_decision_log <- function() {
  data.frame(
    time = character(), comparison = character(), item = character(),
    automatic = character(), final = character(), reason = character(), action = character()
  )
}

append_decision <- function(log, time, comparison, item, automatic, selected, reason = "") {
  if (is.null(selected)) return(log)
  manual <- is_manual_choice(automatic, selected)
  if (manual && !startsWith(item, "Rule: ") && !has_reason(reason)) return(log)

  previous <- tail(which(log$comparison == comparison & log$item == item), 1L)
  active <- length(previous) > 0L && log$action[previous] %in% c("Override", "Bulk override")
  if (length(previous) && log$action[previous] == "Undo") {
    active <- has_reason(log$reason[previous])
  }
  if (!manual && !active) return(log)
  if (manual && active && identical(log$final[previous], selected) &&
      identical(log$reason[previous], reason)) return(log)

  rbind(log, data.frame(
    time = time, comparison = comparison, item = item, automatic = automatic,
    final = if (manual) selected else automatic,
    reason = if (manual) reason else "",
    action = if (manual) "Override" else "Reverted to automatic"
  ))
}

record_decision <- function(decision_log, ...) {
  log <- shiny::isolate(decision_log())
  time <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  updated <- append_decision(log, time, ...)
  if (nrow(updated) > nrow(log)) decision_log(updated)
}

render_reason <- function(choice_id, reason_id, automatic, value = "") {
  condition <- sprintf(
    "input['%1$s'] && input['%1$s'] !== '%2$s' && !(input['%3$s'] || '').trim()",
    choice_id, automatic, reason_id
  )
  shiny::tagList(
    shiny::textInput(reason_id, NULL, value, placeholder = "Override reason", width = "100%"),
    shiny::conditionalPanel(
      condition,
      shiny::tags$small(style = "color:#B3261E;", "Reason required to apply this change")
    )
  )
}
