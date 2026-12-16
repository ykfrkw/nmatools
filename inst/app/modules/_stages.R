get_stage_states <- function(current, completed) {
  states <- c(data = "available", review = "locked", export = "locked")
  if ("data" %in% completed) states[] <- "available"
  states[names(states) %in% completed] <- "done"
  states[current] <- "current"
  states
}

build_stage_buttons <- function(states, review_count = NULL) {
  labels <- c(data = "1 Data", review = "3 Review", export = "4 Figures & export")
  if (isTRUE(review_count > 0) && states[["review"]] != "locked") {
    labels[["review"]] <- paste(labels[["review"]], "·", review_count)
  }
  # A tick next to Review with items still open would contradict the count.
  if (isTRUE(review_count > 0) && states[["review"]] == "done") {
    states[["review"]] <- "available"
  }
  lapply(names(labels), function(id) {
    state <- states[[id]]
    tags$button(
      type = "button", class = paste("stage-button", state), value = id,
      disabled = if (state == "locked") NA,
      `aria-current` = if (state == "current") "step",
      onclick = "Shiny.setInputValue('navigate', this.value, {priority: 'event'})",
      if (state == "done") "✓", labels[[id]]
    )
  })
}
