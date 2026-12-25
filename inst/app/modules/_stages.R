get_stage_states <- function(current, completed) {
  # Saved outcomes can be loaded without an analysis, so that stage never locks.
  states <- c(data = "available", review = "locked", export = "locked", outcomes = "available")
  if ("data" %in% completed) states[] <- "available"
  states[names(states) %in% completed] <- "done"
  states[current] <- "current"
  states
}

build_stage_buttons <- function(states, review_count = NULL) {
  # No step numbers: they invite reading the bar as commands and gaps look broken.
  labels <- c(data = "Data", review = "CINeMA / ROB-MEN", export = "Figures & export",
              outcomes = "Several outcomes")
  if (isTRUE(review_count > 0) && states[["review"]] != "locked") {
    labels[["review"]] <- paste0(labels[["review"]], " · ", review_count, " left")
  }
  if (isTRUE(review_count == 0) && states[["review"]] != "locked") {
    labels[["review"]] <- "CINeMA / ROB-MEN ✓"
    if (states[["review"]] != "current") states[["review"]] <- "done"
  }
  # A tick next to CINeMA / ROB-MEN with items still open would contradict the count.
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
      if (state == "done" && !(id == "review" && isTRUE(review_count == 0))) "✓", labels[[id]]
    )
  })
}

# Browsers keep shell.css/shell.js across updates; the file time in the URL makes
# them fetch the new copy after an upgrade.
versioned_asset <- function(file_name, www_dir = "www") {
  stamp <- file.mtime(file.path(www_dir, file_name))
  if (is.na(stamp)) return(file_name)
  paste0(file_name, "?v=", format(stamp, "%Y%m%d%H%M%S"))
}
