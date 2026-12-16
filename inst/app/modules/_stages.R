get_stage_states <- function(current, completed) {
  states <- c(data = "available", review = "locked", export = "locked")
  if ("data" %in% completed) states[] <- "available"
  states[names(states) %in% completed] <- "done"
  states[current] <- "current"
  states
}

build_stage_buttons <- function(states, review_count = NULL) {
  # Number only the stages on screen, so a hidden stage never leaves a gap.
  names_shown <- c(data = "Data", review = "Review", export = "Figures & export")
  labels <- stats::setNames(paste(seq_along(names_shown), names_shown), names(names_shown))
  if (isTRUE(review_count > 0) && states[["review"]] != "locked") {
    labels[["review"]] <- paste0(labels[["review"]], " · ", review_count, " left")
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

# Browsers keep shell.css/shell.js across updates; the file time in the URL makes
# them fetch the new copy after an upgrade.
versioned_asset <- function(file_name, www_dir = "www") {
  stamp <- file.mtime(file.path(www_dir, file_name))
  if (is.na(stamp)) return(file_name)
  paste0(file_name, "?v=", format(stamp, "%Y%m%d%H%M%S"))
}
