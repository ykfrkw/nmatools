# Purpose: Render a single keyboard-accessible judgement input.
# Inputs: Namespaced id, accessible label, values, display labels and optional colour roles.
# Outputs: A Shiny input updated with session$sendInputMessage(id, list(value = ...)).
# Depends: shiny, judgement_choice.js and judgement_choice.css.

judgement_choice <- function(id, label, values, labels = values, selected = NULL,
                             tones = rep("neutral", length(values))) {
  count <- length(values)
  stopifnot(count %in% 2:4, length(labels) == count, length(tones) == count,
            !anyNA(values), !anyDuplicated(values), all(nzchar(values)),
            is.null(selected) || (length(selected) == 1L && selected %in% values))
  active <- match(selected, values)
  shiny::tags$div(id = id, class = "judgement-choice", role = "radiogroup",
    `aria-label` = label, `aria-orientation` = "horizontal",
    lapply(seq_along(values), function(index) {
      checked <- length(active) && index == active
      shiny::tags$button(type = "button", role = "radio", value = values[index],
        `data-tone` = tones[index], `aria-checked` = if (checked) "true" else "false",
        tabindex = if (checked || (!length(active) && index == 1L)) 0 else -1,
        labels[index])
    }))
}
