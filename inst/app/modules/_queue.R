# =============================================================================
# Review queue: the list of judgements that still need a person
# =============================================================================
# Purpose: decide which items appear under "Needs your judgement", where each
#          one opens, and which table cells carry the open mark.
# Inputs:  plain values (flags, comparison labels); no Shiny state.
# Outputs: data.frame of items, target strings, marks matrix, confirmed store.
# Depends: _review.R (review_cols, build_cell_button)

queue_columns <- c("id", "kind", "label", "target", "n")

new_queue <- function() {
  data.frame(id = character(), kind = character(), label = character(),
             target = character(), n = integer(), stringsAsFactors = FALSE)
}

pluralise <- function(n, noun) paste(n, if (n == 1) noun else paste0(noun, "s"))

# Targets are "overview/<domain>[/<field>]" or "detail/<row>/<domain>".
# Reporting bias follows the two confirmations of the ROB-MEN app: the missing-evidence
# answers (R1), then the rating of every comparison (R3).
build_review_queue <- function(counts_confirmed, questions_answered, reporting_open,
                               delta_applied, unconfirmed, comparisons,
                               d1_rule_pending = FALSE, d3_rule_pending = FALSE) {
  items <- list()
  add <- function(kind, label, target, n = 1L) {
    items[[length(items) + 1L]] <<- data.frame(id = paste0("item-", length(items) + 1L), kind,
      label, target, n = as.integer(n), stringsAsFactors = FALSE)
  }
  first_row <- function(labels) match(labels[1], comparisons)

  if (!isTRUE(counts_confirmed) || !isTRUE(questions_answered)) {
    add("R1", "Answer 4 questions about missing evidence and check study counts.",
        "overview/2/reporting")
  }
  if (length(reporting_open)) {
    add("R3", sprintf("Check the reporting bias ratings for %s.",
                      pluralise(length(reporting_open), "comparison")),
        "overview/2/ratings", length(reporting_open))
  }
  if (isTRUE(d1_rule_pending)) {
    add("R6", "Confirm the risk of bias rule.", "overview/1")
  }
  if (isTRUE(d3_rule_pending)) {
    add("R7", "Confirm the indirectness rule.", "overview/3")
  }
  if (!isTRUE(delta_applied)) {
    add("R4", "Confirm the clinically important effect size for imprecision, heterogeneity, incoherence.",
        "overview/4/delta")
  }
  if (length(unconfirmed)) {
    add("R5", sprintf("Confirm the final confidence for %s.",
                      pluralise(length(unconfirmed), "comparison")),
        paste0("detail/", first_row(unconfirmed), "/7"), length(unconfirmed))
  }
  if (!length(items)) return(new_queue())
  do.call(rbind, items)
}

parse_target <- function(target) {
  parts <- strsplit(target, "/", fixed = TRUE)[[1]]
  if (parts[1] == "detail") {
    return(list(view = "detail", row = as.integer(parts[2]), domain = as.integer(parts[3])))
  }
  list(view = "overview", domain = as.integer(parts[2]),
       field = if (length(parts) > 2) parts[3] else NULL)
}

# Which element to scroll to and which control inside it receives focus (ids before namespacing).
get_focus_target <- function(field) {
  switch(field,
    reporting = list(id = "reporting", focus = NULL),
    ratings = list(id = "ratings", focus = NULL),
    delta = list(id = "delta", focus = NULL),
    NULL)
}

# A cell opened from a domain overview returns there; anything else returns to the table.
confirm_destination <- function(origin) {
  if (isTRUE(grepl("^d[1-6]$", origin))) origin else "table"
}

get_open_marks <- function(comparisons, reporting_open, unconfirmed) {
  marks <- matrix(FALSE, length(comparisons), length(review_cols))
  marks[, 2] <- comparisons %in% reporting_open
  marks[, 7] <- comparisons %in% unconfirmed
  marks
}

new_confirmed <- function() data.frame(domain = integer(), comparison = character())

add_confirmed <- function(store, domain, comparisons) {
  fresh <- !has_confirmed(store, domain, comparisons)
  if (!any(fresh)) return(store)
  rbind(store, data.frame(domain = as.integer(domain), comparison = comparisons[fresh]))
}

has_confirmed <- function(store, domain, comparisons) {
  comparisons %in% store$comparison[store$domain == domain]
}

# Changed answers can change every rating, so earlier confirmations no longer hold.
drop_confirmed <- function(store, domain) store[store$domain != domain, ]

# One log row per comparison, so the export shows exactly what the person accepted.
accept_suggestions <- function(confirmed, log, comparisons, suggested, time, domain = 7,
                               item = "Confidence") {
  if (!length(comparisons)) return(list(confirmed = confirmed, log = log))
  entries <- data.frame(time, comparison = comparisons, item = item,
                        automatic = suggested, final = suggested, reason = "",
                        action = "Accepted suggestion")
  list(confirmed = add_confirmed(confirmed, domain, comparisons), log = rbind(log, entries))
}

# Steps keep this order whatever the order in which they first appeared.
queue_titles <- c(R1 = "Missing-evidence answers", R3 = "Reporting bias ratings",
                  R6 = "Risk of bias rule", R7 = "Indirectness rule",
                  R4 = "Clinically important effect size (δ)", R5 = "Final confidence")

# Every step seen since the run: pending ones come from the queue, the rest are done.
build_queue_steps <- function(queue, seen_kinds) {
  kinds <- intersect(names(queue_titles), union(seen_kinds, queue$kind))
  data.frame(kind = kinds, title = unname(queue_titles[kinds]),
             is_done = !kinds %in% queue$kind, stringsAsFactors = FALSE)
}

build_queue_ui <- function(ns, queue, seen_kinds = character()) {
  steps <- build_queue_steps(queue, seen_kinds)
  n_done <- sum(steps$is_done)
  is_done <- nrow(queue) == 0
  pending_index <- 0L
  open_item <- function(i) {
    if (steps$is_done[i]) {
      return(tags$li(class = "queue-done",
        span(class = "queue-mark", `aria-hidden` = "true", "✓"),
        span(steps$title[i]), span(class = "visually-hidden", " (done)")))
    }
    pending_index <<- pending_index + 1L
    index <- pending_index
    is_current <- index == 1L
    tags$li(class = if (is_current) "queue-current",
      `aria-current` = if (is_current) "step",
      span(class = "queue-mark", `aria-hidden` = "true", if (is_current) "▶" else "○"),
      tags$button(type = "button", class = "review-link", queue$label[index],
        onclick = sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})",
                          ns("queue_open"), index)))
  }
  next_label <- if (is_done) "Go to figures →" else paste0("Next: ", steps$title[!steps$is_done][1], " →")
  div(class = "review-queue",
    div(class = "queue-head", h3("Needs your judgement"),
      if (nrow(steps)) span(class = "queue-progress", role = "status",
        sprintf("%d of %d done", n_done, nrow(steps)))),
    if (nrow(steps)) tags$progress(value = n_done, max = nrow(steps),
                                   `aria-label` = "Review progress"),
    tags$ol(class = "queue-steps", lapply(seq_len(nrow(steps)), open_item)),
    if (is_done) p(class = "queue-complete", "All judgements made. Next, choose the figures to export."),
    actionButton(ns("next_item"), next_label, class = "btn-primary")
  )
}

# Shown above an item opened from the list, so the person knows where they are in the sequence.
build_walk_step <- function(queue, seen_kinds) {
  steps <- build_queue_steps(queue, seen_kinds)
  if (!nrow(queue) || !nrow(steps)) return(NULL)
  position <- sum(steps$is_done) + 1L
  div(class = "walk-step", role = "status",
    strong(sprintf("Step %d of %d", position, nrow(steps))),
    span(steps$title[!steps$is_done][1]),
    span(class = "walk-hint", "The next step opens when you finish this one."))
}

# What to do when the queue changes: keep walking to the next open step, or finish.
get_walk_action <- function(is_walking, queue) {
  if (!isTRUE(is_walking)) return(NULL)
  if (nrow(queue) == 0) return(list(action = "finish"))
  list(action = "open", target = queue$target[1])
}
