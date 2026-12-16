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

build_queue_ui <- function(ns, queue) {
  is_done <- nrow(queue) == 0
  open_item <- function(i) {
    tags$li(tags$button(type = "button", class = "review-link", queue$label[i],
      onclick = sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})", ns("queue_open"), i)))
  }
  div(class = "review-queue",
    div(h3("Needs your judgement"),
      if (is_done) p("All judgements made.")
      else tags$ol(lapply(seq_len(nrow(queue)), open_item))),
    actionButton(ns("next_item"), if (is_done) "Go to figures →" else "Next item →",
                 class = "btn-primary")
  )
}
