# =============================================================================
# Review queue: the list of judgements that still need a person
# =============================================================================
# Purpose: decide which items appear under "Needs your judgement", where each
#          one opens, and which table cells carry the open mark.
# Inputs:  plain values (flags, comparison labels); no Shiny state.
# Outputs: data.frame of items, target strings, marks matrix.
# Depends: _review.R (review_cols, review_names), _domain_staged.R (summaries)

queue_columns <- c("id", "kind", "label", "target", "n")

new_queue <- function() {
  data.frame(id = character(), kind = character(), label = character(),
             target = character(), n = integer(), stringsAsFactors = FALSE)
}

pluralise <- function(n, noun) paste(n, if (n == 1) noun else paste0(noun, "s"))

# One kind per staged screen, in the natural CINeMA order (reporting bias, domain 2,
# sits between domains 1 and 3 and has its own two kinds, R1 and R3).
DOMAIN_QUEUE_KINDS <- c(`1` = "R6", `3` = "R7", `4` = "R4", `5` = "R8", `6` = "R9", `7` = "R5")

describe_domain_item <- function(domain, summary) {
  rows <- summary$n - summary$done
  name <- if (domain == 7) "Final confidence" else review_names[domain]
  if (summary$is_rule_pending) {
    return(sprintf("%s: confirm the rule, then %s.", name, pluralise(rows, "comparison")))
  }
  sprintf("%s: confirm %s.", name, pluralise(rows, "comparison"))
}

# Targets are "overview/<domain>[/<field>]".
# Items follow the natural CINeMA order: within-study bias, then reporting bias, then
# the other domains and the final confidence. Reporting bias follows the two
# confirmations of the ROB-MEN app: the missing-evidence answers (R1), then the rating
# of every comparison (R3). Every other domain is one item: its rule (domains 1 and 3)
# and its comparisons, confirmed one by one.
# `summaries`: summarise_domain() results named by domain ("1", "3"-"7").
build_review_queue <- function(questions_answered, reporting_open, summaries = list()) {
  items <- list()
  add <- function(kind, label, target, n = 1L) {
    items[[length(items) + 1L]] <<- data.frame(id = paste0("item-", length(items) + 1L), kind,
      label, target, n = as.integer(n), stringsAsFactors = FALSE)
  }
  add_domain <- function(domain) {
    summary <- summaries[[domain]]
    if (is.null(summary) || summary$is_done) return()
    add(DOMAIN_QUEUE_KINDS[[domain]], describe_domain_item(as.integer(domain), summary),
        paste0("overview/", domain), summary$left)
  }
  add_domain("1")
  if (!isTRUE(questions_answered)) {
    add("R1", "Answer 4 questions about missing evidence and check study counts.",
        "overview/2/reporting")
  }
  if (length(reporting_open)) {
    add("R3", sprintf("Check the reporting bias ratings for %s.",
                      pluralise(length(reporting_open), "comparison")),
        "overview/2/ratings", length(reporting_open))
  }
  for (domain in setdiff(names(DOMAIN_QUEUE_KINDS), "1")) add_domain(domain)
  if (!length(items)) return(new_queue())
  do.call(rbind, items)
}

parse_target <- function(target) {
  parts <- strsplit(target, "/", fixed = TRUE)[[1]]
  list(view = "overview", domain = as.integer(parts[2]),
       field = if (length(parts) > 2) parts[3] else NULL)
}

# Which element to scroll to and which control inside it receives focus (ids before namespacing).
get_focus_target <- function(field) {
  switch(field,
    reporting = list(id = "reporting", focus = NULL),
    ratings = list(id = "ratings", focus = NULL),
    NULL)
}

# `open`: for each domain 1-7, the comparisons that still need a person.
get_open_marks <- function(comparisons, open) {
  marks <- matrix(FALSE, length(comparisons), length(review_cols))
  for (d in seq_along(review_cols)) marks[, d] <- comparisons %in% open[[d]]
  marks
}

# Steps keep this order whatever the order in which they first appeared.
queue_titles <- c(R6 = "Within-study bias", R1 = "Missing-evidence answers",
                  R3 = "Reporting bias ratings", R7 = "Indirectness", R4 = "Imprecision",
                  R8 = "Heterogeneity", R9 = "Incoherence", R5 = "Final confidence")

# Every step seen since the run: pending ones come from the queue, the rest are done.
build_queue_steps <- function(queue, seen_kinds) {
  kinds <- intersect(names(queue_titles), union(seen_kinds, queue$kind))
  data.frame(kind = kinds, title = unname(queue_titles[kinds]),
             is_done = !kinds %in% queue$kind, stringsAsFactors = FALSE)
}

# The "Next" button sits at the left of the first open row and moves down as rows finish.
# Once every row is done it becomes "Go to figures" under the list.
build_queue_ui <- function(ns, queue, seen_kinds = character()) {
  steps <- build_queue_steps(queue, seen_kinds)
  is_done <- nrow(queue) == 0
  pending_index <- 0L
  open_item <- function(i) {
    if (steps$is_done[i]) {
      return(tags$li(class = "queue-done",
        span(class = "queue-action"),
        span(class = "queue-mark", `aria-hidden` = "true", "✓"),
        span(steps$title[i]), span(class = "visually-hidden", " (done)")))
    }
    pending_index <<- pending_index + 1L
    index <- pending_index
    is_current <- index == 1L
    tags$li(class = if (is_current) "queue-current",
      `aria-current` = if (is_current) "step",
      span(class = "queue-action",
        if (is_current) actionButton(ns("next_item"), "Next →", class = "btn-primary",
                                     `aria-label` = paste0("Next: ", steps$title[i]))),
      span(class = "queue-mark", `aria-hidden` = "true", "○"),
      tags$button(type = "button", class = "review-link", queue$label[index],
        onclick = sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})",
                          ns("queue_open"), index)))
  }
  div(class = "review-queue",
    div(class = "queue-head", h3("Needs your judgement")),
    tags$ol(class = "queue-steps", lapply(seq_len(nrow(steps)), open_item)),
    if (is_done) tagList(
      p(class = "queue-complete", "All judgements made. Next, choose the figures to export."),
      actionButton(ns("next_item"), "Go to figures →", class = "btn-primary"))
  )
}

# Shown instead of the confidence table until every domain above is confirmed.
build_signals_waiting <- function() {
  p(class = "signals-waiting", role = "status",
    "The confidence table appears here when every domain above is confirmed.")
}

# Shown above an item opened from the list, so the person knows where they are in the sequence.
build_walk_step <- function(queue, seen_kinds) {
  steps <- build_queue_steps(queue, seen_kinds)
  if (!nrow(queue) || !nrow(steps)) return(NULL)
  div(class = "walk-step", role = "status",
    strong(steps$title[!steps$is_done][1]),
    span(class = "walk-hint", "The next step opens when you finish this one."))
}

# What to do when the queue changes: keep walking to the next open step, or finish.
get_walk_action <- function(is_walking, queue) {
  if (!isTRUE(is_walking)) return(NULL)
  if (nrow(queue) == 0) return(list(action = "finish"))
  list(action = "open", target = queue$target[1])
}
