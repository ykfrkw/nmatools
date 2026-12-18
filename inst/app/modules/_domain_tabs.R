# =============================================================================
# Domain tabs: the six CINeMA domains and Confidence above every overview
# =============================================================================
# Purpose: show where the person is, which domains are done and how much is
#          left in each, and which domain comes next.
# Inputs:  the Review queue (_queue.R) and the ROB-MEN staged progress.
# Outputs: a data.frame of tab states and Shiny tags.
# Depends: _queue.R (queue kinds R4-R7)

domain_tab_labels <- c("1 Within-study bias", "2 Reporting bias · ROB-MEN", "3 Indirectness",
                       "4 Imprecision", "5 Heterogeneity", "6 Incoherence", "Confidence")

count_reporting_left <- function(progress) {
  if (is.null(progress)) return(NA_integer_)
  is_unanswered <- as.integer(!isTRUE(progress$is_answers_confirmed))
  as.integer(is_unanswered + progress$n_pairs - progress$pairs_done +
               progress$n_estimates - progress$estimates_done)
}

get_domain_progress <- function(queue, progress) {
  in_queue <- function(kind) {
    if (!kind %in% queue$kind) 0L else as.integer(queue$n[queue$kind == kind][1])
  }
  left <- c(in_queue("R6"), count_reporting_left(progress), in_queue("R7"),
            rep(in_queue("R4"), 3), in_queue("R5"))
  is_done <- !is.na(left) & left == 0
  status <- ifelse(is_done, "✓ done", paste(left, "left"))
  if (!is.null(progress)) {
    total <- progress$n_pairs + progress$n_estimates
    status[2] <- if (is_done[2]) "✓ done" else
      sprintf("%d of %d confirmed", progress$pairs_done + progress$estimates_done, total)
  }
  data.frame(domain = 1:7, label = domain_tab_labels, status = status, is_done = is_done,
             stringsAsFactors = FALSE)
}

# Domains in the order the review steps visit them (queue R1/R3, R6, R7, R4), so
# "Next" names the same screen the step-by-step review opens next.
DOMAIN_STEP_ORDER <- c(2L, 1L, 3L, 4L, 5L, 6L)

# The first domain after `from` (wrapping round) that is not done; Confidence last.
get_next_domain <- function(tabs, from) {
  position <- match(from, DOMAIN_STEP_ORDER, nomatch = 0L)
  is_after <- seq_along(DOMAIN_STEP_ORDER) > position
  order <- c(DOMAIN_STEP_ORDER[is_after], DOMAIN_STEP_ORDER[!is_after & DOMAIN_STEP_ORDER != from])
  open <- order[!tabs$is_done[order]]
  if (length(open)) open[1] else 7L
}

build_domain_tabs <- function(ns, tabs, current) {
  upcoming <- get_next_domain(tabs, current)
  tags$nav(class = "domain-tabs", `aria-label` = "CINeMA domains",
    lapply(seq_len(nrow(tabs)), function(i) {
      is_current <- tabs$domain[i] == current
      status <- tabs$status[i]
      if (!is_current && tabs$domain[i] == upcoming && !tabs$is_done[i]) {
        status <- paste(status, "· next")
      }
      tags$button(type = "button",
        class = paste("dom", if (tabs$is_done[i]) "done", if (is_current) "now"),
        `aria-current` = if (is_current) "page",
        onclick = sprintf("Shiny.setInputValue('%s',%d,{priority:'event'})",
                          ns("open_domain"), tabs$domain[i]),
        span(class = "dn", tabs$label[i]), span(class = "ds", status))
    }))
}
