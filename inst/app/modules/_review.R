review_names <- c("Within-study bias", "Reporting bias", "Indirectness", "Imprecision",
                  "Heterogeneity", "Incoherence", "Confidence")
review_cols <- c("within_study_bias", "reporting_bias", "indirectness", "imprecision",
                 "heterogeneity", "incoherence", "confidence")
review_reasons <- c(paste0(review_cols[1:6], "_reason"), "downgrade_reason")

get_choices <- function(domain) {
  if (domain == 7) c("High", "Moderate", "Low", "Very low")
  else c("No concerns", "Some concerns", "Major concerns")
}

new_overrides <- function() {
  data.frame(domain = integer(), comparison = character(), value = character(),
             reason = character())
}

read_override <- function(store, domain, comparison, automatic) {
  rows <- store[store$domain == domain, ]
  idx <- match(comparison, rows$comparison)
  value <- rows$value[idx]
  reason <- rows$reason[idx]
  final <- mapply(resolve_rating, automatic, value, reason, USE.NAMES = FALSE)
  list(final = final, reason = ifelse(is.na(idx), "", reason))
}

write_override <- function(store, domain, comparison, automatic, value, reason, bulk = FALSE) {
  if (!value %in% c(get_choices(domain), "(auto)", automatic)) return(store)
  if ((bulk || is_manual_choice(automatic, value)) && !has_reason(reason)) return(store)
  keep <- store$domain != domain | !store$comparison %in% comparison
  if (value == "(auto)" || (!bulk && value == automatic)) return(store[keep, ])
  rbind(store[keep, ], data.frame(domain, comparison, value, reason))
}

get_automatic <- function(ad, merged, d) {
  if (d == 7) merged$suggested_confidence else ad[[paste0("d", d)]][[paste0("domain", d)]]
}

explain_unrated <- function(rating, share, is_open) {
  sprintf(if (is_open) "No suggestion: studies without %s rating contribute %.1f%%." else
            "Studies without %s rating contribute %.1f%%; no rating could change this judgement.",
          rating, share)
}

explain_judgement <- function(domain, high = NA_real_, biased = NA_real_, crossings = 0,
                              extra = NA_real_, common = FALSE, path = "", p = NA_real_,
                              levels = 0, unrated = 0, is_open = FALSE) {
  switch(as.integer(domain),
    if (is.na(high)) "No contribution data are available for Domain 1." else
      if (isTRUE(unrated > 0)) explain_unrated("a risk-of-bias", unrated, is_open) else
      sprintf("Studies at high risk of bias contribute %.1f%% of this estimate.", high),
    if (is.na(biased)) "No biased contribution estimate is available for Domain 2." else
      sprintf("Evidence with suspected reporting bias contributes %.1f%%.", biased),
    if (is.na(high)) "No indirectness data are available for Domain 3." else
      if (isTRUE(unrated > 0)) explain_unrated("an indirectness", unrated, is_open) else
      sprintf("Studies with high indirectness contribute %.1f%% of this estimate.", high),
    sprintf("The 95%% CI crosses %d of 2 lines: no effect and important effect the other way.",
            crossings),
    if (common) "The common-effect model assumes zero heterogeneity (τ² = 0)." else
      if (is.na(extra)) sprintf("Without a prediction interval, the CI crosses %d of 2 decision lines.",
                                crossings) else
      sprintf("The prediction interval crosses %d more decision %s than the CI.", extra,
              if (extra == 1) "line" else "lines"),
    if (is.na(p)) "No test is available to rule out incoherence in Domain 6." else
      sprintf("The %s gives p = %.3g.", path, p),
    if (is.na(levels)) "No suggestion until within-study bias and indirectness are judged." else
      sprintf("Confidence falls %d %s from High after accounting for concerns.",
            levels, if (levels == 1) "level" else "levels")
  )
}

build_review_ui <- function(id) {
  ns <- NS(id)
  div(class = "review", id = ns("review"),
    tags$dialog(class = "shortcut-list", 'aria-label' = "Keyboard shortcuts",
      h3("Keyboard shortcuts"),
      p("Table · Arrow keys to move, Enter to open the domain"),
      p("Domain screens · 1–3 (1–4 for Confidence) choose a judgement; arrow keys also move"),
      p("Domain screens · Enter accepts the selected answer, then confirms"),
      p("After Confirm the next unconfirmed comparison opens on the right"),
      p("? for shortcuts"),
      tags$button(type = "button", class = "review-link", onclick = "this.closest('dialog').close()", "Close")
    ),
    uiOutput(ns("nma_error_banner")),
    build_review_file_tools(ns),
    uiOutput(ns("walk_step")),
    do.call(tabsetPanel, c(list(type = "hidden", id = ns("view"),
      tabPanel("table", uiOutput(ns("queue")), uiOutput(ns("signals")))),
      lapply(1:7, function(d) tabPanel(paste0("d", d), build_overview_ui(id, d)))
    )),
    tags$button(type = "button", class = "review-link shortcut-help", "Keyboard shortcuts")
  )
}

# The one mapping from a judgement to its colour family. The families' colours live in
# robmen.css / judgement_choice.css (--no-bg, --mod-bg, --some-bg, --major-bg, --na-bg and
# their -fg) and must equal .NMV_PALETTES$pastel; www/staged_common.js (TONE_OF) repeats the
# names. test-judgement-colours.R keeps the three in step.
JUDGEMENT_TONES <- c(
  "No concerns" = "no", "Some concerns" = "some", "Major concerns" = "major",
  "Not assessed" = "na",
  "High" = "no", "Moderate" = "mod", "Low" = "some", "Very low" = "major")

get_rating_style <- function(value) {
  pal <- .NMV_PALETTES$pastel
  bg <- c(pal$cinema, pal$conf)
  fg <- c(pal$cinema_txt, pal$conf_txt)
  if (!value %in% names(bg)) value <- "Not assessed"
  sprintf("background:%s;color:%s", bg[value], fg[value])
}

get_rating_tone <- function(value) {
  style <- get_rating_style(value)
  paste0("--tone:", sub("^background:([^;]+);.*$", "\\1", style), ";", style)
}

build_cell_button <- function(ns, i, d, ..., class = NULL) {
  tags$button(type = "button", class = class, 'data-row' = i, 'data-domain' = d,
    onclick = sprintf("Shiny.setInputValue('%s',[%d,%d],{priority:'event'})", ns("open"), i, d),
    ...)
}

filter_comparisons <- function(confidence, changed, filter) {
  switch(filter,
    "All" = seq_along(confidence),
    "Changed by you" = which(changed),
    "Very low or Low" = which(confidence %in% c("Very low", "Low"))
  )
}

sort_comparisons <- function(indices, confidence, sorted) {
  if (!sorted) return(indices)
  indices[order(match(confidence[indices], get_choices(7)))]
}

review_filters <- c("All", "Changed by you", "Very low or Low")

# Flags for the marks that are actually drawn: a changed cell shows the pencil, not the dot.
get_mark_flags <- function(value, automatic, open = NULL) {
  changed <- value != automatic
  open <- if (is.null(open)) rep(FALSE, length(value)) else open
  list(has_changed = any(changed), has_open = any(!changed & open))
}

build_legend <- function(has_changed, has_open) {
  parts <- c(if (has_changed) "✎ changed by you", if (has_open) "● needs your judgement")
  if (length(parts)) p(paste(parts, collapse = " · "))
}

build_open_mark <- function() {
  span(class = "open-mark", role = "img", 'aria-label' = "Needs your judgement", "●")
}

build_signals <- function(ns, rows, evidence, filter = "All", sorted = FALSE, open = NULL,
                          pending = FALSE, can_accept = TRUE) {
  changed <- vapply(seq_len(nrow(rows)), function(i) {
    any(unlist(rows[i, review_cols]) != evidence[[i]]$auto)
  }, logical(1))
  if (nrow(rows) <= 10) filter <- "All"
  indices <- filter_comparisons(rows$confidence, changed, filter)
  indices <- sort_comparisons(indices, rows$confidence, sorted)
  headers <- lapply(1:6, function(d) tags$th(build_cell_button(ns, 0, d, review_names[d])))
  confidence_head <- build_cell_button(ns, 0, 7, "Confidence", class = "review-link header-action")
  body <- lapply(indices, function(i) {
    label <- tags$th(scope = "row", title = rows$comparison[i], rows$comparison[i])
    tags$tr(label, lapply(1:7, function(d) {
      if (d == 2 && pending) {
        return(tags$td(build_cell_button(ns, i, d, "Calculating...", class = "signal rating",
                                         style = get_rating_style("Not assessed"))))
      }
      value <- rows[[review_cols[d]]][i]
      if (d == 7 && !nzchar(value)) value <- rows$suggested_confidence[i]
      tip <- ns(paste("tip", i, d, sep = "-"))
      tags$td(
        build_cell_button(ns, i, d, value, class = "signal rating",
          style = get_rating_style(value),
          'aria-describedby' = tip,
          if (value != evidence[[i]]$auto[d]) span(class = "changed", "✎")
          else if (isTRUE(open[i, d])) build_open_mark()),
        span(id = tip, class = "signal-tip", role = "tooltip", evidence[[i]]$text[d])
      )
    }))
  })
  shown <- do.call(rbind, lapply(indices, function(i) {
    value <- unlist(rows[i, review_cols])
    if (!nzchar(value[7])) value[7] <- rows$suggested_confidence[i]
    data.frame(value, automatic = evidence[[i]]$auto, open = if (is.null(open)) FALSE else open[i, ] %in% TRUE)
  }))
  flags <- if (is.null(shown)) get_mark_flags(character(), character()) else
    get_mark_flags(shown$value, shown$automatic, shown$open)
  tagList(
    h3("Confidence in each comparison"),
    if (nrow(rows) > 10) div(class = "review-filters",
      tags$label("Show ", tags$select('data-filter' = ns("filter"),
        lapply(review_filters, function(x) tags$option(selected = if (filter == x) NA, x))
      )),
      if (filter != "All")
        tags$button(type = "button", 'aria-label' = "Clear filter", filter, "×")
    ),
    div(class = "signal-scroll",
      tags$table(class = "signals",
        tags$thead(tags$tr(tags$th("Comparison"), headers,
          tags$th('aria-sort' = if (sorted) "descending" else "none",
            confidence_head,
            tags$button(type = "button", 'data-sort' = ns("sort"),
                        'aria-label' = "Sort by confidence", if (sorted) "↓" else "↕"),
            tags$button(type = "button", class = "review-link accept-suggestions",
              disabled = if (!can_accept) NA,
              onclick = sprintf("Shiny.setInputValue('%s',true,{priority:'event'})", ns("accept_all")),
              "Accept all suggested")))),
        tags$tbody(body)),
      if (!length(indices)) p("No comparisons match this filter.")
    ),
    build_legend(flags$has_changed, flags$has_open),
    p("CINeMA (Nikolakopoulou et al. 2020) · ROB-MEN (Chiocchia et al. 2021)")
  )
}

confidence_candidates <- function(review, rows, algorithm) {
  suggestion <- rows$suggested_confidence
  # A recheck still belongs to the reviewer who made the original decision.
  eligible <- suggestion %in% get_choices(7) &
    !rows$comparison %in% get_domain_records(review, 7)$key &
    (rows$confidence %in% c("", NA_character_) | rows$confidence == suggestion) &
    (is.na(rows$downgrade_reason) | !nzchar(trimws(rows$downgrade_reason)))
  context <- apply(rows[, review_cols[1:6], drop = FALSE], 1, paste, collapse = "/")
  data.frame(key = rows$comparison, suggestion = suggestion,
             basis = build_domain_basis(suggestion, paste(context, algorithm)))[eligible, ]
}

accept_suggestions <- function(review, log, candidates, time) {
  for (index in seq_len(nrow(candidates))) {
    suggestion <- candidates$suggestion[index]
    review <- confirm_domain_row(review, 7, candidates$key[index], suggestion, suggestion,
                                 candidates$basis[index], "", time)$review
  }
  if (nrow(candidates)) {
    log <- rbind(log, data.frame(
      time = time, comparison = candidates$key, item = "Confidence",
      automatic = candidates$suggestion, final = candidates$suggestion,
      reason = "", action = "Accepted suggestion"))
  }
  list(review = review, log = log)
}

# Module C debounces synchronisation. A previous run may already have ratings.
REPORTING_NOTICE_MIN_SECONDS <- 2

reporting_pending <- function(ratings, expected) {
  !identical(ratings$comparison, expected$comparison) ||
    !identical(ratings$robmen_rating, expected$robmen_rating)
}

signal_server <- function(input, output, session, review, results, algorithm, decision_log,
                          evidence, filter, sorted, open_by_domain, pending, is_queue_done) {
  candidates <- reactive(confidence_candidates(review(), results()$merged, algorithm()))
  output$signals <- renderUI({
    rows <- results()$merged
    if (!is_queue_done()) return(build_signals_waiting())
    open <- get_open_marks(rows$comparison, open_by_domain())
    build_signals(session$ns, rows, evidence(), filter(), sorted(), open, pending(),
                  !pending() && nrow(candidates()) > 0)
  })
  # Every ROB-MEN edit is pending for one short debounce; only a real calculation
  # (as after Run) deserves a notice.
  pending_since <- NULL
  observe({
    calculating <- pending()
    if (calculating && is.null(pending_since)) pending_since <<- Sys.time()
    if (!calculating && !is.null(pending_since)) {
      waited <- as.numeric(difftime(Sys.time(), pending_since, units = "secs"))
      if (waited >= REPORTING_NOTICE_MIN_SECONDS) showNotification("Reporting bias results are ready.")
      pending_since <<- NULL
    }
  })

  proposed <- reactiveVal(NULL)
  observeEvent(input$accept_all, {
    req(!pending(), nrow(candidates()) > 0)
    proposed(candidates())
    count <- nrow(proposed())
    showModal(modalDialog(
      title = "Accept suggested confidence?",
      sprintf("This will confirm %s across all comparisons.", pluralise(count, "row")),
      footer = tagList(actionButton(session$ns("cancel_all"), "Cancel"),
                       actionButton(session$ns("confirm_all"), "Confirm", class = "btn-primary"))))
  })
  observeEvent(input$cancel_all, {
    proposed(NULL)
    removeModal()
  }, ignoreInit = TRUE)
  observeEvent(input$confirm_all, {
    snapshot <- req(proposed())
    proposed(NULL)
    removeModal()
    if (pending() || !identical(snapshot, candidates())) {
      showNotification("Suggestions changed. Check them before confirming.", type = "warning")
      return()
    }
    accepted <- accept_suggestions(review(), decision_log(), snapshot, robmen_now())
    review(accepted$review)
    decision_log(accepted$log)
  }, ignoreInit = TRUE)
}
