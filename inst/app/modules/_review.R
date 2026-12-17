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

explain_judgement <- function(domain, high = NA_real_, biased = NA_real_, crossings = 0,
                              extra = NA_real_, common = FALSE, path = "", p = NA_real_,
                              levels = 0) {
  switch(as.integer(domain),
    if (is.na(high)) "No contribution data are available for Domain 1." else
      sprintf("Studies at high risk of bias contribute %.1f%% of this estimate.", high),
    if (is.na(biased)) "No biased contribution estimate is available for Domain 2." else
      sprintf("Evidence with suspected reporting bias contributes %.1f%%.", biased),
    if (is.na(high)) "No indirectness data are available for Domain 3." else
      sprintf("Studies with high indirectness contribute %.1f%% of this estimate.", high),
    sprintf("The 95%% confidence interval crosses %d clinical %s.", crossings,
            if (crossings == 1) "boundary" else "boundaries"),
    if (common) "The common-effect model assumes zero heterogeneity (τ² = 0)." else
      if (is.na(extra)) sprintf("Without a prediction interval, the CI crosses %d boundaries.",
                                crossings) else
      sprintf("The prediction interval crosses %d additional clinical %s.", extra,
              if (extra == 1) "boundary" else "boundaries"),
    if (is.na(p)) "No test is available to rule out incoherence in Domain 6." else
      sprintf("The %s gives p = %.3g.", path, p),
    sprintf("Confidence falls %d %s from High after accounting for concerns.",
            levels, if (levels == 1) "level" else "levels")
  )
}

build_review_ui <- function(id) {
  ns <- NS(id)
  div(class = "review", id = ns("review"), 'data-undo' = ns("undo"),
    tags$dialog(class = "shortcut-list", 'aria-label' = "Keyboard shortcuts",
      h3("Keyboard shortcuts"),
      p("Table · Arrow keys to move, Enter to open"),
      p("Detail · 1–3 to select a judgement, 1–4 for confidence"),
      p("Enter to confirm, Ctrl or Cmd + Enter while editing the reason"),
      p("← → Previous or next domain · ↑ ↓ Previous or next comparison"),
      p("Esc to return to the table · ? for shortcuts"),
      tags$form(method = "dialog", tags$button(class = "review-link", "Close"))
    ),
    div(class = "review-notice", role = "status", hidden = NA, "Saved ·",
        tags$button(type = "button", class = "review-link", "Undo")),
    uiOutput(ns("nma_error_banner")),
    uiOutput(ns("walk_step")),
    do.call(tabsetPanel, c(list(type = "hidden", id = ns("view"),
      tabPanel("table", uiOutput(ns("queue")), uiOutput(ns("signals"))),
      tabPanel("detail", uiOutput(ns("detail")))),
      lapply(1:6, function(d) {
        tabPanel(paste0("d", d), build_overview_ui(id, d, if (d == 2) {
          moduleC_conditions_ui(ROBMEN_MODULE_ID)
        }))
      })
    )),
    tags$button(type = "button", class = "review-link shortcut-help", "Keyboard shortcuts")
  )
}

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
                          n_unconfirmed = 0L) {
  changed <- vapply(seq_len(nrow(rows)), function(i) {
    any(unlist(rows[i, review_cols]) != evidence[[i]]$auto)
  }, logical(1))
  if (nrow(rows) <= 10) filter <- "All"
  indices <- filter_comparisons(rows$confidence, changed, filter)
  indices <- sort_comparisons(indices, rows$confidence, sorted)
  headers <- lapply(1:6, function(d) tags$th(build_cell_button(ns, 0, d, review_names[d])))
  body <- lapply(indices, function(i) {
    label <- tags$th(scope = "row", title = rows$comparison[i], rows$comparison[i])
    tags$tr(label, lapply(1:7, function(d) {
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
            tags$button(type = "button", 'data-sort' = ns("sort"),
                        "Confidence", if (sorted) "↓" else "↕"),
            if (n_unconfirmed > 0) tags$button(type = "button", class = "review-link header-action",
              onclick = sprintf("Shiny.setInputValue('%s',true,{priority:'event'})",
                                ns("accept_all")), "Accept all suggested")))),
        tags$tbody(body)),
      if (!length(indices)) p("No comparisons match this filter.")
    ),
    build_legend(flags$has_changed, flags$has_open),
    p("CINeMA (Nikolakopoulou et al. 2020) · ROB-MEN (Chiocchia et al. 2021)")
  )
}

build_detail <- function(ns, row, i, d, evidence) {
  auto <- evidence$auto[d]
  selected <- row[[review_cols[d]]]
  choices <- get_choices(d)
  doi <- if (d == 2) "10.1186/s12916-021-02166-3" else "10.1371/journal.pmed.1003082"
  div(class = "review-layout",
    div(
      tags$nav(class = "review-path", 'aria-label' = "Breadcrumb",
        tags$button(type = "button", class = "review-link", 'data-back' = ns("back"), "Review"),
        "/", row$comparison, "/", review_names[d]),
      div(class = "review-strip", lapply(1:7, function(j) {
        value <- row[[review_cols[j]]]
        build_cell_button(ns, i, j, span(style = get_rating_style(value)), review_names[j],
                          'aria-current' = if (d == j) "true", title = value)
      })),
      div(class = "review-panel", "Suggested",
          div(span(class = "rating", style = get_rating_style(auto), auto)), evidence$text[d]),
      h3("Your judgement"),
      div(class = "judgement", 'data-auto' = auto, 'data-confirm' = ns("confirm"),
        'data-row' = i, 'data-domain' = d,
        div(class = "choices", lapply(choices, function(x) {
          tags$button(type = "button", value = x, x, 'data-style' = get_rating_style(x),
                      style = get_rating_tone(x),
                      'aria-pressed' = if (x == selected) "true" else "false")
        })),
        tags$button(type = "button", class = "review-link reset-rating",
                    'data-style' = get_rating_style(auto), "Reset to suggested"),
        tags$label("Reason", span(hidden = if (auto == selected) NA, " · Required"),
                   tags$textarea(rows = 3, 'aria-describedby' = ns("example"),
                                 row[[review_reasons[d]]])),
        div(role = "alert", hidden = NA, "Reason required to apply this change"),
        div(id = ns("example"), class = "reason-example",
            "e.g. Both high-risk studies used blinded outcome assessors."),
        tags$button(type = "button", class = "apply-rating", "Confirm")
      )
    ),
    tags$aside(class = "review-panel",
      uiOutput(ns("panel"), class = "evidence-panel"),
      div(class = "loading-evidence", role = "status", "Loading evidence…"),
      tags$a("How this rule works", href = paste0("https://doi.org/", doi),
             target = "_blank", rel = "noopener"))
  )
}
