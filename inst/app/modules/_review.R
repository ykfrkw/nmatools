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
  back <- tags$button(type = "button", class = "review-link", "← Back to table",
                      onclick = sprintf("Shiny.setInputValue('%s',true,{priority:'event'})",
                                        ns("back")))
  overview <- function(d, content) {
    tabPanel(paste0("d", d), back, h2(review_names[d]), content)
  }
  div(class = "review", id = ns("review"), 'data-undo' = ns("undo"),
    tags$button(type = "button", class = "review-link shortcut-help", "Keyboard shortcuts"),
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
    tabsetPanel(type = "hidden", id = ns("view"),
      tabPanel("table", uiOutput(ns("signals"))),
      tabPanel("detail", uiOutput(ns("detail"))),
      overview(1, moduleB_d1_ui(id)), overview(2, moduleB_d2_ui(id)),
      overview(3, moduleB_d3_ui(id)), overview(4, moduleB_d4_ui(id)),
      overview(5, moduleB_d5_ui(id)), overview(6, moduleB_d6_ui(id))
    )
  )
}

get_rating_style <- function(value) {
  pal <- .NMV_PALETTES$pastel
  bg <- c(pal$cinema, pal$conf)
  fg <- c(pal$cinema_txt, pal$conf_txt)
  if (!value %in% names(bg)) value <- "Not assessed"
  sprintf("background:%s;color:%s", bg[value], fg[value])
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

build_signals <- function(ns, rows, evidence, global, filter = "All", sorted = FALSE) {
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
          if (value != evidence[[i]]$auto[d]) span(class = "changed", "✎")),
        span(id = tip, class = "signal-tip", role = "tooltip", evidence[[i]]$text[d])
      )
    }))
  })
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
                        "Confidence (suggested)", if (sorted) "↓" else "↕")))),
        tags$tbody(body)),
      if (!length(indices)) p("No comparisons match this filter.")
    ),
    p("✎ changed by you"),
    p("Global incoherence (design-by-treatment)", global,
      "· CINeMA (Nikolakopoulou et al. 2020) · ROB-MEN (Chiocchia et al. 2021)")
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

get_shares <- function(sc, column) {
  group <- sc[[column]]
  if (!length(group) || all(is.na(group))) return(rep(NA_real_, 3))
  vapply(c("low", "some concerns", "high"), function(x) {
    100 * sum(sc$study_contrib[group %in% x], na.rm = TRUE)
  }, numeric(1))
}

get_evidence <- function(ad, cr, rr, delta, sm, i, studies, cm) {
  t1 <- ad$comps$t1[i]
  t2 <- ad$comps$t2[i]
  sc <- if (!is.null(cm)) study_contrib_per_target(studies, cm, t1, t2)
  rob <- get_shares(sc, "rob")
  indir <- get_shares(sc, "indirectness")
  row <- cr$merged[i, ]
  keys <- c(row$comparison, paste(t2, "vs", t1))
  rb <- if (!is.null(rr)) rr[match(TRUE, rr$comparison %in% keys), , drop = FALSE]
  biased <- if (length(rb$pct_biased_fav_t1)) {
    rb$pct_biased_fav_t1 + rb$pct_biased_fav_t2
  } else NA_real_
  ratio <- sm %in% c("OR", "RR")
  threshold <- if (ratio) log(delta) else delta
  te <- cr$te_df[i, ]
  crossings <- count_zone_crossings(te$lower, te$upper, threshold)
  net <- ad$net
  extra <- NA_real_
  pi_bounds <- NULL
  prediction <- "Not available"
  if (is.matrix(net$lower.predict) && is.matrix(net$upper.predict)) {
    lo <- net$lower.predict[t1, t2]
    hi <- net$upper.predict[t1, t2]
    if (!anyNA(c(lo, hi))) {
      extra <- max(0, count_zone_crossings(lo, hi, threshold) - crossings)
      pi_bounds <- c(lo, hi)
      bounds <- if (ratio) exp(c(lo, hi)) else c(lo, hi)
      prediction <- sprintf("[%.3g, %.3g]", bounds[1], bounds[2])
    }
  }
  levels <- match(row$suggested_confidence, get_choices(7)) - 1L
  list(
    auto = vapply(1:7, function(d) get_automatic(ad, cr$merged, d)[i], character(1)),
    text = c(explain_judgement(1, rob[3]), explain_judgement(2, biased = biased),
             explain_judgement(3, indir[3]), explain_judgement(4, crossings = crossings),
             explain_judgement(5, crossings = crossings, extra = extra,
                               common = ad$model_type == "common"),
             explain_judgement(6, path = ad$d6$d6_path[i], p = ad$d6$d6_p[i]),
             explain_judgement(7, levels = levels)),
    rob = rob, indir = indir, rb = rb, prediction = prediction,
    point = te$TE, ci = c(te$lower, te$upper), pi_bounds = pi_bounds, threshold = threshold,
    estimate = format_te_ci(te$TE, te$lower, te$upper, sm),
    bounds = if (ratio) sort(c(1 / delta, delta)) else c(-delta, delta)
  )
}

build_shares <- function(shares) {
  if (anyNA(shares)) return(p("Contributions unavailable."))
  tagList(
    div(class = "shares", lapply(1:3, function(j) {
      div(style = sprintf("%s;width:%f%%", get_rating_style(get_choices(1)[j]), shares[j]))
    })),
    p(paste(sprintf("%s %.1f%%", c("Low", "Some", "High"), shares), collapse = " · "))
  )
}

# Each reactive calculator owns its cache, so a new fit or rule invalidates both.
cache_comparisons <- function(calculate) {
  cache <- new.env(parent = emptyenv())
  function(i) {
    key <- as.character(i)
    if (!exists(key, cache, inherits = FALSE)) cache[[key]] <- calculate(i)
    cache[[key]]
  }
}

map_interval <- function(point, ci, threshold, prediction = NULL) {
  if (!all(is.finite(c(point, ci, threshold))) || threshold <= 0) return(NULL)
  if (!all(is.finite(prediction))) prediction <- NULL
  cuts <- c(-threshold, threshold)
  limits <- range(point, ci, cuts, prediction)
  position <- function(x) 4 + 92 * (x - limits[1]) / diff(limits)
  map_line <- function(x) {
    list(left = position(x[1]), width = diff(position(x)),
         zones = which(x[1] < c(cuts, Inf) & x[2] > c(-Inf, cuts)))
  }
  list(point = position(point), cuts = position(cuts), ci = map_line(ci),
       prediction = if (length(prediction)) map_line(prediction))
}

build_interval <- function(e, predict) {
  plot <- map_interval(e$point, e$ci, e$threshold, if (predict) e$pi_bounds)
  draw_line <- function(label, line, point = NULL) {
    edges <- c(0, plot$cuts, 100)
    div(class = "interval-row", span(label),
      div(class = "interval-track",
        lapply(1:3, function(i) {
          div(class = if (i %in% line$zones) "zone crossed" else "zone",
              style = sprintf("left:%f%%;width:%f%%", edges[i], diff(edges)[i]))
        }),
        div(class = "interval-line",
            style = sprintf("left:%f%%;width:%f%%", line$left, line$width)),
        if (!is.null(point))
          div(class = "interval-point", style = sprintf("left:%f%%", point))
      )
    )
  }
  tagList(
    h3("Estimate and 95% CI"), p(e$estimate),
    if (predict) tagList(h3("95% prediction interval"), p(e$prediction)),
    if (!is.null(plot)) div(class = "interval-chart", 'aria-hidden' = "true",
      draw_line("CI", plot$ci, plot$point),
      if (!is.null(plot$prediction)) draw_line("PI", plot$prediction)
    ),
    h3("Clinical thresholds"), p(paste(signif(e$bounds, 3), collapse = ", "))
  )
}

build_evidence <- function(e, d, row, extra, algorithm) {
  rb <- e$rb
  switch(d,
    tagList(h3("Contribution by risk of bias"), build_shares(e$rob),
            h3("Without high-risk studies"), extra),
    if (is.null(rb) || is.na(rb$comparison)) p("ROB-MEN unavailable.") else
      tagList(h3("ROB-MEN"), p(rb$comparison), h3("Biased contributions"),
              p(sprintf("%.1f%% vs %.1f%%", rb$pct_biased_fav_t1, rb$pct_biased_fav_t2)),
              p(rb$contribution_eval), h3("Small-study effects"), p(rb$sse_eval),
              p(rb$nmr_effect), h3("Final rating"), p(rb$robmen_rating)),
    tagList(h3("Contribution by indirectness"), build_shares(e$indir)),
    build_interval(e, FALSE),
    build_interval(e, TRUE),
    tagList(h3("Incoherence test"), extra),
    tagList(h3("Confidence calculation"),
      if (algorithm == "standard")
        p("Count 1 level for some concerns and 2 for major concerns.",
          "For domains 4–6 count only the largest downgrade.")
      else p("Count one third for some concerns and one level for major concerns."),
      lapply(1:6, function(j) p(review_names[j], "·", row[[review_cols[j]]])))
  )
}
