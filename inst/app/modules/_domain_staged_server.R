# =============================================================================
# Staged review of the other CINeMA domains: server side
# =============================================================================
# Purpose: send each staged screen (domains 1, 3-6 and Confidence) its rows,
#          take the rule and row confirmations from the right panel, and show
#          the evidence of the selected row. Only rows that changed are sent
#          again, and the cell HTML of a row is built again only when its
#          evidence changed.
# Inputs:  `ctx`, a list of Module B reactives and helpers (see the call in
#          module_B_cinema.R); the browser events domain_rule, domain_confirm
#          and domain_select.
# Outputs: the "domainStaged" / "domainStagedReject" messages, the evidence
#          outputs, and a summaries reactive for the queue and the tabs.
# Depends: _domain_staged.R, _domain_staged_ui.R, _domain_staged_file.R,
#          _review.R, _evidence.R, _robmen_staged_server.R (robmen_now,
#          log_staged).

DOMAIN_COLUMNS <- list(
  `1` = c("Contribution by risk of bias", "Without high risk of bias vs all studies"), `3` = "Contribution by indirectness",
  `4` = c("Estimate (95% CI)", "95% CI and δ"), `5` = c("Estimate (95% CI)", "CI, PI and δ"),
  `6` = c("Incoherence test", "Network, direct and indirect"), `7` = "Concerns in the six domains")

describe_concerns <- function(row) {
  values <- unlist(row[review_cols[1:6]])
  has_concern <- values %in% c("Some concerns", "Major concerns")
  if (!any(has_concern)) return("No concerns in any domain")
  short <- sub(" concerns$", "", values[has_concern])
  paste(sprintf("%s (%s)", review_names[1:6][has_concern], short), collapse = " · ")
}

# What the extra columns of one row are drawn from; equal inputs give equal HTML.
get_cell_input <- function(d, e, row) {
  switch(as.character(d),
    "1" = list(shares = e$rob, unrated = e$unrated, compare = e$rob_compare), "3" = list(shares = e$indir, unrated = e$indir_unrated),
    "4" = e[c("estimate", "point", "ci", "threshold")],
    "5" = e[c("estimate", "point", "ci", "threshold", "pi_bounds")],
    "6" = list(text = e$incoherence, compare = e$split_compare), "7" = describe_concerns(row))
}

# One HTML string per extra column; plain text is escaped here because the
# browser inserts the cells as they are.
build_domain_cells <- function(d, input) {
  html <- function(tag) if (is.null(tag)) "" else as.character(tag)
  text <- function(value) as.character(htmltools::htmlEscape(value %||% ""))
  switch(as.character(d),
    "1" = c(html(build_shares(input$shares, input$unrated)), html(build_compare_chart(input$compare, FALSE))),
    "3" = html(build_shares(input$shares, input$unrated)),
    "4" = c(text(input$estimate), html(build_interval_chart(input, FALSE))),
    "5" = c(text(input$estimate), html(build_interval_chart(input, TRUE))),
    "6" = c(text(input$text), html(build_compare_chart(input$compare, FALSE))), "7" = text(input))
}

# What the bulk button needs: whether the domain has one, how many rows it would confirm, and
# how many open rows need a human decision.
get_bulk_summary <- function(review, domain, rows) {
  ready <- nrow(get_bulk_candidates(review, domain, rows))
  status <- get_domain_status(review, domain, rows$comparison, rows$basis)
  list(is_available = domain %in% BULK_DOMAINS, n_ready = ready,
       n_manual = sum(!status %in% ROBMEN_DONE) - ready)
}

domain_staged_server <- function(input, output, session, ctx) {
  review <- reactiveVal(new_domain_review())
  selected <- reactiveValues()
  # Per domain: the cells built so far and the rows last sent, by comparison.
  cell_cache <- new.env()
  sent_rows <- new.env()

  rule_label <- function(d) {
    value <- ctx$rule_value(d)$value
    # The name without its bracketed hint: "Average", not "Average (contribution-weighted mean)".
    sub(" \\(.*$", "", names(d1_rule_choices)[match(value, d1_rule_choices)] %|na|% value)
  }

  # Everything a confirmation rests on besides the suggestion itself.
  get_context <- function(d, merged) {
    if (d %in% RULE_DOMAINS) {
      rule <- ctx$rule_value(d)
      return(rep(paste("rule", rule$value, rule$threshold %|na|% ""), nrow(merged)))
    }
    if (d %in% 4:6) return(rep(paste("delta", ctx$delta()), nrow(merged)))
    domain_values <- apply(merged[, review_cols[1:6], drop = FALSE], 1, paste, collapse = "/")
    paste(domain_values, ctx$algorithm())
  }

  # The judgement part of the rows, without any HTML; status and counts use it.
  domain_values <- lapply(stats::setNames(STAGED_DOMAINS, STAGED_DOMAINS), function(d) {
    reactive({
      merged <- ctx$merged()
      suggestion <- ctx$automatic(d)
      value <- if (d == 7) merged$confidence else merged[[review_cols[d]]]
      data.frame(comparison = merged$comparison, suggestion = suggestion,
                 value = ifelse(nzchar(value), value, suggestion),
                 basis = build_domain_basis(suggestion, get_context(d, merged)),
                 stringsAsFactors = FALSE)
    })
  })
  get_values <- function(d) domain_values[[as.character(d)]]()

  get_cells <- function(d, merged, evidence) {
    name <- as.character(d)
    cache <- cell_cache[[name]] %||% list()
    axis <- if (d %in% 4:5) get_shared_axis(evidence)
    cells <- lapply(seq_len(nrow(merged)), function(i) {
      key <- merged$comparison[i]
      cell_input <- get_cell_input(d, evidence[[i]], merged[i, ])
      if (!is.null(axis)) cell_input$axis <- axis
      hit <- cache[[key]]
      if (!is.null(hit) && identical(hit$input, cell_input)) return(hit$html)
      html <- build_domain_cells(d, cell_input)
      cache[[key]] <<- list(input = cell_input, html = html)
      html
    })
    cell_cache[[name]] <- cache
    cells
  }

  summaries <- reactive({
    state <- review()
    lapply(stats::setNames(STAGED_DOMAINS, STAGED_DOMAINS), function(d) {
      rows <- get_values(d)
      status <- get_domain_status(state, d, rows$comparison, rows$basis)
      rule <- ctx$rule_value(d)
      summary <- summarise_domain(status, is_rule_pending(state, d, rule$value, rule$threshold))
      c(summary, list(open_labels = rows$comparison[!status %in% ROBMEN_DONE]))
    })
  })

  send_json <- function(type, payload) {
    json <- jsonlite::toJSON(payload, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
    session$sendCustomMessage(type, structure(json, class = "json"))
  }

  # Rows equal to the ones the browser already has are left out; the browser
  # keeps those and uses `keys` for the order.
  pick_changed_rows <- function(domain, rows) {
    name <- as.character(domain)
    before <- sent_rows[[name]]
    keys <- vapply(rows, function(row) row$key, character(1))
    sent_rows[[name]] <- stats::setNames(rows, keys)
    if (is.null(before)) return(list(rows = rows, keys = keys, is_partial = FALSE))
    is_changed <- vapply(rows, function(row) !identical(before[[row$key]], row), logical(1))
    list(rows = rows[is_changed], keys = keys, is_partial = TRUE)
  }

  for (d in STAGED_DOMAINS) local({
    domain <- d
    observe({
      merged <- ctx$merged()
      values <- get_values(domain)
      values$explain <- vapply(ctx$evidence(), function(e) e$text[domain], character(1))
      values$cells <- I(get_cells(domain, merged, ctx$evidence()))
      state <- review()
      summary <- summaries()[[as.character(domain)]]
      next_domain <- tryCatch(ctx$next_domain(domain), error = function(e) NULL)
      payload <- list(
        id = session$ns(paste0("staged_d", domain)), ns = session$ns(""), domain = domain,
        title = review_names[domain], columns = I(DOMAIN_COLUMNS[[as.character(domain)]]),
        rule = list(has_rule = domain %in% RULE_DOMAINS,
                    is_confirmed = !summary$is_rule_pending,
                    label = if (domain %in% RULE_DOMAINS) rule_label(domain) else ""),
        progress = summary[c("n", "done", "left", "is_done")], next_domain = next_domain,
        bulk = get_bulk_summary(state, domain, values))
      head <- sent_rows[[paste0("head_", domain)]]
      rows <- pick_changed_rows(domain, build_domain_rows(domain, values, state))
      is_same <- identical(head, payload) && rows$is_partial && !length(rows$rows)
      if (is_same) return()
      sent_rows[[paste0("head_", domain)]] <- payload
      send_json("domainStaged", c(payload, list(rows = rows$rows, keys = I(rows$keys),
                                                is_partial = rows$is_partial)))
    })

    # The panel is drawn again only when what it shows changed.
    panel <- reactiveVal(NULL)
    observe({
      key <- req(selected[[as.character(domain)]])
      merged <- ctx$merged()
      i <- match(key, merged$comparison)
      req(!is.na(i))
      shown <- list(e = ctx$evidence()[[i]], row = merged[i, ], extra = ctx$extra(domain, i),
                    algorithm = ctx$algorithm())
      if (!identical(isolate(panel()), shown)) panel(shown)
    })
    output[[paste0("staged_evidence_d", domain)]] <- renderUI({
      shown <- req(panel())
      build_evidence(shown$e, domain, shown$row, shown$extra, shown$algorithm)
    })
    # The box is shown by domain_staged.js, which Shiny does not notice.
    outputOptions(output, paste0("staged_evidence_d", domain), suspendWhenHidden = FALSE)
  })

  # Every refused confirmation gives the browser its Confirm button back.
  reject <- function(domain, message) {
    send_json("domainStagedReject", list(id = session$ns(paste0("staged_d", domain))))
    if (!is.null(message)) showNotification(message, type = "error")
  }

  observeEvent(input$domain_select, {
    event <- input$domain_select
    domain <- as.integer(event$domain)
    req(domain %in% STAGED_DOMAINS)
    selected[[as.character(domain)]] <- as_text(event$key)
  })

  observeEvent(input$domain_rule, {
    domain <- as.integer(input$domain_rule$domain)
    req(domain %in% RULE_DOMAINS)
    rule <- ctx$rule_value(domain)
    review(confirm_domain_rule(review(), domain, rule$value, rule$threshold, robmen_now()))
  })

  observeEvent(input$domain_confirm, {
    event <- input$domain_confirm
    domain <- as.integer(event$domain)
    req(domain %in% STAGED_DOMAINS)
    rows <- get_values(domain)
    i <- match(as_text(event$key), rows$comparison)
    if (is.na(i)) return(reject(domain, "This comparison is not in the current data."))
    rule <- ctx$rule_value(domain)
    if (is_rule_pending(review(), domain, rule$value, rule$threshold)) {
      return(reject(domain, "Confirm the rule first."))
    }
    reason <- as_text(event$reason) %|na|% ""
    result <- confirm_domain_row(review(), domain, rows$comparison[i], event$value,
                                 rows$suggestion[i], rows$basis[i], reason, robmen_now())
    if (!is.null(result$error)) return(reject(domain, result$error))
    saved <- get_domain_record(result$review, domain, rows$comparison[i])
    ctx$set_override(domain, rows$comparison[i], rows$suggestion[i], saved$value, saved$reason)
    # The row goes out again even if it looks the same, so the browser moves on.
    sent <- sent_rows[[as.character(domain)]]
    if (!is.null(sent)) sent[[rows$comparison[i]]] <- NULL
    sent_rows[[as.character(domain)]] <- sent
    review(result$review)
    item <- if (domain == 7) "Confidence" else paste0("D", domain, ": ", review_names[domain])
    log_staged(ctx$decision_log, saved$key, item, rows$suggestion[i], saved$value,
               saved$reason, saved$status)
  })

  observeEvent(input$domain_accept_all, {
    domain <- as.integer(input$domain_accept_all$domain)
    req(domain %in% BULK_DOMAINS)
    rule <- ctx$rule_value(domain)
    if (is_rule_pending(review(), domain, rule$value, rule$threshold)) {
      return(reject(domain, "Confirm the rule first."))
    }
    rows <- get_values(domain)
    result <- accept_domain_suggestions(review(), domain, rows, robmen_now())
    accepted <- result$accepted
    if (!nrow(accepted)) return(reject(domain, NULL))
    sent <- sent_rows[[as.character(domain)]]
    item <- paste0("D", domain, ": ", review_names[domain])
    for (i in seq_len(nrow(accepted))) {
      ctx$set_override(domain, accepted$comparison[i], accepted$suggestion[i],
                       accepted$suggestion[i], "")
      if (!is.null(sent)) sent[[accepted$comparison[i]]] <- NULL
      log_staged(ctx$decision_log, accepted$comparison[i], item, accepted$suggestion[i],
                 accepted$suggestion[i], "", "ok", action = ACCEPT_ACTION)
    }
    sent_rows[[as.character(domain)]] <- sent
    review(result$review)
  })

  file <- domain_review_file_server(input, output, session, ctx, review)

  reset <- function() {
    review(new_domain_review())
    rm(list = ls(sent_rows), envir = sent_rows)
  }
  list(summaries = summaries, review = review, reset = reset, confirm_run = file$confirm_run)
}
