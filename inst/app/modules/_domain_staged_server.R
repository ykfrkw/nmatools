# =============================================================================
# Staged review of the other CINeMA domains: server side
# =============================================================================
# Purpose: send each staged screen (domains 1, 3-6 and Confidence) its rows,
#          take the rule and row confirmations from the right panel, show the
#          evidence of the selected row, and save / load every domain's
#          judgements (Reporting bias included) as one file.
# Inputs:  `ctx`, a list of Module B reactives and helpers (see the call in
#          module_B_cinema.R); the browser events domain_rule, domain_confirm,
#          domain_select and the review_load file.
# Outputs: the "domainStaged" message, output$review_save, the evidence
#          outputs, and a summaries reactive for the queue and the tabs.
# Depends: _domain_staged.R, _domain_staged_ui.R, _review.R, _evidence.R,
#          _review_file.R, _robmen_staged_server.R (robmen_now, log_staged,
#          show_load_result).

DOMAIN_COLUMNS <- list(
  `1` = "Contribution by risk of bias", `3` = "Contribution by indirectness",
  `4` = c("Estimate (95% CI)", "95% CI and δ"), `5` = c("Estimate (95% CI)", "CI, PI and δ"),
  `6` = "Incoherence test", `7` = "Concerns in domains 1–6")

describe_concerns <- function(row) {
  values <- unlist(row[review_cols[1:6]])
  has_concern <- values %in% c("Some concerns", "Major concerns")
  if (!any(has_concern)) return("No concerns in any domain")
  short <- sub(" concerns$", "", values[has_concern])
  paste(sprintf("%s (%s)", review_names[1:6][has_concern], short), collapse = " · ")
}

# One HTML string per extra column; plain text is escaped here because the
# browser inserts the cells as they are.
build_domain_cells <- function(d, e, row) {
  html <- function(tag) if (is.null(tag)) "" else as.character(tag)
  text <- function(value) as.character(htmltools::htmlEscape(value %||% ""))
  switch(as.character(d),
    "1" = html(build_shares(e$rob)),
    "3" = html(build_shares(e$indir)),
    "4" = c(text(e$estimate), html(build_interval_chart(e, FALSE))),
    "5" = c(text(e$estimate), html(build_interval_chart(e, TRUE))),
    "6" = text(e$incoherence),
    "7" = text(describe_concerns(row)))
}

domain_staged_server <- function(input, output, session, ctx) {
  review <- reactiveVal(new_domain_review())
  selected <- reactiveValues()

  rule_label <- function(d) {
    value <- ctx$rule_value(d)$value
    names(d1_rule_choices)[match(value, d1_rule_choices)] %|na|% value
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

  domain_rows <- function(d) {
    merged <- ctx$merged()
    evidence <- ctx$evidence()
    suggestion <- ctx$automatic(d)
    value <- if (d == 7) merged$confidence else merged[[review_cols[d]]]
    data.frame(comparison = merged$comparison, suggestion = suggestion,
               value = ifelse(nzchar(value), value, suggestion),
               basis = build_domain_basis(suggestion, get_context(d, merged)),
               explain = vapply(evidence, function(e) e$text[d], character(1)),
               cells = I(lapply(seq_len(nrow(merged)), function(i) {
                 build_domain_cells(d, evidence[[i]], merged[i, ])
               })), stringsAsFactors = FALSE)
  }

  summaries <- reactive({
    state <- review()
    lapply(stats::setNames(STAGED_DOMAINS, STAGED_DOMAINS), function(d) {
      rows <- domain_rows(d)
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

  for (d in STAGED_DOMAINS) local({
    domain <- d
    observe({
      rows <- domain_rows(domain)
      state <- review()
      summary <- summaries()[[as.character(domain)]]
      next_domain <- tryCatch(ctx$next_domain(domain), error = function(e) NULL)
      send_json("domainStaged", list(
        id = session$ns(paste0("staged_d", domain)), ns = session$ns(""), domain = domain,
        title = review_names[domain], columns = I(DOMAIN_COLUMNS[[as.character(domain)]]),
        rule = list(has_rule = domain %in% RULE_DOMAINS,
                    is_confirmed = !summary$is_rule_pending,
                    label = if (domain %in% RULE_DOMAINS) rule_label(domain) else ""),
        progress = summary[c("n", "done", "left", "is_done")],
        rows = build_domain_rows(domain, rows, state), next_domain = next_domain))
    })
    output[[paste0("staged_evidence_d", domain)]] <- renderUI({
      key <- req(selected[[as.character(domain)]])
      merged <- ctx$merged()
      i <- match(key, merged$comparison)
      req(!is.na(i))
      build_evidence(ctx$evidence()[[i]], domain, merged[i, ], ctx$extra(domain, i),
                     ctx$algorithm())
    })
    # The box is shown by domain_staged.js, which Shiny does not notice; only the
    # selected row is ever calculated, so keeping it live costs little.
    outputOptions(output, paste0("staged_evidence_d", domain), suspendWhenHidden = FALSE)
  })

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
    rows <- domain_rows(domain)
    i <- match(as_text(event$key), rows$comparison)
    req(!is.na(i))
    if (is_rule_pending(review(), domain, ctx$rule_value(domain)$value,
                        ctx$rule_value(domain)$threshold)) {
      return(showNotification("Confirm the rule first.", type = "error"))
    }
    reason <- as_text(event$reason) %|na|% ""
    result <- confirm_domain_row(review(), domain, rows$comparison[i], event$value,
                                 rows$suggestion[i], rows$basis[i], reason, robmen_now())
    if (!is.null(result$error)) return(showNotification(result$error, type = "error"))
    saved <- get_domain_record(result$review, domain, rows$comparison[i])
    ctx$set_override(domain, rows$comparison[i], rows$suggestion[i], saved$value, saved$reason)
    review(result$review)
    item <- if (domain == 7) "Confidence" else paste0("D", domain, ": ", review_names[domain])
    log_staged(ctx$decision_log, saved$key, item, rows$suggestion[i], saved$value,
               saved$reason, saved$status)
  })

  output$review_save <- downloadHandler(
    filename = function() paste0("nmatools-review-", format(Sys.Date()), ".json"),
    content = function(file) {
      domains <- domain_review_to_list(review())
      reporting <- tryCatch(ctx$robmen_file()$to_list(), error = function(e) NULL)
      if (!is.null(reporting)) domains$reporting_bias <- reporting
      json <- write_review_json(domains, ctx$treatments(), robmen_now())
      writeLines(json, file, useBytes = TRUE)
    },
    contentType = "application/json")

  restore_rules <- function(state) {
    rule_1 <- state$rules[["1"]]
    if (isTRUE(rule_1$is_confirmed) && nzchar(rule_1$value)) {
      updateSelectInput(session, "d1_judgement", selected = rule_1$value)
      if (!is.na(rule_1$threshold)) updateNumericInput(session, "sens_inf_thresh",
                                                       value = rule_1$threshold)
    }
    rule_3 <- state$rules[["3"]]
    if (isTRUE(rule_3$is_confirmed) && nzchar(rule_3$value)) {
      updateSelectInput(session, "d3_agg_rule", selected = rule_3$value)
    }
  }

  # A hand-edited file can hold anything, so nothing in it may stop the session.
  observeEvent(input$review_load, {
    restored <- tryCatch({
      text <- paste(readLines(input$review_load$datapath, warn = FALSE, encoding = "UTF-8"),
                    collapse = "\n")
      parsed <- read_review_json(text)
      if (!is.null(parsed$error)) stop(parsed$error)
      domains <- parsed$file$domains
      if (!is_object(domains)) stop(REVIEW_FILE_UNREADABLE)
      reporting <- ctx$robmen_file()$load(domains$reporting_bias)
      if (!is.null(reporting$error)) stop(reporting$error)
      result <- restore_domain_review(domains, ctx$merged()$comparison)
      if (!is.null(result$error)) stop(result$error)
      result$skipped <- rbind(reporting$skipped, result$skipped)
      result
    }, error = function(e) list(error = conditionMessage(e)))
    if (!is.null(restored$error)) {
      message <- if (restored$error %in% REVIEW_FILE_ERRORS) restored$error
                 else REVIEW_FILE_UNREADABLE
      return(showNotification(message, type = "error", duration = 8))
    }
    ctx$clear_overrides(STAGED_DOMAINS)
    records <- restored$review$records
    for (i in seq_len(nrow(records))) {
      domain <- as.integer(records$domain[i])
      automatic <- ctx$automatic(domain)[match(records$key[i], ctx$merged()$comparison)]
      ctx$set_override(domain, records$key[i], automatic, records$value[i], records$reason[i])
    }
    restore_rules(restored$review)
    review(restored$review)
    show_load_result(restored$skipped)
  })

  list(summaries = summaries, reset = function() review(new_domain_review()),
       review = review)
}
