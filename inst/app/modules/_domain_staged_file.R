# =============================================================================
# Staged review: one review file for every domain
# =============================================================================
# Purpose: save every domain's judgements (Reporting bias included) to one
#          file, load such a file back only when every part of it can be
#          applied, and ask before a new run clears the judgements (with the
#          choice to save them first or cancel).
# Inputs:  `ctx` (see domain_staged_server), the domain review reactiveVal,
#          and the browser events review_load / the save buttons.
# Outputs: output$review_save, output$review_save_before_run, notifications.
# Depends: _domain_staged.R, _review_file.R, _robmen_staged_server.R
#          (robmen_now, show_load_result, new_skipped).

DOMAIN_LOAD_NEEDS_RUN <- "Run the analysis first, then load the judgements."
DOMAIN_SAVE_NO_REPORTING <- paste(
  "The Reporting bias judgements could not be added to the file;",
  "the other domains were saved.")
DOMAIN_LOAD_OLD_FILE <- paste(
  "This file was saved before the other domains could be saved: Reporting bias was",
  "loaded, and the confirmations of the other domains were cleared.")

domain_review_file_server <- function(input, output, session, ctx, review) {
  # Returns the domains part of a file, with a warning when ROB-MEN is missing.
  collect_domains <- function(state) {
    # Switching back to Average needs no click, so a previous custom rule
    # may still be in the log. Avoid recording a confirmation that never happened.
    for (domain in RULE_DOMAINS) {
      key <- as.character(domain)
      if (identical(ctx$rule_value(domain)$value, DEFAULT_DOMAIN_RULE) &&
          !identical(state$rules[[key]]$value, DEFAULT_DOMAIN_RULE)) {
        state$rules[[key]] <- new_domain_rule()
        state$rules[[key]]$value <- DEFAULT_DOMAIN_RULE
      }
    }
    domains <- domain_review_to_list(state)
    reporting <- tryCatch(ctx$robmen_file()$to_list(), error = function(e) NULL)
    if (is.null(reporting)) {
      showNotification(DOMAIN_SAVE_NO_REPORTING, type = "warning", duration = 8)
    } else {
      domains$reporting_bias <- reporting
    }
    domains
  }

  write_current_review <- function(file) {
    json <- write_review_json(collect_domains(review()), ctx$treatments(), robmen_now())
    writeLines(json, file, useBytes = TRUE)
  }
  output$review_save <- downloadHandler(
    filename = function() paste0("nmatools-review-", format(Sys.Date()), ".json"),
    content = write_current_review,
    contentType = "application/json")
  output$review_save_before_run <- downloadHandler(
    filename = function() paste0("nmatools-review-", format(Sys.Date()), ".json"),
    content = write_current_review,
    contentType = "application/json")

  # Asks before a new run clears the judgements; `proceed` starts the run.
  pending_run <- NULL
  confirm_run <- function(proceed, has_reporting_judgements = FALSE) {
    if (!has_domain_judgements(isolate(review())) && !has_reporting_judgements) {
      return(proceed())
    }
    pending_run <<- proceed
    showModal(modalDialog(title = "Run the analysis again?",
      p("A new run clears your judgements for Within-study bias, Indirectness, Imprecision,",
        "Heterogeneity, Incoherence and Confidence, and the rules you confirmed."),
      p("Reporting bias (ROB-MEN) judgements stay when the data has the same treatments and",
        "comparisons; they are marked to recheck. With different treatments or comparisons",
        "they are cleared too."),
      p("Save the judgements to a file first if you want to load them after the run."),
      footer = tagList(modalButton("Cancel"),
                       downloadButton(session$ns("review_save_before_run"),
                                      "Save judgements first", class = "btn-default"),
                       actionButton(session$ns("run_again"), "Run and clear",
                                    class = "btn-primary")),
      easyClose = TRUE))
  }
  observeEvent(input$run_again, {
    removeModal()
    proceed <- pending_run
    pending_run <<- NULL
    if (is.function(proceed)) proceed()
  })

  restore_rules <- function(state) {
    inputs <- c(`1` = "d1_judgement", `3` = "d3_agg_rule")
    for (key in names(inputs)) {
      rule <- state$rules[[key]]
      if (identical(rule$value, DEFAULT_DOMAIN_RULE) ||
          (isTRUE(rule$is_confirmed) && nzchar(rule$value))) {
        updateSelectInput(session, inputs[[key]], selected = rule$value)
      }
    }
  }

  # Reads and checks every part; nothing is changed here. A hand-edited file
  # can hold anything, so nothing in it may stop the session.
  check_file <- function(path, keys) {
    tryCatch({
      text <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      parsed <- read_review_json(text)
      if (!is.null(parsed$error)) stop(parsed$error)
      domains <- parsed$file$domains
      if (!is_object(domains)) stop(REVIEW_FILE_UNREADABLE)
      reporting <- ctx$robmen_file()$check(domains$reporting_bias)
      if (!is.null(reporting$error)) stop(reporting$error)
      result <- restore_domain_review(domains, keys)
      if (!is.null(result$error)) stop(result$error)
      result$skipped <- rbind(reporting$skipped, result$skipped)
      result$apply_reporting <- reporting$apply
      result$is_old <- !any(review_cols[STAGED_DOMAINS] %in% names(domains))
      result
    }, error = function(e) list(error = conditionMessage(e)))
  }

  observeEvent(input$review_load, {
    keys <- tryCatch(ctx$merged()$comparison, error = function(e) NULL)
    if (!length(keys)) return(showNotification(DOMAIN_LOAD_NEEDS_RUN, type = "error"))
    restored <- check_file(input$review_load$datapath, keys)
    if (!is.null(restored$error)) {
      message <- if (restored$error %in% REVIEW_FILE_ERRORS) restored$error
                 else REVIEW_FILE_UNREADABLE
      return(showNotification(message, type = "error", duration = 8))
    }
    restored$apply_reporting()
    # The rules reach the inputs only after this flush, so each override is
    # written against the suggestion saved with it, not today's suggestion.
    ctx$clear_overrides(STAGED_DOMAINS)
    records <- restored$review$records
    for (i in seq_len(nrow(records))) {
      ctx$set_override(as.integer(records$domain[i]), records$key[i], records$suggested[i],
                       records$value[i], records$reason[i])
    }
    restore_rules(restored$review)
    review(restored$review)
    show_load_result(restored$skipped)
    if (restored$is_old) showNotification(DOMAIN_LOAD_OLD_FILE, type = "warning", duration = 10)
  })

  list(confirm_run = confirm_run)
}
