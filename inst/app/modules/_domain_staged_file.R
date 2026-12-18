# =============================================================================
# Staged review: one review file for every domain
# =============================================================================
# Purpose: save every domain's judgements (Reporting bias included) to one
#          file, load such a file back only when every part of it can be
#          applied, and offer to save the judgements before a new run clears
#          them.
# Inputs:  `ctx` (see domain_staged_server), the domain review reactiveVal,
#          and the browser events review_load / the save buttons.
# Outputs: output$review_save, output$review_save_previous, notifications.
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
    domains <- domain_review_to_list(state)
    reporting <- tryCatch(ctx$robmen_file()$to_list(), error = function(e) NULL)
    if (is.null(reporting)) {
      showNotification(DOMAIN_SAVE_NO_REPORTING, type = "warning", duration = 8)
    } else {
      domains$reporting_bias <- reporting
    }
    domains
  }

  output$review_save <- downloadHandler(
    filename = function() paste0("nmatools-review-", format(Sys.Date()), ".json"),
    content = function(file) {
      json <- write_review_json(collect_domains(review()), ctx$treatments(), robmen_now())
      writeLines(json, file, useBytes = TRUE)
    },
    contentType = "application/json")

  # A new run replaces the fit, so the treatments of the judgements are kept here.
  known_treatments <- reactiveVal(character())
  observe(known_treatments(tryCatch(ctx$treatments(), error = function(e) character())))

  # Kept when a new run is about to clear the judgements.
  previous <- reactiveVal(NULL)
  output$review_save_previous <- downloadHandler(
    filename = function() paste0("nmatools-review-", format(Sys.Date()), "-previous.json"),
    content = function(file) {
      kept <- previous()
      writeLines(write_review_json(kept$domains, kept$treatments, robmen_now()), file,
                 useBytes = TRUE)
    },
    contentType = "application/json")
  offer_save <- function() {
    state <- isolate(review())
    if (!has_domain_judgements(state)) return(invisible())
    previous(list(domains = isolate(collect_domains(state)),
                  treatments = isolate(known_treatments())))
    showModal(modalDialog(title = "A new run clears the judgements",
      p("Running the analysis again starts every domain unconfirmed. Save the judgements",
        "to a file first if you want to keep them; you can load the file after the run."),
      footer = tagList(downloadButton(session$ns("review_save_previous"),
                                      "Save previous judgements", class = "btn-primary"),
                       modalButton("Continue without saving"))))
  }

  restore_rules <- function(state) {
    rule_1 <- state$rules[["1"]]
    if (isTRUE(rule_1$is_confirmed) && nzchar(rule_1$value)) {
      updateSelectInput(session, "d1_judgement", selected = rule_1$value)
    }
    rule_3 <- state$rules[["3"]]
    if (isTRUE(rule_3$is_confirmed) && nzchar(rule_3$value)) {
      updateSelectInput(session, "d3_agg_rule", selected = rule_3$value)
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

  list(offer_save = offer_save)
}
