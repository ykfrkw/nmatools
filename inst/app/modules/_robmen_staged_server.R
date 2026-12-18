# =============================================================================
# ROB-MEN staged review: server side of the Reporting bias screen
# =============================================================================
# Purpose: send the staged screen its rows, take the person's confirmations
#          from the right panel, and hand its judgements to the review file.
# Inputs:  `ctx`, a list of Module C reactives and stores (see the call in
#          module_C_robmen.R); the browser events staged_answers,
#          staged_confirm and staged_counts.
# Outputs: the "robmenStaged" message, a progress reactive for the Review
#          queue and the domain tabs, and the review-file hooks (to_list,
#          load) that Module B's Save / Load use.
# Depends: _robmen_staged.R, _robmen_staged_rows.R, _review_file.R,
#          _robmen_bg_plots.R, utils.R (format_te_ci, get_contrib_matrix).

RATIO_MEASURES <- c("OR", "RR", "HR")

robmen_now <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

encode_png <- function(path) {
  if (is.na(path) || !file.exists(path)) return("")
  paste0("data:image/png;base64,",
         jsonlite::base64_enc(readBin(path, "raw", file.info(path)$size)))
}

log_staged <- function(decision_log, comparison, item, suggested, chosen, reason, status,
                       action = NULL) {
  log <- shiny::isolate(decision_log())
  decision_log(rbind(log, data.frame(
    time = robmen_now(), comparison = comparison, item = item, automatic = suggested,
    final = chosen, reason = reason,
    action = action %||% if (status == "changed") "Confirmed with change" else "Confirmed")))
}

restore_answer_inputs <- function(session, values) {
  for (field in ANSWER_FIELDS) {
    session$sendInputMessage(paste0("q_", field), list(value = values[[field]]))
  }
}

robmen_staged_server <- function(input, output, session, ctx) {
  review <- reactive(ctx$assemble())

  pairs_table <- reactive({
    comps <- ctx$comps()
    totals <- ctx$totals()
    across <- ctx$across()
    egger <- tryCatch(ctx$egger(), error = function(e) NULL)
    k <- ifelse(comps$is_direct, comps$n_direct, 0L)
    k_sr <- totals$k_sr[match(comps$comp_key, totals$comp_key)]
    k_sr <- ifelse(is.na(k_sr), k, k_sr)
    egger_idx <- if (is.null(egger)) rep(NA_integer_, nrow(comps)) else
      match(comps$comp_key, egger$comp_key)
    data.frame(comp_key = comps$comp_key, t1 = comps$t1, t2 = comps$t2,
               group = robmen_group_auto(k, k_sr), k = k,
               n = ifelse(comps$is_direct, comps$n_total, 0),
               k_sr = k_sr, n_sr = totals$n_sr[match(comps$comp_key, totals$comp_key)],
               across = across$rating[match(comps$comp_key, across$comp_key)],
               egger_p = if (is.null(egger)) NA_real_ else egger$egger_p[egger_idx],
               n_egger = if (is.null(egger)) 0L else ifelse(is.na(egger_idx), 0L,
                                                             egger$n_s[egger_idx]),
               stringsAsFactors = FALSE)
  })

  funnels <- reactive({
    egger <- tryCatch(ctx$egger(), error = function(e) NULL)
    if (is.null(egger)) return(character())
    large <- egger[!is.na(egger$n_s) & egger$n_s >= ROBMEN_EGGER_MIN_K, , drop = FALSE]
    data <- ctx$pairwise_data()
    sm <- tryCatch(ctx$core()$sm, error = function(e) "MD")
    uris <- vapply(large$comp_key, function(key) {
      treatments <- strsplit(key, ":", fixed = TRUE)[[1]]
      studies <- data[(data$t1 == treatments[1] & data$t2 == treatments[2]) |
                        (data$t1 == treatments[2] & data$t2 == treatments[1]), ]
      studies$y <- ifelse(studies$t1 == treatments[1], studies$y, -studies$y)
      plots <- tryCatch(build_robmen_plots(list(comp_key = key), studies, sm = sm,
                                           width = 640, height = 440, res = 96),
                        error = function(e) list(funnel_path = NA_character_))
      encode_png(plots$funnel_path)
    }, character(1))
    stats::setNames(uris, large$comp_key)
  })

  estimates_table <- reactive({
    estimates <- ctx$estimates()
    auto <- ctx$auto()
    req(!is.null(auto), nrow(estimates) > 0)
    shares <- tryCatch(ctx$shares(), error = function(e) NULL)
    nmr <- tryCatch(ctx$nmr(), error = function(e) NULL)
    sm <- tryCatch(ctx$core()$sm, error = function(e) "") %||% ""
    pick <- function(table, column) {
      if (is.null(table) || !nrow(table)) return(rep(NA, nrow(estimates)))
      table[[column]][match(estimates$comparison, table$comparison)]
    }
    rows <- cbind(estimates,
      pct_fav_t1 = pick(shares, "pct_fav_t1"), pct_fav_t2 = pick(shares, "pct_fav_t2"),
      contrib_auto = pick(auto, "contrib_auto"), sse_auto = pick(auto, "sse_auto"),
      indirect_auto = pick(auto, "indirect_auto"), robmen_auto = pick(auto, "robmen_auto"),
      nmr_te = as.numeric(pick(nmr, "nmr_te")), nmr_lo = as.numeric(pick(nmr, "nmr_lo")),
      nmr_hi = as.numeric(pick(nmr, "nmr_hi")), stringsAsFactors = FALSE)
    format_all <- function(te, lo, hi) {
      mapply(function(a, b, c) if (is.na(a)) "" else format_te_ci(a, b, c, sm), te, lo, hi,
             USE.NAMES = FALSE)
    }
    rows$nma_text <- format_all(rows$te, rows$lo, rows$hi)
    rows$nmr_text <- format_all(rows$nmr_te, rows$nmr_lo, rows$nmr_hi)
    rows
  })

  dependants <- reactive({
    core <- ctx$core()
    build_estimate_dependants(ctx$estimates(), get_contrib_matrix(core$contrib, core$model_type))
  })

  progress <- reactive({
    pairs <- tryCatch(pairs_table(), error = function(e) NULL)
    estimates <- tryCatch(ctx$estimates(), error = function(e) NULL)
    if (is.null(pairs) || is.null(estimates)) return(NULL)
    state <- review()
    summary <- summarise_review(state, pairs$comp_key, estimates$comparison)
    done <- get_status(state$estimates, estimates$comparison) %in% ROBMEN_DONE
    c(summary, list(open_labels = estimates$comparison[!done]))
  })

  send_json <- function(type, payload) {
    # Written here so missing numbers arrive as null, not "NA".
    json <- jsonlite::toJSON(payload, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
    session$sendCustomMessage(type, structure(json, class = "json"))
  }

  # The rows change with every confirmation; the funnel images and the next
  # domain do not, so each goes in its own message and the rows stay small.
  observe({
    pairs <- pairs_table()
    estimates <- estimates_table()
    state <- review()
    sm <- tryCatch(ctx$core()$sm, error = function(e) "") %||% ""
    send_json("robmenStaged", list(
      id = session$ns("staged"), ns = session$ns(""),
      answers = list(is_confirmed = isTRUE(state$answers$is_confirmed),
                     can_confirm = answers_complete(ctx$answer_values()), hints = ctx$answer_hints),
      progress = progress()[c("pairs_done", "n_pairs", "estimates_done", "n_estimates",
                              "is_step1_done", "is_step2_open", "is_done")],
      pairs = build_pair_rows(pairs, state, ctx$bias_order(), dependants()),
      estimates = build_estimate_rows(estimates, state, is_ratio = sm %in% RATIO_MEASURES),
      labels = build_value_labels(), threshold = ctx$threshold()))
  })

  observe({
    send_json("robmenStagedFunnels", list(id = session$ns("staged"),
                                          funnels = as.list(funnels())))
  })

  next_domain <- reactive(tryCatch(ctx$next_domain(), error = function(e) NULL))
  observe({
    send_json("robmenStagedNext", list(id = session$ns("staged"), next_domain = next_domain()))
  })

  observeEvent(input$staged_answers, {
    values <- ctx$answer_values()
    req(answers_complete(values))
    across <- pairs_table()
    across_now <- stats::setNames(across$across, across$comp_key)
    state <- isolate(review())
    ctx$set_review(confirm_answers(state, values, across_now, robmen_now()))
  })

  observeEvent(input$staged_confirm, {
    event <- input$staged_confirm
    state <- isolate(review())
    req(isTRUE(state$answers$is_confirmed))
    if (identical(as.integer(event$step), 1L)) {
      pairs <- pairs_table()
      p <- pairs[match(event$key, pairs$comp_key), ]
      req(nrow(p) == 1, !is.na(p$comp_key))
      missing <- describe_missing(p$k, p$n, p$k_sr, p$n_sr)
      if (p$group == "C") missing$missing_k <- 0
      within <- derive_within(as_text(event$q1), as_text(event$q2), p$group, missing$missing_k)
      record <- list(key = p$comp_key, t1 = p$t1, t2 = p$t2, q1 = as_text(event$q1),
                     q2 = as_text(event$q2), within = within, across = as_text(event$across),
                     overall = as_text(event$overall), reason = as_text(event$reason) %|na|% "")
      table <- build_overall_table(p$t1, p$t2)
      result <- confirm_pair(state, record, p$across, table,
                             dependants()[[p$comp_key]] %||% character(), robmen_now())
      if (!is.null(result$error)) return(showNotification(result$error, type = "error"))
      if (summarise_review(result$review, pairs$comp_key, character())$is_step1_done)
        result$review$is_step2_open <- TRUE
      ctx$set_review(result$review)
      saved <- get_record(result$review$pairs, p$comp_key)
      log_staged(ctx$decision_log, saved$key, "ROB-MEN step 1 (overall)",
                 table[[paste(within %|na|% "", p$across, sep = "|")]], saved$overall,
                 saved$reason, saved$status)
    } else {
      # Step 2 builds on every step 1 judgement, so it waits for all of them.
      is_step1_done <- summarise_review(state, pairs_table()$comp_key, character())$is_step1_done
      if (!is_step1_done) {
        return(showNotification("Confirm every comparison in part A first.", type = "error"))
      }
      rows <- estimates_table()
      e <- rows[match(event$key, rows$comparison), ]
      req(nrow(e) == 1, !is.na(e$comparison))
      table <- build_final_table(e$evidence_type, e$indirect_auto,
                                 e$pct_fav_t1 %|na|% 0, e$pct_fav_t2 %|na|% 0)
      record <- list(key = e$comparison, t1 = e$t1, t2 = e$t2, contrib = as_text(event$contrib),
                     sse = as_text(event$sse), final = as_text(event$final),
                     reason = as_text(event$reason) %|na|% "")
      suggestion <- list(contrib = e$contrib_auto, sse = e$sse_auto)
      result <- confirm_estimate(state, record, suggestion, table, robmen_now())
      if (!is.null(result$error)) return(showNotification(result$error, type = "error"))
      ctx$set_review(result$review)
      saved <- get_record(result$review$estimates, e$comparison)
      log_staged(ctx$decision_log, saved$key, "ROB-MEN step 2 (final)", e$robmen_auto,
                 saved$final, saved$reason, saved$status)
    }
  })

  # A new count changes what is missing, so the comparison is asked again.
  observeEvent(input$staged_counts, {
    event <- input$staged_counts
    key <- as_text(event$key)
    req(key %in% pairs_table()$comp_key)
    state <- isolate(review())
    counts <- state$counts[state$counts$key != key, , drop = FALSE]
    state$counts <- rbind(counts, data.frame(
      key = key, k_sr = suppressWarnings(as.numeric(event$k_sr)),
      n_sr = suppressWarnings(as.numeric(event$n_sr)), stringsAsFactors = FALSE))
    if (!is.null(get_record(state$pairs, key))) {
      state$pairs <- state$pairs[state$pairs$key != key, , drop = FALSE]
      state$estimates <- mark_recheck(state$estimates, dependants()[[key]] %||% character())
    }
    ctx$set_review(state)
  })

  # The review file is written and read on the Review screen (Module B), one
  # file for every domain; these two hooks hand over the Reporting bias part.
  file_to_list <- function() robmen_review_to_list(review())
  # Checks only; the caller applies every part of the file together once all
  # parts pass. Returns list(skipped, error, apply). A file without ROB-MEN
  # judgements is fine and applies nothing.
  check_entry <- function(entry) {
    if (is.null(entry)) return(list(skipped = new_skipped(), error = NULL, apply = function() NULL))
    pairs <- pairs_table()
    result <- restore_robmen_review(
      entry, data.frame(key = pairs$comp_key, t1 = pairs$t1, t2 = pairs$t2),
      ctx$estimates()$comparison, ctx$treatments())
    if (!is.null(result$error)) return(list(skipped = new_skipped(), error = result$error))
    list(skipped = result$skipped, error = NULL, apply = function() ctx$restore(result$review))
  }

  # Offered when a different network is about to replace the judgements.
  discarded <- reactiveVal(NULL)
  output$staged_save_discarded <- downloadHandler(
    filename = function() paste0("nmatools-review-", format(Sys.Date()), "-previous.json"),
    content = function(file) {
      previous <- discarded()
      json <- write_review_json(list(reporting_bias = robmen_review_to_list(previous$review)),
                                previous$treatments, robmen_now())
      writeLines(json, file, useBytes = TRUE)
    },
    contentType = "application/json")
  offer_save <- function(review, treatments) {
    discarded(list(review = review, treatments = treatments))
    showModal(modalDialog(title = "The network has changed",
      p("The treatments or comparisons are different now, so your ROB-MEN judgements no",
        "longer fit and are cleared. Save them to a file first if you want to keep them."),
      footer = tagList(downloadButton(session$ns("staged_save_discarded"),
                                      "Save previous judgements", class = "btn-primary"),
                       modalButton("Continue without saving"))))
  }

  list(progress = progress, offer_save = offer_save,
       file = list(to_list = file_to_list, check = check_entry))
}

show_load_result <- function(skipped) {
  if (!nrow(skipped)) {
    return(showNotification("Judgements loaded. You can continue where the file left off.",
                            type = "message", duration = 5))
  }
  showModal(modalDialog(title = "Judgements loaded, with some rows left out",
    p(sprintf("%d item(s) in the file did not match the current data and were not loaded:",
              nrow(skipped))),
    tags$table(class = "signals load-skipped",
      tags$thead(tags$tr(tags$th("Part"), tags$th("Item"), tags$th("Why"))),
      tags$tbody(lapply(seq_len(nrow(skipped)), function(i) {
        tags$tr(tags$td(skipped$part[i]), tags$td(skipped$item[i]), tags$td(skipped$reason[i]))
      }))),
    easyClose = TRUE, footer = modalButton("Close")))
}
