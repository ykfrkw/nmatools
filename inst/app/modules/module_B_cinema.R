# =============================================================================
# Module B: CINeMA Analysis
# =============================================================================
# REFERENCE:
#   Nikolakopoulou A et al. CINeMA: An approach for assessing confidence in
#   the results of a network meta-analysis. PLoS Med. 2020;17(4):e1003082.
#
# DOMAINS:
#   D1 Within-study bias      (contribution-weighted ROB)
#   D2 Reporting bias         (from ROB-MEN Module C)
#   D3 Indirectness           (contribution-weighted indirectness)
#   D4 Imprecision            (zone-based CI analysis)
#   D5 Heterogeneity          (CI vs prediction interval)
#   D6 Incoherence            (SIDE test + zone overlap)
# =============================================================================

library(shiny)
library(DT)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(netmeta)
library(shinycssloaders)

# CINEMA_COLOURS / CINEMA_TEXT / CONFIDENCE_COLOURS defined in utils.R
ROB_BG <- c(
  "low"           = "#E2EFDA",
  "some concerns" = "#FFF2CC",
  "high"          = "#FFE0E0"
)
INDIR_BG <- c(
  "low"           = "#E2EFDA",
  "some concerns" = "#FFF2CC",
  "high"          = "#FFE0E0"
)

# --------------------------------------------------------------------------
# SERVER FUNCTION
# --------------------------------------------------------------------------
moduleB_server <- function(id, processed_data,
                           nma_settings = NULL,
                           run_trigger  = NULL,
                           go_to_robmen = NULL,
                           domains_ready = function() TRUE,
                           robmen_state = function() NULL,
                           robmen_study_counts = function() NULL,
                           robmen_ratings_review = function() NULL,
                           go_to_export = NULL) {

  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ------------------------------------------------------------------
    # Settings accessors — single source of truth is Module A's
    # nma_settings reactive. Effect measure / reference treatment /
    # model type are configured on the Configuration tab; δ lives on
    # the Imprecision overview; D1 and D3 rules live on their own overviews.
    # ------------------------------------------------------------------
    cur_settings <- function() {
      tryCatch(nma_settings(), error = function(e) NULL)
    }
    sm_get <- function() {
      s <- cur_settings()
      em <- if (!is.null(s)) s$effect_measure else NULL
      em %||% "SMD"
    }
    mt_get <- function() {
      s <- cur_settings()
      mt <- if (!is.null(s)) s$model_type else NULL
      mt %||% "random"
    }
    tau_get <- function() {
      s <- cur_settings()
      tm <- if (!is.null(s)) s$tau_method else NULL
      tm %||% "REML"
    }
    ref_get <- function() {
      s <- cur_settings()
      r <- if (!is.null(s)) s$ref_treatment else NULL
      r
    }
    delta_get <- function() {
      d <- input$delta
      if (is.null(d) || is.na(d)) {
        s <- cur_settings()
        d <- if (!is.null(s)) s$delta else NULL
      }
      d %||% 0.2
    }

    # Sync D-tab judgement inputs from Module A's nma_settings when run
    # fires (legacy keys kept for backwards compatibility).
    if (!is.null(nma_settings)) {
      observeEvent(run_trigger(), {
        s <- cur_settings()
        if (is.null(s)) return()
        if (!is.null(s$delta) && !is.na(s$delta))
          updateNumericInput(session, "delta",          value    = s$delta)
        if (!is.null(s$agg_rule)) {
          updateSelectInput(session, "d3_agg_rule",     selected = s$agg_rule)
          updateSelectInput(session, "d1_judgement",    selected = s$agg_rule)
        }
        if (!is.null(s$d3_agg_rule))
          updateSelectInput(session, "d3_agg_rule",     selected = s$d3_agg_rule)
        if (!is.null(s$d1_judgement))
          updateSelectInput(session, "d1_judgement",    selected = s$d1_judgement)
        if (!is.null(s$d1_method) && identical(s$d1_method, "sens"))
          updateSelectInput(session, "d1_judgement",    selected = "sens")
        if (!is.null(s$sens_inf_thresh) && !is.na(s$sens_inf_thresh))
          updateNumericInput(session, "sens_inf_thresh", value   = s$sens_inf_thresh)
      }, ignoreNULL = TRUE, ignoreInit = TRUE)

      # Keep D4's delta in sync whenever the user changes effect measure on
      # the Configuration tab (without having to re-run the analysis), so
      # the per-measure default flows through immediately.
      observeEvent(cur_settings()$delta, {
        s <- cur_settings()
        if (is.null(s) || is.null(s$delta) || is.na(s$delta)) return()
        updateNumericInput(session, "delta", value = s$delta)
      }, ignoreNULL = TRUE, ignoreInit = TRUE)
    }

    # ------------------------------------------------------------------
    # ROB-MEN integration: reactiveVal updated by Module C
    # ------------------------------------------------------------------
    robmen_ratings <- reactiveVal(NULL)

    set_robmen <- function(robmen_df) {
      # Build a lookup that handles both label orderings ("A vs B" and "B vs A")
      rating_lookup <- stats::setNames(robmen_df$robmen_rating, robmen_df$comparison)
      rev_labels    <- sapply(robmen_df$comparison, function(x) {
        parts <- strsplit(x, " vs ", fixed = TRUE)[[1]]
        if (length(parts) == 2) paste(parts[2], parts[1], sep = " vs ") else x
      })
      rating_lookup_rev <- stats::setNames(robmen_df$robmen_rating, rev_labels)
      combined_lookup   <- c(rating_lookup, rating_lookup_rev)

      robmen_df$domain2 <- dplyr::recode(
        robmen_df$robmen_rating,
        "Low risk"      = "No concerns",
        "Some concerns" = "Some concerns",
        "High risk"     = "Major concerns",
        .default        = "Not assessed"
      )
      robmen_ratings(robmen_df)
    }

    # Helper used in auto_domains(): look up ROB-MEN rating for a comparison,
    # trying both label orderings.
    lookup_robmen_rating <- function(cmp, rr) {
      if (is.null(rr)) return("Not assessed")
      idx <- which(rr$comparison == cmp)
      if (length(idx) == 0) {
        parts <- strsplit(cmp, " vs ", fixed = TRUE)[[1]]
        if (length(parts) == 2) {
          rev_cmp <- paste(parts[2], parts[1], sep = " vs ")
          idx <- which(rr$comparison == rev_cmp)
        }
      }
      if (length(idx) == 0) return("Not assessed")
      as.character(rr$robmen_rating[idx[1]])
    }

    # ------------------------------------------------------------------
    # NMA computation — fires on local button OR Module A run_trigger
    # ------------------------------------------------------------------
    run_counter <- reactiveVal(0)
    observeEvent(
      if (!is.null(run_trigger)) run_trigger() else NULL,
      { run_counter(run_counter() + 1) },
      ignoreNULL = TRUE, ignoreInit = TRUE, priority = 100
    )

    nma_result <- eventReactive(run_counter(), {
      # ignoreInit would swallow the first Run when nothing reads the fit before it.
      req(run_counter() > 0)
      res <- processed_data()
      req(!is.null(res), !is.null(res$data), nrow(res$data) > 0)
      df  <- res$data

      # All NMA-level settings come from Module A's Configuration tab.
      sm_use <- sm_get()
      mt_use <- mt_get()

      ref_trt <- ref_get()
      if (is.null(ref_trt) || !nzchar(ref_trt)) ref_trt <- df$t1[1]
      validate(need(ref_trt %in% c(df$t1, df$t2),
                    "Select a reference treatment present in the data"))

      net_err <- NULL
      net <- tryCatch(
        netmeta(
          TE       = df$y,
          seTE     = df$se,
          treat1   = df$t1,
          treat2   = df$t2,
          studlab  = df$studlab,
          reference.group     = ref_trt,
          sm                  = sm_use,
          common              = (mt_use == "common"),
          random              = (mt_use == "random"),
          method.tau          = tau_get(),
          details.chkmultiarm = FALSE
        ),
        error = function(e) { net_err <<- conditionMessage(e); NULL }
      )
      if (is.null(net)) return(list(error = net_err))

      contrib_err <- NULL
      contrib <- tryCatch(
        netcontrib(net),
        error   = function(e) { contrib_err <<- conditionMessage(e); NULL },
        warning = function(w) suppressWarnings(netcontrib(net))
      )

      nsplit <- tryCatch(netsplit(net), error = function(e) NULL)

      list(net = net, contrib = contrib, contrib_err = contrib_err,
           nsplit = nsplit, df = df)
    }, ignoreNULL = TRUE)

    # ------------------------------------------------------------------
    # All pairwise comparisons (canonical t1 < t2 alphabetical ordering)
    # ------------------------------------------------------------------
    comps_df <- reactive({
      res <- nma_result()
      req(!is.null(res), !is.null(res$net))
      net  <- res$net
      trts <- sort(net$trts)
      validate(need(length(trts) >= 2, "Need at least 2 treatments."))
      pairs <- combn(trts, 2, simplify = FALSE)
      data.frame(
        t1 = sapply(pairs, `[[`, 1),
        t2 = sapply(pairs, `[[`, 2),
        stringsAsFactors = FALSE
      )
    })

    # ------------------------------------------------------------------
    # Auto-computed domains (reactive)
    # ------------------------------------------------------------------
    network_domains <- reactive({
      req(domains_ready())
      res  <- nma_result()
      req(!is.null(res), !is.null(res$net))

      net        <- res$net
      contrib    <- res$contrib
      nsplit     <- res$nsplit
      df         <- res$df
      comps      <- comps_df()
      model_type <- if (mt_get() == "random") "random" else "common"
      comp_labels <- paste(comps$t1, comps$t2, sep = " vs ")

      # Domain 1: Within-study bias — single dropdown selects the rule
      d1_choice <- input$d1_judgement %||% "average"
      if (identical(d1_choice, "sens")) {
        inf_t <- if (is.null(input$sens_inf_thresh) || is.na(input$sens_inf_thresh))
                   0.10 else input$sens_inf_thresh
        d1 <- compute_domain1_wsb_sens(comps, contrib, df,
                                       inf_threshold = inf_t,
                                       small_values  = NULL)
      } else {
        d1 <- compute_domain1_wsb(comps, contrib, df, d1_choice)
      }

      # Domain 3: Indirectness (contribution-weighted)
      d3 <- if ("indirectness" %in% names(df)) {
        compute_domain3_indirectness(comps, contrib, df,
                                     input$d3_agg_rule %||% "average")
      } else {
        data.frame(comparison = comp_labels,
                   domain3    = rep("Not assessed", nrow(comps)),
                   stringsAsFactors = FALSE)
      }

      # Domains 4-6 — for OR/RR, delta is entered as a ratio (e.g. 1.2) and must be
      # log-transformed because netmeta stores effects on the log scale internally.
      is_ratio_em <- sm_get() %in% c("OR", "RR")
      delta_in    <- delta_get()
      delta_used  <- if (is_ratio_em) log(delta_in) else delta_in
      d4 <- compute_domain4_imprecision(comps, net, model_type, delta_used)
      d5 <- compute_domain5_heterogeneity(comps, net, model_type, delta_used)
      d6 <- compute_domain6_incoherence(comps, nsplit, net, delta_used)

      # Evidence type: "mixed" if direct evidence exists in netsplit, else "indirect"
      evidence_type <- sapply(seq_len(nrow(comps)), function(i) {
        if (is.null(nsplit)) return("mixed")
        t1i <- comps$t1[i]; t2i <- comps$t2[i]
        lbls <- nsplit$comparison
        has_direct <- any(lbls == paste(t1i, t2i, sep = ":") |
                          lbls == paste(t2i, t1i, sep = ":"))
        if (has_direct) "mixed" else "indirect"
      })

      # Number of direct studies per comparison
      n_studies <- sapply(seq_len(nrow(comps)), function(i) {
        t1i <- comps$t1[i]; t2i <- comps$t2[i]
        sum((df$t1 == t1i & df$t2 == t2i) | (df$t1 == t2i & df$t2 == t1i))
      })

      list(
        d1 = d1, d3 = d3, d4 = d4, d5 = d5, d6 = d6,
        comps = comps, net = net, contrib = contrib, nsplit = nsplit,
        df = df, model_type = model_type,
        evidence_type = evidence_type, n_studies = n_studies
      )
    })

    # ------------------------------------------------------------------
    # ROB-MEN updates do not require a new network fit.
    auto_domains <- reactive({
      ad <- network_domains()
      comp_labels <- paste(ad$comps$t1, ad$comps$t2, sep = " vs ")
      # Domain 2: Reporting bias (from ROB-MEN or "Not assessed")
      # lookup_robmen_rating() tries both "A vs B" and "B vs A" orderings.
      rr <- robmen_ratings()
      ad$d2 <- data.frame(
        comparison = comp_labels,
        domain2    = sapply(comp_labels, function(cmp) {
          rating <- lookup_robmen_rating(cmp, rr)
          dplyr::recode(rating,
            "Low risk"      = "No concerns",
            "Some concerns" = "Some concerns",
            "High risk"     = "Major concerns",
            .default        = "Not assessed"
          )
        }),
        stringsAsFactors = FALSE
      )

      ad
    })

    # Effective cinema results: auto + manual overrides
    # ------------------------------------------------------------------
    overrides <- reactiveVal(new_overrides())
    last_save <- reactiveVal(NULL)
    save_id <- 0L
    filter <- reactiveVal("All")
    sorted <- reactiveVal(FALSE)
    observeEvent(input$filter, {
      req(input$filter %in% review_filters)
      filter(input$filter)
    })
    observeEvent(input$sort, sorted(!sorted()))
    cell <- reactiveVal(NULL)
    panel_cell <- reactiveVal(NULL)
    bulk_domain <- reactiveVal(NULL)
    confirmed <- reactiveVal(new_confirmed())
    counts_confirmed <- reactiveVal(FALSE)
    questions_confirmed <- reactiveVal(FALSE)
    delta_applied <- reactiveVal(FALSE)
    rules_applied <- reactiveVal(character())
    origin <- reactiveVal("table")
    show_view <- function(view) updateTabsetPanel(session, "view", selected = view)
    leave_detail <- function(view) {
      panel_cell(NULL)
      cell(NULL)
      show_view(view)
    }
    back_to_table <- function() leave_detail("table")
    observeEvent(run_counter(), {
      overrides(new_overrides())
      last_save(NULL)
      filter("All")
      sorted(FALSE)
      session$sendCustomMessage("reviewSaved", list(id = ns("review"), token = NULL))
      decision_log(new_decision_log())
      bulk_domain(NULL)
      confirmed(new_confirmed())
      counts_confirmed(FALSE)
      questions_confirmed(FALSE)
      delta_applied(FALSE)
      rules_applied(character())
      back_to_table()
    }, ignoreInit = TRUE, priority = 90)

    decision_log <- reactiveVal(new_decision_log())
    algorithm <- reactiveVal("standard")
    observeEvent(input$d1_judgement, {
      methods <- c(average = "Average", majority = "Majority", highest = "Highest",
                   sens = "Sensitivity-based")
      record_decision(decision_log, "All comparisons", "Rule: D1 judgement",
                      "Average", methods[[input$d1_judgement]])
    })

    cinema_results <- reactive({
      ad    <- auto_domains()
      req(!is.null(ad))

      comps       <- ad$comps
      n           <- nrow(comps)
      comp_labels <- paste(comps$t1, comps$t2, sep = " vs ")

      store <- overrides()
      dn <- review_cols[1:6]
      merged <- data.frame(
        comparison    = comp_labels,
        evidence_type = ad$evidence_type,
        n_studies     = ad$n_studies,
        stringsAsFactors = FALSE
      )

      for (di in seq_along(dn)) {
        automatic <- get_automatic(ad, merged, di)
        merged[[dn[di]]] <- read_override(store, di, comp_labels, automatic)$final
      }

      # Suggested confidence (D1-D6, anti-double-counting)
      algo <- algorithm()
      merged$suggested_confidence <- sapply(seq_len(n), function(i) {
        compute_auto_confidence(as.list(merged[i, ]), algorithm = algo)
      })

      conf <- read_override(store, 7, comp_labels, merged$suggested_confidence)
      merged$confidence <- conf$final
      merged$downgrade_reason <- conf$reason
      for (di in 1:6) {
        merged[[review_reasons[di]]] <- read_override(
          store, di, comp_labels, get_automatic(ad, merged, di)
        )$reason
      }

      # Network estimates for all pairs
      net <- ad$net
      te_df <- data.frame(
        comparison = comp_labels,
        TE    = sapply(seq_len(n), function(i) tryCatch(
          if (ad$model_type == "random") net$TE.random[comps$t1[i], comps$t2[i]]
          else net$TE.common[comps$t1[i], comps$t2[i]],
          error = function(e) NA_real_)),
        lower = sapply(seq_len(n), function(i) tryCatch(
          if (ad$model_type == "random") net$lower.random[comps$t1[i], comps$t2[i]]
          else net$lower.common[comps$t1[i], comps$t2[i]],
          error = function(e) NA_real_)),
        upper = sapply(seq_len(n), function(i) tryCatch(
          if (ad$model_type == "random") net$upper.random[comps$t1[i], comps$t2[i]]
          else net$upper.common[comps$t1[i], comps$t2[i]],
          error = function(e) NA_real_)),
        stringsAsFactors = FALSE
      )

      list(
        merged = merged, te_df = te_df, net = net,
        contrib = ad$contrib, df = ad$df, model_type = ad$model_type,
        nsplit = ad$nsplit
      )
    })

    # ------------------------------------------------------------------
    # ------------------------------------------------------------------
    output$nma_error_banner <- renderUI({
      res <- nma_result()
      if (is.null(res)) {
        return(div(class = "alert alert-info",
                   icon("info-circle"),
                   " Configure data and settings on the Configuration tab,",
                   " then click Run Analysis to populate this domain."))
      }
      if (!is.null(res$error) && is.null(res$net)) {
        return(div(class = "alert alert-danger",
                   icon("exclamation-triangle"),
                   strong(" NMA Error: "), res$error))
      }
      NULL
    })

    # ------------------------------------------------------------------
    save_rating <- function(d, i, value, reason, bulk = FALSE) {
      rows <- cinema_results()$merged
      auto <- get_automatic(auto_domains(), rows, d)[i]
      req(all(i %in% seq_len(nrow(rows))), is.character(value), length(value) == 1,
          is.character(reason), length(reason) == 1,
          value %in% get_choices(d) || (!bulk && value == auto))
      if (bulk || is_manual_choice(auto, value)) req(has_reason(reason))
      comparisons <- rows$comparison[i]
      store <- write_override(overrides(), d, comparisons, auto, value, reason, bulk)
      result <- read_override(store, d, comparisons, auto)
      item <- if (d == 7) "Confidence" else paste0("D", d, ": ", review_names[d])
      if (bulk) {
        time <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        decision_log(rbind(decision_log(), data.frame(
          time, comparison = comparisons, item, automatic = auto, final = result$final,
          reason = result$reason, action = "Bulk override"
        )))
      } else {
        record_decision(decision_log, comparisons, item, auto, result$final, result$reason)
      }
      save_id <<- save_id + 1L
      last_save(list(token = save_id, store = overrides(), confirmed = confirmed(),
                     d = d, i = i, item = item))
      overrides(store)
      confirmed(add_confirmed(confirmed(), d, comparisons))
    }

    notify_save <- function() {
      session$sendCustomMessage("reviewSaved", list(id = ns("review"), token = save_id))
    }

    observeEvent(input$undo, {
      saved <- req(last_save())
      req(identical(as.numeric(input$undo), as.numeric(saved$token)))
      rows <- cinema_results()$merged
      comparisons <- rows$comparison[saved$i]
      auto <- get_automatic(auto_domains(), rows, saved$d)[saved$i]
      restored <- read_override(saved$store, saved$d, comparisons, auto)
      decision_log(rbind(decision_log(), data.frame(
        time = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        comparison = comparisons, item = saved$item, automatic = auto,
        final = restored$final, reason = restored$reason, action = "Undo"
      )))
      overrides(saved$store)
      confirmed(saved$confirmed)
      last_save(NULL)
    })

    observeEvent(input$report_choice, {
      x <- input$report_choice
      req(is.numeric(x$i), length(x$i) == 1)
      save_rating(7, x$i, x$value, x$reason)
      last_save(NULL)
    })

    observeEvent(input$back, {
      if (identical(input$view, "detail")) leave_detail(confirm_destination(origin()))
      else back_to_table()
    })
    open_detail <- function(target) {
      req(target[1] %in% seq_len(nrow(cinema_results()$merged)))
      # Opening from the detail strip keeps the screen the person came from.
      if (!identical(isolate(input$view), "detail")) origin(isolate(input$view) %||% "table")
      panel_cell(NULL)
      cell(target)
      session$onFlushed(function() {
        if (!identical(isolate(cell()), target)) return()
        show_view("detail")
        panel_cell(target)
      }, once = TRUE)
    }
    observeEvent(input$open, {
      x <- unlist(input$open, use.names = FALSE)
      req(is.numeric(x), length(x) == 2, x[2] %in% 1:7)
      if (x[1] == 0 && x[2] <= 6) show_view(paste0("d", x[2]))
      else open_detail(as.integer(x))
    })
    observeEvent(input$confirm, {
      x <- req(cell())
      if (!is.null(input$confirm$row)) {
        req(x[1] == input$confirm$row, x[2] == input$confirm$domain)
      }
      save_rating(x[2], x[1], input$confirm$value, input$confirm$reason)
      notify_save()
      leave_detail(confirm_destination(origin()))
    })

    evidence <- reactive({
      ad <- auto_domains()
      cr <- cinema_results()
      cm <- get_contrib_matrix(ad$contrib)
      studies <- build_study_iv_table(ad$df)
      lapply(seq_len(nrow(cr$merged)), function(i) {
        get_evidence(ad, cr, robmen_ratings(), delta_get(), sm_get(), i, studies, cm)
      })
    })
    comparison_labels <- reactive(cinema_results()$merged$comparison)

    provisional <- reactive({
      state <- tryCatch(robmen_state(), error = function(e) NULL)
      ad <- auto_domains()
      labels <- paste(ad$comps$t1, ad$comps$t2, sep = " vs ")
      keys <- paste(ad$comps$t1, ad$comps$t2, sep = ":")
      open <- labels[keys %in% state$provisional_keys]
      open[!has_confirmed(confirmed(), 2, open)]
    })
    unconfirmed <- reactive({
      labels <- comparison_labels()
      labels[!has_confirmed(confirmed(), 7, labels)]
    })
    reporting_open <- reactive({
      labels <- comparison_labels()
      labels[!has_confirmed(confirmed(), 2, labels)]
    })
    # New missing-evidence answers can change every rating: ask for step 2 again.
    last_answers <- NULL
    observe({
      key <- tryCatch(robmen_state()$answers_key, error = function(e) NULL)
      if (is.null(key)) return()
      if (!is.null(last_answers) && !identical(key, last_answers)) {
        isolate(confirmed(drop_confirmed(confirmed(), 2)))
      }
      last_answers <<- key
    })
    is_rule_pending <- function(rule, value) {
      !rule %in% rules_applied() && (is.null(value) || identical(value, "average"))
    }
    review_queue <- reactive({
      state <- tryCatch(robmen_state(), error = function(e) NULL)
      build_review_queue(counts_confirmed(),
                         isTRUE(state$questions_answered) || questions_confirmed(),
                         reporting_open(), delta_applied(), unconfirmed(), comparison_labels(),
                         is_rule_pending("d1", input$d1_judgement),
                         is_rule_pending("d3", input$d3_agg_rule))
    })
    output$queue <- renderUI(build_queue_ui(ns, review_queue()))
    output$signals <- renderUI({
      comparisons <- comparison_labels()
      open <- get_open_marks(comparisons, reporting_open(), unconfirmed())
      build_signals(ns, cinema_results()$merged, evidence(), filter(), sorted(), open,
                    length(unconfirmed()))
    })

    open_target <- function(target) {
      x <- parse_target(target)
      origin("table")
      if (x$view == "detail") return(open_detail(c(x$row, x$domain)))
      show_view(paste0("d", x$domain))
      target <- if (!is.null(x$field)) get_focus_target(x$field)
      if (!is.null(target)) {
        session$sendCustomMessage("focusField", list(
          id = ns(target$id), focus = if (!is.null(target$focus)) ns(target$focus)))
      }
    }
    observeEvent(input$queue_open, {
      queue <- review_queue()
      req(input$queue_open %in% seq_len(nrow(queue)))
      open_target(queue$target[input$queue_open])
    })
    observeEvent(input$next_item, {
      queue <- review_queue()
      if (nrow(queue) == 0) {
        if (!is.null(go_to_export)) go_to_export()
      } else {
        open_target(queue$target[1])
      }
    })
    observeEvent(input$confirm_reporting, {
      counts_confirmed(TRUE)
      questions_confirmed(TRUE)
    })
    # One δ drives domains 4-6; the copies on the other overviews follow it.
    for (d in 5:6) local({
      mirror <- paste0("delta_d", d)
      is_first <- TRUE
      observeEvent(input[[mirror]], {
        value <- input[[mirror]]
        # The first value is the page default, not an edit.
        if (is_first) {
          is_first <<- FALSE
          return()
        }
        if (!is.null(value) && !is.na(value) && !identical(value, input$delta)) {
          updateNumericInput(session, "delta", value = value)
        }
      })
    })
    observeEvent(input$delta, {
      for (mirror in c("delta_d5", "delta_d6")) {
        if (!identical(input[[mirror]], input$delta)) {
          updateNumericInput(session, mirror, value = input$delta)
        }
      }
    })
    for (d in 1:6) local({
      domain <- d
      observeEvent(input[[paste0("apply_d", domain)]], {
        if (domain >= 4) delta_applied(TRUE)
        if (domain %in% c(1, 3)) rules_applied(union(rules_applied(), paste0("d", domain)))
        showNotification(sprintf("The rule now applies to all %d comparisons.",
                                 length(comparison_labels())), type = "message", duration = 3)
      })
    })

    observeEvent(input$accept_all, {
      showModal(modalDialog(title = "Accept all suggested",
        sprintf("Accept the suggested confidence for %s?", pluralise(length(unconfirmed()),
                                                                     "comparison")),
        footer = tagList(modalButton("Cancel"),
                         actionButton(ns("accept_apply"), "Accept", class = "btn-primary"))))
    })
    observeEvent(input$accept_apply, {
      rows <- cinema_results()$merged
      labels <- unconfirmed()
      i <- match(labels, rows$comparison)
      time <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      accepted <- accept_suggestions(confirmed(), decision_log(), labels,
                                     rows$suggested_confidence[i], time)
      save_id <<- save_id + 1L
      last_save(list(token = save_id, store = overrides(), confirmed = confirmed(),
                     d = 7, i = i, item = "Confidence"))
      confirmed(accepted$confirmed)
      decision_log(accepted$log)
      notify_save()
      removeModal()
    })

    observeEvent(input$confirm_ratings, {
      rows <- cinema_results()$merged
      labels <- reporting_open()
      req(length(labels) > 0)
      i <- match(labels, rows$comparison)
      item <- paste0("D2: ", review_names[2])
      time <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      accepted <- accept_suggestions(confirmed(), decision_log(), labels,
                                     rows$reporting_bias[i], time, domain = 2, item = item)
      save_id <<- save_id + 1L
      last_save(list(token = save_id, store = overrides(), confirmed = confirmed(),
                     d = 2, i = i, item = item))
      confirmed(accepted$confirmed)
      decision_log(accepted$log)
      notify_save()
    })

    observeEvent(input$set_all, {
      d <- as.integer(req(input$set_all))
      req(d %in% 1:6)
      bulk_domain(d)
      showModal(modalDialog(title = "Set all ratings to…",
        selectInput(ns("bulk_value"), NULL, get_choices(d)),
        textAreaInput(ns("bulk_reason"), "Reason (required)", width = "100%"),
        footer = tagList(modalButton("Cancel"),
                         actionButton(ns("bulk_apply"), "Confirm", class = "btn-primary"))))
    })
    observeEvent(input$bulk_apply, {
      if (!has_reason(input$bulk_reason)) {
        showNotification("Reason required to apply this change", type = "error")
        return()
      }
      save_rating(req(bulk_domain()), seq_len(nrow(cinema_results()$merged)),
                  input$bulk_value, input$bulk_reason, bulk = TRUE)
      notify_save()
      bulk_domain(NULL)
      removeModal()
    })

    study_counts <- function() {
      counts <- tryCatch(isolate(robmen_study_counts()), error = function(e) NULL)
      if (is.null(counts)) return(NULL)
      ad <- auto_domains()
      counts[match(paste(ad$comps$t1, ad$comps$t2, sep = ":"), counts$comp_key), ]
    }
    get_ratings <- function(comparisons) {
      review <- tryCatch(robmen_ratings_review(), error = function(e) NULL)
      list(rows = build_rating_rows(comparisons, robmen_ratings(), review$auto),
           changes = review$changes,
           n_provisional = length(intersect(provisional(), reporting_open())))
    }
    for (d in 1:6) local({
      domain <- d
      output[[paste0("ov", domain)]] <- renderUI({
        rows <- cinema_results()$merged
        open <- get_open_marks(rows$comparison, reporting_open(), unconfirmed())
        counts <- if (domain == 2) study_counts()
        ratings <- if (domain == 2) get_ratings(rows$comparison)
        build_overview_body(ns, domain, rows, evidence(), open, counts,
                            auto_domains()$d6$global[1], ratings)
      })
    })

    observeEvent(input$reset_rule, {
      d <- as.integer(req(input$reset_rule))
      req(d %in% 1:6)
      rows <- cinema_results()$merged
      automatic <- get_automatic(auto_domains(), rows, d)
      changed <- which(rows[[review_cols[d]]] != automatic)
      req(length(changed) > 0)
      time <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      decision_log(rbind(decision_log(), data.frame(
        time, comparison = rows$comparison[changed], item = paste0("D", d, ": ", review_names[d]),
        automatic = automatic[changed], final = automatic[changed], reason = "",
        action = "Reverted to automatic"
      )))
      save_id <<- save_id + 1L
      last_save(list(token = save_id, store = overrides(), confirmed = confirmed(),
                     d = d, i = changed, item = paste0("D", d, ": ", review_names[d])))
      overrides(overrides()[overrides()$domain != d, ])
      notify_save()
    })

    output$detail <- renderUI({
      x <- req(cell())
      i <- x[1]
      d <- x[2]
      e <- evidence()[[i]]
      row <- cinema_results()$merged[i, ]
      build_detail(ns, row, i, d, e)
    })
    outputOptions(output, "detail", suspendWhenHidden = FALSE)

    output$panel <- renderUI({
      x <- panel_cell()
      if (is.null(x) || !identical(input$view, "detail")) return(NULL)
      i <- x[1]
      d <- x[2]
      extra <- switch(as.character(d),
        "1" = sensitivity()(i),
        "6" = incoherence()(i)
      )
      build_evidence(evidence()[[i]], d, cinema_results()$merged[i, ], extra, algorithm())
    })
    outputOptions(output, "panel", suspendWhenHidden = FALSE)

    # ------------------------------------------------------------------
    # D1 outputs
    # ------------------------------------------------------------------
    sensitivity <- reactive({
      ad <- network_domains(); req(!is.null(ad))
      comp_labels <- paste(ad$comps$t1, ad$comps$t2, sep = " vs ")

      df <- ad$df
      # processed_data uses y/se (not TE/seTE) for the pairwise effect/SE.
      te_col <- if ("TE"   %in% names(df)) "TE"   else if ("y"  %in% names(df)) "y"  else NA_character_
      se_col <- if ("seTE" %in% names(df)) "seTE" else if ("se" %in% names(df)) "se" else NA_character_
      need_ok <- !is.na(te_col) && !is.na(se_col) &&
                 all(c("t1", "t2", "rob") %in% names(df))
      if (!need_ok) {
        return(function(i) p("Sensitivity analysis unavailable."))
      }
      pick_sm <- function(x) {
        if (is.null(x)) return(NA_character_)
        v <- suppressWarnings(as.character(x))
        if (length(v) == 0) return(NA_character_)
        v <- v[1]
        if (is.na(v) || !nzchar(v)) NA_character_ else v
      }
      sm_settings <- tryCatch(nma_settings()$effect_measure,
                              error = function(e) NULL)
      sm_val <- pick_sm(ad$net$sm)
      if (is.na(sm_val)) sm_val <- pick_sm(sm_settings)
      if (is.na(sm_val)) sm_val <- pick_sm(sm_get())
      if (is.na(sm_val)) sm_val <- ""
      inf_t  <- if (is.null(input$sens_inf_thresh) || is.na(input$sens_inf_thresh))
                  0.10 else input$sens_inf_thresh

      sens_extra <- function(i) {
        out <- tryCatch({
          t1 <- ad$comps$t1[i]; t2 <- ad$comps$t2[i]
          sub <- df[(df$t1 == t1 & df$t2 == t2) |
                    (df$t1 == t2 & df$t2 == t1), , drop = FALSE]
          if (nrow(sub) == 0)
            return(p(style = "margin:4px 0; color:#666;",
                     em("No direct evidence — judgement carried over from contributing comparisons.")))

          te_raw     <- sub[[te_col]]
          se_raw     <- sub[[se_col]]
          te_aligned <- ifelse(sub$t1 == t1, te_raw, -te_raw)
          v <- judge_rob_direct_sens_v(
            rob_vec       = as.character(sub$rob),
            te_vec        = te_aligned,
            se_vec        = se_raw,
            inf_threshold = inf_t,
            small_values  = NULL
          )

          n_high <- sum(as.character(sub$rob) == "high", na.rm = TRUE)
          te_all_lo <- if (!is.na(v$te_all) && !is.na(v$se_all))
                         v$te_all - 1.96 * v$se_all else NA_real_
          te_all_hi <- if (!is.na(v$te_all) && !is.na(v$se_all))
                         v$te_all + 1.96 * v$se_all else NA_real_
          te_low_lo <- if (!is.na(v$te_low) && !is.na(v$se_low))
                         v$te_low - 1.96 * v$se_low else NA_real_
          te_low_hi <- if (!is.na(v$te_low) && !is.na(v$se_low))
                         v$te_low + 1.96 * v$se_low else NA_real_

          te_all_str <- format_te_ci(v$te_all, te_all_lo, te_all_hi, sm_val)
          te_low_str <- format_te_ci(v$te_low, te_low_lo, te_low_hi, sm_val)

          flag_inflation <- !is.na(v$inflation) && v$inflation >= inf_t
          flag_flip      <- isTRUE(v$sign_flip)

          infl_text <- if (flag_flip) {
            tags$span(
              title = "Sign reversal: pooled TE flips when high-RoB studies are excluded",
              style = "background:#f8d7da; color:#721c24; padding:1px 6px;
                       border-radius:3px; font-weight:bold;",
              "sign flip ⚠")
          } else if (is.na(v$inflation)) {
            tags$span(style = "color:#888;", "—")
          } else {
            pct <- sprintf("%+.1f%%", v$inflation * 100)
            if (flag_inflation)
              tags$span(
                title = paste0("Inflation ≥ ", round(inf_t * 100), "% threshold"),
                style = "background:#fff3cd; color:#856404; padding:1px 6px;
                         border-radius:3px; font-weight:bold;",
                pct, " ⚠")
            else
              tags$span(style = "color:#198754;", pct)
          }

          # Conclusion-change indicators
          flip_badge <- if (isTRUE(v$sign_flip))
            tags$span(style = "background:#f8d7da; color:#721c24;
                      padding:1px 6px; border-radius:3px; font-weight:bold;
                      margin-left:6px;", "sign flip")
          else NULL
          sig_badge <- if (isTRUE(v$sig_changed))
            tags$span(style = "background:#fff3cd; color:#856404;
                      padding:1px 6px; border-radius:3px; font-weight:bold;
                      margin-left:6px;", "significance change")
          else NULL

          ovlp_text <- if (!is.na(v$overlap_ratio))
            paste0(sprintf("%.0f%%", v$overlap_ratio * 100), " of mean CI width")
          else "—"
          ovlp_color <- if (!is.na(v$overlap_ratio) && v$overlap_ratio >= 0.8)
            "#198754" else "#856404"

          tagList(
            p(style = "margin:2px 0;",
              "TE_all (k = ", nrow(sub), "): ", strong(te_all_str)),
            p(style = "margin:2px 0;",
              "TE excl. high-RoB (k = ",
              max(nrow(sub) - n_high, 0L), "): ",
              if (is.na(v$te_low)) tags$span(style = "color:#888;", "—")
              else strong(te_low_str)),
            p(style = "margin:2px 0;",
              "Inflation: ", infl_text,
              tags$span(style = "color:#666; margin-left:10px;",
                        "CI overlap: ",
                        tags$span(style = paste0("color:", ovlp_color, ";"),
                                  ovlp_text)),
              flip_badge, sig_badge)
          )
        }, error = function(e)
          p(style = "margin:4px 0; color:#888; font-size:0.85em;",
            em(paste("Sensitivity TE not computed:", conditionMessage(e)))))
        out
      }

      cache_comparisons(sens_extra)
    })
    # ------------------------------------------------------------------
    # D6 incoherence evidence (fully auto-evaluated)
    # ------------------------------------------------------------------
    incoherence <- reactive({
      ad     <- network_domains();   req(!is.null(ad))
      cr <- isolate(cinema_results())
      nsplit <- ad$nsplit
      em_d6      <- sm_get()
      is_ratio_6 <- em_d6 %in% c("OR", "RR")
      fv6        <- function(x) if (is_ratio_6 && !is.na(x)) round(exp(x), 3) else round(x, 3)
      ci_unit_6  <- if (is_ratio_6) paste0(" (", em_d6, ")") else ""

      cache_comparisons(function(i) {
        path_str  <- ad$d6$d6_path[i] %||% ""
        path_p    <- ad$d6$d6_p[i]
        path_text <- if (nzchar(path_str)) {
          p_part <- if (!is.na(path_p))
            paste0(" (p = ", format(round(path_p, 3), nsmall = 3), ")") else ""
          p(style = "margin:2px 0; color:#555;",
            em("Decision route: "), path_str, p_part)
        } else NULL

        if (is.null(nsplit)) {
          return(tagList(path_text,
                         p(em("Node-splitting not available."))))
        }
        t1i  <- ad$comps$t1[i]; t2i <- ad$comps$t2[i]
        lbls <- nsplit$comparison
        idx  <- which(lbls == paste(t1i, t2i, sep = ":") |
                      lbls == paste(t2i, t1i, sep = ":"))

        if (ad$evidence_type[i] == "indirect") {
          return(tagList(path_text,
                         p(em("No direct evidence — global test used for D6."))))
        }
        if (length(idx) == 0) {
          return(tagList(path_text,
                         p(em("No node-splitting result for this pair."))))
        }

        sv <- function(x) { v <- tryCatch(x, error = function(e) NA_real_)
                             if (length(v) == 0) NA_real_ else v }
        d_lo  <- sv(nsplit$direct.random$lower[idx[1]])
        d_hi  <- sv(nsplit$direct.random$upper[idx[1]])
        i_lo  <- sv(nsplit$indirect.random$lower[idx[1]])
        i_hi  <- sv(nsplit$indirect.random$upper[idx[1]])
        # netmeta v3.x: SIDE p-values are in compare.random$p
        p_val <- sv(nsplit$compare.random$p[idx[1]])
        nma_lo <- sv(cr$te_df$lower[i])
        nma_hi <- sv(cr$te_df$upper[i])

        tagList(
          path_text,
          p(style = "margin:2px 0;",
            "NMA 95% CI", ci_unit_6, ": [", fv6(nma_lo), ", ", fv6(nma_hi), "]"),
          if (!is.na(d_lo)) p(style = "margin:2px 0;",
            "Direct 95% CI", ci_unit_6, ": [", fv6(d_lo), ", ", fv6(d_hi), "]"),
          if (!is.na(i_lo)) p(style = "margin:2px 0;",
            "Indirect 95% CI", ci_unit_6, ": [", fv6(i_lo), ", ", fv6(i_hi), "]"),
          if (!is.na(p_val)) p(style = "margin:2px 0;",
            "SIDE p-value: ", strong(round(p_val, 3)))
        )
      })
    })
    go_to_domain1 <- function() show_view("d1")
    go_to_domain2 <- function() show_view("d2")
    go_to_domain3 <- function() show_view("d3")

    return(list(
      nma_result = nma_result,
      cinema_results = cinema_results,
      decision_log = decision_log,
      algorithm = algorithm,
      review_queue = review_queue,
      confirmed = confirmed,
      confidence_choice = function(i) cinema_results()$merged$confidence[i],
      input_id = ns,
      set_robmen     = set_robmen,
      go_to_domain1  = go_to_domain1,
      go_to_domain2  = go_to_domain2,
      go_to_domain3  = go_to_domain3
    ))
  })
}

# =============================================================================
# HELPER FUNCTIONS  (Nikolakopoulou 2020 CINeMA algorithms)
# =============================================================================

# %||% / get_contrib_matrix defined in utils.R

# ----------------------------------------------------------------------------
# build_study_iv_table: tag each pairwise row with its canonical (alphabetical)
# direct comparison key and inverse-variance share within that direct comp.
# Used to decompose comparison-level contribution down to study level.
# ----------------------------------------------------------------------------
build_study_iv_table <- function(df) {
  df %>%
    mutate(
      direct_key = paste(pmin(t1, t2), pmax(t1, t2), sep = ":"),
      iv_w       = 1 / (se ^ 2)
    ) %>%
    group_by(direct_key) %>%
    mutate(iv_share = iv_w / sum(iv_w, na.rm = TRUE)) %>%
    ungroup()
}

# ----------------------------------------------------------------------------
# study_contrib_per_target: for one NMA target comparison, return df rows
# annotated with study_contrib = cm[target, direct_of(study)] * iv_share.
# Returns NULL if the target row is not in the contribution matrix.
# ----------------------------------------------------------------------------
study_contrib_per_target <- function(df_iv, cm, target_t1, target_t2) {
  row_idx <- find_cm_row(cm, target_t1, target_t2)
  if (is.na(row_idx)) return(NULL)
  contr_row <- cm[row_idx, ]
  cn <- names(contr_row)

  # cm column names use ":" with alphabetical ordering. direct_key already
  # canonical; fall back to reverse just in case.
  direct_contrib <- vapply(df_iv$direct_key, function(k) {
    if (k %in% cn) return(as.numeric(contr_row[[k]]))
    parts <- strsplit(k, ":", fixed = TRUE)[[1]]
    if (length(parts) == 2) {
      rev_k <- paste(parts[2], parts[1], sep = ":")
      if (rev_k %in% cn) return(as.numeric(contr_row[[rev_k]]))
    }
    0
  }, numeric(1))

  df_iv$direct_contrib <- direct_contrib
  df_iv$study_contrib  <- direct_contrib * df_iv$iv_share
  df_iv
}

# ----------------------------------------------------------------------------
# aggregate_wsb_studies: aggregate study-level rob/indirectness scores (0-2)
# weighted by per-study contribution to a target NMA comparison.
# Returns one of "No concerns" / "Some concerns" / "Major concerns" / "Not assessed".
# ----------------------------------------------------------------------------
aggregate_wsb_studies <- function(scores, weights, rule = "average") {
  ok <- !is.na(scores) & !is.na(weights) & weights > 0
  if (!any(ok) || sum(weights[ok]) < 0.001) return("Not assessed")
  s <- scores[ok]
  w <- weights[ok] / sum(weights[ok])

  num <- switch(rule,
    average  = floor(weighted.mean(s, w) + 0.5) + 1L,
    majority = {
      cat <- pmax(1L, pmin(3L, as.integer(floor(s + 0.5)) + 1L))
      totals <- vapply(1:3, function(c) sum(w[cat == c]), numeric(1))
      max(which(totals == max(totals)))
    },
    highest  = floor(max(s) + 0.5) + 1L,
    floor(weighted.mean(s, w) + 0.5) + 1L
  )
  num <- max(1L, min(3L, as.integer(num)))
  c("No concerns", "Some concerns", "Major concerns")[num]
}

# rob_num_to_label: 0/1/2 → "Low" / "Some concerns" / "High". Used by charts.
rob_num_to_label <- function(r) {
  c("Low", "Some concerns", "High")[pmax(1L, pmin(3L, as.integer(r) + 1L))]
}

# ----------------------------------------------------------------------------
# find_cm_row: locate a comparison in the contribution matrix.
# Tries both t1:t2 and t2:t1 with multiple separator formats.
# ----------------------------------------------------------------------------
find_cm_row <- function(cm, t1, t2) {
  seps <- c(":", " vs ", " - ", " ")
  for (sep in seps) {
    opts <- c(paste(t1, t2, sep = sep), paste(t2, t1, sep = sep))
    idx  <- which(rownames(cm) %in% opts)
    if (length(idx) > 0) return(idx[1])
  }
  for (i in seq_len(nrow(cm))) {
    rn <- rownames(cm)[i]
    if (grepl(t1, rn, fixed = TRUE) && grepl(t2, rn, fixed = TRUE)) return(i)
  }
  NA_integer_
}

# ----------------------------------------------------------------------------
# aggregate_wsb: contribution-weighted ROB aggregation. Only the sensitivity-
# based Domain 1 path uses this (rule="highest"); the contribution-weighted
# default path uses aggregate_wsb_studies() above.
# ----------------------------------------------------------------------------
aggregate_wsb <- function(scores, weights, rule) {
  valid <- !is.na(scores) & weights > 0.001
  if (sum(valid) == 0) return("Not assessed")
  s <- scores[valid]; w <- weights[valid]
  # Round fractional means to nearest integer category (1/2/3) before majority/highest
  s_int <- pmax(1L, pmin(3L, as.integer(floor(s + 0.5))))

  num <- switch(rule,
    average = round(weighted.mean(s, w)),
    majority = {
      # Sum contribution weights per integer category; ties → most severe wins
      totals <- sapply(1:3, function(c) sum(w[s_int == c]))
      max(which(totals == max(totals)))
    },
    highest = max(s_int)
  )
  num <- max(1L, min(3L, as.integer(num)))
  c("No concerns", "Some concerns", "Major concerns")[num]
}


# ----------------------------------------------------------------------------
# Domain 1: Within-study bias (per-study, contribution-weighted)
# ----------------------------------------------------------------------------
# For each NMA target comparison, decompose the comparison-level contribution
# matrix down to study level by IV weight within each direct comparison, then
# aggregate study rob (0=low, 1=some, 2=high) under the chosen rule.
compute_domain1_wsb <- function(comps, contrib, df, rule = "average") {
  comp_labels <- paste(comps$t1, comps$t2, sep = " vs ")
  cm <- get_contrib_matrix(contrib)
  if (is.null(cm)) {
    return(data.frame(comparison = comp_labels,
                      domain1    = rep("Not assessed", nrow(comps)),
                      stringsAsFactors = FALSE))
  }

  rob_score   <- c("low" = 0, "some concerns" = 1, "high" = 2)
  df$rob_num  <- rob_score[as.character(df$rob)]
  df_iv       <- build_study_iv_table(df)

  results <- vapply(seq_len(nrow(comps)), function(i) {
    sc <- study_contrib_per_target(df_iv, cm, comps$t1[i], comps$t2[i])
    if (is.null(sc)) return("Not assessed")
    aggregate_wsb_studies(sc$rob_num, sc$study_contrib, rule)
  }, character(1))

  data.frame(comparison = comp_labels, domain1 = results,
             stringsAsFactors = FALSE)
}

# judge_rob_direct_sens() lives in inst/app/modules/_d1_sens_judge.R so it
# can be sourced standalone from tests without loading shiny/DT/plotly.
# app.R sources that file before this one.

# ----------------------------------------------------------------------------
# Domain 1 (Sensitivity-based, network level): apply judge_rob_direct_sens()
# to each direct comparison, then roll up to network comparisons via the
# existing aggregate_wsb() with rule="highest" (the agg_rule UI input is
# intentionally ignored here — direction is already encoded at the direct
# level, so network roll-up is a pure severity-max).
# ----------------------------------------------------------------------------
compute_domain1_wsb_sens <- function(comps, contrib, df,
                                     inf_threshold = 0.10,
                                     small_values  = NULL) {
  comp_labels <- paste(comps$t1, comps$t2, sep = " vs ")
  cm <- get_contrib_matrix(contrib)
  if (is.null(cm)) {
    return(data.frame(comparison = comp_labels,
                      domain1    = rep("Not assessed", nrow(comps)),
                      stringsAsFactors = FALSE))
  }

  # processed_data exposes the pairwise effect under "y"/"se" (Module A
  # convention); netmeta-style pairs use "TE"/"seTE". Pick whichever exists.
  te_col <- if ("TE"   %in% names(df)) "TE"   else if ("y"  %in% names(df)) "y"  else NA_character_
  se_col <- if ("seTE" %in% names(df)) "seTE" else if ("se" %in% names(df)) "se" else NA_character_

  num_map  <- c(no = 1L, some_concerns = 2L, serious = 3L)
  judgments <- new.env(hash = TRUE, parent = emptyenv())
  pairs_tab <- unique(rbind(
    data.frame(a = df$t1, b = df$t2, stringsAsFactors = FALSE),
    data.frame(a = df$t2, b = df$t1, stringsAsFactors = FALSE)
  ))
  for (i in seq_len(nrow(pairs_tab))) {
    a <- pairs_tab$a[i]; b <- pairs_tab$b[i]
    sub <- df[(df$t1 == a & df$t2 == b) | (df$t1 == b & df$t2 == a), , drop = FALSE]
    if (nrow(sub) == 0) next
    te_vec <- if (!is.na(te_col)) sub[[te_col]] else rep(NA_real_, nrow(sub))
    se_vec <- if (!is.na(se_col)) sub[[se_col]] else rep(NA_real_, nrow(sub))
    j <- judge_rob_direct_sens(
      rob_vec       = as.character(sub$rob),
      te_vec        = te_vec,
      se_vec        = se_vec,
      inf_threshold = inf_threshold,
      small_values  = small_values
    )
    judgments[[paste(a, b, sep = ":")]] <- j
  }

  results <- sapply(seq_len(nrow(comps)), function(i) {
    row_idx <- find_cm_row(cm, comps$t1[i], comps$t2[i])
    if (is.na(row_idx)) return("Not assessed")
    contr <- cm[row_idx, ]; contr <- contr[contr > 0.001]
    if (length(contr) == 0) return("Not assessed")
    scores <- sapply(names(contr), function(lbl) {
      j <- judgments[[lbl]]
      if (is.null(j)) {
        # Try reverse ordering "B:A"
        parts <- strsplit(lbl, ":", fixed = TRUE)[[1]]
        if (length(parts) == 2) {
          j <- judgments[[paste(parts[2], parts[1], sep = ":")]]
        }
      }
      if (is.null(j)) NA_real_ else as.numeric(num_map[[j]])
    })
    aggregate_wsb(scores, contr, rule = "highest")
  })

  data.frame(comparison = comp_labels, domain1 = results,
             stringsAsFactors = FALSE)
}

# ----------------------------------------------------------------------------
# Domain 3: Indirectness (per-study, contribution-weighted)
# ----------------------------------------------------------------------------
compute_domain3_indirectness <- function(comps, contrib, df, rule = "average") {
  comp_labels <- paste(comps$t1, comps$t2, sep = " vs ")
  cm <- get_contrib_matrix(contrib)
  if (is.null(cm)) {
    return(data.frame(comparison = comp_labels,
                      domain3    = rep("Not assessed", nrow(comps)),
                      stringsAsFactors = FALSE))
  }

  indir_score   <- c("low" = 0, "some concerns" = 1, "high" = 2)
  df$indir_num  <- indir_score[as.character(df$indirectness)]
  df_iv         <- build_study_iv_table(df)

  results <- vapply(seq_len(nrow(comps)), function(i) {
    sc <- study_contrib_per_target(df_iv, cm, comps$t1[i], comps$t2[i])
    if (is.null(sc)) return("Not assessed")
    aggregate_wsb_studies(sc$indir_num, sc$study_contrib, rule)
  }, character(1))

  data.frame(comparison = comp_labels, domain3 = results,
             stringsAsFactors = FALSE)
}

# ----------------------------------------------------------------------------
# count_zone_crossings: count how many zone boundaries (±delta) a CI or PrI crosses.
# ----------------------------------------------------------------------------
count_zone_crossings <- function(lo, hi, delta) {
  if (any(is.na(c(lo, hi, delta))) || delta <= 0) return(0L)
  d <- abs(delta)
  sum(c(-d, d) > lo & c(-d, d) < hi)
}

# ----------------------------------------------------------------------------
# count_common_zones: count zones shared by the direct CI and indirect CI.
# ----------------------------------------------------------------------------
count_common_zones <- function(d_lo, d_hi, i_lo, i_hi, delta) {
  if (any(is.na(c(d_lo, d_hi, i_lo, i_hi)))) return(NA_integer_)
  d  <- abs(delta)
  ov <- function(lo, hi, z1, z2) lo < z2 && hi > z1
  zones <- list(c(-Inf, -d), c(-d, d), c(d, Inf))
  sum(sapply(zones, function(z)
    ov(d_lo, d_hi, z[1], z[2]) && ov(i_lo, i_hi, z[1], z[2])))
}

# ----------------------------------------------------------------------------
# Domain 4: Imprecision — zone-based (Nikolakopoulou 2020)
#   No concerns    — Zone A (CI entirely in beneficial direction) or Zone B (equivalence zone)
#   Some concerns  — CI includes null but does not reach Zone C
#   Major concerns — CI extends into Zone C (unfavourable direction)
# ----------------------------------------------------------------------------
compute_domain4_imprecision <- function(comps, net, model_type, delta) {
  comp_labels <- paste(comps$t1, comps$t2, sep = " vs ")
  te_mat    <- if (model_type == "random") net$TE.random    else net$TE.common
  lower_mat <- if (model_type == "random") net$lower.random else net$lower.common
  upper_mat <- if (model_type == "random") net$upper.random else net$upper.common
  d <- abs(delta)

  results <- sapply(seq_len(nrow(comps)), function(i) {
    te <- tryCatch(te_mat[comps$t1[i], comps$t2[i]],    error = function(e) NA_real_)
    lo <- tryCatch(lower_mat[comps$t1[i], comps$t2[i]], error = function(e) NA_real_)
    hi <- tryCatch(upper_mat[comps$t1[i], comps$t2[i]], error = function(e) NA_real_)
    if (any(is.na(c(te, lo, hi)))) return("Not assessed")

    if (te < 0) {
      in_fav   <- hi < -d
      in_unfav <- hi > d
    } else {
      in_fav   <- lo > d
      in_unfav <- lo < -d
    }
    in_equiv <- lo >= -d && hi <= d

    if (in_fav || in_equiv) "No concerns"
    else if (!in_unfav)     "Some concerns"
    else                    "Major concerns"
  })

  data.frame(comparison = comp_labels, domain4 = unname(results),
             stringsAsFactors = FALSE)
}

# ----------------------------------------------------------------------------
# Domain 5: Heterogeneity — zone crossing (Nikolakopoulou 2020)
#   PrI crossings − CI crossings = 0 → No concerns
#                               = 1 → Some concerns
#                               = 2 → Major concerns
#   Common-effects model: No concerns (τ² = 0)
# ----------------------------------------------------------------------------
compute_domain5_heterogeneity <- function(comps, net, model_type, delta) {
  comp_labels <- paste(comps$t1, comps$t2, sep = " vs ")

  if (model_type == "common") {
    return(data.frame(comparison = comp_labels,
                      domain5    = rep("No concerns", nrow(comps)),
                      stringsAsFactors = FALSE))
  }

  has_predict <- !is.null(net$lower.predict) && is.matrix(net$lower.predict)
  rating_map  <- c("No concerns", "Some concerns", "Major concerns")

  results <- sapply(seq_len(nrow(comps)), function(i) {
    lo_ci <- tryCatch(net$lower.random[comps$t1[i], comps$t2[i]], error = function(e) NA_real_)
    hi_ci <- tryCatch(net$upper.random[comps$t1[i], comps$t2[i]], error = function(e) NA_real_)
    if (any(is.na(c(lo_ci, hi_ci)))) return("Not assessed")

    ci_cross <- count_zone_crossings(lo_ci, hi_ci, delta)
    if (!has_predict) return(rating_map[min(ci_cross + 1L, 3L)])

    lo_pri <- tryCatch(net$lower.predict[comps$t1[i], comps$t2[i]], error = function(e) NA_real_)
    hi_pri <- tryCatch(net$upper.predict[comps$t1[i], comps$t2[i]], error = function(e) NA_real_)
    if (any(is.na(c(lo_pri, hi_pri)))) return(rating_map[min(ci_cross + 1L, 3L)])

    pri_cross <- count_zone_crossings(lo_pri, hi_pri, delta)
    diff     <- max(0L, pri_cross - ci_cross)
    rating_map[min(diff + 1L, 3L)]
  })

  data.frame(comparison = comp_labels, domain5 = unname(results),
             stringsAsFactors = FALSE)
}

# ----------------------------------------------------------------------------
# Domain 6: Incoherence — two-step (Nikolakopoulou 2020)
#   Step 1: SIDE p > 0.10 → No concerns
#   Step 2: p ≤ 0.10 → count zones shared by direct and indirect CIs
#           3 → No concerns; 2 → Some concerns; ≤1 → Major concerns
#   No direct evidence: global design-by-treatment test (decomp.design)
# ----------------------------------------------------------------------------
compute_domain6_incoherence <- function(comps, nsplit, net, delta) {
  comp_labels <- paste(comps$t1, comps$t2, sep = " vs ")

  # ----------------------------------------------------------------
  # Global rating via design-by-treatment interaction test (decomp.design).
  # Closed-loop absent or test cannot be computed → Major concerns
  # (CINeMA spec; cannot rule out incoherence without a test).
  # Returns list(rating, p, path) so the per-comparison loop can surface
  # the underlying judgement route in the UI.
  # ----------------------------------------------------------------
  global <- "Unavailable"
  global_info <- tryCatch({
    decomp <- decomp.design(net)
    q_obj  <- decomp$Q.inc.random
    if (is.null(q_obj)) {
      list(rating = "Major concerns", p = NA_real_,
           path = "closed loops absent")
    } else {
      extract_p <- function(obj) {
        for (nm in c("p", "pval", "p.value", "Pval")) {
          v <- suppressWarnings(as.numeric(obj[[nm]]))
          if (length(v) > 0 && !is.na(v[1])) return(v[1])
        }
        NA_real_
      }
      p <- extract_p(q_obj)
      if (!is.na(p) && length(q_obj$Q)) global <- sprintf("Q = %.3g, p = %.3g", q_obj$Q, p)
      r <- if (is.na(p))           "Major concerns"
           else if (p > 0.10)      "No concerns"
           else if (p > 0.05)      "Some concerns"
           else                    "Major concerns"
      list(rating = r, p = p, path = "global design-by-treatment test")
    }
  }, error = function(e) list(rating = "Major concerns", p = NA_real_,
                              path = "closed loops absent"))
  global_rating <- global_info$rating

  safe_val <- function(x) {
    v <- tryCatch(x, error = function(e) NA_real_)
    if (length(v) == 0) NA_real_ else v
  }

  global_row <- function() list(rating = global_info$rating,
                                p = global_info$p, path = global_info$path)

  results_list <- lapply(seq_len(nrow(comps)), function(i) {
    if (is.null(nsplit)) return(global_row())

    t1   <- comps$t1[i]; t2 <- comps$t2[i]
    lbls <- nsplit$comparison
    idx  <- which(lbls == paste(t1, t2, sep = ":") |
                  lbls == paste(t2, t1, sep = ":"))
    if (length(idx) == 0) return(global_row())

    d_te <- safe_val(nsplit$direct.random$TE[idx[1]])
    i_te <- safe_val(nsplit$indirect.random$TE[idx[1]])
    has_direct   <- !is.na(d_te)
    has_indirect <- !is.na(i_te)

    if (!(has_direct && has_indirect)) return(global_row())

    p_side <- tryCatch({
      v <- nsplit$compare.random$p[idx[1]]
      if (length(v) == 0) NA_real_ else as.numeric(v)
    }, error = function(e) NA_real_)
    if (is.na(p_side))
      return(global_row())
    if (p_side > 0.10)
      return(list(rating = "No concerns", p = p_side, path = "SIDE test"))

    d_lo <- safe_val(nsplit$direct.random$lower[idx[1]])
    d_hi <- safe_val(nsplit$direct.random$upper[idx[1]])
    i_lo <- safe_val(nsplit$indirect.random$lower[idx[1]])
    i_hi <- safe_val(nsplit$indirect.random$upper[idx[1]])

    n_common <- count_common_zones(d_lo, d_hi, i_lo, i_hi, delta)

    rating <- if (is.na(n_common))    "Some concerns"
              else if (n_common >= 3) "No concerns"
              else if (n_common == 2) "Some concerns"
              else                    "Major concerns"
    list(rating = rating, p = p_side, path = "SIDE test")
  })

  data.frame(
    comparison = comp_labels,
    domain6    = vapply(results_list, `[[`, character(1), "rating"),
    global     = global,
    d6_path    = vapply(results_list, `[[`, character(1), "path"),
    d6_p       = vapply(results_list,
                        function(x) as.numeric(x$p %||% NA_real_),
                        numeric(1)),
    stringsAsFactors = FALSE
  )
}

# ----------------------------------------------------------------------------
# compute_auto_confidence: D1-D6 → suggested confidence level.
#
# algorithm = "standard" (Nikolakopoulou 2020):
#   Some concerns = -1, Major concerns = -2.
#   Anti-double-counting: D4 (imprecision), D5 (heterogeneity), and D6 (incoherence)
#   are grouped together — only the single most-severe downgrade among D4/D5/D6 counts.
#   D1, D2, D3 each contribute independently.
#
# algorithm = "fractional":
#   Some concerns = -1/3, Major concerns = -1. Sum all 6 domains.
#   Round to nearest integer (round-half-away-from-zero). No anti-double-counting.
# ----------------------------------------------------------------------------
compute_auto_confidence <- function(domains, algorithm = "standard") {

  if (algorithm == "fractional") {
    dg_frac_map <- c("No concerns" = 0, "Some concerns" = -1/3,
                     "Major concerns" = -1, "Not assessed" = 0)
    safe_frac <- function(x) {
      v <- dg_frac_map[as.character(x)]
      if (is.na(v)) 0 else v
    }
    total_dg <- safe_frac(domains$within_study_bias) +
                safe_frac(domains$reporting_bias)     +
                safe_frac(domains$indirectness)       +
                safe_frac(domains$imprecision)        +
                safe_frac(domains$heterogeneity)      +
                safe_frac(domains$incoherence)
    # Round half away from zero
    total_dg_int <- as.integer(floor(total_dg + 0.5))
    score <- max(1L, min(4L, 4L + total_dg_int))
    return(c("Very low", "Low", "Moderate", "High")[score])
  }

  # Algorithm ① standard
  dg_map <- c("No concerns" = 0L, "Some concerns" = -1L,
               "Major concerns" = -2L, "Not assessed" = 0L)

  safe_dg <- function(x) {
    v <- dg_map[as.character(x)]
    if (is.na(v)) 0L else as.integer(v)
  }

  dg_d1 <- safe_dg(domains$within_study_bias)
  dg_d2 <- safe_dg(domains$reporting_bias)
  dg_d3 <- safe_dg(domains$indirectness)
  dg_d4 <- safe_dg(domains$imprecision)
  dg_d5 <- safe_dg(domains$heterogeneity)
  dg_d6 <- safe_dg(domains$incoherence)

  # Anti-double-count D4/D5/D6 as one group: only the most severe counts
  dg_d456 <- min(dg_d4, dg_d5, dg_d6)

  total_dg <- dg_d1 + dg_d2 + dg_d3 + dg_d456
  score    <- max(1L, min(4L, 4L + total_dg))
  c("Very low", "Low", "Moderate", "High")[score]
}
