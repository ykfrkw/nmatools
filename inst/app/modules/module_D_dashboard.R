# =============================================================================
# Module D: Dashboard & Export
# =============================================================================
# PURPOSE:
#   Stage 4 "Figures & export": preview and tune the league table, forest plot and
#   network graph, then download the chosen bundles as one ZIP.
#
# INPUTS:
#   cinema_module  — returned by moduleB_server()
#   robmen_module  — returned by moduleC_server()
#
# NOTES:
#   "Confidence" column = manually set value if provided, else suggested_confidence.
#   Override reasons from D1-D6 are included in Word/Excel exports.
#   Excel export requires openxlsx:  install.packages("openxlsx")
# =============================================================================

library(shiny)
library(DT)
library(dplyr)
library(ggplot2)

.HAS_OPENXLSX <- requireNamespace("openxlsx", quietly = TRUE)

# --------------------------------------------------------------------------
# UI FUNCTION
# --------------------------------------------------------------------------
moduleD_palette_ui <- function(id) {
  radioButtons(NS(id, "palette"), "Colour set",
               c("Pastel" = "pastel", "Classic" = "classic"), inline = TRUE)
}

# netgraph uses a square plotting region. Reserve both flanks for outward labels
# before scaling the entire preview to the available column width.
NETGRAPH_PREVIEW_WIDTH_PX <- 640
NETGRAPH_PREVIEW_HEIGHT_PX <- 380

moduleD_algorithm_ui <- function(id) {
  selectInput(
    NS(id, "algo"), "Downgrade algorithm",
    choices = c(
      "Standard: Some = -1, Major = -2; Imprecision, Heterogeneity and Incoherence counted once" = "standard",
      "Fractional: Some = -1/3, Major = -1, summed and rounded" = "fractional"
    ),
    selected = "standard", width = "100%"
  )
}

# Figure kinds on the left of the screen; phase 1 has three.
EXPORT_FIGURES <- c(
  "League table" = "league",
  "Forest plot" = "forest",
  "Network graph" = "netgraph"
)

show_when_figure <- function(ns, figure_id, ...) {
  conditionalPanel(sprintf("input['%s'] === '%s'", ns("figure"), figure_id), ...)
}

moduleD_settings_ui <- function(id) {
  ns <- NS(id)
  tagList(
    conditionalPanel(sprintf("input['%s'] !== 'forest'", ns("figure")),
      div(class = "export-settings", moduleD_palette_ui(id))),
    show_when_figure(ns, "league",
      div(class = "export-settings",
        selectInput(ns("league_sort"), "Order of treatments",
          c("Alphabetic" = "alpha", "P-score (best first)" = "pscore",
            "P-score (worst first)" = "pscore_reverse"))
      )),
    show_when_figure(ns, "forest",
      div(class = "export-settings",
        uiOutput(ns("forest_ref_picker")),
        selectInput(ns("forest_sort"), "Order of treatments",
          FOREST_SORT_CHOICES),
        # The grid fills two columns in order: keep each pair on one row.
        uiOutput(ns("forest_smlab_input")),
        sliderInput(ns("forest_fontsize"), "Font size (pt)", 5, 18, 10, step = 0.5),
        textInput(ns("forest_label_left"), "Label: favours left", ""),
        textInput(ns("forest_label_right"), "Label: favours right", ""),
        numericInput(ns("forest_xlim_lo"), "x-axis minimum (blank = auto)", NA),
        numericInput(ns("forest_xlim_hi"), "x-axis maximum (blank = auto)", NA),
        checkboxInput(ns("forest_log_scale"), "Log x-axis (OR / RR)", TRUE),
        checkboxInput(ns("forest_show_n"), "Show total N", TRUE),
        checkboxInput(ns("forest_show_k"), "Show number of studies", FALSE),
        checkboxInput(ns("forest_print_hetstat"), "Show heterogeneity row", FALSE)
      )),
    show_when_figure(ns, "netgraph",
      div(class = "export-settings",
        selectInput(ns("netgraph_seq"), "Order of treatments",
          c("Optimal (fewest crossings)" = "optimal", "Alphabetic" = "alphabetic")),
        selectInput(ns("netgraph_node_size"), "Node size",
          c("Total sample size" = "n", "Number of studies" = "k", "Equal" = "equal")),
        selectInput(ns("netgraph_edge_width"), "Edge thickness",
          c("Number of trials" = "number.of.studies", "Inverse variance" = "se.fixed",
            "Equal" = "equal")),
        selectInput(ns("netgraph_edge_color"), "Edge colour",
          c("CINeMA confidence" = "cinema", "Within-study bias" = "wsb",
            "Monochrome" = "mono")),
        sliderInput(ns("netgraph_rotate"), "Rotation (degrees)", -180, 180, 0, step = 5),
        sliderInput(ns("netgraph_scale"), "Line and node size",
                    NETGRAPH_SCALE_RANGE[1], NETGRAPH_SCALE_RANGE[2],
                    NETGRAPH_SCALE_DEFAULT, step = 0.1, post = "x"),
        sliderInput(ns("netgraph_edge_label_pos"), "Edge-label position",
                    0.1, 0.9, 0.45, step = 0.05),
        checkboxInput(ns("netgraph_show_labels"), "Show treatment labels", TRUE),
        checkboxInput(ns("netgraph_edge_label"), "Show number of studies on edges", TRUE)
      ))
  )
}

# The same text citation("nmatools") prints, read from inst/CITATION.
build_nmatools_citation <- function() {
  text <- tryCatch(format(utils::citation("nmatools"), style = "text"),
                   error = function(e) NULL)
  url <- "https://github.com/ykfrkw/nmatools"
  if (is.null(text)) text <- "Furukawa Y. nmatools: Network Meta-Analysis Tools. R package."
  body <- trimws(sub("[,.]? *<?https?://[^ ]*$", "", gsub("\n", " ", gsub("_", "", paste(text, collapse = " ")))))
  tagList(gsub(" +", " ", paste0(body, ". ")), tags$a(url, href = url, target = "_blank"))
}

moduleD_ui <- function(id) {
  ns <- NS(id)

  tagList(
    uiOutput(ns("review_warning")),
    div(class = "export-layout",
      tags$nav(`aria-label` = "Figure type",
        h3("Figures"),
        radioButtons(ns("figure"), NULL, EXPORT_FIGURES, selected = "league")
      ),
      tags$section(class = "export-centre",
        h3("Preview"),
        show_when_figure(ns, "league",
          p("Each cell compares the column treatment with the row treatment."),
          uiOutput(ns("league_table_ui"))),
        show_when_figure(ns, "forest", uiOutput(ns("forest_plot_ui"))),
        show_when_figure(ns, "netgraph", uiOutput(ns("netgraph_plot_ui"))),
        h3("Settings", class = "export-settings-title"),
        moduleD_settings_ui(id)
      ),
      tags$aside(class = "export-bundle",
        h3("Export"),
        build_export_bundle_ui(ns("bundles")),
        checkboxInput(ns("save_to_env"), "Also save the results to my R session", FALSE),
        downloadButton(ns("dl_bundle"), "Download ZIP", class = "btn btn-primary"),
        tags$a(class = "stuck-link", href = get_stuck_issue_url(), target = "_blank",
               rel = "noopener", "Stuck? Tell us in one line")
      )
    ),
    tags$footer(class = "export-citations",
      h3("Please cite"),
      tags$ol(
        tags$li(build_nmatools_citation()),
        tags$li(
          "Nikolakopoulou A, Higgins JPT, Papakonstantinou T, et al. CINeMA: An approach for",
          " assessing confidence in the results of a network meta-analysis.",
          em(" PLoS Med."), " 2020;17(4):e1003082. ",
          tags$a("doi:10.1371/journal.pmed.1003082",
                 href = "https://doi.org/10.1371/journal.pmed.1003082", target = "_blank")
        ),
        tags$li(
          "Chiocchia V, Nikolakopoulou A, Higgins JPT, et al. ROB-MEN: a tool to assess risk of",
          " bias due to missing evidence in network meta-analysis.",
          em(" BMC Med."), " 2021;19(1):304. ",
          tags$a("doi:10.1186/s12916-021-02166-3",
                 href = "https://doi.org/10.1186/s12916-021-02166-3", target = "_blank")
        )
      )
    )
  )
}

# --------------------------------------------------------------------------
# Pure builder so the warning can be tested without a session.
build_review_warning <- function(ns, n_open) {
  if (!isTRUE(n_open > 0)) return(NULL)
  div(class = "review-warning", role = "alert",
    h2("CINeMA / ROB-MEN is not finished"),
    p(sprintf("%s still need your judgement. Figures made now would show unchecked ratings.",
              pluralise(n_open, "item"))),
    actionButton(ns("goto_review"), "Check CINeMA / ROB-MEN first", class = "btn-primary"))
}

# SERVER FUNCTION
# --------------------------------------------------------------------------
moduleD_server <- function(id, cinema_module, robmen_module,
                           nma_settings_r = NULL, go_to_cinema = NULL) {

  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$review_warning <- renderUI({
      n_open <- tryCatch(nrow(cinema_module$review_queue()), error = function(e) 0L)
      build_review_warning(ns, n_open)
    })
    observeEvent(input$goto_review, {
      if (!is.null(go_to_cinema)) go_to_cinema()
    })

    # ------------------------------------------------------------------
    # Helper: compute total N per treatment from pairwise data
    # ------------------------------------------------------------------
    compute_trt_n <- function(df_raw) {
      if (is.null(df_raw)) return(NULL)
      has_n1n2 <- all(c("n1", "n2") %in% names(df_raw))
      has_n    <- "n" %in% names(df_raw) && any(!is.na(df_raw$n))
      if (!has_n1n2 && !has_n) return(NULL)

      if (has_n1n2) {
        trt_n <- dplyr::bind_rows(
          data.frame(trt = df_raw$t1, n = df_raw$n1, stringsAsFactors = FALSE),
          data.frame(trt = df_raw$t2, n = df_raw$n2, stringsAsFactors = FALSE)
        )
      } else {
        trt_n <- data.frame(
          trt = c(df_raw$t1, df_raw$t2),
          n   = c(df_raw$n / 2, df_raw$n / 2),
          stringsAsFactors = FALSE
        )
      }
      trt_n %>%
        filter(!is.na(n)) %>%
        group_by(trt) %>%
        summarise(total_n = sum(n, na.rm = TRUE), .groups = "drop") %>%
        { stats::setNames(.$total_n, .$trt) }
    }

    # ------------------------------------------------------------------
    # Helper: build netmetaviz-compatible data frame
    # ------------------------------------------------------------------
    nmv_cinema_df <- reactive({
      merged <- cinema_merged()
      req(!is.null(merged))

      data.frame(
        Comparison                    = gsub(" vs ", ":", merged$comparison),
        `Number of studies`           = merged$n_studies,
        `Within-study bias`           = merged$within_study_bias,
        `Reporting bias`              = merged$reporting_bias,
        Indirectness                  = merged$indirectness,
        Imprecision                   = merged$imprecision,
        Heterogeneity                 = merged$heterogeneity,
        Incoherence                   = merged$incoherence,
        `Confidence rating`           = ifelse(nzchar(merged$confidence),
                                               merged$confidence,
                                               merged$suggested_confidence),
        `Reason(s) for downgrading`   = ifelse(
          "downgrade_reason" %in% names(merged),
          merged$downgrade_reason, ""
        ),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    })

    # ------------------------------------------------------------------
    # Active colour palette (switches between classic and pastel)
    # ------------------------------------------------------------------
    current_palette <- reactive({
      pal_name <- input$palette %||% "pastel"
      .NMV_PALETTES[[pal_name]] %||% .NMV_PALETTES[["pastel"]]
    })

    # ------------------------------------------------------------------
    # Convenience reactives
    # ------------------------------------------------------------------
    cinema_data <- reactive({
      cr <- cinema_module$cinema_results()
      req(!is.null(cr))
      cr
    })

    robmen_data <- reactive({
      tryCatch(robmen_module$robmen_results(), error = function(e) NULL)
    })

    observeEvent(input$algo, {
      cinema_module$algorithm(input$algo)
      record_decision(cinema_module$decision_log, "All comparisons",
                      "Rule: Downgrade algorithm", "standard", input$algo)
    })
    cinema_merged <- reactive(cinema_data()$merged)

    # ------------------------------------------------------------------
    # Summary table: D1-D6 + single Confidence + ROB-MEN
    # Confidence = manually set value if present, else suggested_confidence
    # ------------------------------------------------------------------
    summary_df <- reactive({
      merged <- cinema_merged()
      rb     <- robmen_data()

      out <- merged %>%
        transmute(
          Comparison              = comparison,
          `D1: Within-study bias` = within_study_bias,
          `D2: Reporting bias`    = reporting_bias,
          `D3: Indirectness`      = indirectness,
          `D4: Imprecision`       = imprecision,
          `D5: Heterogeneity`     = heterogeneity,
          `D6: Incoherence`       = incoherence,
          Confidence              = ifelse(nzchar(confidence),
                                           confidence, suggested_confidence)
        )

      out
    })

    # ------------------------------------------------------------------
    # summary_export_pack: Summary table + per-cell colour matrices for
    # Word/Excel export. Body cells coloured by the CINeMA domain rating
    # palette; the Confidence column uses the confidence palette so it
    # visually matches the on-screen Summary Table.
    # ------------------------------------------------------------------
    summary_export_pack <- reactive({
      df <- summary_df()
      n  <- nrow(df)
      bg <- matrix(NA_character_, nrow = n, ncol = ncol(df))
      tx <- matrix(NA_character_, nrow = n, ncol = ncol(df))

      domain_cols <- which(startsWith(names(df), "D"))   # D1: ... D6: ...
      conf_col    <- which(names(df) == "Confidence")

      for (j in domain_cols) {
        for (i in seq_len(n)) {
          v <- df[i, j]
          if (!is.null(v) && !is.na(v) && nzchar(v) && v %in% names(.CINEMA_COL)) {
            bg[i, j] <- unname(.CINEMA_COL[v])
            tx[i, j] <- unname(.CINEMA_TXT[v])
          }
        }
      }
      pal <- current_palette()
      conf_bg_pal  <- pal$conf
      conf_txt_pal <- pal$conf_txt
      if (length(conf_col) == 1) {
        for (i in seq_len(n)) {
          v <- df[i, conf_col]
          if (!is.null(v) && !is.na(v) && nzchar(v) && v %in% names(conf_bg_pal)) {
            bg[i, conf_col] <- unname(conf_bg_pal[v])
            tx[i, conf_col] <- unname(conf_txt_pal[v])
          }
        }
      }
      list(df = df, cell_colors = bg, cell_text_colors = tx)
    })

    # ------------------------------------------------------------------
    # league_export_pack: lower-triangle league table + colour matrices.
    # ------------------------------------------------------------------
    league_order_r <- reactive({
      net <- cinema_data()$net
      sort_choice <- input$league_sort %||% "alpha"
      if (!sort_choice %in% c("pscore", "pscore_reverse")) return(sort(net$trts))
      small_val <- if (!is.null(nma_settings_r))
                     (nma_settings_r()$small_value_desirable %||% "desirable")
                   else "desirable"
      ps_obj <- tryCatch(netrank(net, small.values = small_val), error = function(e) NULL)
      ps <- if (!is.null(ps_obj)) ps_obj$Pscore.random %||% ps_obj$Pscore.common
      if (is.null(ps)) return(sort(net$trts))
      ps <- ps[net$trts]
      net$trts[if (sort_choice == "pscore_reverse") order(ps) else order(-ps)]
    })

    league_export_pack <- reactive({
      cr     <- cinema_data()
      merged <- cinema_merged()
      sm <- if (!is.null(nma_settings_r))
              nma_settings_r()$effect_measure %||%
                tryCatch(cr$net$sm, error = function(e) "")
            else tryCatch(cr$net$sm, error = function(e) "")
      pal <- current_palette()
      build_league_table_df(cr$net, merged, sm = sm,
                            conf_bg  = pal$conf,
                            conf_txt = pal$conf_txt,
                            trts     = league_order_r())
    })

    # ------------------------------------------------------------------
    # robmen_export_pack: ROB-MEN table extracted from moduleC's results.
    # Returns NULL when ROB-MEN has not produced anything yet.
    # ------------------------------------------------------------------
    robmen_export_pack <- reactive({
      rb <- robmen_data()
      df <- build_robmen_export_df(rb)
      if (is.null(df) || nrow(df) == 0) return(NULL)
      list(df = df, cell_colors = NULL, cell_text_colors = NULL)
    })

    # ------------------------------------------------------------------
    # Export data frame: includes per-domain reasons + NE + ROB-MEN
    # ------------------------------------------------------------------
    export_df <- reactive({
      cr     <- cinema_data()
      merged <- cinema_merged()
      te_df  <- cr$te_df
      rb     <- robmen_data()

      domain_labels <- c("D1: Within-study bias", "D2: Reporting bias",
                         "D3: Indirectness", "D4: Imprecision",
                         "D5: Heterogeneity", "D6: Incoherence")
      domain_cols   <- c("within_study_bias", "reporting_bias", "indirectness",
                         "imprecision", "heterogeneity", "incoherence")
      reason_cols   <- paste0(domain_cols, "_reason")

      out <- data.frame(Comparison = merged$comparison, stringsAsFactors = FALSE)

      for (di in seq_along(domain_labels)) {
        out[[domain_labels[di]]] <- merged[[domain_cols[di]]]
        rc   <- reason_cols[di]
        rvals <- if (rc %in% names(merged)) merged[[rc]] else rep("", nrow(merged))
        if (any(nzchar(rvals))) {
          out[[paste0(domain_labels[di], " (reason)")]] <- rvals
        }
      }

      out[["Suggested confidence"]] <- merged$suggested_confidence
      out[["Confidence"]] <- ifelse(nzchar(merged$confidence),
                                    merged$confidence, merged$suggested_confidence)
      if ("downgrade_reason" %in% names(merged)) {
        out[["Confidence reason"]] <- merged$downgrade_reason
      }

      # Network estimates
      te_out <- te_df %>%
        transmute(
          Comparison         = comparison,
          `Effect size (TE)` = round(TE, 4),
          `Lower 95% CI`     = round(lower, 4),
          `Upper 95% CI`     = round(upper, 4)
        )
      out <- left_join(out, te_out, by = "Comparison")

      if (!is.null(rb)) {
        rb_sel <- rb %>% select(Comparison = comparison, `ROB-MEN` = robmen_rating)
        out <- left_join(out, rb_sel, by = "Comparison")
      }
      out
    })

    # ------------------------------------------------------------------
    # OUTPUT: Network graph (base R plot via netmeta::netgraph)
    # ------------------------------------------------------------------
    confidence_edges <- reactive({
      palette <- current_palette()
      if (identical(input$palette, "classic")) palette$conf
      else blend_colours(palette$conf, palette$conf_txt, weight = 0.4)
    })
    output$netgraph_plot_ui <- renderUI({
      tagList(plotOutput(ns("netgraph_plot"), height = "auto"),
        if ((input$netgraph_edge_color %||% "cinema") == "cinema")
          build_edge_legend(confidence_edges()))
    })

    # ------------------------------------------------------------------
    # netgraph_args_r: shared builder (reactive) used by both the inline
    # renderPlot and the dl_netgraph download handler. Returns a flat list
    # ready for do.call(netgraph, ...) plus the chosen plot title.
    #
    # All five user requests for this turn live here:
    #   * seq mapping fix — the dropdown's "alphabetic" value used to be
    #     passed verbatim to netgraph(), which only accepts "optimal" or
    #     a treatment-name vector. Anything else triggered an error and
    #     the previous tryCatch fell back silently to a monochrome plot.
    #     Now we translate "alphabetic" -> sort(net$trts).
    #   * edge_color — separate dropdown (cinema / wsb / mono) controls
    #     how the positional `col` vector is built; "mono" uses a single
    #     dark grey so the user can pick that explicitly rather than
    #     getting it as a silent error fallback.
    #   * rotate — wired to netgraph()'s rotate arg (degrees).
    #   * pos.number.of.studies — wired to the slider so the user can
    #     nudge labels off overlaps.
    #   * Both inline AND export use this same builder so the downloaded
    #     PNG always matches what's on screen.
    # ------------------------------------------------------------------
    netgraph_args_r <- reactive({
      cr <- tryCatch(cinema_data(), error = function(e) NULL)
      req(!is.null(cr), !is.null(cr$net))

      net    <- cr$net
      merged <- cinema_merged()
      n_trts <- length(net$trts)
      df_raw <- tryCatch(cr$df, error = function(e) NULL)

      # ---- Edge colours ------------------------------------------------
      # Build a per-comparison key-->rating lookup that works for either
      # ordering of the pair (the merged table uses one canonical order;
      # net$comparisons might use the other).
      build_lookup <- function(values) {
        out <- list()
        for (i in seq_along(values)) {
          parts <- strsplit(merged$comparison[i], " vs ")[[1]]
          if (length(parts) == 2) {
            out[[paste(parts[1], parts[2], sep = ":")]] <- values[i]
            out[[paste(parts[2], parts[1], sep = ":")]] <- values[i]
          }
        }
        out
      }

      net_comps <- if (!is.null(net$comparisons)) {
        net$comparisons
      } else {
        trts_sorted <- sort(net$trts)
        nt <- length(trts_sorted)
        comps_fb <- character()
        for (ii in seq_len(nt - 1))
          for (jj in seq(ii + 1, nt))
            comps_fb <- c(comps_fb,
                          paste(trts_sorted[ii], trts_sorted[jj], sep = ":"))
        comps_fb
      }

      pal         <- current_palette()
      ec_choice   <- input$netgraph_edge_color %||% "cinema"

      if (identical(ec_choice, "mono")) {
        edge_cols <- rep("#444444", length(net_comps))
        ec_label  <- "monochrome"
      } else if (identical(ec_choice, "wsb")) {
        # CINeMA Domain 1 (Within-study bias) ratings live on merged$within_study_bias.
        # Map the three ordinal rating strings to the standard CINeMA palette.
        wsb_pal <- c(
          "No concerns"    = unname(.CINEMA_COL["No concerns"]),
          "Some concerns"  = unname(.CINEMA_COL["Some concerns"]),
          "Major concerns" = unname(.CINEMA_COL["Major concerns"]),
          "Not assessed"   = unname(.CINEMA_COL["Not assessed"])
        )
        wsb_vec <- merged$within_study_bias %||% rep("Not assessed", nrow(merged))
        wsb_vec[!nzchar(wsb_vec)] <- "Not assessed"
        wsb_lookup <- build_lookup(wsb_vec)
        edge_cols <- vapply(net_comps, function(k) {
          v <- wsb_lookup[[k]]
          if (is.null(v) || is.na(v)) return(unname(wsb_pal["Not assessed"]))
          res <- wsb_pal[v]
          if (is.na(res)) unname(wsb_pal["Not assessed"]) else unname(res)
        }, character(1))
        ec_label <- "Within-study bias (Domain 1)"
      } else {
        # CINeMA confidence (default).
        # Pastel fills vanish as thin lines on white; the text colours read as a
        # different palette. A 60:40 blend stays pastel and remains visible.
        conf_col_map <- confidence_edges()
        conf_final <- ifelse(nzchar(merged$confidence),
                             merged$confidence, merged$suggested_confidence)
        conf_final[!nzchar(conf_final)] <- "Not set"
        conf_lookup <- build_lookup(conf_final)
        edge_cols <- vapply(net_comps, function(k) {
          v <- conf_lookup[[k]]
          if (is.null(v) || is.na(v)) return("#BFBFBF")
          res <- conf_col_map[v]
          if (is.na(res)) "#BFBFBF" else unname(res)
        }, character(1))
        ec_label <- "CINeMA confidence"
      }

      # ---- Node size ---------------------------------------------------
      node_mode <- input$netgraph_node_size %||% "n"
      cex_pts <- if (identical(node_mode, "equal")) {
        rep(2.5, n_trts)
      } else if (identical(node_mode, "k")) {
        if (!is.null(df_raw) && all(c("t1", "t2", "studlab") %in% names(df_raw))) {
          k_per <- vapply(net$trts, function(trt) {
            length(unique(df_raw$studlab[df_raw$t1 == trt | df_raw$t2 == trt]))
          }, integer(1))
          r <- range(k_per)
          if (diff(r) > 0) 1.5 + 2.5 * (k_per - r[1]) / diff(r)
          else rep(2.5, n_trts)
        } else rep(2.5, n_trts)
      } else {
        if (!is.null(df_raw) && "n" %in% names(df_raw) && any(!is.na(df_raw$n))) {
          trt_n <- data.frame(
            trt = c(df_raw$t1, df_raw$t2),
            n   = c(df_raw$n / 2, df_raw$n / 2)
          ) %>%
            filter(!is.na(n)) %>%
            group_by(trt) %>%
            summarise(total_n = sum(n, na.rm = TRUE), .groups = "drop")
          raw_sizes <- sapply(net$trts, function(trt) {
            idx <- which(trt_n$trt == trt)
            if (length(idx) > 0) trt_n$total_n[idx] else mean(trt_n$total_n)
          })
          r <- range(raw_sizes)
          if (diff(r) > 0) 1.5 + 2.5 * (raw_sizes - r[1]) / diff(r)
          else rep(2.5, n_trts)
        } else rep(2.5, n_trts)
      }

      # ---- Misc options ------------------------------------------------
      thickness_arg   <- input$netgraph_edge_width %||% "number.of.studies"
      show_labels     <- isTRUE(input$netgraph_show_labels %||% TRUE)
      show_edge_label <- isTRUE(input$netgraph_edge_label  %||% TRUE)
      labels_arg      <- if (show_labels) net$trts else rep("", n_trts)
      rotate_arg      <- as.numeric(input$netgraph_rotate %||% 0)
      pos_lab_arg     <- as.numeric(input$netgraph_edge_label_pos %||% 0.45)

      # Map seq dropdown to a value netgraph actually accepts.
      seq_choice <- input$netgraph_seq %||% "optimal"
      seq_arg <- if (identical(seq_choice, "alphabetic")) sort(net$trts)
                 else                                      "optimal"

      list(
        net   = net,
        title = paste0("Evidence network (edge colour = ", ec_label, ")"),
        args  = list(
          x                     = net,
          seq                   = seq_arg,
          plastic               = FALSE,
          points                = TRUE,
          pch                   = 21,
          cex.points            = cex_pts,
          col.points            = "black",
          bg.points             = "gray",
          thickness             = thickness_arg,
          number.of.studies     = show_edge_label,
          pos.number.of.studies = pos_lab_arg,
          rotate                = rotate_arg,
          multiarm              = FALSE,
          labels                = labels_arg,
          col                   = edge_cols
        ) %>% netgraph_apply_scale(input$netgraph_scale)
      )
    })

    # Render the network graph using the shared args builder.
    output$netgraph_plot <- renderPlot({
      built <- netgraph_args_r()
      tryCatch(
        do.call(netgraph, c(built$args, list(main = built$title))),
        error = function(e) {
          # If something below the col-handling errors out, surface it
          # rather than silently going monochrome — the previous fallback
          # masked the seq-value bug for over a year.
          netgraph(built$net, plastic = FALSE,
                   main = paste("Evidence network — fallback (", e$message, ")"))
        }
      )
    }, width = NETGRAPH_PREVIEW_WIDTH_PX, height = NETGRAPH_PREVIEW_HEIGHT_PX)

    # ------------------------------------------------------------------
    # OUTPUT: Inline forest plot (plotly, CINeMA confidence colours)
    # ------------------------------------------------------------------
    # Reference-treatment dropdown (driven by the trained network)
    output$forest_ref_picker <- renderUI({
      cr <- tryCatch(cinema_data(), error = function(e) NULL)
      if (is.null(cr) || is.null(cr$net)) return(NULL)
      trts <- sort(cr$net$trts)
      default <- tryCatch(cr$net$reference.group, error = function(e) trts[1])
      if (is.null(default) || !nzchar(default)) default <- trts[1]
      selectInput(ns("forest_ref"), "Reference treatment",
                  choices = trts, selected = default)
    })

    # Dynamic header-text input — pre-filled with the default the builder
    # would generate. The renderUI re-fires whenever `input$forest_ref`
    # (or sm / cr$net) changes, so the value resets to the new default
    # automatically. Custom edits the user typed for the *previous*
    # reference are intentionally discarded — user has to re-type only if
    # they want a non-default header for the new reference.
    output$forest_smlab_input <- renderUI({
      cr <- tryCatch(cinema_data(), error = function(e) NULL)
      if (is.null(cr) || is.null(cr$net)) {
        return(textInput(ns("forest_smlab"), "Header text", value = ""))
      }
      ref <- input$forest_ref %||% cr$net$reference.group %||%
             sort(cr$net$trts)[1]
      sm  <- if (!is.null(nma_settings_r))
               nma_settings_r()$effect_measure %||%
                 tryCatch(cr$net$sm, error = function(e) "")
             else tryCatch(cr$net$sm, error = function(e) "")
      default_smlab <- if (nzchar(sm))
                         paste0(sm, " vs. ", ref)
                       else
                         paste0("Network meta-analysis vs. ", ref)
      textInput(ns("forest_smlab"), "Header text",
                value = default_smlab,
                placeholder = default_smlab)
    })

    # ------------------------------------------------------------------
    # forest_confidence_r: per-treatment CINeMA confidence vector keyed
    # by treatment name. Used by the "CINeMA category + P-score" sort
    # mode. Treatments missing from the merged table (or with empty
    # confidence) default to "Not set" so they get the "poor" bucket.
    # ------------------------------------------------------------------
    forest_confidence_r <- reactive({
      cr     <- tryCatch(cinema_data(),    error = function(e) NULL)
      merged <- tryCatch(cinema_merged(),  error = function(e) NULL)
      if (is.null(cr) || is.null(merged)) return(setNames(character(0),
                                                          character(0)))
      ref <- input$forest_ref %||% cr$net$reference.group %||%
             sort(cr$net$trts)[1]
      out <- setNames(rep("Not set", length(cr$net$trts)), cr$net$trts)
      for (i in seq_len(nrow(merged))) {
        parts <- strsplit(merged$comparison[i], " vs ")[[1]]
        if (length(parts) != 2) next
        other <- if (parts[1] == ref) parts[2]
                 else if (parts[2] == ref) parts[1]
                 else next
        cv <- if (nzchar(merged$confidence[i])) merged$confidence[i]
              else                              merged$suggested_confidence[i]
        if (!nzchar(cv)) cv <- "Not set"
        out[other] <- cv
      }
      # Reference treatment has no CINeMA judgement of its own; leave
      # out[ref] as "Not set" so the cinema_pscore sort can place it in
      # its own (third) bucket below the rated treatments.
      out
    })

    # ------------------------------------------------------------------
    # forest_opts_r: assemble the build_netmeta_forest() options list
    # from Display Options inputs. Single source of truth for both the
    # inline render and the dl_forest download handler.
    # ------------------------------------------------------------------
    forest_opts_r <- reactive({
      cr  <- tryCatch(cinema_data(), error = function(e) NULL)
      req(!is.null(cr), !is.null(cr$net))
      net <- cr$net

      ref <- input$forest_ref %||% net$reference.group %||% sort(net$trts)[1]
      sm  <- if (!is.null(nma_settings_r))
               nma_settings_r()$effect_measure %||%
                 tryCatch(net$sm, error = function(e) "")
             else tryCatch(net$sm, error = function(e) "")
      is_ratio  <- !is.null(sm) && sm %in% c("OR", "RR", "HR")
      small_val <- if (!is.null(nma_settings_r))
                     (nma_settings_r()$small_value_desirable %||% "desirable")
                   else "desirable"

      xlim_lo <- input$forest_xlim_lo
      xlim_hi <- input$forest_xlim_hi
      xlim    <- if (!is.null(xlim_lo) && !is.null(xlim_hi) &&
                     !is.na(xlim_lo)   && !is.na(xlim_hi))
                   c(xlim_lo, xlim_hi) else NULL

      smlab_user <- trimws(input$forest_smlab %||% "")
      smlab <- if (nzchar(smlab_user)) smlab_user else NULL
      lab_l_user <- trimws(input$forest_label_left  %||% "")
      lab_r_user <- trimws(input$forest_label_right %||% "")
      lab_l <- if (nzchar(lab_l_user)) lab_l_user else NULL
      lab_r <- if (nzchar(lab_r_user)) lab_r_user else NULL

      # Per-treatment total N — used by the "Total N" column when
      # show_n_total is on. Zero-imputed for treatments with no
      # sample-size info so forest.netmeta can still render the column
      # without misalignment.
      trt_n_named <- tryCatch(compute_trt_n(cr$df), error = function(e) NULL)
      trt_n_vec   <- if (!is.null(trt_n_named)) {
        v <- as.integer(round(trt_n_named[net$trts]))
        v[is.na(v)] <- 0L
        names(v) <- net$trts
        v
      } else NULL

      list(
        reference     = ref,
        sortvar       = input$forest_sort %||% "pscore",
        confidence    = forest_confidence_r(),
        small_values  = small_val,
        xlim          = xlim,
        log_scale     = isTRUE(input$forest_log_scale %||% TRUE) && is_ratio,
        show_k        = isTRUE(input$forest_show_k        %||% FALSE),
        show_n_total  = isTRUE(input$forest_show_n        %||% TRUE),
        trt_n         = trt_n_vec,
        print_hetstat = isTRUE(input$forest_print_hetstat %||% FALSE),
        fontsize_pt   = as.numeric(input$forest_fontsize  %||% 10),
        smlab         = smlab,
        label_left    = lab_l,
        label_right   = lab_r
      )
    })

    # ------------------------------------------------------------------
    # OUTPUT: Inline forest plot (netmeta::forest, rendered as PNG)
    # ------------------------------------------------------------------
    output$forest_plot_ui <- renderUI({
      cr <- tryCatch(cinema_data(), error = function(e) NULL)
      if (is.null(cr)) {
        return(div(class = "alert alert-warning",
                   icon("exclamation-circle"),
                   " Run Module B (CINeMA) first."))
      }
      # height = "auto" lets the browser keep the trimmed PNG's aspect
      # ratio. The slider, when non-zero, becomes a manual override
      # measured in CSS pixels.
      slider_h <- input$forest_height %||% 0
      h <- if (is.null(slider_h) || is.na(slider_h) || slider_h <= 0)
             "auto" else paste0(slider_h, "px")
      imageOutput(ns("forest_plot_image"),
                  height = h,
                  width  = "100%")
    })

    output$forest_plot_image <- renderImage({
      cr <- tryCatch(cinema_data(), error = function(e) NULL)
      req(!is.null(cr), !is.null(cr$net))

      # Strategy: render onto a deliberately oversized canvas so
      # forest.netmeta has plenty of room to lay out, then magick-trim the
      # whitespace and add a 25px breathing border. The final PNG matches
      # the actual content extent regardless of how many treatments the
      # network has.
      tmp <- tempfile(fileext = ".png")
      .cairo_png(tmp, width = 1500L, height = 1800L, res = 150)
      tryCatch(
        build_netmeta_forest(cr$net, forest_opts_r()),
        error = function(e) {
          plot.new()
          title(main = paste("Forest plot unavailable:",
                              conditionMessage(e)))
        },
        finally = grDevices::dev.off())
      trim_png_in_place(tmp, border_px = 25)

      list(src         = tmp,
           contentType = "image/png",
           width       = "100%",
           alt         = "NMA forest plot")
    }, deleteFile = TRUE)

    # ------------------------------------------------------------------
    # OUTPUT: League table with CINeMA confidence cell colours
    # ------------------------------------------------------------------
    output$league_table_ui <- renderUI({
      cr <- tryCatch(cinema_data(), error = function(e) NULL)
      if (is.null(cr)) {
        return(div(class = "alert alert-warning",
                   icon("exclamation-circle"),
                   " Run Module B (CINeMA) first."))
      }

      net    <- cr$net
      merged <- cinema_merged()
      te_df  <- cr$te_df

      sm <- if (!is.null(nma_settings_r))
              nma_settings_r()$effect_measure %||%
                tryCatch(net$sm, error = function(e) "")
            else
              tryCatch(net$sm, error = function(e) "")
      trts <- league_order_r()
      k    <- length(trts)

      conf_final <- ifelse(nzchar(merged$confidence),
                           merged$confidence, merged$suggested_confidence)
      conf_final[!nzchar(conf_final)] <- "Not set"

      conf_lookup <- setNames(conf_final,         merged$comparison)
      te_lookup   <- setNames(te_df$TE,           te_df$comparison)
      lo_lookup   <- setNames(te_df$lower,        te_df$comparison)
      hi_lookup   <- setNames(te_df$upper,        te_df$comparison)

      pal      <- current_palette()
      conf_bg  <- pal$conf
      conf_txt <- pal$conf_txt

      make_cell <- function(row_trt, col_trt) {
        sorted <- sort(c(row_trt, col_trt))
        key    <- paste(sorted[1], sorted[2], sep = " vs ")

        te_raw <- te_lookup[key]
        lo_raw <- lo_lookup[key]
        hi_raw <- hi_lookup[key]
        conf   <- conf_lookup[key]

        if (is.na(te_raw)) {
          return(tags$td(
            style = "background:#f0f0f0; text-align:center; padding:5px 8px;",
            "—"
          ))
        }

        # te_raw = TE.random[sorted[1], sorted[2]] = effect of sorted[1] vs sorted[2]
        # Cell (row, col) must show effect of col_trt vs row_trt.
        # When row==sorted[1]: col==sorted[2], want TE(sorted[2] vs sorted[1]) = -te_raw
        # When row==sorted[2]: col==sorted[1], want TE(sorted[1] vs sorted[2]) = +te_raw
        if (row_trt == sorted[1]) {
          te_show <- -te_raw; lo_show <- -hi_raw; hi_show <- -lo_raw
        } else {
          te_show <- te_raw;  lo_show <- lo_raw;  hi_show <- hi_raw
        }

        bg  <- if (!is.na(conf) && conf %in% names(conf_bg))
                 conf_bg[conf] else "#BFBFBF"
        txt <- if (!is.na(conf) && conf %in% names(conf_txt))
                 conf_txt[conf] else "white"

        tags$td(
          style = paste0("background:", bg, "; color:", txt, ";",
                         " text-align:center; padding:5px 8px;",
                         " min-width:90px; font-size:0.85em;"),
          format_te_ci(te_show, lo_show, hi_show, sm)
        )
      }

      header_row <- tags$tr(
        tags$th(style = "padding:5px 8px;", ""),
        lapply(trts, function(t)
          tags$th(style = "text-align:center; padding:5px 8px; white-space:nowrap;", t)
        )
      )

      body_rows <- lapply(trts, function(row_trt) {
        row_idx <- which(trts == row_trt)
        tags$tr(
          tags$td(
            style = "font-weight:bold; padding:5px 8px; white-space:nowrap;",
            row_trt
          ),
          lapply(trts, function(col_trt) {
            col_idx <- which(trts == col_trt)
            if (row_trt == col_trt) {
              tags$td(
                style = paste0("background:#e8e8e8; font-weight:bold;",
                               " text-align:center; padding:5px 8px;"),
                row_trt
              )
            } else if (row_idx > col_idx) {
              # Lower left triangle: show NMA estimate
              make_cell(row_trt, col_trt)
            } else {
              # Upper right triangle: empty
              tags$td(
                style = "background:#f8f8f8; padding:5px 8px;",
                " "
              )
            }
          })
        )
      })

      legend_badges <- lapply(names(conf_bg), function(lv) {
        span(
          style = paste0("background:", conf_bg[lv], "; color:", conf_txt[lv], ";",
                         " padding:2px 8px; border-radius:3px;",
                         " margin-right:4px; font-size:0.85em;"),
          lv
        )
      })

      tagList(
        p(strong("Confidence: "), legend_badges),
        div(
          style = "overflow-x:auto; margin-top:8px;",
          tags$table(
            style = "border-collapse:collapse;",
            tags$thead(header_row),
            tags$tbody(body_rows)
          )
        )
      )
    })

    # NB: dl_forest and dl_nmv_csv removed — both formats live inside the
    # Bundle Export ZIP now. The save_to_env action button stays, since
    # it's not a download but writes the CINeMA data frame into the
    # user's R global environment.

    # ------------------------------------------------------------------
    # DOWNLOAD: Bundle ZIP (spec Phase A)
    # ------------------------------------------------------------------
    # Builds a ZIP of the bundles ticked on the screen (see _export_bundles.R).
    # Figures use the same builders as the previews (build_netmeta_forest,
    # netgraph_args_r, league_export_pack), so each PNG shows the current settings.
    # ------------------------------------------------------------------
    build_r_script <- function(net, ref_trt, sm) {
      # Reproducibility template that loads the bundled netmeta_object.rds
      # and re-runs the headline outputs. Users will customise; the goal is
      # to give them a working starting point that matches what's in the
      # ZIP.
      paste(c(
        "# =====================================================================",
        "# nmatools — bundle reproducibility script",
        sprintf("# Generated: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
        "# =====================================================================",
        "# This script reproduces the headline outputs for the network",
        "# meta-analysis bundled in this ZIP. Run from the unzipped folder.",
        "",
        "library(netmeta)",
        "library(meta)",
        "",
        "# ---- Load the network object ----------------------------------------",
        "net <- readRDS(\"netmeta_object.rds\")",
        "summary(net)",
        "",
        sprintf("# Effect measure: %s", sm %||% "(unset)"),
        sprintf("# Reference treatment: %s", ref_trt %||% "(auto)"),
        "",
        "# ---- Forest plot (matches forest_plot.png in this bundle) -----------",
        "# Re-render with whatever Display Options you prefer.",
        sprintf("forest(net, reference.group = \"%s\")",
                ref_trt %||% (net$reference.group %||% sort(net$trts)[1])),
        "",
        "# ---- Network graph (matches netgraph.png in this bundle) ------------",
        "netgraph(net, plastic = FALSE, number.of.studies = TRUE)",
        "",
        "# ---- League table ---------------------------------------------------",
        "league <- netleague(net)",
        "print(league)",
        "",
        "# ---- Decomposition / global test of inconsistency -------------------",
        "decomp.design(net)",
        "",
        "# ---- Local test of inconsistency (per design) -----------------------",
        "netsplit(net)",
        "",
        "# ---- {netmetaviz}-format CSV ----------------------------------------",
        "# cinema_netmetaviz_<date>.csv in this bundle is suitable for direct",
        "# use with the {netmetaviz} package or the CINeMA web tool.",
        "# Read it with:",
        "# dat <- read.csv(\"cinema_netmetaviz_<date>.csv\",",
        "#                 check.names = FALSE)",
        ""), collapse = "\n")
    }

    output$dl_bundle <- downloadHandler(
      filename = function() {
        paste0("nmatools_bundle_", format(Sys.Date(), "%Y%m%d"), ".zip")
      },
      content = function(file) {
        log <- cinema_module$decision_log()
        items <- resolve_bundle_items(input$bundles)
        wants_decision_log <- "decision_docx" %in% items
        if (isTRUE(input$save_to_env)) save_results_to_session()
        if (length(items) == 0) {
          # Avoid an empty ZIP: at least one human-readable file the user
          # can see when they unzip.
          tmp <- tempfile()
          dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
          writeLines(c("No items were selected.",
                       "Tick at least one bundle next to the Download ZIP button."),
                     file.path(tmp, "README.txt"))
          files <- "README.txt"
          zip::zip(zipfile = file, files = files, root = tmp)
          return()
        }

        cr <- tryCatch(cinema_data(), error = function(e) NULL)
        if (is.null(cr) || is.null(cr$net)) {
          # req() would abort the handler with a *silent* exception: the
          # browser reports a failed download and nothing is printed to the
          # R console. Ship a readable ZIP instead so the user knows why.
          tmp <- tempfile()
          dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
          writeLines(c("No completed network meta-analysis is available yet.",
                       "Run the analysis from the Data screen first, then",
                       "come back to this screen and download the ZIP."),
                     file.path(tmp, "README.txt"))
          files <- c("README.txt",
                     if (wants_decision_log) write_decision_log_files(tmp, log))
          zip::zip(zipfile = file, files = files, root = tmp)
          return()
        }

        # Stage every artefact in a temp directory; final step is a single
        # zip() call relative to that directory so the archive's top-level
        # entries are clean (no nested temp paths).
        stage <- tempfile("nmatools_bundle_")
        dir.create(stage, recursive = TRUE)
        on.exit(unlink(stage, recursive = TRUE), add = TRUE)

        date_tag <- format(Sys.Date(), "%Y%m%d")
        ref_trt  <- input$forest_ref %||%
                    tryCatch(cr$net$reference.group, error = function(e) NULL) %||%
                    sort(cr$net$trts)[1]
        sm_val   <- if (!is.null(nma_settings_r))
                      nma_settings_r()$effect_measure %||%
                        tryCatch(cr$net$sm, error = function(e) "")
                    else tryCatch(cr$net$sm, error = function(e) "")

        files_in_zip <- character(0)

        # Every item below is wrapped in tryCatch so a single failing
        # artefact degrades the bundle instead of aborting the download —
        # the user still gets whatever else they asked for.

        # 1. R script
        if ("r_script" %in% items) {
          fn <- "reproducibility.R"
          tryCatch({
            writeLines(build_r_script(cr$net, ref_trt, sm_val),
                       file.path(stage, fn))
            files_in_zip <- c(files_in_zip, fn)
          }, error = function(e) {
            message("r_script failed: ", conditionMessage(e))
          })
        }

        # 2. netmeta object (RDS)
        if ("netmeta_rds" %in% items) {
          fn <- "netmeta_object.rds"
          tryCatch({
            saveRDS(cr$net, file = file.path(stage, fn))
            files_in_zip <- c(files_in_zip, fn)
          }, error = function(e) {
            message("netmeta_rds failed: ", conditionMessage(e))
          })
        }

        # 3. Network graph PNG
        if ("netgraph_png" %in% items) {
          tryCatch({
            built <- tryCatch(netgraph_args_r(), error = function(e) NULL)
            if (is.null(built)) {
              message("netgraph_png skipped: no network graph settings")
            } else {
              fn <- paste0("netgraph_", date_tag, ".png")
              .cairo_png(file.path(stage, fn),
                         width = 1200, height = 900, res = 150)
              tryCatch(
                do.call(netgraph,
                        c(built$args, list(main = built$title))),
                error = function(e) {
                  # The plain-netgraph fallback can throw as well; if it
                  # does, fall all the way back to a text-only page so the
                  # PNG is still a valid image rather than an empty file.
                  tryCatch(
                    netgraph(built$net, plastic = FALSE,
                             main = paste("Evidence network (", e$message, ")")),
                    error = function(e2) {
                      plot.new()
                      title(main = paste("Network graph unavailable:",
                                         conditionMessage(e2)))
                    })
                },
                finally = grDevices::dev.off())
              files_in_zip <- c(files_in_zip, fn)
            }
          }, error = function(e) {
            message("netgraph_png failed: ", conditionMessage(e))
          })
        }

        # 5. Forest plot PNG (matches the inline view; trimmed)
        if ("forest_png" %in% items) {
          tryCatch({
            opts <- tryCatch(forest_opts_r(), error = function(e) NULL)
            if (is.null(opts)) {
              message("forest_png skipped: no forest plot settings")
            } else {
              fn   <- paste0("forest_plot_", date_tag, ".png")
              png_path <- file.path(stage, fn)
              .cairo_png(png_path, width = 3000L, height = 3600L,
                         res = 300)
              tryCatch(build_netmeta_forest(cr$net, opts),
                       error = function(e) {
                         plot.new()
                         title(main = paste("Forest plot unavailable:",
                                            conditionMessage(e)))
                       },
                       finally = grDevices::dev.off())
              trim_png_in_place(png_path, border_px = 50)
              files_in_zip <- c(files_in_zip, fn)
            }
          }, error = function(e) {
            message("forest_png failed: ", conditionMessage(e))
          })
        }

        # 3b. League table PNG (same cells and colours as the Word / Excel table)
        if ("league_png" %in% items) {
          fn <- paste0("league_table_", date_tag, ".png")
          tryCatch({
            draw_league_table_png(league_export_pack(), file.path(stage, fn))
            files_in_zip <- c(files_in_zip, fn)
          }, error = function(e) {
            message("league_png failed: ", conditionMessage(e))
          })
        }

        # ---- Tables to Word + Excel -----------------------------------

        # 6. Summary Table — Word (landscape)
        if ("summary_docx" %in% items) {
          fn <- paste0("cinema_summary_", date_tag, ".docx")
          tryCatch({
            pack <- summary_export_pack()
            write_landscape_table_docx(
              pack$df, file.path(stage, fn),
              title    = "CINeMA Summary Table",
              subtitle = paste("Generated:", format(Sys.time(),
                                                    "%Y-%m-%d %H:%M")),
              cell_colors      = pack$cell_colors,
              cell_text_colors = pack$cell_text_colors,
              decision_log = log)
            files_in_zip <- c(files_in_zip, fn)
          }, error = function(e) {
            message("summary_docx failed: ", conditionMessage(e))
          })
        }

        # 7. Summary Table — Excel
        if ("summary_xlsx" %in% items) {
          fn <- paste0("cinema_summary_", date_tag, ".xlsx")
          tryCatch({
            pack <- summary_export_pack()
            write_table_xlsx(
              pack$df, file.path(stage, fn), sheet = "Summary",
              cell_colors      = pack$cell_colors,
              cell_text_colors = pack$cell_text_colors,
              decision_log = log)
            files_in_zip <- c(files_in_zip, fn)
          }, error = function(e) {
            message("summary_xlsx failed: ", conditionMessage(e))
          })
        }

        # 8. League Table — Word (landscape)
        if ("league_docx" %in% items) {
          fn <- paste0("league_table_", date_tag, ".docx")
          tryCatch({
            pack <- league_export_pack()
            write_landscape_table_docx(
              pack$df, file.path(stage, fn),
              title    = "League Table",
              subtitle = "Lower triangle: NMA estimate of column vs row.",
              footer   = paste0("Cell colour = CINeMA confidence",
                                " (High / Moderate / Low / Very low)."),
              cell_colors      = pack$cell_colors,
              cell_text_colors = pack$cell_text_colors)
            files_in_zip <- c(files_in_zip, fn)
          }, error = function(e) {
            message("league_docx failed: ", conditionMessage(e))
          })
        }

        # 9. League Table — Excel
        if ("league_xlsx" %in% items) {
          fn <- paste0("league_table_", date_tag, ".xlsx")
          tryCatch({
            pack <- league_export_pack()
            write_table_xlsx(
              pack$df, file.path(stage, fn), sheet = "League",
              cell_colors      = pack$cell_colors,
              cell_text_colors = pack$cell_text_colors)
            files_in_zip <- c(files_in_zip, fn)
          }, error = function(e) {
            message("league_xlsx failed: ", conditionMessage(e))
          })
        }

        # 10. ROB-MEN evaluation — Word (landscape)
        if ("robmen_docx" %in% items) {
          fn <- paste0("robmen_table_", date_tag, ".docx")
          tryCatch({
            pack <- robmen_export_pack()
            if (is.null(pack)) {
              message("robmen_docx skipped: no ROB-MEN results yet")
            } else {
              write_landscape_table_docx(
                pack$df, file.path(stage, fn),
                title    = "ROB-MEN Evaluation",
                subtitle = "Risk of bias due to missing evidence (Chiocchia 2021).",
                footer   = ROBMEN_AUTOMATION_NOTE)
              files_in_zip <- c(files_in_zip, fn)
            }
          }, error = function(e) {
            message("robmen_docx failed: ", conditionMessage(e))
          })
        }

        # 11. ROB-MEN evaluation — Excel
        if ("robmen_xlsx" %in% items) {
          fn <- paste0("robmen_table_", date_tag, ".xlsx")
          tryCatch({
            pack <- robmen_export_pack()
            if (is.null(pack)) {
              message("robmen_xlsx skipped: no ROB-MEN results yet")
            } else {
              write_table_xlsx(pack$df, file.path(stage, fn),
                               sheet = "ROB-MEN", note = ROBMEN_AUTOMATION_NOTE)
              files_in_zip <- c(files_in_zip, fn)
            }
          }, error = function(e) {
            message("robmen_xlsx failed: ", conditionMessage(e))
          })
        }

        # 11b. ROB-MEN Pairwise Comparisons Table — CSV (official column layout)
        if ("robmen_pairwise_csv" %in% items) {
          fn <- paste0("robmen_pairwise_comparisons_", date_tag, ".csv")
          tryCatch({
            pairwise_df <- tryCatch(robmen_module$pairwise_table(), error = function(e) NULL)
            if (is.null(pairwise_df) || nrow(pairwise_df) == 0) {
              message("robmen_pairwise_csv skipped: no pairwise comparisons yet")
            } else {
              utils::write.csv(pairwise_df, file.path(stage, fn), row.names = FALSE)
              files_in_zip <- c(files_in_zip, fn)
            }
          }, error = function(e) {
            message("robmen_pairwise_csv failed: ", conditionMessage(e))
          })
        }

        # 3. {netmetaviz} CSV
        if ("cinema_csv" %in% items) {
          tryCatch({
            df <- tryCatch(nmv_cinema_df(), error = function(e) NULL)
            if (is.null(df)) {
              message("cinema_csv skipped: no CINeMA data frame")
            } else {
              fn <- paste0("cinema_netmetaviz_", date_tag, ".csv")
              write.csv(df, file = file.path(stage, fn),
                        row.names = FALSE, na = "")
              files_in_zip <- c(files_in_zip, fn)
            }
          }, error = function(e) {
            message("cinema_csv failed: ", conditionMessage(e))
          })
        }

        # 12. Local & global tests of incoherence — Word (Phase C)
        if ("tests_docx" %in% items) {
          fn <- paste0("tests_of_inconsistency_", date_tag, ".docx")
          tryCatch({
            write_test_results_docx(
              cr$net, file.path(stage, fn),
              title    = "Local & Global Tests of Inconsistency",
              subtitle = paste("Generated:", format(Sys.time(),
                                                    "%Y-%m-%d %H:%M")))
            files_in_zip <- c(files_in_zip, fn)
          }, error = function(e) {
            message("tests_docx failed: ", conditionMessage(e))
          })
        }

        # 13. Pairwise meta-analyses appendix — Word (Phase D)
        if ("pairwise_docx" %in% items) {
          fn <- paste0("pairwise_appendix_", date_tag, ".docx")
          tryCatch({
            pw_df <- cr$df
            if (is.null(pw_df) || nrow(pw_df) == 0) {
              message("pairwise_docx skipped: no pairwise data")
            } else {
              write_pairwise_appendix_docx(
                net          = cr$net,
                pairwise_df  = pw_df,
                sm           = sm_val,
                file         = file.path(stage, fn),
                title        = "Pairwise Meta-Analyses (Appendix)",
                subtitle     = paste("Generated:", format(Sys.time(),
                                                            "%Y-%m-%d %H:%M")))
              files_in_zip <- c(files_in_zip, fn)
            }
          }, error = function(e) {
            message("pairwise_docx failed: ", conditionMessage(e))
          })
        }

        if (length(files_in_zip) == 0) {
          writeLines("No artefacts could be produced from the selected items.",
                     file.path(stage, "README.txt"))
          files_in_zip <- "README.txt"
        }

        # zip::zip() resolves `files` against `root`, so the archive entries
        # are stored as top-level filenames instead of absolute paths.  The
        # {zip} package bundles its own compressor, so this also works on
        # Windows machines without Rtools/an external zip binary.
        if (wants_decision_log) {
          files_in_zip <- c(files_in_zip, write_decision_log_files(stage, log))
        }
        zip::zip(zipfile = file, files = files_in_zip, root = stage)
      }
    )

    # ------------------------------------------------------------------
    # ACTION: Save CINeMA data frame to R global environment
    # ------------------------------------------------------------------
    save_results_to_session <- function() {
      df <- tryCatch(nmv_cinema_df(), error = function(e) NULL)
      if (is.null(df)) {
        showNotification("No CINeMA results to save.", type = "warning")
        return(invisible(FALSE))
      }
      var_name <- "cinema_results"
      assign(var_name, df, envir = .GlobalEnv)
      showNotification(
        tagList(
          icon("check-circle", class = "text-success"),
          strong(paste0(" Saved as '", var_name, "' in your R session.")),
          tags$br(),
          "Access it with: ", code(var_name)
        ),
        type = "message", duration = 8
      )
      invisible(TRUE)
    }

  })
}
