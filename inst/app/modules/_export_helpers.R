# =============================================================================
# Export helpers for the Bundle ZIP (Phase B onwards)
# =============================================================================
# Pure helpers — no shiny / DT / plotly. Sourced by inst/app/app.R after the
# other helper files. Keeping them in a standalone file means the Word /
# Excel renderers can be smoke-tested in isolation and don't bloat the
# main module.
#
# Public functions
# ----------------
# write_landscape_table_docx(df, file, ...)
#   Write `df` to a single-table Word document in landscape A4 orientation.
#   Optional `cell_colors` / `cell_text_colors` matrices (same dim as df)
#   colour the body cells; the header row is always grey/bold.
#
# write_table_xlsx(df, file, sheet, ...)
#   Write `df` to an .xlsx workbook with bold header, auto column widths,
#   and (optionally) coloured cells.
#
# build_league_table_df(net, merged, sm = NULL)
#   Convert the NMA league matrix into a printable data.frame:
#     - Lower triangle: "TE [lo, hi]" for col vs row
#     - Diagonal: treatment name
#     - Upper triangle: empty
#   Returns list(df, cell_colors, cell_text_colors) for the writer helpers.
#
# build_robmen_export_df(robmen_results)
#   Pretty-print the list returned by moduleC_server's robmen_results
#   reactive into a data.frame ready for export. Returns NULL when
#   ROB-MEN has not been run.
# =============================================================================

# Shown in the ROB-MEN exports (the screen line is ROBMEN_AUTOMATION_LINE in _overview.R).
ROBMEN_AUTOMATION_NOTE <- paste(
  "Note: three parts of this evaluation are suggested automatically by nmatools and are not",
  "part of the original ROB-MEN software, which leaves them to the reviewer: (1) substantial",
  "contribution from bias, judged against a percentage-point threshold (15 by default);",
  "(2) across-study bias, judged from the review-wide answers, with Egger's test shown as",
  "supporting information when there are 10 or more studies; (3) small-study effects, judged",
  "by comparing the confidence intervals of the network meta-analysis and the network",
  "meta-regression. Each suggestion can be changed.")

# ----------------------------------------------------------------------------
# write_landscape_table_docx
# ----------------------------------------------------------------------------
write_landscape_table_docx <- function(df, file,
                                       title            = NULL,
                                       subtitle         = NULL,
                                       cell_colors      = NULL,
                                       cell_text_colors = NULL,
                                       footer           = NULL,
                                       decision_log     = NULL) {
  stopifnot(is.data.frame(df), nrow(df) >= 0)
  if (!requireNamespace("officer", quietly = TRUE))
    stop("officer is required for Word export")
  if (!requireNamespace("flextable", quietly = TRUE))
    stop("flextable is required for Word export")

  ft <- flextable::flextable(df)
  ft <- flextable::theme_box(ft)
  ft <- flextable::fontsize(ft, size = 9, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::bg(ft, bg = "#f0f0f0", part = "header")
  ft <- flextable::align(ft, align = "left", part = "header")

  # Cell colouring: iterate explicitly because flextable's `bg(j = ...)`
  # vectorises over rows but not over (i, j) tuples in one call.
  if (!is.null(cell_colors) && nrow(df) > 0) {
    for (j in seq_len(ncol(df))) {
      for (i in seq_len(nrow(df))) {
        bg <- cell_colors[i, j]
        if (!is.null(bg) && !is.na(bg) && nzchar(bg)) {
          ft <- flextable::bg(ft, i = i, j = j, bg = bg, part = "body")
        }
        if (!is.null(cell_text_colors)) {
          tx <- cell_text_colors[i, j]
          if (!is.null(tx) && !is.na(tx) && nzchar(tx)) {
            ft <- flextable::color(ft, i = i, j = j, color = tx,
                                   part = "body")
          }
        }
      }
    }
  }
  ft <- flextable::autofit(ft)

  doc <- officer::read_docx()
  if (!is.null(title) && nzchar(title))
    doc <- officer::body_add_par(doc, title, style = "heading 1")
  if (!is.null(subtitle) && nzchar(subtitle))
    doc <- officer::body_add_par(doc, subtitle, style = "Normal")
  doc <- flextable::body_add_flextable(doc, ft)
  if (!is.null(footer) && nzchar(footer))
    doc <- officer::body_add_par(doc, footer, style = "Normal")

  if (!is.null(decision_log)) doc <- add_decision_section(doc, decision_log)

  # Force landscape A4 for the whole document.
  ps <- officer::prop_section(
    page_size    = officer::page_size(orient = "landscape",
                                      width  = 11.69,
                                      height = 8.27),
    page_margins = officer::page_mar(top    = 0.5, bottom = 0.5,
                                     left   = 0.5, right  = 0.5,
                                     header = 0.25, footer = 0.25,
                                     gutter = 0)
  )
  doc <- officer::body_set_default_section(doc, ps)
  print(doc, target = file)
  invisible(file)
}

# ----------------------------------------------------------------------------
# write_table_xlsx
# ----------------------------------------------------------------------------
write_table_xlsx <- function(df, file,
                             sheet            = "Table",
                             cell_colors      = NULL,
                             cell_text_colors = NULL,
                             decision_log     = NULL,
                             note             = NULL) {
  stopifnot(is.data.frame(df))
  if (!requireNamespace("openxlsx", quietly = TRUE))
    stop("openxlsx is required for Excel export")

  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(
    wb, sheet, df,
    headerStyle = openxlsx::createStyle(
      textDecoration = "bold", fgFill = "#f0f0f0",
      halign = "left", border = "TopBottom"))

  if (!is.null(cell_colors) && nrow(df) > 0) {
    for (j in seq_len(ncol(df))) {
      for (i in seq_len(nrow(df))) {
        bg <- cell_colors[i, j]
        if (is.null(bg) || is.na(bg) || !nzchar(bg)) next
        tx <- if (!is.null(cell_text_colors)) cell_text_colors[i, j] else NA
        if (is.na(tx) || !nzchar(tx)) tx <- "#000000"
        st <- openxlsx::createStyle(
          fgFill     = bg, fontColour = tx,
          halign     = "center")
        openxlsx::addStyle(wb, sheet, st, rows = i + 1L, cols = j,
                           gridExpand = TRUE, stack = TRUE)
      }
    }
  }
  openxlsx::setColWidths(wb, sheet, cols = seq_along(df), widths = "auto")
  if (!is.null(note) && nzchar(note)) {
    openxlsx::writeData(wb, sheet, note, startRow = nrow(df) + 3L, startCol = 1L)
  }
  if (!is.null(decision_log)) add_decision_sheet(wb, decision_log)
  openxlsx::saveWorkbook(wb, file = file, overwrite = TRUE)
  invisible(file)
}

# ----------------------------------------------------------------------------
# build_league_table_df
# ----------------------------------------------------------------------------
# Produces a data.frame that mirrors the on-screen lower-triangle league
# table: each cell shows the NMA estimate of `column vs row`. Returns
# parallel cell_colors / cell_text_colors matrices keyed by the comparison's
# CINeMA confidence level so the Word / Excel writers can colour cells the
# same way the inline view does.
# ----------------------------------------------------------------------------
build_league_table_df <- function(net,
                                  merged,
                                  sm   = NULL,
                                  conf_bg  = NULL,
                                  conf_txt = NULL,
                                  trts = NULL) {
  stopifnot(!is.null(net), !is.null(merged))
  if (is.null(conf_bg))
    conf_bg <- c("High"     = "#1e8449",
                 "Moderate" = "#2471a3",
                 "Low"      = "#e67e22",
                 "Very low" = "#c0392b",
                 "Not set"  = "#bfbfbf")
  if (is.null(conf_txt))
    conf_txt <- setNames(rep("#ffffff", length(conf_bg)), names(conf_bg))

  trts <- trts %||% sort(net$trts)
  k    <- length(trts)
  if (k == 0)
    return(list(df = data.frame(), cell_colors = NULL,
                cell_text_colors = NULL))

  is_ratio <- !is.null(sm) && toupper(sm) %in% c("OR", "RR", "HR")

  conf_final <- ifelse(nzchar(merged$confidence),
                       merged$confidence, merged$suggested_confidence)
  conf_final[!nzchar(conf_final)] <- "Not set"
  conf_lookup <- setNames(conf_final, merged$comparison)

  model_type <- get_model_type(net)
  te_mat <- get_model_part(net, "TE", model_type)
  lo_mat <- get_model_part(net, "lower", model_type)
  hi_mat <- get_model_part(net, "upper", model_type)

  body  <- matrix("", nrow = k, ncol = k)
  bg_m  <- matrix(NA_character_, nrow = k, ncol = k)
  tx_m  <- matrix(NA_character_, nrow = k, ncol = k)

  for (ri in seq_len(k)) {
    for (ci in seq_len(k)) {
      row_trt <- trts[ri]; col_trt <- trts[ci]
      if (ri == ci) {
        body[ri, ci] <- row_trt
        bg_m[ri, ci] <- "#e8e8e8"
        tx_m[ri, ci] <- "#000000"
        next
      }
      if (ci > ri) next  # upper triangle stays empty

      # Lower triangle: estimate of col_trt vs row_trt.
      sorted <- sort(c(row_trt, col_trt))
      key    <- paste(sorted[1], sorted[2], sep = " vs ")

      te_raw <- if (!is.null(te_mat)) te_mat[sorted[1], sorted[2]] else NA_real_
      lo_raw <- if (!is.null(lo_mat)) lo_mat[sorted[1], sorted[2]] else NA_real_
      hi_raw <- if (!is.null(hi_mat)) hi_mat[sorted[1], sorted[2]] else NA_real_

      if (is.na(te_raw)) {
        body[ri, ci] <- "—"
        bg_m[ri, ci] <- "#f0f0f0"
        next
      }

      # Reorient if needed so cell (row, col) shows col_trt vs row_trt.
      if (row_trt == sorted[1]) {
        te_show <- -te_raw; lo_show <- -hi_raw; hi_show <- -lo_raw
      } else {
        te_show <-  te_raw; lo_show <-  lo_raw; hi_show <-  hi_raw
      }
      if (is_ratio) {
        te_show <- exp(te_show); lo_show <- exp(lo_show); hi_show <- exp(hi_show)
      }

      body[ri, ci] <- sprintf("%.2f [%.2f, %.2f]",
                              te_show, lo_show, hi_show)

      cv <- conf_lookup[key]
      if (!is.na(cv) && cv %in% names(conf_bg))  bg_m[ri, ci] <- unname(conf_bg[cv])
      if (!is.na(cv) && cv %in% names(conf_txt)) tx_m[ri, ci] <- unname(conf_txt[cv])
    }
  }

  df <- data.frame(Treatment = trts, body, stringsAsFactors = FALSE,
                   check.names = FALSE)
  names(df)[-1] <- trts

  # Prepend a column of NA for the new "Treatment" column in the colour mats
  bg_full <- cbind(NA_character_, bg_m)
  tx_full <- cbind(NA_character_, tx_m)
  # Treatment column header style: bold black on white
  bg_full[, 1] <- "#fafafa"
  tx_full[, 1] <- "#000000"

  list(df = df, cell_colors = bg_full, cell_text_colors = tx_full)
}

# ----------------------------------------------------------------------------
# write_test_results_docx
# ----------------------------------------------------------------------------
# Capture netmeta::decomp.design() (global Q test of inconsistency by design
# / between-designs / total) and netmeta::netsplit() (local node-splitting
# test) into a Word document. Both outputs are R console listings whose
# alignment matters, so we render each captured line as one paragraph in
# Monaco at 9pt, with internal spaces converted to non-breaking spaces so
# Word does not collapse them.
#
# Returns invisibly the path written; throws if officer is missing or
# either of the captures fails outright. Individual lines that capture
# but contain only whitespace are still written (blank Monaco paragraph)
# to keep the visual structure intact.
# ----------------------------------------------------------------------------
write_test_results_docx <- function(net, file,
                                    title = "Local & Global Tests of Inconsistency",
                                    subtitle = NULL) {
  if (!requireNamespace("officer", quietly = TRUE))
    stop("officer is required for Word export")
  if (is.null(net)) stop("write_test_results_docx: net is required")

  # Capture each test; treat failures as a one-line error block instead of
  # aborting the whole document so the user always gets *something*.
  capture_block <- function(expr_label, expr_fn) {
    out <- tryCatch(
      utils::capture.output(print(expr_fn())),
      error = function(e)
        paste0("[", expr_label, " failed: ", conditionMessage(e), "]"))
    if (length(out) == 0)
      out <- paste0("[", expr_label, " produced no output.]")
    out
  }

  decomp_lines <- capture_block(
    "decomp.design",
    function() netmeta::decomp.design(net))
  netsplit_lines <- capture_block(
    "netsplit",
    function() netmeta::netsplit(net))

  mono <- officer::fp_text(font.family = "Monaco", font.size = 9)
  preserve_ws <- function(s) gsub(" ", " ", s, fixed = TRUE)

  add_code_block <- function(doc, lines) {
    for (ln in lines) {
      ln_safe <- if (is.na(ln) || !nzchar(ln)) " " else preserve_ws(ln)
      doc <- officer::body_add_fpar(doc,
                                    officer::fpar(officer::ftext(ln_safe,
                                                                 prop = mono)))
    }
    doc
  }

  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, title, style = "heading 1")
  if (!is.null(subtitle) && nzchar(subtitle))
    doc <- officer::body_add_par(doc, subtitle, style = "Normal")

  doc <- officer::body_add_par(doc,
                               "Decomposition of Q statistic (decomp.design)",
                               style = "heading 2")
  doc <- officer::body_add_par(doc,
    paste0("Global test of incoherence based on the design-by-treatment ",
           "interaction model (Higgins et al. 2012). Significant Q values ",
           "indicate inconsistency in the network."),
    style = "Normal")
  doc <- add_code_block(doc, decomp_lines)

  doc <- officer::body_add_par(doc,
                               "Local test of inconsistency (netsplit)",
                               style = "heading 2")
  doc <- officer::body_add_par(doc,
    paste0("Per-comparison node-splitting test (Dias et al. 2010). ",
           "Compares direct vs indirect evidence; small p-values flag ",
           "loops with potential incoherence."),
    style = "Normal")
  doc <- add_code_block(doc, netsplit_lines)

  # Portrait A4 — these listings read better as a tall page.
  ps <- officer::prop_section(
    page_size    = officer::page_size(orient = "portrait",
                                      width  = 8.27,
                                      height = 11.69),
    page_margins = officer::page_mar(top = 0.75, bottom = 0.75,
                                     left = 0.75, right = 0.75,
                                     header = 0.5, footer = 0.5,
                                     gutter = 0)
  )
  doc <- officer::body_set_default_section(doc, ps)
  print(doc, target = file)
  invisible(file)
}

# ----------------------------------------------------------------------------
# write_pairwise_appendix_docx
# ----------------------------------------------------------------------------
# For every direct pairwise comparison in the trained network, run a
# fixed/random-effects pairwise meta-analysis on the study-level subset and
# embed:
#   - one forest plot (always, when k >= 1)
#   - one contour-enhanced funnel plot (only when k >= 10, matching Egger's
#     threshold; see pmatools' funnel-plot conventions)
#
# Reuses build_robmen_plots() from spec-13 phase 1 — that helper already
# encapsulates the metagen() -> meta::forest() / meta::funnel() pipeline
# with PNG output and per-comparison error isolation. Here we just wrap
# its rows in officer body_add_img() calls and a portrait page.
#
# Inputs
#   net           : trained netmeta object
#   pairwise_df   : data.frame with columns t1, t2, studlab, y (TE), se (seTE)
#   sm            : summary measure ("MD" / "SMD" / "OR" / "RR" / "HR")
#   file          : output path
#   builder_fn    : injectable forest/funnel builder (defaults to
#                   build_robmen_plots so tests can stub)
#
# Returns invisibly the path; emits messages for skipped comparisons.
# ----------------------------------------------------------------------------
write_pairwise_appendix_docx <- function(net,
                                         pairwise_df,
                                         sm         = NULL,
                                         file,
                                         builder_fn = NULL,
                                         title    = "Pairwise Meta-Analyses",
                                         subtitle = NULL) {
  if (!requireNamespace("officer", quietly = TRUE))
    stop("officer is required for Word export")
  if (is.null(builder_fn)) {
    if (!exists("build_robmen_plots", mode = "function"))
      stop("build_robmen_plots() is not loaded; source _robmen_bg_plots.R")
    builder_fn <- build_robmen_plots
  }
  if (is.null(net) || is.null(pairwise_df))
    stop("write_pairwise_appendix_docx: net and pairwise_df are required")

  if (is.null(sm) || !nzchar(sm))
    sm <- tryCatch(net$sm, error = function(e) "MD") %||% "MD"

  # Build the list of unique direct comparisons (canonical order: t1 < t2).
  pw <- pairwise_df
  pw$t1c <- pmin(pw$t1, pw$t2)
  pw$t2c <- pmax(pw$t1, pw$t2)
  pw$y_can <- ifelse(pw$t1 == pw$t1c, pw$y, -pw$y)
  comps <- unique(pw[, c("t1c", "t2c"), drop = FALSE])
  comps <- comps[order(comps$t1c, comps$t2c), , drop = FALSE]

  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, title, style = "heading 1")
  if (!is.null(subtitle) && nzchar(subtitle))
    doc <- officer::body_add_par(doc, subtitle, style = "Normal")
  doc <- officer::body_add_par(doc,
    paste0("One section per direct comparison. Forest plots are produced",
           " for every comparison with at least one study; contour-enhanced",
           " funnel plots are added only when k >= 10 (Egger's threshold)."),
    style = "Normal")

  out_dir <- file.path(tempdir(),
                       paste0("pairwise_appendix_", as.integer(Sys.time())))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  # builder_fn is injectable, so its return value may legitimately lack
  # `error` / `funnel_path` / `k`. `res$missing` is NULL, and both
  # `is.na(NULL)` and `NULL < 10` are logical(0), which makes `if ()` throw
  # "argument is of length zero". Going through names() also avoids the
  # "Unknown or uninitialised column" warning a tibble emits for `$` on a
  # column it doesn't have. .nz() then collapses "absent", "zero-length"
  # and "NA" into a single FALSE so every probe below is safe.
  .fld <- function(x, nm) if (nm %in% names(x)) x[[nm]] else NULL
  .nz  <- function(x) length(x) == 1L && !is.na(x)

  any_section <- FALSE
  for (i in seq_len(nrow(comps))) {
    t1 <- comps$t1c[i]; t2 <- comps$t2c[i]
    sub <- pw[pw$t1c == t1 & pw$t2c == t2, , drop = FALSE]
    sub_df <- data.frame(studlab = as.character(sub$studlab),
                         y       = sub$y_can,
                         se      = sub$se,
                         stringsAsFactors = FALSE)
    comp_label <- paste(t1, "vs", t2)

    res <- tryCatch(
      builder_fn(comp = list(comp_key = comp_label),
                 study_subset = sub_df,
                 sm           = sm,
                 run_id       = paste0("appx_", i),
                 out_dir      = out_dir,
                 width        = 1100, height = 700, res = 130),
      error = function(e)
        list(forest_path = NA_character_, funnel_path = NA_character_,
             k = nrow(sub_df), error = conditionMessage(e)))

    res_k      <- .fld(res, "k")
    res_forest <- .fld(res, "forest_path")
    res_funnel <- .fld(res, "funnel_path")
    res_err    <- .fld(res, "error")

    # Fall back to the row count we already know when the builder didn't
    # report k, so the heading is never "(k = )".
    k_val <- if (.nz(res_k)) res_k else nrow(sub_df)

    doc <- officer::body_add_par(doc,
                                  paste0(comp_label,
                                         "  (k = ", k_val, ")"),
                                  style = "heading 2")
    if (.nz(res_forest) && file.exists(res_forest)) {
      doc <- officer::body_add_img(doc, src = res_forest,
                                   width = 6.0, height = 3.6)
      any_section <- TRUE
    } else {
      doc <- officer::body_add_par(doc,
        paste0("[Forest plot unavailable",
               if (.nz(res_err)) paste0(": ", res_err) else "",
               "]"),
        style = "Normal")
    }

    if (.nz(res_funnel) && file.exists(res_funnel)) {
      doc <- officer::body_add_par(doc,
                                    "Contour-enhanced funnel plot",
                                    style = "Normal")
      doc <- officer::body_add_img(doc, src = res_funnel,
                                   width = 6.0, height = 3.6)
    } else {
      reason <- if (k_val < 10)
                  paste0("Funnel plot omitted (k = ", k_val,
                         " < 10; Egger's threshold).")
                else
                  "Funnel plot not produced."
      doc <- officer::body_add_par(doc, reason, style = "Normal")
    }
  }

  if (!any_section) {
    # One `value` string only: body_add_par(x, value, style, pos) would
    # otherwise take the second string as the positional `style` argument
    # and collide with the named style = "Normal".
    doc <- officer::body_add_par(doc,
      paste0("[No pairwise meta-analyses could be rendered.",
             " Check that pairwise_df has columns t1, t2, studlab, y, se.]"),
      style = "Normal")
  }

  # Portrait A4
  ps <- officer::prop_section(
    page_size    = officer::page_size(orient = "portrait",
                                      width  = 8.27,
                                      height = 11.69),
    page_margins = officer::page_mar(top = 0.75, bottom = 0.75,
                                     left = 0.75, right = 0.75,
                                     header = 0.5, footer = 0.5,
                                     gutter = 0)
  )
  doc <- officer::body_set_default_section(doc, ps)
  print(doc, target = file)
  invisible(file)
}

# ----------------------------------------------------------------------------
# build_robmen_export_df
# ----------------------------------------------------------------------------
# `robmen_results` is the list returned by moduleC_server's robmen_results
# reactive. Schema varies between releases; we accept either:
#   - a data.frame with columns comparison + various ratings
#   - a list with $table_pairwise, $table_final, etc.
# Returns NULL when nothing usable is available so the caller can skip.
# ----------------------------------------------------------------------------
build_robmen_export_df <- function(robmen_results) {
  if (is.null(robmen_results)) return(NULL)
  if (is.data.frame(robmen_results) && nrow(robmen_results) > 0)
    return(robmen_pretty_names(name_robmen_contribution(robmen_results)))
  # If it's a list with named slots, prefer a "final" table; otherwise the
  # first data.frame we find.
  if (is.list(robmen_results)) {
    if (is.data.frame(robmen_results$table_final))
      return(robmen_results$table_final)
    if (is.data.frame(robmen_results$final))
      return(robmen_results$final)
    for (el in robmen_results) {
      if (is.data.frame(el) && nrow(el) > 0) return(robmen_pretty_names(el))
    }
  }
  NULL
}

# "favouring one treatment" names the treatment (utils.R name_contribution_eval).
name_robmen_contribution <- function(df) {
  needed <- c("comparison", "contribution_eval", "pct_biased_fav_t1", "pct_biased_fav_t2")
  if (!all(needed %in% names(df))) return(df)
  treatments <- strsplit(as.character(df$comparison), " vs ", fixed = TRUE)
  first <- vapply(treatments, function(x) x[1], character(1))
  second <- vapply(treatments, function(x) if (length(x) > 1) x[2] else NA_character_,
                   character(1))
  df$contribution_eval <- name_contribution_eval(df$contribution_eval, first, second,
                                                 df$pct_biased_fav_t1, df$pct_biased_fav_t2)
  df
}

# Human-readable headers for the columns moduleC's robmen_results emits.
# Unknown columns are left untouched so older / richer schemas still export.
robmen_pretty_names <- function(df) {
  if (!is.data.frame(df)) return(df)
  map <- c(
    comparison             = "NMA estimate",
    robmen_rating          = "ROB-MEN rating",
    evidence_type          = "Evidence",
    pct_biased_fav_t1      = "% biased contribution favouring 1st treatment",
    pct_biased_fav_t2      = "% biased contribution favouring 2nd treatment",
    contribution_eval      = "Evaluation of contribution",
    indirect_evidence_bias = "Indirect evidence bias (only-indirect estimates)",
    nma_effect             = "NMA effect [95% CI]",
    nmr_effect             = "NMR effect at smallest variance [95% CI]",
    sse_eval               = "Small-study effects"
  )
  hit <- names(df) %in% names(map)
  names(df)[hit] <- unname(map[names(df)[hit]])
  df
}

# ----------------------------------------------------------------------------
# build_pairwise_export_df: the Pairwise Comparisons Table with the columns of
# the official ROB-MEN CSV (pairwise_comparison_table.csv). Judgements use the
# official codes: 0 blank, 1 no bias detected, 2 suspected bias favouring
# treat1, 3 suspected bias favouring treat2. `rows` has one row per comparison
# with comp_key, t1, t2, group (A/B/C), k, n, k_sr, n_sr, within, across,
# proposed and overall (rating labels as shown in the app).
# ----------------------------------------------------------------------------
PAIRWISE_NO_BIAS <- "No bias detected"
PAIRWISE_SUSPECTED_PREFIX <- "Suspected bias favouring "

code_pairwise_rating <- function(rating, t1, t2) {
  rating <- ifelse(is.na(rating), "", as.character(rating))
  ifelse(rating == PAIRWISE_NO_BIAS, 1L,
    ifelse(rating == paste0(PAIRWISE_SUSPECTED_PREFIX, t1), 2L,
      ifelse(rating == paste0(PAIRWISE_SUSPECTED_PREFIX, t2), 3L, 0L)))
}

build_pairwise_export_df <- function(rows) {
  if (is.null(rows) || !is.data.frame(rows) || nrow(rows) == 0) return(NULL)
  data.frame(
    comparison        = rows$comp_key,
    numstudies        = rows$k,
    samplesize        = rows$n,
    total.numstudies  = rows$k_sr,
    total.samplesize  = rows$n_sr,
    compgroup         = paste0("group", rows$group),
    treat1            = rows$t1,
    treat2            = rows$t2,
    known_unknowns    = code_pairwise_rating(rows$within, rows$t1, rows$t2),
    unknown_unknowns  = code_pairwise_rating(rows$across, rows$t1, rows$t2),
    proposed          = code_pairwise_rating(rows$proposed, rows$t1, rows$t2),
    overall_bias      = code_pairwise_rating(rows$overall, rows$t1, rows$t2),
    stringsAsFactors  = FALSE
  )
}

format_decision_log <- function(log) {
  if (nrow(log)) return(log)
  data.frame(Message = "No manual changes were made.")
}

add_decision_section <- function(doc, log) {
  table <- flextable::flextable(format_decision_log(log)) %>%
    flextable::theme_box() %>%
    flextable::fontsize(size = 9, part = "all") %>%
    flextable::set_table_properties(layout = "autofit", width = 1)
  doc <- officer::body_add_par(doc, "Decision log", style = "heading 1")
  flextable::body_add_flextable(doc, table)
}

add_decision_sheet <- function(wb, log) {
  rows <- format_decision_log(log)
  openxlsx::addWorksheet(wb, "Decision log")
  openxlsx::writeData(wb, "Decision log", rows)
  openxlsx::setColWidths(wb, "Decision log", seq_along(rows), widths = "auto")
}

# A bundle can omit either summary, including when its writer failed.
write_missing_logs <- function(stage, log, files) {
  added <- character()
  if (!any(grepl("^cinema_summary_.*[.]docx$", files))) {
    doc <- add_decision_section(officer::read_docx(), log)
    print(doc, target = file.path(stage, "decision_log.docx"))
    added <- c(added, "decision_log.docx")
  }
  if (!any(grepl("^cinema_summary_.*[.]xlsx$", files))) {
    wb <- openxlsx::createWorkbook()
    add_decision_sheet(wb, log)
    openxlsx::saveWorkbook(wb, file.path(stage, "decision_log.xlsx"))
    added <- c(added, "decision_log.xlsx")
  }
  added
}

# ----------------------------------------------------------------------------
# build_netmetaviz_table: one row per comparison in the {netmetaviz} layout.
# The reason is the one given for the confidence rating of that comparison.
# ----------------------------------------------------------------------------
build_netmetaviz_table <- function(merged) {
  reasons <- merged$downgrade_reason
  if (is.null(reasons)) reasons <- rep("", nrow(merged))
  data.frame(
    Comparison                  = gsub(" vs ", ":", merged$comparison),
    `Number of studies`         = merged$n_studies,
    `Within-study bias`         = merged$within_study_bias,
    `Reporting bias`            = merged$reporting_bias,
    Indirectness                = merged$indirectness,
    Imprecision                 = merged$imprecision,
    Heterogeneity               = merged$heterogeneity,
    Incoherence                 = merged$incoherence,
    `Confidence rating`         = ifelse(nzchar(merged$confidence), merged$confidence,
                                         merged$suggested_confidence),
    `Reason(s) for downgrading` = reasons,
    stringsAsFactors = FALSE, check.names = FALSE
  )
}
