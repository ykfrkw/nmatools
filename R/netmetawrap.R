#' One-stop Network Meta-Analysis Wrapper
#'
#' Runs a complete NMA pipeline and saves all outputs. Column names are given
#' as quoted strings, e.g. `studlab = "id"`. Non-column arguments (`sm`,
#' `reference.group`, etc.) are always strings.
#'
#' Note: in a direct `netmetawrap()` call the column arguments also accept
#' unquoted names (like `meta::pairwise()`), but [run_nma_batch()] requires
#' quoted strings, so quoting everywhere keeps both call styles working.
#'
#' @section Data preparation:
#' Rows with a missing `n` / `event` (binary) or `n` / mean / SD (continuous)
#' are dropped first. A warning names the studies when other rows of the same
#' study are kept; studies that do not report the outcome at all are listed in
#' a message. Rows that share a study label and a treatment are then pooled into
#' one arm (events and sample sizes are summed; means and SDs are combined),
#' and a warning names those studies. This suits dose arms of one treatment. It
#' is wrong for repeated time points or for different trials with the same
#' label, which must be removed or relabelled beforehand. Numeric columns
#' stored as factor or text are converted by their label; text that is not a
#' number is an error.
#'
#' @section Zero cells and the continuity correction:
#' The inverse-variance (IV) analysis of a binary outcome adds a continuity
#' correction of 0.5 to studies with a zero cell. When such studies exist, a
#' warning names them and two extra files are saved:
#' `zero_cells_{outcome}.txt` and `zero_cell_comparison_{outcome}.xlsx`, which
#' set the primary result next to a Mantel-Haenszel analysis without
#' correction. Analyses without zero cells do not depend on the correction.
#' Versions before 0.3.0 used 0.001, which gives a study with a zero cell almost
#' no weight. Use `netmeta_args = list(incr = 0.001)` to reproduce those results.
#'
#' @section When `rare_events = "auto"` switches to Mantel-Haenszel:
#' The switch happens when at least one of these conditions holds. The event
#' rate is total events / total participants over all arms.
#' \enumerate{
#'   \item The overall event rate, or the event rate of any one treatment, is
#'     below 1% (`rare_rate_flag`).
#'   \item Any treatment has zero events in all its trials
#'     (`one_arm_total_zero`).
#'   \item At least one study has an arm with zero events and the overall event
#'     rate is below 5% (`sparse_zero_pattern`). One such arm is enough,
#'     whatever the number of studies.
#'   \item At least 50% of studies have an arm with zero events and the overall
#'     event rate is below 5% (`high_zero_fraction`; implied by condition 3).
#'   \item At most one study has events in all its arms, at least one study has
#'     an arm with zero events, and the overall event rate is below 10%
#'     (`few_informative`).
#' }
#' The Mantel-Haenszel model is a common-effect model: it ignores
#' between-study heterogeneity. The random-effects IV result is therefore also
#' saved (`sensitivity_iv_re_{outcome}.rds` / `.txt`). Treatments and studies
#' that the Mantel-Haenszel method cannot use (for example a treatment with
#' zero events in all trials) are listed in `rare_diagnostics_{outcome}.txt`
#' and `netmeta_{outcome}.txt`.
#'
#' @section Reading the league table:
#' `leaguetable_{outcome}.xlsx` has treatments on the diagonal, best P-score
#' first. The lower triangle holds the network estimates (column treatment
#' versus row treatment); the upper triangle holds the direct pairwise
#' estimates (row treatment versus column treatment).
#'
#' @param data Data frame in arm-level format (one row per study arm).
#' @param studlab Quoted column name for study labels, e.g. `"id"`
#'   (an unquoted name also works in a direct call, but not via
#'   [run_nma_batch()]).
#' @param treat Quoted column name for treatment.
#' @param outcome Outcome name used for the output sub-directory and file names.
#' @param n Quoted column name for sample size.
#' @param event Quoted column name for event count (binary only).
#' @param mean_col Quoted column name for arm mean (continuous only).
#' @param sd_col Quoted column name for arm SD (continuous only).
#' @param sm Effect measure: `"OR"`, `"RR"`, `"SMD"`, or `"MD"`. `"SMD"` is
#'   Cohen's d, not Hedges' g: `meta::pairwise()` always uses Cohen's d because
#'   Hedges' g is not consistent in multi-arm studies. Report it as Cohen's d.
#' @param reference.group Reference treatment (string). `NULL` = auto (largest n).
#' @param small.values `"undesirable"` (default) or `"desirable"`. Stored in the
#'   returned and saved object, so `netmeta::netrank()` uses it. The best
#'   treatment is at the top of the forest plot in both cases.
#' @param path Base output directory. Defaults to `"./outputs"`.
#'   The function creates `{path}/{outcome}/` automatically.
#' @param netmeta_args Named list of extra arguments forwarded to
#'   `netmeta::netmeta()` or `netmeta::netmetabin()`, overriding defaults.
#'   Defaults include `method.tau = "REML"` for the random-effects models
#'   (continuous outcomes and binary `method = "Inverse"`), matching the
#'   CINeMA GUI. Because `netmetabin()` has no `method.tau` argument, it is
#'   applied there through a temporary
#'   `meta::settings.meta(method.tau.netmeta = )` that is restored afterwards;
#'   it is not used for `method = "MH"` / `"NCH"`. Override with e.g.
#'   `netmeta_args = list(method.tau = "DL")`. The continuity correction of the
#'   IV analysis is `incr = 0.5` (see "Zero cells and the continuity
#'   correction").
#' @param forest_args Named list of extra arguments forwarded to all
#'   `forest()` calls, overriding defaults.
#' @param netpairwise_args Named list of extra arguments forwarded to
#'   `netmeta::netpairwise()`.
#' @param netsplit_args Named list of extra arguments forwarded to
#'   `netmeta::netsplit()`.
#' @param a4_rows_per_page Estimated max rows per A4 page for large plots.
#'   Default: `45`.
#' @param funnel_min_studies Minimum number of studies (k) per pairwise
#'   comparison required to draw a contour-enhanced funnel plot.
#'   Default: `10L`.
#' @param rare_events One of `"auto"` (default), `"always"`, `"never"`.
#'   Controls the rare-event NMA workflow for binary outcomes:
#'   - `"auto"`: run diagnostics; if `rare_flow = TRUE` (exact conditions in
#'     the section on `"auto"`; they mirror `pmatools`), switch the
#'     primary `netmetabin` call to common-effect Mantel-Haenszel without
#'     continuity correction (Efthimiou et al. 2019, Stat Med 38:2992-3012)
#'     and additionally fit a 4-method sensitivity panel
#'     (MH / NCH / IV-FE-CC / IV-RE-CC).
#'   - `"always"`: skip the auto-detection and force the rare-event workflow.
#'   - `"never"`: skip diagnostics and the sensitivity panel entirely;
#'     keep the existing IV default.
#'
#'   Mantel-Haenszel NMA is available for the odds ratio only. With another
#'   `sm`, `"auto"` keeps the IV analysis and warns, and `"always"` stops with
#'   an error.
#'
#'   For continuous outcomes the argument is ignored.
#' @param trim Trim whitespace from output PDFs via `magick`. Default: `TRUE`.
#' @param trim_fuzz Fuzz (percent) used to decide which near-white pixels
#'   count as background when trimming. Default: `30L`.
#' @param trim_margin Width of the uniform white border (inches) added on all
#'   four sides of every trimmed figure and of every page of paged figures.
#'   Use `0` for a tight crop. Ignored when `trim = FALSE`, except for the
#'   contributions heatmap (drawn by ggplot2, never trimmed), which always uses
#'   it as its plot margin. Default: `0.2`.
#' @param .subnet_label Internal -- subnetwork label appended to file names.
#'
#' @return Invisibly, the fitted `netmeta`/`netmetabin` object, or `NULL` when
#'   subnetworks are detected.
#'
#' @seealso [run_nma_batch()] to run the same pipeline over several outcomes;
#'   [plot_transitivity()] for the transitivity companion plot.
#'
#' @examples
#' \dontrun{
#' # Quoted column names (recommended: the same style works in run_nma_batch())
#' netmetawrap(
#'   data            = w2i_trials,
#'   studlab         = "id",
#'   treat           = "t",
#'   outcome         = "remission_lt",
#'   n               = "n",
#'   event           = "r",
#'   sm              = "OR",
#'   reference.group = "Pharmacotherapy",
#'   small.values    = "undesirable"
#' )
#'
#' # Continuous outcome
#' netmetawrap(
#'   data     = my_data,
#'   studlab  = "study",
#'   treat    = "treatment",
#'   outcome  = "sleep_efficiency",
#'   n        = "n",
#'   mean_col = "se_mean",
#'   sd_col   = "se_sd",
#'   sm       = "SMD"
#' )
#'
#' # Unquoted names are also accepted in a direct call (not via run_nma_batch())
#' netmetawrap(
#'   data    = w2i_trials,
#'   studlab = id,
#'   treat   = t,
#'   outcome = "remission_lt",
#'   n       = n,
#'   event   = r,
#'   sm      = "OR"
#' )
#' }
#' @export
netmetawrap <- function(
    data,
    studlab,
    treat,
    outcome,
    n,
    event            = NULL,
    mean_col         = NULL,
    sd_col           = NULL,
    sm,
    reference.group  = NULL,
    small.values     = "undesirable",
    path             = "./outputs",
    netmeta_args     = list(),
    forest_args      = list(),
    netpairwise_args = list(),
    netsplit_args    = list(),
    a4_rows_per_page   = 45L,
    funnel_min_studies = 10L,
    rare_events        = c("auto", "always", "never"),
    trim               = TRUE,
    trim_fuzz          = 30L,
    trim_margin        = 0.2,
    .subnet_label      = NULL
) {

  rare_events <- match.arg(rare_events)

  # -- 0. NSE -> string (must run before any evaluation of column args) ---------
  studlab  <- .nse_col(substitute(studlab))
  treat    <- .nse_col(substitute(treat))
  n        <- .nse_col(substitute(n))
  event    <- .nse_col(substitute(event))
  mean_col <- .nse_col(substitute(mean_col))
  sd_col   <- .nse_col(substitute(sd_col))

  # -- 1. Validate -------------------------------------------------------------
  is_binary     <- !is.null(event) && is.null(mean_col)
  is_continuous <- is.null(event)  && !is.null(mean_col) && !is.null(sd_col)
  if (!is_binary && !is_continuous) {
    stop(
      "Specify either `event` (binary) or both `mean_col` + `sd_col` (continuous)."
    )
  }

  is_or <- identical(toupper(netmeta_args$sm %||% sm), "OR")
  if (is_binary && rare_events == "always" && !is_or) {
    stop(
      "rare_events = \"always\" needs sm = \"OR\": the Mantel-Haenszel and ",
      "non-central hypergeometric NMA give odds ratios only (got sm = \"",
      netmeta_args$sm %||% sm, "\"). Use sm = \"OR\", or rare_events = ",
      "\"never\" for an inverse-variance analysis.",
      call. = FALSE
    )
  }

  # -- 2. Output directory ------------------------------------------------------
  dir_suffix <- if (!is.null(.subnet_label)) paste0("_subnet_", .subnet_label) else ""
  file_label <- paste0(outcome, dir_suffix)
  output_dir <- file.path(path, file_label)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  message("[ netmetawrap ] Starting: ", file_label)

  # -- 3. Arm-level data preparation ------------------------------------------
  df <- .prepare_data(data, studlab, treat, n, event, mean_col, sd_col,
                      is_binary)

  # -- 4. Save data CSV --------------------------------------------------------
  df_multi <- df |>
    dplyr::group_by(studlab) |>
    dplyr::filter(dplyr::n() >= 2L) |>
    dplyr::ungroup()
  utils::write.csv(
    df_multi,
    file.path(output_dir, paste0("data_", file_label, ".csv")),
    row.names = FALSE
  )

  # -- 5. Pairwise conversion --------------------------------------------------
  if (is_binary) {
    df_pw <- meta::pairwise(
      data    = df,
      studlab = studlab,
      treat   = treatment,
      n       = n,
      event   = event,
      sm      = sm,
      common  = FALSE,
      random  = TRUE
    )
  } else {
    df_pw <- meta::pairwise(
      data    = df,
      studlab = studlab,
      treat   = treatment,
      n       = n,
      mean    = mean_val,
      sd      = sd_val,
      sm      = sm,
      common  = FALSE,
      random  = TRUE
    )
  }

  # -- 6. Subnetwork detection -------------------------------------------------
  net_conn <- netmeta::netconnection(df_pw)
  if (net_conn$n.subnets > 1L) {
    message(
      "[ netmetawrap ] ", net_conn$n.subnets,
      " subnetworks detected -- running each separately."
    )
    subnet_map <- tibble::tibble(
      studlab = net_conn$studlab,
      subnet  = net_conn$subnet
    )

    purrr::walk(unique(subnet_map$subnet), function(s) {
      sub_studies <- subnet_map |>
        dplyr::filter(subnet == s) |>
        dplyr::pull(studlab)
      sub_data <- data |>
        dplyr::filter(.data[[studlab]] %in% sub_studies)

      valid_trts <- unique(sub_data[[treat]])
      ref <- if (!is.null(reference.group) && reference.group %in% valid_trts) {
        reference.group
      } else {
        sub_data |>
          dplyr::group_by(.data[[treat]]) |>
          dplyr::summarise(total_n = sum(.as_numeric_col(.data[[n]], n),
                                         na.rm = TRUE),
                           .groups = "drop") |>
          dplyr::arrange(dplyr::desc(total_n)) |>
          dplyr::slice(1L) |>
          dplyr::pull(.data[[treat]])
      }

      # Use do.call so column-name strings are passed correctly through NSE
      do.call(netmetawrap, list(
        data             = sub_data,
        studlab          = studlab,
        treat            = treat,
        outcome          = outcome,
        n                = n,
        event            = event,
        mean_col         = mean_col,
        sd_col           = sd_col,
        sm               = sm,
        reference.group  = ref,
        small.values     = small.values,
        path             = file.path(path, outcome),
        netmeta_args     = netmeta_args,
        forest_args      = forest_args,
        netpairwise_args   = netpairwise_args,
        netsplit_args      = netsplit_args,
        a4_rows_per_page   = a4_rows_per_page,
        funnel_min_studies = funnel_min_studies,
        rare_events        = rare_events,
        trim               = trim,
        trim_fuzz          = trim_fuzz,
        trim_margin        = trim_margin,
        .subnet_label      = s
      ))
    })
    return(invisible(NULL))
  }

  # -- 7. Auto reference group -------------------------------------------------
  if (is.null(reference.group)) {
    reference.group <- .auto_reference(df)
    message("[ netmetawrap ] Auto-selected reference group: ", reference.group)
  }

  # -- 7b. Rare-event diagnostics (binary only) --------------------------------
  rare_diag <- NULL
  use_rare  <- FALSE
  rare_file <- file.path(output_dir,
                         paste0("rare_diagnostics_", file_label, ".txt"))
  if (is_binary) {
    if (rare_events == "always") {
      use_rare <- TRUE
      rare_diag <- tryCatch(.rare_nma_diagnostics(df_pw),
                            error = function(e) {
                              message("[ netmetawrap ] Rare diagnostics failed: ",
                                      conditionMessage(e))
                              NULL
                            })
    } else if (rare_events == "auto") {
      rare_diag <- tryCatch(.rare_nma_diagnostics(df_pw),
                            error = function(e) {
                              message("[ netmetawrap ] Rare diagnostics failed: ",
                                      conditionMessage(e))
                              NULL
                            })
      use_rare <- isTRUE(rare_diag$rare_flow)
      if (use_rare && !is_or) {
        use_rare <- FALSE
        rare_diag$recommendation <- paste0(
          "Rare-event data, but Mantel-Haenszel NMA gives odds ratios only and ",
          "sm = \"", sm, "\" was requested. The primary analysis stays ",
          "inverse-variance and can be biased with sparse data. ",
          "Use sm = \"OR\" for the rare-event workflow."
        )
        warning("[ netmetawrap ] ", file_label, ": ", rare_diag$recommendation,
                call. = FALSE)
      }
    }

    if (!is.null(rare_diag)) {
      writeLines(format(rare_diag), rare_file)
    }
  } else if (rare_events == "always") {
    warning("rare_events = 'always' is ignored for continuous outcomes; ",
            "running standard IV NMA.")
  }

  # -- 8. Run netmeta / netmetabin ---------------------------------------------
  if (is_binary) {
    if (use_rare) {
      message(sprintf(
        "[ netmetawrap ] Rare-event workflow active%s. Primary method = MH-NMA (common-effect, no continuity correction).",
        if (!is.null(rare_diag))
          sprintf(" (overall event rate = %.2f%%, zero-arm studies = %d/%d)",
                  100 * (rare_diag$event_rate_overall %||% NA_real_),
                  rare_diag$zero_cell_k %||% NA_integer_,
                  rare_diag$k %||% NA_integer_)
        else ""))
      default_nm <- list(
        sm              = sm,
        reference.group = reference.group,
        small.values    = small.values,
        sort            = TRUE,
        common          = TRUE,
        random          = FALSE,
        method          = "MH",
        incr            = 0,
        cc.pooled       = FALSE
      )
    } else {
      default_nm <- .default_iv_args(sm, reference.group, small.values)
    }
    fit_args <- utils::modifyList(default_nm, netmeta_args)
    if (fit_args$method %in% c("MH", "NCH", "LRP") && !is_or) {
      stop("netmeta_args$method = \"", fit_args$method, "\" gives odds ratios ",
           "only; use sm = \"OR\".", call. = FALSE)
    }
    net_meta <- .call_netmetabin(df_pw, fit_args)
  } else {
    default_nm <- list(
      reference.group = reference.group,
      small.values    = small.values,
      sort            = TRUE,
      common          = FALSE,
      random          = TRUE,
      method.tau      = "REML"
    )
    fit_args <- utils::modifyList(default_nm, netmeta_args)
    net_meta <- do.call(netmeta::netmeta, c(list(df_pw), fit_args))
  }
  small.values <- fit_args$small.values

  # Common-effect only (e.g. the MH-NMA path)? Labels, league table and the
  # secondary plots follow the model that was really fitted.
  is_common_model <- isTRUE(net_meta$common) && !isTRUE(net_meta$random)
  is_iv_binary    <- is_binary && identical(fit_args$method, "Inverse")

  # MH / NCH drop arms without events (or with only events): record which ones.
  excluded <- character(0)
  if (is_binary && fit_args$method %in% c("MH", "NCH")) {
    excluded <- .describe_mh_exclusions(df_pw, net_meta)
    if (length(excluded) > 0L) {
      excluded <- c(paste0("Excluded from the primary analysis (",
                           fit_args$method, "):"), excluded)
      message("[ netmetawrap ] ", paste(excluded, collapse = "\n"))
      if (!is.null(rare_diag))
        cat("", excluded, file = rare_file, sep = "\n", append = TRUE)
    }
    if (!(reference.group %in% net_meta$trts)) {
      stop("The reference treatment \"", reference.group, "\" was excluded from ",
           "the ", fit_args$method, " analysis (no usable events). Choose ",
           "another reference.group, or rare_events = \"never\".",
           call. = FALSE)
    }
  }

  # -- 9. Save RDS + text summary ----------------------------------------------
  net_txt <- file.path(output_dir, paste0("netmeta_", file_label, ".txt"))
  saveRDS(net_meta,
          file.path(output_dir, paste0("netmeta_", file_label, ".rds")))
  utils::capture.output(
    print(net_meta),
    file = net_txt
  )
  if (length(excluded) > 0L)
    cat("", excluded, file = net_txt, sep = "\n", append = TRUE)

  # Zero cells under inverse variance: the correction drives those studies.
  if (is_iv_binary) {
    .report_zero_cells(df_pw, net_meta, fit_args, reference.group,
                       output_dir, file_label)
  }

  # -- 9b. Rare-event sensitivity panel (binary + use_rare) --------------------
  if (is_binary && use_rare) {
    .save_iv_re_sensitivity(df_pw, sm, reference.group, small.values,
                            netmeta_args, output_dir, file_label, rare_file)

    sens_table <- tryCatch(
      .run_rare_nma_sensitivity(df_pw, sm = sm,
                                reference.group = reference.group,
                                small.values = small.values),
      error = function(e) {
        message("[ netmetawrap ] Sensitivity panel failed: ",
                conditionMessage(e))
        NULL
      }
    )
    if (!is.null(sens_table)) {
      saveRDS(sens_table,
              file.path(output_dir,
                        paste0("method_table_", file_label, ".rds")))
      writexl::write_xlsx(
        .format_rare_method_table(sens_table, reference.group),
        path = file.path(output_dir,
                         paste0("method_comparison_", file_label, ".xlsx"))
      )
      tryCatch(
        plot_rare_nma_sensitivity(
          sens_table,
          sm = sm,
          reference.group = reference.group,
          file = file.path(output_dir,
                           paste0("forest_rare_sensitivity_",
                                  file_label, ".pdf")),
          title = sprintf("%s \u2014 rare-event sensitivity", outcome)
        ),
        error = function(e) {
          message("[ netmetawrap ] Sensitivity forest failed: ",
                  conditionMessage(e))
        }
      )
    }
  }

  # -- 10. Consistency tests ----------------------------------------------------
  # Global (design-based decomposition)
  utils::capture.output(
    print(netmeta::decomp.design(net_meta)),
    file = file.path(output_dir, paste0("global_test_", file_label, ".txt"))
  )

  # Local (netsplit)
  ns_obj <- do.call(
    netmeta::netsplit,
    c(list(net_meta),
      utils::modifyList(list(prediction = !is_common_model), netsplit_args))
  )
  utils::capture.output(
    print(ns_obj),
    file = file.path(output_dir, paste0("local_test_", file_label, ".txt"))
  )

  # -- 11. League table ---------------------------------------------------------
  # Build a treatment ordering by P-score on the active model.
  rk <- netmeta::netrank(net_meta, small.values = small.values)
  rk_vec <- if (is_common_model) {
    rk$ranking.common %||% rk$ranking.fixed %||% rk$Pscore.fixed
  } else {
    rk$ranking.random %||% rk$Pscore.random
  }
  league_seq <- if (!is.null(rk_vec) && all(is.finite(rk_vec))) {
    names(rk_vec)[rev(order(rk_vec))]
  } else {
    net_meta$trts
  }

  league <- netmeta::netleague(
    net_meta,
    digits    = 2L,
    bracket   = "(",
    separator = " to ",
    seq       = league_seq,
    common    = is_common_model,
    random    = !is_common_model
  )
  league_tbl <- if (is_common_model) league$common else league$random
  writexl::write_xlsx(
    as.data.frame(league_tbl),
    col_names = FALSE,
    path = file.path(output_dir, paste0("leaguetable_", file_label, ".xlsx"))
  )

  # -- 12. Shared plot setup ----------------------------------------------------
  n_trts         <- length(net_meta$trts)
  forest_w       <- .calc_forest_width(net_meta)
  forest_h_ref   <- .calc_forest_height(n_trts)
  xlim_ref       <- .calc_xlim(net_meta, reference.group, sm, wide = FALSE)
  xlim_wide      <- .calc_xlim(net_meta, reference.group, sm, wide = TRUE)

  # Effective leftcols: user override takes priority over default
  default_leftcols   <- c("studlab", "n.trts")
  effective_leftcols <- forest_args$leftcols %||% default_leftcols
  add_rows           <- .calc_add_rows(net_meta, effective_leftcols)

  # forest.netmeta() draws rows in ascending order of sortvar, and P-scores are
  # computed with the small.values stored in net_meta (1 = best). Sorting by
  # -Pscore puts the best treatment on top for either direction of benefit.
  sort_var <- quote(-Pscore)

  # -- 13. Netgraph -------------------------------------------------------------
  .save_plot(
    file      = file.path(output_dir, paste0("netgraph_", file_label, ".pdf")),
    width     = 10,
    height    = 10,
    trim      = trim,
    trim_fuzz = trim_fuzz,
    trim_margin = trim_margin,
    expr = {
      # netgraph() draws with xpd = TRUE, so labels are clipped at the figure
      # region: reserve room for the longest label on every side.
      graphics::par(mar = .netgraph_mar(net_meta$trts))
      netmeta::netgraph(
        net_meta,
        seq                   = "optimal",
        col                   = "black",
        plastic               = FALSE,
        points                = TRUE,
        pch                   = 21L,
        cex.points            = n_trts,
        col.points            = "black",
        bg.points             = "gray",
        thickness             = "number.of.studies",
        multiarm              = FALSE,
        number.of.studies     = TRUE,
        pos.number.of.studies = 0.45
      )
    }
  )

  # -- 14. Forest plot vs reference (PlotForestPlots.R style) -------------------
  forest_common <- if (is.null(forest_args$pooled)) is_common_model else
    !identical(forest_args$pooled, "random")
  default_forest <- list(
    smlab                    = paste0(outcome, "\n(",
                                      .model_label(net_meta, forest_common),
                                      ")"),
    leftcols                 = default_leftcols,
    sortvar                  = sort_var,
    xlim                     = xlim_ref,
    add.rows.before.reference = add_rows
  )
  merged_forest <- utils::modifyList(default_forest, forest_args)

  .save_fitted_plot(
    file        = file.path(output_dir, paste0("forest_", file_label, ".pdf")),
    plot_fn     = function() do.call(meta::forest, c(list(net_meta), merged_forest)),
    width_hint  = forest_w,
    height_hint = forest_h_ref,
    trim        = trim,
    trim_fuzz   = trim_fuzz,
    trim_margin = trim_margin
  )

  # -- 15. Netpairwise forest ---------------------------------------------------
  np_args <- utils::modifyList(
    list(common = is_common_model, random = !is_common_model,
         prediction = !is_common_model),
    netpairwise_args
  )
  # Contrasts that MH / NCH could not use have no finite estimate and would
  # break the pooled plot; they are listed in the text files instead.
  np_net <- net_meta
  if (length(excluded) > 0L && !is.null(np_net$data$.drop)) {
    np_net$data <- np_net$data[!np_net$data$.drop, , drop = FALSE]
  }
  np_obj    <- do.call(netmeta::netpairwise, c(list(np_net), np_args))
  np_common <- isTRUE(np_args$common) && !isTRUE(np_args$random)

  default_np_forest <- list(
    smlab      = paste0(outcome, "\n(", .model_label(np_obj, np_common), ")"),
    leftcols   = "studlab",
    xlim       = xlim_wide,
    prediction = !np_common
  )
  np_forest_merged <- utils::modifyList(default_np_forest, forest_args)

  .save_metalist_paged(
    obj         = np_obj,
    forest_args = np_forest_merged,
    file_base   = file.path(output_dir,
                            paste0("forest_netpairwise_", file_label)),
    width       = forest_w + 4,
    a4_rows     = a4_rows_per_page,
    trim        = trim,
    trim_fuzz   = trim_fuzz,
    trim_margin = trim_margin
  )

  # -- 16. Netsplit forest ------------------------------------------------------
  .save_netsplit_paged(
    ns_obj      = ns_obj,
    prediction  = !is_common_model,
    forest_args = forest_args,
    file_base   = file.path(output_dir,
                            paste0("forest_netsplit_", file_label)),
    width       = forest_w + 2,
    a4_rows     = a4_rows_per_page,
    trim        = trim,
    trim_fuzz   = trim_fuzz,
    trim_margin = trim_margin
  )

  # -- 17. Contour-enhanced funnel plots (pairs with >= funnel_min_studies) ------
  # Build per-comparison meta objects from df_pw (works on all netmeta versions;
  # netmeta >= 3.x no longer returns per-comparison objects from netpairwise).
  funnel_pairs <- .build_funnel_pairs(df_pw, sm = sm,
                                      min_studies = funnel_min_studies)

  if (length(funnel_pairs) > 0L) {
    message("[ netmetawrap ] Saving contour-enhanced funnel plots for ",
            length(funnel_pairs), " pair(s) with k \u2265 ", funnel_min_studies, ".")

    pair_labels <- names(funnel_pairs)
    if (is.null(pair_labels))
      pair_labels <- paste0("pair_", seq_along(funnel_pairs))

    for (i in seq_along(funnel_pairs)) {
      m_pw  <- funnel_pairs[[i]]
      lbl   <- if (nzchar(pair_labels[i])) pair_labels[i] else paste0("pair_", i)
      fname <- gsub("[^A-Za-z0-9_-]", "_", lbl)

      tryCatch(
        .save_plot(
          file      = file.path(output_dir,
                                paste0("funnel_pairwise_", file_label, "_", fname, ".pdf")),
          width     = 7,
          height    = 6,
          trim      = trim,
          trim_fuzz = trim_fuzz,
          trim_margin = trim_margin,
          expr      = {
            meta::funnel(
              m_pw,
              contour.levels = c(0.90, 0.95, 0.99),
              col.contour    = c("darkgray", "gray", "lightgray"),
              main           = lbl,
              studlab        = TRUE
            )
            graphics::legend(
              "topright",
              fill   = c("darkgray", "gray", "lightgray"),
              legend = c("p < 0.10", "p < 0.05", "p < 0.01"),
              bg     = "white"
            )
          }
        ),
        error = function(e)
          message("[ netmetawrap ] funnel plot failed for ", lbl, ": ",
                  conditionMessage(e))
      )
    }
  }

  # -- 18. Direct evidence contributions (netcontrib) ---------------------------
  # netmeta >= 3.x dropped the plot() method for netcontrib objects; render the
  # contribution matrix as a labelled ggplot2 heatmap instead.
  tryCatch({
    # `method` selects the netcontrib ALGORITHM (default "shortestpath"), not the
    # effect model; call with the default and pick the matrix by model type.
    nc_obj    <- netmeta::netcontrib(net_meta)
    cm        <- if (is_common_model) nc_obj$common else nc_obj$random
    cm        <- cm %||% nc_obj$random %||% nc_obj$common
    nc_w      <- max(8, n_trts * 1.5)
    nc_h      <- max(6, n_trts * 1.0)
    .save_netcontrib_heatmap(
      cm     = cm,
      outcome = outcome,
      file   = file.path(output_dir,
                         paste0("contributions_", file_label, ".pdf")),
      width  = nc_w,
      height = nc_h,
      margin_in = trim_margin
    )
  }, error = function(e) {
    message("[ netmetawrap ] netcontrib skipped: ", conditionMessage(e))
  })

  message("[ netmetawrap ] Done: ", file_label)
  invisible(net_meta)
}

# netmetabin() has no `method.tau` formal and silently drops it from `...`;
# its Inverse path calls netmeta() without it, so tau follows meta's global
# "method.tau.netmeta" setting. Set that one key only while `expr` runs and
# restore it even on error, so the user's session settings are untouched.
.with_netmeta_tau <- function(method_tau, expr) {
  if (is.null(method_tau)) return(expr)
  # netmeta registers "method.tau.netmeta" with meta when its namespace loads.
  loadNamespace("netmeta")
  old_tau <- meta::gs("method.tau.netmeta")
  meta::settings.meta(method.tau.netmeta = method_tau, quietly = TRUE)
  on.exit(
    meta::settings.meta(method.tau.netmeta = old_tau, quietly = TRUE),
    add = TRUE
  )
  expr
}

# Call netmetabin() with an argument list that may carry `method.tau`.
# MH / NCH estimate no tau, so method.tau is dropped and settings are left
# alone (netmetabin's own default method is "MH").
.call_netmetabin <- function(df_pw, args) {
  method_tau <- args$method.tau
  args$method.tau <- NULL
  is_inverse <- identical(args$method %||% "MH", "Inverse")
  if (!is_inverse) {
    return(do.call(netmeta::netmetabin, c(list(df_pw), args)))
  }
  fit <- .with_netmeta_tau(
    method_tau,
    do.call(netmeta::netmetabin, c(list(df_pw), args))
  )
  # The Inverse path of netmetabin() does not hand small.values to netmeta(),
  # so the object would carry meta's default and netrank() would be reversed.
  if (!is.null(args$small.values)) fit$small.values <- args$small.values
  fit
}

# Default netmetabin() arguments of the inverse-variance random-effects model.
.default_iv_args <- function(sm, reference.group, small.values) {
  list(
    sm              = sm,
    reference.group = reference.group,
    small.values    = small.values,
    sort            = TRUE,
    common          = FALSE,
    random          = TRUE,
    method          = "Inverse",
    incr            = 0.5,
    method.tau      = "REML"
  )
}

# Model name for plot headings, from a fitted netmeta or netpairwise object.
.model_label <- function(fit, is_common) {
  if (!is_common) return("Random Effects Model")
  switch(
    fit$method %||% "",
    MH  = "Common Effect Model, Mantel-Haenszel",
    NCH = "Common Effect Model, non-central hypergeometric",
    "Common Effect Model"
  )
}

# Null-coalescing operator (used internally)
`%||%` <- function(a, b) if (!is.null(a)) a else b
