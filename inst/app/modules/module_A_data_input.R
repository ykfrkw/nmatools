# =============================================================================
# Module A: Data Input & Preprocessing
# =============================================================================
#
# FLOW (v2 – auto-detection + column mapping):
#   1. Upload file (CSV/XLSX) or load built-in demo data
#   2. App auto-detects structural format; user confirms format, outcome type,
#      and effect measure
#   3. Column mapping — user maps data columns to required fields
#   4. ROB / indirectness value mapping — only when non-standard values found
#   [Validation banner + NMA settings + Run button appear when data is valid]
#
# SUPPORTED STRUCTURAL FORMATS:
#   long       — one row per treatment arm
#                  continuous: studlab / treat / n / mean / sd
#                  binary:     studlab / treat / n / event
#   comparison — one row per pairwise comparison
#                  generic:    studlab / t1 / t2 / y / se
#   wide       — one row per study; multiple numbered arm columns
#                  continuous: studlab / treat1 / n1 / mean1 / sd1 / treat2 / …
#                  binary:     studlab / treat1 / n1 / event1 / treat2 / …
#
# ROB / INDIRECTNESS COLUMNS (all formats):
#   Values must be "low", "some concerns", or "high" — OR mapped in the
#   ROB/Indirectness Value Mapping panel.
#   Without the column, or in a blank cell, the study is not rated (NA).
#
# OUTPUT (unchanged API):
#   processed_data() → list(data, error, warning)  — pairwise-format data frame
#   nma_settings()   → list(effect_measure, ref_treatment, …)
#   run_trigger      → reactive integer (increments on each run)
# =============================================================================

library(shiny)
library(DT)
library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(netmeta)

ROB_LEVELS   <- c("low", "some concerns", "high")
INDIR_LEVELS <- c("low", "some concerns", "high")

# ============================================================================
# FORMAT / COLUMN DETECTION HELPERS
# ============================================================================

#' Detect structural format of an NMA data frame.
#' @param df Data frame (column names already lower-cased & trimmed).
#' @return "long" | "comparison" | "wide"
detect_data_format <- function(df) {
  cols <- tolower(trimws(names(df)))

  # Comparison format: pre-computed pairwise (t1/t2/y/se or variants)
  has_pairwise <- (all(c("y", "se") %in% cols) &&
    (all(c("t1", "t2") %in% cols) ||
     all(c("treat1", "treat2") %in% cols) ||
     all(c("treatment1", "treatment2") %in% cols))) ||
    (all(c("te", "sete") %in% cols) &&
     any(c("t1", "t2", "treat1", "treat2") %in% cols))
  if (has_pairwise) return("comparison")

  # Wide format: ≥2 numbered arm columns (treat1/treat2, n1/n2, etc.)
  n_treat_num <- sum(grepl("^(treat|treatment|arm)[0-9]+$", cols))
  n_n_num     <- sum(grepl("^n[0-9]+$", cols))
  n_out_num   <- sum(grepl("^(mean|sd|event|events)[0-9]+$", cols))
  if (n_treat_num >= 2 || (n_n_num >= 2 && n_out_num >= 2)) return("wide")

  # Default: long (arm-level)
  "long"
}

#' Auto-detect outcome type from column names.
#' @return "continuous" | "binary"
detect_outcome_type <- function(df) {
  cols <- tolower(trimws(names(df)))
  if (any(grepl("^event", cols))) "binary" else "continuous"
}

#' Find first matching column name (case-insensitive). Returns "(none)" if no match.
find_col <- function(all_cols, candidates) {
  m <- match(tolower(candidates), tolower(all_cols))
  m <- m[!is.na(m)]
  if (length(m) > 0) all_cols[m[1]] else "(none)"
}

#' Suggest column mapping for long format.
suggest_long_cols <- function(cols, outcome_type) {
  base <- list(
    studlab = find_col(cols, c("studlab", "study", "studyid", "study_id", "author", "id")),
    treat   = find_col(cols, c("treat", "treatment", "arm", "intervention", "trt", "t")),
    n       = find_col(cols, c("n", "total", "n_total", "sample_size"))
  )
  out <- if (outcome_type == "continuous") {
    list(
      mean = find_col(cols, c("mean", "m", "mn", "mean_outcome")),
      sd   = find_col(cols, c("sd", "std", "stdev", "std_dev"))
    )
  } else {
    list(event = find_col(cols, c("event", "events", "responders", "r", "count", "n_event")))
  }
  c(base, out, list(
    rob          = find_col(cols, c("rob", "risk_of_bias", "bias", "quality", "overall")),
    indirectness = find_col(cols, c("indirectness", "indir", "applicability", "directness"))
  ))
}

#' Suggest column mapping for comparison (pairwise) format.
suggest_comparison_cols <- function(cols) {
  list(
    studlab      = find_col(cols, c("studlab", "study", "studyid", "study_id", "author", "id")),
    t1           = find_col(cols, c("t1", "treat1", "treatment1", "control", "ref")),
    t2           = find_col(cols, c("t2", "treat2", "treatment2", "active", "exp")),
    y            = find_col(cols, c("y", "te", "eff", "effect", "smd", "or", "rr", "md", "yi", "es")),
    se           = find_col(cols, c("se", "sete", "sei", "se_effect", "standard_error")),
    rob          = find_col(cols, c("rob", "risk_of_bias", "bias", "quality", "overall")),
    indirectness = find_col(cols, c("indirectness", "indir", "applicability", "directness"))
  )
}

#' Detect numbered arm columns for wide format.
#' @return list(arm_nums, arms, studlab, rob, indirectness)
detect_wide_arms <- function(df, outcome_type) {
  cols       <- names(df)
  cols_lower <- tolower(cols)

  treat_idx <- which(grepl("^(treat|treatment|arm)[0-9]+$", cols_lower))
  arm_nums  <- if (length(treat_idx) >= 2) {
    sort(unique(as.integer(str_extract(cols_lower[treat_idx], "[0-9]+$"))))
  } else {
    n_idx <- which(grepl("^n[0-9]+$", cols_lower))
    sort(unique(as.integer(str_extract(cols_lower[n_idx], "[0-9]+$"))))
  }
  if (length(arm_nums) == 0) arm_nums <- 1:2

  find_arm_col <- function(base_pat, i) {
    m <- which(grepl(paste0("^(", base_pat, ")", i, "$"), cols_lower))
    if (length(m) > 0) cols[m[1]] else "(none)"
  }
  arms <- lapply(arm_nums, function(i) {
    base <- list(treat = find_arm_col("treat|treatment|arm", i),
                 n     = find_arm_col("n", i))
    if (outcome_type == "continuous") {
      c(base, list(mean = find_arm_col("mean|m", i), sd = find_arm_col("sd|std|stdev", i)))
    } else {
      c(base, list(event = find_arm_col("event|events|r", i)))
    }
  })

  list(
    arm_nums     = arm_nums,
    arms         = arms,
    studlab      = find_col(cols, c("studlab", "study", "studyid", "study_id", "author", "id")),
    rob          = find_col(cols, c("rob", "risk_of_bias", "bias", "quality", "overall")),
    indirectness = find_col(cols, c("indirectness", "indir", "applicability", "directness"))
  )
}

# Cells that say the study has no risk-of-bias or indirectness rating. They stay NA: a guessed
# rating would end in the suggested confidence.
UNRATED_VALUES <- c("", "na", "n/a", "not rated", "not assessed")
is_unrated <- function(x) is.na(x) | tolower(trimws(as.character(x))) %in% UNRATED_VALUES

#' Auto-map a single ROB/indirectness value to standard level.
auto_map_rob_value <- function(v) {
  v_clean <- tolower(trimws(as.character(v)))
  dplyr::case_when(
    v_clean %in% c("low", "l", "1", "low risk", "low risk of bias", "lo")        ~ "low",
    v_clean %in% c("some concerns", "some", "m", "moderate", "medium", "unclear",
                   "2", "moderate risk", "mod", "partial")                         ~ "some concerns",
    v_clean %in% c("high", "h", "3", "high risk", "serious", "critical", "hi")   ~ "high",
    TRUE                                                                            ~ "some concerns"
  )
}

#' Normalize R-side injected data (cinema(data = ...) / launch_nma_evaluator()).
#'
#' Applies the same column-alias auto-detection and ROB/indirectness value
#' auto-mapping that the upload path performs interactively, so pre-loaded
#' data frames accept the same aliases (e.g. id -> studlab, t -> treat,
#' r -> event) and value codings (L/M/H, 1/2/3) as GUI uploads.
#' @param df Data frame supplied by the user.
#' @param format "continuous" | "binary" | "pairwise"
#' @return Data frame with canonical column names and standard ROB levels.
normalize_injected_data <- function(df, format) {
  names(df) <- tolower(trimws(names(df)))

  # Column-alias detection (same candidate lists as the upload path)
  suggested <- if (format == "pairwise") {
    suggest_comparison_cols(names(df))
  } else {
    suggest_long_cols(names(df), outcome_type = format)
  }
  for (canonical in names(suggested)) {
    found <- suggested[[canonical]]
    if (found == "(none)") next          # leave missing; convert_*() reports it
    if (canonical %in% names(df)) next   # already canonical, no rename needed
    names(df)[names(df) == found] <- canonical
  }

  # ROB / indirectness value auto-mapping; values already standard are kept
  for (col in c("rob", "indirectness")) {
    if (col %in% names(df)) {
      is_missing  <- is_unrated(df[[col]])
      vals        <- tolower(trimws(as.character(df[[col]])))
      nonstandard <- !(vals %in% ROB_LEVELS)
      vals[nonstandard] <- auto_map_rob_value(df[[col]][nonstandard])
      vals[is_missing] <- NA_character_
      df[[col]] <- vals
    } else {
      df[[col]] <- NA_character_
    }
  }

  df
}

# The values a person maps to a risk level; missing ratings are not among them.
get_rated_values <- function(x) unique(as.character(x[!is_unrated(x)]))

#' Apply a value map to a character vector.
#' @param x Character vector of raw values.
#' @param value_map Named vector: names = raw values (lower-trimmed), values = standard levels.
#' @return Remapped character vector.
remap_values <- function(x, value_map) {
  x_lower <- tolower(trimws(as.character(x)))
  map_keys_lower <- tolower(trimws(names(value_map)))
  result <- x_lower
  for (i in seq_along(map_keys_lower)) {
    result[x_lower == map_keys_lower[i]] <- value_map[[i]]
  }
  result
}

# ============================================================================
# UI FUNCTION
# ============================================================================
moduleA_ui <- function(id) {
  ns <- NS(id)

  div(class = "data-layout",
    div(
      uiOutput("run_error"),
      h3("Data"),
      div(class = "data-box",
        div(class = "data-row",
          fileInput(ns("file_upload"), NULL, accept = c(".csv", ".xlsx"),
                    buttonLabel = "Choose file", width = "auto"),
          span("CSV or Excel · or"), actionLink(ns("load_demo"), "use the demo data")
        ),
        textOutput(ns("data_summary")),
        uiOutput(ns("validation_msg"))
      ),
      conditionalPanel("output.loaded === 'yes'", ns = ns,
        h3("Detected format"),
        div(class = "data-box",
          div(class = "data-row",
            textOutput(ns("format_summary")),
            uiOutput(ns("change_button"))
          ),
          div(id = ns("mapping"), hidden = NA,
            uiOutput(ns("step2_ui")),
            uiOutput(ns("step3_col_map_ui")),
            uiOutput(ns("step4_rob_map_ui"))
          )
        ),
        h3("Analysis"),
        uiOutput(ns("core_settings_ui")),
        uiOutput(ns("settings_summary")),
        uiOutput(ns("run_analysis_ui"))
      )
    ),
    conditionalPanel("output.loaded === 'yes'", ns = ns,
      tags$aside(h3("Preview"), uiOutput(ns("data_preview")))
    )
  )
}

# Thresholds live in the drawer so they have a single home. Reference,
# model and direction sit on the Data screen (core_settings_ui) and are
# rendered only there: Shiny input ids must be unique.
moduleA_settings_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Analysis settings"),
    uiOutput(ns("nma_settings_ui"))
  )
}

# The bundled demo is a remission outcome, so smaller values are undesirable.
DEMO_REFERENCE_TREATMENT <- "Pharmacotherapy"

get_default_settings <- function(data_source, treatments) {
  control_names <- c("WL", "PLB", "placebo", "Placebo", "control", "Control")
  is_demo <- identical(data_source, "demo") && DEMO_REFERENCE_TREATMENT %in% treatments
  matched <- intersect(control_names, treatments)
  reference <- if (is_demo) DEMO_REFERENCE_TREATMENT else
    if (length(matched)) matched[1] else treatments[1]
  list(reference = reference,
       smaller_values = if (is_demo) "undesirable" else "desirable")
}

describe_settings <- function(settings) {
  paste0("Reference: ", settings$ref_treatment,
         " · ", if (identical(settings$model_type, "common")) "Common effect" else "Random effects",
         " · Small values are ",
         if (identical(settings$small_value_desirable, "undesirable")) "harmful" else "beneficial",
         " · δ = ", settings$delta)
}

moduleA_advanced_ui <- function(id) {
  ns <- NS(id)
  tagList(
    conditionalPanel(
      condition = sprintf("input['%s'] !== 'common'", ns("model_type")),
      selectInput(ns("tau_method"), "Random-effects τ² estimator",
        choices = c("REML (Restricted maximum likelihood)" = "REML",
                    "DL (DerSimonian–Laird)" = "DL", "ML (Maximum likelihood)" = "ML"))
    ),
    h3("ROB-MEN Bayesian settings"),
    numericInput(ns("mcmc_burn_in"), "Burn-in", 1000, min = 100, step = 100),
    numericInput(ns("mcmc_iter"), "Iterations", 10000, min = 1000, step = 1000),
    numericInput(ns("mcmc_thin"), "Thinning factor", 1, min = 1),
    selectInput(ns("mcmc_interaction"), "Treatment-specific interactions",
      choices = c("Unrelated treatment-specific interactions" = "unrelated",
                  "Exchangeable interactions" = "exchangeable",
                  "Common interaction" = "common"))
  )
}

# ============================================================================
# SERVER FUNCTION
# ============================================================================
moduleA_server <- function(id, initial_data = NULL, confirm_run = function(proceed) proceed()) {

  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ------------------------------------------------------------------
    # Effect measure (reactiveVal so it persists across re-renders)
    # ------------------------------------------------------------------
    init_em     <- if (!is.null(initial_data)) initial_data$effect_measure else "SMD"
    em_selected <- reactiveVal(init_em)

    observeEvent(input$effect_measure, {
      em_selected(input$effect_measure)
    }, ignoreNULL = TRUE)

    # ------------------------------------------------------------------
    # Data source tracking: "injected" | "demo" | "file" | NULL
    # ------------------------------------------------------------------
    data_source <- reactiveVal(if (!is.null(initial_data)) "injected" else NULL)

    observe({
      if (!is.null(initial_data)) {
        updateRadioButtons(session, "data_format", selected = initial_data$format)
      }
    }) |> bindEvent(TRUE, once = TRUE)

    # ------------------------------------------------------------------
    # Raw data (file upload)
    # ------------------------------------------------------------------
    raw_data <- reactive({
      req(input$file_upload)
      read_upload(input$file_upload)
    })

    observeEvent(input$file_upload, {
      if (!is.null(input$file_upload)) data_source("file")
    })

    # ------------------------------------------------------------------
    # Demo data
    # ------------------------------------------------------------------
    demo_result <- eventReactive(input$load_demo, { load_demo_cinema_data() })

    observeEvent(input$load_demo, {
      data_source("demo")
      em_selected("OR")
    })

    # Raw demo df (for column scanning in step3/step4 if needed)
    demo_raw_df <- reactive({
      tryCatch({
        df <- readr::read_csv("df_cinema.csv", col_types = readr::cols(),
                              show_col_types = FALSE)
        names(df) <- str_to_lower(str_trim(names(df)))
        if ("treatment" %in% names(df)) df <- rename(df, treat = treatment)
        if ("overall"   %in% names(df)) df <- rename(df, rob   = overall)
        df
      }, error = function(e) NULL)
    })

    # ------------------------------------------------------------------
    # current_df: raw data frame for scanning (demo or file)
    # ------------------------------------------------------------------
    current_df <- reactive({
      src <- data_source()
      if (identical(src, "demo")) return(demo_raw_df())
      if (identical(src, "file")) {
        raw <- raw_data()
        if (!is.data.frame(raw)) return(NULL)
        return(raw)
      }
      NULL
    })

    avail_cols <- reactive({
      df <- current_df()
      if (is.null(df)) return(c("(none)"))
      c("(none)", names(df))
    })

    # ------------------------------------------------------------------
    # Auto-detected format
    # ------------------------------------------------------------------
    auto_fmt <- reactive({
      src <- data_source()
      if (identical(src, "demo"))     return("long")
      if (identical(src, "injected")) return(initial_data$format %||% "long")
      df <- current_df()
      if (is.null(df)) return("long")
      detect_data_format(df)
    })

    auto_outcome <- reactive({
      src <- data_source()
      if (identical(src, "demo"))     return("binary")
      if (identical(src, "injected")) return("continuous")
      df <- current_df()
      if (is.null(df)) return("continuous")
      detect_outcome_type(df)
    })

    # ====================================================================
    # Step 2: Format & Outcome Type
    # ====================================================================
    output$step2_ui <- renderUI({
      src <- data_source()
      if (is.null(src) || identical(src, "injected")) return(NULL)

      fmt    <- auto_fmt()
      ot     <- auto_outcome()
      is_cmp <- identical(fmt, "comparison")

      ot_choices <- if (is_cmp) {
        c("Generic / pre-computed (y, SE)" = "generic")
      } else {
        c("Continuous (mean, SD)" = "continuous", "Binary (events, N)" = "binary")
      }
      ot_sel <- if (is_cmp) "generic" else ot

      em_choices <- if (ot_sel == "continuous") {
        c("Standardised mean difference (SMD)" = "SMD", "Mean difference (MD)" = "MD")
      } else if (ot_sel %in% c("binary", "generic")) {
        c("Odds ratio (OR)" = "OR", "Risk ratio (RR)" = "RR")
      } else {
        c("Standardised mean difference (SMD)" = "SMD", "Mean difference (MD)" = "MD",
          "Odds ratio (OR)" = "OR", "Risk ratio (RR)" = "RR")
      }
      em_sel <- isolate({
        cur <- em_selected()
        if (!is.null(cur) && cur %in% em_choices) cur else em_choices[1]
      })

      wellPanel(
        fluidRow(
          column(4,
            radioButtons(
              ns("data_format"), "Structural format",
              choices = c(
                "Long format (arm-level)"       = "long",
                "Comparison format (pairwise)"  = "comparison",
                "Wide format (one row/study)"   = "wide"
              ),
              selected = fmt
            )
          ),
          column(4,
            radioButtons(ns("outcome_type"), "Outcome type",
                         choices = ot_choices, selected = ot_sel)
          ),
          column(4,
            selectInput(ns("effect_measure"), "Effect measure",
                        choices = em_choices, selected = em_sel)
          )
        )
      )
    })

    # Update outcome_type choices when data_format changes
    observeEvent(input$data_format, {
      if (identical(input$data_format, "comparison")) {
        updateRadioButtons(session, "outcome_type",
          choices  = c("Generic / pre-computed (y, SE)" = "generic"),
          selected = "generic")
      } else {
        cur_ot <- input$outcome_type
        if (is.null(cur_ot) || cur_ot == "generic") cur_ot <- "continuous"
        updateRadioButtons(session, "outcome_type",
          choices  = c("Continuous (mean, SD)" = "continuous",
                       "Binary (events, N)"    = "binary"),
          selected = cur_ot)
      }
    }, ignoreNULL = TRUE)

    # Update effect_measure choices when outcome_type changes
    observeEvent(input$outcome_type, {
      ot <- input$outcome_type
      em_choices <- if (ot == "continuous") {
        c("Standardised mean difference (SMD)" = "SMD", "Mean difference (MD)" = "MD")
      } else if (ot %in% c("binary", "generic")) {
        c("Odds ratio (OR)" = "OR", "Risk ratio (RR)" = "RR")
      } else {
        c("Standardised mean difference (SMD)" = "SMD", "Mean difference (MD)" = "MD",
          "Odds ratio (OR)" = "OR", "Risk ratio (RR)" = "RR")
      }
      cur_em  <- em_selected()
      new_sel <- if (cur_em %in% em_choices) cur_em else em_choices[1]
      updateSelectInput(session, "effect_measure", choices = em_choices, selected = new_sel)
      em_selected(new_sel)
    }, ignoreNULL = TRUE)

    # ====================================================================
    # Step 3: Column Mapping (file uploads only)
    # ====================================================================
    output$step3_col_map_ui <- renderUI({
      src <- data_source()
      if (is.null(src) || identical(src, "injected") || identical(src, "demo")) return(NULL)

      df   <- current_df()
      if (is.null(df)) return(NULL)

      cols     <- avail_cols()    # includes "(none)" at position 1
      raw_cols <- cols[-1]

      fmt <- input$data_format %||% auto_fmt()
      ot  <- input$outcome_type %||% auto_outcome()
      if (identical(fmt, "comparison")) ot <- "generic"

      mk_sel <- function(id, label, default_col) {
        sel <- if (!is.null(default_col) && default_col %in% cols) default_col else "(none)"
        selectInput(ns(id), label, choices = cols, selected = sel)
      }

      wellPanel(
        h5("Column Mapping"),
        p(style = "color:#555; font-size:0.9em; margin-bottom:10px;",
          "Check the suggested columns (* required)."),

        if (identical(fmt, "long")) {
          sg <- suggest_long_cols(raw_cols, ot)
          tagList(
            fluidRow(
              column(4, mk_sel("col_studlab", "Study ID *",   sg$studlab)),
              column(4, mk_sel("col_treat",   "Treatment *",  sg$treat)),
              column(4, mk_sel("col_n",       "Sample size (N) *", sg$n))
            ),
            if (ot == "continuous") {
              fluidRow(
                column(4, mk_sel("col_mean", "Mean *", sg$mean)),
                column(4, mk_sel("col_sd",   "SD *",   sg$sd))
              )
            } else {
              fluidRow(
                column(4, mk_sel("col_event", "Events *", sg$event))
              )
            },
            fluidRow(
              column(4, mk_sel("col_rob",          "Risk of Bias",  sg$rob)),
              column(4, mk_sel("col_indirectness", "Indirectness",  sg$indirectness))
            )
          )

        } else if (identical(fmt, "comparison")) {
          sg <- suggest_comparison_cols(raw_cols)
          tagList(
            fluidRow(
              column(3, mk_sel("col_studlab", "Study ID *",          sg$studlab)),
              column(3, mk_sel("col_t1",      "Treatment 1 (t1) *",  sg$t1)),
              column(3, mk_sel("col_t2",      "Treatment 2 (t2) *",  sg$t2))
            ),
            fluidRow(
              column(3, mk_sel("col_y",            "Effect size (y) *",      sg$y)),
              column(3, mk_sel("col_se",           "Standard error (SE) *",  sg$se)),
              column(3, mk_sel("col_rob",          "Risk of Bias",           sg$rob)),
              column(3, mk_sel("col_indirectness", "Indirectness",           sg$indirectness))
            )
          )

        } else {  # wide
          da     <- detect_wide_arms(df, ot)
          n_arms <- length(da$arm_nums)
          tagList(
            fluidRow(
              column(4, mk_sel("col_studlab",      "Study ID *",   da$studlab)),
              column(4, mk_sel("col_rob",          "Risk of Bias", da$rob)),
              column(4, mk_sel("col_indirectness", "Indirectness", da$indirectness))
            ),
            hr(style = "margin:10px 0;"),
            h5("Arm Columns"),
            p(style = "color:#555; font-size:0.85em;",
              sprintf(
                "Detected %d arm slot(s) from numbered column patterns.",
                n_arms)),
            lapply(seq_len(n_arms), function(i) {
              arm <- da$arms[[i]]
              div(
                style = "border-left:3px solid #dee2e6; padding-left:10px; margin-bottom:10px;",
                h6(paste("Arm", i)),
                fluidRow(
                  column(3, mk_sel(paste0("col_wide_treat_", i),
                                   paste("Treatment", i, "*"), arm$treat)),
                  column(3, mk_sel(paste0("col_wide_n_", i),
                                   paste("N", i, "*"), arm$n)),
                  if (ot == "continuous") tagList(
                    column(3, mk_sel(paste0("col_wide_mean_", i),
                                     paste("Mean", i, "*"), arm$mean)),
                    column(3, mk_sel(paste0("col_wide_sd_", i),
                                     paste("SD", i, "*"), arm$sd))
                  ) else {
                    column(3, mk_sel(paste0("col_wide_event_", i),
                                     paste("Events", i, "*"), arm$event))
                  }
                )
              )
            })
          )
        }
      )
    })

    # ====================================================================
    # Step 4: ROB / Indirectness Value Mapping (file uploads only)
    # ====================================================================
    output$step4_rob_map_ui <- renderUI({
      src <- data_source()
      if (is.null(src) || identical(src, "injected") || identical(src, "demo")) return(NULL)

      df <- current_df()
      if (is.null(df)) return(NULL)

      rob_col   <- input$col_rob
      indir_col <- input$col_indirectness

      rob_vals <- if (!is.null(rob_col) && rob_col != "(none)" && rob_col %in% names(df)) {
        sort(get_rated_values(df[[rob_col]]))
      } else NULL

      indir_vals <- if (!is.null(indir_col) && indir_col != "(none)" && indir_col %in% names(df)) {
        sort(get_rated_values(df[[indir_col]]))
      } else NULL

      std_vals        <- ROB_LEVELS
      needs_rob_map   <- !is.null(rob_vals)   && !all(tolower(trimws(rob_vals))   %in% std_vals)
      needs_indir_map <- !is.null(indir_vals) && !all(tolower(trimws(indir_vals)) %in% std_vals)

      if (!needs_rob_map && !needs_indir_map) return(NULL)

      map_choices <- c(
        "Low risk"      = "low",
        "Some concerns" = "some concerns",
        "High risk"     = "high",
        "(Exclude row)" = "__EXCLUDE__"
      )

      make_map_rows <- function(vals, prefix) {
        lapply(vals, function(v) {
          fluidRow(
            column(3, tags$p(style = "margin-top:7px; font-weight:bold;", v)),
            column(5,
              selectInput(ns(paste0(prefix, make.names(v))),
                          label = NULL,
                          choices  = map_choices,
                          selected = auto_map_rob_value(v))
            )
          )
        })
      }

      wellPanel(
        h5("ROB / Indirectness Value Mapping"),
        p(style = "color:#555; font-size:0.9em;",
          "Assign each value to a risk level or exclude its rows."),
        if (needs_rob_map) tagList(
          h5("Risk of Bias"),
          make_map_rows(rob_vals, "rob_map_val_")
        ),
        if (needs_indir_map) tagList(
          if (needs_rob_map) hr(),
          h5("Indirectness"),
          make_map_rows(indir_vals, "indir_map_val_")
        )
      )
    })

    # ====================================================================
    # VALUE-MAP HELPERS
    # ====================================================================

    # Build a named vector (raw → standard) from dynamic input$rob_map_val_* inputs.
    get_rob_value_map <- function(vals) {
      if (is.null(vals)) return(NULL)
      setNames(
        vapply(vals, function(v) {
          id  <- paste0("rob_map_val_", make.names(v))
          val <- input[[id]]
          if (is.null(val)) auto_map_rob_value(v) else val
        }, character(1)),
        vals
      )
    }

    get_indir_value_map <- function(vals) {
      if (is.null(vals)) return(NULL)
      setNames(
        vapply(vals, function(v) {
          id  <- paste0("indir_map_val_", make.names(v))
          val <- input[[id]]
          if (is.null(val)) auto_map_rob_value(v) else val
        }, character(1)),
        vals
      )
    }

    # Apply column rename + ROB/indirectness value remapping to a data frame.
    # col_map: named list (new_name = old_col).
    apply_col_mapping <- function(df, col_map) {
      ren <- unlist(col_map[!sapply(col_map, function(x) is.null(x) || x == "(none)")])
      ren <- ren[ren %in% names(df)]       # keep only existing columns
      ren <- ren[names(ren) != unname(ren)] # drop identity renames
      if (length(ren) > 0) df <- df %>% rename(!!!ren)
      df
    }

    apply_rob_indir_map <- function(df, rob_vals, indir_vals) {
      rob_map   <- get_rob_value_map(rob_vals)
      indir_map <- get_indir_value_map(indir_vals)

      if (!is.null(rob_map) && "rob" %in% names(df)) {
        df <- df %>%
          mutate(rob = remap_values(rob, rob_map)) %>%
          filter(!rob %in% "__EXCLUDE__")
      } else if ("rob" %in% names(df)) {
        df <- df %>% mutate(rob = tolower(trimws(as.character(rob))))
      }

      if (!is.null(indir_map) && "indirectness" %in% names(df)) {
        df <- df %>%
          mutate(indirectness = remap_values(indirectness, indir_map)) %>%
          filter(!indirectness %in% "__EXCLUDE__")
      } else if ("indirectness" %in% names(df)) {
        df <- df %>%
          mutate(indirectness = tolower(trimws(as.character(indirectness))))
      }

      if (!"rob"          %in% names(df)) df$rob          <- NA_character_
      if (!"indirectness" %in% names(df)) df$indirectness <- NA_character_

      df
    }

    # ====================================================================
    # PROCESSED DATA REACTIVE
    # ====================================================================
    processed_data <- reactive({
      src <- data_source()

      if (identical(src, "injected")) return(initial_data$result)
      if (identical(src, "demo"))     return(demo_result())

      df <- current_df()
      req(!is.null(df))

      fmt <- input$data_format %||% auto_fmt()
      ot  <- input$outcome_type %||% auto_outcome()
      em  <- em_selected() %||% "SMD"
      if (identical(fmt, "comparison")) ot <- "generic"

      # Helper: get ROB/indirectness raw values for mapping
      rob_col   <- input$col_rob
      indir_col <- input$col_indirectness

      rob_vals <- if (!is.null(rob_col) && rob_col != "(none)" && rob_col %in% names(df)) {
        get_rated_values(df[[rob_col]])
      } else NULL

      indir_vals <- if (!is.null(indir_col) && indir_col != "(none)" && indir_col %in% names(df)) {
        get_rated_values(df[[indir_col]])
      } else NULL

      if (identical(fmt, "long")) {
        studlab_col <- input$col_studlab %||% "(none)"
        treat_col   <- input$col_treat   %||% "(none)"
        n_col       <- input$col_n       %||% "(none)"

        req_cols <- if (ot == "continuous") {
          c(studlab_col, treat_col, n_col,
            input$col_mean %||% "(none)", input$col_sd %||% "(none)")
        } else {
          c(studlab_col, treat_col, n_col, input$col_event %||% "(none)")
        }
        fields <- c("studlab", "treat", "n", if (ot == "continuous") c("mean", "sd") else "event")
        if (any(req_cols == "(none)")) {
          return(list(data = NULL,
                      error = paste("Missing columns:", paste(fields[req_cols == "(none)"], collapse = ", ")),
                      warning = NULL))
        }

        col_map <- list(studlab = studlab_col, treat = treat_col, n = n_col)
        if (ot == "continuous") {
          col_map$mean <- input$col_mean
          col_map$sd   <- input$col_sd
        } else {
          col_map$event <- input$col_event
        }
        if (!is.null(rob_col)   && rob_col   != "(none)") col_map$rob          <- rob_col
        if (!is.null(indir_col) && indir_col != "(none)") col_map$indirectness <- indir_col

        check_numeric_columns(df, col_map)
        df2 <- apply_col_mapping(df, col_map)
        df2 <- apply_rob_indir_map(df2, rob_vals, indir_vals)

        if (ot == "continuous") convert_continuous(df2, em) else convert_binary(df2, em)

      } else if (identical(fmt, "comparison")) {
        studlab_col <- input$col_studlab %||% "(none)"
        t1_col      <- input$col_t1      %||% "(none)"
        t2_col      <- input$col_t2      %||% "(none)"
        y_col       <- input$col_y       %||% "(none)"
        se_col      <- input$col_se      %||% "(none)"

        fields <- c("studlab", "t1", "t2", "y", "se")
        missing <- c(studlab_col, t1_col, t2_col, y_col, se_col) == "(none)"
        if (any(missing)) {
          return(list(data = NULL,
                      error = paste("Missing columns:", paste(fields[missing], collapse = ", ")),
                      warning = NULL))
        }

        col_map <- list(studlab = studlab_col, t1 = t1_col, t2 = t2_col,
                        y = y_col, se = se_col)
        if (!is.null(rob_col)   && rob_col   != "(none)") col_map$rob          <- rob_col
        if (!is.null(indir_col) && indir_col != "(none)") col_map$indirectness <- indir_col

        check_numeric_columns(df, col_map)
        df2 <- apply_col_mapping(df, col_map)
        df2 <- apply_rob_indir_map(df2, rob_vals, indir_vals)
        convert_pairwise(df2)

      } else {  # wide
        studlab_col <- input$col_studlab %||% "(none)"
        if (studlab_col == "(none)") {
          return(list(data = NULL,
                      error = "Please select the Study ID column in the Column Mapping section.",
                      warning = NULL))
        }

        da     <- detect_wide_arms(df, ot)
        n_arms <- length(da$arm_nums)

        arm_maps <- lapply(seq_len(n_arms), function(i) {
          base <- list(
            treat = input[[paste0("col_wide_treat_", i)]] %||% "(none)",
            n     = input[[paste0("col_wide_n_", i)]]     %||% "(none)"
          )
          if (ot == "continuous") {
            c(base, list(
              mean = input[[paste0("col_wide_mean_", i)]] %||% "(none)",
              sd   = input[[paste0("col_wide_sd_", i)]]   %||% "(none)"
            ))
          } else {
            c(base, list(event = input[[paste0("col_wide_event_", i)]] %||% "(none)"))
          }
        })

        for (arm in arm_maps) check_numeric_columns(df, arm)
        convert_wide(df, ot, em, studlab_col, arm_maps,
                     rob_col, indir_col, rob_vals, indir_vals,
                     get_rob_value_map(rob_vals), get_indir_value_map(indir_vals))
      }
    })

    # ====================================================================
    # OUTPUT: Validation banner
    # ====================================================================
    # Hidden mappings still need to bind their defaults before the first Run.
    for (id in c("step2_ui", "step3_col_map_ui", "step4_rob_map_ui")) {
      outputOptions(output, id, suspendWhenHidden = FALSE)
    }

    output$change_button <- renderUI({
      req(data_source(), data_source() %in% c("file", "demo"))
      tags$button(type = "button", class = "btn btn-default", "Change",
                  `aria-controls` = ns("mapping"), `aria-expanded` = "false",
                  onclick = "togglePanel(this)")
    })

    output$format_summary <- renderText({
      src <- data_source()
      if (is.null(src)) return("Choose data to detect the format.")
      fmt <- input$data_format %||% auto_fmt()
      outcome <- input$outcome_type %||% auto_outcome()
      if (src == "injected") {
        fmt <- if (initial_data$format == "pairwise") "comparison" else "long"
        outcome <- initial_data$format
      }
      paste(
        switch(fmt, long = "One row per arm", comparison = "One row per comparison",
               wide = "One row per study"),
        if (fmt == "comparison") "Pre-computed effects" else if (outcome == "binary") {
          "Binary (events, N)"
        } else "Continuous (mean, SD)",
        switch(em_selected(), OR = "Odds ratio", RR = "Risk ratio", em_selected()),
        sep = " · "
      )
    })

    read_result <- reactive({
      if (identical(data_source(), "file") && !is.data.frame(raw_data())) return(raw_data())
      tryCatch(processed_data(), error = function(e) list(error = conditionMessage(e)))
    })

    output$loaded <- renderText({
      ready <- !is.null(data_source()) && (data_source() != "file" || is.data.frame(raw_data()))
      if (ready) "yes" else "no"
    })
    outputOptions(output, "loaded", suspendWhenHidden = FALSE)

    output$validation_msg <- renderUI({
      req(data_source())
      res <- read_result()
      if (!is.null(res$error)) {
        message <- if (data_source() == "file") file_error_message(res$error) else res$error
        return(div(class = "data-error", role = "alert", message))
      }
      res$warning
    })

    output$data_summary <- renderText({
      res <- read_result()
      df <- res$data
      req(df)
      label <- switch(data_source(), injected = "Loaded from R", demo = "W2I demo",
                      file = input$file_upload$name)
      line <- sprintf("%s · %d studies · %d treatments · %d contrasts", label,
                      length(unique(df$studlab)), length(unique(c(df$t1, df$t2))), nrow(df))
      paste0(line, describe_unreported(res))
    })

    output$data_preview <- renderUI({
      df <- read_result()$data
      if (is.null(df)) return("No data to preview.")
      rows <- head(df, 10)
      counts <- table(factor(df$rob, levels = ROB_LEVELS))
      count_unrated <- function(column) length(unique(df$studlab[is.na(df[[column]])]))
      n_unrated <- c("risk-of-bias" = count_unrated("rob"), "indirectness" = count_unrated("indirectness"))
      n_unrated <- n_unrated[n_unrated > 0]
      measure <- em_selected()
      if (measure %in% c("OR", "RR")) measure <- paste("log", measure)
      tagList(
        tags$table(
          tags$thead(tags$tr(tags$th("Study"), tags$th("Comparison"), tags$th(measure))),
          tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
            tags$tr(tags$td(rows$studlab[i]),
                    tags$td(paste(rows$t1[i], "vs", rows$t2[i])),
                    tags$td(sprintf("%.2f", rows$y[i])))
          }))
        ),
        h3("Risk of bias"),
        div(class = "risk-bar", lapply(seq_along(counts), function(i) {
          div(style = sprintf("flex: %d", counts[i]))
        })),
        div(class = "data-row risk-labels",
            lapply(paste(c("Low", "Some concerns", "High"), counts), span)),
        lapply(names(n_unrated), function(rating) {
          p(sprintf("Studies without %s rating: %d of %d.",
                    if (rating == "indirectness") "an indirectness" else "a risk-of-bias",
                    n_unrated[[rating]], length(unique(df$studlab))))
        }),
        if (length(n_unrated)) p("Where such a rating could change the judgement of a comparison,",
                                 "that judgement and the confidence get no suggestion.")
      )
    })

    output$nma_settings_ui <- renderUI({
      res <- read_result()
      if (is.null(res$data)) return("Load valid data to see the settings.")

      df        <- res$data
      all_trts  <- sort(unique(c(df$t1, df$t2)))
      defaults  <- get_default_settings(data_source(), all_trts)
      cur_em    <- em_selected() %||% "SMD"
      delta_def <- delta_default_for_measure(cur_em, df)

      div(class = "settings-grid",
        numericInput(ns("delta"), paste0("Clinically important effect size δ (default ", delta_def, ")"),
                     value = delta_def, step = 0.05, min = 0.01),
        numericInput(ns("sens_inf_thresh"),
                     "Inflation threshold for the sensitivity-based within-study bias rule",
                     value = 0.10, min = 0, max = 0.5, step = 0.05)
      )
    })
    outputOptions(output, "nma_settings_ui", suspendWhenHidden = FALSE)

    output$core_settings_ui <- renderUI({
      res <- read_result()
      if (is.null(res$data)) return(NULL)

      all_trts <- sort(unique(c(res$data$t1, res$data$t2)))
      defaults <- get_default_settings(data_source(), all_trts)
      div(class = "settings-grid core-settings",
        selectInput(ns("ref_treatment"), "Reference treatment", all_trts, defaults$reference),
        selectInput(ns("model_type"), "Model",
                    c("Random effects" = "random", "Common effect" = "common")),
        selectInput(ns("small_value_desirable"), "Small values are",
                    c("Beneficial" = "desirable", "Harmful" = "undesirable"),
                    defaults$smaller_values)
      )
    })
    outputOptions(output, "core_settings_ui", suspendWhenHidden = FALSE)

    output$settings_summary <- renderUI({
      req(read_result()$data)
      div(class = "data-row settings-summary",
        span(describe_settings(nma_settings())),
        tags$button(type = "button", class = "review-link", `data-opens-drawer` = NA,
                    onclick = "openDrawer(this)", "More in Advanced settings"))
    })

    # Update delta default when effect measure changes (per-measure rules,
    # MD uses pooled SD * 0.2 reconstructed from current pairwise data).
    observeEvent(em_selected(), {
      res <- tryCatch(processed_data(), error = function(e) NULL)
      delta_def <- delta_default_for_measure(em_selected(), res$data)
      updateNumericInput(session, "delta", value = delta_def)
    }, ignoreInit = TRUE)

    # NMA settings as a reactive list (consumed by Modules B and C)
    nma_settings <- reactive({
      list(
        effect_measure        = em_selected() %||% "SMD",
        ref_treatment         = input$ref_treatment,
        model_type            = input$model_type,
        tau_method            = input$tau_method %||% "REML",
        delta                 = input$delta %||% 0.2,
        sens_inf_thresh       = input$sens_inf_thresh %||% 0.10,
        prior_mean            = 0,
        prior_sd              = 100,
        mcmc_burn_in          = input$mcmc_burn_in  %||% 1000L,
        mcmc_iter             = input$mcmc_iter     %||% 10000L,
        mcmc_thin             = input$mcmc_thin     %||% 1L,
        mcmc_interaction      = input$mcmc_interaction %||% "unrelated",
        small_value_desirable = input$small_value_desirable %||% "desirable"
      )
    })

    # ====================================================================
    # OUTPUT: Run Analysis button
    # ====================================================================
    output$run_analysis_ui <- renderUI({
      div(class = "data-row run-row",
          span("Runs the network meta-analysis, six CINeMA domains and ROB-MEN."),
          actionButton(ns("run_analysis"), "Run", class = "btn-primary",
                       disabled = is.null(read_result()$data)))
    })

    run_trigger <- reactiveVal(0)
    observeEvent(input$run_analysis, {
      req(read_result()$data)
      # The review screen asks first when a run would clear judgements.
      confirm_run(function() run_trigger(run_trigger() + 1))
    })

    return(list(
      processed_data = processed_data,
      read_result    = read_result,
      run_trigger    = run_trigger,
      nma_settings   = nma_settings
    ))
  })
}

# =============================================================================
# CONVERSION HELPERS
# Returns: list(data = <pairwise df>, error = <str|NULL>, warning = <str|NULL>)
# =============================================================================

# ----------------------------------------------------------------------------
# make_ordered_factors: coerce rob and indirectness to ordered factors
# ----------------------------------------------------------------------------
make_ordered_factors <- function(df) {
  df %>%
    mutate(
      rob = factor(str_to_lower(str_trim(as.character(rob))),
                   levels = ROB_LEVELS, ordered = TRUE),
      indirectness = factor(str_to_lower(str_trim(as.character(indirectness))),
                            levels = INDIR_LEVELS, ordered = TRUE)
    )
}

# ----------------------------------------------------------------------------
# build_sr_pairs: the "systematic-review skeleton" of a data sheet.
#
# A sheet may list every study identified in the SR and leave the outcome
# cells blank for studies that did not report the current outcome. Those
# rows cannot enter the NMA, but they are exactly the information ROB-MEN
# needs for Component 1 (selective non-reporting) and for Group B
# classification. So before the outcome filter is applied, every treatment
# pair present in every study is recorded here together with whether both
# arms carry outcome data.
#
# arms : arm-level data.frame with studlab, treat, n (n may be NA) and a
#        logical column `has_outcome`
# Returns data.frame(studlab, t1, t2, n1, n2, reported) with t1 < t2.
# ----------------------------------------------------------------------------
build_sr_pairs <- function(arms) {
  empty <- data.frame(studlab = character(0), t1 = character(0),
                      t2 = character(0), n1 = integer(0), n2 = integer(0),
                      reported = logical(0), stringsAsFactors = FALSE)
  if (is.null(arms) || nrow(arms) == 0) return(empty)
  arms <- arms[!is.na(arms$studlab) & nzchar(arms$studlab) &
               !is.na(arms$treat)   & nzchar(arms$treat), , drop = FALSE]
  if (nrow(arms) == 0) return(empty)
  if (!"n" %in% names(arms)) arms$n <- NA_integer_
  if (!"has_outcome" %in% names(arms)) arms$has_outcome <- TRUE

  out <- lapply(split(arms, arms$studlab), function(s) {
    # one row per treatment within the study (duplicated arms collapse)
    s <- s[!duplicated(s$treat), , drop = FALSE]
    if (nrow(s) < 2) return(NULL)
    s <- s[order(s$treat), , drop = FALSE]
    idx <- utils::combn(nrow(s), 2)
    data.frame(
      studlab  = s$studlab[1],
      t1       = s$treat[idx[1, ]],
      t2       = s$treat[idx[2, ]],
      n1       = as.integer(s$n[idx[1, ]]),
      n2       = as.integer(s$n[idx[2, ]]),
      reported = isTRUE_each(s$has_outcome[idx[1, ]]) &
                 isTRUE_each(s$has_outcome[idx[2, ]]),
      stringsAsFactors = FALSE
    )
  })
  out <- out[!vapply(out, is.null, logical(1))]
  if (length(out) == 0) return(empty)
  res <- do.call(rbind, out)
  rownames(res) <- NULL
  res
}

isTRUE_each <- function(x) { x <- as.logical(x); x[is.na(x)] <- FALSE; x }

# Attach the SR skeleton and a count of unreported studies to a convert_*
# result so Module C (ROB-MEN) can pre-fill "Total identified in the SR".
attach_sr_info <- function(result, sr_pairs) {
  result$sr_pairs <- sr_pairs
  unrep <- sr_pairs[!sr_pairs$reported, , drop = FALSE]
  result$n_unreported_studies <- length(unique(unrep$studlab))
  result$n_unreported_pairs   <- nrow(unrep)
  result
}

# ----------------------------------------------------------------------------
# convert_continuous: arm-level continuous -> pairwise via pairwise()
# ----------------------------------------------------------------------------
convert_continuous <- function(df, sm) {
  required <- c("studlab", "treat", "n", "mean", "sd", "rob", "indirectness")
  missing  <- setdiff(required, names(df))
  if (length(missing) > 0) {
    return(list(data = NULL,
                error = paste("Missing columns:", paste(missing, collapse = ", ")),
                warning = NULL))
  }

  df <- df %>%
    mutate(studlab = as.character(studlab),
           treat   = as.character(treat),
           n       = suppressWarnings(as.integer(n)),
           mean    = suppressWarnings(as.numeric(mean)),
           sd      = suppressWarnings(as.numeric(sd)))

  # SR skeleton from ALL arms; the NMA only sees arms with outcome data.
  df$has_outcome <- !is.na(df$mean) & !is.na(df$sd) & !is.na(df$n)
  sr_pairs <- build_sr_pairs(df)
  df <- df %>% filter(has_outcome) %>% select(-has_outcome)
  df <- df %>% group_by(studlab) %>% filter(dplyr::n() >= 2) %>% ungroup()
  if (nrow(df) == 0) {
    return(list(data = NULL,
                error = "No study has outcome data (mean / sd / n) for at least two arms.",
                warning = NULL))
  }

  pw <- tryCatch(
    pairwise(treat   = treat,
             n       = n,
             mean    = mean,
             sd      = sd,
             studlab = studlab,
             data    = df,
             sm      = sm),
    error = function(e) list(error = conditionMessage(e))
  )

  if (!is.data.frame(pw)) {
    return(list(data = NULL, error = pw$error, warning = NULL))
  }

  result <- pw %>%
    rename(t1 = treat1, t2 = treat2, y = TE, se = seTE) %>%
    mutate(n = n1 + n2) %>%
    # Arm data go to netmeta() too (see _network_fit.R).
    select(studlab, t1, t2, y, se, n, n1, n2, mean1, mean2, sd1, sd2)

  rob_map <- df %>%
    group_by(studlab) %>% slice(1) %>% ungroup() %>%
    select(studlab, rob, indirectness)

  result <- left_join(result, rob_map, by = "studlab") %>%
    make_ordered_factors()

  attach_sr_info(list(data = result, error = NULL, warning = NULL), sr_pairs)
}

# ----------------------------------------------------------------------------
# convert_binary: arm-level binary -> pairwise via pairwise()
# ----------------------------------------------------------------------------
convert_binary <- function(df, sm) {
  required <- c("studlab", "treat", "n", "event", "rob", "indirectness")
  missing  <- setdiff(required, names(df))
  if (length(missing) > 0) {
    return(list(data = NULL,
                error = paste("Missing columns:", paste(missing, collapse = ", ")),
                warning = NULL))
  }

  df <- df %>%
    mutate(studlab = as.character(studlab),
           treat   = as.character(treat),
           n       = suppressWarnings(as.integer(n)),
           event   = suppressWarnings(as.integer(event)))

  # SR skeleton from ALL arms; the NMA only sees arms with outcome data.
  df$has_outcome <- !is.na(df$event) & !is.na(df$n)
  sr_pairs <- build_sr_pairs(df)
  df <- df %>% filter(has_outcome) %>% select(-has_outcome)
  df <- df %>% group_by(studlab) %>% filter(dplyr::n() >= 2) %>% ungroup()
  if (nrow(df) == 0) {
    return(list(data = NULL,
                error = "No study has outcome data (event / n) for at least two arms.",
                warning = NULL))
  }

  pw <- tryCatch(
    pairwise(treat   = treat,
             event   = event,
             n       = n,
             studlab = studlab,
             data    = df,
             sm      = sm),
    error = function(e) list(error = conditionMessage(e))
  )

  if (!is.data.frame(pw)) {
    return(list(data = NULL, error = pw$error, warning = NULL))
  }

  result <- pw %>%
    rename(t1 = treat1, t2 = treat2, y = TE, se = seTE) %>%
    mutate(n = n1 + n2, incr = incr1) %>%
    # Arm data go to netmeta() too (see _network_fit.R).
    select(studlab, t1, t2, y, se, n, n1, n2, event1, event2, incr)

  rob_map <- df %>%
    group_by(studlab) %>% slice(1) %>% ungroup() %>%
    select(studlab, rob, indirectness)

  result <- left_join(result, rob_map, by = "studlab") %>%
    make_ordered_factors()

  attach_sr_info(list(data = result, error = NULL, warning = NULL), sr_pairs)
}

# ----------------------------------------------------------------------------
# convert_pairwise: pre-computed pairwise (generic format)
# ----------------------------------------------------------------------------
convert_pairwise <- function(df) {
  required <- c("studlab", "t1", "t2", "y", "se", "rob", "indirectness")
  missing  <- setdiff(required, names(df))
  if (length(missing) > 0) {
    return(list(data = NULL,
                error = paste("Missing columns:", paste(missing, collapse = ", ")),
                warning = NULL))
  }

  df <- df %>%
    mutate(
      studlab = as.character(studlab),
      t1      = as.character(t1),
      t2      = as.character(t2),
      y       = suppressWarnings(as.numeric(y)),
      se      = suppressWarnings(as.numeric(se))
    )

  if ("n1" %in% names(df) && "n2" %in% names(df)) {
    df$n1 <- suppressWarnings(as.integer(df$n1))
    df$n2 <- suppressWarnings(as.integer(df$n2))
    df$n  <- df$n1 + df$n2
  } else if (!"n" %in% names(df)) {
    df$n <- NA_integer_
  }

  # SR skeleton: every contrast row in the sheet, reported or not.
  sr_pairs <- {
    ok <- !is.na(df$studlab) & !is.na(df$t1) & !is.na(df$t2) & df$t1 != df$t2
    s  <- df[ok, , drop = FALSE]
    data.frame(
      studlab  = s$studlab,
      t1       = pmin(s$t1, s$t2),
      t2       = pmax(s$t1, s$t2),
      n1       = if ("n1" %in% names(s)) ifelse(s$t1 <= s$t2, s$n1, s$n2) else NA_integer_,
      n2       = if ("n2" %in% names(s)) ifelse(s$t1 <= s$t2, s$n2, s$n1) else NA_integer_,
      reported = !is.na(s$y) & !is.na(s$se),
      stringsAsFactors = FALSE
    )
  }

  df <- df %>%
    filter(!is.na(y), !is.na(se)) %>%
    make_ordered_factors()
  if (nrow(df) == 0) {
    return(list(data = NULL,
                error = "No row has outcome data (y / se).",
                warning = NULL))
  }

  warn <- check_multiarm_pairwise(df)
  attach_sr_info(list(data = df, error = NULL, warning = warn), sr_pairs)
}

# ----------------------------------------------------------------------------
# convert_wide: wide format -> pairwise
# ----------------------------------------------------------------------------
convert_wide <- function(df, outcome_type, sm, studlab_col, arm_maps,
                         rob_col, indir_col, rob_vals, indir_vals,
                         rob_value_map, indir_value_map) {
  # Build long-format data frame from wide
  arm_dfs <- lapply(seq_along(arm_maps), function(i) {
    arm <- arm_maps[[i]]
    if (arm$treat == "(none)" || arm$n == "(none)") return(NULL)

    col_sel <- c(studlab = studlab_col, treat = arm$treat, n = arm$n)
    if (outcome_type == "continuous") {
      if (arm$mean == "(none)" || arm$sd == "(none)") return(NULL)
      col_sel <- c(col_sel, mean = arm$mean, sd = arm$sd)
    } else {
      if (arm$event == "(none)") return(NULL)
      col_sel <- c(col_sel, event = arm$event)
    }

    # Keep arms whose n (or outcome) is blank: they are SR studies that did
    # not report this outcome and feed ROB-MEN's "Total identified in the
    # SR"; convert_continuous / convert_binary drop them from the NMA.
    tryCatch({
      df %>%
        select(!!!setNames(col_sel, names(col_sel))) %>%
        filter(!is.na(.data$treat), nzchar(as.character(.data$treat)))
    }, error = function(e) NULL)
  })

  arm_dfs <- arm_dfs[!sapply(arm_dfs, is.null)]
  if (length(arm_dfs) == 0) {
    return(list(data = NULL,
                error = "No valid arm data found in wide format. Check column mapping.",
                warning = NULL))
  }

  long_df <- bind_rows(arm_dfs) %>%
    mutate(studlab = as.character(studlab),
           n       = suppressWarnings(as.integer(n)),
           treat   = as.character(treat))

  # Attach ROB / indirectness from study-level columns
  if (!is.null(rob_col) && rob_col != "(none)" && rob_col %in% names(df)) {
    rob_df  <- df %>% select(studlab = !!studlab_col, rob = !!rob_col)
    long_df <- left_join(long_df, rob_df, by = "studlab")
  } else {
    long_df$rob <- NA_character_
  }
  if (!is.null(indir_col) && indir_col != "(none)" && indir_col %in% names(df)) {
    indir_df <- df %>% select(studlab = !!studlab_col, indirectness = !!indir_col)
    long_df  <- left_join(long_df, indir_df, by = "studlab")
  } else {
    long_df$indirectness <- NA_character_
  }

  # Apply value remapping
  if (!is.null(rob_value_map)) {
    long_df <- long_df %>%
      mutate(rob = remap_values(rob, rob_value_map)) %>%
      filter(!rob %in% "__EXCLUDE__")
  } else {
    long_df$rob <- tolower(trimws(as.character(long_df$rob)))
  }
  if (!is.null(indir_value_map)) {
    long_df <- long_df %>%
      mutate(indirectness = remap_values(indirectness, indir_value_map)) %>%
      filter(!indirectness %in% "__EXCLUDE__")
  } else {
    long_df$indirectness <- tolower(trimws(as.character(long_df$indirectness)))
  }

  if (outcome_type == "continuous") {
    long_df <- long_df %>% mutate(mean = suppressWarnings(as.numeric(mean)),
                                  sd   = suppressWarnings(as.numeric(sd)))
    convert_continuous(long_df, sm)
  } else {
    long_df <- long_df %>% mutate(event = suppressWarnings(as.integer(event)))
    convert_binary(long_df, sm)
  }
}

# ----------------------------------------------------------------------------
# describe_unreported: tail of the data summary line for studies kept aside
# for the reporting-bias counts ("" when there are none).
# ----------------------------------------------------------------------------
describe_unreported <- function(res) {
  n_studies <- res$n_unreported_studies %||% 0L
  if (n_studies == 0) return("")
  sprintf(" · %d %s without this outcome (counted for reporting bias)", n_studies,
          if (n_studies == 1) "study" else "studies")
}

# ----------------------------------------------------------------------------
# check_multiarm_pairwise: warn if pairwise data may be incomplete
# ----------------------------------------------------------------------------
check_multiarm_pairwise <- function(df) {
  problems <- df %>%
    group_by(studlab) %>%
    summarise(n_rows = n(),
              n_arms = length(unique(c(t1, t2))),
              .groups = "drop") %>%
    mutate(required = n_arms * (n_arms - 1) / 2) %>%
    filter(n_rows != required)

  if (nrow(problems) == 0) return(NULL)
  paste0(
    "Possibly incomplete multi-arm data for: ",
    paste(problems$studlab, collapse = ", "),
    ". A k-arm study needs k*(k-1)/2 rows. netmeta may reject this data."
  )
}

# ----------------------------------------------------------------------------
# load_demo_cinema_data: load built-in SLEEPI demo dataset
# ----------------------------------------------------------------------------
load_demo_cinema_data <- function() {
  tryCatch({
    df <- readr::read_csv("W2I_CINeMA.csv", col_types = readr::cols(),
                          show_col_types = FALSE)
    names(df) <- stringr::str_to_lower(stringr::str_trim(names(df)))

    # W2I_CINeMA.csv column mapping: id→studlab, t→treat, r→event
    if ("id"         %in% names(df)) df <- dplyr::rename(df, studlab = id)
    if ("t"          %in% names(df)) df <- dplyr::rename(df, treat   = t)
    if ("r"          %in% names(df)) df <- dplyr::rename(df, event   = r)
    if ("treatment"  %in% names(df)) df <- dplyr::rename(df, treat   = treatment)
    if ("overall"    %in% names(df)) df <- dplyr::rename(df, rob     = overall)

    df <- df %>%
      dplyr::mutate(
        rob = dplyr::case_when(
          toupper(trimws(as.character(rob))) == "H" ~ "high",
          toupper(trimws(as.character(rob))) == "M" ~ "some concerns",
          toupper(trimws(as.character(rob))) == "L" ~ "low",
          TRUE ~ stringr::str_to_lower(stringr::str_trim(as.character(rob)))
        ),
        indirectness = dplyr::case_when(
          suppressWarnings(as.integer(indirectness)) == 1L ~ "low",
          suppressWarnings(as.integer(indirectness)) == 2L ~ "some concerns",
          suppressWarnings(as.integer(indirectness)) == 3L ~ "high",
          TRUE ~ NA_character_
        )
      )

    convert_binary(df, "OR")
  }, error = function(e) {
    list(data    = NULL,
         error   = paste("Failed to load demo data:", conditionMessage(e)),
         warning = NULL)
  })
}
