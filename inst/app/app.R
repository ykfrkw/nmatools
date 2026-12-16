# =============================================================================
# app.R  -  NMA Evaluator (CINeMA + ROB-MEN)
# =============================================================================
# Modules:
#   A  - Data input & preprocessing   (module_A_data_input.R)
#   B  - CINeMA analysis              (module_B_cinema.R)
#   C  - ROB-MEN analysis             (module_C_robmen.R)
#   D  - Dashboard & Export           (module_D_dashboard.R)
# =============================================================================

# Force a UTF-8 CTYPE locale before sourcing modules. Without this, an app
# launched in a C / POSIX locale reads the module files in native encoding,
# leaving non-ASCII string literals (①②③, en-dash, →, ≥) marked as
# Encoding "unknown". Those then fail to match the UTF-8-marked choice
# strings in `%in%` / selectInput(selected=), so auto-judgements silently
# fall back to "(auto)" and headings render as mojibake. The source(...,
# encoding = "UTF-8") calls below are the locale-independent guarantee;
# this block additionally fixes the runtime locale where possible.
for (.loc in c("en_US.UTF-8", "C.UTF-8", "en_US.utf8", "C.utf8")) {
  if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", .loc)))) break
}

library(shiny)
library(DT)
library(readxl)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(plotly)
library(netmeta)
library(meta)
library(shinycssloaders)
library(bslib)


# Theme values follow docs/5s/DESIGN.md (navy primary, Noto Sans, 6px corners)
nma_theme <- bslib::bs_theme(
  version       = 5,
  base_font     = bslib::font_google("Noto Sans"),
  heading_font  = bslib::font_google("Noto Sans"),
  font_scale    = 0.875,
  primary       = "#1B2F55",
  secondary     = "#55617A",
  success       = "#2F6B3A",
  info          = "#55617A",
  warning       = "#8A6A00",
  danger        = "#B3261E",
  bg            = "#ffffff",
  fg            = "#15233A",
  "link-color"               = "#2D6FA3",
  "border-color"             = "#C9D3E0",
  "border-radius"            = "6px",
  "border-radius-sm"         = "6px",
  "border-radius-lg"         = "6px",
  "card-border-color"        = "#C9D3E0",
  "card-cap-bg"              = "#F3F7FB",
  "btn-padding-y"            = "0.5rem",
  "btn-padding-x"            = "1rem",
  "input-border-color"       = "#C9D3E0",
  "input-focus-border-color" = "#1B2F55",
  "navbar-bg"                = "#ffffff",
  "navbar-light-color"       = "#55617A"
)

source("modules/_decisions.R", encoding = "UTF-8")
source("modules/utils.R",            encoding = "UTF-8")  # shared constants and helpers (load first)
source("modules/_d1_sens_judge.R",   encoding = "UTF-8")  # pure RoB sensitivity flowchart (used by Module B)
source("modules/_robmen_bg_plots.R", encoding = "UTF-8")  # pure forest/funnel builder (spec-13 phase 1; used by Module C)
source("modules/_robmen_nmr.R",      encoding = "UTF-8")  # pure network NMR builder (used by Module C)
source("modules/_robmen_auto.R",     encoding = "UTF-8")  # pure ROB-MEN auto-judgement rules (used by Module C)
source("modules/_export_helpers.R",  encoding = "UTF-8")  # Word/Excel writers + table builders (Bundle Export Phase B+)
source("modules/module_A_data_input.R", encoding = "UTF-8")
source("modules/module_B_cinema.R",     encoding = "UTF-8")
source("modules/module_C_robmen.R",     encoding = "UTF-8")
source("modules/module_D_dashboard.R",  encoding = "UTF-8")

ui <- fluidPage(
  theme = nma_theme,
  tags$div(
    style = "padding:1.5rem 0; border-bottom:1px solid #C9D3E0; margin-bottom:1rem;",
    tags$h1("nmatools",
            style = "margin:0; font-size:1.5rem; display:inline-block; color:#1B2F55;"),
    tags$span(
      style = "color:#55617A; font-size:0.95rem; margin-left:0.75rem;",
      "netmeta + CINeMA + ROB-MEN"
    )
  ),
  tags$head(tags$style(HTML("
    .alert { padding:10px; border-radius:0.5rem; margin-bottom:10px; }
    .alert-info    { background:#eff6ff; border:1px solid #bfdbfe;
                     color:#1e40af; }
    .alert-success { background:#f0fdf4; border:1px solid #bbf7d0;
                     color:#166534; }
    .alert-warning { background:#fffbeb; border:1px solid #fde68a;
                     color:#92400e; }
    .alert-danger  { background:#fef2f2; border:1px solid #fecaca;
                     color:#991b1b; }
  "))),

  navbarPage(
    id    = "main_navbar",
    title = NULL,  # title rendered by the titlePanel above the navbar
    tabPanel("Configuration",            moduleA_ui("module_a")),
    tabPanel("① Within-study bias", moduleB_d1_ui("module_b")),
    tabPanel("② Reporting bias",    moduleB_d2_ui("module_b")),
    tabPanel("③ Indirectness",      moduleB_d3_ui("module_b")),
    tabPanel("④ Imprecision",       moduleB_d4_ui("module_b")),
    tabPanel("⑤ Heterogeneity",     moduleB_d5_ui("module_b")),
    tabPanel("⑥ Incoherence",       moduleB_d6_ui("module_b")),
    tabPanel("Report",                   moduleD_ui("module_d"))
  )
)

make_server <- function(initial_data = NULL, robmen_defaults = NULL) {
  # ROB-MEN defaults set from R via cinema(robmen = list(...))
  if (is.null(robmen_defaults)) {
    robmen_defaults <- tryCatch(nmatools:::.cinema_env$robmen, error = function(e) NULL)
  }
  # When launched via nmatools::cinema(data = ...), retrieve pre-loaded raw data
  if (is.null(initial_data)) {
    raw <- tryCatch(nmatools:::.cinema_env$initial_data, error = function(e) NULL)
    if (!is.null(raw) && !is.null(raw$data)) {
      # Same alias detection + ROB/indirectness auto-mapping as the upload path
      dat <- normalize_injected_data(raw$data, raw$format)
      result <- tryCatch(
        switch(raw$format,
          continuous = convert_continuous(dat, raw$effect_measure),
          binary     = convert_binary(dat, raw$effect_measure),
          pairwise   = convert_pairwise(dat)
        ),
        error = function(e) list(data = NULL, error = conditionMessage(e), warning = NULL)
      )
      if (is.null(result$error)) {
        initial_data <- list(result = result, format = raw$format,
                             effect_measure = raw$effect_measure)
      } else {
        # Surface the failure instead of silently launching an empty app
        warning("cinema(): pre-loaded data was ignored: ", result$error,
                call. = FALSE)
      }
    }
  }
  function(input, output, session) {
    data_a   <- moduleA_server("module_a",
                               initial_data = initial_data,
                               go_to_cinema = function() {
                                 updateNavbarPage(session, "main_navbar",
                                                  selected = "① Within-study bias")
                               })
    cinema_b <- moduleB_server("module_b",
                               processed_data = data_a$processed_data,
                               nma_settings   = data_a$nma_settings,
                               run_trigger    = data_a$run_trigger)

    robmen_c <- moduleC_server("module_c",
                               processed_data = data_a$processed_data,
                               cinema_module  = cinema_b,
                               nma_settings   = data_a$nma_settings,
                               run_trigger    = data_a$run_trigger,
                               go_to_cinema   = function() {
                                 updateNavbarPage(session, "main_navbar",
                                                  selected = "② Reporting bias")
                               },
                               robmen_defaults = robmen_defaults)
    moduleD_server("module_d",
                   cinema_module  = cinema_b,
                   robmen_module  = robmen_c,
                   nma_settings_r = data_a$nma_settings,
                   go_to_cinema   = function() {
                     updateNavbarPage(session, "main_navbar",
                                      selected = "① Within-study bias")
                   })
  }
}

# =============================================================================
# launch_nma_evaluator() — R-side data injection
# =============================================================================
# Usage (from RStudio):
#   source("app.R")
#   launch_nma_evaluator(data = my_df, format = "binary", effect_measure = "OR")
#
# Arguments:
#   data           — data.frame. Must match column requirements for 'format'.
#   format         — "continuous" | "binary" | "pairwise"
#   effect_measure — "SMD" | "MD" | "OR" | "RR"
#   launch         — if TRUE (default), starts the app immediately via runApp()
#   robmen         — optional list of ROB-MEN defaults (bias_order,
#                    novel_agents, no_grey_lit, prior_pub_bias, registration,
#                    unpub_consistent, ...); see ?nmatools::cinema
#
# Returns invisibly: the shinyApp object (useful for shinyapps.io deployment).
# =============================================================================
launch_nma_evaluator <- function(
  data,
  format         = c("continuous", "binary", "pairwise"),
  effect_measure = c("SMD", "MD", "OR", "RR"),
  launch         = TRUE,
  robmen         = NULL
) {
  format         <- match.arg(format)
  effect_measure <- match.arg(effect_measure)

  if (!is.data.frame(data)) stop("`data` must be a data.frame.")

  # Normalize names + alias detection + ROB/indirectness auto-mapping
  # (same as Module A's upload path)
  data <- normalize_injected_data(data, format)

  # Convert to pairwise format using Module A helpers
  result <- switch(format,
    continuous = convert_continuous(data, effect_measure),
    binary     = convert_binary(data, effect_measure),
    pairwise   = convert_pairwise(data)
  )

  if (!is.null(result$error)) {
    stop("Data validation failed: ", result$error)
  }

  initial_data <- list(
    result         = result,
    format         = format,
    effect_measure = effect_measure
  )

  app <- shinyApp(ui = ui, server = make_server(initial_data, robmen_defaults = robmen))
  if (launch) shiny::runApp(app)
  invisible(app)
}

shinyApp(ui = ui, server = make_server())
