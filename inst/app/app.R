# =============================================================================
# app.R  -  NMA Evaluator (CINeMA + ROB-MEN)
# =============================================================================
# Modules:
#   A  - Data input & preprocessing   (module_A_data_input.R)
#   B  - CINeMA analysis              (module_B_cinema.R)
#   C  - ROB-MEN analysis             (module_C_robmen.R)
#   D  - Dashboard & Export           (module_D_dashboard.R)
#   E  - Several outcomes             (module_E_outcomes.R)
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

source("modules/_review.R", encoding = "UTF-8")
source("modules/_evidence.R", encoding = "UTF-8")
source("modules/_evidence_compare.R", encoding = "UTF-8")  # all-vs-without-high-RoB and network/direct/indirect visuals
source("modules/_overview.R", encoding = "UTF-8")
source("modules/_reporting_ratings.R", encoding = "UTF-8")
source("modules/_queue.R", encoding = "UTF-8")
source("modules/_domain_tabs.R", encoding = "UTF-8")
source("modules/_decisions.R", encoding = "UTF-8")
source("modules/utils.R",            encoding = "UTF-8")  # shared constants and helpers (load first)
source("modules/_forest_helpers.R",  encoding = "UTF-8")  # pure forest order + colours
source("modules/_netgraph_scale.R",  encoding = "UTF-8")  # network graph size factor
source("modules/_forest_tier_split.R", encoding = "UTF-8")  # forest confidence tiers
source("modules/_d1_sens_judge.R",   encoding = "UTF-8")  # pure RoB sensitivity flowchart (used by Module B)
source("modules/_robmen_bg_plots.R", encoding = "UTF-8")  # pure forest/funnel builder (spec-13 phase 1; used by Module C)
source("modules/_robmen_nmr_multiarm.R", encoding = "UTF-8")  # multi-arm contrasts for the NMR
source("modules/_network_fit.R", encoding = "UTF-8")  # netmeta() call with multi-arm covariance (used by Module B)
source("modules/_cinema_zones.R", encoding = "UTF-8")  # pure Imprecision / Heterogeneity rules (used by Module B)
source("modules/_robmen_nmr.R",      encoding = "UTF-8")  # pure network NMR builder (used by Module C)
source("modules/_robmen_auto.R",     encoding = "UTF-8")  # pure ROB-MEN auto-judgement rules (used by Module C)
source("modules/_robmen_staged.R",   encoding = "UTF-8")  # staged ROB-MEN review: state and rules
source("modules/_robmen_staged_rows.R", encoding = "UTF-8")  # rows the staged screen draws
source("modules/_review_file.R",     encoding = "UTF-8")  # save / load the review judgements
source("modules/_robmen_staged_ui.R", encoding = "UTF-8")  # staged screen skeleton
source("modules/_robmen_staged_server.R", encoding = "UTF-8")  # staged screen server side
source("modules/_domain_staged.R",   encoding = "UTF-8")  # staged review of the other domains: state
source("modules/_judgement_choice.R", encoding = "UTF-8")
source("modules/_domain_staged_ui.R", encoding = "UTF-8")  # their screen skeleton and file tools
source("modules/_domain_staged_server.R", encoding = "UTF-8")  # their server side, rows and confirmations
source("modules/_domain_staged_file.R", encoding = "UTF-8")  # one review file for every domain
source("modules/_export_helpers.R",  encoding = "UTF-8")  # Word/Excel writers + table builders (Bundle Export Phase B+)
source("modules/_export_bundles.R",  encoding = "UTF-8")  # export bundles, file names, stuck-link, league PNG
source("modules/_data_errors.R", encoding = "UTF-8")
source("modules/_zero_cells.R", encoding = "UTF-8")  # multi-arm studies with event-free arms (used by Module A)
source("modules/module_A_data_input.R", encoding = "UTF-8")
source("modules/module_B_cinema.R",     encoding = "UTF-8")
source("modules/module_C_robmen.R",     encoding = "UTF-8")
source("modules/module_D_dashboard.R",  encoding = "UTF-8")
source("modules/_outcomes.R", encoding = "UTF-8")  # outcomes kept across analyses, and their file
source("modules/_outcomes_figures.R", encoding = "UTF-8")  # Kilim and Vitruvian plots of them
source("modules/_outcomes_league.R", encoding = "UTF-8")  # league table of them
source("modules/module_E_outcomes.R", encoding = "UTF-8")
source("modules/_stages.R", encoding = "UTF-8")
ui <- fluidPage(
  theme = nma_theme, lang = "en", title = "nmatools",
  tags$head(
    tags$link(rel = "stylesheet", href = versioned_asset("shell.css")),
    tags$script(src = versioned_asset("shell.js")),
    tags$link(rel = "stylesheet", href = versioned_asset("robmen.css")),
    lapply(c("staged_common.js", "robmen_view.js", "robmen.js"),
           function(asset) tags$script(src = versioned_asset(asset))),
    tags$link(rel = "stylesheet", href = versioned_asset("judgement_choice.css")),
    tags$link(rel = "stylesheet", href = versioned_asset("responsive.css")),
    tags$link(rel = "stylesheet", href = versioned_asset("outcomes.css")),
    tags$script(src = versioned_asset("outcomes.js")),
    tags$script(src = versioned_asset("judgement_choice.js")),
    tags$script(src = versioned_asset("domain_staged_panel.js")),
    tags$script(src = versioned_asset("domain_staged_rule.js")),
    tags$script(src = versioned_asset("domain_staged.js"))
  ),
  tags$header(class = "app-header",
    strong("nmatools"),
    tags$nav(uiOutput("steps"), `aria-label` = "Analysis stages"),
    tags$button(type = "button", class = "btn btn-default", "⚙ Advanced",
                id = "advanced", `aria-controls` = "drawer", `aria-expanded` = "false",
                onclick = "togglePanel(this)", `data-opens-drawer` = NA)
  ),
  tags$aside(id = "drawer", hidden = NA,
    tags$button(type = "button", class = "btn btn-default", "Close",
                onclick = "closeDrawer()"),
    h2("Advanced settings"),
    moduleA_settings_ui("module_a"),
    moduleA_advanced_ui("module_a"),
    moduleC_settings_ui("module_c"),
    moduleD_algorithm_ui("module_d")
  ),
  div(id = "running", hidden = NA, role = "status",
    div(
      h2("Running the analysis"),
      tags$ol(
        tags$li("Fitting the network meta-analysis"),
        tags$li("Assessing the six CINeMA domains"),
        tags$li("Running ROB-MEN")
      )
    )
  ),
  tabsetPanel(type = "hidden", id = "stage",
    tabPanel("data", moduleA_ui("module_a")),
    tabPanel("review", build_review_ui("module_b")),
    tabPanel("export", moduleD_ui("module_d")),
    tabPanel("outcomes", moduleE_ui("module_e"))
  ),
  build_problem_footer()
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
    current <- reactiveVal("data")
    completed <- reactiveVal(character())
    failure <- reactiveVal(NULL)
    running <- reactiveVal(FALSE)
    states <- reactive(get_stage_states(current(), completed()))
    robmen_c <- NULL
    output$steps <- renderUI({
      count <- if (states()[["review"]] != "locked") {
        tryCatch(nrow(cinema_b$review_queue()), error = function(e) NULL)
      }
      build_stage_buttons(states(), count)
    })
    output$run_error <- renderUI({
      req(failure())
      div(class = "data-error", role = "alert", failure())
    })

    go_to_stage <- function(id) {
      req(id %in% names(states()), states()[[id]] != "locked", !running())
      if (current() == "review" && id == "export") {
        completed(union(completed(), "review"))
      }
      current(id)
      updateTabsetPanel(session, "stage", selected = id)
    }
    observeEvent(input$navigate, go_to_stage(input$navigate))

    data_a <- moduleA_server("module_a", initial_data = initial_data,
                             confirm_run = function(proceed) cinema_b$confirm_run(proceed))
    # A replacement file must not unlock results from the previous network.
    observeEvent(data_a$read_result(), {
      completed(character())
      failure(NULL)
    }, ignoreInit = TRUE, priority = 110)

    fit_trigger <- reactiveVal(0)
    domains_ready <- reactiveVal(FALSE)
    robmen_ready <- reactiveVal(FALSE)
    cinema_b <- moduleB_server("module_b",
                               processed_data = data_a$processed_data,
                               nma_settings   = data_a$nma_settings,
                               run_trigger    = fit_trigger,
                               domains_ready  = domains_ready,
                               reporting_pending = function(ratings) {
                                 if (isFALSE(input[["module_c-auto_sync_d2"]])) return(FALSE)
                                 # ROB-MEN results call req(); not-ready must read as "still calculating"
                                 # rather than blank the whole signal table.
                                 tryCatch(reporting_pending(ratings, robmen_c$robmen_results()),
                                          error = function(error) TRUE)
                               },
                               robmen_state   = function() robmen_c$review_state(),
                               robmen_study_counts = function() robmen_c$study_counts(),
                               robmen_ratings_review = function() robmen_c$ratings_review(),
                               robmen_progress = function() robmen_c$staged_progress(),
                               robmen_file = function() robmen_c$review_file,
                               go_to_export   = function() go_to_stage("export"))

    robmen_c <- moduleC_server("module_c",
                               processed_data = data_a$processed_data,
                               cinema_module  = cinema_b,
                               nma_settings   = data_a$nma_settings,
                               robmen_ready   = robmen_ready,
                               go_to_cinema   = function() {
                                 go_to_stage("review")
                               },
                               robmen_defaults = robmen_defaults,
                               next_domain    = function() cinema_b$next_domain(2))
    moduleD_server("module_d",
                   cinema_module  = cinema_b,
                   robmen_module  = robmen_c,
                   nma_settings_r = data_a$nma_settings,
                   go_to_cinema   = function() {
                     go_to_stage("review")
                   },
                   go_to_outcomes = function() go_to_stage("outcomes"))
    moduleE_server("module_e",
                   cinema_module  = cinema_b,
                   nma_settings_r = data_a$nma_settings,
                   has_analysis   = reactive("data" %in% completed()))

    show_step <- function(step) session$sendCustomMessage("analysisStep", step)
    fail_run <- function(e) {
      reason <- trimws(strsplit(conditionMessage(e), "[.][[:space:]]|[\n]")[[1]][1])
      if (is.na(reason) || !nzchar(reason)) reason <- "Check the input data and settings"
      failure(paste0("Analysis failed: ", sub("[.]$", "", reason), "."))
      running(FALSE)
      go_to_stage("data")
      show_step(0)
    }

    # Gate downstream observers until the browser has received their progress step.
    step <- reactiveVal(0)
    start_step <- function(next_step) {
      show_step(next_step)
      session$onFlushed(function() {
        if (next_step == 1) fit_trigger(isolate(data_a$run_trigger()))
        if (next_step == 2) domains_ready(TRUE)
        if (next_step == 3) robmen_ready(TRUE)
        step(next_step)
      }, once = TRUE)
    }

    observeEvent(data_a$run_trigger(), {
      req(!running())
      completed(character())
      failure(NULL)
      running(TRUE)
      domains_ready(FALSE)
      robmen_ready(FALSE)
      step(0)
      start_step(1)
    }, ignoreInit = TRUE, priority = 110)

    # Let Module C update its network and Egger trigger before reading its ratings.
    observeEvent(step(), {
      req(running(), step() > 0)
      tryCatch(switch(step(),
        {
          fit <- cinema_b$nma_result()
          if (is.null(fit$net)) stop(fit$error %||% "Network fitting failed")
          start_step(2)
        },
        {
          if (NROW(cinema_b$cinema_results()$merged) == 0) stop("No comparisons to assess")
          start_step(3)
        },
        {
          if (NROW(robmen_c$robmen_results()) == 0) stop("No ROB-MEN ratings available")
          running(FALSE)
          completed("data")
          go_to_stage("review")
          show_step(0)
        }
      ), error = fail_run)
    }, priority = -10)
  }
}

source("modules/_launch.R", encoding = "UTF-8")
shinyApp(ui = ui, server = make_server())
