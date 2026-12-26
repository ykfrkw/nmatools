# =============================================================================
# Module E: Several outcomes
# =============================================================================
# Purpose: keep assessed outcomes across analyses, load and save them, and draw
#          the Kilim and Vitruvian plots and the league table coloured by confidence or p-value.
# Inputs:  the current analysis (Modules A and B) or files of saved outcomes.
# Outputs: the stage "Several outcomes" and a ZIP with the figures.
# Depends: _outcomes.R, _outcomes_figures.R, _outcomes_league.R, www/outcomes.css,
#          www/outcomes.js.

OUTCOME_FIGURES <- c("Kilim plot" = "kilim", "Vitruvian plot" = "vitruvian",
                     "League table" = "league")

moduleE_ui <- function(id) {
  ns <- NS(id)
  is_league <- sprintf("input['%s'] === 'league'", ns("figure"))
  is_rating <- sprintf("input['%s'] === 'rating'", ns("colour_by"))
  tagList(
    tags$section(class = "outcome-box",
      h3("Outcomes"),
      uiOutput(ns("add_form")),
      uiOutput(ns("outcome_table")),
      div(class = "outcome-tools",
        fileInput(ns("load"), NULL, multiple = TRUE, accept = c(".json", "application/json"),
                  buttonLabel = "Load saved outcomes…", placeholder = ""),
        uiOutput(ns("save_button"), inline = TRUE),
        span(class = "outcome-note",
             "The list stays while the app is open. Save it to use it another day."))),
    div(class = "export-layout",
      tags$nav(`aria-label` = "Figure type",
        h3("Figures"),
        radioButtons(ns("figure"), NULL, OUTCOME_FIGURES)),
      tags$section(class = "export-centre",
        h3("Preview"),
        uiOutput(ns("figure_note")),
        uiOutput(ns("preview"))),
      tags$aside(class = "export-bundle",
        h3("Settings"),
        uiOutput(ns("reference_picker")),
        uiOutput(ns("treatment_list")),
        radioButtons(ns("colour_by"), "Colour by",
                     c("CINeMA confidence" = "rating", "p-value" = "pvalue")),
        conditionalPanel(is_rating,
          selectInput(ns("rating_set"), "Colour set", RATING_COLOUR_SETS),
          p(class = "outcome-note", "Shows how far each estimate can be trusted, not whether",
            "the effect is a benefit or a harm.")),
        conditionalPanel(paste0("!(", is_rating, ")"),
          selectInput(ns("pvalue_set"), "Colour set", PVALUE_COLOUR_SETS),
          conditionalPanel(paste0("!(", is_league, ")"),
            p(class = "outcome-note", "Green favours the treatment, red favours the reference;",
              "stronger colour means a smaller p-value.")),
          conditionalPanel(is_league,
            p(class = "outcome-note", "Green favours the upper-left treatment of the pair, red the",
              "lower-right one; stronger colour means a smaller p-value."))),
        uiOutput(ns("download_button")),
        p(class = "outcome-note", "Kilim plot and league table (Excel and PNG), Vitruvian",
          "plot (PNG) and the saved outcomes."))))
}

build_add_form <- function(ns, analysis) {
  if (is.null(analysis)) {
    return(p(class = "outcome-note",
             "Run an analysis to add it here, or load outcomes you saved before."))
  }
  div(class = "outcome-add",
    p(strong("Current analysis"), sprintf(" · %s, %d treatments", analysis$sm,
                                          length(analysis$trts))),
    textInput(ns("name"), "Outcome", placeholder = "e.g. Remission"),
    textInput(ns("group"), "Group (optional)", placeholder = "e.g. Post-treatment"),
    actionButton(ns("add"), "Add to the list", class = "btn-default"))
}

build_risk_input <- function(outcome, row, reference) {
  typed <- outcome$risks[[reference]]
  estimated <- estimate_outcome_risk(outcome, reference)
  hint <- if (!is_event_measure(outcome$sm)) {
    "Needed for the Vitruvian plot: % above a cut-off on the scale"
  } else if (is.na(estimated)) {
    "No arm data: enter a value"
  } else {
    "Blank = estimated from the data"
  }
  tagList(
    tags$input(type = "number", class = "form-control", min = 0.1, max = 99.9, step = 0.1,
               `data-field` = "risk", `data-row` = row,
               `aria-label` = paste("Risk with", reference, "in percent,", get_outcome_label(outcome)),
               value = if (!is.null(typed)) round(typed * 100, 2),
               placeholder = if (!is.na(estimated)) sprintf("%.1f", estimated * 100)),
    span(class = "outcome-note", hint))
}

build_outcome_row <- function(outcome, row, reference) {
  label <- get_outcome_label(outcome)
  text_input <- function(field, title) {
    tags$input(type = "text", class = "form-control", value = outcome[[field]],
               maxlength = OUTCOME_MAX_NAME, `data-field` = field, `data-row` = row,
               `aria-label` = paste(title, "of outcome", row))
  }
  tags$tr(
    tags$td(class = "outcome-grip", build_drag_handle("outcomes", label, "\u2807\u2807")),
    tags$td(text_input("name", "Name")),
    tags$td(text_input("group", "Group")),
    tags$td(outcome$sm, tags$br(),
            span(class = "outcome-note", if (outcome$small_values == "desirable")
              "Lower is better" else "Higher is better")),
    tags$td(class = "outcome-risk", if (!is.null(reference)) build_risk_input(outcome, row, reference)),
    tags$td(if (outcome$n_open > 0) {
      span(class = "outcome-open", paste(pluralise(outcome$n_open, "item"), "not checked"))
    } else "✓ Checked", tags$br(), span(class = "outcome-note", outcome$saved_at)),
    tags$td(class = "outcome-actions",
            tags$button(type = "button", class = "btn btn-default btn-sm", `data-remove` = row,
                        `aria-label` = paste("Remove", label), "Remove")))
}

build_outcome_table <- function(outcomes, reference) {
  if (!length(outcomes)) return(NULL)
  titles <- c("Outcome", "Group", "Measure",
              if (is.null(reference)) "Risk" else sprintf("Risk with %s (%%)", reference),
              "CINeMA / ROB-MEN")
  div(class = "outcome-scroll",
    tags$table(class = "outcome-table",
      tags$thead(tags$tr(tags$th(scope = "col", span(class = "sr-only visually-hidden", "Order")),
                         lapply(titles, tags$th, scope = "col"),
                         tags$th(scope = "col", span(class = "sr-only visually-hidden", "Actions")))),
      tags$tbody(lapply(seq_along(outcomes), function(row) {
        build_outcome_row(outcomes[[row]], row, reference)
      }))))
}

# What the reader must know before using the figure; NULL when nothing.
build_figure_note <- function(outcomes, reference, figure, colour_by) {
  if (length(outcomes) < MIN_OUTCOMES) {
    return(p(class = "outcome-empty", sprintf("Add at least two outcomes to draw the figures (%d now).",
                                              length(outcomes))))
  }
  if (is.null(reference)) {
    return(p(class = "outcome-empty", "No treatment is in every outcome, so there is no common",
             " reference. Check that the treatments have the same names."))
  }
  labels <- vapply(outcomes, get_outcome_label, character(1))
  notes <- character()
  if (figure == "league" && length(outcomes) > LEAGUE_MAX_OUTCOMES) {
    shown <- seq_len(LEAGUE_MAX_OUTCOMES)
    notes <- c(notes, paste0("The league table shows the first ", LEAGUE_MAX_OUTCOMES,
                             " outcomes. Left out: ", paste(labels[-shown], collapse = ", "),
                             ". Drag the rows of the list above to change this."))
    outcomes <- outcomes[shown]
    labels <- labels[shown]
  }
  if (figure == "vitruvian") {
    problems <- vapply(outcomes, get_risk_problem, character(1), reference = reference)
    if (any(nzchar(problems))) {
      notes <- c(notes, paste0("Left out of this figure: ", paste0(
        labels[nzchar(problems)], " (", problems[nzchar(problems)], ")", collapse = ", "), "."))
    }
  }
  if (colour_by == "rating") {
    n_open <- vapply(outcomes, `[[`, integer(1), "n_open")
    if (any(n_open > 0)) {
      notes <- c(notes, paste0("Ratings not fully checked: ",
                               paste(labels[n_open > 0], collapse = ", "), "."))
    }
    unrated <- if (figure == "league") lapply(outcomes, get_unrated_pairs)
               else lapply(outcomes, get_unrated, reference = reference)
    has_gap <- lengths(unrated) > 0
    if (any(has_gap)) {
      notes <- c(notes, paste0("No rating, shown in grey: ", paste0(
        labels[has_gap], " (", vapply(unrated[has_gap], paste, character(1), collapse = ", "), ")",
        collapse = "; "), "."))
    }
  }
  all_treatments <- unique(unlist(lapply(outcomes, `[[`, "treatments")))
  partial <- setdiff(all_treatments, get_shared_treatments(outcomes))
  if (length(partial)) {
    notes <- c(notes, paste0("Not in every outcome: ", paste(partial, collapse = ", "),
                             ". Check that this is not a spelling difference."))
  }
  if (length(notes)) div(class = "outcome-caution", role = "status", lapply(notes, p))
}

moduleE_server <- function(id, cinema_module, nma_settings_r, has_analysis) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    outcomes <- reactiveVal(list())
    treatment_order <- reactiveVal(character())
    # The table holds text fields, so it is drawn again only when rows change.
    redraw <- reactiveVal(0)
    redraw_table <- function() redraw(isolate(redraw()) + 1)

    analysis <- reactive({
      if (!isTRUE(has_analysis())) return(NULL)
      tryCatch(cinema_module$cinema_results(), error = function(e) NULL)
    })
    output$add_form <- renderUI(build_add_form(ns, analysis()$net))

    observeEvent(input$add, {
      result <- analysis()
      name <- clean_outcome_text(input$name)
      req(result$net)
      if (!nzchar(name)) {
        return(showNotification("Name the outcome first.", type = "error", duration = 5))
      }
      n_open <- tryCatch(nrow(cinema_module$review_queue()), error = function(e) 0L)
      outcome <- tryCatch(
        new_outcome(result$net, result$merged, nma_settings_r()$small_value_desirable,
                    name, input$group, n_open),
        error = function(e) NULL)
      if (is.null(outcome)) {
        return(showNotification("This analysis could not be added.", type = "error"))
      }
      is_known <- !is.na(find_outcome(outcomes(), outcome$name, outcome$group))
      outcomes(put_outcome(outcomes(), outcome))
      redraw_table()
      updateTextInput(session, "name", value = "")
      showNotification(paste0(if (is_known) "Updated: " else "Added: ",
                              get_outcome_label(outcome), "."), type = "message", duration = 5)
    })

    observeEvent(input$load, {
      for (i in seq_len(nrow(input$load))) {
        text <- tryCatch(paste(readLines(input$load$datapath[i], warn = FALSE, encoding = "UTF-8"),
                               collapse = "\n"), error = function(e) "")
        loaded <- read_outcomes_json(text)
        if (!is.null(loaded$error)) {
          showNotification(paste0(input$load$name[i], ": ", loaded$error), type = "error",
                           duration = 8)
          next
        }
        labels <- vapply(loaded$outcomes, get_outcome_label, character(1))
        for (outcome in loaded$outcomes) outcomes(put_outcome(outcomes(), outcome))
        if (length(loaded$treatment_order)) treatment_order(loaded$treatment_order)
        showNotification(paste0("Loaded: ", paste(labels, collapse = ", "), "."),
                         type = "message", duration = 5)
      }
      redraw_table()
    })

    reference <- reactive({
      shared <- get_shared_treatments(outcomes())
      if (!length(shared)) return(NULL)
      if (isTRUE(input$reference %in% shared)) return(input$reference)
      first <- outcomes()[[1]]$reference
      if (isTRUE(first %in% shared)) first else shared[1]
    })
    shared_treatments <- reactiveVal(character())
    observe(shared_treatments(get_shared_treatments(outcomes())))
    output$reference_picker <- renderUI({
      req(length(shared_treatments()) > 0)
      selectInput(ns("reference"), "Reference treatment", shared_treatments(),
                  selected = isolate(reference()))
    })

    output$outcome_table <- renderUI({
      redraw()
      build_outcome_table(isolate(outcomes()), reference())
    })

    output$treatment_list <- renderUI({
      req(is_ready())
      tagList(tags$label(class = "control-label", "Order of treatments"),
              build_treatment_list(get_treatment_order(outcomes(), reference(), treatment_order())),
              p(class = "outcome-note", "Drag to reorder. Drag the rows of the list above to reorder",
                "the outcomes; the Vitruvian plot keeps outcomes of one group together."))
    })

    # Text fields and buttons of the table (www/outcomes.js).
    edit_risk <- function(outcome, value) {
      if (!nzchar(value)) {
        outcome$risks[[reference()]] <- NULL
        return(outcome)
      }
      risk <- suppressWarnings(as.numeric(value)) / 100
      if (!isTRUE(risk > 0 && risk < 1)) return("Enter a risk between 0 and 100%.")
      outcome$risks[[reference()]] <- risk
      outcome
    }
    edit_text <- function(outcome, field, value, row) {
      outcome[[field]] <- clean_outcome_text(value)
      if (!nzchar(outcome$name)) return("An outcome needs a name.")
      twin <- find_outcome(outcomes()[-row], outcome$name, outcome$group)
      if (!is.na(twin)) return("Another outcome has this name and group.")
      outcome
    }
    observeEvent(input$edit, {
      row <- as.integer(input$edit$row)
      field <- input$edit$field
      req(row %in% seq_along(outcomes()), field %in% c("name", "group", "risk"))
      outcome <- outcomes()[[row]]
      value <- as.character(input$edit$value %||% "")
      edited <- if (field == "risk") edit_risk(outcome, value)
                else edit_text(outcome, field, value, row)
      if (is.character(edited)) {
        showNotification(edited, type = "error", duration = 6)
        return(redraw_table())
      }
      updated <- outcomes()
      updated[[row]] <- edited
      outcomes(updated)
    })

    observeEvent(input$remove, {
      row <- as.integer(input$remove)
      req(row %in% seq_along(outcomes()))
      outcomes(outcomes()[-row])
      redraw_table()
    })
    # A drop sends the old positions in their new order.
    observeEvent(input$move, {
      order <- as.integer(unlist(input$move$order))
      is_treatment <- identical(input$move$what, "treatments")
      items <- if (is_treatment) get_treatment_order(outcomes(), reference(), treatment_order())
               else outcomes()
      if (identical(sort(order), seq_along(items))) {
        if (is_treatment) treatment_order(items[order]) else outcomes(items[order])
      }
      if (!is_treatment) redraw_table()
    })

    palette <- reactive({
      if (identical(input$colour_by, "pvalue")) input$pvalue_set %||% "GrRd"
      else input$rating_set %||% "pastel"
    })
    is_ready <- reactive(length(outcomes()) >= MIN_OUTCOMES && !is.null(reference()))

    output$figure_note <- renderUI(build_figure_note(
      outcomes(), reference(), input$figure %||% "kilim", input$colour_by %||% "rating"))

    kilim_table <- reactive({
      req(is_ready())
      build_kilim_table(outcomes(), reference(), palette(), treatment_order())
    })

    league_table <- reactive({
      req(is_ready())
      build_league_table(outcomes(), reference(), palette(), treatment_order())
    })

    vitruvian_file <- reactive({
      req(is_ready())
      drawable <- get_vitruvian_outcomes(outcomes(), reference())
      if (length(drawable) < MIN_OUTCOMES) return(NULL)
      file <- tempfile("vitruvian_", fileext = ".png")
      write_vitruvian_png(drawable, reference(), palette(), file, treatment_order())
      file
    })
    # One output for all figures: a hidden second one kept its old colours.
    output$preview <- renderUI({
      req(is_ready())
      if (identical(input$figure, "league")) return(build_league_html(league_table(), palette()))
      if (!identical(input$figure, "vitruvian")) return(build_kilim_html(kilim_table(), palette()))
      if (is.null(vitruvian_file())) {
        return(p(class = "outcome-empty", "The Vitruvian plot needs at least two outcomes with a risk."))
      }
      imageOutput(ns("vitruvian_image"), height = "auto")
    })
    output$vitruvian_image <- renderImage({
      req(vitruvian_file())
      list(src = vitruvian_file(), contentType = "image/png",
           alt = "Vitruvian plot: one circle per treatment, one slice per outcome")
    }, deleteFile = FALSE)

    output$save_button <- renderUI({
      if (length(outcomes())) {
        downloadButton(ns("save"), "Save outcomes", class = "btn-default")
      }
    })
    output$download_button <- renderUI({
      if (is_ready()) return(downloadButton(ns("download"), "Download ZIP", class = "btn-primary"))
      tags$button(type = "button", class = "btn btn-primary", disabled = NA, "Download ZIP")
    })

    output$save <- downloadHandler(
      filename = function() paste0("nmatools-outcomes-", format(Sys.Date()), ".json"),
      content = function(file) {
        writeLines(enc2utf8(write_outcomes_json(outcomes(), treatment_order())), file,
                   useBytes = TRUE)
      }, contentType = "application/json")

    output$download <- downloadHandler(
      filename = function() paste0("nmatools_outcomes_", format(Sys.Date(), "%Y%m%d"), ".zip"),
      content = function(file) {
        stage <- tempfile("outcomes_")
        dir.create(stage)
        on.exit(unlink(stage, recursive = TRUE), add = TRUE)
        in_stage <- function(name) file.path(stage, name)
        write_kilim_xlsx(outcomes(), reference(), palette(), in_stage("kilim.xlsx"),
                         treatment_order())
        write_kilim_png(kilim_table(), palette(), in_stage("kilim.png"))
        write_league_xlsx(league_table(), palette(), in_stage("league.xlsx"))
        write_league_png(league_table(), palette(), in_stage("league.png"))
        if (!is.null(vitruvian_file())) file.copy(vitruvian_file(), in_stage("vitruvian.png"))
        writeLines(enc2utf8(write_outcomes_json(outcomes(), treatment_order())),
                   in_stage("outcomes.json"), useBytes = TRUE)
        zip::zip(zipfile = file, files = list.files(stage), root = stage)
      })
  })
}
