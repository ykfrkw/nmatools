# =============================================================================
# _export_bundles.R - pure parts of the "Figures & export" screen
# =============================================================================
# Purpose: Define the four export bundles, map selected bundles to the files
#          written into the ZIP, build the links to the two public issue forms
#          ("stuck" and "problem") and draw the league table as a PNG.
# Inputs:  bundle ids ticked on the screen; the league table pack from
#          build_league_table_df().
# Outputs: item ids, file names, a URL, a PNG file.
# Depends: ggplot2, shiny (UI helper only), _export_helpers.R (decision log
#          writers), utils.R (.cairo_png).
# =============================================================================

STUCK_ISSUE_URL <- "https://github.com/ykfrkw/nmatools/issues/new?template=stuck.yml"
PROBLEM_ISSUE_URL <- "https://github.com/ykfrkw/nmatools/issues/new?template=problem.yml"

# Order is the order on the screen. `always_visible` bundles are never
# collapsed or conditionally shown.
EXPORT_BUNDLES <- list(
  list(id = "tables", label = "Tables",
       hint = paste("Summary, league, ROB-MEN with its pairwise comparisons,",
                    "incoherence tests, pairwise appendix (Word/Excel/CSV)"),
       always_visible = FALSE),
  list(id = "figures", label = "Figures",
       hint = "League table, forest plot and network graph (PNG, current settings)",
       always_visible = FALSE),
  list(id = "decision_log", label = "Decision log",
       hint = "Every change you made and its reason (Word and Excel)",
       always_visible = TRUE),
  list(id = "reproducibility", label = "Reproducibility",
       hint = "R script, netmeta object (.rds) and {netmetaviz} CSV",
       always_visible = FALSE)
)

EXPORT_BUNDLE_ITEMS <- list(
  tables = c("summary_docx", "summary_xlsx", "league_docx", "league_xlsx",
             "robmen_docx", "robmen_xlsx", "robmen_pairwise_csv", "tests_docx",
             "pairwise_docx"),
  figures = c("league_png", "forest_png", "netgraph_png"),
  decision_log = c("decision_docx", "decision_xlsx"),
  reproducibility = c("r_script", "netmeta_rds", "cinema_csv")
)

get_export_bundle_ids <- function() {
  vapply(EXPORT_BUNDLES, function(bundle) bundle$id, character(1))
}

resolve_bundle_items <- function(bundle_ids) {
  known_ids <- intersect(get_export_bundle_ids(), bundle_ids)
  unlist(EXPORT_BUNDLE_ITEMS[known_ids], use.names = FALSE) %||% character()
}

# One file name per item id; `date_tag` keeps the names the old bundle used.
get_export_file_names <- function(items, date_tag) {
  all_names <- c(
    summary_docx  = paste0("cinema_summary_", date_tag, ".docx"),
    summary_xlsx  = paste0("cinema_summary_", date_tag, ".xlsx"),
    league_docx   = paste0("league_table_", date_tag, ".docx"),
    league_xlsx   = paste0("league_table_", date_tag, ".xlsx"),
    robmen_docx   = paste0("robmen_table_", date_tag, ".docx"),
    robmen_xlsx   = paste0("robmen_table_", date_tag, ".xlsx"),
    robmen_pairwise_csv = paste0("robmen_pairwise_comparisons_", date_tag, ".csv"),
    league_png    = paste0("league_table_", date_tag, ".png"),
    forest_png    = paste0("forest_plot_", date_tag, ".png"),
    netgraph_png  = paste0("netgraph_", date_tag, ".png"),
    tests_docx    = paste0("tests_of_inconsistency_", date_tag, ".docx"),
    pairwise_docx = paste0("pairwise_appendix_", date_tag, ".docx"),
    cinema_csv    = paste0("cinema_netmetaviz_", date_tag, ".csv"),
    decision_docx = "decision_log.docx",
    decision_xlsx = "decision_log.xlsx",
    r_script      = "reproducibility.R",
    netmeta_rds   = "netmeta_object.rds"
  )
  unname(all_names[intersect(names(all_names), items)])
}

get_stuck_issue_url <- function() STUCK_ISSUE_URL

# `version` is the id of the form's Version field; GitHub fills it in from the
# query string. The version is all the link carries: no data, no settings and
# no error text leave the app.
get_problem_issue_url <- function(version = get_running_version()) {
  if (!nzchar(version)) return(PROBLEM_ISSUE_URL)
  paste0(PROBLEM_ISSUE_URL, "&version=", utils::URLencode(version, reserved = TRUE))
}

get_running_version <- function() {
  tryCatch(as.character(utils::packageVersion("nmatools")), error = function(e) "")
}

# The page footer, on every stage.
build_problem_footer <- function(version = get_running_version()) {
  shiny::tags$footer(class = "app-footer",
    shiny::span(trimws(paste("nmatools", version))),
    shiny::a(href = get_problem_issue_url(version), target = "_blank", rel = "noopener",
             "Report a problem (public, on GitHub)")
  )
}

# The bundle list as shown on screen. Each bundle is a checkbox with its hint
# directly underneath; nothing is folded away.
build_export_bundle_ui <- function(input_id, selected = get_export_bundle_ids()) {
  choice_names <- lapply(EXPORT_BUNDLES, function(bundle) {
    shiny::tagList(
      shiny::tags$span(class = "bundle-label", bundle$label),
      shiny::tags$span(class = "bundle-hint", bundle$hint)
    )
  })
  shiny::checkboxGroupInput(
    input_id, label = NULL,
    choiceNames = choice_names, choiceValues = get_export_bundle_ids(),
    selected = selected
  )
}

write_decision_log_files <- function(stage, log) {
  doc <- add_decision_section(officer::read_docx(), log)
  print(doc, target = file.path(stage, "decision_log.docx"))
  workbook <- openxlsx::createWorkbook()
  add_decision_sheet(workbook, log)
  openxlsx::saveWorkbook(workbook, file.path(stage, "decision_log.xlsx"))
  c("decision_log.docx", "decision_log.xlsx")
}

# Same cells and colours as the Word / Excel league table (the "pack").
draw_league_table_png <- function(pack, file) {
  body <- as.matrix(pack$df)
  treatment_count <- nrow(body)
  if (treatment_count == 0) stop("No league table to draw")
  cells <- expand.grid(row = seq_len(treatment_count), col = seq_len(ncol(body)))
  cells$label <- body[cbind(cells$row, cells$col)]
  cells$fill <- pack$cell_colors[cbind(cells$row, cells$col)]
  cells$text_colour <- pack$cell_text_colors[cbind(cells$row, cells$col)]
  cells$fill[is.na(cells$fill)] <- "#FFFFFF"
  cells$text_colour[is.na(cells$text_colour)] <- "#15233A"
  cells$font_face <- ifelse(cells$col == 1, "bold", "plain")
  cells$y <- treatment_count - cells$row + 1

  plot_league <- ggplot2::ggplot(cells, ggplot2::aes(x = col, y = y)) +
    ggplot2::geom_tile(ggplot2::aes(fill = fill), colour = "#C9D3E0", width = 1, height = 1) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = text_colour, fontface = font_face),
                       size = 3.2, lineheight = 0.9) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_colour_identity() +
    ggplot2::coord_equal(ratio = 0.45, expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.margin = ggplot2::margin(10, 10, 10, 10))

  width_px <- max(1000L, as.integer(ncol(body) * 330L))
  height_px <- max(500L, as.integer(treatment_count * 150L + 100L))
  .cairo_png(file, width = width_px, height = height_px, res = 150)
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_league)
  invisible(file)
}

build_edge_legend <- function(colours) {
  div(class = "edge-legend", "CINeMA confidence",
      lapply(get_choices(7), function(level) {
        span(tags$i(style = paste0("border-color:", colours[[level]])), level)
      }))
}

# Mix two named colour vectors; `weight` is the share of `to`.
blend_colours <- function(from, to, weight = 0.4) {
  rgb_from <- grDevices::col2rgb(from)
  rgb_to <- grDevices::col2rgb(to[names(from)])
  mixed <- round(rgb_from * (1 - weight) + rgb_to * weight)
  stats::setNames(grDevices::rgb(mixed[1, ], mixed[2, ], mixed[3, ], maxColorValue = 255),
                  names(from))
}
