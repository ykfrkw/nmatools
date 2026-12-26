# =============================================================================
# Several outcomes: draw the league table
# =============================================================================
# Purpose: put up to four outcomes into one league table, laid out as
#          color_league() does: outcome 1 below the diagonal, outcome 2 above
#          it, and outcomes 3 and 4 in a second line of the same cells.
# Inputs:  outcome records (_outcomes.R), a colour set, the treatment order.
# Outputs: the league table (list), Shiny tags, PNG and Excel files.
# Depends: _outcomes_figures.R (Kilim cells, legends), utils.R (.cairo_png),
#          openxlsx, ggplot2, shiny.

LEAGUE_MAX_OUTCOMES <- 4L
LEAGUE_DIAGONAL <- "#BFBFBF"
LEAGUE_READING <- paste("Each cell compares two treatments on the diagonal:",
                        "the upper-left one versus the lower-right one.")
LEAGUE_SIDES <- c("Favours the lower-right one", "Favours the upper-left one")

# Where each outcome stands, in the order of the list.
get_league_places <- function(n_outcomes) {
  places <- c("Lower left", "Upper right")
  if (n_outcomes > 2) places <- c(paste0(places, ", top"), paste0(places, ", bottom"))
  places[seq_len(n_outcomes)]
}

# A league cell is the Kilim cell of its first treatment with the second one as
# the reference, so numbers and colours are those of the Kilim plot.
# Returns list(treatments, n_lines, cells, places, left_out, legend, legend_title);
# left_out names the outcomes that do not fit; cells has one row per
# estimate: row, col, line, outcome, title, label, bg, ink.
build_league_table <- function(outcomes, reference, palette, treatment_order = character()) {
  treatments <- get_treatment_order(outcomes, reference, treatment_order)
  shown <- outcomes[seq_len(min(length(outcomes), LEAGUE_MAX_OUTCOMES))]
  labels <- vapply(shown, get_outcome_label, character(1))

  cells <- list()
  for (lower_right in seq_along(treatments)[-1]) {
    kilim_table <- build_kilim_table(shown, treatments[lower_right], palette, treatments)
    for (upper_left in seq_len(lower_right - 1L)) {
      at <- match(treatments[upper_left], kilim_table$cells[[1]])
      if (is.na(at)) next
      for (k in seq_along(shown)) {
        is_below <- k %% 2 == 1
        cells[[length(cells) + 1L]] <- data.frame(
          row = if (is_below) lower_right else upper_left,
          col = if (is_below) upper_left else lower_right,
          line = (k + 1L) %/% 2L, outcome = k,
          title = paste0(labels[k], ": ", treatments[upper_left], " vs ", treatments[lower_right]),
          label = kilim_table$cells[at, k + 1L],
          bg = kilim_table$bg[at, k], ink = kilim_table$text[at, k],
          stringsAsFactors = FALSE)
      }
    }
  }
  list(treatments = treatments, n_lines = if (length(shown) > 2) 2L else 1L,
       cells = do.call(rbind, cells), legend = kilim_table$legend,
       legend_title = if (palette %in% PVALUE_COLOUR_SETS) "Colour scale (p-value)"
                      else kilim_table$legend_title,
       places = data.frame(place = get_league_places(length(shown)), label = labels,
                           stringsAsFactors = FALSE),
       left_out = vapply(outcomes[-seq_along(shown)], get_outcome_label, character(1)))
}

# The outcomes with their places, as a list to drag. It holds every outcome, so
# dragging also decides which four are shown.
build_league_places <- function(league) {
  labels <- c(league$places$label, league$left_out)
  places <- c(league$places$place, rep("Not shown", length(league$left_out)))
  tags$ol(class = "drag-list league-places", lapply(seq_along(labels), function(i) {
    tags$li(build_drag_handle("outcomes", paste0(labels[i], ", ", places[i]), tagList(
      span(class = "league-place", places[i]), span(labels[i]))))
  }))
}

build_league_html <- function(league, palette) {
  cells <- league$cells
  n <- length(league$treatments)
  build_cell <- function(row, col, line) {
    if (row == col) {
      if (line > 1) return(NULL)
      name <- league$treatments[row]
      return(tags$th(scope = "row", rowspan = league$n_lines, class = "is-draggable",
                     build_drag_handle("treatments", name, name)))
    }
    cell <- cells[cells$row == row & cells$col == col & cells$line == line, ]
    if (!nrow(cell)) return(tags$td())
    if (is.na(cell$label)) return(tags$td(class = "is-missing", title = cell$title, "Not in this network"))
    tags$td(title = cell$title, cell$label,
            style = if (!is.na(cell$bg)) paste0("background:", cell$bg, ";color:", cell$ink))
  }
  tagList(
    div(class = "kilim-scroll", tabindex = "0", role = "region", `aria-label` = "League table",
      tags$table(class = "kilim-table league-table", tags$tbody(
        lapply(seq_len(n), function(row) lapply(seq_len(league$n_lines), function(line) {
          tags$tr(lapply(seq_len(n), function(col) build_cell(row, col, line)))
        }))))),
    p(class = "outcome-note", LEAGUE_READING, "Drag a treatment on the diagonal, or an outcome",
      "in this list, to reorder it in all figures."),
    build_league_places(league),
    if (palette %in% PVALUE_COLOUR_SETS) {
      build_pvalue_legend(palette, league$legend_title, LEAGUE_SIDES)
    } else build_colour_legend(league$legend, league$legend_title))
}

# "Lower left, top: Remission (Long-term)" and how to read a cell.
get_league_notes <- function(league) {
  c(paste0(league$places$place, ": ", league$places$label), LEAGUE_READING)
}

write_league_png <- function(league, palette, file) {
  n <- length(league$treatments)
  n_lines <- league$n_lines
  cells <- league$cells
  is_missing <- is.na(cells$label)
  cells$label[is_missing] <- "–"
  cells$bg[is.na(cells$bg)] <- "#FFFFFF"
  cells$ink[is.na(cells$ink)] <- "#15233A"
  cells$y <- (n - cells$row) * n_lines + n_lines - cells$line + 1
  diagonal <- data.frame(col = seq_len(n), y = (n - seq_len(n)) * n_lines + (n_lines + 1) / 2,
                         label = vapply(league$treatments, function(text) {
                           paste(strwrap(text, width = 18), collapse = "\n")
                         }, character(1)))
  notes <- get_league_notes(league)
  notes <- data.frame(label = notes, y = 0.15 - 0.4 * seq_along(notes))
  # The legend layers start just below zero, so they are drawn below the notes.
  legend <- if (palette %in% PVALUE_COLOUR_SETS) build_pvalue_layers(palette, LEAGUE_SIDES)
            else build_rating_layers(league$legend)
  offset <- 0.4 * nrow(notes) + 0.2
  legend_layers <- lapply(legend$layers, function(layer) {
    layer$data$y <- layer$data$y - offset
    layer
  })
  n_wide <- max(n, 3.6)
  bottom <- legend$bottom - offset - 0.4
  plot_league <- ggplot2::ggplot() +
    ggplot2::geom_tile(data = cells, ggplot2::aes(x = col, y = y, fill = bg),
                       colour = "#C9D3E0", width = 1, height = 1) +
    ggplot2::geom_text(data = cells, ggplot2::aes(x = col, y = y, label = label, colour = ink),
                       size = 3.2, lineheight = 0.95) +
    ggplot2::geom_tile(data = diagonal, ggplot2::aes(x = col, y = y), fill = LEAGUE_DIAGONAL,
                       colour = "#C9D3E0", width = 1, height = n_lines) +
    ggplot2::geom_text(data = diagonal, ggplot2::aes(x = col, y = y, label = label),
                       fontface = "bold", colour = "#15233A", size = 3.2, lineheight = 0.95) +
    ggplot2::geom_text(data = notes, ggplot2::aes(x = 0.5, y = y, label = label), hjust = 0,
                       size = 2.8, colour = "#15233A") +
    ggplot2::annotate("text", x = 0.5, y = -0.2 - offset, label = league$legend_title, hjust = 0,
                      size = 2.8, fontface = "bold", colour = "#15233A") +
    legend_layers +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_colour_identity() +
    ggplot2::coord_cartesian(xlim = c(0.45, n_wide + 0.55), ylim = c(bottom, n * n_lines + 0.6),
                             expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  .cairo_png(file, width = round(480 * n_wide), height = round(160 * (n * n_lines + 1 - bottom)),
             res = 300)
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_league)
  invisible(file)
}

write_league_xlsx <- function(league, palette, file) {
  n <- length(league$treatments)
  n_lines <- league$n_lines
  sheet <- "League table"
  book <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(book, sheet)
  put <- function(text, row, col, ...) {
    openxlsx::writeData(book, sheet, text, startRow = row, startCol = col, colNames = FALSE)
    style <- openxlsx::createStyle(halign = "center", valign = "center", wrapText = TRUE,
                                   border = "TopBottomLeftRight", borderColour = "#C9D3E0", ...)
    openxlsx::addStyle(book, sheet, style, rows = row, cols = col)
  }
  for (i in seq_len(n)) {
    rows <- (i - 1L) * n_lines + seq_len(n_lines)
    for (row in rows) put(if (row == rows[1]) league$treatments[i] else NA, row, i,
                          fgFill = LEAGUE_DIAGONAL, textDecoration = "bold")
    if (n_lines > 1) openxlsx::mergeCells(book, sheet, cols = i, rows = rows)
  }
  for (i in seq_len(nrow(league$cells))) {
    cell <- league$cells[i, ]
    row <- (cell$row - 1L) * n_lines + cell$line
    if (is.na(cell$label)) put("Not in this network", row, cell$col)
    else if (is.na(cell$bg)) put(cell$label, row, cell$col)
    else put(cell$label, row, cell$col, fgFill = cell$bg, fontColour = cell$ink)
  }
  openxlsx::setColWidths(book, sheet, cols = seq_len(n), widths = 20)
  openxlsx::setRowHeights(book, sheet, rows = seq_len(n * n_lines), heights = 34)

  row <- n * n_lines + 2L
  notes <- get_league_notes(league)
  openxlsx::writeData(book, sheet, notes, startRow = row, colNames = FALSE)
  row <- row + length(notes) + 1L
  openxlsx::writeData(book, sheet, league$legend_title, startRow = row, colNames = FALSE)
  if (palette %in% PVALUE_COLOUR_SETS) {
    legend <- data.frame(label = c(paste0(LEAGUE_SIDES[1], ", p \u2264 0.01"), "p = 1",
                                   paste0(LEAGUE_SIDES[2], ", p \u2264 0.01")),
                         bg = build_pvalue_scale(palette, 3L)$colour,
                         txt = c("#FFFFFF", "#000000", "#FFFFFF"))
  } else legend <- league$legend
  for (i in seq_len(nrow(legend))) {
    put(legend$label[i], row + i, 1L, fgFill = legend$bg[i], fontColour = legend$txt[i])
  }
  openxlsx::saveWorkbook(book, file, overwrite = TRUE)
  invisible(file)
}

# Pairs of treatments in an outcome without a rating, as "A vs B".
get_unrated_pairs <- function(outcome) {
  unlist(lapply(outcome$treatments, function(reference) {
    others <- get_unrated(outcome, reference)
    others <- others[match(others, outcome$treatments) < match(reference, outcome$treatments)]
    if (length(others)) paste(others, "vs", reference)
  }))
}
