# =============================================================================
# Several outcomes: draw the Kilim and Vitruvian plots
# =============================================================================
# Purpose: turn the kept outcomes into the two figures with the package
#          functions, plus an on-screen table and a picture of the Kilim plot.
# Inputs:  outcome records (_outcomes.R), the common reference, a colour set.
# Outputs: the Kilim table (list), Shiny tags, PNG and Excel files.
# Depends: _outcomes.R, utils.R (.cairo_png), nmatools, ggplot2, shiny.

RATING_COLOUR_SETS <- c("Pastel" = "pastel", "Classic" = "classic",
                        "Colour-blind safe" = "colorblind")
PVALUE_COLOUR_SETS <- c("Green - white - red" = "GrRd", "Green - yellow - red" = "GrYlRd")
MIN_OUTCOMES <- 2L

# Outcomes of one group side by side, in the order the groups first appear
# (Vitruvian draws one arc per group).
order_by_group <- function(outcomes) {
  groups <- vapply(outcomes, `[[`, character(1), "group")
  outcomes[order(match(groups, unique(groups)))]
}

build_outcome_specs <- function(outcomes, reference, with_risk = FALSE) {
  lapply(seq_along(outcomes), function(i) {
    outcome <- outcomes[[i]]
    # Vitruvian prints the group in its own ring.
    label <- if (with_risk) outcome$name else get_outcome_label(outcome)
    as_outcome_spec(outcome, paste0("o", i), reference, label, with_risk)
  })
}

# "Name (group)" on two lines.
split_group_line <- function(title) sub(" (", "\n(", title, fixed = TRUE)

# treatment_order: names as the person arranged them; empty = the reference
# first, then alphabetic. Treatments that are not in it follow at the end.
get_treatment_order <- function(outcomes, reference, treatment_order = character()) {
  present <- unique(unlist(lapply(outcomes, `[[`, "treatments")))
  if (!length(treatment_order)) treatment_order <- reference
  c(intersect(treatment_order, present), sort(setdiff(present, treatment_order)))
}

# Missing ratings are listed on the screen, so the warnings are not repeated.
build_kilim_table <- function(outcomes, reference, palette, treatment_order = character()) {
  suppressWarnings(nmatools:::.kilim_table(
    build_outcome_specs(outcomes, reference), reference = reference, palette = palette,
    sort_by = "custom", sort_order = get_treatment_order(outcomes, reference, treatment_order)))
}

write_kilim_xlsx <- function(outcomes, reference, palette, file, treatment_order = character()) {
  suppressWarnings(suppressMessages(nmatools::kilim(
    build_outcome_specs(outcomes, reference), reference = reference, palette = palette,
    sort_by = "custom", sort_order = get_treatment_order(outcomes, reference, treatment_order),
    file = file)))
  invisible(file)
}

# Colours along the p-value scale: -1 = p 0.01 or less for the reference,
# 0 = p 1, 1 = p 0.01 or less for the treatment (the scale of the cells).
build_pvalue_scale <- function(palette, n = 101L) {
  position <- seq(-1, 1, length.out = n)
  signed_p <- ifelse(position < 0, -1, 1) * 10^(-2 * abs(position))
  data.frame(position = position,
             colour = nmatools:::pval_to_color_gradient(signed_p, palette = palette))
}
PVALUE_TICKS <- data.frame(
  position = c(-1, -log10(1 / 0.05) / 2, -0.5, 0, 0.5, log10(1 / 0.05) / 2, 1),
  label = c("\u22640.01", "0.05", "0.1", "p = 1", "0.1", "0.05", "\u22640.01"))

# Outcomes that can be shown as a risk; the others are named on the screen.
get_vitruvian_outcomes <- function(outcomes, reference) {
  Filter(function(outcome) !nzchar(get_risk_problem(outcome, reference)), outcomes)
}

write_vitruvian_png <- function(outcomes, reference, palette, file, treatment_order = character()) {
  specs <- build_outcome_specs(order_by_group(outcomes), reference, with_risk = TRUE)
  treatments <- get_treatment_order(outcomes, reference, treatment_order)
  suppressWarnings(suppressMessages(
    nmatools::vitruvian(specs, reference = reference, palette = palette,
                        treatments = treatments, reference_first = FALSE,
                        ncol = min(3L, length(treatments)),
                        file = file)))
  invisible(file)
}

build_colour_legend <- function(legend, title) {
  div(class = "outcome-legend", span(class = "outcome-legend-title", title),
      lapply(seq_len(nrow(legend)), function(i) {
        span(tags$i(style = paste0("background:", legend$bg[i])), legend$label[i])
      }))
}

PVALUE_SIDES <- c("Favours the reference", "Favours the treatment")

build_pvalue_legend <- function(palette, title, sides = PVALUE_SIDES) {
  colours <- build_pvalue_scale(palette, 41L)$colour
  place <- function(position) sprintf("left:%.1f%%", 50 + 50 * position)
  div(class = "outcome-legend",
    span(class = "outcome-legend-title", title),
    div(class = "pvalue-scale", role = "img",
        `aria-label` = "Colour gets stronger from p = 1 in the middle to p = 0.01 at both ends",
      div(class = "pvalue-bar",
          style = paste0("background:linear-gradient(to right,", paste(colours, collapse = ","), ")")),
      div(class = "pvalue-ticks", Map(function(position, label) {
        span(style = place(position), label)
      }, PVALUE_TICKS$position, PVALUE_TICKS$label)),
      div(class = "pvalue-sides", span(sides[1]), span(sides[2]))))
}

# A title that can be dragged or moved with the arrow keys (www/outcomes.js).
build_drag_handle <- function(what, name, content, class = NULL) {
  tags$button(type = "button", class = paste(c("drag-handle", class), collapse = " "),
              `data-drag` = what, title = "Drag to reorder",
              `aria-label` = paste0(name, ". Drag or use the arrow keys to move."), content)
}

build_kilim_html <- function(kilim_table, palette) {
  cells <- kilim_table$cells
  titles <- kilim_table$header
  build_cell <- function(row, k) {
    text <- cells[row, k + 1L]
    if (is.na(text)) return(tags$td(class = "is-missing", "Not in this network"))
    background <- kilim_table$bg[row, k]
    style <- if (!is.na(background)) {
      paste0("background:", background, ";color:", kilim_table$text[row, k])
    }
    tags$td(style = style, text)
  }
  tagList(
    div(class = "kilim-scroll", tabindex = "0", role = "region", `aria-label` = "Kilim plot",
      tags$table(class = "kilim-table",
        tags$thead(tags$tr(tags$th(scope = "col", titles[1]), lapply(titles[-1], function(title) {
          tags$th(scope = "col", class = "is-draggable",
                  build_drag_handle("columns", title, split_group_line(title)))
        }))),
        tags$tbody(lapply(seq_len(nrow(cells)), function(row) {
          tags$tr(tags$th(scope = "row", class = "is-draggable",
                          build_drag_handle("treatments", cells[row, 1L], cells[row, 1L])),
                  lapply(seq_len(ncol(cells) - 1L), function(k) build_cell(row, k)))
        })))),
    p(class = "outcome-note", "Drag an outcome or a treatment to reorder it in all figures."),
    if (palette %in% PVALUE_COLOUR_SETS) build_pvalue_legend(palette, kilim_table$legend_title)
    else build_colour_legend(kilim_table$legend, kilim_table$legend_title))
}

# Legend layers under the table, with the lowest y they use.
build_rating_layers <- function(legend) {
  legend$y <- -0.35 - 0.45 * seq_len(nrow(legend))
  list(bottom = min(legend$y), layers = list(
    ggplot2::geom_tile(data = legend, ggplot2::aes(x = 0.6, y = y, fill = bg), width = 0.18,
                       height = 0.32, colour = "#C9D3E0"),
    ggplot2::geom_text(data = legend, ggplot2::aes(x = 0.75, y = y, label = label), hjust = 0,
                       size = 2.8, colour = "#15233A")))
}
build_pvalue_layers <- function(palette, side_labels = PVALUE_SIDES) {
  centre <- 1.8
  half <- 1.2
  scale <- build_pvalue_scale(palette, 201L)
  scale$x <- centre + half * scale$position
  scale$y <- -0.75
  ticks <- transform(PVALUE_TICKS, x = centre + half * position, y = -1.15)
  sides <- data.frame(x = centre + c(-half, half), y = -1.55, hjust = c(0, 1),
                      label = side_labels)
  list(bottom = -1.75, layers = list(
    ggplot2::geom_tile(data = scale, ggplot2::aes(x = x, y = y, fill = colour),
                       width = 2 * half / 200 * 1.05, height = 0.35),
    ggplot2::geom_text(data = ticks, ggplot2::aes(x = x, y = y, label = label),
                       size = 2.6, colour = "#15233A"),
    ggplot2::geom_text(data = sides, ggplot2::aes(x = x, y = y, label = label, hjust = hjust),
                       size = 2.8, colour = "#15233A")))
}

write_kilim_png <- function(kilim_table, palette, file) {
  cells <- as.matrix(kilim_table$cells)
  n_row <- nrow(cells)
  n_col <- ncol(cells)
  body <- expand.grid(row = seq_len(n_row), col = seq_len(n_col))
  body$label <- cells[cbind(body$row, body$col)]
  body$label[is.na(body$label)] <- "–"
  body$fill <- cbind(NA, kilim_table$bg)[cbind(body$row, body$col)]
  body$ink <- cbind(NA, kilim_table$text)[cbind(body$row, body$col)]
  body$fill[is.na(body$fill)] <- "#FFFFFF"
  body$ink[is.na(body$ink)] <- "#15233A"
  body$face <- ifelse(body$col == 1, "bold", "plain")
  body$y <- n_row - body$row + 1

  header <- data.frame(col = seq_len(n_col), y = n_row + 1,
                       label = vapply(kilim_table$header, function(text) {
                         lines <- strsplit(split_group_line(text), "\n", fixed = TRUE)[[1]]
                         paste(unlist(lapply(lines, strwrap, width = 20)), collapse = "\n")
                       }, character(1)))
  legend <- if (palette %in% PVALUE_COLOUR_SETS) build_pvalue_layers(palette)
            else build_rating_layers(kilim_table$legend)
  plot_kilim <- ggplot2::ggplot() +
    ggplot2::geom_tile(data = body, ggplot2::aes(x = col, y = y, fill = fill),
                       colour = "#C9D3E0", width = 1, height = 1) +
    ggplot2::geom_text(data = body, ggplot2::aes(x = col, y = y, label = label, colour = ink,
                                                fontface = face), size = 3.2, lineheight = 0.95) +
    ggplot2::geom_text(data = header, ggplot2::aes(x = col, y = y, label = label),
                       colour = "#15233A", fontface = "bold", size = 3.2, lineheight = 0.95) +
    ggplot2::annotate("text", x = 0.5, y = -0.2, label = kilim_table$legend_title, hjust = 0,
                      size = 2.8, fontface = "bold", colour = "#15233A") +
    legend$layers +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_colour_identity() +
    ggplot2::coord_cartesian(xlim = c(0.45, n_col + 0.55),
                             ylim = c(legend$bottom - 0.4, n_row + 1.6), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  height_units <- n_row + 2 - legend$bottom
  .cairo_png(file, width = 480L * n_col, height = round(160 * height_units), res = 300)
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_kilim)
  invisible(file)
}

# The treatments as a list to drag: the Vitruvian plot is a picture, so its
# panels cannot be dragged themselves.
build_treatment_list <- function(treatments) {
  tags$ol(class = "drag-list", lapply(treatments, function(trt) {
    tags$li(build_drag_handle("treatments", trt, trt))
  }))
}
