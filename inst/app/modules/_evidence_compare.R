# =============================================================================
# Evidence visuals that compare several estimates on one axis
# =============================================================================
# Purpose: draw "All studies vs without high risk of bias" (Within-study bias) and
#          "Network, direct and indirect" (Incoherence) as small interval rows in
#          the style of the Imprecision and Heterogeneity charts.
# Inputs:  `ad` (network domains with $df, $net, $nsplit, $comps, $evidence_type),
#          `te` (one row of the network estimates), comparison index `i`.
# Outputs: plain lists (rows on the analysis scale plus a note) and HTML tags.
# Depends: utils.R (format_interval), _d1_sens_judge.R (judge_rob_direct_sens_v),
#          htmltools; styles in www/shell.css (.compare-*).

COMPARE_Z_95 <- 1.96

# One interval row. Estimates stay on the analysis scale (log for ratios) so the
# axis is symmetric around the null line; the text shows the reported scale.
make_compare_row <- function(label, point, lower, upper, is_ratio_scale, missing_note) {
  if (anyNA(c(point, lower, upper)) || !all(is.finite(c(point, lower, upper)))) {
    return(list(label = label, missing = missing_note))
  }
  shown <- if (is_ratio_scale) exp(c(point, lower, upper)) else c(point, lower, upper)
  list(label = label, point = point, ci = c(lower, upper),
       text = sprintf("%.2f %s", shown[1], format_interval(shown[2], shown[3])))
}

pick_column <- function(df, candidates) {
  found <- candidates[candidates %in% names(df)]
  if (length(found)) found[1] else NA_character_
}

# All studies against studies without high risk of bias, from the direct evidence.
get_rob_intervals <- function(ad, i, is_ratio_scale) {
  df <- ad$df
  te_col <- pick_column(df, c("TE", "y"))
  se_col <- pick_column(df, c("seTE", "se"))
  if (is.na(te_col) || is.na(se_col) || !all(c("t1", "t2", "rob") %in% names(df))) {
    return(list(rows = NULL, note = "Sensitivity analysis unavailable."))
  }
  t1 <- ad$comps$t1[i]
  t2 <- ad$comps$t2[i]
  direct <- df[(df$t1 == t1 & df$t2 == t2) | (df$t1 == t2 & df$t2 == t1), , drop = FALSE]
  if (nrow(direct) == 0) {
    return(list(rows = NULL, note = "No direct evidence, so there is nothing to compare."))
  }
  effects <- ifelse(direct$t1 == t1, direct[[te_col]], -direct[[te_col]])
  result <- judge_rob_direct_sens_v(as.character(direct$rob), effects, direct[[se_col]])
  n_without_high <- sum(as.character(direct$rob) != "high", na.rm = TRUE)
  bounds <- function(te, se) c(te - COMPARE_Z_95 * se, te + COMPARE_Z_95 * se)
  all_bounds <- bounds(result$te_all, result$se_all)
  low_bounds <- bounds(result$te_low, result$se_low)
  list(rows = list(
    make_compare_row(sprintf("All studies (k = %d)", nrow(direct)), result$te_all,
                     all_bounds[1], all_bounds[2], is_ratio_scale, "Not available"),
    make_compare_row(sprintf("Without high risk of bias (k = %d)", n_without_high),
                     result$te_low, low_bounds[1], low_bounds[2], is_ratio_scale,
                     if (anyNA(direct$rob)) "Not available: some studies have no risk-of-bias rating"
                     else "Not available: every study has a high risk of bias")),
    note = NULL)
}

# Network estimate with the direct and indirect parts of the node-splitting result.
get_split_intervals <- function(ad, te, i, is_ratio_scale) {
  network <- make_compare_row("Network", te$TE, te$lower, te$upper, is_ratio_scale, "Not available")
  split <- ad$nsplit
  if (is.null(split)) {
    return(list(rows = list(network), note = "Node-splitting is not available."))
  }
  t1 <- ad$comps$t1[i]
  t2 <- ad$comps$t2[i]
  position <- which(split$comparison %in% c(paste(t1, t2, sep = ":"), paste(t2, t1, sep = ":")))
  if (!length(position)) {
    return(list(rows = list(network), note = "No node-splitting result for this pair."))
  }
  position <- position[1]
  is_flipped <- split$comparison[position] == paste(t2, t1, sep = ":")
  read_part <- function(part, label, missing_note) {
    pull <- function(field) {
      value <- tryCatch(part[[field]][position], error = function(e) NA_real_)
      if (length(value)) as.numeric(value) else NA_real_
    }
    point <- pull("TE")
    lower <- pull("lower")
    upper <- pull("upper")
    if (is_flipped) {
      point <- -point
      bounds <- c(-upper, -lower)
      lower <- bounds[1]
      upper <- bounds[2]
    }
    make_compare_row(label, point, lower, upper, is_ratio_scale, missing_note)
  }
  has_direct_evidence <- ad$evidence_type[i] != "indirect"
  # Match the network estimate's model, so all three rows use the same one.
  is_common <- identical(ad$model_type, "common")
  direct <- if (is_common) split$direct.common else split$direct.random
  indirect <- if (is_common) split$indirect.common else split$indirect.random
  list(rows = list(
    network,
    read_part(direct, "Direct",
              if (has_direct_evidence) "Not available" else "No direct evidence"),
    read_part(indirect, "Indirect", "No indirect evidence")),
    note = NULL)
}

# Position on the shared axis, 4 to 96 per cent, with the null line at 0.
map_compare <- function(rows) {
  values <- unlist(lapply(rows, function(row) c(row$point, row$ci)))
  if (!length(values)) return(NULL)
  limits <- range(c(values, 0))
  if (diff(limits) <= 0) limits <- limits + c(-1, 1)
  position <- function(x) 4 + 92 * (x - limits[1]) / diff(limits)
  list(position = position, null = position(0))
}

build_compare_row <- function(row, axis) {
  label <- span(class = "compare-label", row$label)
  if (!is.null(row$missing)) {
    return(div(class = "interval-row compare-row", label,
               span(class = "compare-missing", row$missing)))
  }
  left <- axis$position(row$ci[1])
  div(class = "interval-row compare-row", label,
    div(class = "interval-track",
      div(class = "compare-null", style = sprintf("left:%f%%", axis$null)),
      div(class = "interval-line",
          style = sprintf("left:%f%%;width:%f%%", left, axis$position(row$ci[2]) - left)),
      div(class = "interval-point", style = sprintf("left:%f%%", axis$position(row$point)))))
}

# `show_text` adds the numbers under the chart (right panel); the table already
# carries them in another column.
build_compare_chart <- function(compare, show_text = FALSE) {
  if (is.null(compare)) return(NULL)
  note <- if (!is.null(compare$note)) p(class = "compare-note", compare$note)
  if (is.null(compare$rows)) return(note)
  axis <- map_compare(Filter(function(row) is.null(row$missing), compare$rows))
  if (is.null(axis)) {
    axis <- list(position = function(x) 50, null = 50)
  }
  tagList(
    div(class = "interval-chart compare-chart", 'aria-hidden' = "true",
        lapply(compare$rows, build_compare_row, axis = axis)),
    note,
    if (show_text) lapply(compare$rows, function(row) {
      p(class = "compare-note", row$label, ": ", if (is.null(row$missing)) row$text else row$missing)
    }))
}
