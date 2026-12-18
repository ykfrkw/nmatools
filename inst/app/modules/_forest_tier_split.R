# Purpose: Show the High/Moderate versus Low/Very low split as headed groups in the Forest plot.
# Inputs: treatments in plotted order, per-treatment confidence, reference, sort mode.
# Outputs: a group label per plotted row (NULL = no split), and a draw helper that
#          makes netmeta's forest print those labels as group headings with a gap.
# Depends: _forest_helpers.R (tiers, sort modes), meta and netmeta (drawing only).

FOREST_TIER_LABELS <- c(good = "High or moderate confidence",
                        poor = "Low or very low confidence",
                        reference = "Reference treatment")
FOREST_CONFIDENCE_FIRST_MODES <- c("cinema_pscore", "cinema_pscore_reverse")

# One heading per plotted row, in plotted order. NULL unless the user chose a
# confidence-first order and both confidence tiers are present.
forest_tier_groups <- function(treatments_in_order, confidence, reference, mode) {
  if (!mode %in% FOREST_CONFIDENCE_FIRST_MODES || length(treatments_in_order) == 0) return(NULL)
  tiers <- vapply(treatments_in_order, forest_confidence_tier, character(1),
                  confidence = confidence, reference = reference)
  if (!all(c("good", "poor") %in% tiers)) return(NULL)
  unname(FOREST_TIER_LABELS[tiers])
}

# The group headings are handed to the drawing method through this environment
# because forest.netmeta() builds its meta object internally.
.forest_tier_state <- new.env(parent = emptyenv())
.forest_tier_state$groups <- NULL
.forest_tier_state$net <- NULL
.forest_tier_state$is_registered <- FALSE
.forest_tier_state$did_group <- FALSE  # set when the grouped path drew; tests read it

# meta draws subgroups as a bold heading, the rows, then a blank line, which is
# the visual split we want. Rows are already tier-ordered, so grouping keeps the
# row order and the per-row colour vectors stay aligned.
forest_metagen_with_tiers <- function(x, ...) {
  groups <- .forest_tier_state$groups
  if (is.null(groups) || length(groups) != length(x$TE)) return(NextMethod())
  grouped <- tryCatch(
    suppressWarnings(meta::metagen(
      x$TE, x$seTE, sm = x$sm, studlab = x$studlab, backtransf = x$backtransf,
      method.tau = "DL", method.tau.ci = "", warn = FALSE,
      subgroup = factor(groups, levels = unique(groups)))),
    error = function(e) NULL)
  if (is.null(grouped)) return(NextMethod())
  grouped$.text.details.methods <- x$.text.details.methods
  if (!is.null(.forest_tier_state$net)) {
    grouped <- tryCatch(getFromNamespace("setHet", "netmeta")(grouped, .forest_tier_state$net),
                        error = function(e) grouped)
  }
  forest_args <- list(...)
  forest_args$subgroup.hetstat <- FALSE
  .forest_tier_state$did_group <- TRUE
  do.call(getFromNamespace("forest.meta", "meta"), c(list(grouped), forest_args))
}

forest_tier_register_method <- function() {
  if (isTRUE(.forest_tier_state$is_registered)) return(invisible(TRUE))
  registerS3method("forest", "metagen", forest_metagen_with_tiers,
                   envir = asNamespace("meta"))
  .forest_tier_state$is_registered <- TRUE
  invisible(TRUE)
}

# Runs `draw_forest()` with the headings active, and always clears them again so
# later plain forests are unaffected.
forest_with_tier_groups <- function(groups, net, draw_forest) {
  if (is.null(groups)) return(draw_forest())
  forest_tier_register_method()
  .forest_tier_state$groups <- groups
  .forest_tier_state$net <- net
  on.exit({ .forest_tier_state$groups <- NULL; .forest_tier_state$net <- NULL })
  draw_forest()
}
