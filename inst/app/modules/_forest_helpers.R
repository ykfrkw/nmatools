# Purpose: Pure helpers for the Forest plot: treatment order and CINeMA colours.
# Inputs: P-scores, per-treatment confidence, the shared palette list.
# Outputs: numeric sort keys (smallest = top row) and colour vectors.
# Depends: .NMV_PALETTES (utils.R) for the colour helper.

FOREST_GOOD_CONFIDENCE <- c("High", "Moderate", "No concerns")
FOREST_TIER_OFFSET <- c(good = 0, poor = 1000, reference = 2000)
FOREST_SORT_CHOICES <- c(
  "P-score" = "pscore",
  "P-score (reversed)" = "pscore_reverse",
  "Confidence, then P-score" = "cinema_pscore",
  "Confidence, then P-score (reversed)" = "cinema_pscore_reverse",
  "Point estimate" = "estimate",
  "Alphabetic" = "alpha")

# Two confidence tiers: High + Moderate first, then Low + Very low (and any
# treatment without a rating). The reference has no rating, so it is last.
forest_confidence_tier <- function(treatment, confidence, reference) {
  if (identical(treatment, reference)) return("reference")
  rating <- confidence[treatment]
  if (length(rating) == 0 || is.na(rating)) return("poor")
  if (rating %in% FOREST_GOOD_CONFIDENCE) "good" else "poor"
}

# P-scores are always "higher = better" (netmeta already folds small.values
# into them), so the best treatment gets the smallest key and sorts to the top.
# Returns NULL for modes that are not P-score based.
forest_sort_values <- function(treatments, pscore, mode,
                               confidence = character(), reference = NULL) {
  is_reversed <- mode %in% c("pscore_reverse", "cinema_pscore_reverse")
  is_confidence_first <- mode %in% c("cinema_pscore", "cinema_pscore_reverse")
  if (!is_reversed && !is_confidence_first && !identical(mode, "pscore")) return(NULL)

  pscore_part <- if (is.null(pscore)) rep(0, length(treatments)) else unname(pscore[treatments])
  pscore_part[is.na(pscore_part)] <- 0
  if (!is_reversed) pscore_part <- -pscore_part
  if (!is_confidence_first) return(stats::setNames(pscore_part, treatments))

  tiers <- vapply(treatments, forest_confidence_tier, character(1),
                  confidence = confidence, reference = reference)
  stats::setNames(unname(FOREST_TIER_OFFSET[tiers]) + pscore_part, treatments)
}

# Colours for the CINeMA confidence squares, taken from the same pastel set as
# the Review table, league table and network legend: fill = pastel background,
# border and label = the matching dark text colour.
forest_confidence_palettes <- function(palettes = .NMV_PALETTES) {
  pastel <- palettes$pastel
  domain_to_confidence <- c("No concerns" = "High", "Some concerns" = "Low",
                            "Major concerns" = "Very low", "Not assessed" = "Not set")
  extend <- function(conf_colours) {
    c(conf_colours, stats::setNames(conf_colours[domain_to_confidence],
                                    names(domain_to_confidence)))
  }
  list(light = extend(pastel$conf), dark = extend(pastel$conf_txt))
}
