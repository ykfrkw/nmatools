# =============================================================================
# _zero_cells.R - contrasts of multi-arm studies in which two arms have no events
# =============================================================================
# Purpose: keep a multi-arm study complete when one of its contrasts cannot be
#          estimated because neither arm has an event (or every participant has one).
# Inputs:  arm-level rows (studlab, treat, n, event) and a ratio or difference measure.
# Outputs: the contrasts of meta::pairwise(), and the note shown on the data screen.
# Depends: meta.
#
# pairwise() leaves such a contrast empty, and netmeta() refuses a three-arm
# study with two contrasts. The other contrasts of the study already carry the
# continuity correction, so the empty one gets the same correction. Studies in
# which no contrast can be estimated stay empty: they hold no information on a
# relative effect, and netmeta() leaves them out.
# =============================================================================

EFFECT_COLUMNS <- c("TE", "seTE", "incr1", "incr2")

make_binary_contrasts <- function(arms, sm) {
  build <- function(use_all_studies) {
    as.data.frame(pairwise(treat = treat, event = event, n = n, studlab = studlab,
                           data = arms, sm = sm, allstudies = use_all_studies))
  }
  contrasts <- build(meta::gs("allstudies"))
  is_empty <- is.na(contrasts$TE) | is.na(contrasts$seTE)
  has_estimate <- contrasts$studlab %in% contrasts$studlab[!is_empty]
  is_filled <- is_empty & has_estimate
  if (any(is_filled)) {
    contrasts[is_filled, EFFECT_COLUMNS] <- build(TRUE)[is_filled, EFFECT_COLUMNS]
  }
  list(data = contrasts, corrected_studies = unique(contrasts$studlab[is_filled]))
}

describe_corrected_studies <- function(studies) {
  if (!length(studies)) return(NULL)
  paste0("No events in two or more arms (or events in all participants): ",
         paste(studies, collapse = ", "),
         ". The comparison of these arms uses a continuity correction of 0.5.")
}
