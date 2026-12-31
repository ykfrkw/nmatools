# =============================================================================
# zero_cells.R - multi-arm studies in which two arms have no events
# =============================================================================
# Purpose: keep a multi-arm study complete when some of its contrasts cannot be
#          estimated on a ratio scale because both arms have no events (or, for
#          odds ratios, only events). netmeta refuses a three-arm study with two
#          contrasts.
# Inputs:  arm-level rows (studlab, treatment, n, event), or meta::pairwise() output.
# Outputs: pairwise data and netmetabin() arguments in which such studies are complete.
# Depends: meta, .df_pw_to_arms() (rare_nma.R).
#
# The other contrasts of the study already carry the continuity correction, so
# the empty one gets it too. Studies in which no contrast can be estimated stay
# out, as before. The global meta setting `allstudies = TRUE` keeps them in; it is
# respected. The app has the same rule in inst/app/modules/_zero_cells.R.
# =============================================================================

EFFECT_COLUMNS <- c("TE", "seTE", "incr1", "incr2")

# meta::pairwise() for binary arms, with the empty contrasts filled in studies
# that have at least one estimable contrast.
.make_binary_pairwise <- function(arms, sm) {
  build <- function(use_all_studies) {
    meta::pairwise(
      data       = arms,
      studlab    = studlab,
      treat      = treatment,
      n          = n,
      event      = event,
      sm         = sm,
      common     = FALSE,
      random     = TRUE,
      allstudies = use_all_studies
    )
  }
  contrasts <- build(meta::gs("allstudies"))
  is_empty  <- is.na(contrasts$TE) | is.na(contrasts$seTE)
  is_filled <- is_empty & contrasts$studlab %in% contrasts$studlab[!is_empty]
  if (any(is_filled)) {
    corrected <- as.data.frame(build(TRUE))
    for (column in EFFECT_COLUMNS) {
      contrasts[[column]][is_filled] <- corrected[[column]][is_filled]
    }
  }
  contrasts
}

# netmetabin(method = "Inverse") computes the contrasts again from the events,
# so it needs `allstudies = TRUE` for these studies. That would also let studies
# without any information in, so they are removed here.
.complete_multiarm_studies <- function(df_pw, args) {
  measure <- toupper(args$sm %||% "OR")
  is_unchanged <- !(measure %in% c("OR", "RR")) || !is.null(args$allstudies) ||
    isTRUE(meta::gs("allstudies"))
  if (is_unchanged) return(list(df_pw = df_pw, args = args))

  arms <- .df_pw_to_arms(df_pw)
  by_study <- split(arms, arms$studlab)
  # Arms in which everybody had the event give an estimable risk ratio.
  is_or <- measure == "OR"
  is_uninformative <- vapply(by_study, function(study) {
    all(study$event == 0) || (is_or && all(study$event == study$n))
  }, logical(1L))
  has_empty_contrast <- vapply(by_study, function(study) {
    sum(study$event == 0) > 1L || (is_or && sum(study$event == study$n) > 1L)
  }, logical(1L))
  if (!any(has_empty_contrast & !is_uninformative)) {
    return(list(df_pw = df_pw, args = args))
  }

  uninformative_studies <- names(by_study)[is_uninformative]
  args$allstudies <- TRUE
  list(
    df_pw = df_pw[!(as.character(df_pw$studlab) %in% uninformative_studies), , drop = FALSE],
    args  = args
  )
}
