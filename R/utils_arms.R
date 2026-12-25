# utils_arms.R - Arm-level view of the data behind a netmeta object
# Not exported.
#
# netmeta stores one row per pairwise comparison, so a trial with k arms has
# k(k-1)/2 rows and every arm appears k-1 times.  Anything that counts
# participants or events per treatment must go through nma_arm_table().

# ---------------------------------------------------------------------------
# .nma_included_pairs()
# ---------------------------------------------------------------------------

#' Pairwise rows that were part of the network meta-analysis
#'
#' Reads \code{x$data}, standardises the column names, and drops every
#' comparison that is not in the model: studies left out with \code{subset =},
#' and comparisons netmeta excluded itself (missing or zero \code{seTE},
#' studies without events in \code{netmetabin()}).
#'
#' @param x A \code{netmeta} object.
#' @return A data frame with columns \code{studlab}, \code{treat1},
#'   \code{treat2}, \code{n1}, \code{n2}, \code{event1}, \code{event2},
#'   \code{seTE} (\code{NA} where not available), or \code{NULL} when
#'   \code{x$data} is missing or has no treatment columns.
#' @noRd
.nma_included_pairs <- function(x) {
  d <- tryCatch(x$data, error = function(e) NULL)
  if (is.null(d) || nrow(d) == 0L) return(NULL)
  d <- as.data.frame(d)

  # Treatment, n and event columns must come from the same family: netmeta
  # may swap the two arms in its own dotted columns.
  has <- function(prefix, vars) all(paste0(prefix, vars) %in% names(d))
  trt <- c("treat1", "treat2")
  n   <- c("n1", "n2")
  ev  <- c("event1", "event2")
  prefix <- if (has(".", c(trt, n, ev))) "." else
    if (has("", c(trt, n, ev)))          ""  else
    if (has(".", c(trt, n)))             "." else
    if (has("", c(trt, n)))              ""  else
    if (has(".", trt))                   "." else
    if (has("", trt))                    ""  else return(NULL)

  get_col <- function(name, default = NA_real_) {
    if (name %in% names(d)) d[[name]] else rep(default, nrow(d))
  }
  study <- if (".studlab" %in% names(d)) d$.studlab else
    if ("studlab" %in% names(d))         d$studlab  else seq_len(nrow(d))

  out <- data.frame(
    studlab = as.character(study),
    treat1  = as.character(d[[paste0(prefix, "treat1")]]),
    treat2  = as.character(d[[paste0(prefix, "treat2")]]),
    n1      = as.numeric(get_col(paste0(prefix, "n1"))),
    n2      = as.numeric(get_col(paste0(prefix, "n2"))),
    event1  = as.numeric(get_col(paste0(prefix, "event1"))),
    event2  = as.numeric(get_col(paste0(prefix, "event2"))),
    seTE    = as.numeric(if (".seTE" %in% names(d)) d$.seTE else
      get_col("seTE")),
    stringsAsFactors = FALSE
  )

  keep <- rep(TRUE, nrow(out))
  if (".subset" %in% names(d)) keep <- keep & d$.subset %in% TRUE
  if (".excl"   %in% names(d)) keep <- keep & !d$.excl  %in% TRUE
  if (".drop"   %in% names(d)) keep <- keep & !d$.drop  %in% TRUE

  # x$studlab / x$treat1 / x$treat2 hold the comparisons in the model.
  pair_key <- function(s, t1, t2) {
    t1 <- as.character(t1)
    t2 <- as.character(t2)
    paste(s, ifelse(t1 < t2, t1, t2), ifelse(t1 < t2, t2, t1), sep = "\r")
  }
  if (length(x$studlab) > 0L && length(x$treat1) == length(x$studlab)) {
    keep <- keep & pair_key(out$studlab, out$treat1, out$treat2) %in%
      pair_key(x$studlab, x$treat1, x$treat2)
  }

  out <- out[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# ---------------------------------------------------------------------------
# nma_arm_table()
# ---------------------------------------------------------------------------

#' One row per study arm of a network meta-analysis
#'
#' Each arm is counted once, however many comparisons its trial contributes,
#' and only studies in the model are included.  Use this for every count of
#' participants or events per treatment.
#'
#' @param x A \code{netmeta} object.
#' @return A data frame with one row per study x treatment and columns
#'   \code{studlab}, \code{treat}, \code{n}, \code{event} (\code{NA} where not
#'   available), or \code{NULL} when the object holds no study data.
#' @noRd
nma_arm_table <- function(x) {
  p <- .nma_included_pairs(x)
  if (is.null(p)) return(NULL)

  arms <- data.frame(
    studlab = c(p$studlab, p$studlab),
    treat   = c(p$treat1,  p$treat2),
    n       = c(p$n1,      p$n2),
    event   = c(p$event1,  p$event2),
    stringsAsFactors = FALSE
  )
  # Prefer the row with the most information when an arm is repeated.
  arms <- arms[order(is.na(arms$n) + is.na(arms$event)), , drop = FALSE]
  arms <- arms[!duplicated(arms[c("studlab", "treat")]), , drop = FALSE]
  arms <- arms[order(arms$studlab, arms$treat), , drop = FALSE]
  rownames(arms) <- NULL
  arms
}

#' Participants randomised to each treatment
#'
#' @param x A \code{netmeta} object.
#' @param treatments Treatment names, in the order wanted.
#' @return Named numeric vector; \code{NA} for treatments without any known
#'   sample size.
#' @noRd
.nma_n_per_treatment <- function(x, treatments = x$trts) {
  arms <- nma_arm_table(x)
  vapply(treatments, function(trt) {
    n <- arms$n[arms$treat == trt]
    if (all(is.na(n))) NA_real_ else sum(n, na.rm = TRUE)
  }, numeric(1L))
}

#' Quality tier from the number of participants
#'
#' @param n Numeric vector of participant counts.
#' @param n_thresholds Sorted numeric vector \code{c(low, high)}.
#' @return Character vector: \code{"Low"}, \code{"Moderate"}, \code{"High"} or
#'   \code{NA}.
#' @noRd
.n_quality_tier <- function(n, n_thresholds) {
  c("Low", "Moderate", "High")[findInterval(n, n_thresholds) + 1L]
}

#' Row labels for the quality tiers
#'
#' @param n_thresholds Sorted numeric vector \code{c(low, high)}, or
#'   \code{NULL} when unknown.
#' @return Character vector of length 3, highest tier first.
#' @noRd
.n_quality_labels <- function(n_thresholds) {
  if (is.null(n_thresholds)) return(c("High", "Moderate", "Low"))
  lo <- format(n_thresholds[1L], scientific = FALSE)
  hi <- format(n_thresholds[2L], scientific = FALSE)
  c(paste0("n \u2267 ", hi),
    paste0(lo, " \u2266 n < ", hi),
    paste0("n < ", lo))
}
