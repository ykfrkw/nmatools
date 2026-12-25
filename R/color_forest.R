#' Forest plot with CI squares coloured by CINeMA confidence rating
#'
#' Wrapper around \code{\link[netmeta]{forest.netmeta}()} that colours each
#' treatment's CI square according to its CINeMA confidence rating versus the
#' reference treatment.  All other arguments are forwarded verbatim to
#' \code{netmeta::forest()}.
#'
#' @param x A \code{netmeta} object.
#' @param cinema Path to a CINeMA report CSV file, or a data frame with at
#'   least two columns: \code{"Comparison"} (e.g. \code{"CBT-I:Placebo"}) and
#'   \code{"Confidence rating"} (e.g. \code{"Moderate"}).
#' @param reference.group Reference treatment used both for CINeMA look-up
#'   and as the \code{reference.group} argument of \code{forest()}.
#'   Defaults to \code{x$reference.group}.
#' @param palette Named list of colour pairs (see \code{\link{cinema_palette}()}).
#'   Each entry must have a \code{$bg} element used as the CI square colour.
#'   If \code{NULL} (default), \code{palette_type} selects a built-in palette.
#' @param palette_type One of \code{"pastel"} (default), \code{"classic"}, or
#'   \code{"colorblind"}. Ignored when \code{palette} is supplied.
#' @param col_no_cinema Fallback colour for treatments with no CINeMA rating
#'   (default \code{"grey80"}).
#' @param ... Additional arguments passed verbatim to
#'   \code{\link[netmeta]{forest.netmeta}()}.  User-supplied values always
#'   take priority; e.g. passing \code{col.square} explicitly overrides the
#'   CINeMA-derived colours.
#'
#' @details
#' Colours are matched to the rows by treatment name, in the order in which
#' \code{forest.netmeta()} draws them. This holds for \code{sortvar} (give
#' names such as \code{"-Pscore"} in quotes) and for networks fitted with
#' \code{netmeta(seq = )}. To find that order the plot is drawn once on a null
#' device. A vector you supply yourself, e.g. \code{col.square}, is used as is
#' and must be in the plotted order.
#'
#' The function sets three arguments derived from CINeMA ratings (unless
#' already provided by the user):
#' \describe{
#'   \item{\code{col.square}}{Fill colour of the CI square for each treatment.}
#'   \item{\code{col.square.lines}}{Border colour of the CI square.}
#'   \item{\code{col.study}}{Label colour of the treatment name on the left.}
#' }
#'
#' @return Invisibly returns the value returned by \code{netmeta::forest()}.
#' @export
#'
#' @importFrom meta forest
#'
#' @examples
#' \dontrun{
#' net <- build_w2i_netmeta("remission_lt")
#' w2i <- load_w2i()
#' color_forest(net, cinema = w2i$cinema$remission_lt)
#' }
color_forest <- function(x,
                         cinema,
                         reference.group = x$reference.group,
                         palette         = NULL,
                         palette_type    = c("pastel", "classic", "colorblind"),
                         col_no_cinema   = "grey80",
                         ...) {

  # ---- 1. Resolve palette ----
  if (is.null(palette)) {
    palette_type <- match.arg(palette_type)
    palette <- cinema_palette(palette_type)
  }

  # ---- 2. Parse CINeMA data ----
  cinema_df <- parse_cinema(cinema)

  # ---- 3. Build per-row colour vector ----
  # Rows are matched by treatment name in the order forest.netmeta() draws
  # them, which depends on sortvar and on netmeta(seq = ).
  ref  <- reference.group
  dots <- list(...)
  # SUCRA is simulated anew in every call; fix the order once.
  if (is.character(dots$sortvar) && length(dots$sortvar) == 1L &&
      tolower(dots$sortvar) %in% c("sucra", "-sucra")) {
    all_rows <- .forest_rows(
      x, ref, utils::modifyList(dots, list(drop.reference.group = FALSE)))
    dots$sortvar <- all_rows$treat[seq_along(x$trts)]
  }
  rows <- .forest_rows(x, ref, dots)

  col_sq <- vapply(seq_len(nrow(rows)), function(i) {
    rating <- get_cinema_rating(rows$treat[i], rows$reference[i], cinema_df)
    entry  <- cinema_to_color(rating, palette)
    if (is.null(entry)) col_no_cinema else entry$bg
  }, character(1L))

  # ---- 4. Merge with user-supplied arguments (user wins) ----
  if (!"col.square"       %in% names(dots)) dots$col.square       <- col_sq
  if (!"col.square.lines" %in% names(dots)) dots$col.square.lines <- col_sq
  if (!"col.study"        %in% names(dots)) dots$col.study        <- col_sq

  # ---- 5. Dispatch to forest.netmeta() ----
  call_args <- c(list(x = x, reference.group = ref), dots)
  invisible(do.call(meta::forest, call_args))
}


# ---------------------------------------------------------------------------
# Internal helper
# ---------------------------------------------------------------------------

#' Rows of forest.netmeta() in the order they are drawn
#'
#' \code{forest.netmeta()} returns its plotted data, so the call is made once on
#' a null device instead of repeating its sorting rules here.
#'
#' @param x A \code{netmeta} object.
#' @param ref Reference treatment(s).
#' @param dots Named list of further arguments for \code{forest()}.
#' @return A data frame with columns \code{treat} and \code{reference}, one row
#'   per plotted row.
#' @noRd
.forest_rows <- function(x, ref, dots) {
  prev_dev <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  null_dev <- grDevices::dev.cur()
  on.exit({
    if (null_dev %in% grDevices::dev.list()) grDevices::dev.off(null_dev)
    if (prev_dev %in% grDevices::dev.list()) grDevices::dev.set(prev_dev)
  }, add = TRUE)

  dots$file <- NULL
  res <- suppressWarnings(
    do.call(meta::forest, c(list(x = x, reference.group = ref), dots))
  )
  # Default row order, for netmeta versions that do not return the data
  if (is.null(res$treat)) {
    trts <- if (!is.null(x$seq)) x$seq else x$trts
    return(data.frame(treat = setdiff(trts, ref), reference = ref[1L]))
  }
  data.frame(
    treat     = as.character(res$treat),
    reference = rep(ref, each = nrow(res) / length(ref)),
    stringsAsFactors = FALSE
  )
}
