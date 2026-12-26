#' W2I (Waking to Insomnia) Trial Data
#'
#' Arm-level data from the W2I network meta-analysis (Furukawa et al. 2024)
#' comparing CBT-I, Combination (CBT-I + pharmacotherapy), and
#' Pharmacotherapy for insomnia. Contains four binary outcomes for the nine
#' trials with long-term data.
#'
#' The published analysis of remission at post-treatment used 13 trials. Load
#' them with `load_w2i("post_treatment")`; the column `r_pt` here covers only the
#' nine trials with long-term data. The published dropout analyses left out
#' Vallieres2005, where two of the three arms had no dropouts.
#'
#' @format A data frame with one row per treatment arm and columns:
#' \describe{
#'   \item{id}{Study identifier (author + year)}
#'   \item{t}{Treatment: `"CBT-I"`, `"Combination"`, or `"Pharmacotherapy"`}
#'   \item{n}{Number of randomized participants}
#'   \item{r}{Remission at long-term follow-up (event count)}
#'   \item{n_dropout}{Dropout at long-term follow-up (event count)}
#'   \item{r_pt}{Remission at post-treatment (event count)}
#'   \item{n_dropout_pt}{Dropout at post-treatment (event count)}
#'   \item{rob}{Risk of bias: `"L"` low, `"M"` some concerns, `"H"` high}
#'   \item{indirectness}{Indirectness score (1 = no concerns)}
#' }
#'
#' @examples
#' head(w2i_trials)
#'
#' # Quick NMA for remission at long-term follow-up
#' \dontrun{
#' netmetawrap(
#'   data            = w2i_trials,
#'   studlab         = "id",
#'   treat           = "t",
#'   outcome         = "remission_lt",
#'   n               = "n",
#'   event           = "r",
#'   sm              = "OR",
#'   reference.group = "Pharmacotherapy",
#'   small.values    = "undesirable",
#'   path            = "./outputs"
#' )
#' }
#' @source Analysis data of the review, <https://github.com/ykfrkw/W2I>.
"w2i_trials"

#' Load W2I Trial Data
#'
#' Convenience function that reads a bundled W2I CSV and returns it as a
#' data frame. The default is equivalent to accessing the `w2i_trials` lazy-data
#' object but ensures the CSV is read fresh from `inst/extdata/`.
#'
#' The matching CINeMA confidence ratings for the long-term remission outcome
#' are bundled at:
#' \preformatted{system.file("extdata", "w2i_cinema.csv", package = "nmatools")}
#' Pass that path (or `read.csv()` of it) to functions accepting a `cinema`
#' argument such as [color_league()], [color_forest()], or [color_netgraph()].
#'
#' @param dataset `"long_term"` (default) for the nine trials with long-term
#'   data and all four outcomes, or `"post_treatment"` for the 13 trials in the
#'   published analysis of remission at post-treatment.
#' @return A data frame (see `?w2i_trials` for column descriptions). The
#'   post-treatment data have the columns `id`, `t`, `n` and `r_pt` only: the
#'   source has no risk-of-bias judgement for the four additional trials.
#' @export
#' @examples
#' d <- load_w2i()
#' head(d)
#'
#' d_pt <- load_w2i("post_treatment")
#' length(unique(d_pt$id))
load_w2i <- function(dataset = c("long_term", "post_treatment")) {
  dataset <- match.arg(dataset)
  file <- switch(dataset,
    long_term      = "w2i_trials.csv",
    post_treatment = "w2i_trials_post_treatment.csv"
  )
  path <- system.file("extdata", file,
                      package = "nmatools", mustWork = TRUE)
  utils::read.csv(path, stringsAsFactors = FALSE)
}

#' Build a netmeta Object from W2I Sample Data
#'
#' Convenience wrapper that loads [load_w2i()] and runs `meta::pairwise()`
#' followed by `netmeta::netmeta()` for a chosen outcome. Useful for
#' demonstrating the visualization functions on a known dataset. The
#' random-effects model uses REML for tau^2 (`method.tau = "REML"`), matching
#' [netmetawrap()] and the CINeMA GUI.
#'
#' Four outcomes are available:
#' \describe{
#'   \item{`"remission_lt"`}{Insomnia remission at long-term follow-up
#'     (OR; higher = better).}
#'   \item{`"dropout_lt"`}{Treatment dropout at long-term follow-up
#'     (OR; lower = better).}
#'   \item{`"remission_pt"`}{Insomnia remission at post-treatment
#'     (OR; higher = better).}
#'   \item{`"dropout_pt"`}{Treatment dropout at post-treatment
#'     (OR; lower = better).}
#' }
#'
#' The trials are those of the published analyses: nine for `"remission_lt"`, 13
#' for `"remission_pt"`, and eight for the two dropout outcomes, which leave out
#' Vallieres2005. The heterogeneity variance is estimated with REML, the package
#' default; the publication used DerSimonian-Laird, so estimates can differ from
#' the published ones.
#'
#' Bundled CINeMA confidence ratings cover the `"remission_lt"` outcome only.
#' Pass `system.file("extdata", "w2i_cinema.csv", package = "nmatools")` (or a
#' `read.csv()` of it) to the `cinema` argument of [color_league()],
#' [color_forest()], or [color_netgraph()].
#'
#' @param outcome One of `"remission_lt"` (default), `"dropout_lt"`,
#'   `"remission_pt"`, or `"dropout_pt"`.
#' @param reference Reference treatment (default `"Pharmacotherapy"`).
#' @return A `netmeta` object.
#' @export
#'
#' @importFrom meta pairwise
#' @importFrom netmeta netmeta
#'
#' @examples
#' \dontrun{
#' net_lt  <- build_w2i_netmeta("remission_lt")
#' net_dlt <- build_w2i_netmeta("dropout_lt")
#' net_pt  <- build_w2i_netmeta("remission_pt")
#' net_dpt <- build_w2i_netmeta("dropout_pt")
#' }
build_w2i_netmeta <- function(outcome   = c("remission_lt", "dropout_lt",
                                            "remission_pt", "dropout_pt"),
                              reference = "Pharmacotherapy") {
  outcome <- match.arg(outcome)

  d <- if (outcome == "remission_pt") load_w2i("post_treatment") else load_w2i()

  # As in the published dropout analyses: two arms of this three-arm trial have
  # no dropouts, so their contrast cannot be estimated and netmeta() stops.
  if (outcome %in% c("dropout_lt", "dropout_pt")) {
    d <- d[d$id != "Vallieres2005", ]
  }

  event_col    <- switch(outcome,
    remission_lt = "r",
    dropout_lt   = "n_dropout",
    remission_pt = "r_pt",
    dropout_pt   = "n_dropout_pt"
  )
  small_values <- switch(outcome,
    remission_lt = "undesirable",   # high OR = more remission = good
    dropout_lt   = "desirable",     # high OR = more dropout   = bad
    remission_pt = "undesirable",
    dropout_pt   = "desirable"
  )

  pw <- meta::pairwise(
    treat   = t,
    event   = d[[event_col]],
    n       = n,
    sm      = "OR",
    data    = d,
    studlab = id
  )

  # Pass the pairwise object, not only TE / seTE: netmeta() needs the events and
  # sample sizes for the within-study covariances of multi-arm trials. Without
  # them the REML tau^2 is wrong and depends on the reference treatment.
  netmeta::netmeta(
    pw,
    reference.group = reference,
    sm              = "OR",
    common          = FALSE,
    method.tau      = "REML",
    small.values    = small_values
  )
}

#' Path to the Bundled W2I CINeMA Ratings
#'
#' Returns the file path to the W2I CINeMA confidence-rating CSV bundled with
#' the package. Designed for use with [color_league()], [color_forest()],
#' [color_netgraph()], [min_context()], and [part_context()].
#'
#' These are the ratings published with the review (Furukawa et al. 2024, online appendix;
#' \doi{10.1111/pcn.13730}). They cover the long-term remission outcome only.
#'
#' @return Character file path.
#' @export
#' @examples
#' \dontrun{
#' net <- build_w2i_netmeta("remission_lt")
#' color_forest(net, cinema = w2i_cinema_path())
#' }
w2i_cinema_path <- function() {
  system.file("extdata", "w2i_cinema.csv",
              package = "nmatools", mustWork = TRUE)
}
