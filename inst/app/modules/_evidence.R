get_shares <- function(sc, column) {
  group <- sc[[column]]
  if (!length(group) || all(is.na(group))) return(rep(NA_real_, 3))
  vapply(c("low", "some concerns", "high"), function(x) {
    100 * sum(sc$study_contrib[group %in% x], na.rm = TRUE)
  }, numeric(1))
}

# Contribution shares of one comparison; `shares` is built once per fit by
# build_share_calculator(), so a judgement change does not redo them.
build_share_calculator <- function(ad) {
  cm <- get_contrib_matrix(ad$contrib, ad$model_type)
  studies <- build_study_iv_table(ad$df)
  cache_comparisons(function(i) {
    sc <- if (!is.null(cm)) study_contrib_per_target(studies, cm, ad$comps$t1[i], ad$comps$t2[i])
    list(rob = get_shares(sc, "rob"), indir = get_shares(sc, "indirectness"))
  })
}

get_evidence <- function(ad, cr, rr, delta, sm, i, shares) {
  t1 <- ad$comps$t1[i]
  t2 <- ad$comps$t2[i]
  rob <- shares(i)$rob
  indir <- shares(i)$indir
  row <- cr$merged[i, ]
  keys <- c(row$comparison, paste(t2, "vs", t1))
  rb <- if (!is.null(rr)) rr[match(TRUE, rr$comparison %in% keys), , drop = FALSE]
  biased <- if (length(rb$pct_biased_fav_t1)) {
    rb$pct_biased_fav_t1 + rb$pct_biased_fav_t2
  } else NA_real_
  ratio <- sm %in% c("OR", "RR")
  threshold <- if (ratio) log(delta) else delta
  te <- cr$te_df[i, ]
  crossings <- count_zone_crossings(te$lower, te$upper, threshold)
  net <- ad$net
  extra <- NA_real_
  pi_bounds <- NULL
  prediction <- "Not available"
  if (is.matrix(net$lower.predict) && is.matrix(net$upper.predict)) {
    lo <- net$lower.predict[t1, t2]
    hi <- net$upper.predict[t1, t2]
    if (!anyNA(c(lo, hi))) {
      extra <- max(0, count_zone_crossings(lo, hi, threshold) - crossings)
      pi_bounds <- c(lo, hi)
      bounds <- if (ratio) exp(c(lo, hi)) else c(lo, hi)
      prediction <- format_interval(bounds[1], bounds[2])
    }
  }
  is_ratio_scale <- toupper(sm %||% "") %in% c("OR", "RR", "HR")
  levels <- match(row$suggested_confidence, get_choices(7)) - 1L
  list(
    auto = vapply(1:7, function(d) get_automatic(ad, cr$merged, d)[i], character(1)),
    text = c(explain_judgement(1, rob[3]), explain_judgement(2, biased = biased),
             explain_judgement(3, indir[3]), explain_judgement(4, crossings = crossings),
             explain_judgement(5, crossings = crossings, extra = extra,
                               common = ad$model_type == "common"),
             explain_judgement(6, path = ad$d6$d6_path[i], p = ad$d6$d6_p[i]),
             explain_judgement(7, levels = levels)),
    rob = rob, indir = indir, rb = rb,
    rob_compare = get_rob_intervals(ad, i, is_ratio_scale),
    split_compare = get_split_intervals(ad, te, i, is_ratio_scale), prediction = prediction,
    point = te$TE, ci = c(te$lower, te$upper), pi_bounds = pi_bounds, threshold = threshold,
    incoherence = if (is.na(ad$d6$d6_p[i])) "Not available" else
      sprintf("%s: p = %.3g", ad$d6$d6_path[i], ad$d6$d6_p[i]),
    estimate = format_te_ci(te$TE, te$lower, te$upper, sm),
    bounds = if (ratio) sort(c(1 / delta, delta)) else c(-delta, delta)
  )
}

build_shares <- function(shares) {
  if (anyNA(shares)) return(p("Contributions unavailable."))
  tagList(
    div(class = "shares", lapply(1:3, function(j) {
      div(style = sprintf("%s;width:%f%%", get_rating_style(get_choices(1)[j]), shares[j]))
    })),
    p(paste(sprintf("%s %.1f%%", c("Low", "Some", "High"), shares), collapse = " · "))
  )
}

# Each reactive calculator owns its cache, so a new fit or rule invalidates both.
cache_comparisons <- function(calculate) {
  cache <- new.env(parent = emptyenv())
  function(i) {
    key <- as.character(i)
    if (!exists(key, cache, inherits = FALSE)) cache[[key]] <- calculate(i)
    cache[[key]]
  }
}

map_interval <- function(point, ci, threshold, prediction = NULL) {
  if (!all(is.finite(c(point, ci, threshold))) || threshold <= 0) return(NULL)
  if (!all(is.finite(prediction))) prediction <- NULL
  cuts <- c(-threshold, threshold)
  limits <- range(point, ci, cuts, prediction)
  position <- function(x) 4 + 92 * (x - limits[1]) / diff(limits)
  map_line <- function(x) {
    list(left = position(x[1]), width = diff(position(x)),
         zones = which(x[1] < c(cuts, Inf) & x[2] > c(-Inf, cuts)))
  }
  list(point = position(point), cuts = position(cuts), ci = map_line(ci),
       prediction = if (length(prediction)) map_line(prediction))
}

build_interval_chart <- function(e, predict) {
  plot <- map_interval(e$point, e$ci, e$threshold, if (predict) e$pi_bounds)
  if (is.null(plot)) return(NULL)
  draw_line <- function(label, line, point = NULL) {
    edges <- c(0, plot$cuts, 100)
    div(class = "interval-row", span(label),
      div(class = "interval-track",
        lapply(1:3, function(i) {
          div(class = if (i %in% line$zones) "zone crossed" else "zone",
              style = sprintf("left:%f%%;width:%f%%", edges[i], diff(edges)[i]))
        }),
        div(class = "interval-line",
            style = sprintf("left:%f%%;width:%f%%", line$left, line$width)),
        if (!is.null(point))
          div(class = "interval-point", style = sprintf("left:%f%%", point))
      )
    )
  }
  div(class = "interval-chart", 'aria-hidden' = "true",
    draw_line("CI", plot$ci, plot$point),
    if (!is.null(plot$prediction)) draw_line("PI", plot$prediction))
}

build_interval <- function(e, predict) {
  tagList(
    h3("Estimate and 95% CI"), p(e$estimate),
    if (predict) tagList(h3("95% prediction interval"), p(e$prediction)),
    build_interval_chart(e, predict),
    h3("Clinical thresholds"), p(paste(signif(e$bounds, 3), collapse = ", "))
  )
}

build_evidence <- function(e, d, row, extra, algorithm) {
  rb <- e$rb
  switch(d,
    tagList(h3("Contribution by risk of bias"), build_shares(e$rob),
            h3("Without high-risk studies"), build_compare_chart(e$rob_compare), extra),
    if (is.null(rb) || is.na(rb$comparison)) p("ROB-MEN unavailable.") else
      tagList(h3("ROB-MEN"), p(rb$comparison), h3("Biased contributions"),
              p(sprintf("%.1f%% vs %.1f%%", rb$pct_biased_fav_t1, rb$pct_biased_fav_t2)),
              p(rb$contribution_eval), h3("Small-study effects"), p(rb$sse_eval),
              p(rb$nmr_effect), h3("Final rating"), p(rb$robmen_rating)),
    tagList(h3("Contribution by indirectness"), build_shares(e$indir)),
    build_interval(e, FALSE),
    build_interval(e, TRUE),
    tagList(h3("Incoherence test"), build_compare_chart(e$split_compare), extra),
    tagList(h3("Confidence calculation"),
      if (algorithm == "standard")
        p("Count 1 level for some concerns and 2 for major concerns.",
          "For imprecision, heterogeneity and incoherence count only the largest downgrade.")
      else p("Count one third for some concerns and one level for major concerns."),
      lapply(1:6, function(j) p(review_names[j], "·", row[[review_cols[j]]])))
  )
}
