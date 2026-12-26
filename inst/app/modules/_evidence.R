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
  studies <- build_study_iv_table(ad$df, ad$net, ad$model_type)
  cache_comparisons(function(i) {
    sc <- if (!is.null(cm)) study_contrib_per_target(studies, cm, ad$comps$t1[i], ad$comps$t2[i])
    read <- function(column) {
      shares <- get_shares(sc, column)
      unrated <- 100 * get_unrated_share(sc, column)
      if (isTRUE(unrated > 0)) shares[is.na(shares)] <- 0
      list(shares = shares, unrated = unrated)
    }
    rob <- read("rob")
    indir <- read("indirectness")
    list(rob = rob$shares, unrated = rob$unrated, indir = indir$shares, indir_unrated = indir$unrated)
  })
}

get_evidence <- function(ad, cr, rr, delta, sm, i, shares) {
  t1 <- ad$comps$t1[i]
  t2 <- ad$comps$t2[i]
  rob <- shares(i)$rob
  unrated <- shares(i)$unrated
  indir_unrated <- shares(i)$indir_unrated
  indir <- shares(i)$indir
  row <- cr$merged[i, ]
  keys <- c(row$comparison, paste(t2, "vs", t1))
  rb <- if (!is.null(rr)) rr[match(TRUE, rr$comparison %in% keys), , drop = FALSE]
  biased <- if (length(rb$pct_biased_fav_t1)) {
    rb$pct_biased_fav_t1 + rb$pct_biased_fav_t2
  } else NA_real_
  ratio <- sm %in% c("OR", "RR")
  threshold <- abs(if (ratio) log(delta) else delta)
  te <- cr$te_df[i, ]
  crossings <- count_ci_crossings(te$TE, te$lower, te$upper, threshold)
  net <- ad$net
  extra <- NA_real_
  pi_bounds <- NULL
  prediction <- "Not available"
  if (is.matrix(net$lower.predict) && is.matrix(net$upper.predict)) {
    lo <- net$lower.predict[t1, t2]
    hi <- net$upper.predict[t1, t2]
    if (!anyNA(c(lo, hi))) {
      extra <- max(0, count_prediction_crossings(te$TE, te$lower, te$upper, lo, hi, threshold) -
                        crossings)
      pi_bounds <- c(lo, hi)
      bounds <- if (ratio) exp(c(lo, hi)) else c(lo, hi)
      prediction <- format_interval(bounds[1], bounds[2])
    }
  }
  is_ratio_scale <- toupper(sm %||% "") %in% c("OR", "RR", "HR")
  levels <- match(row$suggested_confidence, get_choices(7)) - 1L
  list(
    auto = vapply(1:7, function(d) get_automatic(ad, cr$merged, d)[i], character(1)),
    text = c(explain_judgement(1, rob[3], unrated = unrated,
                               is_open = ad$d1$domain1[i] == "Not assessed"), explain_judgement(2, biased = biased),
             explain_judgement(3, indir[3], unrated = indir_unrated,
                               is_open = ad$d3$domain3[i] == "Not assessed"), explain_judgement(4, crossings = crossings),
             explain_judgement(5, crossings = crossings, extra = extra,
                               common = ad$model_type == "common"),
             explain_judgement(6, path = ad$d6$d6_path[i], p = ad$d6$d6_p[i]),
             explain_judgement(7, levels = levels)),
    rob = rob, unrated = unrated, indir = indir, indir_unrated = indir_unrated, rb = rb,
    rob_compare = get_rob_intervals(ad, i, is_ratio_scale),
    split_compare = get_split_intervals(ad, te, i, is_ratio_scale), prediction = prediction,
    point = te$TE, ci = c(te$lower, te$upper), pi_bounds = pi_bounds, threshold = threshold,
    incoherence = if (is.na(ad$d6$d6_p[i])) "Not available" else
      sprintf("%s: p = %.3g", ad$d6$d6_path[i], ad$d6$d6_p[i]),
    estimate = format_te_ci(te$TE, te$lower, te$upper, sm),
    bounds = if (ratio) sort(c(1 / delta, delta)) else c(-threshold, threshold)
  )
}

# `unrated`: per cent contributed by studies without a rating, drawn as a grey part.
build_shares <- function(shares, unrated = 0) {
  if (anyNA(shares)) return(p("Contributions unavailable."))
  parts <- data.frame(label = c("Low", "Some", "High"), rating = get_choices(1), share = shares)
  if (isTRUE(unrated > 0)) parts <- rbind(parts, data.frame(label = "Not rated", rating = "Not assessed",
                                                            share = unrated))
  tagList(
    div(class = "shares", lapply(seq_len(nrow(parts)), function(j) {
      div(style = sprintf("%s;width:%f%%", get_rating_style(parts$rating[j]), parts$share[j]))
    })),
    p(paste(sprintf("%s %.1f%%", parts$label, parts$share), collapse = " · "))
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

# The axis always reaches a little past both thresholds, so the dashed
# threshold lines never sit on the edge of the chart.
INTERVAL_BAND_PAD <- 0.35   # share of the threshold gap added beyond each threshold

get_interval_band <- function(threshold) {
  c(-threshold, threshold) * (1 + 2 * INTERVAL_BAND_PAD)
}

# One axis for every row of a table, so the band and thresholds line up down the column.
get_shared_axis <- function(evidence) {
  values <- unlist(lapply(evidence, function(e) {
    if (is.null(e$threshold) || !is.finite(e$threshold)) return(NULL)
    # Prediction intervals are left out: a very wide one would squeeze the
    # thresholds into the middle. Lines past the axis are cut at the edge.
    c(e$point, e$ci, get_interval_band(e$threshold))
  }))
  values <- values[is.finite(values)]
  if (length(values) < 2) NULL else range(values)
}

map_interval <- function(point, ci, threshold, prediction = NULL, axis = NULL) {
  if (!all(is.finite(c(point, ci, threshold))) || threshold <= 0) return(NULL)
  if (!all(is.finite(prediction))) prediction <- NULL
  cuts <- c(-threshold, threshold)
  band <- get_interval_band(threshold)
  limits <- if (length(axis) == 2) axis else range(point, ci, band, prediction)
  position <- function(x) 4 + 92 * (x - limits[1]) / diff(limits)
  # A line longer than the axis is cut at the edge and gets an arrow there,
  # so it does not look as if it ends.
  map_line <- function(x) {
    raw <- position(x)
    ends <- pmin(pmax(raw, 0), 100)
    list(left = ends[1], width = diff(ends),
         is_cut_left = raw[1] < 0, is_cut_right = raw[2] > 100)
  }
  list(point = position(point), cuts = position(cuts),
       ci = map_line(ci), prediction = if (length(prediction)) map_line(prediction))
}

build_interval_chart <- function(e, predict) {
  plot <- map_interval(e$point, e$ci, e$threshold, if (predict) e$pi_bounds, e$axis)
  if (is.null(plot)) return(NULL)
  draw_line <- function(label, line, point = NULL) {
    div(class = "interval-row", span(label),
      div(class = "interval-track",
        lapply(plot$cuts, function(cut) div(class = "interval-cut", style = sprintf("left:%f%%", cut))),
        div(class = paste(c("interval-line", if (line$is_cut_left) "cut-left",
                            if (line$is_cut_right) "cut-right"), collapse = " "),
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
    tagList(h3("Contribution by risk of bias"), build_shares(e$rob, e$unrated),
            h3("Without high-risk studies"), build_compare_chart(e$rob_compare), extra),
    if (is.null(rb) || is.na(rb$comparison)) p("ROB-MEN unavailable.") else
      tagList(h3("ROB-MEN"), p(rb$comparison), h3("Biased contributions"),
              p(sprintf("%.1f%% vs %.1f%%", rb$pct_biased_fav_t1, rb$pct_biased_fav_t2)),
              p(rb$contribution_eval), h3("Small-study effects"), p(rb$sse_eval),
              p(rb$nmr_effect), h3("Final rating"), p(rb$robmen_rating)),
    tagList(h3("Contribution by indirectness"), build_shares(e$indir, e$indir_unrated)),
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
