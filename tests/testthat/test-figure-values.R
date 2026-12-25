# Numbers and colours in color_forest(), kilim(), vitruvian() and
# color_league(), checked against hand-calculated values.

# One treatment X vs P with effect `te` and SE 0.1, on scale `sm`.
make_pair_net <- function(sm, te, se = 0.1) {
  netmeta::netmeta(te, se, "X", "P", "s1", sm = sm, common = FALSE,
                   reference.group = "P")
}

# ---- color_forest() ----------------------------------------------------------

# Rows and colours as handed to the final forest() call.
forest_colours <- function(...) {
  ns  <- asNamespace("meta")
  old <- get("forest.meta", envir = ns)
  seen <- NULL
  registerS3method("forest", "meta", function(x, ..., col.square = NULL,
                                              col.study = NULL) {
    # color_forest() first asks for the row order, without colours
    if (!is.null(col.square))
      seen <<- data.frame(row = x$studlab, square = col.square,
                          label = col.study)
  }, envir = ns)
  on.exit(registerS3method("forest", "meta", old, envir = ns))
  color_forest(...)
  seen
}

test_that("color_forest() matches colours to treatments in any row order", {
  e   <- new.env()
  data("Senn2013", package = "netmeta", envir = e)
  fit <- function(...) {
    netmeta::netmeta(TE, seTE, treat1, treat2, studlab, data = e$Senn2013,
                     sm = "MD", common = FALSE, reference.group = "plac", ...)
  }
  net  <- fit()
  trts <- setdiff(net$trts, "plac")
  cin  <- data.frame(Comparison = paste0(trts, ":plac"),
                     `Confidence rating` = ifelse(trts == "rosi", "High",
                                                  "Low"),
                     check.names = FALSE)
  pal  <- cinema_palette("classic")
  ord  <- c("plac", "rosi", "metf", "acar", "benf", "migl", "piog", "sita",
            "sulf", "vild")

  check <- function(rows, first = NULL) {
    want <- ifelse(rows$row == "rosi", pal$high$bg, pal$low$bg)
    expect_equal(rows$square, want)
    expect_equal(rows$label, want)
    expect_setequal(rows$row, trts)
    if (!is.null(first)) expect_equal(rows$row[1], first)
  }
  check(forest_colours(net, cin, palette = pal), "acar")
  check(forest_colours(fit(seq = ord), cin, palette = pal), "rosi")
  check(forest_colours(net, cin, palette = pal, sortvar = rev(ord)), "vild")
  check(forest_colours(net, cin, palette = pal, sortvar = "-TE"))
  check(forest_colours(net, cin, palette = pal, sortvar = "-Pscore"))
  check(forest_colours(net, cin, palette = pal, sortvar = "SUCRA"))

  shown <- forest_colours(net, cin, palette = pal, drop.reference.group = FALSE,
                          sortvar = "TE")
  expect_equal(shown$square[shown$row == "plac"], "grey80")
  expect_equal(shown$square[shown$row == "rosi"], pal$high$bg)
})

test_that("color_forest() leaves the open graphics devices alone", {
  net <- build_w2i_netmeta("remission_lt")
  grDevices::pdf(NULL)
  on.exit(grDevices::graphics.off())
  before <- grDevices::dev.list()
  color_forest(net, w2i_cinema_path())
  expect_equal(grDevices::dev.list(), before)
})

# ---- kilim() -----------------------------------------------------------------

kilim_cells <- function(outcomes, ...) {
  path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(path))
  suppressMessages(kilim(outcomes, file = path, ...))
  openxlsx::read.xlsx(path, sheet = 1, colNames = FALSE)
}

test_that("kilim() back-transforms every ratio measure", {
  # exp(log 2 -/+ 1.96 * 0.1) = 1.64, 2.43
  for (sm in c("OR", "RR", "HR", "IRR", "ROM", "DOR")) {
    out <- kilim_cells(list(list(name = "o", x = make_pair_net(sm, log(2)))))
    expect_equal(out[3, 2], "2.00\n(1.64; 2.43)", label = sm)
  }
  for (sm in c("MD", "SMD", "RD")) {
    out <- kilim_cells(list(list(name = "o", x = make_pair_net(sm, 0.5))))
    expect_equal(out[3, 2], "0.50\n(0.30; 0.70)", label = sm)
  }
})

test_that("kilim() stops on duplicate outcome names and names them", {
  a <- make_pair_net("OR", log(2))
  b <- make_pair_net("OR", log(5))
  expect_error(
    kilim_cells(list(list(name = "Response", x = a),
                     list(name = "Response", x = b),
                     list(name = "Dropout",  x = b))),
    "\"Response\""
  )
  out <- kilim_cells(list(list(name = "r8",  label = "Response", x = a),
                          list(name = "r24", label = "Response", x = b)),
                     show_ci = FALSE)
  expect_equal(unname(unlist(out[3, 2:3])), c("2.00", "5.00"))
})

# ---- vitruvian() -------------------------------------------------------------

vitruvian_labels <- function(x, digits, ...) {
  other <- list(name = "other", x = make_pair_net("OR", 0), cer = 0.5)
  p <- vitruvian(list(list(name = "o", x = x, ...), other), "P",
                 digits = digits, show_legend = FALSE)
  d <- p$data[p$data$outcome == "o", ]
  stats::setNames(d$val_label, d$treatment)[c("P", "X")]
}

test_that("vitruvian() labels honour digits and units", {
  # CER 0.8%, OR 0.5: 0.004 / (0.992 + 0.004) = 0.4016%
  or <- make_pair_net("OR", log(0.5))
  expect_equal(vitruvian_labels(or, 1, cer = 0.008), c(P = "0.8%", X = "0.4%"))
  expect_equal(vitruvian_labels(or, 2, cer = 0.008),
               c(P = "0.80%", X = "0.40%"))
  # CER 40%, OR 0.5: 0.2 / 0.8 = 25%
  expect_equal(vitruvian_labels(or, 0, cer = 0.4), c(P = "40%", X = "25%"))

  expect_equal(vitruvian_labels(make_pair_net("HR", log(0.5)), 2),
               c(P = "1.00", X = "0.50"))
  expect_equal(vitruvian_labels(make_pair_net("SMD", -0.3), 1),
               c(P = "0.0", X = "-0.3"))
  expect_equal(vitruvian_labels(make_pair_net("MD", -0.04), 1),
               c(P = "0.0", X = "0.0"))
})

test_that("vitruvian() shows proportions without a percent sign", {
  net <- make_pair_net("OR", log(0.5))
  p <- vitruvian(list(list(name = "o", x = net, cer = 0.4),
                      list(name = "other", x = net, cer = 0.5)),
                 "P", digits = 2, as_percent = FALSE, show_legend = FALSE)
  x <- p$data[p$data$treatment == "X" & p$data$outcome == "o", ]
  expect_equal(x$val_label, "0.25")
  expect_equal(x$ref_val_label, "0.40")
})

# ---- p-value colours ---------------------------------------------------------

test_that("p = 0 keeps the direction of the effect", {
  expect_equal(pval_to_color_gradient(c(0, -0, 0.001, -0.001)),
               c("#006837", "#CA0020", "#006837", "#CA0020"))
})

test_that("the p-value legend has mirrored ticks", {
  brk <- pval_legend_ggplot()$scales$get_scales("y")$breaks
  expect_equal(brk, -rev(brk))
  expect_equal(brk[8], -0.5)
})

# ---- color_league() ----------------------------------------------------------

league_sheet <- function(...) {
  path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(path))
  suppressMessages(color_league(..., file = path))
  wb   <- openxlsx::loadWorkbook(path)
  fill <- matrix(NA_character_, 4, 2)
  for (so in wb$styleObjects) {
    if (!is.null(so$style$fill$fillFg))
      fill[cbind(so$rows, so$cols)] <- so$style$fill$fillFg
  }
  list(text = as.matrix(openxlsx::read.xlsx(wb, 1, colNames = FALSE)),
       fill = sub("^FF", "#", fill))
}

test_that("color_league() keeps minus signs whatever the separator", {
  # Lower-left cell: P vs X = -0.30, CI -0.30 -/+ 1.96 * 0.07
  net <- make_pair_net("MD", 0.3, se = 0.07)
  for (sep in c(" to ", "-", "; ", ".")) {
    out <- league_sheet(net, palette_type = "solid", separator = sep)
    expect_equal(out$text[2, 1], "-0.30\n(-0.44; -0.16)", label = sep,
                 ignore_attr = TRUE)
  }
})

test_that("color_league() accepts every bracket netleague() knows", {
  net  <- make_pair_net("MD", 0.3, se = 0.07)
  want <- c("(" = "-0.30 (-0.44; -0.16)", "[" = "-0.30 [-0.44; -0.16]",
            "{" = "-0.30 {-0.44; -0.16}", " " = "-0.30 -0.44; -0.16")
  names(want)[4] <- ""
  for (i in seq_along(want)) {
    out <- league_sheet(net, palette_type = "solid", wrap_ci = FALSE,
                        bracket = names(want)[i])
    expect_equal(out$text[2, 1], want[[i]], ignore_attr = TRUE)
  }
})

test_that("asymmetric trivial_range uses the effect shown in the cell", {
  blue <- "#4E88B4"; orange <- "#F08000"
  # Cell shows P vs X. CI half-width 0.0196.
  cell <- function(te, ...) {
    league_sheet(make_pair_net("MD", te, se = 0.01),
                 palette_type = "SchneiderThoma2026",
                 trivial_range = c(-0.1, 0.5), ...)$fill
  }
  expect_equal(cell(0.3)[2, 1], orange)   # shows -0.30, beyond -0.1
  expect_equal(cell(-0.3)[2, 1], blue)    # shows  0.30, inside (-0.1, 0.5)

  # Second outcome, upper right: shows row vs column, i.e. P vs X as well
  up  <- make_pair_net("MD", 0.3, se = 0.01)
  out <- league_sheet(up, x2 = up, palette_type = "SchneiderThoma2026",
                      trivial_range = c(-0.1, 0.5))
  txt <- sub("\n.*", "", out$text)
  for (k in list(c(2, 1), c(1, 2))) {
    v <- as.numeric(txt[k[1], k[2]])
    expect_equal(out$fill[k[1], k[2]], if (v > 0) blue else orange)
  }

  # Quad mode: rows 3-4 hold the lower-left cells of outcomes 1 and 3
  dn  <- make_pair_net("MD", -0.3, se = 0.01)
  out <- league_sheet(up, x2 = dn, x3 = dn, x4 = up,
                      palette_type = "SchneiderThoma2026",
                      trivial_range = c(-0.1, 0.5))
  for (k in list(c(3, 1), c(4, 1), c(1, 2), c(2, 2))) {
    v <- as.numeric(sub("\n.*", "", out$text[k[1], k[2]]))
    expect_equal(out$fill[k[1], k[2]], if (v > 0) blue else orange)
  }
})
