# Tests for kilim() and vitruvian() coloured by CINeMA confidence rating.

ratings_df <- function(vs_pharma, order = "CBT-I:Pharmacotherapy") {
  data.frame(Comparison = c(order, "Combination:Pharmacotherapy"),
             `Confidence rating` = vs_pharma, check.names = FALSE)
}

make_outcomes <- function() {
  list(
    list(x = build_w2i_netmeta("remission_lt"), name = "remission",
         reference = "Pharmacotherapy", small_values = "undesirable", cer = 0.28,
         cinema = ratings_df(c("High", "Very low"))),
    # The pair may be listed in either order.
    list(x = build_w2i_netmeta("dropout_lt"), name = "dropout",
         reference = "Pharmacotherapy", small_values = "desirable", cer = 0.39,
         cinema = ratings_df(c("Moderate", "Low"), "Pharmacotherapy:CBT-I"))
  )
}

read_fills <- function(workbook, column) {
  styles <- Filter(function(s) s$sheet == "Kilim" && !is.null(s$style$fill$fillFg),
                   workbook$styleObjects)
  fills <- list()
  for (s in styles) {
    for (row in s$rows[s$cols == column]) {
      fills[[as.character(row)]] <- sub("^FF", "#", s$style$fill$fillFg[["rgb"]])
    }
  }
  unlist(fills)[order(as.integer(names(fills)))]
}

test_that("kilim cells take the colour of the confidence rating", {
  file <- tempfile(fileext = ".xlsx")
  for (palette in c("pastel", "classic", "colorblind")) {
    suppressMessages(wb <- kilim(make_outcomes(), palette = palette, file = file))
    colors <- cinema_palette(palette)
    # Rows 2-4: CBT-I, Combination, Pharmacotherapy (reference, no fill).
    expect_equal(toupper(unname(read_fills(wb, 2))),
                 toupper(c(colors$high$bg, colors$`very low`$bg)))
    expect_equal(toupper(unname(read_fills(wb, 3))),
                 toupper(c(colors$moderate$bg, colors$low$bg)))
  }
  legend <- openxlsx::read.xlsx(file, sheet = "Legend", colNames = FALSE)[[1]]
  expect_equal(legend, c("Confidence in the evidence (CINeMA)", "High", "Moderate", "Low",
                         "Very low", "Not rated"))
})

test_that("vitruvian bars take the colour of the confidence rating", {
  p <- vitruvian(make_outcomes(), reference = "Pharmacotherapy", palette = "classic",
                 show_legend = FALSE)
  bars <- unique(p$data[c("treatment", "outcome", "fill_color")])
  read_color <- function(trt, oc) bars$fill_color[bars$treatment == trt & bars$outcome == oc]
  colors <- cinema_palette("classic")
  expect_equal(read_color("CBT-I", "remission"), colors$high$bg)
  expect_equal(read_color("Combination", "remission"), colors$`very low`$bg)
  expect_equal(read_color("CBT-I", "dropout"), colors$moderate$bg)
  expect_equal(read_color("Combination", "dropout"), colors$low$bg)
  expect_equal(read_color("Pharmacotherapy", "dropout"), "#aec6cf")
})

test_that("a missing rating is grey and named; a missing report is an error", {
  outcomes <- make_outcomes()
  outcomes[[1]]$cinema <- outcomes[[1]]$cinema[1, ]
  expect_warning(p <- vitruvian(outcomes, reference = "Pharmacotherapy", palette = "pastel",
                                show_legend = FALSE),
                 "remission.*Combination")
  expect_equal(p$data$fill_color[p$data$treatment == "Combination" & p$data$outcome == "remission"],
               "#D9D9D9")
  outcomes[[1]]$cinema <- NULL
  expect_error(vitruvian(outcomes, reference = "Pharmacotherapy", palette = "pastel"), "remission")
  expect_error(kilim(outcomes, palette = "pastel", file = tempfile(fileext = ".xlsx")), "remission")
})

test_that("p-value colouring needs no report and is unchanged by one", {
  outcomes <- make_outcomes()
  without <- lapply(outcomes, function(oc) oc[names(oc) != "cinema"])
  draw <- function(oc) vitruvian(oc, reference = "Pharmacotherapy", show_legend = FALSE)$data$fill_color
  expect_equal(draw(outcomes), draw(without))
})
