# Purpose: Keep one judgement-to-colour mapping across R (.NMV_PALETTES), CSS and the staged JS.
# Inputs: inst/app/www/robmen.css, judgement_choice.css, staged_common.js; JUDGEMENT_TONES.
# Outputs: testthat expectations. Depends: the app helpers loaded by helper files.
suppressPackageStartupMessages(library(shiny))
app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
for (file in c("utils.R", "_review.R")) {
  source(file.path(app_dir, "modules", file), local = TRUE, encoding = "UTF-8")
}
read_www <- function(name) {
  paste(readLines(file.path(app_dir, "www", name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}
css_hex <- function(css, variable) {
  match <- regmatches(css, regexpr(sprintf("--%s:\\s*#[0-9A-Fa-f]{6}", variable), css))
  toupper(sub(".*#", "#", match))
}
test_that("judgement tones map confidence and domain names to the same colour family", {
  expect_equal(JUDGEMENT_TONES[["Low"]], JUDGEMENT_TONES[["Some concerns"]])
  expect_equal(JUDGEMENT_TONES[["Very low"]], JUDGEMENT_TONES[["Major concerns"]])
  expect_equal(JUDGEMENT_TONES[["High"]], JUDGEMENT_TONES[["No concerns"]])
  expect_false(identical(JUDGEMENT_TONES[["Low"]], JUDGEMENT_TONES[["Very low"]]))
})

test_that("CSS colour variables equal the pastel palette", {
  pal <- .NMV_PALETTES$pastel
  css <- paste(read_www("robmen.css"), read_www("judgement_choice.css"))
  expected <- list(
    no = c(pal$cinema[["No concerns"]], pal$cinema_txt[["No concerns"]]),
    mod = c(pal$conf[["Moderate"]], pal$conf_txt[["Moderate"]]),
    some = c(pal$cinema[["Some concerns"]], pal$cinema_txt[["Some concerns"]]),
    major = c(pal$cinema[["Major concerns"]], pal$cinema_txt[["Major concerns"]]),
    na = c(pal$cinema[["Not assessed"]], pal$cinema_txt[["Not assessed"]]))
  for (tone in names(expected)) {
    expect_equal(css_hex(css, paste0(tone, "-bg")), toupper(expected[[tone]][1]), label = paste(tone, "bg"))
    # The grey text of "Not assessed" is a darker AA value than the palette's; the others must match.
    if (tone != "na") expect_equal(css_hex(css, paste0(tone, "-fg")), toupper(expected[[tone]][2]), label = paste(tone, "fg"))
  }
  expect_equal(toupper(pal$conf[["Low"]]), toupper(pal$cinema[["Some concerns"]]))
  expect_equal(toupper(pal$conf[["Very low"]]), toupper(pal$cinema[["Major concerns"]]))
})

test_that("the JS tone table repeats JUDGEMENT_TONES", {
  js <- read_www("staged_common.js")
  block <- regmatches(js, regexpr("var TONE_OF = \\{[^}]*\\}", js))
  pairs <- regmatches(block, gregexpr('"[^"]+": "[a-z]+"', block))[[1]]
  js_tones <- setNames(sub('.*: "([a-z]+)"', "\\1", pairs), sub('^"([^"]+)".*', "\\1", pairs))
  expect_equal(js_tones[order(names(js_tones))], JUDGEMENT_TONES[order(names(JUDGEMENT_TONES))])
})

test_that("get_rating_style paints Low yellow and Very low red", {
  pal <- .NMV_PALETTES$pastel
  expect_match(get_rating_style("Low"), pal$conf[["Low"]], fixed = TRUE)
  expect_match(get_rating_style("Very low"), pal$conf[["Very low"]], fixed = TRUE)
  expect_false(identical(get_rating_style("Low"), get_rating_style("Very low")))
})

test_that("a suggestion keeps its judgement colour and carries a marker", {
  js <- read_www("staged_common.js")
  expect_match(js, "is-suggested", fixed = TRUE)
  expect_match(js, "(suggested)", fixed = TRUE)
  expect_match(read_www("robmen_view.js"), "is-suggested", fixed = TRUE)
})
