# Purpose: Verify accessible output for the shared judgement input.
# Inputs: Two to four labels and values.
# Outputs: testthat expectations.
# Depends: shiny, testthat and _judgement_choice.R.

app_dir <- testthat::test_path("..", "..", "inst", "app")
if (!dir.exists(app_dir)) app_dir <- system.file("app", package = "nmatools")
source(file.path(app_dir, "modules", "_judgement_choice.R"), local = TRUE)

test_that("judgement choices have separate labels and values and one tab stop", {
  for (count in 2:4) {
    values <- letters[seq_len(count)]
    labels <- toupper(values)
    group <- judgement_choice("review-rating", "Rating", values, labels, selected = "b")
    expect_equal(group$name, "div")
    expect_equal(group$attribs$id, "review-rating")
    expect_equal(group$attribs$role, "radiogroup")
    expect_equal(group$attribs[["aria-label"]], "Rating")
    buttons <- htmltools::tagQuery(group)$find("button")$selectedTags()
    expect_length(buttons, count)
    for (index in seq_along(values)) {
      button <- buttons[[index]]
      expect_equal(button$attribs$role, "radio")
      expect_equal(button$attribs$value, values[index])
      expect_equal(button$children[[1]], labels[index])
      expect_equal(button$attribs[["aria-checked"]], if (index == 2) "true" else "false")
      expect_equal(button$attribs$tabindex, if (index == 2) 0 else -1)
    }
  }
})
