# WCAG 2.2 relative luminance contrast of pastel text on pastel background
relative_luminance <- function(hex) {
  channels <- grDevices::col2rgb(hex)[, 1] / 255
  linear <- ifelse(channels <= 0.03928, channels / 12.92, ((channels + 0.055) / 1.055)^2.4)
  sum(linear * c(0.2126, 0.7152, 0.0722))
}

contrast_ratio <- function(hex_a, hex_b) {
  luminances <- sort(c(relative_luminance(hex_a), relative_luminance(hex_b)), decreasing = TRUE)
  (luminances[1] + 0.05) / (luminances[2] + 0.05)
}

test_that("pastel palette text meets WCAG AA against its background", {
  palette <- cinema_palette("pastel")
  for (rating in names(palette)) {
    ratio <- contrast_ratio(palette[[rating]]$color, palette[[rating]]$bg)
    expect_gte(ratio, 4.5, label = paste("contrast for", rating))
  }
})

test_that("pastel text colours match the DESIGN.md values", {
  palette <- cinema_palette("pastel")
  expect_equal(toupper(palette$high$color), "#1E5E2A")
  expect_equal(toupper(palette$low$color), "#6B4E00")
})
