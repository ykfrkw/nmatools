# part_context(): sign and thresholds; min_context(): rule and labels.

# Network of independent two-arm trials with true effects `te` vs the first
# treatment; standard errors 0.12.
make_md_net <- function(te) {
  k <- utils::combn(names(te), 2)
  netmeta::netmeta(te[k[1, ]] - te[k[2, ]], rep(0.12, ncol(k)), k[1, ], k[2, ],
                   seq_len(ncol(k)), sm = "MD", common = TRUE, random = FALSE,
                   reference.group = names(te)[1])
}

# Risks `risk` in treatments X, Y, ... against a control risk of 40%.
make_or_net <- function(risk) {
  netmeta::netmeta(stats::qlogis(risk) - stats::qlogis(0.4),
                   rep(0.1, length(risk)), names(risk),
                   rep("P", length(risk)), seq_along(risk), sm = "OR",
                   common = TRUE, random = FALSE, reference.group = "P")
}

test_that("abs_effect is positive for a benefit when small is desirable", {
  # Dropout 40% -> 20% / 30% / 60%: benefit of +20, +10, -20 points
  net <- make_or_net(c(X = 0.2, Y = 0.3, Z = 0.6))
  pc  <- part_context(net, "P", thresholds = c(-0.05, 0.05, 0.15), cer = 0.4,
                      small_values = "desirable", common = TRUE)
  expect_equal(pc$treatment, c("P", "X", "Y", "Z"))
  expect_equal(pc$abs_effect, c(0, 0.2, 0.1, -0.2))
  expect_equal(pc$group, c(0L, 2L, 1L, -1L))
  expect_equal(attr(pc, "direction"), -1L)
  expect_equal(attr(pc, "threshold_labels"),
               c("Group -1" = "< -0.05",
                 "Group 0"  = "-0.05 to <+0.05",
                 "Group +1" = "+0.05 to <+0.15",
                 "Group +2" = "\u2265 +0.15"))
})

test_that("abs_effect keeps the raw sign when small is undesirable", {
  net <- make_or_net(c(X = 0.2, Y = 0.3, Z = 0.6))
  pc  <- part_context(net, "P", thresholds = c(-0.05, 0.05, 0.15), cer = 0.4,
                      common = TRUE)
  expect_equal(pc$abs_effect, c(0, 0.2, -0.1, -0.2))
  expect_equal(pc$treatment, c("P", "Z", "Y", "X"))
  expect_equal(pc$group, c(0L, 2L, -1L, -1L))
})

test_that("part_context() flips continuous outcomes too", {
  net <- make_md_net(c(P = 0, A = -0.6, B = 0.3))
  pc  <- part_context(net, "P", thresholds = c(-0.2, 0.5),
                      small_values = "desirable", common = TRUE)
  expect_equal(pc$abs_effect, c(0, 0.6, -0.3))
  expect_equal(pc$group, c(0L, 1L, -1L))
})

test_that("rule = 'any' follows GRADE, the default stays stricter", {
  # A and B are alike and both beat C; all three beat P
  net <- make_md_net(c(P = 0, A = 1, B = 0.95, C = 0.4))
  groups <- function(...) {
    g <- min_context(net, common = TRUE, n_thresholds = NULL, ...)
    stats::setNames(g$group, g$treatment)[c("P", "A", "B", "C")]
  }
  expect_equal(groups(), c(P = 0, A = 1, B = 1, C = 1))
  expect_equal(groups(rule = "all"), groups())
  expect_equal(groups(rule = "any"), c(P = 0, A = 2, B = 2, C = 1))
  # Same network with "lower is better": mirrored on the harmful side
  expect_equal(groups(rule = "any", small_values = "desirable"),
               c(P = 0, A = -2, B = -2, C = -1))
  expect_error(groups(rule = "some"), "should be one of")
})

test_that("rule = 'any' and 'all' agree when one treatment beats all", {
  net <- make_md_net(c(P = 0, A = 2, B = 0.6, C = 0.55))
  g   <- lapply(c("all", "any"), function(r) {
    min_context(net, common = TRUE, n_thresholds = NULL, rule = r)
  })
  expect_equal(g[[1]], g[[2]])
  expect_equal(g[[1]]$group[g[[1]]$treatment == "A"], 2)
})

test_that("n_quality rows are labelled with the thresholds used", {
  pw  <- meta::pairwise(c("P", "X"), event = c(40, 30), n = c(100, 100),
                        studlab = c(1, 1), sm = "OR")
  net <- netmeta::netmeta(pw, reference.group = "P")
  labels <- function(df) table_min_context(df, "n_quality")$n

  expect_equal(labels(min_context(net)),
               c("n \u2267 400", "100 \u2266 n < 400", "n < 100"))
  expect_equal(labels(min_context(net, n_thresholds = c(1500, 50))),
               c("n \u2267 1500", "50 \u2266 n < 1500", "n < 50"))
  expect_equal(labels(part_context(net, "P", 0.1, cer = 0.4,
                                   n_thresholds = c(50, 150))),
               c("n \u2267 150", "50 \u2266 n < 150", "n < 50"))

  # Attribute lost: neutral labels instead of wrong numbers
  df <- min_context(net, n_thresholds = c(50, 150))
  attr(df, "n_thresholds") <- NULL
  expect_equal(labels(df), c("High", "Moderate", "Low"))
})
