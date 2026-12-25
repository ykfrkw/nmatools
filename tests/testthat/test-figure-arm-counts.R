# Each trial arm counts once in every number of participants or events, also in
# multi-arm trials (netmeta keeps k(k-1)/2 rows per k-arm trial), and studies
# left out of the network do not count at all.

# Trial A: 4 arms of 100 (events P 60, X 50, Y 50, Z 50); trial B: P 10/100,
# X 8/100; trial C (left out with subset): P 90/100, X 6/100.
make_multiarm_net <- function(leave_out_c = TRUE, ...) {
  arms <- data.frame(
    s = c("A", "A", "A", "A", "B", "B", "C", "C"),
    t = c("P", "X", "Y", "Z", "P", "X", "P", "X"),
    e = c(60, 50, 50, 50, 10, 8, 90, 6),
    n = 100
  )
  if (!leave_out_c) arms <- arms[arms$s != "C", ]
  pw <- meta::pairwise(treat = t, event = e, n = n, studlab = s, data = arms,
                       sm = "OR")
  netmeta::netmeta(pw, subset = pw$studlab != "C", reference.group = "P", ...)
}

test_that("nma_arm_table() has one row per included study arm", {
  arms <- nma_arm_table(make_multiarm_net())
  expect_equal(nrow(arms), 6L)
  expect_equal(paste(arms$studlab, arms$treat),
               c("A P", "A X", "A Y", "A Z", "B P", "B X"))
  expect_equal(arms$n, rep(100, 6))
  expect_equal(arms$event, c(60, 50, 50, 50, 10, 8))
})

test_that("nma_arm_table() works with own column names and swapped arms", {
  d <- data.frame(id = c(1, 2), a = c("P", "X"), b = c("X", "P"),
                  y = c(0.2, -0.1), s = 0.3, m1 = c(10, 20), m2 = c(30, 40))
  net <- netmeta::netmeta(y, s, a, b, id, data = d, sm = "MD",
                          n1 = m1, n2 = m2)
  arms <- nma_arm_table(net)
  expect_equal(paste(arms$studlab, arms$treat, arms$n),
               c("1 P 10", "1 X 30", "2 P 40", "2 X 20"))
  expect_true(all(is.na(arms$event)))
})

test_that("nma_arm_table() returns NULL without study data", {
  net <- make_multiarm_net()
  net$data <- NULL
  expect_null(nma_arm_table(net))
})

test_that("control event rate counts each control arm once", {
  for (leave_out_c in c(TRUE, FALSE)) {
    net <- make_multiarm_net(leave_out_c)
    # (60 + 10) / 200; counting comparisons would give (3 * 60 + 10) / 400
    expect_equal(.estimate_cer(net, "P", "simple"), 0.35)
    mp <- meta::metaprop(c(60, 10), c(100, 100), method = "GLMM",
                         sm = "PLOGIT", method.tau = "ML")
    expect_equal(.estimate_cer(net, "P", "metaprop"),
                 stats::plogis(mp$TE.random))
  }
})

test_that("vitruvian() uses the corrected control event rate", {
  net <- make_multiarm_net()
  p <- vitruvian(list(list(name = "o1", x = net, cer = "simple"),
                      list(name = "o2", x = net, cer = "simple")),
                 reference = "P", show_legend = FALSE)
  expect_equal(unique(p$data$ref_abs), 35)
})

test_that("pooled SD takes one value per trial", {
  # Trial 1: 3 arms, SD 2; trial 2: 2 arms, SD 5; all arms n = 50.
  # (2 + 5) / 2 = 3.5; counting comparisons would give (3 * 2 + 5) / 4 = 2.75
  arms <- data.frame(s = c(1, 1, 1, 2, 2), t = c("P", "X", "Y", "P", "X"),
                     m = c(0, 1, 2, 0, 1), sd = c(2, 2, 2, 5, 5), n = 50)
  net <- netmeta::netmeta(
    meta::pairwise(treat = t, mean = m, sd = sd, n = n, studlab = s,
                   data = arms, sm = "MD")
  )
  expect_equal(.estimate_pooled_sd(net), 3.5)
})

test_that("n_total counts each arm once in both frameworks", {
  net <- make_multiarm_net()
  expected <- c(P = 200L, X = 200L, Y = 100L, Z = 100L)

  mc <- min_context(net, n_thresholds = c(150, 250))
  expect_equal(stats::setNames(mc$n_total, mc$treatment)[names(expected)],
               expected)
  expect_equal(mc$n_quality[match(c("P", "Y"), mc$treatment)],
               c("Moderate", "Low"))

  pc <- part_context(net, "P", thresholds = 0.1, cer = 0.35,
                     n_thresholds = c(150, 200))
  expect_equal(stats::setNames(pc$n_total, pc$treatment)[names(expected)],
               expected)
  expect_equal(pc$n_quality[match(c("P", "Y"), pc$treatment)],
               c("High", "Low"))
})

test_that("bundled long-term remission data: totals from the arms", {
  mc <- min_context(build_w2i_netmeta("remission_lt"))
  expect_equal(mc$n_total[match(c("CBT-I", "Combination", "Pharmacotherapy"),
                                mc$treatment)],
               c(292L, 142L, 193L))
})

test_that("color_netgraph() sizes nodes by participants, each arm once", {
  local_mocked_bindings(netgraph = function(...) list(...),
                        .package = "netmeta")
  args <- color_netgraph(make_multiarm_net())
  expect_equal(args$cex.points, c(P = 200, X = 200, Y = 100, Z = 100))
})

test_that("color_netgraph() ignores comparisons of left-out studies", {
  # B vs C exists only in study 3, which is left out
  pw <- meta::pairwise(
    treat = list(c("A", "A", "B", "A"), c("B", "C", "C", "D")),
    n = list(rep(50, 4), rep(50, 4)), mean = list(rep(1, 4), rep(2, 4)),
    sd = list(rep(1, 4), rep(1, 4)), studlab = 1:4, sm = "MD"
  )
  net <- netmeta::netmeta(pw, subset = pw$studlab != 3)
  cin <- data.frame(Comparison = c("A:B", "A:C", "A:D"),
                    `Confidence rating` = c("High", "Low", "Moderate"),
                    check.names = FALSE)
  pal <- cinema_palette("classic")
  local_mocked_bindings(netgraph = function(...) list(...),
                        .package = "netmeta")
  args <- color_netgraph(net, cin, palette = pal)
  expect_equal(args$col, c(pal$high$bg, pal$low$bg, pal$moderate$bg))
})
