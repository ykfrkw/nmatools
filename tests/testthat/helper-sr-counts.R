# Fixture for the study counts in ROB-MEN: a long-format sheet where two
# studies (one two-arm, one three-arm) left the outcome blank.
# Treatment names match the demo data so a data change can be tested.
make_sheet_with_unreported <- function() {
  data.frame(
    studlab = c("R1", "R1", "R2", "R2", "R3", "R3", "R4", "R4",
                "NR1", "NR1", "NR2", "NR2", "NR2"),
    treat   = c("CBT-I", "Pharmacotherapy", "CBT-I", "Pharmacotherapy",
                "CBT-I", "Combination", "CBT-I", "Combination",
                "CBT-I", "Pharmacotherapy", "CBT-I", "Pharmacotherapy", "Combination"),
    n       = c(30L, 30L, 40L, 40L, 25L, 25L, 35L, 35L, 20L, 20L, NA, NA, NA),
    event   = c(10L, 15L, 12L, 18L, 8L, 12L, 9L, 14L, NA, NA, NA, NA, NA),
    rob     = "low",
    indirectness = "low",
    stringsAsFactors = FALSE
  )
}
