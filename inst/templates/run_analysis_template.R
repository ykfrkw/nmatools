# ============================================================
# NMA Analysis Template — powered by nmatools
# ============================================================
# Copy this file to your project root and edit as needed.
# Recommended project layout:
#
#   my_project/
#   ├── data/          <- arm-level input data (CSV / Excel)
#   ├── outputs/       <- netmetawrap() writes here automatically
#   ├── utils/         <- helper scripts (this file goes here)
#   └── run_analysis.R <- main script (source this file)
# ============================================================

library(nmatools)

# ── 1. Load data ──────────────────────────────────────────────────────────────
# Replace with your own data:
#   d <- readxl::read_xlsx("data/mydata.xlsx")
#   d <- read.csv("data/mydata.csv")
d <- nmatools::load_w2i()   # built-in sample data

# An outcome can bring its own data (see `data` below). In the sample, remission at
# post-treatment has 13 trials, and the dropout outcomes leave out one three-arm trial
# with no dropouts in two arms, which netmeta() cannot use.
d_pt      <- nmatools::load_w2i("post_treatment")
d_dropout <- subset(d, id != "Vallieres2005")

# ── 2. Define outcomes ────────────────────────────────────────────────────────
# Each list element = one outcome.
# Keys in params_list override the shared arguments passed to run_nma_batch().
# Column names are always quoted strings.

params_list <- list(
  list(
    outcome      = "remission_lt",       # output folder name
    event        = "r",                  # event column (binary)
    small.values = "undesirable"         # higher OR = better remission
  ),
  list(
    outcome      = "dropout_lt",
    data         = d_dropout,
    event        = "n_dropout",
    small.values = "desirable"           # higher OR = more dropout = bad
  ),
  list(
    outcome      = "remission_pt",
    data         = d_pt,
    event        = "r_pt",
    small.values = "undesirable"
  ),
  list(
    outcome      = "dropout_pt",
    data         = d_dropout,
    event        = "n_dropout_pt",
    small.values = "desirable"
  )
)

# ── 3. Run batch ──────────────────────────────────────────────────────────────
# Shared arguments go straight into run_nma_batch(), with the same names as
# netmetawrap(). Anything set in params_list wins for that outcome.
run_nma_batch(
  params_list,
  data            = d,
  studlab         = "id",
  treat           = "t",
  n               = "n",
  sm              = "OR",
  reference.group = "Pharmacotherapy",
  path            = "./outputs"          # created automatically
)

# ── 4. Single outcome (alternative) ──────────────────────────────────────────
# netmetawrap(
#   data            = d,
#   studlab         = "id",
#   treat           = "t",
#   outcome         = "remission_lt",
#   n               = "n",
#   event           = "r",
#   sm              = "OR",
#   reference.group = "Pharmacotherapy",
#   small.values    = "undesirable",
#   path            = "./outputs",
#   # Override defaults if needed:
#   forest_args     = list(leftcols = c("studlab", "n.trts", "rob"))
# )
