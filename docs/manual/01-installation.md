[Manual home](README.md) › Installation and quick start

# Installation and Quick Start

This chapter explains how to install **nmatools**, verify that the installation
succeeded, and run a complete network meta-analysis (NMA) in about five minutes
using the bundled sample data.

## Requirements

- **R ≥ 4.1.** The package uses the native pipe (`|>`) and other features
  introduced in R 4.1, so an older R will not load it.
- **netmeta ≥ 3.x.** The analysis engine is the `netmeta` package; nmatools is
  a set of one-stop wrappers around it. A recent `netmeta` is required because
  the pipeline relies on the modern `common =` / `random =` argument names
  rather than the deprecated `fixed =`.
- **Supporting R packages.** `meta`, `dplyr`, `writexl`, `magick`, `pdftools`,
  `purrr`, `tibble`, and `metafor` are installed automatically as dependencies.
- **System dependencies for `magick` and `pdftools`.** Output PDFs are trimmed,
  sized and split into pages through these two packages, which depend on the
  ImageMagick and poppler system libraries. On most platforms the R package
  installer pulls bundled copies, but on some Linux distributions you may need
  to install the development headers first (for example `libmagick++-dev` and
  `libpoppler-cpp-dev` on Debian/Ubuntu). Without `pdftools` the figures are
  saved untrimmed on one page, with a warning.

## Install from GitHub

nmatools is distributed from GitHub. Install it with the `remotes` package:

```r
# install.packages("remotes")   # if not already installed
remotes::install_github("ykfrkw/nmatools", force = TRUE)
```

All required dependencies (`netmeta`, `meta`, `dplyr`, `writexl`, `magick`, and
the rest) are resolved and installed automatically.

## Verify the installation

Load the package and read the bundled W2I sample data. If the following runs
without error and prints a data frame, the installation is complete:

```r
library(nmatools)

d <- load_w2i()
head(d)
```

The `load_w2i()` helper returns the arm-level `w2i_trials` dataset (Furukawa et
al. 2024): nine insomnia trials comparing three treatments (CBT-I,
Combination, and Pharmacotherapy) across four binary outcomes. Each row is one
treatment arm of one study. The column dictionary is documented in
[Chapter 2](02-data-formats.md).

## Five-minute quick start

A single call to `netmetawrap()` runs the full NMA pipeline for one outcome and
writes every result to disk. Here we analyze long-term remission
(`remission_lt`) on the odds-ratio scale, with Pharmacotherapy as the reference
treatment:

```r
library(nmatools)

d <- load_w2i()

netmetawrap(
  data            = d,
  studlab         = "id",
  treat           = "t",
  outcome         = "remission_lt",  # also names the output sub-directory
  n               = "n",
  event           = "r",
  sm              = "OR",
  reference.group = "Pharmacotherapy",
  small.values    = "undesirable"    # fewer remissions is the worse direction
)
# → all results are written to ./outputs/remission_lt/
```

When the call finishes, a new `outputs/remission_lt/` folder appears in your
working directory. It collects the fitted model, the printed summaries, the
consistency tests, a league table, and a set of publication-ready plots. The
full contents of this folder are enumerated in
[Chapter 3](03-nma-pipeline.md); the two headline figures are shown below.

![Network graph for long-term remission](images/pipeline_netgraph.png)
*Network graph of the three-treatment triangle; node size is proportional to
the total number of participants and edge thickness to the number of studies.*

![Forest plot versus the reference treatment](images/pipeline_forest.png)
*Random-effects forest plot versus Pharmacotherapy: CBT-I OR 1.99
[1.15; 3.44] and Combination OR 1.76 [0.82; 3.78].*

## Where to go next

- **[Chapter 2 — Data formats](02-data-formats.md):** the arm-based and
  pairwise input formats, the full `w2i_trials` column dictionary, the CINeMA
  CSV export format, and project scaffolding with `create_nma_project()`.
- **[Chapter 3 — The NMA pipeline](03-nma-pipeline.md):** every `netmetawrap()`
  argument, the complete output-file table, customization hooks, and subnetwork
  handling.
- **[Chapter 4 — Batch runs and rare events](04-batch-and-rare-events.md):**
  running many outcomes at once with `run_nma_batch()` and the automatic
  rare-event (Mantel-Haenszel) workflow.
- **[Chapter 5 — Transitivity](05-transitivity.md):** visual assessment of the
  transitivity assumption with `plot_transitivity()`.
- **[Chapter 6 — GUI overview](06-gui-overview.md):** the interactive CINeMA +
  ROB-MEN Shiny application.

---
Prev: [Manual home](README.md) · Next: [Data formats](02-data-formats.md)
