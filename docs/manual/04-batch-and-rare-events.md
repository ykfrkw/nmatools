[Manual home](README.md) › Batch runs and rare events

# Batch Runs and Rare Events

Real projects rarely stop at one outcome. `run_nma_batch()` runs the full
`netmetawrap()` pipeline across many outcomes from a single specification, and
the built-in rare-event workflow automatically switches to a Mantel-Haenszel
analysis when the data are sparse. This chapter covers both.

## Batch runs with `run_nma_batch()`

`run_nma_batch(params_list, ..., .default_args = list())` iterates over a list
of per-outcome parameter sets and calls `netmetawrap()` for each one. The idea
is to write down the shared arguments once, and only the differences per
outcome in `params_list`:

- **`params_list`** — a list of per-outcome parameter lists. Each element must
  contain at least `outcome`; any key it sets **overrides** the shared value for
  that outcome. Every key must be a valid `netmetawrap()` argument name. If you
  pass a single parameter set rather than a list of them, it is wrapped into a
  one-element batch automatically.
- **`...`** — the shared arguments, written exactly as you would write them in
  a `netmetawrap()` call (for example `data`, `studlab`, `treat`,
  `reference.group`, `path`).
- **`.default_args`** — a named list carrying the same shared arguments. This
  is the older style; it remains fully supported, and the two can be combined.

When the same argument is supplied in more than one place, the most specific
value wins. From lowest to highest precedence: `.default_args`, then `...`,
then the per-element `params_list` entry. The winning value replaces the other
one as a whole, so a per-outcome `data` is used on its own and never mixed with
the shared `data`. Only `netmeta_args`, `forest_args`, `netpairwise_args` and
`netsplit_args` are merged element by element.

Before any analysis starts, the specification is validated: an unrecognized
argument name, a `params_list` element without an `outcome`, or a column-role
value that is not a string all raise an explicit error up front, rather than
failing part-way through a long batch.

Each outcome is then run inside a `tryCatch()`, so a failure in one outcome logs
an error message and continues to the next rather than aborting the whole batch.
The fitted objects are returned invisibly as a list named by outcome, so
`res[["remission_lt"]]` retrieves a single result.

> **Column names.** Quote every column-role value in a batch — `studlab = "id"`,
> `event = "r"`, and so on — exactly as elsewhere in this manual. See the
> "Quote every column name" note in [Chapter 2](02-data-formats.md).

### Four-outcome W2I batch

The following runs all four W2I binary outcomes at once. The shared arguments go
in `...`, and each element of `params_list` carries its own `event` /
`small.values`. An outcome can also bring its own `data`, which replaces the
shared one. As in the published review, remission at post-treatment uses 13
trials and the dropout outcomes leave out Vallieres2005: two arms of this
three-arm trial have no dropouts, and the standard analysis stops when a contrast
of a multi-arm trial cannot be estimated.

```r
library(nmatools)

d         <- load_w2i()
d_pt      <- load_w2i("post_treatment")
d_dropout <- subset(d, id != "Vallieres2005")

params_list <- list(
  list(outcome = "remission_lt", n = "n", event = "r",            sm = "OR", small.values = "undesirable"),
  list(outcome = "dropout_lt",   n = "n", event = "n_dropout",    sm = "OR", small.values = "desirable",   data = d_dropout),
  list(outcome = "remission_pt", n = "n", event = "r_pt",         sm = "OR", small.values = "undesirable", data = d_pt),
  list(outcome = "dropout_pt",   n = "n", event = "n_dropout_pt", sm = "OR", small.values = "desirable",   data = d_dropout)
)

run_nma_batch(
  params_list,
  data            = d,
  studlab         = "id",
  treat           = "t",
  reference.group = "Pharmacotherapy",
  path            = "./outputs"
)
```

The same batch written in the older `.default_args` style is equivalent:

```r
run_nma_batch(
  params_list   = params_list,
  .default_args = list(
    data            = d,
    studlab         = "id",
    treat           = "t",
    reference.group = "Pharmacotherapy",
    path            = "./outputs"
  )
)
```

The batch produces one sub-directory per outcome, each containing the full
result set described in [Chapter 3](03-nma-pipeline.md):

```
outputs/
├── remission_lt/
│   └── ...   (netmeta_*, forest_*, leaguetable_*, ...)
├── dropout_lt/
│   └── ...
├── remission_pt/
│   └── ...
└── dropout_pt/
    └── ...
```

### Mixed binary and continuous outcomes

Because each element of `params_list` maps its own columns, a single batch can
mix binary and continuous outcomes. A binary outcome supplies `event` and an
odds-ratio or risk-ratio `sm`; a continuous outcome supplies `mean_col` and
`sd_col` together with an `SMD` or `MD` `sm`:

```r
# interface example — not runnable as-is (uses illustrative column names)
params_mixed <- list(
  list(outcome = "remission",        n = "n",      event    = "r",
       sm = "OR",  small.values = "undesirable"),
  list(outcome = "sleep_efficiency", n = "n_cont", mean_col = "se_mean",
       sd_col = "se_sd", sm = "SMD", small.values = "desirable")
)

run_nma_batch(
  params_mixed,
  data    = my_data,
  studlab = "study",
  treat   = "treatment",
  path    = "./outputs"
)
```

## The rare-event workflow

When events are rare, the standard inverse-variance NMA with a continuity
correction can be biased. nmatools detects this situation for binary outcomes
and switches to a Mantel-Haenszel network meta-analysis without continuity
correction (Efthimiou et al. 2019), which is the recommended primary method for
rare events.

### The `rare_events` switch

The behavior is governed by the `rare_events` argument of `netmetawrap()` (and
therefore of any `params_list` element):

- **`"auto"`** (default) — run the rare-event diagnostics; if the network is
  flagged as sparse (`rare_flow = TRUE`), switch the primary analysis to the
  Mantel-Haenszel workflow and additionally fit a four-method sensitivity panel.
  Otherwise keep the standard inverse-variance random-effects analysis.
- **`"always"`** — skip the flag check and force the rare-event workflow.
- **`"never"`** — skip the diagnostics and the sensitivity panel entirely, and
  keep the standard inverse-variance default.

For continuous outcomes the argument is ignored (with a warning if you set
`"always"`).

**Odds ratios only.** The Mantel-Haenszel and non-central hypergeometric NMA of
`netmeta` give odds ratios. With another `sm` (for example `"RR"`), `"auto"`
therefore keeps the inverse-variance analysis and warns when the data are rare,
and `"always"` stops with an error. Set `sm = "OR"` to use the workflow.

### What triggers the auto switch

Under `"auto"` and `"always"`, nmatools computes rare-event diagnostics from the
pairwise data and writes them to `rare_diagnostics_{outcome}.txt`. The event
rate is total events divided by total participants over all arms. The
`rare_flow` flag is raised when **at least one** of these conditions holds:

1. **`rare_rate_flag`**: the overall event rate, or the event rate of **any one
   treatment**, is below 1%.
2. **`one_arm_total_zero`**: any treatment has zero events in all its trials.
3. **`sparse_zero_pattern`**: at least **one** study has an arm with zero events
   **and** the overall event rate is below 5%. One such arm is enough, however
   many studies the network has.
4. **`high_zero_fraction`**: at least 50% of studies have an arm with zero events
   and the overall event rate is below 5% (already covered by condition 3).
5. **`few_informative`**: at most one study has events in all its arms, at least
   one study has an arm with zero events, and the overall event rate is below
   10%.

When `rare_flow` is `TRUE`, the primary `netmetabin()` call becomes a
**common-effect Mantel-Haenszel** model with `incr = 0` and no pooled continuity
correction.

> **The switch drops the random effect.** The Mantel-Haenszel model ignores
> between-study heterogeneity, so its intervals can be much narrower than those
> of a random-effects model. nmatools therefore also saves the random-effects
> inverse-variance result (continuity correction 0.5, REML) as
> `sensitivity_iv_re_{outcome}.rds` / `.txt`, and says so in a message and in the
> diagnostics file. Compare the two, above all when condition 3 fired in a large
> network. Use `rare_events = "never"` to keep random effects as the primary
> analysis.

The W2I post-treatment dropout network is *not* rare: its overall event rate is
about 13%, so `rare_flow` is `FALSE` and the standard workflow applies. The real
diagnostics captured from a W2I run (without Vallieres2005, as above) make this
explicit:

```
Rare-event NMA diagnostics
==========================
  rare_flow            : FALSE
  Studies (k)          : 8
  Treatments           : 3
  Total events / N     : 82 / 610 (overall rate = 13.44%)
  Zero-arm studies     : 3 / 8 (37.5%)
    single-zero        : 3
    double-zero        : 0
  Studies with events in all arms : 5
  Treatment with 0 total events?  : FALSE

  Triggered flags:
    rare_rate_flag       : FALSE
    one_arm_total_zero   : FALSE
    sparse_zero_pattern  : FALSE
    high_zero_fraction   : FALSE
    few_informative      : FALSE

  Recommendation:
    Rare-event workflow not triggered; standard NMA workflow applies.
```

To see the full rare-event workflow on this data anyway, set
`rare_events = "always"`.

### Extra outputs when the workflow is active

When the rare-event workflow runs (either auto-triggered or forced), a few extra
files join the standard output set:

| File | Contents |
|------|----------|
| `rare_diagnostics_{outcome}.txt` | The diagnostics report shown above |
| `sensitivity_iv_re_{outcome}.rds` / `.txt` | The random-effects inverse-variance analysis (continuity correction 0.5, REML) |
| `method_comparison_{outcome}.xlsx` | The four-method sensitivity panel as a table; the `sm` column gives the effect measure |
| `method_table_{outcome}.rds` | The same panel as a tidy R object |
| `forest_rare_sensitivity_{outcome}.pdf` | Faceted sensitivity forest plot |

The sensitivity panel stacks four methods for each non-reference treatment:
**MH** (Mantel-Haenszel, no continuity correction, common-effect — the
primary), **NCH** (non-central hypergeometric), **IV-FE-CC**
(inverse-variance, fixed-effect, continuity correction 0.5), and **IV-RE-CC**
(inverse-variance, random-effects with the DerSimonian-Laird tau^2,
continuity correction 0.5). IV-RE-CC deliberately keeps DL rather than the
package-wide REML default: it is a pre-specified comparator that mirrors the
`pmatools` rare-event panel. Comparing the
primary MH estimate against the three references shows how sensitive the
conclusions are to the choice of method. All four rows are odds ratios.

### Treatments and studies left out

Mantel-Haenszel NMA cannot use an arm without events when no other study of the
same design (the same set of treatments) has events for that treatment. A
treatment with zero events in all its trials therefore disappears from the
primary analysis, together with trials that have no other comparison left.
nmatools lists these treatments, with their events, sample size and studies, in
`rare_diagnostics_{outcome}.txt` and at the end of `netmeta_{outcome}.txt`, and
the panel marks them "Treatment excluded (no usable events)". Report them in the
paper: "no events in N participants" is a result. When the excluded treatment is
the reference, the run stops and asks for another `reference.group`.

![Rare-event sensitivity forest](images/rare_sensitivity.png)
*Four-method rare-event sensitivity forest (MH / NCH / IV-FE-CC / IV-RE-CC),
one panel per non-reference treatment, with MH labeled as the primary method.*

---
Prev: [The NMA pipeline](03-nma-pipeline.md) · Next: [Transitivity](05-transitivity.md)
