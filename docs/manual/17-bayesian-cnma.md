[Manual home](README.md) › Bayesian component NMA

# 17. Bayesian component NMA — `bcnma_bin()` and `bcnma_cont()`

> [!WARNING]
> **The Bayesian component NMA functions (`bcnma_bin()`, `bcnma_cont()` and
> related helpers) are under active development.** A methodological review is
> in progress; defaults (priors, labelling of the heterogeneity parameter,
> handling of mean differences, reproducibility of `seed`) and outputs may
> change without notice. Do not use them for published analyses yet. The
> frequentist NMA tools in this package are not affected.
>
> Methodologists: the model equations, notation, review items and open
> questions are in the [review guide](../review/bcnma-review-guide.md).

A component network meta-analysis (cNMA) splits each treatment into the
components it is made of — for example the elements of a CBT-I package — and
estimates the effect of each component rather than of each whole treatment.
nmatools fits **Bayesian random-effects cNMA** in JAGS for binary outcomes
(`bcnma_bin()`, odds ratio) and continuous outcomes (`bcnma_cont()`, SMD or
MD), with three ways of handling interactions between components, optional
non-binary component values (doses), and arm-level effect modifiers of
specific components.

These functions were developed as the standalone package **bcnma**
([github.com/ykfrkw/bcnma](https://github.com/ykfrkw/bcnma)), which is now
superseded by nmatools. Function names are unchanged, but some arguments,
fields and **results** are not: read "Breaking changes / results change" in
[NEWS.md](../../NEWS.md) before you replace `library(bcnma)` with
`library(nmatools)` in an existing script. The rest of nmatools (the frequentist `netmeta` pipeline,
the GUI, and the visualizations) is independent of this chapter.

| Function | Outcome | Effect measure | Likelihood |
|---|---|---|---|
| `bcnma_bin()` | Binary | OR (log-OR in `d[k]`) | Binomial |
| `bcnma_cont()` | Continuous | SMD or MD | Normal (arm-level) |

## Requirements: JAGS, rjags, MCMCvis

Model fitting needs the **JAGS** system library and two R packages that
nmatools lists under *Suggests*, so they are not installed automatically and
nothing else in nmatools needs them:

1. Install JAGS from <https://mcmc-jags.sourceforge.io/> (on macOS also
   available via Homebrew: `brew install jags`).
2. Install the R packages:

```r
install.packages(c("rjags", "MCMCvis"))
install.packages("ggrepel")   # optional: non-overlapping labels in plot_interactions()
```

Without them, `bcnma_bin()` and `bcnma_cont()` stop at once with an error
naming what to install. The index helpers (`place()`, `which.place()`,
`all.interactions()`) and the methods for an already-fitted object work
without JAGS.

## Input data

Long format, **one row per arm per study**. The `treat` column lists the
components of each arm joined by `component_separator` (default `"+"`), and
`components` is the character vector of all component abbreviations (any
number; their order defines `d[1]`, `d[2]`, ...). Tokens of `treat` that are
not components — a placebo, waitlist or other label meaning "no active
component", or a label you deliberately do not model — go in `inactive`; any
token in neither `components` nor `inactive` is an error (earlier versions
silently ignored it). Arm 1 of each study (its first row in `data`) is the
within-study comparator, and every study needs at least two arms (a study
with a single row is an error).

How the columns are read:

- **Counts** (`event`, `n`) that are not whole numbers, for example imputed
  ones, are rounded to the nearest integer, with a message naming the studies
  (0.29 × 100 is 29, not 28).
- **Factors and text** in a numeric column are read by their labels; a value
  that is not a number (`"12*"`) is an error.
- **Missing outcome** (event count or mean): the arm is dropped with a
  warning and the other arms of the study are kept; a study left with fewer
  than two arms is dropped. The first remaining arm becomes arm 1.
- **Missing study id**, events above *n*, or *n* ≤ 0: an error.
- The **same treatment twice in one study** is analysed as two randomised
  arms, with a warning: combine duplicates and subgroups first.

| study | treatment_component | r | n |
|---|---|---|---|
| Smith2001 | se+sd+cr | 20 | 50 |
| Smith2001 | w | 10 | 50 |
| Jones2010 | se+sd+cr+th+sr+sc | 30 | 60 |
| Jones2010 | se | 15 | 55 |

For `bcnma_cont()` the outcome columns are `mean`, `sd`, and `n` instead of
`event` and `n`. Column arguments may be given unquoted (`studlab = study`) or
quoted.

The CBT-I component NMA dataset (Furukawa et al. 2024, *JAMA Psychiatry*) is
bundled as an example:

```r
library(nmatools)
library(dplyr)

dat_raw <- read.csv(system.file("extdata", "bcnma", "data_CBTICNMA.csv",
                                package = "nmatools"))
names(dat_raw)[1] <- "study"   # fix the BOM character in the first column name

dat <- dat_raw |>
  select(study, treatment_component, r, n) |>
  group_by(study, treatment_component) |>
  summarise(r = sum(r), n = sum(n), .groups = "drop")

components <- c("se", "sd", "cr", "th", "cw", "sr", "sc", "re", "pi",
                "w",  "ns", "he", "tg", "ind", "gp", "ff", "ae")
inactive <- "dt"   # coded in the data but not a component of the original analysis
```

A complete worked script is installed with the package:
`system.file("extdata", "bcnma", "example_CBTICNMA.R", package = "nmatools")`.

## Fitting a model

```r
fit <- bcnma_bin(
  data         = dat,
  studlab      = study,
  treat        = treatment_component,
  event        = r,
  n            = n,
  components   = components,
  inactive     = inactive,
  interactions = "ssvs",
  seed         = 42
)
print(fit)
```

For a continuous outcome:

```r
fit_cont <- bcnma_cont(
  data         = dat_cont,
  studlab      = study,
  treat        = treatment_component,
  mean         = mean_change,   # arm mean (e.g. change from baseline)
  sd           = sd_change,     # arm SD
  n            = n,
  components   = components,
  inactive     = inactive,
  sm           = "SMD",         # "SMD" (default) or "MD"
  pooled_sd    = "within",      # pool the SD over all arms (default) or "control"
  interactions = "ssvs",
  seed         = 42
)
```

With `sm = "SMD"`, each study's arm means and standard errors are divided by
the within-study pooled SD and multiplied by Hedges' small-sample correction
J = 1 − 3/(4 df − 1), so every within-study contrast is Hedges' *g* and
`d[k]` is on the SMD scale. The pooled SD is treated as known. With
`pooled_sd = "control"` the SD of **arm 1** — the first row of the study in
`data` — is used, so the data order defines the comparator. Every arm needs
a positive SD and *n*; a missing or non-positive SD is an error. Change
scores and final values are not distinguished: do not mix them on the SMD
scale without a deliberate choice. `sm = "MD"` keeps
the raw scale but centres each study's means on its arm 1 (an exact location
shift that the study baseline absorbs), and scales the default priors by the
median within-study pooled SD *s*: `d[k] ~ N(0, (10 s)^2)` and a half-normal
prior on the SD tau with scale *s* (instead of the log-normal prior on tau²
used for SMD and OR). The default priors of interactions (`eta_prior_sd`) and
effect modifiers (`prior_sd`, `slab_sd`, `spike_sd`) are multiplied by *s* as
well, so the results are the same whether the outcome is entered in minutes or
in hours. Values that you supply yourself are used as they are, in the unit of
the outcome. Supply `tau_prior = list(family = "half_normal_tau",
sd = ...)` or `list(family = "lognormal_tau2", meanlog = ..., precision =
...)` to override it; the prior used is stored in
`fit$model_settings$tau_prior`.

> [!IMPORTANT]
> **Heterogeneity prior for SMD: supply a published one.** The default,
> log-normal(−1, 0.8²) on tau², is a package default and not a published
> prior. Its median is tau² = 0.37 (tau = 0.61; 95% range of tau² 0.08 to
> 1.8). Rhodes et al. (2015) report a predictive median of 0.03 (95% range
> 0.0002 to 5.16) for a general setting and 0.058 for mental health outcomes
> of non-pharmacological interventions. With few studies the default therefore
> gives a larger tau and wider credible intervals than their priors.
>
> Their distributions are Student-t distributions with 5 df for log(tau²) and
> can be entered as `tau_prior = list(family = "log_t_tau2", location = ...,
> scale = ..., df = 5)`. Check the parameters against the online appendix
> first, because the printed article is not consistent: for the general
> setting, t(−3.44, 2.59², 5), the printed 95% range follows if 2.59 is a
> standard deviation, but not if it is the scale of a t distribution with 5 df
> (0.00004 to 25); and the entry for mental health outcomes of
> non-pharmacological interventions has location −3.85 with a median of 0.058,
> although exp(−3.85) = 0.021. For this reason nmatools does not offer these
> priors by name yet.

### Interaction models

| `interactions` | Model |
|---|---|
| `"none"` | Fully additive: a combination's effect is the sum of its components' effects. |
| `"ssvs"` (default) | Every estimable pairwise interaction gets a spike-and-slab (stochastic search variable selection, SSVS; George & McCulloch 1993) prior with prior inclusion probability `inclusion_prob` (default 0.5); the data decide which interactions matter. |
| `"ssvs_informative"` | Only interactions among `active_components` get SSVS priors; all others are fixed to zero. |

`"lasso"` and `"lasso_informative"` (and the argument `lasso_prob`) are
deprecated aliases kept for old scripts: the model is a spike-and-slab
mixture, not a lasso penalty. The fitted object stores the SSVS results as
`summary_ssvs`, `samps_ssvs` and `modifier_effects$ssvs` (formerly
`*_lasso`).

**Spike and slab scale.** `gamma[m] ~ N(0, eta^2)` in the spike and
`N(0, g eta^2)` in the slab, with `eta ~ half-normal(eta_prior_sd)`. At the
defaults (`eta_prior_sd = 1/sqrt(1000)`, `g = 100`) the prior slab SD
`eta * sqrt(g)` has median about 0.21 and 97.5th percentile about 0.71 on
the log-OR (or SMD) scale, and the same in units of the median pooled SD for
MD. These values decide what counts as a "large"
interaction: report a sensitivity analysis over `eta_prior_sd` and `g`.
`print()` shows the posterior slab SD.

In the JAGS code `eta` is the product `eta_prior_sd * sqrt(eta_radius2) *
eta_direction` with `eta_radius2 ~ dchisqr(3)` and `eta_direction ~ dunif(0,
1)`. This is the same half-normal prior (the length of a three-dimensional
standard normal vector times the cosine of its angle to one axis), written so
that the sampler can move `eta` both when the data say little and when they
say much about the interactions. With the direct form, `eta ~ dnorm(0, ...)
T(0,)`, JAGS 5 got trapped near `eta = 0` in networks with many component
pairs, and the SSVS results were then those of the additive model.

The additive model is always fitted as well, so `print(fit)` shows the
additive and the SSVS estimates side by side.

### Identifiability check

Before fitting, the within-study contrasts (arm *k* vs arm 1 of every study)
are stacked into a design matrix — component main effects first, then the
pairwise interactions — and its rank is computed by QR decomposition:

- A **main effect** with no within-study contrast, or aliased with other main
  effects, stops the fit with an error naming the components (its effect
  would be identified by the prior alone). Merge components that always occur
  together.
- An **interaction** whose components never occur together in an arm, or
  whose co-presence never varies within a study, is *not estimable*. It is
  fixed to `gamma = 0` and left out of the SSVS model.
- An interaction is *estimable* only if removing its column lowers the rank of
  the design. Otherwise it is *not separately estimable (aliased)*: the data
  identify only a sum of its effect and others. If A, B, C and A+B+C are
  observed but no pair, for example, the A-B, A-C and B-C interactions cannot
  be told apart. All members of such an **alias set** stay in the SSVS model,
  where the prior spreads the joint effect over them, so the result does not
  depend on the order of `components`. They are never listed as selected,
  whatever their inclusion probability.

`fit$identifiability` holds the full classification: `interaction_status` (one
row per pair, with the number of its alias set), `main_status` (main effects
can be aliased with interactions) and `alias_sets`. Warnings summarise both
groups.

For the CBT-I example (17 components, 136 pairs) the design has rank 121 of
153: 4 pairs are never co-present, 71 are estimable and 61 are aliased.
Keeping the aliased pairs shows the uncertainty honestly: full CBT-I
(se+sd+cr+th+sr+sc) vs nothing has an OR of 4.7 [1.2; 17]. Fixing 28 of them
to 0, a choice that depends on the order of `components`, would give
4.5 [1.5; 12].

### Key arguments

| Argument | Default | Description |
|---|---|---|
| `component_separator` | `"+"` | Separator in the `treat` column. |
| `inactive` | `NULL` | Tokens of `treat` that are not components. |
| `active_components` | `NULL` | Required for `"ssvs_informative"`. |
| `inclusion_prob` | `0.5` | Prior probability that an interaction is in the slab. |
| `eta_prior_sd` | `NULL`: `1/sqrt(1000)` (for MD × median pooled SD) | SD of the half-normal prior on the spike SD `eta`. |
| `g` | `100` | Spike-slab variance ratio (slab variance = `g` × spike variance). |
| `tau_prior` | `NULL`: log-normal `c(-1.67, 1/1.472^2)` on τ² (binary), `c(-1.0, 1/0.8^2)` on τ² (SMD), half-normal on τ with SD = median pooled SD (MD) | Prior on the between-study heterogeneity; log-normal priors are on the **variance** τ² (JAGS node `tau2`) and `tau = sqrt(tau2)` is reported as the SD. The binary and SMD defaults are package defaults labelled *not from a (verified) published category*: prefer a published, outcome-specific prior (Turner et al. 2015 for log-OR; Rhodes et al. 2015 for SMD, see the box above). Families: `"lognormal_tau2"`, `"half_normal_tau"`, `"log_t_tau2"`. |
| `n.chains`, `n.adapt`, `n.burnin`, `n.iter`, `n.thin` | `3`, `2000`, `5000`, `20000`, `1` | MCMC settings (4 chains are advisable for SSVS models). |
| `seed` | `NULL` | Random seed for reproducibility. |
| `component_values` | `NULL` | Optional component values (doses); see below. |
| `modifiers` | `NULL` | Optional arm-level effect modifiers; see below. |

## Results

```r
print(fit)                       # component effects, additive and SSVS models
print(fit, model = "ssvs")       # one model only
summary(fit)                     # adds the call, MCMC settings, modifier terms
forest(fit)                      # component OR (or SMD / MD) forest plot (ggplot2)
plot_interactions(fit)           # median gamma vs. inclusion probability
summarise_interactions(fit)      # data frame of all pairs, sorted by |gamma|
```

**Convergence.** For each model, `print()` reports the largest Rhat and the
smallest effective sample size (n.eff) over the parameter groups `d`,
`gamma`, `tau2`, `beta`, `eta` and the inclusion indicators `Ind` / `IndM`
(`fit$convergence`), and the fit warns when Rhat > 1.05 or n.eff < 400. When
`eta`, `gamma` or `Ind` miss these thresholds, `print()` shows a warning
**instead of** the table of selected interactions, and `selected` in
`summarise_interactions()` is `NA`: run longer chains before you interpret
anything from the SSVS model. The table of selected modifiers is headed by the
same warning. Rhat needs at least two chains. The posterior
inclusion probabilities of `summarise_interactions()` come with their Monte
Carlo standard error (`inclusion_prob_mcse` = sqrt(p(1 − p) / n.eff)).

**Model fit.** Every model monitors the total residual deviance `resdev`
(sum of the arm contributions of NICE DSU TSD2: binomial
`-2 (log L - log L_saturated)`, normal `(y - theta)^2 / se^2`); its posterior
mean should be close to the number of data points (arms) for a model that
fits. With at least two chains, pD (Plummer's) and DIC are computed with
`rjags::dic.samples()` (`n.iter` further iterations). `fit$model_fit` holds one
row per model and `fit$arm_deviance` the posterior mean residual deviance of
every arm; `print()` shows the summary line.

`forest()` is the `meta::forest()` generic, re-exported by nmatools; the
`bcnma_bin` and `bcnma_cont` methods return a `ggplot` object invisibly.

Each component row is the effect of that component against "component
absent", pooled over the network: log-OR and OR with 95% credible interval
(CrI) for `bcnma_bin()`, SMD or MD for `bcnma_cont()`; `tau (SD)` is the
between-study standard deviation and `tau2 (variance)` its square (the prior
is placed on `tau2`). For interactions, `inclusion_prob` is the posterior
probability that the interaction is non-negligible (values ≥ 0.5 are
conventionally "selected"), and `median_gamma` its size and direction:
negative means the combination works less well than the sum of its parts,
positive means better. If the additive and SSVS component estimates are
similar, interactions add little; if they diverge, prefer the SSVS model for
comparing combinations.

### Comparing combinations

`compare_combinations()` gives the posterior effect of combination A against
combination B, including the main effects, the interaction terms of the SSVS
model, and any effect modifiers:

```r
# Full CBT-I package vs. sleep hygiene only
compare_combinations(fit,
  combo1 = c("se", "sd", "cr", "th", "sr", "sc"),
  combo2 = c("se"))

# A combination vs. no component
compare_combinations(fit, combo1 = c("cr", "th", "sr"), combo2 = character(0))

# Additive model only (no interaction adjustment)
compare_combinations(fit, combo1 = c("se", "sd", "cr", "th"), combo2 = "se",
                     model = "additive")
```

Each comparison also prints a **predictive interval for a new study** —
every posterior draw of the effect plus one draw from N(0, tau²), i.e. the
common heterogeneity (`$prediction`, `$prediction_samples`; seeded with the
fit's seed) — and two notes when they apply: a combination that **no arm of
the data contains** is "extrapolated under additivity" (`$is_extrapolated`),
and component pairs that **never occur together in an arm** are listed
(`$never_copresent_pairs`). Such comparisons rest entirely on the additivity
assumption (and, for the SSVS model, on the interaction prior).

For the SSVS model a third note says when the comparison is **not determined
by the data alone** (`$depends_on_aliased`, `$aliased_terms`): it contains
effects that are not separately estimable, and the prior decides how their sum
is split. In the example above, A+B vs nothing is such a comparison; A+B+C vs
nothing is not, because that combination was observed.

The full posterior draws are returned in `$effect_samples`; the raw samples
are in `fit$samps_additive` and `fit$samps_ssvs` (columns `d[k]`, `ORd[k]`,
`gamma[k]`, `Ind[k]`, `tau`, `tau2`, ...). `place()`, `which.place()` and
`all.interactions()` map component pairs to interaction indices:

```r
k <- place("cr", "th", Nc = length(components), components = components)
quantile(exp(fit$samps_ssvs[[paste0("gamma[", k, "]")]]), c(0.025, 0.5, 0.975))
which.place(k, components)
```

### Checking additivity

`check_additivity(fit)` fits the **standard (full-interaction) NMA** — one
effect `dcomb[c]` per combination of components observed in an arm, with the
same likelihood, priors, heterogeneity prior, multi-arm correction, MCMC
settings and seed — and compares it with the additive model:

```r
additivity <- check_additivity(fit)
additivity                       # model fit table, discrepant combinations, worst arms
additivity$model_fit             # mean residual deviance, pD, DIC: additive / SSVS / standard
additivity$combinations          # standard vs additive effect of every combination
additivity$arm_deviance          # per-arm residual deviance, additive minus standard
bcnma_model_code(fit, "standard")
```

The reference combination is the arm with no component (all tokens
`inactive`) when there is one, otherwise the most frequent combination.
`is_discrepant` flags combinations whose standard and additive 95% CrIs do not
overlap. A clearly lower DIC or residual deviance for the standard model, or
arms whose deviance rises under additivity, point to interactions or to a
violation of the additivity assumption (the cNMA analogue of incoherence).
Fits with effect modifiers are not supported (refit without `modifiers`).
DIC and the per-arm deviance need at least two chains.

## Component values (doses) and effect modifiers

Two optional arguments extend the linear predictor. With both left at `NULL`
the model is the plain cNMA above. For arm *k* of study *i* (arm 1 is the
comparator):

```
mean[i,k] = sum_j d[j]     * (x[i,k,j] - x[i,1,j])
          + sum_q beta[q]  * (z[i,k,q] - z[i,1,q])
          [+ sum_m gamma[m] * (xint[i,k,m] - xint[i,1,m])   SSVS model only]
```

so a component with value *x* (dose) and modifier code *z* contributes
`d[j] * x + beta * z` to an arm (`x` = 1 for plain presence).

### `component_values`

A numeric matrix (or data frame) with `nrow(data)` rows in the order of
`data` and column names exactly equal to `components` — for example the
number of sessions of each component. It replaces the 0/1 indicators parsed
from `treat`, so `d[j]` becomes the effect **per unit** of component *j*
(linear dose-response **through zero**: the effect of value *x* is
`d[j] * x`, with no separate effect of presence). The `treat` column is still
required; a warning is given when a column is zero in every arm or when the
values and the `treat` label disagree on presence. SSVS interactions and
effect modifiers act on **presence** (value ≠ 0), not on the dose; a
dose × modifier option is not available.

### `modifiers`

A list of specifications, each adding terms that modify the effect of one or
more components according to an arm-level covariate:

```r
modifiers = list(
  list(column     = "proficiency",      # arm-level column of `data`
       components = c("th", "cr"),      # one term per component (and level step)
       type       = "continuous",
       center     = 3,                  # default: mean over arms with the component
       prior_sd   = 1,                  # beta ~ N(0, prior_sd^2) per covariate SD; default 1
                                        # (MD: 1 x median pooled SD)
       label      = "prof"),            # name in outputs and in `at` (default: column)
  list(column     = "therapist_level",
       components = "th",
       type       = "ordinal",
       levels     = c("trainee", "certified", "expert"),   # lowest first; required
       monotone   = "increasing",       # "none" (default), "increasing", "decreasing"
       label      = "skill")
)
```

| Type | Terms per component | Code where the component is present | Meaning of `beta` |
|---|---|---|---|
| continuous | 1 | (value − `center`) / *s* | Change in the component effect per covariate SD (sampled); reported per original unit and per SD. |
| ordinal (*L* levels) | *L* − 1 | term *l*: 1 if level ≥ *l* + 1 (cumulative coding) | Increment from level *l* to *l* + 1. |

Continuous covariates are **standardised internally**: *s* is the SD of the
covariate over the arms where the component is present, so the default prior
`beta ~ N(0, 1)` means "a change of about one log-OR (or one SMD) per covariate
SD is plausible but large", whatever the covariate's unit. Ordinal increments
also get `N(0, 1)` by default. For mean differences (`sm = "MD"`) the default SD
is 1 × the median pooled SD of the outcome, so a change of one outcome SD per
covariate SD; a `prior_sd` that you supply is taken in the unit of the outcome.
`monotone = "increasing"` gives every ordinal
increment a half-normal prior (`"decreasing"` the mirror image). `NA` in the
covariate is allowed only in arms where the modified component is absent.

For every term the output reports the number of studies whose within-study
contrast informs `beta` (`studies`), and a warning is given when the
posterior SD of `beta` exceeds half its prior SD (the result is then mostly
prior; it is also marked "prior-dominated" in the table).

### Selecting modifiers (spike and slab)

`selection = "ssvs"` in a modifier specification adds **one** inclusion
indicator `IndM[g]` per (modifier, component) — shared by all ordinal steps of
that modifier for that component — so it answers "is there any modification
of this component's effect?":

```r
list(column = "therapist_level", components = "th", type = "ordinal",
     levels = c("trainee", "certified", "expert"),
     selection      = "ssvs",
     inclusion_prob = 0.5,    # prior P(modification present)
     slab_sd        = 0.5,    # beta ~ N(0, 0.5^2) per level step (or per covariate SD)
     spike_sd       = 0.01)   # beta ~ N(0, 0.01^2): "practically no modification"
```

In JAGS, `IndM[g] ~ dbern(inclusion_prob)` and every beta of the group is
`IndM[g] * beta_slab + (1 - IndM[g]) * beta_spike`, with separate nodes for the
slab and the spike value (see `bcnma_model_code()`), so that the indicator can
switch even when it is shared by several ordinal steps. For MD the defaults of
`slab_sd` and `spike_sd` are multiplied by the median pooled SD. Both
are on the code scale: log-OR (or SMD / MD) **per covariate SD** for continuous modifiers (standardised
internally) and **per level step** for ordinal ones. `fit$modifier_selection`
and `print()` give the posterior probability that a modification is present,
its Monte Carlo SE and the Bayes factor (posterior odds / prior odds; reported
as a bound, `<` or `>`, when every draw is in the spike or in the slab). The
Bayes factor depends on `slab_sd` (Lindley's paradox: a wider slab favours
"no modification"), so report a sensitivity analysis over `slab_sd`.
Selection cannot be combined with `monotone` (error): a truncated prior has no
mass on the other sign and pushes the posterior away from 0.

### Interpretation

- **`d[c]` of a modified component is its effect at the center** (continuous)
  **or at the reference, lowest level** (ordinal), not an average over the
  covariate. The effect at value *v* is `d[c] + beta_unit * (v - center)`
  (`beta_unit` = beta per original unit); at ordinal level *m* it is `d[c]`
  plus the increments below *m*.
- `beta` is on the log-OR scale for `bcnma_bin()` — `exp(beta)` is printed as
  a **ratio of ORs per unit** — and on the SMD / MD scale for `bcnma_cont()`
  (not exponentiated).
- Results are in `fit$modifier_terms` (term definitions, center, scale,
  studies informing each term) and `fit$modifier_effects$additive` / `$ssvs`
  (per unit and per SD posterior median and 95% CrI, posterior / prior SD,
  prior-dominance flag); `print()` shows them with a caveat line under every
  modifier table, and `summary()` adds the term definitions.
- `compare_combinations()` accepts named numeric combinations (component
  values, e.g. `c(th = 2, se = 1)`) and evaluates modified components at
  `at = list(label = value)`. Both combinations use the same `at`; modifiers
  not named are evaluated at their center / reference level.

```r
fit_mod <- bcnma_bin(
  data = dat, studlab = study, treat = treatment_component, event = r, n = n,
  components   = components,
  inactive     = inactive,
  interactions = "none",
  modifiers    = list(
    list(column = "therapist_level", components = "th", type = "ordinal",
         levels = c("trainee", "certified", "expert"), monotone = "increasing",
         label = "skill"))
)
fit_mod$modifier_effects$additive

# 'th' delivered by an expert vs. no component
compare_combinations(fit_mod, combo1 = "th", model = "additive",
                     at = list(skill = "expert"))
```

Section 6 of the bundled `example_CBTICNMA.R` uses programme duration as a
continuous modifier of sleep restriction.

### Testing for no effect modification

To show that a component works about equally well across a covariate (e.g.
provider proficiency), estimate how large the modification could be and
compare it with a margin fixed **before** looking at the results:

- **Primary analysis: linear score + ROPE.** Code the covariate as a
  continuous (or equally spaced numeric) modifier and run
  `modifier_equivalence(fit, label, margin = ...)` (or `margin_ratio = 1.25`
  for binary outcomes). It summarises the difference in the component's
  effect between the highest and lowest modifier value — `beta_unit × (max −
  min)` over the observed range (or `from` / `to`), or for an ordinal
  modifier the sum of the increments (the largest difference between any two
  levels is also reported) — as P(|difference| < margin), P(difference >
  margin), P(difference < −margin), the posterior median and 95% CrI, and a
  verdict: "equivalent" when P(inside) > `threshold` (default 0.9),
  "modification (higher / lower at top)" when a tail exceeds it, otherwise
  "inconclusive".
- **Sensitivity analyses:** an unconstrained ordinal coding (one increment
  per step, `monotone = "none"`) and modifier selection (`selection =
  "ssvs"`, reporting P(modification present) and the Bayes factor over a range
  of `slab_sd`).
- **Do not use `monotone` constraints when the hypothesis is "no
  modification".** A half-normal prior on each increment has no mass on the
  other sign, so every increment's posterior is pushed away from 0 and the sum
  of increments can never be centred at 0: the constraint manufactures a
  modification. (For the same reason `selection = "ssvs"` refuses
  `monotone`.)

Both summaries rest on between-study variation in the covariate and are
observational.

```r
fit_prof <- bcnma_bin(..., interactions = "none",
                      modifiers = list(list(column = "proficiency", components = "th",
                                            type = "continuous")))
modifier_equivalence(fit_prof, "proficiency", margin_ratio = 1.25)
```

### Caveat: between-study (ecological) information

When the covariate takes the same value in every arm of a study — typical of
a provider's proficiency or a study-level programme duration — `beta` is
identified only by how the component's within-study contrast varies **across
studies**. Such estimates are observational: they are open to ecological bias
and to confounding by other study characteristics, even though the component
effects themselves rest on randomised contrasts. The fitting functions print
a note to this effect whenever modifiers are used. A term whose within-study
contrast is zero in every study (for example, the component appears in all
arms at the same level) is not identifiable; a warning is given and its
posterior is the prior.

## Coverage and priors

`component_coverage(fit)` counts, for every component and every component
pair, the studies and arms that contain it and the studies in which it
differs between arms (the within-study contrasts that inform its effect),
together with the identifiability status of each pair. `fit$priors` lists
every prior used (component effects, baselines, heterogeneity, SSVS, effect
modifiers) with its source; `summary(fit)` prints it.

## Assumptions and checks

| Assumption | What it means | How to check it here |
|---|---|---|
| **Additivity** | The effect of a combination is the sum of its components' effects (plus, in the SSVS model, the selected pairwise interactions). | `check_additivity(fit)`: DIC / residual deviance of the additive vs the standard full-interaction NMA, per-combination discrepancies, arms whose deviance rises under additivity; compare the additive and SSVS estimates. |
| **Common heterogeneity** | One between-study variance tau² for every contrast (as in the standard random-effects NMA of TSD2). | Inspect `tau (SD)`; per-arm residual deviance (`fit$arm_deviance`); refit subsets of the network if tau² is expected to differ (e.g. by control type). |
| **Transitivity of component effects** | A component has the same effect whatever it is added to and whatever the control (waitlist, placebo, usual care), i.e. effect modifiers are balanced across comparisons. | Compare study characteristics across comparisons; use `inactive` and components (e.g. `w`) to represent control types explicitly; explore suspected modifiers with `modifiers` (between-study, observational). |
| **Identifiability** | Every component has a within-study contrast; interactions are estimable only where combinations vary within studies. | Automatic check before fitting (`fit$identifiability`); `component_coverage(fit)`. |
| **Prior sensitivity** | Results do not hinge on the default priors. | Refit with other `tau_prior` (e.g. a Turner / Rhodes category for the outcome), `eta_prior_sd`, `g`, `inclusion_prob` and modifier `prior_sd`; report the defaults from `fit$priors`. |
| **Convergence** | The MCMC output represents the posterior. | `fit$convergence` (Rhat ≤ 1.05, n.eff ≥ 400 for d, gamma, tau2, beta, eta, Ind, IndM), at least two chains; MCSE of inclusion probabilities. |

## Reporting checklist

How the outputs map to the PRISMA extension for NMA (PRISMA-NMA) and to the
CINeMA domains. Report the model code (`bcnma_model_code()`), the priors
(`fit$priors`), the MCMC settings and seed (`fit$mcmc_settings`, `fit$seed`).

| Item | PRISMA-NMA / CINeMA | Output |
|---|---|---|
| Network geometry (components, combinations, contrasts) | PRISMA-NMA network geometry (S3, 21) | `component_coverage(fit)`, `fit$identifiability` |
| Model description, priors, software | PRISMA-NMA methods: synthesis (14), S1 | `bcnma_model_code(fit, ...)`, `fit$priors`, `fit$mcmc_settings`, `fit$seed` |
| Assessment of model fit and convergence | PRISMA-NMA methods / results (14, 21) | `fit$model_fit` (resdev, pD, DIC), `fit$convergence` |
| Inconsistency / incoherence → **additivity** | PRISMA-NMA S2, 23; CINeMA *incoherence* | `check_additivity(fit)`; additive vs SSVS estimates; `summarise_interactions(fit)` |
| **Heterogeneity** | PRISMA-NMA 23; CINeMA *heterogeneity* | `tau (SD)`, `tau2 (variance)`; predictive intervals from `compare_combinations()` |
| Imprecision | CINeMA *imprecision* | 95% CrIs from `print()` / `compare_combinations()` |
| Indirectness / extrapolation | CINeMA *indirectness* | "extrapolated under additivity" and never co-present pairs in `compare_combinations()` |
| Effect modifiers / subgroup analyses | PRISMA-NMA S4 (additional analyses) | `fit$modifier_effects` (with studies informing each beta and the ecological caveat) |
| Sensitivity analyses | PRISMA-NMA 16, 24 | Refits with alternative priors (see *Assumptions and checks*) |

## References

- Furukawa Y, Sakata M, Yamamoto R, et al. Components and delivery formats of
  cognitive behavioral therapy for chronic insomnia in adults: a systematic
  review and component network meta-analysis. *JAMA Psychiatry*.
  2024;81(4):357–365. https://doi.org/10.1001/jamapsychiatry.2023.5060
- Turner RM, Jackson D, Wei Y, Thompson SG, Higgins JPT. Predictive
  distributions for between-study heterogeneity and simple methods for their
  application in Bayesian meta-analysis. *Stat Med*. 2015;34(6):984–998.
- Rhodes KM, Turner RM, Higgins JPT. Predictive distributions were developed
  for the extent of heterogeneity in meta-analyses of continuous outcome data.
  *J Clin Epidemiol*. 2015;68(1):52–60.
  https://doi.org/10.1016/j.jclinepi.2014.08.012
- Carlin BP, Chib S. Bayesian model choice via Markov chain Monte Carlo
  methods. *J R Stat Soc B*. 1995;57(3):473–484.
- George EI, McCulloch RE. Variable selection via Gibbs sampling. *J Am Stat
  Assoc*. 1993;88(423):881–889.

The SSVS approach for component NMA was developed with conceptual guidance
from Orestis Efthimiou.

---
Prev: [16. Function reference](16-function-reference.md) · Next: [Manual home](README.md)
