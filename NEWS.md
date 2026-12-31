# nmatools 0.3.1 (development)

* **Bundled W2I data corrected.** In `w2i_trials` and `load_w2i()`, the columns `n_dropout`,
  `r_pt` and `n_dropout_pt` did not match the review's analysis data
  (<https://github.com/ykfrkw/W2I>) and gave results that differ from the publication (Furukawa
  et al. 2024). They now hold the review's data. `n`, `r`, `rob` and all long-term remission
  results are unchanged. Re-run anything that used the other three outcomes.
    - `load_w2i("post_treatment")` is new: the 13 trials of the published analysis of remission
      at post-treatment. `build_w2i_netmeta("remission_pt")` uses them.
    - `build_w2i_netmeta()` leaves Vallieres2005 out of the dropout outcomes, as the publication
      did: two of its three arms have no dropouts.

* **Bundled CINeMA report corrected.** `w2i_cinema_path()` now returns the ratings published with
  the review (Furukawa et al. 2024, online appendix). The file held a later export with other
  ratings: confidence was "High" for CBT-I vs combination (published: "Moderate") and "Moderate"
  for CBT-I vs pharmacotherapy (published: "High"), heterogeneity for combination vs
  pharmacotherapy was "Some concerns" (published: "No concerns"), and the reasons for
  downgrading were missing. Figures and tables coloured with this file change; estimates do not.

* The `cinema()` app, corrected results. **Ratings and estimates can differ from those of
  earlier versions; re-run assessments made with 0.3.0 or before.** The rules were checked
  against the source of the official CINeMA and ROB-MEN applications.
    - Networks with multi-arm studies: the REML / ML heterogeneity variance now accounts for the
      correlation between contrasts of the same study. It used to depend on the reference
      treatment (bundled example: 0.190, 0.075 or 0 instead of 0.102). This changes random-effects
      confidence and prediction intervals. Networks of two-arm studies, DL, and common-effect
      estimates are not affected.
    - Imprecision and Heterogeneity count the official lines: no effect, and the clinically
      important effect in the opposite direction. Crossing the threshold on the estimate's own
      side was counted as a concern before, and Heterogeneity did not count crossing no effect.
    - A clinical threshold below 1 for a ratio (such as 0.8) works like its inverse. It used to
      switch the Heterogeneity check off.
    - Incoherence with a side-splitting p-value of 0.10 or less counts the zones on which the
      direct and indirect intervals agree (both reach the zone, or neither does), as the
      official application does. Only zones reached by both were counted, so two intervals on
      the same side of the range of equivalence were rated "Major concerns" instead of
      "No concerns". Ratings stay the same or become milder.
    - Common-effect model: Incoherence, the exported league table and the P-score order use the
      common-effect results; they used the random-effects ones.
    - Within-study bias and Indirectness split a contribution over studies by their weight in the
      network model (with tau^2 and multi-arm adjustment), as `netcontrib(study = TRUE)` does.
    - The sensitivity-based rule for within-study bias aligns effects when studies list a pair
      in different orders.
    - ROB-MEN network meta-regression: the common slope acts against the reference with the right
      sign, and the covariate of a multi-arm study uses the adjusted variances, as the official
      application does.
    - Participants of a multi-arm study are counted once in "Total N" and the network graph.
    - A missing risk-of-bias or indirectness rating is no longer read as low. Without the column
      every study counted as low, so the suggested confidence could be too high; an uploaded
      study with a blank rating was left out of the analysis without a message, and a blank in
      `cinema(data = )` counted as "some concerns". Such studies now stay in as "not rated".
      Where their rating could change the judgement, the comparison is "Not assessed" for that
      domain and gets no suggested confidence until you judge it.
* `pdftools` is now installed with the package. Without it, PDF figures were neither trimmed nor
  sized to their content, and tall forest plots were not split into A4 pages (only a warning
  was shown).
* The {netmetaviz} CSV of the `cinema()` app gives each comparison its own reason for the
  confidence rating. The reason of the first comparison was written in every row, or no reason
  at all when the first comparison had none. Ratings were right; Word and Excel were not affected.
* New screen in the `cinema()` app, **Several outcomes**: collect the analyses of two or more
  outcomes and make a Kilim plot, a Vitruvian plot and a league table of up to four outcomes,
  coloured by CINeMA confidence or by p-value.
  Outcomes and treatments are reordered by drag and drop. The list can be saved and loaded.
  `vitruvian()` has a new argument `reference_first`; with `FALSE` the reference panel can
  stand anywhere, and `kilim(sort_by = "custom")` also places treatments found only in later
  outcomes. `patchwork` is now installed with the package.
    - The risk with the reference treatment and the pooled SD are now estimated from the data in
      every network. Without multi-arm studies, or with the DL estimator, the screen said
      "No arm data" and asked for a value. No estimate changes.
* The `cinema()` app no longer stops with "object 'allstudies' not found" when two arms of a
  multi-arm study have no events (such as Vallieres2005 in the W2I dropout data). The comparison
  of these arms gets the 0.5 continuity correction that the study's other comparisons already
  have, and the data screen names the study. Other studies and analyses do not change. Two-arm
  studies without events are still left out. `build_w2i_netmeta()` still leaves Vallieres2005 out
  of the dropout outcomes, as the publication did, so its estimates differ from the app's.
  `netmetawrap()` and `run_nma_batch()` stopped on the same data ("wrong number of comparisons")
  and now follow the same rule, also in the rare-event sensitivity analyses.
* The `cinema()` app has a footer with its version and a link to a public form for problems.
  The link carries the version only.

# nmatools 0.3.0 (development)

* **Frequentist NMA, corrected results.** Some `netmetawrap()`, `run_nma_batch()` and
  `build_w2i_netmeta()` results change. Analyses to run again:
  - *Binary outcome with a zero cell, inverse variance* (the default unless the rare-event
    workflow is active): the continuity correction is now 0.5 instead of 0.001, which gave
    studies with a zero cell almost no weight. A warning names the studies, and
    `zero_cells_*.txt` and `zero_cell_comparison_*.xlsx` add a Mantel-Haenszel comparison.
    Nothing changes without zero cells. To reproduce old numbers:
    `netmeta_args = list(incr = 0.001)`.
  - *`run_nma_batch()` with both a shared and a per-outcome `data`*: the per-outcome `data` now
    replaces the shared one. The columns were mixed, which could double the sample size.
    Old numbers cannot be reproduced and should be discarded.
  - *Rare-event workflow with `sm = "RR"`*: the primary result was an odds ratio. Now
    `rare_events = "auto"` keeps the inverse-variance analysis and warns, and `"always"` stops
    with an error. To reproduce old numbers: `sm = "OR"`. The sensitivity table has an `sm`
    column, and one plot heading never covers two effect measures.
  - *Several rows with the same study and treatment*: rows with missing data are dropped before
    pooling, with a warning, so they no longer remove a complete arm. Pooled arms are named in
    a warning. Factor columns are converted by label (they became level numbers), and text
    that is not a number is an error.
  - *P-scores computed from a saved binary inverse-variance object* (`netrank(readRDS(...))`,
    `color_league()` / `kilim()` with `sort_by = "pscore"`): with the default
    `small.values = "undesirable"` the ranking was reversed, because the object did not keep
    the direction. Estimates were right. To rank an old file correctly:
    `netmeta::netrank(x, small.values = "undesirable")`.
  - *Forest plot order for continuous outcomes with `small.values = "undesirable"`*: the worst
    treatment was on top; now the best one is, as for every other outcome.
  - *Model names in figures*: Mantel-Haenszel and other common-effect analyses were labelled
    "(Random Effects Model)", and their netpairwise forest had no pooled estimates. Both now
    follow the fitted model.
  - *`build_w2i_netmeta()`*: the REML tau^2 ignored the covariances within multi-arm trials and
    depended on the reference treatment. For `"remission_lt"` it is now 0.1021 for every
    reference (0.0753 before with Pharmacotherapy), and CBT-I vs Pharmacotherapy is OR 1.99
    [1.15; 3.44] (1.95 [1.15; 3.28] before), the same as `netmetawrap()`. The other three
    outcomes are unchanged.
  - *Automatic switch to Mantel-Haenszel*: the rule is unchanged, but its exact conditions are
    now documented (one zero arm is enough when the event rate is below 5%). The random-effects
    inverse-variance result is saved as well (`sensitivity_iv_re_*`), and treatments or studies
    that Mantel-Haenszel cannot use are listed in the saved text files.
  - Documentation: `sm = "SMD"` is Cohen's d, not Hedges' g; the league table layout is described.
* `kilim()` and `vitruvian()` can colour by CINeMA confidence rating: add `cinema` (a report) to
  every outcome and set `palette = "pastel"`, `"classic"` or `"colorblind"`. The p-value gradient
  stays the default.
* Tables and figures, corrected numbers. Outputs made with earlier versions can
  differ; please remake them.
  * Control event rate estimated from the data (`vitruvian()`, `part_context()`
    without a numeric `cer`): the control arm of a trial with k arms was counted
    k-1 times. It now counts once, so absolute risks, bars and risk-difference
    groups change (bundled long-term remission data: 22.5% -> 26.7%). The pooled SD
    estimated for MD outcomes likewise takes one value per trial. Studies left out
    of the network (`subset =`) no longer enter either estimate.
  * `n_total` and `n_quality` in `min_context()` and `part_context()`, and node size
    in `color_netgraph()`: each trial arm is counted once. Totals become smaller in
    networks with multi-arm trials, and a quality tier can drop. `color_netgraph()`
    no longer stops when a comparison exists only in a study left out by `subset =`.
  * `part_context(small_values = "desirable")`: `abs_effect` is now positive for a
    benefit, as the help page always said, and `thresholds` are read on that scale.
    The sign of `abs_effect` changes; groups change when the thresholds are not
    symmetric around 0. Rows are sorted by `abs_effect`.
  * `color_forest()`: colours follow the treatment, also with `sortvar` and for
    networks fitted with `netmeta(seq = )`.
  * `kilim()`: IRR, ROM and DOR are back-transformed (they were printed as logs).
    Two outcomes with the same `name` now stop with an error; before, both columns
    showed the second outcome.
  * `table_min_context(quality_col = "n_quality")`: row labels show the
    `n_thresholds` used, not always 100 and 400.
  * `vitruvian()`: value labels follow `digits` (default 1, so "28.0%" instead of
    "28%"; use `digits = 0` for whole numbers). "%" appears on absolute risks only;
    HR is shown as a ratio, and MD/SMD as they are.
  * `color_league()`: with `palette_type = "SchneiderThoma2026"` and an asymmetric
    `trivial_range`, the lower-left colours now match the effect shown in the cell.
    `separator = "-"` no longer removes minus signs, and `bracket = "["` works.
  * Colours for p = 0 (extremely small p-values) keep their direction, and the
    "p = 0.01" tick on the harmful side of the p-value legend is in its place.
  * New argument `min_context(rule = )`. The default `"all"` keeps the current
    grouping, which is stricter than GRADE; `"any"` applies the GRADE rule (better
    than at least one other treatment of the group). The manual now cites the right
    paper for the minimally contextualised framework.
* Fourth UI round (owner feedback): the CINeMA judgement rule for within-study bias
  and indirectness is confirmed first, in the right panel; suggested judgements
  show the same coloured badge as confirmed ones; Low is yellow everywhere (one
  colour mapping); within-study bias and incoherence get interval charts (all vs
  without high risk of bias; network, direct, indirect); the forest plot marks the
  two confidence tiers; the network graph gets a "Line and node size" slider; the
  stage is now called "CINeMA / ROB-MEN"; domain tabs and headers no longer
  overlap or break mid-word at narrow widths.
* The `cinema()` app, second UI round (2026-12-18; independent re-score 61 -> 87 of 100). Every
  judgement uses one input: a row of buttons, with number keys and Enter, in CINeMA and ROB-MEN alike.
  Domains 1 and 3 need no rule confirmation while the default rule is kept. Indirectness, Imprecision,
  Heterogeneity and Incoherence open with one button that accepts the rule's suggestions for every
  comparison; row by row stays available, and changed rows are never overwritten. The Review list
  follows the domain order (Within-study bias first) with a "Next" button on the current item, and
  the confidence table appears once the domains are confirmed, with "Accept all suggested". The four
  review-wide ROB-MEN questions start unanswered. Confirm shows "Calculating..." in the panel. Reference
  treatment, model and "Small values are" sit on the Data screen. Upload errors name the cause and the
  fix. Figures: a confidence colour legend, the league table's direction, "Confidence, then P-score
  (reversed)" in two tiers (High/Moderate, then Low/Very low), and the forest plot uses the shared
  palette. Fixed: with "Small values are harmful", P-score orders put the worst treatment first.
  At 900 px the comparison and Confidence columns stay visible and the panel no longer overlaps.
* The `cinema()` app, UI audit fixes (2026-12-18). Pressing Run when judgements exist now asks first, with
  Cancel, "Save judgements first" and "Run and clear"; the text says which judgements are cleared
  (CINeMA domains and rules) and which stay (Reporting bias, marked to recheck, when the treatments
  and comparisons are the same). It used to ask after they were gone. The Load judgements button
  no longer hides the text next to it, the Close button of the keyboard shortcuts window works
  with the mouse, and the page has `lang` and a title. Progress is shown in two places only (the
  stage bar and the domain tabs): "n of N done", "Step n of N" and the counts in table headings
  are gone, and the ROB-MEN screen uses "Part A" and "Part B" instead of "Step 1" and "Step 2".
  Labels such as `TE_all`, `TE excl. high-RoB` and "D4/D5/D6" are written out. The Confirm button
  stays visible in the right panel on a 1300 x 800 screen, and below 1100 px wide the panel moves
  below the table instead of covering it. README rewritten for the current screens; the Bayesian
  functions are marked experimental there.
* The `cinema()` app, every Review tab now works like the staged Reporting bias screen: Within-study
  bias, Indirectness, Imprecision, Heterogeneity, Incoherence and Confidence show their results and
  a status in a read-only table, and each comparison is confirmed in the right panel (evidence,
  then the judgement with the suggestion selected, then Confirm, which opens the next unconfirmed
  row). Domains 1 and 3 ask for their rule once before the rows; δ stays in Advanced settings. A
  value other than the suggestion needs a reason ("Confirm with change"). A new rule or δ, or a
  changed judgement in any domain for Confidence, sends the affected rows back to "check again".
  With the suggestions the whole review can be completed with Enter; "Next: Figures & export"
  follows Confidence. "Accept all suggested", "Set all ratings to..." and the per-cell detail page
  are gone; a cell in the summary table opens its domain tab at that comparison. The review list
  has one step per domain, and each domain tab shows "n of N confirmed" or a tick.
* Behaviour change: "Save judgements" / "Load judgements..." moved above every Review screen and
  save all domains and Confidence in one file (review file version 2). Version 1 files (Reporting
  bias only) still load. A file is loaded only when every part of it passes the checks, and a
  new run offers to save the judgements before it clears them.
* Behaviour change: the inflation threshold of the sensitivity-based within-study bias rule moved
  from the Domain 1 tab to Advanced settings, next to δ.
* The `cinema()` app, Reporting bias (ROB-MEN) screen rebuilt in stages: four review-wide questions,
  then step 1 (missing results in each comparison), then step 2 (risk of bias in each estimate),
  then "Next" to the next CINeMA domain. Tables show results and a status (not yet confirmed,
  confirmed, confirmed with a change, recheck); every judgement is made in the right panel, which
  asks Q1 and Q2 only when studies are missing, shows Egger's test and the funnel plot as support
  when k >= 10, and asks for a reason when a value differs from the suggestion. With the defaults
  the whole screen can be completed with Enter. Domain tabs show what is left in each domain.
  "Save judgements" downloads the judgements as JSON and "Load judgements..." restores them, listing
  rows that do not match the current data. `jsonlite` is now imported.
* The `cinema()` app, feedback round of 2026-12-18: the review list "Needs your judgement" now
  shows "n of N done", ticks answered steps and opens the next step automatically; Figures &
  export warns above everything while the review is open; the settings drawer closes on an outside
  click or Esc and returns focus; the clinically important effect size δ, the reference treatment,
  the model and the direction of the outcome moved from the Data screen and the review screens into
  one place (Advanced settings); the bundled demo starts with Pharmacotherapy as reference and
  "smaller values are undesirable"; the network graph follows the rotation slider while it is
  dragged (about 15 redraws per second; one redraw after a pause with reduced motion); the
  "Please cite" list now starts with nmatools itself (`citation("nmatools")`).
* The `cinema()` app now highlights keyboard focus, enlarges small click targets
  and respects reduced motion. Calculations lasting over 300 ms show a progress
  bar and a “Calculating…” message while outputs being updated dim.
* Behaviour change: an NMA estimate counts as "indirect" when no study compares the two
  treatments directly. Before, every estimate was treated as mixed (netsplit() lists every pair,
  also pairs without studies), so the indirect-only branches of the ROB-MEN rating never applied.
  The CINeMA screens use the same check.
* Behaviour change: the contribution matrix behind ROB-MEN and the CINeMA domains is the one of
  the model you analyse (common or random effects), as in the official ROB-MEN app. A common-effect
  analysis used the random-effects matrix before.
* Behaviour change: your own choice of the overall pairwise judgement (column 3 of the Pairwise
  Comparisons Table) now feeds the biased contribution, the indirect-evidence bias and the
  ROB-MEN rating, as in the official app. Later changes to columns 1 and 2 keep your choice and
  mark the comparison provisional, so the ratings return to the review list; "auto" in the
  column header copies the proposals again.
* Behaviour change: blank within- and across-study judgements stay blank instead of counting as
  "No bias detected", and a blank or undirected pairwise judgement no longer makes an
  indirect-only estimate Low risk.
* Behaviour change: Group B comparisons (studies exist but did not report the outcome) now get an
  across-study judgement from the review-wide answers, as in the official app.
* The Tables bundle adds the Pairwise Comparisons Table as a CSV with the columns and codes of
  the official ROB-MEN download.
* A substantial contribution favouring one treatment now names that treatment ("favouring
  CBT-I") on the screen and in the ROB-MEN exports.
* Behaviour change: the small-study-effects meta-regression treats a multi-arm study as
  correlated contrasts against its baseline arm, with the study's pooled variance as covariate,
  as the official app does. Before, every pair of arms counted as a separate study.

* Reporting bias counts fill themselves: studies in your long-format data whose outcome is left blank are kept out of the analysis and counted as "Studies in review" (next to "Reported studies") for every comparison. A number you type still wins until you load different data, and the Data screen's summary line says how many such studies were found.
* Figures & export is rebuilt: pick a figure (league table, forest plot or network graph) on the
  left, tune its settings under the preview, and take everything out with one Download ZIP button
  from four bundles (Tables, Figures, Decision log, Reproducibility). A "Stuck? Tell us in one
  line" link opens a short issue form.
* Reporting bias on the Review screen now has the two confirmation steps of the official ROB-MEN
  app. After the missing-evidence answers, "Ratings for each comparison" lists every estimate
  with its evidence, biased contribution, small-study effects and rating, marks suggested
  evaluations and shows how many ratings a 10 or 20 pp threshold would change. One review item,
  "Check the reporting bias ratings for N comparisons", replaces the item for provisional rows;
  "Confirm ratings" logs one decision per comparison and can be undone. Changing a
  missing-evidence answer asks for the ratings again.
* Behaviour change: Egger's test no longer overrides the review-wide answers. The answers decide
  across-study bias for every comparison; with 10 or more studies Egger's p is shown as supporting
  information, and p < 0.05 with no bias from the answers flags the row for a closer look.
* Behaviour change: when the network meta-regression cannot be estimated, small-study effects read
  "Could not be judged" instead of "No evidence", and the rating treats it as a blank evaluation
  like the official app (no Low risk on that basis alone).
* Behaviour change: the network meta-regression for small-study effects now assumes unrelated
  slopes by default, as the ROB-MEN guidance recommends (common slopes only when unrelated
  slopes cannot be fitted).
* The Reporting bias screen, the ROB-MEN Word and Excel exports and the manual now say which ROB-MEN
  judgements nmatools suggests automatically (contribution threshold, Egger's test or review-wide
  answers, and small-study effects) and that the original ROB-MEN software leaves them to the reviewer.
* Reporting bias now asks four Yes / No / Not sure questions, a single treatment ordering and one
  Confirm reporting bias button; the two matching items in the review list became one.
* Behaviour change: the overall ROB-MEN rating for estimates that rest only on indirect evidence now
  follows ProposeOverallRob() of the official ROB-MEN app. With no or balanced bias contribution,
  the rating is Low risk when there are no small-study effects or the pairwise comparison shows no
  suspected bias, and Some concerns otherwise. Suspected pairwise bias alone no longer raises
  Low risk to Some concerns.
* Review now shows a colour-coded CINeMA table with evidence for each judgement
  and records reasons for individual and bulk changes.
  Details open before evidence loads, with interval charts and live Run progress.
  Saves can be undone, judgements reset to the suggestion, and the table and
  details respond to the keyboard (press ? for shortcuts).
* The app now guides you from Data through Review to Figures & export,
  with a compact preview, advanced settings drawer and three-step progress display.
* Review now opens with a "Needs your judgement" list and a single Next item button, with the
  open count beside Review in the stage bar. Cells that need a person carry a dot, and
  "Accept all suggested" confirms every confidence in one step and can be undone.
  Each domain heading opens an overview: one rule or threshold applied to all comparisons,
  a table of the results with "N changed" and "Reset all to rule", and Reporting bias holds
  the review-wide questions and study counts. Judgement buttons are filled with their colour.
* CINeMA and ROB-MEN overrides now require a reason. Word and Excel exports
  include a decision log of overrides, reversions and rule changes.
* ROB-MEN judgements now feed CINeMA Domain 2 and the report right after Run, without opening the ROB-MEN tab first (automatic ratings are used until the table inputs exist).

## Accessibility

* Text colours of the pastel CINeMA palette (High / No concerns, Low / Some
  concerns, Not set / Not assessed) now meet WCAG AA contrast (4.5:1). This
  changes judgement text in the app, exported Word/Excel tables and figures.
  The app theme (Noto Sans, navy primary, 6px corners) follows docs/5s/DESIGN.md.

## Bayesian component NMA (from bcnma)

* The standalone package bcnma (0.2.0, github.com/ykfrkw/bcnma) is merged
  into nmatools and superseded by it. `bcnma_bin()`, `bcnma_cont()`,
  `compare_combinations()`, `plot_interactions()`,
  `summarise_interactions()`, `place()`, `which.place()`,
  `all.interactions()` and the `print()` / `summary()` / `forest()` methods
  for `bcnma_bin` and `bcnma_cont` objects keep their names; the
  methodological review below changed some arguments, fields and results
  (see "Breaking changes / results change").
* Bayesian random-effects component NMA in JAGS for binary (OR) and
  continuous (SMD / MD) outcomes, with additive, SSVS and informative SSVS
  interaction models; optional `component_values` (doses) and
  arm-level effect `modifiers` (continuous or ordinal, optionally monotone).
  `d[k]` of a modified component is its effect at the center / reference
  level; modifier effects are between-study (ecological) associations.
* `forest()` is now `meta::forest()`, re-exported by nmatools; the
  `bcnma_bin` / `bcnma_cont` methods are registered on it (bcnma defined its
  own `forest()` generic).
* rjags and MCMCvis (and the optional ggrepel) are Suggests, not Imports:
  nmatools installs and loads without JAGS. `bcnma_bin()` and `bcnma_cont()`
  stop with an informative error when rjags or MCMCvis is missing.
* The CBT-I component NMA example data and worked script are installed under
  `system.file("extdata", "bcnma", package = "nmatools")`.
* bcnma's testthat suite is included (`tests/testthat/test-bcnma-*.R`); the
  bcnma 0.1.0 fixture now backs numerical equivalence tests (prepared data,
  `compare_combinations()` arithmetic) instead of byte-identical model
  strings. JAGS tests are skipped when rjags is not installed.
* New manual chapter: [17. Bayesian component NMA](docs/manual/17-bayesian-cnma.md).
* Orestis Efthimiou is credited (role `ths`) for conceptual guidance on
  Bayesian cNMA and SSVS modelling.

### Methodological review: new features

* JAGS models are written in NICE DSU TSD2 notation with `inprod()` over
  within-study contrasts; `bcnma_model_code(fit, model)` prints the exact
  additive, SSVS or standard model code (stored in `fit$model_code`).
* Identifiability check before fitting (`fit$identifiability`).
* `inactive` argument for treatment tokens that are not components.
* `eta_prior_sd` exposes the SSVS spike scale; the posterior slab SD is
  printed.
* Convergence summaries (max Rhat / min n.eff per parameter group, with
  warnings) and Monte Carlo SE of inclusion probabilities.
* Residual deviance (`resdev`) in every model; pD and DIC
  (`fit$model_fit`, `fit$arm_deviance`).
* `check_additivity(fit)`: comparison with the standard full-interaction
  NMA.
* `compare_combinations()` reports a predictive interval for a new study and
  flags combinations / component pairs that no arm contains.
* `component_coverage(fit)` and `fit$priors` for reporting; manual sections
  on assumptions and a PRISMA-NMA / CINeMA reporting checklist.
* Spike-and-slab selection of effect modifiers (modifier `selection =
  "ssvs"`, `inclusion_prob`, `slab_sd`, `spike_sd`): one indicator per
  modifier x component, with P(modification present), MCSE and Bayes factor
  in `fit$modifier_selection`. Slab and spike values are separate nodes, so
  that an indicator shared by several ordinal steps can switch.
* `tau_prior = list(family = "log_t_tau2", location, scale, df)`: Student-t
  prior on log(tau^2). The manual explains why a published prior should
  replace the wide SMD default.
* DIC and pD work with JAGS 5 (module "diag"); if they cannot be computed the
  fit gives a warning and keeps the posterior.
* `modifier_equivalence(fit, label, margin)`: region-of-practical-equivalence
  summary of an effect modifier (difference between the highest and lowest
  modifier value vs a pre-specified margin, with a verdict).

### Breaking changes / results change

Results of fits made with bcnma or earlier development versions of
nmatools 0.3.0 will not be reproduced exactly:

* **tau -> tau2 (label only).** The log-normal heterogeneity prior always was
  on the variance tau^2, and it has not changed; only the label was wrong.
  What bcnma and earlier versions printed and stored as `tau` is **tau^2**:
  take its square root to get the between-study SD, there is no need to refit.
  The JAGS node is now called `tau2`, and `tau = sqrt(tau2)` is monitored and
  printed too. `tau_prior` defaults to `NULL` (outcome default) and also
  accepts list specifications.
* **Exactly two components: the interaction was ignored.** With two components
  there is one interaction, whose samples were named `gamma` instead of
  `gamma[1]` and therefore not found: `compare_combinations()` and the
  interaction summaries used 0. Refit SSVS ("lasso") models with two
  components.
* **seed is now reproducible.** `seed` sets the JAGS RNG of every chain
  (`.RNG.seed = seed + chain`); `set.seed()` had no effect on JAGS, so old
  seeded runs will not match (and were not reproducible).
* **MD fits before this version were biased for large-mean outcomes**: the
  study baselines had a fixed N(0, 1000) prior, which shrinks baselines of
  outcomes measured on a large scale (e.g. minutes of sleep). MD means are
  now centred on arm 1 and the d / u / tau priors scale with the median
  pooled SD (tau: half-normal).
* **MD interactions and modifiers: default priors scale with the outcome.** The
  defaults of `eta_prior_sd` (now `NULL`) and of the modifier `prior_sd`,
  `slab_sd` and `spike_sd` are multiplied by the median pooled SD for
  `sm = "MD"`. On the raw scale they shrank interactions of an outcome in
  minutes to 0. Results no longer depend on the unit of the outcome. Supplied
  values are used as they are.
* **SSVS results change with JAGS 5 (and with many pairs in general).** The
  sampler of the spike SD `eta` got trapped near 0 under JAGS 5 when there
  were many component pairs (from about 20), so that all interactions were
  reported as 0 with an inclusion probability of about 0.5, and credible
  intervals were too narrow. The model is now written in an equivalent form
  that mixes well; the prior is unchanged. **Refit SSVS models that were
  fitted with JAGS 5.** Models fitted with JAGS 4 and additive models are not
  affected.
* **SMD is now Hedges' g** (small-sample correction J), and a missing or
  non-positive SD (or n) is an error instead of a warning with SD = 1.
* **SSVS renames:** `interactions = "lasso"` / `"lasso_informative"` ->
  `"ssvs"` / `"ssvs_informative"`, `lasso_prob` -> `inclusion_prob` (old
  names are deprecated aliases with a one-time message); fields
  `summary_lasso`, `samps_lasso`, `modifier_effects$lasso` ->
  `summary_ssvs`, `samps_ssvs`, `modifier_effects$ssvs`; `model = "lasso"`
  in `print()` / `forest()` / `compare_combinations()` -> `"ssvs"`.
* **Non-estimable interactions are fixed to 0.** Interactions never
  co-present or with zero within-study contrast are left out of the SSVS model
  (previously they were sampled from their prior); non-identifiable main
  effects are an error.
* **Aliased interactions are labelled.** Interactions of which the data
  identify only sums stay in the SSVS model, as before, but are listed as "not
  separately estimable (aliased)", with their alias sets, and never as
  selected. `compare_combinations()` says when a result depends on how the
  prior splits them. Nothing depends on the order of `components`.
* **No selection without convergence.** When `eta`, `gamma` or `Ind` miss the
  convergence thresholds, `print()` shows a warning instead of the selected
  interactions and `summarise_interactions()` sets `selected` to `NA`.
* **Counts are rounded, not truncated**, with a message naming the studies
  (0.29 * 100 was read as 28 events). Factor and text columns are read by
  their labels (a factor was read as its level codes); text that is not a
  number, a missing study id and events > n are errors. Arms with a missing
  outcome are dropped with a warning, keeping the other arms of the study;
  the same treatment twice in a study gives a warning.
* **New modifier defaults:** continuous modifiers are standardised
  internally and `beta ~ N(0, 1)` per covariate SD (ordinal increments
  N(0, 1)); the old default was `prior_sd = 10` on the raw code scale.
  Summary columns changed (`OR*` -> `ratio_of_OR*`, plus per-SD and
  diagnostic columns).
* **`inactive` is required** for treatment tokens that are not components
  (e.g. `"dt"` in the CBT-I example); unknown tokens were silently ignored
  before and are now an error. Single-arm studies are an error.
* Residual deviance and DIC add `resdev` to the samples and one more pass of
  `n.iter` iterations (with >= 2 chains).

## Bug fixes: figure sizing and trimming

* `forest_netsplit_*` lost every comparison except the last few. With
  netmeta >= 3.x the comparisons live in `netsplit$comparison` (singular);
  the old code read `$comparisons` (NULL), sized the page for zero
  comparisons and meta's centred layout was cut off at the top. Forest plots
  (reference, netpairwise, netsplit) are now drawn once on a scratch device,
  their real extent is measured, and the final device is sized from that, so
  no row or column is clipped whatever the label lengths or column set.
* Tall forest plots (netsplit and netpairwise) are split into A4 pages at
  blank rows, so a page break never slices through a text line or row.
  `forest_netpairwise_*` is therefore paged (`_p1`, `_p2`, ...) when it does
  not fit on one A4 page.
* Trimming no longer leaves zero margin or shaves anti-aliased glyph edges
  (the clipped "95%-CI" header). Every trimmed figure, and every page of
  paged figures, gets a uniform white border set by the new argument
  `trim_margin` (inches, default `0.2`) in `netmetawrap()`,
  `run_nma_batch()` and `plot_transitivity()`. The contributions heatmap uses
  it as its ggplot2 plot margin.
* `netgraph_*` reserves margin space for long treatment labels (netgraph
  clips labels at the figure region).

## Changes

* The between-study variance (tau^2) estimator now defaults to REML
  throughout the package, matching the CINeMA GUI. netmeta's own default is
  DerSimonian-Laird (DL).
  - `netmetawrap()` / `run_nma_batch()`: continuous outcomes and binary
    outcomes fitted with `netmetabin(method = "Inverse")` use
    `method.tau = "REML"`. Because `netmetabin()` has no `method.tau`
    argument, the estimator is applied through a temporary
    `meta::settings.meta(method.tau.netmeta = )` that is restored afterwards
    (also on error). Mantel-Haenszel and non-central hypergeometric models
    estimate no tau and are unaffected.
  - Override with `netmeta_args = list(method.tau = "DL")` (or any other
    estimator supported by netmeta).
  - `build_w2i_netmeta()` and the pairwise random-effects meta-analyses used
    for comparison-adjusted funnel plots now request REML explicitly, so
    results no longer depend on a user's global `settings.meta()`.

* Deliberate exceptions:
  - The rare-event sensitivity panel's `IV_RE_CC` comparator stays DL. It is
    a pre-specified comparator mirroring pmatools' `REIV_CC`; DL is now pinned
    explicitly instead of inherited from the global setting, and its label
    says so.
  - The baseline-risk GLMM in the Vitruvian plot (`meta::metaprop(method =
    "GLMM")`) keeps ML, because `metafor::rma.glmm()` supports only ML.
  - The rare-event sensitivity forest plot builds display-only `metagen()`
    containers (no pooling), so tau is never estimated or shown there.
