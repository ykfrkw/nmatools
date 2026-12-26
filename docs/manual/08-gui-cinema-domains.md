[Manual home](README.md) › CINeMA domains

# 8. CINeMA domains ①③④⑤⑥ and Confidence

After you run the analysis, each CINeMA domain and the final confidence have
their own tab on the CINeMA / ROB-MEN screen. Each domain is **auto-computed** by an
algorithm (Nikolakopoulou et al. 2020), and you then **confirm** the judgement
of every comparison. This chapter covers Domains ①, ③, ④, ⑤, ⑥ and Confidence.
Domain ② (Reporting bias) hosts the ROB-MEN assessment and is covered separately
in [Chapter 9](09-gui-robmen.md); every tab works the same way.

> **How every domain works.** The table only shows the results: one row per
> comparison with the evidence (contribution bar, estimate and interval, or
> test), the judgement and its status — ○ not confirmed, ✓ confirmed, ✎
> confirmed with a change, ! check again. Select a row and the right panel shows
> its evidence, asks for the judgement (the suggestion is already selected) and
> ends with a large **Confirm**. Confirm opens the next unconfirmed row; rows
> that need a closer look (the lowest suggested judgement, or a row to check
> again) come first. Choosing a value other than the suggestion asks for a
> reason and the button reads **Confirm with change**. Each heading has a **?**
> with a short explanation. With the suggestions, Enter alone finishes a tab:
> Enter on the selected answer moves to Confirm, Enter on Confirm opens the next
> row, and when every row is confirmed **Next: …** leads to the next tab. Each
> tab shows how many rows are confirmed, and a tick when it is done. There is no
> "confirm all" button.
>
> Every confirmation, with any change and its reason, is written to the decision
> log and flows to the Report summary table and every export. A row goes back to
> **! check again** when what it rested on changes: a new rule (Domains ① and ③),
> a new δ (Domains ④–⑥), or, for Confidence, a changed judgement in any domain.

---

## 8.1 Domain ① — Within-study bias

![The Within-study bias domain, showing the judgement-method control, contribution chart, and per-comparison ratings.](images/gui_06_d1_withinstudy.png)

*Figure 8.1 — Domain ①. A stacked contribution chart shows, for each network
comparison, the share of evidence coming from Low / Some concerns / High
risk-of-bias studies; the ratings table below allows overrides.*

**Rule (asked once, before the rows).**

1. **Judgement rule** (dropdown), confirmed with **Confirm the rule and start**
   (rows open after it; **Edit rule** changes it later):
   - **Average (contribution-weighted mean)** — default.
   - **Majority (largest contribution share)**.
   - **Highest (most severe contributor)**.
   - **Sensitivity-based: CI overlap & inflation**.
2. **Inflation threshold for the sensitivity-based within-study bias rule**
   (numeric, default 0.10) — a setting like δ, so it is set in **Advanced
   settings**; the tab links there when the Sensitivity-based rule is chosen.

**Contribution chart.** "Contribution Chart (ROB by direct comparison)" is a
stacked horizontal bar per network comparison. Each study is one segment,
colored by its own risk of bias. Risk-of-bias scores are encoded **low = 1,
some concerns = 2, high = 3**.

**Algorithm (Nikolakopoulou 2020).** Three aggregation rules are selectable:
**Average** — contribution-weighted mean; **Majority** — the category carrying
the largest total weight; **Highest** — the most severe risk of bias among
non-negligible contributors. The **Sensitivity-based** rule instead compares the
pooled effect from all studies (TE_all) with the pooled effect after excluding
high-risk-of-bias studies (TE excl. high-RoB), and rates:

- **Major concerns** if the sign flips between the two estimates;
- **No concerns** if the confidence intervals overlap by ≥ 80% of the mean CI
  width (high-RoB studies do not change the conclusion);
- **Some concerns** if CI overlap < 80% *and* either statistical significance
  changes *or* the inflation exceeds the threshold;
- **No concerns** otherwise.

**Studies without a rating.** Studies without a risk-of-bias rating are tried as
all low and as all high. If both give the same judgement, it is suggested;
otherwise the comparison is **Not assessed**. With the Sensitivity-based rule it
is **Not assessed** as soon as a contributing direct comparison includes such a
study. The confidence is then **Not set** until you judge within-study bias
yourself, with a reason.

**Contribution of a study.** The contribution of a direct comparison is split over
its studies by their weight in the network model, 1 / (SE² + τ²), with the
adjusted SE of multi-arm studies and τ² = 0 under the common-effect model. This is
what the official application and `netmeta::netcontrib(study = TRUE)` do.

**Right panel.** The contribution bar by risk of bias, the effect with and
without high-risk studies, then the judgement (No / Some / Major concerns).

---

## 8.2 Domain ③ — Indirectness

![The Indirectness domain, showing the aggregation-rule control and the indirectness contribution chart.](images/gui_09_d3_indirectness.png)

*Figure 8.2 — Domain ③ mirrors Domain ① but uses each study's indirectness
rating rather than its risk of bias.*

**Rule (asked once, before the rows).**

1. **Judgement rule** (dropdown): **Average (contribution-weighted mean)**
   (default), **Majority (largest contribution share)**, or **Highest (most
   severe contributor)**, confirmed with **Confirm the rule and start**.

**Contribution chart.** "Contribution Chart (indirectness by direct comparison)"
is the same stacked-bar visualization as Domain ①, split by each study's
indirectness (Low / Some concerns / High).

**Algorithm.** Identical to Domain ① but using study-level **indirectness**
ratings instead of risk of bias, also for studies without a rating. Where the
`indirectness` column is absent, every comparison is **Not assessed**, and the
confidence is **Not set** until you judge indirectness yourself, with a reason.

**Right panel.** The contribution bar by indirectness, then the judgement. A
suggestion of **Not assessed** (no `indirectness` column) can be confirmed as
it is.

---

## 8.3 Domain ④ — Imprecision

![The Imprecision domain, showing the clinical threshold δ input and per-comparison zone assessments.](images/gui_10_d4_imprecision.png)

*Figure 8.3 — Domain ④. Each card reports the NMA estimate with its 95% CI and
the zone into which the interval falls relative to the clinical threshold δ.*

**Shared setting.** δ is one value for Domains ④–⑥ and is set only in
**Advanced settings**; the tab shows it with a **Change in Advanced settings**
link and does not ask for it again.

1. **Clinical threshold δ (ratio for OR/RR; effect size for SMD/MD)** (numeric).
   - For **OR/RR**, enter δ on the **ratio** scale (e.g. `1.2`); the boundaries
     `[1/δ, δ]` are **log-transformed internally** because `netmeta` stores
     effects on the log scale.
   - For **SMD/MD**, enter δ on the **effect-size** scale (e.g. `0.2`).

**Algorithm.** Effects between the two thresholds (−δ and +δ) form the *range of
equivalence*. For each estimate, two lines would change the decision if the
interval crossed them:

- **no effect** (0, or 1 for a ratio), and
- **the clinically important effect in the opposite direction** to the estimate
  (−δ for an estimate above 0, +δ for an estimate below 0).

The threshold on the estimate's own side is not counted: crossing it changes the
size of the effect, not its direction. The rating is the number of lines the 95%
CI crosses:

- **0 lines**, or the whole CI inside the range of equivalence → **No concerns**;
- **1 line** → **Some concerns**;
- **2 lines** → **Major concerns**.

This is the rule of the official CINeMA web application
(`Imprecision/Rules.purs` in
[esm-ispm-unibe-ch/cinema](https://github.com/esm-ispm-unibe-ch/cinema)). A δ
below 1 for a ratio (e.g. `0.8`) means the same thresholds as its inverse
(`1.25`).

*Example, δ = 0.2 on the SMD scale.* 0.30 [0.10, 0.50] crosses neither line (no
concerns), 0.30 [−0.10, 0.70] crosses no effect (some concerns), and 0.30
[−0.30, 0.90] crosses no effect and −0.2 (major concerns).

Each row shows the estimate and its 95% CI against the δ zones; the right panel
repeats them with the thresholds before the judgement.

---

## 8.4 Domain ⑤ — Heterogeneity

![The Heterogeneity domain, showing per-comparison confidence-interval and prediction-interval zone crossings.](images/gui_11_d5_heterogeneity.png)

*Figure 8.4 — Domain ⑤. Each card compares the 95% CI with the 95% prediction
interval (PrI) and rates the additional imprecision the PrI introduces.*

**Algorithm.** Count the lines of Domain ④ (no effect, and the important effect in
the opposite direction) that the **CI** and the **prediction interval (PrI)** each
cross, then take the difference:

- **PrI crossings − CI crossings = 0** → **No concerns**;
- **= 1** → **Some concerns**;
- **= 2** → **Major concerns**.

When the whole CI lies inside the range of equivalence, the PrI is compared with
the two ends of that range (−δ and +δ) instead. This, too, is the rule of the
official application (`Heterogeneity/Nodes.purs`).

Under a **common-effect model** (τ² = 0) the rating is **No concerns**, since
there is no additional heterogeneity to reflect.

Each row shows the 95% CI and, where available, the 95% PrI against the δ
zones; the right panel repeats them before the judgement.

---

## 8.5 Domain ⑥ — Incoherence

![The Incoherence domain, showing the SIDE/global test decision route per comparison.](images/gui_12_d6_incoherence.png)

*Figure 8.5 — Domain ⑥. Each card shows the auto-computed rating, the decision
route taken, and the direct / indirect / NMA confidence intervals where
available.*

**Algorithm (Nikolakopoulou 2020).** The rule depends on the evidence available
for each comparison:

- **Both direct and indirect evidence** — the SIDE (node-splitting) p-value is
  used: **p > 0.10 → No concerns**; otherwise look at three zones: below,
  inside and above the range of equivalence. Count the zones on which the direct
  and indirect CIs agree, that is, both reach the zone or neither does (**3 → No
  concerns, 2 → Some concerns, ≤ 1 → Major concerns**). Two CIs that both lie
  entirely below the range agree on all three zones: No concerns.
- **Only direct or only indirect evidence** — the global design-by-treatment
  interaction test is used: **p > 0.10 → No concerns; 0.05 < p ≤ 0.10 → Some
  concerns; p ≤ 0.05 → Major concerns**.
- **Closed loops absent (the test cannot be computed)** — **Major concerns**.

The SIDE p-value and the direct and indirect CIs come from the model of the
analysis (random or common effect). The global test is the random-effects one for
both models, as in the official application.

Each row shows the test used and its p-value; the right panel shows the
decision route and the NMA / direct / indirect confidence intervals before the
judgement. The overall design-by-treatment test is shown above the rows.

---

## 8.6 Confidence

Each row lists the domains with concerns; the right panel shows the six domain
judgements and the counting rule (start at High; one level down for some
concerns, two for major concerns; for imprecision, heterogeneity and
incoherence only the largest step counts), then asks for the final level
(**High** / **Moderate** / **Low** / **Very low**). A row goes back to **! check
again** when any of its six domain judgements changes. When every row is
confirmed, **Next: Figures & export** leads to the export screen.

---

## 8.7 Saving and resuming

**Save judgements** and **Load judgements…** sit above every CINeMA / ROB-MEN screen. The
JSON file (`nmatools-review-<date>.json`, format version 2) holds the rules of
Domains ① and ③, every confirmed row of Domains ①–⑥ and Confidence (value,
suggestion, reason, status, time) and the ROB-MEN judgements of Domain ②.
Loading it after the same data have been run brings every confirmed row back;
rows that do not match the current data are listed in a dialog. The file is
loaded only when every part of it can be read; otherwise nothing changes. Load
it after **Run**. Version 1 files (Reporting bias only) still load; the other
tabs then start unconfirmed, and a message says so. Running the analysis again
clears the judgements, so the app first offers **Save previous judgements**.

---

Prev: [7. Configuration tab](07-gui-configuration.md) · Next: [9. ROB-MEN](09-gui-robmen.md)
