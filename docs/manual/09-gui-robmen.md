[Manual home](README.md) › ROB-MEN

# 9. ROB-MEN: risk of bias due to missing evidence

**ROB-MEN** (Risk Of Bias due to Missing Evidence in Network meta-analysis)
evaluates whether *missing* studies — unpublished, or eligible studies that
selectively did not report the outcome of interest — bias each NMA estimate
(Chiocchia et al. 2021; guidance in Chiocchia et al. 2023). In the `cinema()`
application the ROB-MEN assessment lives **inside the ② Reporting bias tab**, and
its per-comparison result is synced into CINeMA Domain 2.

![The ② Reporting bias tab with the embedded ROB-MEN analysis.](images/gui_07_d2_robmen.png)

*Figure 9.1 — The ROB-MEN analysis embedded in the ② Reporting bias tab. It runs
automatically after CINeMA completes, once the contribution matrix is available.*

---

## 9.1 Where it lives, when it runs, and what is automatic

The tab opens with the heading **ROB-MEN Analysis** and the note that it
"Assesses risk of bias due to **missing evidence** in NMA (Chiocchia et al. BMC
Med 2021)." ROB-MEN runs automatically after CINeMA finishes; results appear once
the contribution matrix is ready. An expandable panel, **Group classification &
algorithm overview**, documents the method.

**Every judgement in both ROB-MEN tables is pre-filled by an algorithm**, and
the final ratings are synced into CINeMA Domain 2 without any further click.
With the default settings, a complete CINeMA table (all six domains) is
available on the Report tab as soon as the analysis finishes. Rows whose
auto-judgement is *provisional* — because it rests on an assumption the data
cannot verify — are flagged with ⚠ so that you know exactly where a human
decision is still needed (Section 9.7).

Two blocks of controls sit above the tables:

- **Contribution threshold (pp)** (numeric, default **15**) — a
  percentage-point threshold applied consistently across all NMA estimates when
  deciding whether biased contribution is "substantial".
- **⚙ Automation settings & review-level conditions** — see Section 9.4.1.

---

> **What nmatools adds to ROB-MEN.** Three judgements are suggested automatically by
> nmatools; the original ROB-MEN software leaves them to the reviewer. First, whether the
> contribution from biased evidence is substantial, using a percentage-point threshold
> (15 by default). Second, across-study bias, from your answers to the review-wide questions
> for every comparison; when a comparison has 10 or more studies, Egger's test is shown next
> to the answers as supporting information and never overrides them. Third, small-study
> effects, judged by comparing the confidence intervals of the network meta-analysis and the
> network meta-regression (unrelated slopes, as the ROB-MEN guidance recommends); when the
> meta-regression cannot be estimated, the evaluation reads *Could not be judged*. The
> across-study and small-study-effects suggestions are provisional: you confirm them.
> Every suggestion can be changed, and the Word and Excel exports carry a note saying so.

## 9.2 Group classification

Each comparison is classified into one of three groups, which determines what is
assessed:

| Group | Definition | What is assessed |
| --- | --- | --- |
| **Group A (Observed)** | Direct evidence exists for this outcome. | **Both** components (within-study *and* across-study). |
| **Group B (Other outcomes)** | Studies exist for the comparison but did **not** report this outcome. | **Component 1 only** (within-study selective non-reporting). |
| **Group C (Unobserved)** | No studies at all for this comparison. | **Component 2 qualitative only** (across-study). |

The classification is derived automatically from two counts per comparison:

- **k reporting this outcome** — auto-derived from the NMA data (read-only);
- **k identified in the SR** — the editable *Total identified in the SR* cell.
  It is pre-filled **from the data sheet** when the sheet lists studies (or
  arms) with blank outcome cells (see below); otherwise it defaults to the
  reporting count.

Comparisons with direct evidence are Group A. An indirect comparison is Group C
unless **k ≥ 1** under *Total identified in the SR* — from the sheet, typed in,
or set by clicking **→ Group B** (k = 1) — in which case it becomes Group B.
Clicking **← Group C** sets k back to 0.

> **Let the data sheet do the counting.** Keep every study identified in your
> systematic review in the input sheet and leave the outcome cells blank for
> studies or arms that did not report this outcome (a blank `n` is fine on
> those rows). The Configuration tab reports how many such studies were found;
> the ② tab then pre-fills *Total identified in the SR* for every comparison,
> classifies indirect comparisons with such studies as Group B, answers
> ROB-ME Q1 = Yes for them, and names the studies under the ① dropdown and in
> the ROB-ME helper. Nothing needs to be typed. See
> [Chapter 2](02-data-formats.md).

---

## 9.3 The algorithm flow

```mermaid
flowchart LR
    C1["① Component 1<br/>within-study bias<br/>(selective non-reporting)"]
    C2["② Component 2<br/>across-study bias<br/>(small-study effects)"]
    OV["③ Pairwise overall<br/>judgement per comparison"]
    PC["④ % biased contribution<br/>via contribution matrix<br/>(user threshold)"]
    FR["⑤ ROB-MEN final rating<br/>Low / Some concerns / High"]
    C1 --> OV
    C2 --> OV
    OV --> PC
    PC --> FR
```

*Figure 9.2 — The five-step ROB-MEN flow. Steps ①–③ are confirmed in step 1
(each comparison); steps ④–⑤ in step 2 (each estimate).*

1. **Component 1 — within-study selective non-reporting.** The ROB-ME Step 2
   signalling questions (Page & Sterne, BMJ 2023), answered from the SR counts:
   - *k in SR = k reporting* → Q1 = No → **No bias detected** (auto).
   - *k in SR > k reporting* → Q1 = Yes → **Suspected bias favouring X**
     (provisional, ⚠), where X is the treatment ranked higher in the
     bias-favour ordering (Section 9.4.1). When the two treatments are not
     both ranked, no direction is proposed: the row is left at *No bias
     detected*, flagged, and Q2 is yours to set — unless the optional
     **observed-effect fallback** is on, in which case a Group A row takes
     the direction of its pooled direct estimate, and only when that
     estimate's 95% CI excludes the null (selective non-reporting hides
     non-significant results, so clearly directional reported evidence is
     exaggerated in its own direction; a null result carries no such
     information). Confirm or change the proposal with the **ROB-ME** helper.
   It is never proxied from RoB 2 scores.
2. **Component 2 — across-study small-study effects.**
   - *Groups A and C, whatever the number of studies* → the **review-level
     conditions** from the ROB-MEN paper, answered once for the whole review
     (Section 9.4.1), decide, as in the paper where the qualitative judgement
     comes first:
     score = (conditions suggesting bias) − (conditions suggesting no bias);
     score ≤ 0 → **No bias detected**; score > 0 → **Suspected bias favouring**
     the treatment ranked higher in the bias-favour ordering (provisional, ⚠).
     Without an ordering the row is flagged with no direction; the
     observed-effect fallback applies as for Component 1 (Group A rows,
     significant direct estimate only). A flagged novel agent counts as a
     bias condition but does not set the direction — rank it at the top of
     the ordering instead.
   - *k ≥ 10 studies* → Egger's test is added to the row's note as supporting
     information ("Egger p = 0.03"). It never changes the rating: when p < 0.05
     but the answers give **No bias detected**, the rating stays and the row is
     flagged ⚠ with "Egger's test suggests small-study effects".
   All "favouring X" directions honour the **Small outcome value is** setting
   from the Configuration tab (desirable vs undesirable), for OR/RR/SMD/MD alike.
3. **Pairwise overall judgement** (per comparison). If **either** component is
   "Suspected bias favouring X", the overall judgement carries X; if **both** are
   "No bias detected", the overall is "No bias detected". Where both components
   are suspected in conflicting directions, the within-study direction takes
   precedence. For Group C the overall equals the across-study assessment only.
4. **% biased contribution.** From the contribution matrix, the percentage of
   each estimate's evidence that comes from comparisons judged biased, split by
   the treatment it favors. If the difference between the two sides reaches the
   contribution threshold (default 15 pp), the biased contribution is
   "Substantial – favouring one treatment"; if the larger side alone reaches the
   threshold, "Substantial – balanced"; otherwise "No substantial contribution".
5. **ROB-MEN final rating** — **Low risk**, **Some concerns**, or **High risk**,
   following Table 5 of Chiocchia 2021. In brief: no substantial contribution and
   no small-study effects → Low; balanced contribution and no small-study effects
   → Low; contribution favouring one treatment with small-study effects
   *reinforcing* it → High; for only-indirect estimates, indirect-evidence bias
   in the same direction → High; otherwise → Some concerns.

---

## 9.4 Step 1 — Missing results in each comparison

### 9.4.1 Automation settings & review-level conditions

These settings hold everything ROB-MEN can decide without a per-comparison
click.

- **Suggestions.** Every row starts with values suggested by the rules of
  Section 9.3, kept in step with the study counts and the review-level
  conditions until you confirm the row. A confirmed row is never overwritten;
  when something it depends on changes, it is marked **! Recheck** instead.
- **Review-level conditions for across-study bias** — the four review-wide
  questions of Section 9.4.2, taken from the ROB-MEN paper, plus a **Novel
  agents** selector:
  - grey literature / unpublished studies were not searched (suggests bias);
  - previous evidence of publication bias in this field (suggests bias);
  - tradition of prospective trial registration in this field (suggests no
    bias);
  - unpublished studies available and consistent with published results
    (suggests no bias);
  - *Novel agents* — treatments supported only by a few early trials; a
    comparison involving one of them counts as a bias condition.
- **Which treatment would missing evidence favour?** — the **bias-favour
  ordering**: drag the treatments into order from the one *most* likely to be
  favoured by bias to the least (the newest drug first, an established
  comparator last; for psychotherapies, whatever order expert judgement
  suggests). Every provisional *Suspected bias favouring X* the app proposes —
  Component 1 when studies did not report the outcome, and the qualitative
  Component 2 rule — takes X from this ordering. A comparison whose two
  treatments are not both ranked gets **no direction**: the row stays at *No
  bias detected* and is flagged for you. The ordering never creates a
  suspicion of bias by itself; it only decides the direction once a rule has
  fired. Put novel agents at the top; the status line warns if the ordering
  ranks a novel agent below another treatment. The note under each dropdown
  states which source decided the direction.
- **Fall back to the observed direct effect** (checkbox, default **off**).
  When on, a Group A comparison not covered by the ordering takes the
  direction of its pooled direct estimate, and only when that estimate's 95%
  CI excludes the null. It is off by default because it aligns every bias
  direction with the NMA result; combined with the NMR-based small-study
  direction (⑤b), that pushes estimates towards *High risk* whenever a study
  is missing or a condition is flagged and the NMR adjustment shrinks the
  effect — with no reviewer judgement involved. Group B and C rows never use
  it (there is no direct evidence to read).

All of these can be passed from R instead of clicked, for example:

```r
cinema(d, format = "binary", effect_measure = "OR",
       robmen = list(bias_order  = c("Combination", "Pharmacotherapy", "CBT-I"),
                     no_grey_lit = TRUE))
```

`bias_order` also accepts a named numeric vector such as approval years
(`c(New = 2019, Old = 1998)`), sorted newest first. See `?cinema` for the full
list (`novel_agents`, the four conditions, `auto_fill`, `auto_sync_d2`,
`contrib_threshold_pp`).

### 9.4.2 The staged screen: four questions, then step 1, then step 2

The Reporting bias screen is worked through in three stages, top to bottom.
A row of domain tabs above it (1 Within-study bias … Confidence) shows how many
items are left in each CINeMA domain and marks the one the review visits next.

1. **Missing evidence across the review** — four review-wide questions
   (trial registries and grey literature searched? earlier evidence of
   publication bias? trials registered before they started? unpublished data
   agree with the published results?), each answered *Yes* / *No* / *Not
   sure*, plus the bias-favour ordering and the novel agents of Section 9.4.1.
   *Not sure* counts as no sign of bias. **Confirm answers and start step 1**
   stores the answers; **Edit answers** reopens them later. Changing an answer
   that alters the across-study suggestion of an already confirmed comparison
   marks that row **! Recheck**.
2. **Step 1 · Missing results in each comparison** opens after the answers
   are confirmed (one row per comparison). Step 2 stays locked until every
   step 1 row is confirmed.
3. **Step 2 · Risk of bias in each estimate** (one row per NMA estimate).
   When every row in both steps is confirmed, **Next: … →** opens the next
   CINeMA domain.

The tables only show results and a status; every judgement is made in the
panel on the right. Status marks:

| Mark | Meaning |
|---|---|
| ○ Not yet confirmed | The row still shows the suggested values. |
| ✓ Confirmed | Confirmed as suggested. |
| ✎ Confirmed with a change | A value differs from the suggestion; the reason is kept. |
| ! Recheck | Something this row depends on changed after it was confirmed. |

Rows that need a decision are listed first under *Needs a closer look*; rows
the rules settle are under *Decided by the rule*.

### 9.4.3 Step 1 — the right panel for one comparison

Selecting a row opens its questions in the right panel, in order:

- **Within studies.** The panel compares the *k (N)* reporting this outcome
  with the *k (N)* found in the review. **Change the study counts** edits the
  review totals (the one number the data cannot know). With no missing
  studies the result is *No bias detected* and only **Confirm** is needed.
  With one or more missing studies the panel shows how many studies and what
  share of participants are missing, then asks
  **Q1. Could the missing results change the conclusion?** (suggested *Yes*
  when 10% or more of the participants are missing, *No* otherwise) and, only
  after *Yes*, **Q2. Which way is the current result likely biased?**
  (*Favouring t1* / *Favouring t2*). ROB-MEN has no "unclear" choice, so Q2
  has no default unless the bias-favour ordering names a direction; the app
  never picks the direction before you answer.
- **Across studies.** The suggestion from the four review-wide answers. With
  10 or more studies the panel also shows Egger's test and the
  contour-enhanced funnel plot as supporting information; a *No bias detected*
  answer when Egger's p < 0.05 is flagged for a closer look.
- **Overall for this comparison** — the ROB-MEN combination of the two, and
  a large **Confirm** button.

Each "?" next to a heading opens a short explanation. Choosing a value that
differs from the suggestion asks for a reason and turns the button into
**Confirm with change**. Changing the overall judgement of a confirmed step 1
row marks the step 2 estimates that draw on it **! Recheck**, and their
suggestions are recomputed from the new step 1 answers.

**Keyboard.** Enter accepts the selected answer and moves to the next
question; after the last question focus sits on **Confirm**; Enter on Confirm
saves the row and opens the next unconfirmed row. A screen with default
answers can therefore be completed with Enter alone: the four answers, every
step 1 row, every step 2 row, and **Next**. There is no "confirm all" button.

### 9.4.4 Saving and resuming

**Save judgements** and **Load judgements…** sit above every CINeMA / ROB-MEN screen and
cover the whole review in one file (see [Chapter 8](08-gui-cinema-domains.md#87-saving-and-resuming)).
**Save judgements** downloads a JSON file (`nmatools-review-<date>.json`) with
the four answers and every row's answers, reasons, status and time stamps,
together with the judgements of the other domains and Confidence. **Load
judgements…** reads such a file after the same data have been run: confirmed
rows come back as they were saved. Rows that do not match the current data (for
example a treatment that is not in the network) are not loaded and are listed
in a dialog. Files saved before the other domains were added (version 1, with
Reporting bias only) still load. Running a different network clears the
ROB-MEN judgements.

---

## 9.5 Step 2 — the right panel for one estimate

For each NMA estimate the panel shows, in order:

- **Contribution from suspected bias** — the percentage of the estimate
  coming from comparisons judged biased in favour of each treatment, as a bar,
  against the contribution threshold (15 percentage points by default), with
  the suggested evaluation (*No substantial* / *Substantial, balanced* /
  *Substantial, favouring one treatment*);
- for indirect-only estimates, **Bias in indirect evidence**, carried over
  from step 1;
- **Small-study effects** — the NMA estimate and the network meta-regression
  estimate adjusted for small studies, drawn as two confidence intervals, with
  the suggested evaluation (*No evidence* / *Could not be judged* / *Evidence,
  reinforcing* / *Evidence, not reinforcing*). *Could not be judged* never
  gives Low risk on its own;
- **Final** — the ROB-MEN rule that applies, and the final rating (**Low
  risk** / **Some concerns** / **High risk**).

Final ratings go to the Reporting bias column of the CINeMA table as *No*,
*Some* or *Major concerns*, and every confirmation (with any change and its
reason) is written to the decision log. Until a row is confirmed, the
suggested values are used.

The ROB-MEN evaluation exports (Word / Excel, Chapter 10) contain the full
table: % biased contribution, contribution evaluation, indirect-evidence bias,
NMA and NMR effects, small-study effects and the final rating.

---

## 9.6 Domain 2 Final Ratings

Below the ROB-MEN tables, the **Domain 2 (Reporting bias) — Final Ratings**
section is where the ROB-MEN result becomes the CINeMA Domain 2 rating.

![The Domain 2 Final Ratings section, with bulk-set buttons and per-comparison overrides.](images/gui_08_d2_robmen_final.png)

*Figure 9.3 — The Domain 2 Final Ratings section. Bulk buttons and
per-comparison dropdowns allow manual adjustment.*

With **Sync … automatically** on (the default), every change to a ⑤ ROB-MEN
rating — automatic or manual — is pushed to Domain 2 within a fraction of a
second; the status text next to the **Update CINeMA Domain 2** button shows the
time of the last sync and how many comparisons are rated. The Report tab's
Domain 2 column is therefore populated as soon as the analysis finishes. The
button remains available: it forces a sync and navigates to the Domain 2
section. With automatic sync off, the button is the only way to push ratings,
and the Report shows **Not assessed** until it is clicked.

Three bulk buttons act on all comparisons at once:

- **Set all: No concerns**
- **Set all: Some concerns**
- **Set all: Major concerns**

Below them, each comparison has its own override dropdown. The ROB-MEN final
ratings map into CINeMA Domain 2 as follows:

| ROB-MEN rating | CINeMA Domain 2 |
| --- | --- |
| Low risk | No concerns |
| Some concerns | Some concerns |
| High risk | Major concerns |
| (unassessed) | Not assessed |

These Domain 2 ratings then feed the Report exactly like the other five domains.

---

## 9.7 What still needs a human

On the CINeMA / ROB-MEN screen, reporting bias is confirmed in two steps, as in the
official ROB-MEN app. First, answer the missing-evidence questions, check the
study counts and press **Confirm reporting bias**. Second, look through
**Ratings for each comparison** below: for each estimate it shows the type of
evidence, how much of it comes from biased comparisons and in whose favour, the
small-study-effects evaluation and the rating, with *Suggested* beside the
evaluations nmatools proposed. A line above the table says how many ratings
would change with a 10 or 20 percentage-point threshold. Change any rating by
opening its cell, or press **Confirm ratings** to accept the rest; each
accepted rating is written to the decision log and can be undone. If you change
a missing-evidence answer afterwards, the ratings may change, so the second
step is asked again.

Only three inputs cannot be derived from the data, and the tab is designed so
that each is entered once, in one place:

1. **How many SR studies did not report this outcome** — the *Total identified
   in the SR* count per comparison. Keep those studies in the data sheet with
   blank outcome cells and the count is filled in for you (Section 9.2);
   otherwise type it from your PRISMA flow / screening records. Leaving it at
   the reporting count asserts that no study is missing.
2. **The review-level conditions and the bias-favour ordering** — four
   checkboxes, the novel-agent list and the treatment ordering in the
   automation panel, answered once for the whole review (or passed from R via
   `cinema(robmen = list(...))`).
3. **Confirmation of ⚠ provisional rows** — either a suspected-bias direction
   proposed from the ordering (Component 1 when studies are missing; the
   qualitative rule), a row where Egger's test suggests small-study effects
   that the answers do not, or a row where a rule fired but no
   direction could be given because the treatments are not both ranked. Open
   ROB-ME / Funnel / Hints on the flagged row and keep or change the dropdown.

Everything else — grouping, ③, ④, ⑤a, ⑤b, ⑤, and the Domain 2 rating — is
computed and kept in sync automatically.

---

Prev: [8. CINeMA domains](08-gui-cinema-domains.md) · Next: [10. Report and export](10-gui-report-export.md)
