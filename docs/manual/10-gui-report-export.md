[Manual home](README.md) › Report and export

# 10. The Report tab and export

The **Report** tab assembles every domain rating into a single confidence table
and a set of publication-ready figures, then lets you export the whole analysis
as a ZIP bundle. This chapter walks through each section from top to bottom.

---

## 10.1 Palette and downgrade algorithm

Two selectors at the top of the tab govern how the report is rendered and how
confidence is computed:

1. **Color palette** (radio): **Pastel** (default) or **Classic**. This controls
   the color scheme of the traffic-light table, the network graph edges, and the
   league table.
2. **Downgrade algorithm** (dropdown):
   - **① Standard** — Some = −1, Major = −2; Domains 4/5/6 are anti-double-counted
     as a single group. (Default.)
   - **② Fractional** — Some = −1/3, Major = −1, summed across all domains and
     rounded.

The downgrade algorithm determines the **suggested** confidence rating shown in
the summary table; you can always override it per comparison (Section 10.2).

---

## 10.2 Summary Table

![The Report summary table: a CINeMA traffic-light grid across the six domains.](images/gui_13_report_summary.png)

*Figure 10.1 — The CINeMA summary table. Each row is a comparison; the six domain
columns are color-coded, and the Confidence column is editable.*

The **Summary Table** is the CINeMA traffic-light grid: one row per comparison,
with color-coded cells for Domains 1–6 (D1 Within-study bias, D2 Reporting bias,
D3 Indirectness, D4 Imprecision, D5 Heterogeneity, D6 Incoherence).

- **Setting confidence.** Click a cell in the **Confidence** column to set the
  confidence level — **High**, **Moderate**, **Low**, or **Very low**. If left
  unset, the cell falls back to the algorithm's *suggested* confidence.
- **Row order.** Rows are shown in the analysis's default order: **mixed evidence
  first, then indirect-only**. Use the Excel export (Section 10.6) for offline
  reordering.

---

## 10.3 Network Graph

![The Report network graph with its display options.](images/gui_14_report_netgraph.png)

*Figure 10.2 — The network graph. The "Display options" disclosure exposes node
sizing, edge thickness, edge color, rotation, and labeling controls.*

Open **Display options** to customise the graph:

- **Node sizing** — By total sample size (default) / By number of studies / Equal.
- **Edge thickness** — By number of trials (default) / Inverse variance / Equal.
- **Treatment order (around circle)** — Optimal (minimise crossings) / Alphabetic.
- **Edge color** — CINeMA confidence (default) / Within-study bias (Domain 1) /
  Monochrome.
- **Rotation (°)** — a slider from −180 to 180.
- **Edge-label position** — where the *n*-studies label sits along each edge.
- Checkboxes: **Show treatment labels**, **Show n-studies on edges**, and a
  **Plot height (px)** slider.

---

## 10.4 Forest Plot

![The Report forest plot with its display options.](images/gui_15_report_forest.png)

*Figure 10.3 — The forest plot is canonical `netmeta::forest()` output; the
display options control the reference, sort order, axis, and appearance.*

Open **Display options** to customise the forest plot:

- **Reference** — the treatment all others are compared against.
- **Sort order** — P-score / ▲ P-score / **CINeMA category (High+Moderate first),
  then P-score** (`cinema_pscore`) / By point estimate / Alphabetic.
- **x min / x max** — leave blank for auto axis limits.
- **Log x-axis (OR/RR)** — checkbox (on by default for ratio measures).
- **Show k (number of studies) column**, **Show total N column**, **Show
  heterogeneity row (tau², I²)** — checkboxes.
- **Font size (pt)** — a slider from 5 to 18.
- **Favors left / Favors right** — free-text axis labels.

---

## 10.5 League Table

The **League Table** shows the NMA estimate [95% CI] for each column-vs-row
treatment in the lower-left triangle, with each cell colored by CINeMA
confidence. A **Sort treatments by** control offers **Alphabetic**, **P-score**,
or **▲ P-score** ordering.

---

## 10.6 Export

![The Export section, showing the Download Bundle (ZIP) checklist.](images/gui_16_report_export.png)

*Figure 10.4 — The bundle-export section. Every item is selected by default;
untick anything you do not want, then click **Download Bundle (ZIP)**.*

The **Bundle export (ZIP)** collects every analysis artefact into a single ZIP.
The checklist (all ticked by default) contains:

| Item | Description |
| --- | --- |
| R script (reproducibility template) | Script that reloads the bundled netmeta object and regenerates the figures. |
| netmeta object (.rds) | The fitted `netmeta` object. |
| {netmetaviz}-format CSV | The CINeMA ratings in netmetaviz-compatible layout (see Section 10.7). |
| Network graph (PNG) | The network graph as configured above. |
| Forest plot (PNG) | The forest plot as configured above. |
| CINeMA Summary table — landscape Word | The traffic-light summary as a Word document. |
| CINeMA Summary table — Excel | The same summary as a spreadsheet. |
| League table — landscape Word | The league table as a Word document. |
| League table — Excel | The league table as a spreadsheet. |
| ROB-MEN evaluation — landscape Word | The ROB-MEN tables as a Word document. |
| ROB-MEN evaluation — Excel | The ROB-MEN tables as a spreadsheet. |
| Local & global tests of incoherence — Word | Node-splitting and global inconsistency tests. |
| Pairwise meta-analyses — Word | Per-comparison forest and funnel plots. |

Click **Download Bundle (ZIP)** to save the selected items (at least one must be
ticked; the file is named `nmatools_bundle_<date>.zip`).

Beneath it, **Save CINeMA data frame to R environment** assigns the CINeMA
ratings data frame to `cinema_results` in your R global environment, so you can
continue working with it at the console:

```r
cinema_results   # the CINeMA ratings data frame, saved from the GUI
```

---

## 10.7 Bridge to the scripted visualization functions

The exported **{netmetaviz}-format CSV** (columns: `Comparison`, `Number of
studies`, the six domain ratings, `Confidence rating`, and `Reason(s) for
downgrading`) is exactly the input the scripted coloring functions expect. You
can feed it to:

- `color_league()` — color a league table by CINeMA confidence
  (see [Chapter 11](11-league-tables.md));
- `color_forest()` — color forest-plot CI squares by CINeMA confidence
  (see [Chapter 12](12-colored-forest-netgraph.md));
- `color_netgraph()` — color network-graph edges by CINeMA confidence
  (see [Chapter 12](12-colored-forest-netgraph.md)).

This lets you build the GUI's assessment interactively, then reproduce
publication figures from a script:

```r
color_league(x = net, cinema = "cinema_netmetaviz_<date>.csv", file = "league.xlsx")
```

---

## 10.8 Several outcomes: Kilim plot, Vitruvian plot and league table

The **Several outcomes** screen puts the analyses of two or more outcomes into
one Kilim plot, one Vitruvian plot and one league table, without writing R code
([Chapter 13](13-kilim-vitruvian.md) explains how to read the first two, and
[Chapter 11](11-league-tables.md) the league table).

1. Analyse and rate one outcome as usual.
2. Open **Several outcomes**, type the outcome's name (and a group, such as
   *Long-term*, if you have one) and click **Add to the list**.
3. Go back to **Data**, load the next outcome, and repeat.

![The Several outcomes screen with a Kilim plot](images/gui_outcomes_kilim.png)

*Figure 10.5 — Four outcomes in one Kilim plot, coloured by p-value.*

- **Same name and group**: adding replaces the entry in the list. A later change
  to a rating is not carried over by itself; add the outcome again.
- **Order**: drag a row of the list, or a column heading of the Kilim plot, to
  reorder the outcomes. Drag a treatment in the Kilim plot, or under **Order of
  treatments**, to reorder the treatments. Both orders apply to all figures and
  are saved. With the keyboard, select the handle and press the arrow keys. The
  Vitruvian plot keeps outcomes of the same group side by side.
- **Reference treatment**: only treatments found in every outcome are offered.
- **Colour by**: the CINeMA confidence rating, or the p-value against the
  reference. The p-value colour is a continuous gradient, from no colour at
  p = 1 to the full colour at p = 0.01 and below. The confidence colour says how far an estimate can be trusted, not
  whether the treatment works.
- **Risk with the reference (%)**: used by the Vitruvian plot to turn relative
  effects into absolute risks. Left blank, it is estimated from the data of that
  outcome. Type the risk of your target population if you know it; a continuous
  outcome needs a typed value to appear in the Vitruvian plot.
- The note above the figure lists ratings that are unchecked or missing,
  treatments not found in every outcome, and outcomes the figure leaves out.

![The same outcomes as a Vitruvian plot](images/gui_outcomes_vitruvian.png)

*Figure 10.6 — The Vitruvian plot of the same outcomes.*

**League table.** It compares every pair of treatments for up to four outcomes,
in the layout of `color_league()`: the first outcome of the list stands in the
lower left, the second in the upper right, and the third and fourth in a second
line of the same cells. Drag a treatment on the diagonal, or an outcome in the
list below the table, to reorder it. With more than four outcomes the first four
are shown; drag another one up to show it. All values are network estimates, and
each cell compares the upper-left treatment on the diagonal with the lower-right
one. To read the effects against the reference in the same direction as in the
Kilim plot, drag the reference to the end of the diagonal.

![The same outcomes as a league table](images/gui_outcomes_league.png)

*Figure 10.7 — The league table of the same outcomes, coloured by p-value, with the
reference dragged to the end.*

**Download ZIP** saves the Kilim plot and the league table (Excel and PNG), the
Vitruvian plot (PNG) and the list itself (`outcomes.json`). **Save outcomes** saves only the list, and
**Load saved outcomes...** brings it back another day. The file holds the network
estimates and ratings, but no study names or study-level data.

---

## 10.9 Recommended Citations

The tab closes with a **Recommended Citations** panel:

1. Nikolakopoulou A, Higgins JPT, Papakonstantinou T, et al. CINeMA: An approach
   for assessing confidence in the results of a network meta-analysis. *PLoS
   Med.* 2020;17(4):e1003082.
   [doi:10.1371/journal.pmed.1003082](https://doi.org/10.1371/journal.pmed.1003082)
2. Chiocchia V, Nikolakopoulou A, Higgins JPT, et al. ROB-MEN: a tool to assess
   risk of bias due to missing evidence in network meta-analysis. *BMC Med.*
   2021;19(1):304.
   [doi:10.1186/s12916-021-02166-3](https://doi.org/10.1186/s12916-021-02166-3)

---

Prev: [9. ROB-MEN](09-gui-robmen.md) · Next: [11. League tables](11-league-tables.md)
