# Worked example: retain a CINeMA judgment from a published insomnia network

**Purpose.** Demonstrate how nmatools records, exports and restores a reviewer judgment for one comparison, not whether that judgment is correct. This example uses the frequentist NMA workflow, not the experimental Bayesian component model.

## Case and settings

The [bundled W2I arm-level data](../../inst/extdata/w2i_trials.csv) contain 9 studies, 21 arms and 627 participants with long-term remission counts, and include CBT-I, pharmacotherapy, and their combination. They are a subset of the 13 studies in the [published review](https://doi.org/10.1111/pcn.13730). Use the full network to fit the model and inspect **CBT-I vs pharmacotherapy** only. The publication reported a remission odds ratio of 1.82 (95% CI 1.15–2.87) for that comparison. This is a reference from the paper, not the result of the software replay below. The bundled [rating CSV](../../inst/extdata/w2i_cinema.csv) is a separate software fixture, not an authoritative copy of the publication’s certainty assessments.

1. Install the PR branch or its reviewed merge commit. Record the exact commit and versions of R, nmatools, meta and netmeta.
2. Open the app from R with the bundled long-term remission endpoint:

   ```r
   library(nmatools)
   cinema(load_w2i(), format = "binary", effect_measure = "OR")
   ```

3. In **Configuration**, set the reference to **Pharmacotherapy**, select **Random effects** with **REML**, and set **Small outcome value is** to **Undesirable**. Use OR **1.25** as the decision threshold for the demonstration, not as a recommended clinical threshold. Run **CINeMA + ROB-MEN Analysis**. Keep the ROB-MEN inputs unchanged across exports, and record their values and any warnings. Set the report's downgrade algorithm to **standard**.
4. In **Report**, note the fitted result, the suggested confidence and the reasons shown for **CBT-I vs pharmacotherapy**. From **⑥ Incoherence → Overall confidence**, select a different confidence level and enter a clearly labelled test reason, such as `Demonstration only: CINeMA panel edit.` In **Report**, confirm the same rating and reason. Then edit that same row in **Report** with a different rating and a different reason, for example `Demonstration only: Report edit.` Check that the CINeMA panel now shows that pair. Leave the other comparisons untouched.
5. Export the **R script**, **netmeta object**, **netmetaviz-format CSV**, and **Summary Table**. In a clean R session, run `source("reproducibility.R")` from the unzipped folder and compare the restored row with the last on-screen judgment:

   ```r
   cmp <- cinema_ratings[cinema_ratings$Comparison == "CBT-I:Pharmacotherapy", ]
   cmp[c("Comparison", "Confidence rating", "Reason(s) for downgrading")]
   ```

   The last manual rating and exact reason should match on screen, in the CSV/summary and in the restored object. Check that the other comparisons have not acquired the test reason, and that the fitted effect is unchanged by the manual confidence edit. The script reloads the saved model and judgment; it does not re-fit the raw data or make a new human judgment.

6. To compare the fitted estimate with the original publication in a separate step, run the bundled helper and extract the oriented contrast:

   ```r
   net <- build_w2i_netmeta("remission_lt", reference = "Pharmacotherapy")
   i <- "CBT-I"; j <- "Pharmacotherapy"
   exp(c(OR = net$TE.random[i, j],
         lower = net$lower.random[i, j],
         upper = net$upper.random[i, j]))
   ```

## Native end-to-end check (16 December 2026)

At code commit `b9865b6`, using native R 4.5.3, netmeta 3.6-1 and meta 8.5-0, the local Shiny browser test ran the bundled raw arm data, changed the confidence rating and reason through both editing routes, and exported the bundle. The final demonstration rating and exact reason were present in the CSV and Word table; the corresponding Excel worksheet cells also contained both. The generated R script ran to completion in a separate R process, loaded the saved fitted model, and read the exact rating and reason back. A second comparison did not acquire the test reason. The locally installed app used a system-font fallback in place of the remote Inter font; this was not a repository change or a deployment.

- **Fitted bundled example:** OR 1.9452 (95% CI 1.1531–3.2813) for CBT-I vs pharmacotherapy, both in the Shiny-exported model and the R helper. The value differs from the published OR 1.82. Do not describe this example as a reproduction of the published estimate; the exact source of the difference was not investigated in this check.
- **Excel caution:** The cells and text are present, but the `openxlsx` 4.2.9 output declares the sheet dimensions as `A1` and contains a dangling drawing relationship. Strict reading with openpyxl failed; its read-only reader with dimensions reset exposed the full rows. The same metadata was independently reproduced with an unrelated minimal `openxlsx::write.xlsx()` workbook. Opening in Excel itself has not been tested.
- The assessment is not a validation of CINeMA or ROB-MEN accuracy. The saved CSV is an output snapshot, not an independent reassessment by the generated script.

## Component check

- In an isolated R test of the actual module handlers using the bundled ratings fixture, edits through the two routes preserved the rating and reason for the target comparison in CSV and the script's read-back. An untouched comparison stayed unchanged. Missing reasons, stale analysis edits, and reset were also checked.
- Keep manually changed labels out of any clinical results. Agreement with independent reviewers and clinical validity were not tested.

## Provisional manuscript text

> We used the bundled arm-level data for long-term insomnia remission from a published three-treatment network as a worked example. We focused on the CBT-I versus pharmacotherapy contrast. Using the bundled assessment fixture, we tested whether an intentionally modified overall confidence rating and its stated reason survived editing through either interface, CSV export, and restoration by the generated R script. The other comparison was unchanged. The edits were used to test the software, not to reassess the certainty of the published evidence.
