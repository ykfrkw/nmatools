# =============================================================================
# Module C: ROB-MEN Analysis
# =============================================================================
# REFERENCES:
#   Chiocchia V et al. ROB-MEN: a tool to assess risk of bias due to missing
#   evidence in network meta-analysis. BMC Med. 2021;19:304.
#   https://doi.org/10.1186/s12916-021-02166-3
#
#   Chiocchia V et al. Semi-automated assessment of the risk of bias due to
#   missing evidence in NMA: a guidance paper for the ROB-MEN web-application.
#   BMC Med Res Methodol. 2023;23:223.
#   https://doi.org/10.1186/s12874-023-02038-9
#
# OVERVIEW:
#   ROB-MEN evaluates whether MISSING studies (unpublished / selectively
#   unreported) bias each NMA estimate. Two tables:
#
#   PAIRWISE COMPARISONS TABLE — assessed per comparison:
#     Within-study assessment (Groups A & B):
#       Qualitative judgment using ROB-ME Step 2 signalling questions.
#       Output: "No bias detected" | "Suspected bias favouring X"
#
#     Across-study assessment (all groups):
#       Qualitative conditions (grey literature search, novel agent bias,
#       prior pub bias evidence); Egger's test (k>=10) is supporting information.
#       Output: "No bias detected" | "Suspected bias favouring X"
#
#     Pairwise overall judgement:
#       EITHER component = "Suspected bias favouring X" -> overall carries X
#       BOTH = "No bias detected" -> "No bias detected"
#       If both components are suspected in conflicting directions, the
#       within-study direction takes precedence.
#       For Group C (unobserved): = across-study assessment only
#
#   ROB-MEN TABLE — assessed per NMA estimate (Table 5, Chiocchia 2021):
#     (1) % contribution from biased comparisons (auto-computed)
#     (2) Evaluation of contribution (col 3):
#           "No substantial" | "Balanced" | "Favouring one treatment"
#     (3) Indirect-evidence bias (only indirect estimates):
#           copied from the pairwise comparison judgement plus direction
#     (4) Small-study effects (col 7):
#           "No evidence" | "Evidence reinforcing" | "Evidence not reinforcing"
#     Final rating: Low risk | Some concerns | High risk
#
# ALGORITHM NOTE — contribution threshold:
#   The user chooses a percentage-point threshold and applies it consistently
#   across all estimates; 15 pp is the default.
#
# LICENSE NOTE:
#   This module is an INDEPENDENT IMPLEMENTATION of the ROB-MEN methodology
#   described in the above peer-reviewed publications.
#   No source code from the ROB-MEN web application (github.com/esm-ispm-unibe-ch/rob-men,
#   licensed under GNU AGPL v3) has been copied or derived here.
#   The algorithms, decision rules, and thresholds are taken from the published
#   papers only.  If this tool is distributed as a network service, ensure
#   compliance with applicable licenses of its dependencies (shiny, netmeta,
#   meta, etc.).
# =============================================================================

library(shiny)
library(DT)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(meta)
library(netmeta)

# --------------------------------------------------------------------------
# CONSTANTS
# --------------------------------------------------------------------------
# ROBMEN_COLOURS defined in utils.R

NO_BIAS <- "No bias detected"
SUSPECTED_PREFIX <- "Suspected bias favouring "

bias_label <- function(treatment) paste0(SUSPECTED_PREFIX, treatment)

pairwise_bias_choices <- function(t1, t2, select_label = "(select)") {
  choices <- c(NO_BIAS, bias_label(t1), bias_label(t2))
  stats::setNames(c("", choices), c(select_label, choices))
}

pairwise_overall_choices <- function(t1, t2) {
  choices <- c(NO_BIAS, bias_label(t1), bias_label(t2))
  stats::setNames(c("", choices), c("(auto)", choices))
}

across_conditions_block <- function() {
  div(style = "font-size:0.85em; color:#444;",
    tags$b("Conditions suggesting bias:"),
    tags$ul(style = "margin-bottom:6px;",
      tags$li("Failure to search grey literature / unpublished studies"),
      tags$li("Analysis based on few early trials of a novel agent",
              " (early evidence often overestimates efficacy)"),
      tags$li("Previous evidence showed publication bias for this comparison"),
      tags$li(HTML("Egger's p &lt; 0.05 with \u2265 10 studies (suggests funnel asymmetry)"))
    ),
    tags$b("Conditions suggesting no bias:"),
    tags$ul(style = "margin-bottom:0;",
      tags$li("Unpublished studies available and consistent with published results"),
      tags$li("Tradition of prospective trial registration in this field"),
      tags$li("Funnel plot symmetric with no statistically significant Egger test")
    )
  )
}

WITHIN_CHOICES <- pairwise_bias_choices
ACROSS_CHOICES <- pairwise_bias_choices
OVERALL_PW_CHOICES <- pairwise_overall_choices
CONTRIB_CHOICES <- c(
  "(auto)"                      = "",
  "No substantial"              = "No substantial contribution from bias",
  "Substantial \u2013 balanced" = "Substantial contribution from bias \u2013 balanced",
  "Substantial \u2013 favouring one" = "Substantial contribution from bias \u2013 favouring one treatment"
)
# The "favouring one" choice names the treatment the larger biased contribution
# favours; the value stays generic so a saved choice still matches.
name_contrib_choices <- function(t1, t2, pct_t1, pct_t2) {
  choices <- CONTRIB_CHOICES
  named <- name_contribution_eval(CONTRIB_FAV_ONE, t1, t2, pct_t1, pct_t2)
  if (!identical(named, CONTRIB_FAV_ONE))
    names(choices)[choices == CONTRIB_FAV_ONE] <-
      sub("^Substantial contribution from bias ", "Substantial ", named)
  choices
}
# Chiocchia 2021: SSE direction matters for the final rating algorithm (Table 5).
# "Reinforcing biased contribution" = bias and SSE reinforce each other (High risk).
SSE_CHOICES <- c(
  "(auto)"                      = "",
  "No evidence of SSE"          = "No evidence of small-study effects",
  "Could not be judged"         = "Could not be judged",
  "Evidence \u2013 reinforcing" = "Evidence of small-study effects \u2013 reinforcing biased contribution",
  "Evidence \u2013 not reinforcing" = "Evidence of small-study effects \u2013 not reinforcing biased contribution"
)
ROBMEN_CHOICES  <- c("(auto)" = "", "Low risk", "Some concerns", "High risk")

BIAS_BG <- c(
  "No bias detected"  = "#E2EFDA",
  "No bias"           = "#E2EFDA",
  "Some concerns"     = "#FFF2CC",
  "Suspected bias"    = "#FFE0E0",
  "Suspected bias favouring" = "#FFE0E0",
  "High risk"         = "#FFE0E0",
  "(select)"          = "white"
)

# --------------------------------------------------------------------------
# HELPERS
# --------------------------------------------------------------------------

# Safe input ID: replace non-alphanumeric chars
safe_id <- function(x) gsub("[^a-zA-Z0-9]", "_", x)

# %||% / get_contrib_matrix defined in utils.R

rating_bg <- function(val, bg_map = BIAS_BG) {
  val <- as.character(val %||% "")
  if (startsWith(val, SUSPECTED_PREFIX)) return("#FFE0E0")
  bg <- bg_map[val]
  if (is.na(bg)) "white" else bg
}

is_no_bias <- function(r) {
  as.character(r %||% "") %in% c(NO_BIAS, "No bias", "No suspected bias")
}

is_suspected <- function(r) {
  r <- as.character(r %||% "")
  startsWith(r, SUSPECTED_PREFIX) || r %in% c("Suspected bias", "High risk")
}

favoured_from_rating <- function(r, t1 = NULL, t2 = NULL) {
  r <- as.character(r %||% "")
  if (identical(r, "Suspected bias favouring t1")) return(t1 %||% "t1")
  if (identical(r, "Suspected bias favouring t2")) return(t2 %||% "t2")
  if (!startsWith(r, SUSPECTED_PREFIX)) return(NA_character_)
  fav <- sub(paste0("^", SUSPECTED_PREFIX), "", r)
  if (!nzchar(fav)) NA_character_ else fav
}

direction_from_rating <- function(r, t1, t2) {
  fav <- favoured_from_rating(r, t1, t2)
  if (is.na(fav)) return(NA_character_)
  if (identical(fav, t1)) return("t1")
  if (identical(fav, t2)) return("t2")
  NA_character_
}

# Pairwise overall judgement rule: proposeOverallJudgement() of the official
# ROB-MEN app (scripts/util.R). A suspected within-study rating carries its
# direction; otherwise the across-study rating is the overall judgement, so a
# blank across-study rating leaves the overall judgement blank (no evaluation),
# not "No bias detected".
compute_overall_pw <- function(within_r, across_r, t1 = NULL, t2 = NULL) {
  if (is_suspected(within_r)) {
    fav <- favoured_from_rating(within_r, t1, t2)
    if (!is.na(fav)) return(bias_label(fav))
    return("Suspected bias")
  }
  if (is_suspected(across_r)) {
    fav <- favoured_from_rating(across_r, t1, t2)
    if (!is.na(fav)) return(bias_label(fav))
    return("Suspected bias")
  }
  if (is_no_bias(across_r)) return(NO_BIAS)
  ""
}

# Map the Pairwise Comparisons Table judgement to the indirect-evidence
# assessment used only for ROB-MEN "only indirect" estimates. A blank judgement
# or a suspicion without a direction stays blank (the official ol = 0), so it can
# never give Low risk.
derive_indirect_bias <- function(pairwise_overall, t1 = NULL, t2 = NULL) {
  pairwise_overall <- as.character(pairwise_overall %||% "")

  if (is_no_bias(pairwise_overall))
    return("No suspected bias")
  if (is_suspected(pairwise_overall)) {
    dir <- direction_from_rating(pairwise_overall, t1 %||% "t1", t2 %||% "t2")
    if (!is.na(dir) && dir == "t1") return("Suspected bias favouring t1")
    if (!is.na(dir) && dir == "t2") return("Suspected bias favouring t2")
  }
  ""
}

# A person's choice in column 3 (overall judgement) is kept and used downstream,
# as the confirmed overall_bias of the official app. It becomes provisional when
# the proposal it was chosen against has changed since (new answers in 1 / 2).
# `manual`: NULL or list(value, basis).
resolve_pairwise_overall <- function(proposal, manual = NULL) {
  if (is.null(manual))
    return(list(value = proposal, is_manual = FALSE, is_stale = FALSE))
  list(value = manual$value, is_manual = TRUE,
       is_stale = !identical(as.character(manual$basis), as.character(proposal)))
}

# Tell a person's change of a dropdown from the echo of a value the app pushed
# itself. `pending`: values pushed and not yet echoed back by the browser.
# Returns whether the change is manual and the pending values still expected.
classify_dropdown_change <- function(new_value, pending = character(0)) {
  hit <- match(new_value, pending)
  if (is.na(hit)) return(list(is_manual = TRUE, pending = pending))
  list(is_manual = FALSE, pending = pending[-seq_len(hit)])
}

# ROB-ME Step 2 decision logic (Page & Sterne, BMJ 2023)
# q1: "no" | "unclear" | "yes"
# q2: "no" | "unclear" | "t1" | "t2"  (only relevant when q1 == "yes")
robme_derive_rating <- function(q1, q2 = "", t1 = "t1", t2 = "t2") {
  if (!nzchar(q1)) return("")
  if (q1 %in% c("no", "unclear")) return(NO_BIAS)
  # q1 == "yes"
  if (q2 == "t1") return(bias_label(t1))
  if (q2 == "t2") return(bias_label(t2))
  NO_BIAS
}

# Final ROB-MEN rating per NMA estimate (Chiocchia 2021, Table 5 / 2023, Table 2).
# Follows ProposeOverallRob() in the official ROB-MEN app (esm-ispm-unibe-ch/rob-men,
# scripts/util.R). Rows of the table:
#   No substantial or balanced contribution:
#     Low risk      if no small-study effects, or (only indirect AND the pairwise
#                   comparison shows no suspected bias)
#     Some concerns otherwise
#   Substantial contribution favouring one treatment:
#     High risk     if small-study effects favour the same treatment, or (only
#                   indirect AND the pairwise bias favours that same treatment)
#     Some concerns otherwise
# `indirect_bias` is derive_indirect_bias(): "No suspected bias" is the official
# ol == 1; "Suspected bias favouring t1/t2" give the direction.
# Only "No evidence of small-study effects" counts as no small-study effects. A
# blank or "Could not be judged" evaluation is the official el = 0, which never
# gives Low risk on its own.
compute_overall_robmen <- function(contrib_eval, sse_eval,
                                   evidence_type  = "mixed",
                                   indirect_bias  = "",
                                   pct_fav_t1     = NA_real_,
                                   pct_fav_t2     = NA_real_) {
  BALANCED <- "Substantial contribution from bias \u2013 balanced"
  FAV_ONE  <- "Substantial contribution from bias \u2013 favouring one treatment"
  FAV_NMA  <- "Substantial contribution from bias \u2013 favouring NMA result"  # backward compat
  SSE_IN   <- "Evidence of small-study effects \u2013 reinforcing biased contribution"
  SSE_IN2  <- "Small-study effects \u2013 in direction of NMA result"  # backward compat

  is_fav_one <- contrib_eval %in% c(FAV_ONE, FAV_NMA)
  has_no_sse <- isTRUE(sse_eval == "No evidence of small-study effects")
  has_sse_same_side <- !is.na(sse_eval) && sse_eval %in% c(SSE_IN, SSE_IN2)
  is_indirect <- identical(evidence_type, "indirect")
  indirect_bias <- as.character(indirect_bias %||% "")

  if (!is_fav_one) {
    has_no_pairwise_bias <- is_indirect && indirect_bias == "No suspected bias"
    return(if (has_no_sse || has_no_pairwise_bias) "Low risk" else "Some concerns")
  }

  indirect_side <- if (indirect_bias == "Suspected bias favouring t1") "t1"
                   else if (indirect_bias == "Suspected bias favouring t2") "t2"
                   else NA_character_
  contrib_side <- if (!any(is.na(c(pct_fav_t1, pct_fav_t2))) && pct_fav_t1 != pct_fav_t2) {
    if (pct_fav_t1 > pct_fav_t2) "t1" else "t2"
  } else {
    NA_character_
  }
  has_indirect_same_side <- is_indirect && !is.na(indirect_side) &&
                            !is.na(contrib_side) && indirect_side == contrib_side
  if (has_sse_same_side || has_indirect_same_side) "High risk" else "Some concerns"
}

# ----------------------------------------------------------------------------
# Auto-judge ⑤a Contribution from the contribution matrix.
# Mirrors Chiocchia 2021 Table 3 col 3 with NMA-direction-aware concerns:
#   te > 0  (NMA favours t2): biased evidence favouring t2 is the concerning side
#   te <= 0 (NMA favours t1): biased evidence favouring t1 is the concerning side
# ----------------------------------------------------------------------------
compute_auto_contrib <- function(te, pct_fav_t1, pct_fav_t2,
                                 threshold_pp = 15) {
  p1 <- if (length(pct_fav_t1) == 0 || is.na(pct_fav_t1[1])) 0 else pct_fav_t1[1]
  p2 <- if (length(pct_fav_t2) == 0 || is.na(pct_fav_t2[1])) 0 else pct_fav_t2[1]
  threshold_pp <- suppressWarnings(as.numeric(threshold_pp)[1])
  if (is.na(threshold_pp) || !is.finite(threshold_pp) || threshold_pp < 0)
    threshold_pp <- 15
  diff_pp <- abs(p1 - p2)
  mx_pp   <- max(p1, p2)
  # Symmetric rule (independent of NMA direction):
  #   |p1 - p2| >= threshold -> Substantial – favouring one treatment
  #   else, if max(p1, p2) >= threshold -> Substantial – balanced
  #   else                       -> No substantial contribution
  # The previous TE-direction-gated rule mis-classified roughly half the
  # estimates (the side where bias opposed the NMA direction).
  # Argument `te` kept for back-compat but no longer consulted.
  if (diff_pp >= threshold_pp)
    "Substantial contribution from bias – favouring one treatment"
  else if (mx_pp >= threshold_pp)
    "Substantial contribution from bias – balanced"
  else
    "No substantial contribution from bias"
}

# Style badge for a rating value
rating_badge <- function(val, bg_map = BIAS_BG) {
  bg <- rating_bg(val, bg_map)
  if (nzchar(as.character(val)) && as.character(val) != "(select)") {
    tags$span(style = paste0("background:", bg,
      "; padding:2px 6px; border-radius:3px; font-size:0.85em;"), val)
  } else NULL
}

# Build one <tr> for the Pairwise Comparisons Table
# Disabled cell helper (grey read-only text badge)
disabled_cell <- function(label, title = "") {
  tags$td(style = "padding:4px 8px;",
    tags$span(
      style = paste0("background:#e9ecef; color:#6c757d; padding:4px 8px;",
                     " border:1px solid #ced4da; border-radius:4px;",
                     " display:inline-block; font-size:0.85em;"),
      title = title, label
    )
  )
}

# Build one <tr> for the Pairwise Comparisons Table
# Groups (Chiocchia 2021):
#   Group A (is_group_a = TRUE, default): observed for this outcome — direct evidence exists
#   Group B (is_group_b = TRUE): observed for OTHER outcomes — studies exist but didn't report this outcome
#   Group C (is_group_c = TRUE): unobserved — no studies at all for this comparison
#
# Extra arguments (all optional, so the historical positional signature used
# by tests keeps working):
#   overall_default — initial value of the ③ overall dropdown
#   k_sr_default / n_sr_default — current "Total identified in the SR" values
#                   (preserved across re-renders); NULL = derive from n_direct
#   within_note / across_note — small grey explanation printed under the
#                   dropdown (what the auto-rule did and why)
#   group_toggle    — optional tag (e.g. "→ Group B" button) placed after the
#                   comparison label
make_pw_row <- function(ns, ck, t1, t2, n_direct, across_default,
                        within_default = "", n_total = NA_integer_,
                        bg = "white", is_group_c = FALSE, is_group_b = FALSE,
                        bias_required = FALSE,
                        overall_default = "",
                        k_sr_default = NULL, n_sr_default = NULL,
                        within_note = NULL, across_note = NULL,
                        group_toggle = NULL) {
  sid <- safe_id(ck)
  bias_choices <- pairwise_bias_choices(t1, t2)
  overall_choices <- pairwise_overall_choices(t1, t2)
  clean <- function(v) {
    v <- as.character(v %||% "")
    if (length(v) == 0 || is.na(v[1])) "" else v[1]
  }
  within_default  <- clean(within_default)
  across_default  <- clean(across_default)
  overall_default <- clean(overall_default)
  note_tag <- function(txt) {
    if (is.null(txt) || !nzchar(txt)) return(NULL)
    tags$small(style = "display:block; color:#6c757d; font-size:0.74em; max-width:230px; line-height:1.2; margin-top:1px;",
               txt)
  }

  # ---- "Reporting this outcome" cell: k / N, auto-derived (read-only) ----
  reporting_cell <- if (is_group_b || is_group_c) {
    tags$td(style = "padding:4px 8px; text-align:center; color:#6c757d;",
      tags$span(style = paste0("background:#e9ecef; padding:3px 8px;",
                               " border:1px solid #ced4da; border-radius:4px;",
                               " font-size:0.85em;"),
                "0 (—)")
    )
  } else {
    k_str <- if (!is.na(n_direct)) format(n_direct) else "—"
    n_str <- if (!is.na(n_total))  format(n_total)  else "—"
    tags$td(style = "padding:4px 8px; text-align:center;",
      tags$span(
        title = "Studies reporting this outcome: k (trials) and N (participants) — auto-derived from NMA data (read-only)",
        style = paste0("background:#e9ecef; padding:3px 8px;",
                       " border:1px solid #ced4da; border-radius:4px;",
                       " font-size:0.9em; white-space:nowrap;"),
        paste0(k_str, " (", n_str, ")")
      )
    )
  }

  # ---- "Total identified in the SR" cell: k_sr / N_sr (editable) ----
  # Auto-filled with the reporting count. This number DRIVES the automation:
  #   k_sr >  k  -> ROB-ME Q1 = Yes (studies missing) -> provisional ①
  #   k_sr == k  -> ROB-ME Q1 = No  -> ① "No bias detected"
  #   indirect comparison with k_sr >= 1 -> Group B (else Group C)
  is_direct <- !is_group_b && !is_group_c
  k_sr_val <- if (!is.null(k_sr_default)) k_sr_default
              else if (is_direct && !is.na(n_direct)) n_direct else NA
  n_sr_val <- if (!is.null(n_sr_default)) n_sr_default
              else if (is_direct && !is.na(n_total)) n_total else NA
  sr_total_cell <- tags$td(style = "padding:4px 8px;",
    div(style = "display:flex; align-items:center; gap:3px; white-space:nowrap;",
      title = paste0("All studies in the SR for this comparison (k and N), including",
                     " those not reporting this outcome. Auto-filled from the data.",
                     " Raise k above the reporting count to flag missing studies;",
                     " for an indirect comparison, k >= 1 makes it Group B."),
      numericInput(ns(paste0("n_sr_k_", sid)), label = NULL,
                   value = k_sr_val, min = 0, step = 1, width = "60px"),
      tags$span("("),
      numericInput(ns(paste0("n_sr_n_", sid)), label = NULL,
                   value = n_sr_val, min = 0, step = 1, width = "80px"),
      tags$span(")")
    )
  )

  # ---- within-study bias cell ----
  # Group A: selectInput + ROB-ME button (full assessment)
  # Group B: selectInput only (ROB-ME Q1 is implicitly "Yes"; user assesses Q2 direction)
  # Group C: disabled "Not applicable" (no studies at all -> nothing to assess)
  within_cell <- if (is_group_c) {
    disabled_cell("Not applicable",
      title = "Group C (unobserved): no studies exist for this comparison — within-study bias does not apply")
  } else if (is_group_b) {
    tags$td(style = "padding:4px 8px;",
      selectInput(ns(paste0("within_", sid)), label = NULL,
                  choices = bias_choices,
                  selected = within_default,
                  width = "190px"),
      note_tag(within_note %||%
        "Q1 = Yes by definition. Rate whether the omission is outcome-selective.")
    )
  } else {
    tags$td(style = "padding:4px 8px;",
      div(style = "display:flex; gap:4px; align-items:flex-start;",
        selectInput(ns(paste0("within_", sid)), label = NULL,
                    choices = bias_choices,
                    selected = within_default,
                    width = "190px"),
        actionButton(ns(paste0("robme_q_", sid)),
                     label = "ROB-ME",
                     class = "btn btn-xs btn-outline-info",
                     style = "margin-top:2px; white-space:nowrap; font-size:0.75em;",
                     title = "Open ROB-ME Step 2 helper (Q1: studies missing? Q2: selective omission?)")
      ),
      note_tag(within_note)
    )
  }

  # ---- across-study bias cell ----
  # Group A: selectInput + Funnel button (k>=10) or Hints button (k<10)
  # Groups B and C: selectInput + Hints button, qualitative assessment (no
  # outcome data, so no funnel plot or Egger's test)
  hints_button <- actionButton(ns(paste0("hints_btn_", sid)),
                   label = tagList(icon("lightbulb"), " Hints"),
                   class = "btn btn-xs btn-outline-secondary",
                   style = "margin-top:2px; white-space:nowrap; font-size:0.75em;",
                   title = "Show qualitative conditions for across-study bias")
  across_cell <- {
    across_help_button <- if (!is_group_b && !is_group_c && !is.na(n_direct) &&
                              n_direct >= 10) {
      actionButton(ns(paste0("funnel_btn_", sid)),
                   label = tagList(icon("chart-bar"), " Funnel"),
                   class = "btn btn-xs btn-outline-secondary",
                   style = "margin-top:2px; white-space:nowrap; font-size:0.75em;",
                   title = "Show contour-enhanced funnel plot, Egger's test, trim-and-fill")
    } else {
      hints_button
    }
    tags$td(style = "padding:4px 8px;",
      div(style = "display:flex; gap:4px; align-items:flex-start;",
        selectInput(ns(paste0("across_", sid)), label = NULL,
                    choices = bias_choices,
                    selected = across_default,
                    width = "190px"),
        across_help_button
      ),
      note_tag(across_note)
    )
  }

  # Faint-grey background for fully auto-rated rows so the eye is drawn
  # to rows that need user attention.
  needs_attention <- isTRUE(bias_required)
  row_bg <- if (needs_attention || !identical(bg, "white")) bg else "#fbfbfb"
  label_content <- tagList(strong(ck), if (!is.null(group_toggle)) tagList(" ", group_toggle))
  ck_cell <- if (needs_attention) {
    tags$td(style = "padding:4px 8px; white-space:nowrap;
                     border-left:3px solid #f59e0b;",
      tags$span(
        style = "color:#b45309; margin-right:4px;",
        title = "This row needs your confirmation — a provisional judgement was auto-filled",
        icon("triangle-exclamation")),
      label_content)
  } else {
    tags$td(style = "padding:4px 8px; white-space:nowrap;
                     border-left:3px solid transparent;",
      label_content)
  }

  tags$tr(style = paste0("background:", row_bg, ";"),
    ck_cell,
    reporting_cell,
    sr_total_cell,
    within_cell,
    across_cell,
    tags$td(style = "padding:4px 8px;",
      selectInput(ns(paste0("ov_pw_", sid)), label = NULL,
                  choices = overall_choices, selected = overall_default,
                  width = "190px")
    )
  )
}

# Build one <tr> for the ROB-MEN Table.
# contrib_auto / sse_auto / robmen_auto are the algorithmic judgments that
# pre-fill the three selectInputs so the user sees them in the same render
# pass as the NMA / NMR effect cells.
make_robmen_row <- function(ns, comp, te, lo, hi, pct_t1, pct_t2,
                            nmr_te = NA_real_, nmr_lo = NA_real_, nmr_hi = NA_real_,
                            evidence_type = "mixed",
                            indirect_bias_auto = "",
                            contrib_auto = "",
                            sse_auto     = "",
                            robmen_auto  = "",
                            sm = "",
                            t1 = NULL,
                            t2 = NULL,
                            contrib_threshold_pp = 15,
                            bg = "white") {
  sid <- safe_id(comp)
  te_str <- format_te_ci(te, lo, hi, sm)
  if (is.null(t1) || is.null(t2)) {
    parts <- strsplit(comp, " vs ", fixed = TRUE)[[1]]
    if (length(parts) == 2) {
      t1 <- parts[1]; t2 <- parts[2]
    } else {
      t1 <- "1st treatment"; t2 <- "2nd treatment"
    }
  }

  # NMR treatment effect at the smallest observed variance.
  nmr_str <- if (!is.na(nmr_te)) {
    tags$span(
      title = paste0("NMR treatment effect at the smallest observed variance.",
                     " Compare to unadjusted NMA estimate to assess small-study effects."),
      style = "color:#495057;",
      format_te_ci(nmr_te, nmr_lo, nmr_hi, sm)
    )
  } else {
    tags$span(style = "color:#aaa; font-style:italic;", "—")
  }

  contrib_threshold_pp <- suppressWarnings(as.numeric(contrib_threshold_pp)[1])
  if (is.na(contrib_threshold_pp) || !is.finite(contrib_threshold_pp) ||
      contrib_threshold_pp < 0)
    contrib_threshold_pp <- 15
  # User-set threshold: highlight if |pct_t1 - pct_t2| reaches it.
  diff_pp    <- abs(pct_t1 - pct_t2)
  thresh_hit <- !is.na(diff_pp) && diff_pp >= contrib_threshold_pp
  # Direction accent: mark the side carrying more biased contribution.
  bias_t1 <- pct_t1 > 0 && pct_t1 > pct_t2
  bias_t2 <- pct_t2 > 0 && pct_t2 > pct_t1
  pct_cell_style <- function(pct, is_t1) {
    base <- "padding:4px 8px; text-align:center;"
    bias_hit <- (bias_t1 && is_t1) || (bias_t2 && !is_t1)
    if (bias_hit)
      base <- paste0(base, " border-left:4px solid #d97706;",
                          " background:#fff7ed;")
    if (thresh_hit && pct == max(pct_t1, pct_t2))
      paste0(base, " font-weight:bold;",
             if (!bias_hit) " background:#fff3cd;" else "")
    else
      base
  }
  pct_badge <- function(pct, is_t1) {
    val_str  <- paste0(sprintf("%.1f", pct), "%")
    bias_hit <- (bias_t1 && is_t1) || (bias_t2 && !is_t1)
    extras <- list()
    if (bias_hit)
      extras[[length(extras) + 1L]] <- tags$span(
        title = paste0("Biased contribution favours the ",
                       if (is_t1) "1st" else "2nd", " treatment"),
        style = "margin-left:4px; color:#9a3412;",
        HTML("&#10148;"))
    if (thresh_hit && pct == max(pct_t1, pct_t2))
      extras[[length(extras) + 1L]] <- tags$span(
        title = paste0("Difference = ", round(diff_pp, 1),
                       " pp; threshold = ", contrib_threshold_pp, " pp:",
                       " may be 'Substantial contribution'"),
        style = "margin-left:4px; color:#856404;", HTML("&#9888;"))
    do.call(tagList, c(list(val_str), extras))
  }
  indirect_bias_cell <- if (identical(evidence_type, "indirect")) {
    choices <- setNames(
      c("", "No suspected bias",
        "Suspected bias favouring t1", "Suspected bias favouring t2"),
      c("(auto)", "No suspected bias",
        paste0("Suspected bias favouring ", t1),
        paste0("Suspected bias favouring ", t2))
    )
    tags$td(style = "padding:4px 6px;",
      selectInput(ns(paste0("indirect_bias_", sid)), label = NULL,
                  choices = choices, selected = indirect_bias_auto,
                  width = "180px")
    )
  } else {
    tags$td(style = "padding:4px 8px; text-align:center;",
      tags$span(style = "color:#aaa; font-style:italic;", "N/A"))
  }

  tags$tr(style = paste0("background:", bg, ";"),
    tags$td(style = "padding:4px 8px; white-space:nowrap;", strong(comp)),
    tags$td(style = pct_cell_style(pct_t1, TRUE),  pct_badge(pct_t1, TRUE)),
    tags$td(style = pct_cell_style(pct_t2, FALSE), pct_badge(pct_t2, FALSE)),
    tags$td(style = "padding:4px 6px;",
      selectInput(ns(paste0("contrib_eval_", sid)), label = NULL,
                  choices = name_contrib_choices(t1, t2, pct_t1, pct_t2),
                  selected = contrib_auto, width = "160px")
    ),
    indirect_bias_cell,
    tags$td(style = "padding:4px 8px; text-align:center; white-space:nowrap;", te_str),
    tags$td(style = "padding:4px 8px; text-align:center; white-space:nowrap;", nmr_str),
    tags$td(style = "padding:4px 6px;",
      selectInput(ns(paste0("sse_eval_", sid)), label = NULL,
                  choices = SSE_CHOICES, selected = sse_auto, width = "160px")
    ),
    tags$td(style = "padding:4px 6px;",
      selectInput(ns(paste0("ov_robmen_", sid)), label = NULL,
                  choices = ROBMEN_CHOICES, selected = robmen_auto, width = "120px"),
      render_reason(ns(paste0("ov_robmen_", sid)), ns(paste0("ov_robmen_reason_", sid)),
                    robmen_auto)
    )
  )
}

# =============================================================================
# UI FUNCTIONS
# =============================================================================
# The review-wide questions live on the Reporting bias overview; the automation
# switches live in the Advanced settings drawer. Input ids are unchanged so
# cinema(robmen = list(...)) defaults still reach them.
moduleC_conditions_ui <- function(id) {
  ns <- NS(id)
  tagList(
    build_question(ns, "q_grey", question_labels[["grey"]]),
    build_question(ns, "q_pub_bias", question_labels[["pub_bias"]]),
    build_question(ns, "q_registration", question_labels[["registration"]]),
    build_question(ns, "q_unpublished", question_labels[["unpublished"]],
                   c("None found" = "none")),
    build_why_popover(ns("why_questions")),
    uiOutput(ns("bias_order_ui")),
    uiOutput(ns("bias_add_ui")),
    uiOutput(ns("novel_agents_ui"))
  )
}

moduleC_settings_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Missing-evidence judgements"),
    checkboxInput(ns("auto_fill"),
      "Fill ROB-MEN judgements automatically (provisional ones are flagged)",
      value = TRUE, width = "100%"),
    checkboxInput(ns("auto_sync_d2"),
      "Send ROB-MEN ratings to Reporting bias automatically", value = TRUE, width = "100%"),
    checkboxInput(ns("effect_fallback"),
      "Use the observed direct effect when treatments are not ranked", value = FALSE,
      width = "100%"),
    numericInput(ns("contrib_threshold_pp"), "Contribution threshold (percentage points)",
                 value = 15, min = 0, step = 1, width = "100%")
  )
}

# =============================================================================
# SERVER FUNCTION
# =============================================================================
# robmen_defaults: optional list passed from R via cinema(robmen = list(...)):
#   bias_order, novel_agents, no_grey_lit, prior_pub_bias, registration,
#   unpub_consistent, auto_fill, auto_sync_d2, contrib_threshold_pp.
# Automatic 5a / 5b / indirect / 5 judgements for one NMA estimate. Pure so it
# can run without the ROB-MEN table inputs (which only exist once the tab has
# been rendered). `pairwise_overall` is only used for only-indirect estimates.
compute_robmen_auto_row <- function(comparison, te, evidence_type, t1, t2,
                                    pct_fav_t1, pct_fav_t2, sse_auto = "",
                                    pairwise_overall = NULL, threshold_pp = 15) {
  p1 <- if (length(pct_fav_t1) == 0 || is.na(pct_fav_t1[1])) 0 else pct_fav_t1[1]
  p2 <- if (length(pct_fav_t2) == 0 || is.na(pct_fav_t2[1])) 0 else pct_fav_t2[1]
  c_auto <- compute_auto_contrib(te, p1, p2, threshold_pp)
  i_auto <- ""
  if (identical(evidence_type, "indirect"))
    i_auto <- derive_indirect_bias(pairwise_overall, t1, t2)
  # NMR cannot always be computed; then small-study effects could not be judged
  s_auto <- if (length(sse_auto) > 0 && !is.na(sse_auto[1]) && nzchar(sse_auto[1]))
    sse_auto[1] else ROBMEN_SSE_NOT_JUDGED
  ov_auto <- compute_overall_robmen(
    c_auto, s_auto,
    evidence_type = evidence_type,
    indirect_bias = i_auto,
    pct_fav_t1    = p1,
    pct_fav_t2    = p2
  )
  data.frame(comparison = comparison, contrib_auto = c_auto, sse_auto = s_auto,
             indirect_auto = i_auto, robmen_auto = ov_auto,
             stringsAsFactors = FALSE)
}

# Thresholds for the sensitivity line on the Reporting bias overview.
ROBMEN_SENSITIVITY_PP <- c(10, 20)

# How many automatic ratings change when only the contribution threshold changes.
# `rows`: robmen_auto_df() columns plus evidence_type, pct_fav_t1 and pct_fav_t2.
count_threshold_changes <- function(rows, threshold_pp) {
  if (is.null(rows) || !nrow(rows)) return(0L)
  p1 <- ifelse(is.na(rows$pct_fav_t1), 0, rows$pct_fav_t1)
  p2 <- ifelse(is.na(rows$pct_fav_t2), 0, rows$pct_fav_t2)
  rating <- vapply(seq_len(nrow(rows)), function(i) {
    contrib <- compute_auto_contrib(NA_real_, p1[i], p2[i], threshold_pp)
    compute_overall_robmen(contrib, rows$sse_auto[i], rows$evidence_type[i],
                           rows$indirect_auto[i], p1[i], p2[i])
  }, character(1))
  sum(rating != rows$robmen_auto)
}

# User input wins; an absent or empty input (table not rendered yet) falls
# back to the automatic value.
robmen_input_or_auto <- function(input_value, auto_value) {
  if (is.null(input_value) || length(input_value) == 0 || !nzchar(input_value[1]))
    return(auto_value)
  as.character(input_value[1])
}

moduleC_server <- function(id, processed_data, cinema_module,
                           nma_settings = NULL, run_trigger = NULL,
                           go_to_cinema = NULL, robmen_defaults = NULL,
                           robmen_ready = function() TRUE,
                           next_domain = function() NULL) {

  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    defaults <- if (is.list(robmen_defaults)) robmen_defaults else list()

    # The staged review (_robmen_staged.R), one store per part so a step 2
    # confirmation does not recompute step 1 values.
    empty_review <- new_robmen_review()
    answers_rv <- reactiveVal(empty_review$answers)
    step2_rv <- reactiveVal(FALSE)
    pairs_rv <- reactiveVal(empty_review$pairs)
    estimates_rv <- reactiveVal(empty_review$estimates)
    counts_rv <- reactiveVal(empty_review$counts)
    assemble_review <- function() {
      list(answers = answers_rv(), is_step2_open = step2_rv(), pairs = pairs_rv(),
           estimates = estimates_rv(), counts = counts_rv())
    }
    set_review <- function(review) {
      answers_rv(review$answers)
      step2_rv(isTRUE(review$is_step2_open))
      pairs_rv(review$pairs)
      estimates_rv(review$estimates)
      counts_rv(review$counts)
    }

    # Apply scripted defaults to the static controls once, at start-up.
    observe({
      set_chk <- function(id, key) {
        v <- defaults[[key]]
        if (!is.null(v) && length(v) == 1 && !is.na(v))
          updateCheckboxInput(session, id, value = isTRUE(as.logical(v)))
      }
      set_chk("auto_fill",             "auto_fill")
      set_chk("auto_sync_d2",          "auto_sync_d2")
      set_chk("effect_fallback",       "effect_fallback")
      updateRadioButtons(session, "q_grey", selected = write_answer(defaults$no_grey_lit, "no"))
      updateRadioButtons(session, "q_pub_bias", selected = write_answer(defaults$prior_pub_bias))
      updateRadioButtons(session, "q_registration",
                         selected = write_answer(defaults$registration))
      updateRadioButtons(session, "q_unpublished",
                         selected = write_answer(defaults$unpub_consistent,
                                                   default_answer = "none"))
      thr <- suppressWarnings(as.numeric(defaults$contrib_threshold_pp))
      if (length(thr) == 1 && !is.na(thr) && thr >= 0)
        updateNumericInput(session, "contrib_threshold_pp", value = thr)
    }, priority = 1000)   # no reactive dependencies: runs exactly once

    contrib_threshold_pp <- reactive({
      val <- suppressWarnings(as.numeric(input$contrib_threshold_pp)[1])
      if (is.na(val) || !is.finite(val) || val < 0) 15 else val
    })

    # ------------------------------------------------------------------
    observeEvent(contrib_threshold_pp(), {
      record_decision(cinema_module$decision_log, "All comparisons",
                      "Rule: ROB-MEN contribution threshold (pp)",
                      "15", as.character(contrib_threshold_pp()))
    })

    # Automation settings
    # ------------------------------------------------------------------
    # Outcome direction ("desirable": lower = better) from the Configuration
    # tab. Every "favouring X" label produced by the auto rules depends on it.
    small_values <- reactive({
      s  <- tryCatch(if (!is.null(nma_settings)) nma_settings() else NULL,
                     error = function(e) NULL)
      sv <- s$small_value_desirable %||% "desirable"
      if (identical(sv, "undesirable")) "undesirable" else "desirable"
    })
    auto_fill_on <- reactive(isTRUE(input$auto_fill %||% TRUE))
    auto_sync_on <- reactive(isTRUE(input$auto_sync_d2 %||% TRUE))
    # Observed-effect fallback for unmeasured directions: off by default —
    # it systematically aligns the bias direction with the NMA result and,
    # combined with the NMR-based small-study-effects direction, pushes
    # estimates towards "High risk" without any reviewer input.
    effect_fallback_on <- reactive(isTRUE(input$effect_fallback %||% FALSE))
    qual_conditions <- reactive(read_answers(
      input$q_grey %||% "unsure", input$q_pub_bias %||% "unsure",
      input$q_registration %||% "unsure", input$q_unpublished %||% "none"))
    novel_agents <- reactive({
      v <- input$novel_agents
      if (is.null(v)) v <- defaults$novel_agents
      as.character(v %||% character(0))
    })
    # Bias-favour ordering: the selectize keeps the order in which items
    # were added (drag_drop plugin reorders), so its value IS the ranking.
    # The first select holds the treatment favoured most; "Add the next one" appends more.
    n_next_order <- reactiveVal(max(0L, length(robmen_normalize_bias_order(defaults$bias_order)) - 1L))
    order_ids <- function(n) c("bias_first", if (n > 0) paste0("bias_next_", seq_len(n)))
    bias_order <- reactive({
      ids <- order_ids(n_next_order())
      picked <- unlist(lapply(ids, function(id) input[[id]]))
      if (is.null(input$bias_first)) picked <- defaults$bias_order
      robmen_normalize_bias_order(picked)
    })
    observeEvent(input$bias_add, n_next_order(n_next_order() + 1L))

    # ------------------------------------------------------------------
    # Data accessors
    # ------------------------------------------------------------------
    pairwise_data <- reactive({
      res <- processed_data()
      req(!is.null(res), !is.null(res$data))
      res$data
    })

    cinema_res <- reactive({
      req(robmen_ready())
      cr <- cinema_module$cinema_results()
      validate(need(!is.null(cr),
        "Please run CINeMA analysis in Module B first."))
      cr
    })

    # ------------------------------------------------------------------
    # Stable NMA core. cinema_results() is invalidated by EVERY CINeMA
    # change — including our own Domain 2 sync and any D1/D3-D6 override —
    # so nothing in this module may depend on it directly, otherwise the
    # ROB-MEN tables would re-render (and lose user overrides) each time
    # ratings are synced. Instead a fingerprint of the fitted network is
    # kept and `nma_core_rv` is replaced only when the NMA itself changes.
    # ------------------------------------------------------------------
    auto_egger_trigger <- reactiveVal(0)
    last_net_key       <- reactiveVal(NULL)
    nma_core_rv        <- reactiveVal(NULL)

    # cinema_res() already waits for a fitted network. Keep its first valid event.
    observeEvent(cinema_res(), {
      cr <- tryCatch(cinema_res(), error = function(e) NULL)
      if (is.null(cr) || is.null(cr$net)) return()
      mt <- if (identical(cr$model_type, "random")) "random" else "common"
      te_mat <- tryCatch(
        if (mt == "random") cr$net$TE.random else cr$net$TE.common,
        error = function(e) NULL)
      new_key <- list(
        trts      = sort(cr$net$trts),
        studlab   = sort(cr$net$studlab),
        sm        = cr$net$sm,
        n_studies = cr$net$k,
        model     = mt,
        comps     = cr$merged$comparison,
        te        = if (is.null(te_mat)) NULL else round(unname(te_mat), 6)
      )
      if (!identical(new_key, last_net_key())) {
        # A different network means different comparisons and estimates.
        set_review(new_robmen_review())
        last_net_key(new_key)
        nma_core_rv(list(
          net         = cr$net,
          model_type  = mt,
          comp_labels = cr$merged$comparison,
          nsplit      = cr$nsplit,
          contrib     = cr$contrib,
          sm          = cr$net$sm %||% ""
        ))
        df <- tryCatch(pairwise_data(), error = function(e) NULL)
        if (!is.null(df) && nrow(df) > 0) {
          auto_egger_trigger(auto_egger_trigger() + 1)
        }
      }
    }, ignoreNULL = TRUE)

    nma_core <- reactive({
      core <- nma_core_rv()
      validate(need(!is.null(core),
        "Please run CINeMA analysis in Module B first."))
      core
    })
    nma_net <- reactive({ nma_core()$net })

    treatments <- reactive({
      core <- tryCatch(nma_core(), error = function(e) NULL)
      if (is.null(core)) character(0) else sort(core$net$trts)
    })
    output$novel_agents_ui <- renderUI({
      trts <- treatments()
      sel  <- isolate(input$novel_agents) %||% defaults$novel_agents
      selectizeInput(ns("novel_agents"),
        label = "New treatments with only a few early trials",
        choices = trts, selected = intersect(as.character(sel %||% character(0)), trts),
        multiple = TRUE, width = "100%",
        options = list(plugins = list("remove_button"),
                       placeholder = if (length(trts)) "None" else "Run the analysis first"))
    })

    # An order read from a review file replaces the selects once, until the
    # browser sends it back.
    restored_order <- reactiveVal(NULL)
    observe({
      restored <- restored_order()
      if (!is.null(restored) && identical(as.character(bias_order()), as.character(restored)))
        restored_order(NULL)
    })
    output$bias_order_ui <- renderUI({
      trts <- treatments()
      default <- robmen_normalize_bias_order(defaults$bias_order)
      restored <- restored_order()
      ids <- order_ids(n_next_order())
      make_select <- function(k) {
        sel <- if (!is.null(restored)) restored[k] else isolate(input[[ids[k]]]) %||% default[k]
        sel <- if (is.na(sel) || !sel %in% trts) "" else sel
        selectInput(ns(ids[k]),
          if (k == 1) "Which treatment would missing evidence favour most?"
          else "And next",
          choices = c("None" = "", trts), selected = sel, width = "100%")
      }
      tagList(lapply(seq_along(ids), make_select))
    })
    output$bias_add_ui <- renderUI({
      n <- n_next_order()
      last_choice <- input[[order_ids(n)[n + 1L]]] %||% ""
      if (nzchar(last_choice) && n + 1L < length(treatments())) {
        actionLink(ns("bias_add"), "Add the next one")
      }
    })

    # ------------------------------------------------------------------
    # All pairwise comparisons
    # ------------------------------------------------------------------
    direct_comps_df <- reactive({
      df <- pairwise_data()
      df %>%
        mutate(
          t1c      = pmin(t1, t2),
          t2c      = pmax(t1, t2),
          comp_key = paste(t1c, t2c, sep = ":")
        ) %>%
        group_by(comp_key) %>%
        summarise(t1 = first(t1c), t2 = first(t2c),
                  n_direct = n(),
                  n_total  = if (all(is.na(n))) NA_integer_
                             else as.integer(sum(n, na.rm = TRUE)),
                  .groups = "drop") %>%
        arrange(comp_key)
    })

    indirect_comps_df <- reactive({
      net      <- nma_net()
      trts     <- sort(net$trts)
      dir_keys <- direct_comps_df()$comp_key
      expand.grid(t1 = trts, t2 = trts, stringsAsFactors = FALSE) %>%
        filter(t1 < t2) %>%
        mutate(comp_key = paste(t1, t2, sep = ":"),
               n_direct = 0L) %>%
        filter(!comp_key %in% dir_keys) %>%
        arrange(comp_key)
    })

    all_comps_df <- reactive({
      dc <- direct_comps_df()   %>% mutate(is_direct = TRUE)
      ic <- indirect_comps_df() %>% mutate(is_direct = FALSE,
                                           n_total = NA_integer_)
      bind_rows(dc, ic) %>% arrange(comp_key)
    })

    # ------------------------------------------------------------------
    # "Total identified in the SR" counts (k_sr / n_sr) — read from the
    # editable cells of the pairwise table. These two numbers are the
    # single user-facing driver of Group B/C classification and of the
    # ROB-ME Q1 answer (see _robmen_auto.R).
    # ------------------------------------------------------------------
    read_num_input <- function(id) {
      v <- suppressWarnings(as.numeric(input[[id]]))
      if (length(v) == 0 || is.na(v[1]) || !is.finite(v[1])) NA_real_ else v[1]
    }

    # SR totals read straight from the data sheet: Module A keeps every
    # study x treatment pair present in the sheet (including rows whose
    # outcome cells are blank) as `sr_pairs`. NULL when the sheet has no
    # such rows — then the editable cells are the only source.
    sr_reference <- reactive({
      res <- tryCatch(processed_data(), error = function(e) NULL)
      if (is.null(res)) return(NULL)
      tryCatch(robmen_sr_reference(res$sr_pairs), error = function(e) NULL)
    })
    sr_ref_row <- function(ref, ck) {
      if (is.null(ref)) return(NULL)
      r <- ref[ref$comp_key == ck, , drop = FALSE]
      if (nrow(r) == 0) NULL else r
    }

    # A typed count wins only until the data change: the old cells still hold
    # the previous sheet's numbers until the table is drawn again.
    counts_reset_pending <- reactiveVal(FALSE)
    get_default_study_count <- function(comps, ref) {
      reported <- ifelse(comps$is_direct, comps$n_direct, 0L)
      in_review <- vapply(comps$comp_key, function(ck) {
        r <- sr_ref_row(ref, ck)
        if (is.null(r)) NA_real_ else as.numeric(r$k_sr[1])
      }, numeric(1))
      ifelse(is.na(in_review), reported, in_review)
    }
    observeEvent(processed_data(), {
      comps <- tryCatch(isolate(all_comps_df()), error = function(e) NULL)
      if (is.null(comps)) return()
      counts_reset_pending(TRUE)
      defaults_now <- get_default_study_count(comps, isolate(sr_reference()))
      for (i in seq_len(nrow(comps))) {
        updateNumericInput(session, paste0("n_sr_k_", safe_id(comps$comp_key[i])),
                           value = defaults_now[i])
      }
    }, ignoreInit = TRUE, priority = 1000)
    observe({
      if (!counts_reset_pending()) return()
      comps <- tryCatch(all_comps_df(), error = function(e) NULL)
      if (is.null(comps)) return()
      typed <- vapply(comps$comp_key, function(ck) read_num_input(paste0("n_sr_k_", safe_id(ck))),
                      numeric(1))
      shown <- get_default_study_count(comps, sr_reference())
      if (all(is.na(typed) | typed == shown)) counts_reset_pending(FALSE)
    })

    sr_totals <- reactive({
      comps <- tryCatch(all_comps_df(), error = function(e) NULL)
      if (is.null(comps) || nrow(comps) == 0)
        return(data.frame(comp_key = character(0), k_sr = numeric(0),
                          n_sr = numeric(0), stringsAsFactors = FALSE))
      ref <- sr_reference()
      is_reset_pending <- counts_reset_pending()
      # The cell wins once it exists; before the table is rendered (or when
      # the cell is blank) fall back to the sheet-derived totals so the
      # automation is right from the first render.
      edits <- counts_rv()
      pick <- function(ck, col) {
        edited <- edits[[col]][match(ck, edits$key)]
        if (length(edited) && !is.na(edited)) return(edited)
        id  <- paste0(if (col == "k_sr") "n_sr_k_" else "n_sr_n_", safe_id(ck))
        val <- if (is_reset_pending) NA_real_ else read_num_input(id)
        if (!is.na(val)) return(val)
        r <- sr_ref_row(ref, ck)
        if (is.null(r)) NA_real_ else as.numeric(r[[col]][1])
      }
      data.frame(
        comp_key = comps$comp_key,
        k_sr = vapply(comps$comp_key, pick, numeric(1), col = "k_sr"),
        n_sr = vapply(comps$comp_key, pick, numeric(1), col = "n_sr"),
        stringsAsFactors = FALSE
      )
    })

    # ------------------------------------------------------------------
    # Group B/C classification (Chiocchia 2021), derived automatically:
    #   Group A: direct evidence for this outcome (k_reported > 0)
    #   Group B: indirect comparison with k_sr >= 1 — studies exist in the
    #            SR but did NOT report this outcome
    #            → within-study bias assessable (ROB-ME Q1 = Yes by definition)
    #            → across-study bias not applicable (no outcome data)
    #   Group C: indirect comparison with no SR studies at all
    #            → qualitative across-study judgement only
    # The "→ Group B" / "← Group C" buttons simply set k_sr to 1 / 0.
    # ------------------------------------------------------------------
    group_b_keys <- reactive({
      ic <- tryCatch(indirect_comps_df(), error = function(e) NULL)
      st <- tryCatch(sr_totals(),         error = function(e) NULL)
      if (is.null(ic) || is.null(st) || nrow(ic) == 0) return(character(0))
      ks <- st$k_sr[match(ic$comp_key, st$comp_key)]
      ic$comp_key[!is.na(ks) & ks > 0]
    })
    # Debounced copy drives the (expensive) pairwise-table re-render so a
    # user typing "12" into a cell does not lose focus after the "1".
    group_b_keys_debounced <- debounce(group_b_keys, 700)
    # Kept for callers that still expect a reactiveVal-style accessor.
    group_b_keys_rv <- function() group_b_keys()

    group_b_comps_df <- reactive({
      ic   <- tryCatch(indirect_comps_df(), error = function(e) NULL)
      if (is.null(ic)) return(data.frame(comp_key=character(), t1=character(),
                                          t2=character(), n_direct=integer(),
                                          stringsAsFactors=FALSE))
      keys <- group_b_keys_debounced()
      ic %>% filter(comp_key %in% keys)
    })

    group_c_comps_df <- reactive({
      ic   <- tryCatch(indirect_comps_df(), error = function(e) NULL)
      if (is.null(ic)) return(data.frame(comp_key=character(), t1=character(),
                                          t2=character(), n_direct=integer(),
                                          stringsAsFactors=FALSE))
      keys <- group_b_keys_debounced()
      ic %>% filter(!comp_key %in% keys)
    })

    # Toggle a comparison between Group B and Group C by editing k_sr
    grpb_observers_created <- reactiveVal(FALSE)
    observe({
      ic <- tryCatch(indirect_comps_df(), error = function(e) NULL)
      if (is.null(ic) || grpb_observers_created()) return()
      grpb_observers_created(TRUE)
      for (i in seq_len(nrow(ic))) {
        local({
          ck_i  <- ic$comp_key[i]
          sid_i <- safe_id(ck_i)
          observeEvent(input[[paste0("grpb_toggle_", sid_i)]], {
            cur <- read_num_input(paste0("n_sr_k_", sid_i))
            new_val <- if (!is.na(cur) && cur > 0) 0 else 1
            updateNumericInput(session, paste0("n_sr_k_", sid_i), value = new_val)
          }, ignoreNULL = TRUE, ignoreInit = TRUE)
        })
      }
    })

    # ------------------------------------------------------------------
    # Egger's test (button-triggered OR auto-triggered after CINeMA)
    # ------------------------------------------------------------------
    run_egger_counter <- reactiveVal(0)
    observeEvent(auto_egger_trigger(), {
      run_egger_counter(run_egger_counter() + 1)
    }, ignoreInit = TRUE, ignoreNULL = TRUE)

    egger_df <- eventReactive(run_egger_counter(), {
      df     <- pairwise_data()
      comps  <- direct_comps_df()
      sv_now <- small_values()

      results <- lapply(seq_len(nrow(comps)), function(i) {
        sub <- df %>%
          filter((t1 == comps$t1[i] & t2 == comps$t2[i]) |
                 (t1 == comps$t2[i] & t2 == comps$t1[i]))
        n_s <- nrow(sub)

        if (n_s < 10) {
          return(data.frame(
            comp_key    = comps$comp_key[i],
            n_s         = n_s,
            n_few       = TRUE,
            egger_p     = NA_real_,
            egger_bias  = NA_real_,
            egger_eff   = NA_real_,
            across_auto = "",
            stringsAsFactors = FALSE
          ))
        }

        # Normalise y to canonical direction: positive = t2c (alphabetically larger)
        sub <- sub %>%
          mutate(y = ifelse(t1 == comps$t1[i] & t2 == comps$t2[i], y, -y))

        eg <- tryCatch({
          # Egger's weighted regression (linreg):
          #   y_i/se_i = bias + eff * (1/se_i)
          # where bias = intercept (asymmetry), eff = effect at SE=0.
          y_std <- sub$y / sub$se
          x_std <- 1    / sub$se
          fit   <- lm(y_std ~ x_std)
          b_int <- coef(fit)[1]   # bias (intercept)
          b_eff <- coef(fit)[2]   # eff  (slope = TE at SE=0)

          # Egger p-value via metabias (supporting information)
          m  <- metagen(TE = sub$y, seTE = sub$se, studlab = sub$studlab,
                        sm = "MD", common = FALSE, random = TRUE)
          mb <- metabias(m, method = "linreg")
          p_v <- {
            pv <- mb$p.value
            if (is.null(pv) || length(pv) == 0) NA_real_ else as.numeric(pv)[1]
          }

          list(p = p_v, bias = b_int, eff = b_eff)
        }, error = function(e) {
          list(p = NA_real_, bias = NA_real_, eff = NA_real_)
        })

        # Egger's test is supporting information; the answers decide the rating.
        fav <- robmen_favoured_treatment(eg$bias, comps$t1[i], comps$t2[i], sv_now)
        across_auto <- if (!is.na(eg$p) && eg$p < 0.05 && !is.na(fav))
          paste("Small-study effects favouring", fav) else "No small-study effects shown"

        data.frame(
          comp_key    = comps$comp_key[i],
          n_s         = n_s,
          n_few       = FALSE,
          egger_p     = eg$p,
          egger_bias  = eg$bias,
          egger_eff   = eg$eff,
          across_auto = across_auto,
          stringsAsFactors = FALSE
        )
      })
      bind_rows(results)
    })

    # ------------------------------------------------------------------
    # Pooled direct estimate per comparison (inverse-variance, canonical
    # t1c vs t2c direction). Used only to READ A DIRECTION for the
    # provisional auto judgements; it is not a replacement for the NMA.
    # ------------------------------------------------------------------
    pooled_direct_df <- reactive({
      df    <- pairwise_data()
      comps <- direct_comps_df()
      lapply(seq_len(nrow(comps)), function(i) {
        sub <- df %>%
          filter((t1 == comps$t1[i] & t2 == comps$t2[i]) |
                 (t1 == comps$t2[i] & t2 == comps$t1[i])) %>%
          mutate(y_can = ifelse(t1 == comps$t1[i] & t2 == comps$t2[i], y, -y)) %>%
          filter(!is.na(y_can), !is.na(se), se > 0)
        if (nrow(sub) == 0)
          return(data.frame(comp_key = comps$comp_key[i], te = NA_real_,
                            se = NA_real_, stringsAsFactors = FALSE))
        w <- 1 / sub$se^2
        data.frame(comp_key = comps$comp_key[i],
                   te = sum(sub$y_can * w) / sum(w),
                   se = sqrt(1 / sum(w)),
                   stringsAsFactors = FALSE)
      }) %>% bind_rows()
    })

    # ------------------------------------------------------------------
    # ① Within-study bias (Component 1) — AUTO.
    # Chiocchia 2021: Component 1 assesses SELECTIVE NON-REPORTING OF
    # OUTCOMES — whether studies identified in the SR failed to report the
    # outcome of interest. That is exactly what the "Total identified in the
    # SR" count expresses, so ROB-ME Q1 is answered from k_sr vs k:
    #   k_sr == k -> Q1 = No  -> "No bias detected"
    #   k_sr >  k -> Q1 = Yes -> provisional "Suspected bias favouring X",
    #                X = treatment favoured by the observed effect (pooled
    #                direct for Group A, NMA estimate for Group B)
    # Provisional rows are flagged and should be confirmed via ROB-ME.
    # It is still NOT proxied from RoB 2 scores (not Domain 3 / Domain 5).
    # ------------------------------------------------------------------
    within_auto_df <- reactive({
      comps <- tryCatch(all_comps_df(),   error = function(e) NULL)
      st    <- tryCatch(sr_totals(),      error = function(e) NULL)
      pool  <- tryCatch(pooled_direct_df(), error = function(e) NULL)
      ref   <- sr_reference()
      sv    <- small_values()
      ord   <- bias_order()
      fb    <- effect_fallback_on()
      if (is.null(comps) || nrow(comps) == 0)
        return(data.frame(comp_key = character(0), grp = character(0),
                          rating = character(0), provisional = logical(0),
                          note = character(0), k_sr = numeric(0),
                          n_missing = numeric(0), stringsAsFactors = FALSE))
      lapply(seq_len(nrow(comps)), function(i) {
        ck   <- comps$comp_key[i]
        k_rep <- if (isTRUE(comps$is_direct[i])) comps$n_direct[i] else 0
        k_sr <- if (!is.null(st)) st$k_sr[match(ck, st$comp_key)] else NA_real_
        grp  <- robmen_group_auto(k_rep, k_sr)
        if (grp == "C")
          return(data.frame(comp_key = ck, grp = grp, rating = "",
                            provisional = FALSE, note = "",
                            k_sr = k_sr, n_missing = 0,
                            stringsAsFactors = FALSE))
        # Direction sources: the ordering always; the observed DIRECT effect
        # (with its CI) only for Group A and only when the fallback is on.
        te <- lo <- hi <- NA_real_
        if (grp == "A" && !is.null(pool)) {
          pr <- pool[pool$comp_key == ck, , drop = FALSE]
          if (nrow(pr) > 0 && !is.na(pr$te[1]) && !is.na(pr$se[1])) {
            te <- pr$te[1]
            lo <- te - 1.96 * pr$se[1]
            hi <- te + 1.96 * pr$se[1]
          }
        }
        res <- robmen_within_auto(k_rep, k_sr, te, comps$t1[i], comps$t2[i], sv,
                                  bias_order = ord, lo = lo, hi = hi,
                                  effect_fallback = fb && grp == "A")
        note <- res$note
        rr <- sr_ref_row(ref, ck)
        if (res$n_missing > 0 && !is.null(rr) && nzchar(rr$missing[1]))
          note <- paste0(note, " From the data sheet: ", rr$missing[1], ".")
        data.frame(comp_key = ck, grp = grp, rating = res$rating,
                   provisional = res$provisional, note = note,
                   k_sr = k_sr, n_missing = res$n_missing,
                   stringsAsFactors = FALSE)
      }) %>% bind_rows()
    })

    # ------------------------------------------------------------------
    # ② Across-study bias (Component 2) — AUTO.
    #   Groups A and C : review-level qualitative conditions decide
    #   Group A, k >= 10 : Egger's test added as supporting information
    #   Group B          : the answers too (official util.R offers across-study
    #                      bias for every group); no direct effect to use
    # ------------------------------------------------------------------
    across_auto_df <- reactive({
      comps <- tryCatch(all_comps_df(),   error = function(e) NULL)
      eg    <- tryCatch(egger_df(),       error = function(e) NULL)
      pool  <- tryCatch(pooled_direct_df(), error = function(e) NULL)
      wa    <- tryCatch(within_auto_df(), error = function(e) NULL)
      sv    <- small_values()
      conds <- qual_conditions()
      nov   <- novel_agents()
      ord   <- bias_order()
      fb    <- effect_fallback_on()
      if (is.null(comps) || nrow(comps) == 0)
        return(data.frame(comp_key = character(0), grp = character(0),
                          rating = character(0), provisional = logical(0),
                          source = character(0), note = character(0),
                          stringsAsFactors = FALSE))
      lapply(seq_len(nrow(comps)), function(i) {
        ck  <- comps$comp_key[i]
        grp <- if (!is.null(wa)) wa$grp[match(ck, wa$comp_key)] else
                 if (isTRUE(comps$is_direct[i])) "A" else "C"
        if (is.na(grp)) grp <- "C"
        te <- lo <- hi <- NA_real_
        if (grp == "A" && !is.null(pool)) {
          pr <- pool[pool$comp_key == ck, , drop = FALSE]
          if (nrow(pr) > 0 && !is.na(pr$te[1]) && !is.na(pr$se[1])) {
            te <- pr$te[1]
            lo <- te - 1.96 * pr$se[1]
            hi <- te + 1.96 * pr$se[1]
          }
        }
        res <- robmen_across_qual_auto(te, comps$t1[i], comps$t2[i], sv,
                                       conditions = conds, novel_agents = nov,
                                       bias_order = ord, lo = lo, hi = hi,
                                       effect_fallback = fb && grp == "A")
        source <- "qual"
        k <- if (isTRUE(comps$is_direct[i])) comps$n_direct[i] else 0L
        r <- if (grp == "A" && !is.null(eg)) eg[eg$comp_key == ck, , drop = FALSE]
        if (!is.null(r) && nrow(r) > 0 && !isTRUE(r$n_few[1])) {
          res <- robmen_egger_auto(res, r$egger_p[1], k)
          source <- "egger"
        }
        data.frame(comp_key = ck, grp = grp, rating = res$rating,
                   provisional = res$provisional, source = source,
                   note = res$note, stringsAsFactors = FALSE)
      }) %>% bind_rows()
    })

    # ------------------------------------------------------------------
    # Auto-fill observer with override tracking.
    # `auto_pushed[[id]]` remembers the last auto value written to a
    # dropdown. If the dropdown now holds something else, the user changed
    # it and the auto rule keeps its hands off; "↺ auto" clears the memory.
    # ------------------------------------------------------------------
    auto_pushed <- reactiveValues()

    push_auto <- function(id, auto_val, force = FALSE) {
      if (is.null(auto_val) || is.na(auto_val) || !nzchar(auto_val)) return(FALSE)
      cur  <- isolate(input[[id]])
      last <- isolate(auto_pushed[[id]])
      user_overrode <- !force && !is.null(cur) && nzchar(cur) &&
                       !is.null(last) && !identical(cur, last)
      if (user_overrode) return(FALSE)
      if (is.null(cur) || !identical(cur, auto_val))
        updateSelectInput(session, id, selected = auto_val)
      auto_pushed[[id]] <- auto_val
      TRUE
    }

    observe({
      if (!auto_fill_on()) return()
      wa <- tryCatch(within_auto_df(), error = function(e) NULL)
      aa <- tryCatch(across_auto_df(), error = function(e) NULL)
      if (!is.null(wa)) {
        for (i in seq_len(nrow(wa))) {
          if (wa$grp[i] %in% c("A", "B"))
            push_auto(paste0("within_", safe_id(wa$comp_key[i])), wa$rating[i])
        }
      }
      if (!is.null(aa)) {
        for (i in seq_len(nrow(aa))) {
          if (aa$grp[i] %in% c("A", "B", "C"))
            push_auto(paste0("across_", safe_id(aa$comp_key[i])), aa$rating[i])
        }
      }
    }, priority = -50)

    # "↺ auto" header buttons: discard manual edits in a column
    reset_col_to_auto <- function(col) {
      df <- tryCatch(if (col == "within") within_auto_df() else across_auto_df(),
                     error = function(e) NULL)
      if (is.null(df)) return()
      ok_grp <- if (col == "within") c("A", "B") else c("A", "B", "C")
      for (i in seq_len(nrow(df))) {
        if (!df$grp[i] %in% ok_grp) next
        id <- paste0(col, "_", safe_id(df$comp_key[i]))
        auto_pushed[[id]] <- NULL
        push_auto(id, df$rating[i], force = TRUE)
      }
    }
    observeEvent(input$reset_within_auto, reset_col_to_auto("within"))
    observeEvent(input$reset_across_auto, reset_col_to_auto("across"))

    # Which rows differ from their auto value right now (live)
    overridden_keys <- reactive({
      wa <- tryCatch(within_auto_df(), error = function(e) NULL)
      aa <- tryCatch(across_auto_df(), error = function(e) NULL)
      out <- character(0)
      chk <- function(df, col, grps) {
        if (is.null(df)) return(character(0))
        keys <- character(0)
        for (i in seq_len(nrow(df))) {
          if (!df$grp[i] %in% grps) next
          cur <- input[[paste0(col, "_", safe_id(df$comp_key[i]))]]
          if (!is.null(cur) && nzchar(cur) && !identical(cur, df$rating[i]))
            keys <- c(keys, df$comp_key[i])
        }
        keys
      }
      unique(c(chk(wa, "within", c("A", "B")), chk(aa, "across", c("A", "B", "C"))))
    })

    # Live status line above the pairwise table
    output$auto_status_ui <- renderUI({
      wa <- tryCatch(within_auto_df(), error = function(e) NULL)
      aa <- tryCatch(across_auto_df(), error = function(e) NULL)
      if (is.null(wa) || is.null(aa) || nrow(wa) == 0) return(NULL)
      rows <- data.frame(
        comp_key           = wa$comp_key,
        grp                = wa$grp,
        within_rating      = wa$rating,
        within_provisional = wa$provisional,
        across_rating      = aa$rating[match(wa$comp_key, aa$comp_key)],
        across_provisional = aa$provisional[match(wa$comp_key, aa$comp_key)],
        across_source      = aa$source[match(wa$comp_key, aa$comp_key)],
        stringsAsFactors   = FALSE
      )
      s  <- robmen_auto_summary(rows)
      ov <- overridden_keys()
      on <- auto_fill_on()
      ref <- sr_reference()
      n_prov <- length(s$prov_keys)
      div(class = if (n_prov > 0) "alert alert-warning" else "alert alert-success",
          style = "font-size:0.86em; padding:8px 12px; margin-bottom:8px;",
        icon(if (n_prov > 0) "triangle-exclamation" else "check-circle"),
        strong(if (on) " Auto-fill on. " else " Auto-fill off. "),
        sprintf("%d comparisons: Group A %d · B %d · C %d.", s$n, s$n_a, s$n_b, s$n_c),
        if (!is.null(ref)) sprintf(
          " SR totals pre-filled from the data sheet (%d comparison%s with studies that did not report this outcome).",
          sum(ref$k_sr > ref$k_rep), if (sum(ref$k_sr > ref$k_rep) == 1) "" else "s")
        else " SR totals default to the reporting count (edit the cells, or keep unreported studies in the sheet with blank outcome cells).",
        " ① auto ", strong(s$n_within_auto + s$n_within_prov), " / ② from the answers ",
        strong(s$n_across_egger + s$n_across_qual), ", with Egger's test ",
        strong(s$n_across_egger), ". ",
        if (n_prov > 0) tagList(
          tags$br(),
          strong(sprintf("%d row%s carry a provisional judgement and need confirmation: ",
                         n_prov, if (n_prov == 1) "" else "s")),
          paste(s$prov_keys, collapse = ", "), "."
        ) else " No provisional judgements — all rows are fully auto-rated.",
        if (length(ov) > 0) tagList(
          tags$br(),
          tags$span(style = "color:#6c757d;",
            sprintf("Manually edited (auto will not overwrite): %s.",
                    paste(ov, collapse = ", ")))
        ),
        {
          stale <- pw_stale_keys()
          if (length(stale) > 0) tagList(
            tags$br(),
            tags$span(style = "color:#b45309;",
              icon("triangle-exclamation"),
              sprintf(paste0(" \u2462 keeps your choice for %s, but \u2460 / \u2461 have",
                             " changed since. Check it; \u201cauto\u201d in the \u2462",
                             " header replaces it with the proposal."),
                      paste(stale, collapse = ", "))))
        },
        {
          conflicts <- robmen_order_conflicts(bias_order(), novel_agents())
          if (length(conflicts) > 0) tagList(
            tags$br(),
            tags$span(style = "color:#b45309;",
              icon("triangle-exclamation"),
              sprintf(" The bias-favour ordering ranks the novel agent%s %s below another treatment; a novel agent should be at the top. Directions follow the ordering as given.",
                      if (length(conflicts) == 1) "" else "s",
                      paste(conflicts, collapse = ", ")))
          )
        }
      )
    })

    # ------------------------------------------------------------------
    # ROB-ME Step 2 Helper: per-comparison modal with Q1 + Q2
    # Decision logic mapped to ROB-MEN's two pairwise categories:
    #   No suspected selective non-reporting → No bias detected
    #   Suspected selective non-reporting → Suspected bias favouring X
    # ------------------------------------------------------------------
    robme_observers_created <- reactiveVal(FALSE)

    observe({
      dc <- tryCatch(direct_comps_df(), error = function(e) NULL)
      if (is.null(dc) || robme_observers_created()) return()
      robme_observers_created(TRUE)

      for (i in seq_len(nrow(dc))) {
        local({
          ck_i  <- dc$comp_key[i]
          sid_i <- safe_id(ck_i)
          t1_i  <- dc$t1[i]   # capture t1/t2 in local scope to avoid closure bug
          t2_i  <- dc$t2[i]

          # Show modal on ROB-ME button click
          observeEvent(input[[paste0("robme_q_", sid_i)]], {
            showModal(modalDialog(
              title = tagList(icon("clipboard-check"),
                              paste(" ROB-ME Step 2:", ck_i)),
              size  = "l",
              easyClose = TRUE,

              div(class = "alert alert-info",
                  style = "font-size:0.9em;",
                  strong("ROB-ME Step 2 — Within-study bias (Selective non-reporting)"),
                  br(),
                  "Page MJ, Sterne JAC et al. BMJ 2023. Assesses whether eligible",
                  " studies are missing results for the outcome because of the",
                  " direction, magnitude or statistical significance of those results."),

              # Forest plot for reference
              h5(style = "margin-top:12px;",
                 icon("chart-bar"), " Forest plot — studies included in this comparison"),
              p(style = "color:#666; font-size:0.85em; margin-bottom:4px;",
                "Use this to check which studies reported the outcome.",
                " Studies absent from your SR screen but eligible may indicate selective non-reporting."),
              plotlyOutput(ns(paste0("robme_forest_", sid_i)), height = "280px"),

              hr(),

              # Warning about missing outcome studies
              uiOutput(ns(paste0("robme_missing_warn_", sid_i))),

              selectInput(
                ns(paste0("robme_q1_", sid_i)),
                label = tagList(
                  strong("Q1:"),
                  " Were there any eligible studies for this comparison that were",
                  " identified in the systematic review but did",
                  strong(" NOT"), " report results for the target outcome?"),
                choices = c(
                  "(select)" = "",
                  "No — all identified studies reported the outcome" = "no",
                  "Unclear — uncertain whether any studies are missing" = "unclear",
                  "Yes — at least one identified study did not report results" = "yes"
                ),
                selected = ""
              ),

              uiOutput(ns(paste0("robme_q2_ui_", sid_i))),

              hr(),
              uiOutput(ns(paste0("robme_preview_", sid_i))),

              footer = tagList(
                actionButton(ns(paste0("robme_apply_", sid_i)),
                             "Apply to Within-study column",
                             class = "btn btn-primary",
                             icon  = icon("check")),
                modalButton("Cancel")
              )
            ))
          }, ignoreNULL = TRUE, ignoreInit = TRUE)

          # Forest plot inside ROB-ME modal
          output[[paste0("robme_forest_", sid_i)]] <- renderPlotly({
            df_pw <- tryCatch(pairwise_data(), error = function(e) NULL)
            req(!is.null(df_pw))

            sub <- df_pw %>%
              filter((t1 == t1_i & t2 == t2_i) |
                     (t1 == t2_i & t2 == t1_i)) %>%
              mutate(
                # Canonicalise direction: positive = t2_i (alphabetically larger)
                y_can = ifelse(t1 == t1_i & t2 == t2_i, y, -y),
                ci_lo = y_can - 1.96 * se,
                ci_hi = y_can + 1.96 * se,
                rob   = as.character(rob)
              ) %>%
              arrange(y_can)

            validate(need(nrow(sub) >= 1,
                          "No studies found for this comparison."))

            # Pooled estimate (inverse-variance weighted)
            w      <- 1 / sub$se^2
            pool   <- sum(sub$y_can * w) / sum(w)
            pool_se <- sqrt(1 / sum(w))
            pool_lo <- pool - 1.96 * pool_se
            pool_hi <- pool + 1.96 * pool_se

            rob_col <- c("low" = "#5cb85c", "some concerns" = "#f0ad4e",
                         "high" = "#d9534f")

            # Study rows (include n if available)
            has_n <- "n" %in% names(sub) && any(!is.na(sub$n))
            study_df <- sub %>%
              mutate(
                y_pos   = seq_len(n()),
                col     = rob_col[rob],
                col     = ifelse(is.na(col), "#888888", col),
                label   = if (has_n) paste0(studlab, " (n=", n, ")") else studlab,
                tip     = paste0(studlab,
                                 if (has_n) paste0(" (n=", n, ")") else "",
                                 "<br>Effect: ", round(y_can, 3),
                                 " [", round(ci_lo, 3), ", ", round(ci_hi, 3), "]",
                                 "<br>ROB: ", rob)
              )

            pool_y <- nrow(sub) + 1.5

            p <- plot_ly() %>%
              # CI lines (one segment per study)
              add_segments(data = study_df,
                           x = ~ci_lo, xend = ~ci_hi,
                           y = ~y_pos, yend = ~y_pos,
                           color = I("grey50"),
                           line  = list(width = 2),
                           hoverinfo = "none",
                           showlegend = FALSE) %>%
              # Point estimates: neutral colour. RoB is shown in CINeMA Domain 1
              # and would only add visual noise to a forest plot whose purpose is
              # to read effect direction and small-study patterns.
              add_markers(data = study_df,
                          x = ~y_can, y = ~y_pos,
                          marker = list(size = 9, color = "#666666"),
                          showlegend = FALSE,
                          text   = ~tip, hoverinfo = "text") %>%
              # Pooled: diamond
              add_polygons(
                x = c(pool_lo, pool, pool_hi, pool,  pool_lo),
                y = c(pool_y,  pool_y + 0.4, pool_y, pool_y - 0.4, pool_y),
                fillcolor = "steelblue",
                line = list(color = "steelblue"),
                hoverinfo = "text",
                text = paste0("Pooled: ", round(pool, 3),
                              " [", round(pool_lo, 3), ", ", round(pool_hi, 3), "]"),
                showlegend = FALSE
              ) %>%
              # Null line
              add_segments(x = 0, xend = 0,
                           y = 0, yend = pool_y + 1,
                           line = list(color = "grey", dash = "dot", width = 1),
                           hoverinfo = "none", showlegend = FALSE) %>%
              layout(
                xaxis = list(title = paste0("Effect size (", ck_i, ")"),
                             zeroline = FALSE),
                yaxis = list(
                  tickvals = c(study_df$y_pos, pool_y),
                  ticktext = c(study_df$label, "Pooled"),
                  autorange = "reversed",
                  title = ""
                ),
                margin = list(l = 120, r = 20, t = 10, b = 40),
                plot_bgcolor  = "white",
                paper_bgcolor = "white"
              )

            p
          })

          # Missing outcome studies warning
          output[[paste0("robme_missing_warn_", sid_i)]] <- renderUI({
            df_pw <- tryCatch(pairwise_data(), error = function(e) NULL)
            if (is.null(df_pw)) return(NULL)

            n_reported <- df_pw %>%
              filter((t1 == t1_i & t2 == t2_i) |
                     (t1 == t2_i & t2 == t1_i)) %>%
              pull(studlab) %>%
              unique() %>%
              length()

            ck_ref <- paste(pmin(t1_i, t2_i), pmax(t1_i, t2_i), sep = ":")
            rr <- sr_ref_row(sr_reference(), ck_ref)
            sheet_missing <- if (!is.null(rr) && nzchar(rr$missing[1]))
              strsplit(rr$missing[1], "; ", fixed = TRUE)[[1]] else character(0)

            if (length(sheet_missing) > 0) {
              return(div(
                class = "alert alert-warning",
                style = "font-size:0.87em; margin-bottom:10px;",
                strong(icon("clipboard-list"), " From your data sheet:"),
                br(),
                paste0(n_reported, " stud", if (n_reported == 1) "y" else "ies",
                       " reported this outcome for this comparison; "),
                strong(paste0(length(sheet_missing), " stud",
                              if (length(sheet_missing) == 1) "y" else "ies",
                              " in the sheet did NOT")),
                ": ", paste(sheet_missing, collapse = ", "), ".",
                br(),
                "Q1 has therefore been answered ", strong("Yes"),
                " automatically; use Q2 to decide whether the omission is",
                " related to the results and which treatment it favours."
              ))
            }

            div(
              class = "alert alert-warning",
              style = "font-size:0.87em; margin-bottom:10px;",
              strong(icon("exclamation-triangle"), " Note on Q1:"),
              br(),
              paste0("This dataset contains ", n_reported,
                     " study/studies that reported outcomes for this comparison."),
              br(),
              "Q1 asks about studies identified in your ",
              strong("systematic review search"), " that did ",
              strong("NOT"), " report this outcome at all. ",
              "These studies are ", strong("not"), " in the dataset above — ",
              "they would have been excluded at screening (e.g., PRISMA flow: 'outcome not reported').",
              br(),
              "Tip: keep those studies in your data sheet with blank outcome cells;",
              " the app then counts them here automatically.",
              br(),
              span(style = "color:#856404;",
                   strong("Please check your PRISMA flow / screening records before answering 'No'."))
            )
          })

          # Q2: shown only when Q1 = "yes"
          output[[paste0("robme_q2_ui_", sid_i)]] <- renderUI({
            q1 <- input[[paste0("robme_q1_", sid_i)]]
            if (is.null(q1) || q1 != "yes") return(NULL)
            selectInput(
              ns(paste0("robme_q2_", sid_i)),
              label = tagList(
                strong("Q2:"),
                " Are the missing results suspected to be omitted because of",
                " their", strong(" direction, magnitude or statistical significance"),
                " and, if so, which treatment would the omission favour?"),
              choices = stats::setNames(
                c("", "no", "unclear", "t1", "t2"),
                c("(select)",
                  "No / Probably no — missing for other reasons",
                  "Unclear — no suspected direction",
                  paste0("Yes / Probably yes — favouring ", t1_i),
                  paste0("Yes / Probably yes — favouring ", t2_i))
              ),
              selected = ""
            )
          })

          # Preview derived rating
          output[[paste0("robme_preview_", sid_i)]] <- renderUI({
            q1  <- input[[paste0("robme_q1_", sid_i)]] %||% ""
            q2  <- input[[paste0("robme_q2_", sid_i)]] %||% ""
            if (!nzchar(q1)) return(NULL)
            rating <- robme_derive_rating(q1, q2, t1_i, t2_i)
            bg <- rating_bg(rating)
            div(style = paste0("padding:8px 12px; background:", bg,
                               "; border-radius:4px;"),
                strong("Derived rating: "), strong(rating))
          })

          # Apply button: fill within_ and close modal
          observeEvent(input[[paste0("robme_apply_", sid_i)]], {
            q1     <- input[[paste0("robme_q1_", sid_i)]] %||% ""
            q2     <- input[[paste0("robme_q2_", sid_i)]] %||% ""
            rating <- robme_derive_rating(q1, q2, t1_i, t2_i)
            if (nzchar(rating)) {
              updateSelectInput(session, paste0("within_", sid_i), selected = rating)
            }
            removeModal()
          }, ignoreNULL = TRUE, ignoreInit = TRUE)

          # Funnel plot button — showModal (same pattern as ROB-ME)
          observeEvent(input[[paste0("funnel_btn_", sid_i)]], {
            showModal(modalDialog(
              title    = tagList(icon("chart-bar"),
                                 paste(" Contour-enhanced funnel plot & Egger's test:", ck_i)),
              size     = "l",
              easyClose = TRUE,
              uiOutput(ns(paste0("modal_egger_", sid_i))),
              plotlyOutput(ns(paste0("modal_funnel_", sid_i)), height = "420px"),
              uiOutput(ns(paste0("modal_trimfill_note_", sid_i))),
              hr(),
              across_conditions_block(),
              footer   = modalButton("Close")
            ))
          }, ignoreNULL = TRUE, ignoreInit = TRUE)
        })
      }
    })

    hints_observers_created <- reactiveVal(FALSE)
    observe({
      comps <- tryCatch(
        bind_rows(direct_comps_df(), indirect_comps_df()),
        error = function(e) NULL)
      if (is.null(comps) || hints_observers_created()) return()
      hints_observers_created(TRUE)

      for (i in seq_len(nrow(comps))) {
        local({
          ck_i  <- comps$comp_key[i]
          sid_i <- safe_id(ck_i)
          n_i   <- comps$n_direct[i]

          observeEvent(input[[paste0("hints_btn_", sid_i)]], {
            showModal(modalDialog(
              title    = tagList(icon("lightbulb"),
                                 paste(" Across-study bias hints:", ck_i)),
              easyClose = TRUE,
              across_conditions_block(),
              hr(),
              tags$small(HTML(paste0(
                "Egger's test is not applicable because k &lt; 10 for this row",
                if (!is.na(n_i)) paste0(" (k=", n_i, ").") else "."
              ))),
              footer   = modalButton("Close")
            ))
          }, ignoreNULL = TRUE, ignoreInit = TRUE)
        })
      }
    })

    # ------------------------------------------------------------------
    # NMA estimates: reference vs all other treatments
    # ------------------------------------------------------------------
    nma_estimates <- reactive({
      core <- nma_core()
      net  <- core$net
      mt   <- core$model_type

      # Use ALL pairwise comparisons from CINeMA (alphabetical t1 < t2 ordering),
      # not just ref vs others, so ROB-MEN covers every comparison in Domain 2.
      comp_labels <- core$comp_labels  # "T1 vs T2" canonical labels from CINeMA
      if (is.null(comp_labels) || length(comp_labels) == 0) {
        ref  <- net$reference.group
        trts <- setdiff(sort(net$trts), ref)
        comp_labels <- paste(ref, trts, sep = " vs ")
      }

      lapply(comp_labels, function(comp) {
        parts <- strsplit(comp, " vs ", fixed = TRUE)[[1]]
        if (length(parts) != 2) return(NULL)
        t1 <- parts[1]; t2 <- parts[2]
        if (mt == "random") {
          te <- tryCatch(net$TE.random[t1, t2],    error = function(e) NA_real_)
          lo <- tryCatch(net$lower.random[t1, t2], error = function(e) NA_real_)
          hi <- tryCatch(net$upper.random[t1, t2], error = function(e) NA_real_)
        } else {
          te <- tryCatch(net$TE.common[t1, t2],    error = function(e) NA_real_)
          lo <- tryCatch(net$lower.common[t1, t2], error = function(e) NA_real_)
          hi <- tryCatch(net$upper.common[t1, t2], error = function(e) NA_real_)
        }
        ev <- get_evidence_type(t1, t2, core$nsplit, net)
        data.frame(comparison = comp,
                   t1 = t1, t2 = t2, te = te, lo = lo, hi = hi,
                   evidence_type = ev, stringsAsFactors = FALSE)
      }) %>% bind_rows()
    })

    # ------------------------------------------------------------------
    # Pairwise judgements ①②③ for one comparison, from the staged review.
    # `sid` is kept in the signatures for the older callers below.
    # ------------------------------------------------------------------
    # Step 1 values used downstream: the confirmed record, otherwise the
    # suggestions (_robmen_staged.R, get_pair_values()).
    staged_pair_values <- reactive({
      comps <- all_comps_df()
      totals <- sr_totals()
      across <- across_auto_df()
      order <- bias_order()
      review <- list(pairs = pairs_rv())
      values <- lapply(seq_len(nrow(comps)), function(i) {
        key <- comps$comp_key[i]
        k <- if (isTRUE(comps$is_direct[i])) comps$n_direct[i] else 0
        k_sr <- totals$k_sr[match(key, totals$comp_key)]
        group <- robmen_group_auto(k, k_sr)
        n <- if (isTRUE(comps$is_direct[i])) comps$n_total[i] else 0
        missing <- describe_missing(k, n, k_sr, totals$n_sr[match(key, totals$comp_key)])
        if (group == "C") missing$missing_k <- 0
        suggestion <- list(q1 = suggest_q1(missing), q2 = suggest_q2(comps$t1[i], comps$t2[i], order),
                           group = group, missing_k = missing$missing_k,
                           across = across$rating[match(key, across$comp_key)] %|na|% "")
        get_pair_values(review, key, comps$t1[i], comps$t2[i], suggestion)
      })
      stats::setNames(values, comps$comp_key)
    })
    staged_value <- function(ck, field) {
      values <- tryCatch(staged_pair_values(), error = function(e) NULL)
      if (is.null(values) || is.null(values[[ck]])) "" else values[[ck]][[field]]
    }

    pw_within_from_inputs <- function(sid, ck) staged_value(ck, "within")
    pw_across_from_inputs <- function(sid, ck, eg = NULL) staged_value(ck, "across")
    pw_overall_from_inputs <- function(sid, ck, t1, t2, eg = NULL) staged_value(ck, "overall")
    pw_proposal_from_inputs <- function(sid, ck, t1, t2, eg = NULL) {
      compute_overall_pw(pw_within_from_inputs(sid, ck), pw_across_from_inputs(sid, ck, eg),
                         t1, t2)
    }
    # The old per-row dropdowns are gone; these keep the remaining callers working.
    pw_manual <- reactiveVal(list())
    push_pw_overall <- function(sid, value) invisible(FALSE)
    # Comparisons to look at again after the answers or the counts changed.
    pw_stale_keys <- reactive({
      pairs <- pairs_rv()
      pairs$key[pairs$status == "recheck"]
    })

    # ------------------------------------------------------------------
    # % contribution from biased comparisons (reactive — updates on input change)
    # Algorithm: sum contributions from comparisons rated "Suspected substantial bias"
    #   Direction (Chiocchia 2021):
    #     Egger bias > 0 → small studies favour the active treatment (t2 of NMA comparison)
    #     Threshold: |pct_t1 - pct_t2| > 15 pp → Substantial contribution
    # ------------------------------------------------------------------
    pct_biased <- reactive({
      ne   <- tryCatch(nma_estimates(),  error = function(e) NULL)
      eg   <- tryCatch(across_auto_df(), error = function(e) NULL)
      core <- tryCatch(nma_core(),       error = function(e) NULL)
      if (is.null(ne) || is.null(eg) || is.null(core)) {
        return(data.frame(comparison = character(0),
                          pct_fav_t1 = numeric(0),
                          pct_fav_t2 = numeric(0)))
      }
      cm <- get_contrib_matrix(core$contrib, core$model_type)

      lapply(seq_len(nrow(ne)), function(i) {
        pct_t1 <- 0; pct_t2 <- 0

        if (!is.null(cm)) {
          key1    <- paste(ne$t1[i], ne$t2[i], sep = ":")
          key2    <- paste(ne$t2[i], ne$t1[i], sep = ":")
          row_idx <- which(rownames(cm) %in% c(key1, key2))

          if (length(row_idx) > 0) {
            contribs <- cm[row_idx[1], ]
            contribs <- contribs[contribs > 0.001]

            for (col_nm in names(contribs)) {
              parts <- strsplit(col_nm, ":")[[1]]
              if (length(parts) != 2) next
              ck  <- paste(pmin(parts[1], parts[2]),
                           pmax(parts[1], parts[2]), sep = ":")
              sid <- safe_id(ck)

              # Pairwise overall judgement — always derived from the
              # source-of-truth within/across inputs (never the lagging
              # ov_pw_ display input) so ① / ② edits flow into ④ at once.
              ck_t1 <- pmin(parts[1], parts[2])
              ck_t2 <- pmax(parts[1], parts[2])
              ov_val <- pw_overall_from_inputs(sid, ck, ck_t1, ck_t2, eg)

              if (!is.null(ov_val) && is_suspected(ov_val)) {
                pct  <- contribs[col_nm] * 100
                ck_t1 <- pmin(parts[1], parts[2])
                ck_t2 <- pmax(parts[1], parts[2])
                favored <- favoured_from_rating(ov_val, ck_t1, ck_t2)
                if (!is.na(favored)) {
                  if (favored == ne$t2[i]) pct_t2 <- pct_t2 + pct
                  else if (favored == ne$t1[i]) pct_t1 <- pct_t1 + pct
                }
              }
            }
          }
        }

        data.frame(comparison = ne$comparison[i],
                   pct_fav_t1 = round(pct_t1, 1),
                   pct_fav_t2 = round(pct_t2, 1),
                   stringsAsFactors = FALSE)
      }) %>% bind_rows()
    })

    # ------------------------------------------------------------------
    # Network-level SSE assessment via NMR (Chiocchia 2023, §2.4).
    # The adjusted effect is estimated by compute_network_nmr() at the
    # smallest observed variance. If adjusted and unadjusted 95% CIs overlap
    # → no evidence of SSE.
    # Returns data.frame: comparison, nmr_te, nmr_lo, nmr_hi, nma_te, sse_auto
    # ------------------------------------------------------------------
    # The NMR fit depends only on the network, so it is cached separately
    # from the (cheap, input-driven) direction judgement below.
    network_nmr_fit <- reactive({
      core <- tryCatch(nma_core(),      error = function(e) NULL)
      pw   <- tryCatch(pairwise_data(), error = function(e) NULL)
      if (is.null(core) || is.null(pw)) return(NULL)
      net <- core$net
      mt  <- if (identical(core$model_type, "random")) "random" else "fixed"
      tryCatch(
        compute_network_nmr(
          pairwise_df    = pw,
          treatments     = sort(net$trts),
          reference      = tryCatch(net$reference.group, error = function(e) NULL),
          model_type     = mt,
          covar          = "variance",
          extrapolate_to = "min"
        ),
        error = function(e) NULL)
    })

    network_sse_df <- reactive({
      ne <- tryCatch(nma_estimates(), error = function(e) NULL)
      if (is.null(ne) || nrow(ne) == 0) return(NULL)
      nmr_all <- network_nmr_fit()
      pb <- tryCatch(pct_biased(), error = function(e) NULL)
      sv <- small_values()
      tryCatch({
        lapply(seq_len(nrow(ne)), function(i) {
          t1 <- ne$t1[i]; t2 <- ne$t2[i]
          comp   <- ne$comparison[i]
          nmr_te <- nmr_lo <- nmr_hi <- NA_real_
          nma_te <- ne$te[i]
          nma_lo <- ne$lo[i]
          nma_hi <- ne$hi[i]
          if (!is.null(nmr_all) && nrow(nmr_all) > 0) {
            nmr_row <- nmr_all[nmr_all$t1 == t1 & nmr_all$t2 == t2, , drop = FALSE]
            reversed <- FALSE
            if (nrow(nmr_row) == 0) {
              nmr_row <- nmr_all[nmr_all$t1 == t2 & nmr_all$t2 == t1, , drop = FALSE]
              reversed <- nrow(nmr_row) > 0
            }
            if (nrow(nmr_row) > 0) {
              if (isTRUE(reversed)) {
                nmr_te <- -nmr_row$nmr_te[1]
                nmr_lo <- -nmr_row$nmr_hi[1]
                nmr_hi <- -nmr_row$nmr_lo[1]
              } else {
                nmr_te <- nmr_row$nmr_te[1]
                nmr_lo <- nmr_row$nmr_lo[1]
                nmr_hi <- nmr_row$nmr_hi[1]
              }
            }
          }

          # Treatment favoured by the biased contribution (4): NA when
          # balanced or absent, so robmen_sse_auto() falls back to the
          # shrinkage heuristic.
          bias_fav <- NA_character_
          if (!is.null(pb) && nrow(pb) > 0) {
            pb_row <- pb %>% filter(comparison == comp)
            if (nrow(pb_row) > 0 &&
                !any(is.na(c(pb_row$pct_fav_t1[1], pb_row$pct_fav_t2[1]))) &&
                pb_row$pct_fav_t1[1] != pb_row$pct_fav_t2[1]) {
              bias_fav <- if (pb_row$pct_fav_t1[1] > pb_row$pct_fav_t2[1]) t1 else t2
            }
          }

          # CI overlap test requires all four bounds; if the NMR CI is
          # unavailable (tau^2 = 0 boundary, insufficient df) the helper
          # returns "No evidence". Direction is outcome-aware (small_values).
          sse_auto <- robmen_sse_auto(nma_te, nma_lo, nma_hi,
                                      nmr_te, nmr_lo, nmr_hi,
                                      t1, t2, bias_favoured = bias_fav,
                                      small_values = sv)

          data.frame(comparison = comp,
                     nmr_te   = round(nmr_te, 3),
                     nmr_lo   = round(nmr_lo, 3),
                     nmr_hi   = round(nmr_hi, 3),
                     nma_te   = round(nma_te, 3),
                     sse_auto = sse_auto,
                     stringsAsFactors = FALSE)
        }) %>% bind_rows()
      }, error = function(e) NULL)
    })

    # ------------------------------------------------------------------
    # Set-all observers — Pairwise Table
    # Applies to Groups A and B (within + across) and Group C (across only)
    # ------------------------------------------------------------------
    set_all_pw_col <- function(col_prefix, val) {
      comps <- tryCatch(
        bind_rows(direct_comps_df(), indirect_comps_df()),
        error = function(e) NULL)
      if (is.null(comps)) return()
      b_keys <- group_b_keys_rv()
      for (i in seq_len(nrow(comps))) {
        ck  <- comps$comp_key[i]
        sid <- safe_id(ck)
        # Skip within_ for Group C (no studies, so no within-study bias)
        if (col_prefix == "within" && !ck %in% c(direct_comps_df()$comp_key, b_keys)) next
        updateSelectInput(session, paste0(col_prefix, "_", sid), selected = val)
      }
    }
    observeEvent(input$set_all_within_no, set_all_pw_col("within", "No bias detected"))
    observeEvent(input$set_all_across_no, set_all_pw_col("across", "No bias detected"))

    # --- Column header info modals ---
    observeEvent(input$info_within, {
      showModal(modalDialog(
        title = tagList(icon("info-circle"), " Within-study bias — Assessment guide"),
        easyClose = TRUE, footer = modalButton("Close"),
        tags$b("Did any study selectively NOT report this outcome?"),
        tags$ul(
          tags$li(strong("Auto rule:"), " ROB-ME Q1 is answered from the",
            " “Total identified in the SR” count. k_SR = k reporting",
            " → No bias detected. k_SR > k → provisional",
            em(" Suspected bias favouring X"), ", X = the treatment ranked",
            " higher in the bias-favour ordering (automation panel). Without an",
            " ordering the row is flagged and Q2 is yours to set; the optional",
            " observed-effect fallback uses the pooled direct estimate only when",
            " its 95% CI excludes the null. Flagged rows should be confirmed."),
          tags$li(strong("Group A:"), " click ROB-ME → answer Q1 (any eligible studies",
            " not reporting this outcome?) and Q2 (omission due to result",
            " direction/p-value?) → rating auto-derived."),
          tags$li(strong("Group B:"), " Q1 = Yes by definition. Set rating based on whether",
            " omission appears outcome-selective",
            " (suspected selective omission must specify which treatment is favoured)."),
          tags$li(strong("Group C:"), " Not applicable (no studies).")
        ),
        tags$hr(),
        tags$small("Note: this is NOT RoB 2 Domain 3 (attrition) or Domain 5.",
          " It targets cross-study selective outcome reporting (Page & Sterne BMJ 2023).")
      ))
    })

    observeEvent(input$info_across, {
      showModal(modalDialog(
        title = tagList(icon("info-circle"), " Across-study bias — Assessment guide"),
        easyClose = TRUE, footer = modalButton("Close"),
        across_conditions_block(),
        tags$hr(),
        tags$small(HTML("Note: Egger's test recommended only for \u2265 10 studies (Chiocchia 2021)."),
          " Direction of suspected bias should reflect larger benefits seen in smaller studies.")
      ))
    })

    observeEvent(input$info_pw_overall, {
      showModal(modalDialog(
        title    = tagList(icon("info-circle"),
                           " \u2462 Pairwise overall judgement \u2014 Decision guide"),
        size     = "l",
        easyClose = TRUE,
        footer   = modalButton("Close"),
        div(style = "font-size:0.92em;",
          p("Each direct comparison gets a single overall pairwise",
            " judgement ", tags$b("\u2462"),
            " by combining within-study bias (\u2460) and across-study",
            " bias (\u2461). The algorithm short-circuits to ",
            em("Suspected bias"),
            " as soon as either component is suspected (Chiocchia 2021",
            " \u00a72.3)."),

          tags$h5("Truth table"),
          tags$table(class = "table table-bordered table-sm",
            style = "font-size:0.95em;",
            tags$thead(tags$tr(
              tags$th("\u2460 Within-study"),
              tags$th("\u2461 Across-study"),
              tags$th("\u2192 \u2462 Overall")
            )),
            tags$tbody(
              tags$tr(tags$td("Suspected bias favouring X"), tags$td(em("any value")),
                      tags$td(strong(style = "color:#721c24;",
                                     "Suspected bias favouring X")),
                      title = "Within-study suspected bias takes precedence"),
              tags$tr(tags$td("No bias detected"),
                      tags$td("Suspected bias favouring X"),
                      tags$td(strong(style = "color:#721c24;",
                                     "Suspected bias favouring X"))),
              tags$tr(tags$td("No bias detected"),
                      tags$td("No bias detected"),
                      tags$td(strong(style = "color:#155724;",
                                     "No bias detected"))),
              tags$tr(tags$td("Suspected bias favouring X"),
                      tags$td("Suspected bias favouring Y"),
                      tags$td("Within-study direction retained"),
                      title = "Conflict rule: within-study direction takes precedence")
            )
          ),

          tags$h5("Group-specific rules"),
          tags$ul(
            tags$li(strong("Group A (Mixed/Direct):"),
                    " evaluate both \u2460 and \u2461 normally."),
            tags$li(strong("Group B (Other outcomes):"),
                    " \u2460 and \u2461; \u2461 from the qualitative answers only",
                    " (no outcome data \u2192 no funnel/Egger possible)."),
            tags$li(strong("Group C (Unobserved):"),
                    " \u2461 only (qualitative) \u2014 \u2460 is Not",
                    " applicable.")
          ),

          tags$h5("Why ", em("Suspected bias"), " short-circuits"),
          p("\u2460 and \u2461 describe distinct mechanisms (selective",
            " non-reporting vs publication bias). If either is severe",
	            " enough to be suspected, the comparison is suspected",
	            " overall and the treatment favoured by bias is carried in",
	            " the same judgement label."),

          tags$hr(),
          tags$small(style = "color:#666;",
            "Reference: Chiocchia V, et al. ",
            em("ROB-MEN: a tool to assess Risk Of Bias due to Missing"),
            em(" Evidence in Network meta-analysis."),
            " BMC Med 2021;19:304.")
        )
      ))
    })

    observeEvent(input$info_pct_biased, {
      showModal(modalDialog(
        title    = tagList(icon("info-circle"),
                           " ④ % Biased contribution — Decision guide"),
        size     = "l",
        easyClose = TRUE,
        footer   = modalButton("Close"),
        div(style = "font-size:0.92em;",
          p("Each row of the ROB-MEN table reports two values: ",
            tags$b("④a"), " (% biased contribution favouring the",
            " 1st treatment of the comparison) and ",
            tags$b("④b"),
            " (% favouring the 2nd treatment). The values come from",
            " the NMA contribution matrix, weighted by which",
            " comparisons were rated suspected bias favouring a treatment",
            " in Tab 1."),

          tags$h5("How ④a / ④b are computed"),
          tags$ol(
            tags$li("Take the contribution-matrix row for the NMA",
                    " estimate of interest. Each column is one direct",
                    " pairwise comparison and the entry is its %",
                    " contribution to the estimate."),
            tags$li("Filter to columns where the pairwise comparison",
                    " was rated ", em("Suspected bias favouring X"),
                    " in Tab 1's overall judgement (③)."),
            tags$li("For each retained column, extract the favoured",
                    " treatment from the judgement label."),
            tags$li("Allocate the column's % contribution to ④a or ④b",
                    " depending on whether the favoured treatment",
                    " matches the estimate's t1 or t2."),
            tags$li("Sum within each side. Display ④a and ④b in",
                    " percentage points, rounded to 1 decimal.")
          ),

          tags$h5("Reading the badges"),
          tags$ul(
            tags$li("Cells where ", code("|④a − ④b|"),
                    " reaches the user-set threshold get an orange highlight.",
                    " This threshold",
                    " that drives ", tags$b("⒤a Contribution "),
                    "(see its decision guide)."),
            tags$li("0 % means no biased contribution to that side. The",
                    " two values do not need to sum to 100 % — only",
                    " the biased portion is allocated; the unbiased",
                    " contribution does not appear here.")
          ),

          tags$h5("What changes ④"),
          tags$ul(
            tags$li("Editing ", tags$b("Within-study bias (①)"),
                    " or ", tags$b("Across-study bias (②)"),
                    " — pushes the comparison's overall ③ toward",
                    " Suspected, expanding the set of biased",
                    " contributions."),
            tags$li("Changing the favoured treatment in a suspected",
                    " judgement re-allocates a column's contribution",
                    " between ④a and ④b."),
            tags$li("Both update ④ live (no Run button needed)."),
          ),

          tags$hr(),
          tags$small(style = "color:#666;",
            "Reference: Papakonstantinou T, et al.",
            em(" CINeMA: percentage contribution from each comparison."),
            " 2021. & Chiocchia V, et al.",
            em(" ROB-MEN."), " BMC Med 2021;19:304.")
        )
      ))
    })

    observeEvent(input$info_contrib, {
      thr <- contrib_threshold_pp()
      showModal(modalDialog(
        title    = tagList(icon("info-circle"),
                           " ⒤a Evaluation of contribution — Decision guide"),
        size     = "l",
        easyClose = TRUE,
        footer   = modalButton("Close"),
        div(style = "font-size:0.92em;",
          p("This judgement summarises how much of the NMA estimate's",
            " contribution comes from biased pairwise comparisons, and",
            " whether the bias points in one direction or balances",
            " across treatments."),

          tags$h5(paste0("Auto rule (symmetric, user threshold = ", thr, " pp)")),
          tags$table(class = "table table-bordered table-sm",
            style = "font-size:0.95em;",
            tags$thead(tags$tr(
              tags$th("|④a − ④b|"),
              tags$th("max(④a, ④b)"),
              tags$th("→ ⒤a Contribution")
            )),
            tags$tbody(
              tags$tr(tags$td(paste0("≥ ", thr, " pp")),
                      tags$td(em("any value")),
                      tags$td(strong(style = "color:#721c24;",
                                     "Substantial — favouring one treatment"))),
              tags$tr(tags$td(paste0("< ", thr, " pp")),
                      tags$td(paste0("≥ ", thr, " pp")),
                      tags$td(strong(style = "color:#856404;",
                                     "Substantial — balanced")),
                      title = "At least one side has substantial biased contribution but the two sides are within the user-set threshold of each other"),
              tags$tr(tags$td(paste0("< ", thr, " pp")),
                      tags$td(paste0("< ", thr, " pp")),
                      tags$td(strong(style = "color:#155724;",
                                     "No substantial contribution")))
            )
          ),

          tags$h5("Reading the rule"),
          tags$ul(
            tags$li(strong("Favouring one treatment:"),
                    paste0(" the % biased contribution differs by ≥ ", thr, " pp"),
                    " between t1 and t2 — the bias systematically pushes",
                    " the estimate toward one treatment."),
            tags$li(strong("Balanced:"),
                    paste0(" at least one side carries ≥ ", thr, " pp of biased"),
                    " contribution, but the two sides are within the threshold",
                    " of each other — biases exist but partially cancel."),
            tags$li(strong("No substantial:"),
                    " neither side reaches the user-set threshold — biased",
                    " comparisons contribute little to this estimate.")
          ),

          tags$h5("Threshold status"),
          p(style = "color:#666;",
            "The percentage-point threshold is a user judgement, not a",
            " fixed ROB-MEN rule. Choose it before interpreting the table",
            " and apply it consistently across all estimates."),

          tags$hr(),
          tags$small(style = "color:#666;",
            "Note: the threshold is user-set; 15 pp is only the default.",
            " Reference: Chiocchia V, et al.",
            " ROB-MEN: a tool to assess Risk Of Bias due to Missing",
            " Evidence in Network meta-analysis. BMC Med 2021;19:304.")
        )
      ))
    })

    observeEvent(input$info_sse, {
      showModal(modalDialog(
        title    = tagList(icon("info-circle"),
                           " ⒤b Small-study effects — Decision guide"),
        size     = "l",
        easyClose = TRUE,
        footer   = modalButton("Close"),
        div(style = "font-size:0.92em;",
          p("This judgement compares the unadjusted NMA estimate with the",
            tags$b(" NMR-adjusted estimate "),
            "(network meta-regression on standard error, Chiocchia 2023",
            " §2.4). If the regression-adjusted estimate is broadly",
            " consistent with the unadjusted one, small-study effects",
            " are unlikely to drive the result. If it differs and",
            " shifts in the same direction as the biased pairwise",
            " contributions (⒤a), small-study effects reinforce",
            " the bias and the comparison is at higher risk."),

          tags$h5("Decision tree"),
          tags$table(class = "table table-bordered table-sm",
            style = "font-size:0.95em;",
            tags$thead(tags$tr(
              tags$th("Adjusted vs unadjusted"),
              tags$th("Direction of shift"),
              tags$th("→ Judgement")
            )),
            tags$tbody(
              tags$tr(tags$td("Adjusted CI overlaps unadjusted CI well"),
                      tags$td(HTML("&mdash;")),
                      tags$td(strong(style = "color:#155724;",
                                     "No evidence of small-study effects"))),
              tags$tr(tags$td("CIs separate / NMR estimate differs notably"),
                      tags$td("Same direction as ⒤a biased contribution"),
                      tags$td(strong(style = "color:#721c24;",
                                     "Evidence reinforcing biased contribution"))),
              tags$tr(tags$td("CIs separate / NMR estimate differs notably"),
                      tags$td("Opposite direction (biases cancel)"),
                      tags$td(strong(style = "color:#856404;",
                                     "Evidence not reinforcing")))
            )
          ),

          tags$h5("How the auto judgement works"),
          tags$ul(
            tags$li("Run network meta-regression with study variance as",
                    " covariate and extrapolate to the smallest observed",
                    " variance to obtain an adjusted treatment effect with a",
                    " 95% CI."),
            tags$li("Compare the NMR CI with the unadjusted NMA CI;",
                    " if they overlap, default to ",
                    em("No evidence"), "."),
            tags$li("If they don't overlap, compare the direction of",
                    " shift to ⒤a's biased-contribution direction."),
            tags$li(strong("Edge cases:"),
                    " when NMR cannot be fitted (metafor unavailable,",
                    " disconnected comparisons, or insufficient df), ⒤b is ",
                    em("Could not be judged"),
                    ", which is not read as no small-study effects.")
          ),

          tags$hr(),
          tags$small(style = "color:#666;",
            "Reference: Chiocchia V, et al. ",
            em("Small-study effects in network meta-analysis."),
            " Res Synth Methods 2023;14:830–850.")
        )
      ))
    })

    observeEvent(input$info_robmen_alg, {
      thr <- contrib_threshold_pp()
      showModal(modalDialog(
        title    = tagList(icon("info-circle"),
                           " ⒤ ROB-MEN final rating algorithm",
                           " (Table 5, Chiocchia 2021)"),
        size     = "l",
        easyClose = TRUE,
        footer   = modalButton("Close"),
        div(style = "font-size:0.92em;",
          p("The final ROB-MEN rating per NMA estimate combines three",
            " pieces of evidence: how much of the estimate's contribution",
            " comes from biased pairwise comparisons (⒤a), and",
            " whether small-study effects reinforce, oppose, or are",
            " absent (⒤b), plus indirect-evidence bias for only-indirect",
            " estimates."),

          tags$h5("Rating algorithm"),
          tags$table(class = "table table-bordered table-sm",
            style = "font-size:0.95em;",
            tags$thead(tags$tr(
              tags$th("⒤a Contribution"),
              tags$th("Indirect evidence bias"),
              tags$th("⒤b Small-study effects"),
              tags$th("→ ⒤ ROB-MEN final")
            )),
            tags$tbody(
              tags$tr(tags$td("No substantial contribution"),
                      tags$td("None"),
                      tags$td(em("any value")),
                      tags$td(strong(style = "color:#155724;",
                                     "Low risk")),
                      title = "No biased contribution -> nothing for SSE to reinforce"),
              tags$tr(tags$td("No substantial contribution"),
                      tags$td("Suspected bias favouring X"),
                      tags$td(em("any value")),
                      tags$td(strong(style = "color:#856404;",
                                     "Some concerns"))),
              tags$tr(tags$td("Substantial — balanced"),
                      tags$td("None"),
                      tags$td("None"),
                      tags$td(strong(style = "color:#155724;",
                                     "Low risk"))),
              tags$tr(tags$td("Substantial — balanced"),
                      tags$td(em("any value")),
                      tags$td("Present (any direction)"),
                      tags$td(strong(style = "color:#856404;",
                                     "Some concerns"))),
              tags$tr(tags$td("Substantial — favouring one treatment"),
                      tags$td("None / opposite direction"),
                      tags$td("None / opposite direction"),
                      tags$td(strong(style = "color:#856404;",
                                     "Some concerns"))),
              tags$tr(tags$td("Substantial — favouring one treatment"),
                      tags$td("None / opposite direction"),
                      tags$td("Reinforcing same direction"),
                      tags$td(strong(style = "color:#721c24;",
                                     "High risk"))),
              tags$tr(tags$td("Substantial — favouring one treatment"),
                      tags$td("Suspected bias in same direction"),
                      tags$td(em("any value")),
                      tags$td(strong(style = "color:#721c24;",
                                     "High risk")))
            )
          ),

          tags$h5("Reading the table"),
          tags$ul(
            tags$li(strong("Low risk:"),
                    " bias does not materially shape this estimate —",
                    " either no biased pairwise contribution is large",
                    paste0(" enough to matter (user threshold = ", thr, " pp) or the"),
                    " biased contributions cancel and the network shows",
                    " no small-study-effect signal."),
            tags$li(strong("Some concerns:"),
                    " a partial signal exists but the direction is",
                    " neutral or contradictory — either bias",
                    " contributions are balanced and small-study effects",
                    " add a caveat, or the bias points one way but the",
                    " regression adjustment moves the other way."),
            tags$li(strong("High risk:"),
                    " biased contributions favour one treatment AND",
                    " small-study effects shift the estimate in that",
                    " same direction, or for only-indirect estimates the",
                    " indirect-evidence bias favours that same treatment.")
          ),

          tags$h5("Where the inputs come from"),
          tags$ul(
            tags$li(tags$b("⒤a"),
                    " — sum of contribution-matrix entries from",
                    " comparisons rated suspected bias favouring a treatment",
                    " in Tab 1. Auto-judged by the user-set threshold."),
            tags$li(tags$b("⒤b"),
                    " — NMR-adjusted vs unadjusted CI overlap (see",
                    " ⒤b decision guide)."),
            tags$li(tags$b("Indirect evidence bias"),
                    " — for only-indirect estimates, copied from Tab 1",
                    " Pairwise overall judgement; the favoured treatment",
                    " is already explicit in that judgement."),
            tags$li("The final algorithm compares confirmed directions:",
                    " ④a favours the first treatment, ④b favours the",
                    " second treatment, and suspected pairwise labels",
                    " name the favoured treatment."),
            tags$li("Each cell is editable so a domain expert can override",
                    " the auto rating; ⒤ then auto-syncs from",
                    " whatever values are currently shown.")
          ),

          tags$hr(),
          tags$small(style = "color:#666;",
            "Reference: Chiocchia V, et al. ",
            em("ROB-MEN: a tool to assess Risk Of Bias due to Missing"),
            em(" Evidence in Network meta-analysis."),
            " BMC Med 2021;19:304 (Table 5).")
        )
      ))
    })

    # ------------------------------------------------------------------
    # Auto-compute pairwise overall judgements (official
    # proposeOverallJudgement): a suspected within-study rating wins,
    # otherwise the across-study rating. Groups A and B use both; Group C has
    # no within-study rating.
    # ------------------------------------------------------------------
    # The header "auto" button copies the proposals into ③, as the official
    # "calculate overall judgement" button does, and so also replaces choices
    # a person made. The observer below keeps a person's choice.
    observeEvent(input$calc_overall_pw, {
      comps <- tryCatch(all_comps_df(), error = function(e) NULL)
      if (is.null(comps)) return()
      aa <- tryCatch(across_auto_df(), error = function(e) NULL)
      pw_manual(list())
      for (i in seq_len(nrow(comps))) {
        ck  <- comps$comp_key[i]
        sid <- safe_id(ck)
        push_pw_overall(sid, pw_proposal_from_inputs(sid, ck, comps$t1[i], comps$t2[i], aa))
      }
    })

    # ------------------------------------------------------------------
    # Reactive auto-update: within/across → auto pairwise overall
    # Fires whenever any within_* or across_* input (or an auto table)
    # changes. Short-circuit in compute_overall_pw(): within suspected takes
    # precedence, but across-study inputs remain editable.
    # ------------------------------------------------------------------
    observe({
      comps <- tryCatch(all_comps_df(), error = function(e) NULL)
      if (is.null(comps) || nrow(comps) == 0) return()
      aa <- tryCatch(across_auto_df(), error = function(e) NULL)
      auto_on <- auto_fill_on()
      manual <- pw_manual()

      for (i in seq_len(nrow(comps))) {
        ck  <- comps$comp_key[i]
        sid <- safe_id(ck)

        w_raw <- input[[paste0("within_", sid)]]
        a_raw <- input[[paste0("across_", sid)]]
        has_w <- !is.null(w_raw) && nzchar(w_raw)
        has_a <- !is.null(a_raw) && nzchar(a_raw)

        # Recompute ③ from ① / ② whenever either has been assessed — or
        # always while auto-fill is on. A person's own ③ choice is never
        # overwritten: pw_stale_keys() flags it for review instead.
        if (!is.null(manual[[sid]])) next
        if (auto_on || has_w || has_a) {
          push_pw_overall(sid, pw_proposal_from_inputs(
            sid, ck, comps$t1[i], comps$t2[i], aa))
        }
      }
    }, priority = -60)

    # ------------------------------------------------------------------
    # Set-all observers — ROB-MEN Table
    # ------------------------------------------------------------------
    # Auto-fill ⑤a / ⑤b / ⑤ ROB-MEN rating in one observer.
    #   - Initial render: make_row passes `selected = auto` directly into
    #     each selectInput, so the judgments appear in the same render
    #     pass as the NMA / NMR effect cells.
    #   - On any reactive change (pct_biased, network_sse_df,
    #     nma_estimates), Shiny's input restoration would otherwise pin
    #     the cell to a stale user-side value; this observer always
    #     overwrites with the latest auto value via updateSelectInput,
    #     so the table tracks the data.
    # User override is intentionally not preserved — feedback was that
    # ⑤a / ⑤b must always reflect the current data.
    # ------------------------------------------------------------------
    # priority = -100: forces this observer to run AFTER renderUI(robmen_table_ui)
    # has replaced the DOM. Otherwise our updateSelectInput fires first, then
    # renderUI rebuilds the selectInput element with its own (stale) `selected`
    # arg and Shiny preserves whatever value the client had — the auto value
    # we just pushed gets overwritten. With low priority the observer runs
    # last and the updateSelectInput call wins.
    # One row per NMA comparison with the automatic 5a / 5b / indirect / 5
    # judgements. Shared by the observer below (fills the table) and by
    # robmen_results() (fallback while the table inputs do not exist yet,
    # i.e. before the ROB-MEN tab is first opened).
    robmen_auto_df <- reactive({
      ne  <- tryCatch(nma_estimates(),  error = function(e) NULL)
      pb  <- tryCatch(pct_biased(),     error = function(e) NULL)
      nmr <- tryCatch(network_sse_df(), error = function(e) NULL)
      if (is.null(ne) || nrow(ne) == 0) return(NULL)
      lapply(seq_len(nrow(ne)), function(i) {
        pb_row <- if (is.null(pb)) NULL else pb %>% filter(comparison == ne$comparison[i])
        has_pb <- !is.null(pb_row) && nrow(pb_row) > 0
        nmr_row <- if (is.null(nmr)) NULL else nmr %>% filter(comparison == ne$comparison[i])
        has_nmr <- !is.null(nmr_row) && nrow(nmr_row) > 0 && nzchar(nmr_row$sse_auto[1])
        # Indirect-evidence bias comes from the pairwise judgement of the
        # PAIRWISE row (comp_key-based safe_id "A_B", not the table's "A_vs_B").
        pw_overall <- NULL
        if (identical(ne$evidence_type[i], "indirect")) {
          pw_ck <- paste(pmin(ne$t1[i], ne$t2[i]), pmax(ne$t1[i], ne$t2[i]), sep = ":")
          pw_overall <- pw_overall_from_inputs(
            safe_id(pw_ck), pw_ck,
            pmin(ne$t1[i], ne$t2[i]), pmax(ne$t1[i], ne$t2[i]))
        }
        compute_robmen_auto_row(
          comparison    = ne$comparison[i],
          te            = ne$te[i],
          evidence_type = ne$evidence_type[i],
          t1            = ne$t1[i],
          t2            = ne$t2[i],
          pct_fav_t1    = if (has_pb) pb_row$pct_fav_t1[1] else NA_real_,
          pct_fav_t2    = if (has_pb) pb_row$pct_fav_t2[1] else NA_real_,
          sse_auto      = if (has_nmr) nmr_row$sse_auto[1] else "",
          pairwise_overall = pw_overall,
          threshold_pp  = contrib_threshold_pp()
        )
      }) %>% bind_rows()
    })

    observe({
      auto_df <- robmen_auto_df()
      if (is.null(auto_df) || nrow(auto_df) == 0) return()
      ne <- tryCatch(nma_estimates(), error = function(e) NULL)
      for (i in seq_len(nrow(auto_df))) {
        sid <- safe_id(auto_df$comparison[i])
        updateSelectInput(session, paste0("contrib_eval_", sid),
                          selected = auto_df$contrib_auto[i])
        if (identical(ne$evidence_type[i], "indirect"))
          updateSelectInput(session, paste0("indirect_bias_", sid),
                            selected = auto_df$indirect_auto[i])
        updateSelectInput(session, paste0("sse_eval_", sid),
                          selected = auto_df$sse_auto[i])
        updateSelectInput(session, paste0("ov_robmen_", sid),
                          selected = auto_df$robmen_auto[i])
      }
    }, priority = -100)

    # ------------------------------------------------------------------
    # Secondary observer: keep ⑤ ROB-MEN rating in sync with whatever the
    # user currently sees in ⑤a / ⑤b. This is independent of the auto
    # observer above and fires whenever a contrib_eval_* or sse_eval_*
    # input value changes — including manual user overrides. Low priority
    # so it runs after renderUI rebuilds, and after the auto observer
    # finishes pushing its values.
    # ------------------------------------------------------------------
    observe({
      ne <- tryCatch(nma_estimates(), error = function(e) NULL)
      if (is.null(ne) || nrow(ne) == 0) return()
      for (i in seq_len(nrow(ne))) {
        sid <- safe_id(ne$comparison[i])
        c_val <- input[[paste0("contrib_eval_", sid)]]
        s_val <- input[[paste0("sse_eval_",     sid)]]
        i_val <- input[[paste0("indirect_bias_", sid)]]
        if (is.null(c_val) || !nzchar(c_val)) next
        if (is.null(s_val) || !nzchar(s_val)) next
        p1 <- p2 <- NA_real_
        pb <- tryCatch(pct_biased(), error = function(e) NULL)
        if (!is.null(pb)) {
          pb_row <- pb %>% filter(comparison == ne$comparison[i])
          if (nrow(pb_row) > 0) {
            p1 <- pb_row$pct_fav_t1[1]
            p2 <- pb_row$pct_fav_t2[1]
          }
        }
        ov_new <- compute_overall_robmen(
          c_val, s_val,
          evidence_type = ne$evidence_type[i],
          indirect_bias = i_val %||% "",
          pct_fav_t1    = p1,
          pct_fav_t2    = p2
        )
        ov_cur <- isolate(input[[paste0("ov_robmen_", sid)]])
        if (is.null(ov_cur) || !identical(ov_cur, ov_new)) {
          updateSelectInput(session, paste0("ov_robmen_", sid),
                            selected = ov_new)
        }
      }
    }, priority = -200)

    # ------------------------------------------------------------------
    # Collect final ROB-MEN ratings (for Module B integration + return)
    # ------------------------------------------------------------------
    # `comparison` + `robmen_rating` are the contract with Module B
    # (set_robmen) and Module D (summary / export). The remaining columns
    # make the "ROB-MEN evaluation" Word / Excel export a complete Table 5
    # instead of a two-column list.
    observe({
      auto <- robmen_auto_df()
      req(!is.null(auto))
      for (i in seq_len(nrow(auto))) {
        sid <- safe_id(auto$comparison[i])
        record_decision(
          cinema_module$decision_log, auto$comparison[i], "ROB-MEN rating",
          auto$robmen_auto[i], input[[paste0("ov_robmen_", sid)]],
          input[[paste0("ov_robmen_reason_", sid)]] %||% ""
        )
      }
    })

    robmen_results <- reactive({
      ne <- tryCatch(nma_estimates(), error = function(e) NULL)
      req(!is.null(ne))
      pb  <- tryCatch(pct_biased(),     error = function(e) NULL)
      nmr <- tryCatch(network_sse_df(), error = function(e) NULL)
      auto_df <- tryCatch(robmen_auto_df(), error = function(e) NULL)
      sm_val <- tryCatch(nma_core()$sm, error = function(e) "") %||% ""
      confirmed_estimates <- estimates_rv()
      confirmed_estimates <- confirmed_estimates[confirmed_estimates$status %in% ROBMEN_DONE, ,
                                                 drop = FALSE]
      lapply(seq_len(nrow(ne)), function(i) {
        sid <- safe_id(ne$comparison[i])
        # The table inputs only exist once the ROB-MEN tab has been rendered;
        # until then (or when empty) use the automatic judgement.
        auto_row <- if (!is.null(auto_df))
          auto_df[auto_df$comparison == ne$comparison[i], , drop = FALSE] else NULL
        get_auto <- function(column) {
          if (is.null(auto_row) || nrow(auto_row) == 0) "" else auto_row[[column]][1]
        }
        # A step 2 row confirmed on the staged screen wins; otherwise the suggestion.
        record <- get_record(confirmed_estimates, ne$comparison[i])
        get_in <- function(prefix, auto_column) {
          field <- switch(prefix, contrib_eval_ = "contrib", sse_eval_ = "sse", NA_character_)
          if (!is.null(record) && !is.na(field)) record[[field]] else get_auto(auto_column)
        }
        ov <- if (!is.null(record)) record$final else get_auto("robmen_auto")
        pb_row  <- if (!is.null(pb)) pb[pb$comparison == ne$comparison[i], , drop = FALSE] else NULL
        nmr_row <- if (!is.null(nmr)) nmr[nmr$comparison == ne$comparison[i], , drop = FALSE] else NULL
        p1 <- if (!is.null(pb_row) && nrow(pb_row) > 0) pb_row$pct_fav_t1[1] else NA_real_
        p2 <- if (!is.null(pb_row) && nrow(pb_row) > 0) pb_row$pct_fav_t2[1] else NA_real_
        nmr_te <- if (!is.null(nmr_row) && nrow(nmr_row) > 0) nmr_row$nmr_te[1] else NA_real_
        nmr_lo <- if (!is.null(nmr_row) && nrow(nmr_row) > 0) nmr_row$nmr_lo[1] else NA_real_
        nmr_hi <- if (!is.null(nmr_row) && nrow(nmr_row) > 0) nmr_row$nmr_hi[1] else NA_real_
        ib <- get_in("indirect_bias_", "indirect_auto")
        ib_label <- if (identical(ib, "Suspected bias favouring t1")) bias_label(ne$t1[i])
                    else if (identical(ib, "Suspected bias favouring t2")) bias_label(ne$t2[i])
                    else ib
        data.frame(
          comparison             = ne$comparison[i],
          robmen_rating          = if (nzchar(ov)) ov else "Not assessed",
          evidence_type          = ne$evidence_type[i],
          pct_biased_fav_t1      = p1,
          pct_biased_fav_t2      = p2,
          contribution_eval      = get_in("contrib_eval_", "contrib_auto"),
          indirect_evidence_bias = if (identical(ne$evidence_type[i], "indirect")) ib_label else "",
          nma_effect             = format_te_ci(ne$te[i], ne$lo[i], ne$hi[i], sm_val),
          nmr_effect             = if (is.na(nmr_te)) "" else
                                     format_te_ci(nmr_te, nmr_lo, nmr_hi, sm_val),
          sse_eval               = get_in("sse_eval_", "sse_auto"),
          stringsAsFactors = FALSE
        )
      }) %>% bind_rows()
    })

    # ------------------------------------------------------------------
    # Domain 2 sync.
    # Automatic: whenever a final ⑤ rating changes (auto or manual) the
    # ratings are pushed to Module B — no button click needed. The push is
    # skipped when nothing changed, which is what stops the feedback loop
    # (set_robmen -> cinema_results -> ... -> robmen_results).
    # Manual: the button forces a push and navigates to Domain 2.
    # ------------------------------------------------------------------
    last_synced   <- reactiveVal(NULL)
    last_sync_at  <- reactiveVal(NULL)

    sync_to_cinema <- function(force = FALSE) {
      rb <- tryCatch(robmen_results(), error = function(e) NULL)
      if (is.null(rb) || nrow(rb) == 0) return(FALSE)
      key <- rb
      rownames(key) <- NULL
      if (!force && identical(key, last_synced())) return(FALSE)
      cinema_module$set_robmen(rb)
      last_synced(key)
      last_sync_at(Sys.time())
      TRUE
    }

    robmen_results_safe <- reactive(
      tryCatch(robmen_results(), error = function(e) NULL))
    robmen_results_deb  <- debounce(robmen_results_safe, 300)

    observe({
      rb <- robmen_results_deb()
      if (is.null(rb) || !auto_sync_on()) return()
      isolate(sync_to_cinema())
    }, priority = -300)

    output$send_status <- renderUI({
      at <- last_sync_at()
      on <- auto_sync_on()
      rb <- robmen_results_deb()
      if (is.null(rb)) return(NULL)
      n_rated <- sum(rb$robmen_rating != "Not assessed")
      txt <- if (!is.null(at)) {
        paste0(if (on) "Auto-synced" else "Synced", " to Domain 2 at ",
               format(at, "%H:%M:%S"), " (", n_rated, "/", nrow(rb), " rated)")
      } else if (on) {
        "Waiting for ratings to sync…"
      } else {
        "Auto-sync off — click to send ratings to Domain 2"
      }
      tags$small(style = "color:#6c757d;",
                 icon(if (!is.null(at)) "check" else "clock"), " ", txt)
    })

    # Manual "sync now" button — sync ratings then navigate to CINeMA Domain 2
    observeEvent(input$send_to_cinema, {
      rb <- tryCatch(robmen_results(), error = function(e) NULL)
      req(!is.null(rb))
      sync_to_cinema(force = TRUE)
      n_rated <- sum(rb$robmen_rating != "Not assessed")
      n_total <- nrow(rb)
      showNotification(
        paste0("ROB-MEN ratings synced to CINeMA Domain 2. (",
               n_rated, "/", n_total, " comparisons rated)"),
        type = "message", duration = 4
      )
      if (!is.null(go_to_cinema)) go_to_cinema()
      # Switch to Domain 2 tab within CINeMA
      tryCatch(cinema_module$go_to_domain2(), error = function(e) NULL)
    })

    # ==================================================================
    # MAIN UI SKELETON (shown after button click)
    # ==================================================================
    output$robmen_main_ui <- renderUI({
      req(!is.null(egger_df()))

      tagList(
        # ---- Section 1: Pairwise Assessment (①②③) ----------------------
        h4(tagList(icon("table"), " ①②③ Pairwise Assessment")),
        div(style = "overflow-x:auto; margin-bottom:24px;",
            uiOutput(ns("pairwise_table_ui"))),

        # ---- Section 2: ROB-MEN Final Rating (④⑤) ---------------------
        h4(tagList(icon("clipboard-check"), " ④⑤ ROB-MEN Final Rating")),
        p(style = "font-size:0.88em; color:#555; margin:0 0 8px 0;",
          "④ % contribution columns update automatically once the pairwise",
          " assessment above is complete. Click the ",
          tags$span(style = paste0(
            "display:inline-block; min-width:18px; height:18px; line-height:16px;",
            " padding:0 5px; text-align:center; font-weight:700; font-size:0.8em;",
            " color:#fff; background:#6c3483; border-radius:50%;"),
            "?"),
          " badges in any column header for the decision logic."),
        div(style = "overflow-x:auto;",
            uiOutput(ns("robmen_table_ui"))),

        # ---- Action footer: right-aligned sync button -----------------
        div(style = "display:flex; justify-content:flex-end; align-items:center; gap:8px; margin-top:16px;",
            uiOutput(ns("send_status")),
            actionButton(ns("send_to_cinema"),
                         tagList(icon("arrow-right"), " Update CINeMA Domain 2"),
                         class = "btn btn-primary",
                         title = "Send ROB-MEN ratings to CINeMA Module B (Domain 2)")
        )
      )
    })

    # ==================================================================
    # Pairwise Comparisons Table
    # ==================================================================
    output$pairwise_table_ui <- renderUI({
      eg    <- egger_df()
      dir_c <- direct_comps_df()
      grp_b <- tryCatch(group_b_comps_df(), error = function(e) NULL)
      grp_c <- tryCatch(group_c_comps_df(), error = function(e) NULL)
      if (is.null(grp_b)) grp_b <- data.frame(comp_key=character(), t1=character(),
                                               t2=character(), n_direct=integer(),
                                               stringsAsFactors=FALSE)
      if (is.null(grp_c)) grp_c <- data.frame(comp_key=character(), t1=character(),
                                               t2=character(), n_direct=integer(),
                                               stringsAsFactors=FALSE)

      # Everything below is read with isolate(): the table must re-render
      # only when the row STRUCTURE changes (new NMA, Group B/C move) —
      # never while the user is typing a count or picking a judgement.
      # Current input values are passed back as defaults so a re-render is
      # invisible to the user (no lost selections).
      wa      <- isolate(tryCatch(within_auto_df(), error = function(e) NULL))
      aa      <- isolate(tryCatch(across_auto_df(), error = function(e) NULL))
      auto_on <- isolate(auto_fill_on())
      sr_ref  <- isolate(sr_reference())
      # Sheet-derived SR totals seed the editable cells (NULL = no sheet info)
      sr_default <- function(ck, col) {
        r <- sr_ref_row(sr_ref, ck)
        if (is.null(r) || is.na(r[[col]][1])) NULL else as.numeric(r[[col]][1])
      }
      cur <- function(id) {
        v <- isolate(input[[id]])
        if (is.null(v) || length(v) == 0 || is.na(v[1])) NULL else v[1]
      }
      cur_num <- function(id) {
        v <- suppressWarnings(as.numeric(isolate(input[[id]])))
        if (length(v) == 0 || is.na(v[1])) NULL else v[1]
      }
      auto_row <- function(df, ck) {
        if (is.null(df)) return(NULL)
        r <- df[df$comp_key == ck, , drop = FALSE]
        if (nrow(r) == 0) NULL else r
      }
      # Default for a judgement dropdown: current value if set, else the
      # auto value (when auto-fill is on), else blank.
      pick_default <- function(id, arow) {
        v <- cur(id)
        if (!is.null(v) && nzchar(v)) return(v)
        if (auto_on && !is.null(arow) && nzchar(arow$rating[1])) return(arow$rating[1])
        ""
      }
      note_for <- function(arow, prefix = "") {
        if (!auto_on || is.null(arow) || !nzchar(arow$note[1])) return(NULL)
        paste0(prefix, arow$note[1])
      }

      th_style <- "padding:8px 10px; text-align:left; white-space:nowrap;"
      header_btn_style <- "font-size:0.75em;"

      header_row <- tags$tr(style = "background:#6c3483; color:white; font-weight:bold;",
        tags$th(style = th_style, "Pairwise comparison"),
        tags$th(style = paste0(th_style, "text-align:center;"),
          div("Reporting this outcome"),
          tags$small(style = "font-weight:normal; opacity:0.85;",
                     HTML("k (n)"))),
        tags$th(style = paste0(th_style, "text-align:center;"),
          div("Total identified in the SR"),
          tags$small(style = "font-weight:normal; opacity:0.85; white-space:normal; display:block; font-size:0.8em;",
                     HTML("k (n) — raise k to flag missing studies;<br>indirect rows: k ≥ 1 → Group B"))),
        tags$th(style = th_style,
          div(style = "display:flex; align-items:center; gap:4px;",
            HTML("① Within-study bias"),
            tags$span(
              id = ns("info_within"),
              class = "robmen-help-icon",
              onclick = sprintf(
                "Shiny.setInputValue('%s', Date.now(), {priority:'event'})",
                ns("info_within")),
              title = "Assessment guide",
              "?")),
          div(style = "margin-top:4px; display:flex; gap:4px;",
            actionButton(ns("reset_within_auto"), "↺ auto",
              class = "btn btn-xs btn-info", style = header_btn_style,
              title = "Discard manual edits in this column and restore the auto judgements"),
            actionButton(ns("set_all_within_no"), "set all → No bias",
              class = "btn btn-xs btn-warning", style = header_btn_style))),
        tags$th(style = th_style,
          div(style = "display:flex; align-items:center; gap:4px;",
            HTML("② Across-study bias"),
            tags$span(
              id = ns("info_across"),
              class = "robmen-help-icon",
              onclick = sprintf(
                "Shiny.setInputValue('%s', Date.now(), {priority:'event'})",
                ns("info_across")),
              title = "Assessment guide",
              "?")),
          div(style = "margin-top:4px; display:flex; gap:4px;",
            actionButton(ns("reset_across_auto"), "↺ auto",
              class = "btn btn-xs btn-info", style = header_btn_style,
              title = "Discard manual edits in this column and restore the auto judgements"),
            actionButton(ns("set_all_across_no"), "set all → No bias",
              class = "btn btn-xs btn-warning", style = header_btn_style))),
        tags$th(style = th_style,
          div(style = "display:flex; align-items:center; gap:4px;",
            HTML("③ Overall judgement"),
            tags$span(
              id = ns("info_pw_overall"),
              class = "robmen-help-icon",
              onclick = sprintf(
                "Shiny.setInputValue('%s', Date.now(), {priority:'event'})",
                ns("info_pw_overall")),
              title = "Decision guide",
              "?")),
          div(style = "margin-top:4px;",
            actionButton(ns("calc_overall_pw"), tagList(icon("calculator"), " auto"),
              class = "btn btn-xs btn-info", style = header_btn_style,
              title = paste0(
                "Algorithm (Chiocchia 2021):\n",
                "① Suspected bias → Suspected bias (short-circuit)\n",
                "② Across = Suspected bias → Suspected bias\n",
                "③ Both = No bias detected → No bias detected\n",
                "Within suspected carries its direction\n",
                "Across suspected carries its direction\n",
                "Both No bias detected → No bias detected\n",
                "If directions conflict, within-study direction takes precedence"
              ))),
          tags$small(style = "display:block; font-weight:normal; opacity:0.85; white-space:normal; font-size:0.8em; margin-top:2px;",
            HTML("Suspected judgement carries direction<br>Both No bias → No bias")))
      )

      grp_header <- function(label, subtitle = NULL, ncols = 6) {
        tags$tr(style = "background:#6c3483; color:white;",
          tags$td(colspan = ncols, style = "padding:6px 10px; font-weight:bold;",
            label,
            if (!is.null(subtitle))
              tags$span(style = "font-weight:normal; font-size:0.85em; margin-left:8px;",
                        subtitle)
          )
        )
      }

      build_row <- function(ck, t1, t2, n_direct, n_total, grp) {
        sid  <- safe_id(ck)
        wrow <- auto_row(wa, ck)
        arow <- auto_row(aa, ck)
        within_def  <- if (grp == "C") "" else pick_default(paste0("within_", sid), wrow)
        across_def  <- pick_default(paste0("across_", sid), arow)
        # ③ follows ① / ② deterministically; show it in the same render pass.
        # Blank ① / ② stay blank, so ③ can stay blank too.
        overall_def <- cur(paste0("ov_pw_", sid)) %||% {
          if (auto_on || nzchar(within_def) || nzchar(across_def))
            compute_overall_pw(within_def, across_def, t1, t2) else ""
        }
        provisional <- (auto_on && !is.null(wrow) && isTRUE(wrow$provisional[1])) ||
                       (auto_on && !is.null(arow) && isTRUE(arow$provisional[1]))
        toggle <- if (grp == "B") {
          actionButton(ns(paste0("grpb_toggle_", sid)), label = "← Group C",
                       class = "btn btn-xs btn-outline-secondary",
                       style = "font-size:0.72em; padding:1px 5px;",
                       title = paste0("Move '", ck, "' back to Group C (sets SR k = 0)"))
        } else if (grp == "C") {
          actionButton(ns(paste0("grpb_toggle_", sid)), label = "→ Group B",
                       class = "btn btn-xs btn-outline-warning",
                       style = "font-size:0.72em; padding:1px 5px;",
                       title = paste0("Mark '", ck, "' as Group B: studies exist for this",
                                      " comparison but did not report this outcome (sets SR k = 1)"))
        } else NULL
        make_pw_row(ns, ck, t1, t2, n_direct,
                    across_default  = across_def,
                    within_default  = within_def,
                    n_total         = n_total,
                    bg              = switch(grp, A = "white", B = "#fffde7", C = "#f8f9fa"),
                    is_group_b      = grp == "B",
                    is_group_c      = grp == "C",
                    bias_required   = provisional,
                    overall_default = overall_def,
                    k_sr_default    = cur_num(paste0("n_sr_k_", sid)) %||% sr_default(ck, "k_sr"),
                    n_sr_default    = cur_num(paste0("n_sr_n_", sid)) %||% sr_default(ck, "n_sr"),
                    within_note     = if (grp != "C") note_for(wrow) else NULL,
                    across_note     = note_for(arow),
                    group_toggle    = toggle)
      }

      group_a_rows <- lapply(seq_len(nrow(dir_c)), function(i)
        build_row(dir_c$comp_key[i], dir_c$t1[i], dir_c$t2[i],
                  dir_c$n_direct[i], dir_c$n_total[i], "A"))
      grp_b_rows <- lapply(seq_len(nrow(grp_b)), function(i)
        build_row(grp_b$comp_key[i], grp_b$t1[i], grp_b$t2[i], 0L, NA_integer_, "B"))
      grp_c_rows <- lapply(seq_len(nrow(grp_c)), function(i)
        build_row(grp_c$comp_key[i], grp_c$t1[i], grp_c$t2[i], 0L, NA_integer_, "C"))

      tagList(
        uiOutput(ns("auto_status_ui")),
        div(style = "font-size:0.82em; color:#666; margin-bottom:4px;",
          icon("arrows-alt-h"), " Scroll horizontally to see all columns"),
        div(style = "overflow-x: auto; -webkit-overflow-scrolling: touch;",
          tags$table(
            style = paste0("min-width:650px; border-collapse:collapse;",
                           " border:1px solid #dee2e6; font-size:0.9em;"),
            class = "table table-bordered",
            tags$thead(header_row),
            tags$tbody(
              grp_header("Group A — Observed for this outcome",
                         subtitle = "(direct evidence: Egger's test / qualitative rule + ROB-ME Step 2)"),
              group_a_rows,

              grp_header("Group B — Observed for other outcomes",
                         subtitle = paste("(studies exist but did NOT report this outcome:",
                                          "within-study + qualitative across-study)")),
              if (nrow(grp_b) > 0) grp_b_rows
              else tags$tr(tags$td(colspan = 6,
                style = "padding:6px 10px; color:#6c757d; font-style:italic; font-size:0.88em;",
                "No Group B comparisons — enter k ≥ 1 under “Total identified in the SR”",
                " on a Group C row (or click → Group B) if studies exist that did not report this outcome.")),

              grp_header("Group C — Unobserved",
                         subtitle = "(no studies at all: qualitative across-study assessment only)"),
              if (nrow(grp_c) > 0) grp_c_rows
              else tags$tr(tags$td(colspan = 6,
                style = "padding:6px 10px; color:#6c757d; font-style:italic; font-size:0.88em;",
                "No Group C comparisons."))
            )
          )
        )
      )
    })

    # ==================================================================
    # ROB-MEN Table
    # ==================================================================
    output$robmen_table_ui <- renderUI({
      ne <- nma_estimates()
      pb <- tryCatch(pct_biased(), error = function(e) {
        data.frame(comparison = character(0),
                   pct_fav_t1 = numeric(0),
                   pct_fav_t2 = numeric(0))
      })
      eg <- tryCatch(across_auto_df(), error = function(e) NULL)
      sm_val <- tryCatch(nma_core()$sm, error = function(e) "") %||% ""

      th_style <- "padding:6px 8px; text-align:left; white-space:normal;"
      te_lab   <- te_col_label(sm_val)
      threshold_pp <- contrib_threshold_pp()

      header_row <- tags$tr(style = "background:#6c3483; color:white; font-weight:bold;",
        tags$th(style = th_style, "NMA estimate"),
        tags$th(style = paste0(th_style, "text-align:center;"),
          div(style = "display:inline-flex; align-items:center; gap:4px; justify-content:center;",
            HTML("④ % Biased contrib."),
            tags$span(
              id = ns("info_pct_biased"),
              class = "robmen-help-icon",
              onclick = sprintf(
                "Shiny.setInputValue('%s', Date.now(), {priority:'event'})",
                ns("info_pct_biased")),
              title = "Decision guide",
              "?")),
          tags$small(style = "font-weight:normal; opacity:0.85;", "Favours 1st treat.")),
        tags$th(style = paste0(th_style, "text-align:center;"),
          div(HTML("④ % Biased contrib.")),
          tags$small(style = "font-weight:normal; opacity:0.85;", "Favours 2nd treat.")),
        tags$th(style = th_style,
          div(style = "display:flex; align-items:center; gap:4px;",
            HTML("⑤a Contribution"),
            tags$span(
              id = ns("info_contrib"),
              class = "robmen-help-icon",
              onclick = sprintf(
                "Shiny.setInputValue('%s', Date.now(), {priority:'event'})",
                ns("info_contrib")),
              title = "Decision guide",
              "?")),
          tags$small(style = "display:block; font-weight:normal; opacity:0.85; white-space:normal;",
            HTML(paste0("\u2265", threshold_pp, " pp diff \u2192 Substantial")))),
        tags$th(style = th_style,
          div(HTML("Indirect evidence bias")),
          tags$small(style = "display:block; font-weight:normal; opacity:0.85; white-space:normal;",
            HTML("Only indirect estimates"))),
        tags$th(style = paste0(th_style, "text-align:center;"),
          div(HTML("NMA effect")),
          tags$small(style = "font-weight:normal; opacity:0.85; white-space:normal;",
            te_lab, tags$br(), "unadjusted")),
        tags$th(style = paste0(th_style, "text-align:center;"),
          div(HTML("NMR effect")),
          tags$small(style = "font-weight:normal; opacity:0.85; white-space:normal;",
            te_lab, tags$br(), "adjusted")),
        tags$th(style = th_style,
          div(style = "display:flex; align-items:center; gap:4px;",
            HTML("⑤b Small-study effects"),
            tags$span(
              id = ns("info_sse"),
              class = "robmen-help-icon",
              onclick = sprintf(
                "Shiny.setInputValue('%s', Date.now(), {priority:'event'})",
                ns("info_sse")),
              title = "Decision guide",
              "?")),
          tags$small(style = "display:block; font-weight:normal; opacity:0.85; white-space:normal;",
            HTML("Compare NMA vs NMR"))),
        tags$th(style = th_style,
          div(style = "display:flex; align-items:center; gap:4px;",
            HTML("⑤ ROB-MEN rating"),
            tags$span(
              id = ns("info_robmen_alg"),
              class = "robmen-help-icon",
              onclick = sprintf(
                "Shiny.setInputValue('%s', Date.now(), {priority:'event'})",
                ns("info_robmen_alg")),
              title = "Algorithm (Table 5)",
              "?")))
      )

      robmen_grp_header <- function(label) {
        tags$tr(style = "background:#6c3483; color:white;",
          tags$td(colspan = 9, style = "padding:6px 10px; font-weight:bold;", label))
      }

      mixed_idx <- which(ne$evidence_type == "mixed")
      indir_idx <- which(ne$evidence_type == "indirect")

      nmr_df <- tryCatch(network_sse_df(), error = function(e) NULL)

      make_row <- function(i) {
        comp <- ne$comparison[i]
        pb_row <- pb %>% filter(comparison == comp)
        p1 <- if (nrow(pb_row) > 0) pb_row$pct_fav_t1[1] else 0
        p2 <- if (nrow(pb_row) > 0) pb_row$pct_fav_t2[1] else 0
        if (is.na(p1)) p1 <- 0
        if (is.na(p2)) p2 <- 0

        # Network-level NMR is the single source for NMR effect estimates.
        nmr_te <- nmr_lo <- nmr_hi <- NA_real_
        sse_a  <- ""
        if (!is.null(nmr_df) && nrow(nmr_df) > 0) {
          nmr_row <- nmr_df %>% filter(comparison == comp)
          if (nrow(nmr_row) > 0) {
            nmr_te <- nmr_row$nmr_te[1]
            nmr_lo <- nmr_row$nmr_lo[1]
            nmr_hi <- nmr_row$nmr_hi[1]
            sse_a  <- if (nzchar(nmr_row$sse_auto[1])) nmr_row$sse_auto[1] else ""
          }
        }

        # Algorithmic judgments — pre-fill so they appear together with the
        # NMA / NMR effect cells in the same render pass. When NMR cannot
        # be computed (e.g. tau²=0 boundary, insufficient df) small-study
        # effects could not be judged.
        indirect_bias_a <- ""
        if (identical(ne$evidence_type[i], "indirect")) {
          pw_ck  <- paste(pmin(ne$t1[i], ne$t2[i]),
                          pmax(ne$t1[i], ne$t2[i]), sep = ":")
          pw_overall <- pw_overall_from_inputs(
            safe_id(pw_ck), pw_ck,
            pmin(ne$t1[i], ne$t2[i]), pmax(ne$t1[i], ne$t2[i]), eg)
          indirect_bias_a <- derive_indirect_bias(pw_overall, ne$t1[i], ne$t2[i])
        }

        c_a <- compute_auto_contrib(ne$te[i], p1, p2, threshold_pp)
        if (!nzchar(sse_a)) sse_a <- ROBMEN_SSE_NOT_JUDGED
        ov_a <- compute_overall_robmen(
          c_a, sse_a,
          evidence_type = ne$evidence_type[i],
          indirect_bias = indirect_bias_a,
          pct_fav_t1    = p1,
          pct_fav_t2    = p2
        )

        make_robmen_row(ns, comp,
                        ne$te[i], ne$lo[i], ne$hi[i], p1, p2,
                        nmr_te = nmr_te, nmr_lo = nmr_lo, nmr_hi = nmr_hi,
                        evidence_type = ne$evidence_type[i],
                        indirect_bias_auto = indirect_bias_a,
                        contrib_auto = c_a,
                        sse_auto     = sse_a,
                        robmen_auto  = ov_a,
                        sm = sm_val,
                        t1 = ne$t1[i],
                        t2 = ne$t2[i],
                        contrib_threshold_pp = threshold_pp,
                        bg = if (i %% 2 == 0) "#fafafa" else "white")
      }

      div(style = "overflow-x: auto; -webkit-overflow-scrolling: touch;",
        div(style = "font-size:0.82em; color:#666; margin-bottom:4px;",
          icon("arrows-alt-h"), " Scroll horizontally to see all columns"),
        tags$table(
          style = paste0("min-width:980px; border-collapse:collapse;",
                         " border:1px solid #dee2e6; font-size:0.9em;"),
          class = "table table-bordered",
          tags$thead(header_row),
          tags$tbody(
            if (length(mixed_idx) > 0) tagList(
              robmen_grp_header("mixed / only direct"),
              lapply(mixed_idx, make_row)
            ),
            if (length(indir_idx) > 0) tagList(
              robmen_grp_header("indirect"),
              lapply(indir_idx, make_row)
            )
          )
        )
      )
    })

    # ------------------------------------------------------------------
    # Per-comparison funnel plot modals (rendered on demand)
    # Created dynamically for each direct comparison after egger_df fires
    # ------------------------------------------------------------------
    observeEvent(egger_df(), {
      eg    <- tryCatch(egger_df(),          error = function(e) NULL)
      dc    <- tryCatch(direct_comps_df(),   error = function(e) NULL)
      df_pw <- tryCatch(pairwise_data(),     error = function(e) NULL)
      req(!is.null(eg), !is.null(dc), !is.null(df_pw))

      for (i in seq_len(nrow(dc))) {
        local({
          ck_i  <- dc$comp_key[i]
          sid_i <- safe_id(ck_i)
          t1_i  <- dc$t1[i]
          t2_i  <- dc$t2[i]

          output[[paste0("modal_egger_", sid_i)]] <- renderUI({
            eg_row <- eg %>% filter(comp_key == ck_i)
            if (nrow(eg_row) == 0) return(div(class = "alert alert-warning",
                                              "No Egger's test data available."))
            r <- eg_row[1, ]
            if (r$n_s < 10 || isTRUE(r$n_few)) return(NULL)
            if (is.na(r$egger_p)) return(div(class = "alert alert-warning",
              "Egger's test failed for this comparison."))
            bg <- if (startsWith(r$across_auto, "Small-study")) "#FFE0E0" else "#E2EFDA"
            div(style = paste0("padding:8px 12px; background:", bg,
                               "; border-radius:4px; margin-bottom:8px;"),
              strong(paste0("N = ", r$n_s, " studies.  ")),
              paste0("Egger p = ", round(r$egger_p, 3), ".  "),
              paste0("Bias coefficient (slope) = ", round(r$egger_bias, 3), ".  "),
              "Egger's test: ", strong(r$across_auto),
              " (supporting information; the answers decide the rating).",
              tags$br(),
              if (!is.na(r$egger_eff))
                tags$span(style = "font-size:0.9em; color:#333;",
                  HTML(paste0(
                    "Adjusted estimate (Egger intercept at SE\u202f=\u202f0): ",
                    "<strong>", round(r$egger_eff, 3), "</strong>",
                    " \u2014 compare with pooled est. in funnel plot.",
                    " Red dashed line = Egger regression line."))),
              tags$br(),
              tags$small(style = "color:#555;",
                HTML(paste("Supporting information only. p &lt; 0.05 while the answers give",
                           "No bias detected flags the row for a closer look.")))
            )
          })

          output[[paste0("modal_funnel_", sid_i)]] <- renderPlotly({
            sub <- df_pw %>%
              filter((t1 == t1_i & t2 == t2_i) | (t1 == t2_i & t2 == t1_i)) %>%
              mutate(y_can = ifelse(t1 == t1_i & t2 == t2_i, y, -y))
            validate(need(nrow(sub) >= 10,
                          "Fewer than 10 direct studies — funnel plot not available."))

            w         <- 1 / sub$se^2
            summary_y <- sum(sub$y_can * w) / sum(w)
            se_max    <- max(sub$se) * 1.1

            # Contour lines diverging from null (0): x = ±z * SE
            se_seq <- c(0, se_max)
            ctr <- data.frame(
              se    = se_seq,
              p05p  =  1.96  * se_seq,
              p05n  = -1.96  * se_seq,
              p01p  =  2.576 * se_seq,
              p01n  = -2.576 * se_seq
            )

            # Trim-and-fill: only when ≥ 10 studies (same threshold as Egger's test)
            tf_info <- if (nrow(sub) < 10) {
              list(n_trimmed = -1)
            } else {
              tryCatch({
                m  <- metagen(TE = sub$y_can, seTE = sub$se, studlab = sub$studlab,
                              sm = "MD", common = FALSE, random = TRUE)
                tf <- trimfill(m)
                if (tf$k > m$k) {
                  imp_mask <- !tf$studlab %in% sub$studlab
                  list(
                    n_trimmed  = sum(imp_mask),
                    imp_y      = tf$TE[imp_mask],
                    imp_se     = tf$seTE[imp_mask],
                    pooled_te  = tf$TE.random,
                    pooled_lo  = tf$lower.random,
                    pooled_hi  = tf$upper.random
                  )
                } else {
                  list(n_trimmed = 0)
                }
              }, error = function(e) list(n_trimmed = 0))
            }

            p <- ggplot(sub, aes(x = y_can, y = se,
                                 text = paste0("Study: ", studlab,
                                   "<br>Effect: ", round(y_can, 3),
                                   "<br>SE: ", round(se, 3)))) +
              # Contour lines from null (p=0.05 dashed, p=0.01 dotted)
              geom_line(data = ctr, aes(x = p05p, y = se), inherit.aes = FALSE,
                        colour = "#888888", linetype = "dashed", linewidth = 0.5) +
              geom_line(data = ctr, aes(x = p05n, y = se), inherit.aes = FALSE,
                        colour = "#888888", linetype = "dashed", linewidth = 0.5) +
              geom_line(data = ctr, aes(x = p01p, y = se), inherit.aes = FALSE,
                        colour = "#555555", linetype = "dotted", linewidth = 0.5) +
              geom_line(data = ctr, aes(x = p01n, y = se), inherit.aes = FALSE,
                        colour = "#555555", linetype = "dotted", linewidth = 0.5) +
              # Null and summary lines
              geom_vline(xintercept = 0,         colour = "grey40",   linetype = "dotted",  linewidth = 0.5) +
              geom_vline(xintercept = summary_y, colour = "steelblue", linetype = "solid",  linewidth = 0.8) +
              # Original study points
              geom_point(size = 3, alpha = 0.85, colour = "steelblue") +
              scale_y_reverse(limits = c(se_max, 0)) +
              labs(x = "Effect size", y = "Standard error (SE)",
                   title    = paste("Contour-enhanced funnel plot:", ck_i),
                   subtitle = "Grey dashed = p\u202f<\u202f0.05; Grey dotted = p\u202f<\u202f0.01 (from null). Blue = pooled est. Red dashed = Egger regression line.") +
              theme_minimal(base_size = 11)

            # Add trim-and-fill imputed studies
            if (tf_info$n_trimmed > 0) {
              imp_df <- data.frame(y_can = tf_info$imp_y, se = tf_info$imp_se)
              p <- p +
                geom_point(data = imp_df, aes(x = y_can, y = se),
                           shape = 1, size = 3.5, colour = "#d9534f",
                           stroke = 1.2, inherit.aes = FALSE)
            }

            # Egger regression line: TE = egger_eff + egger_bias * SE
            # At SE = 0 (top of funnel) x = egger_eff (small-study-adjusted estimate).
            # Slope = egger_bias; direction reflects the source of asymmetry.
            eg_row_local <- if (!is.null(eg)) eg %>% filter(comp_key == ck_i) else NULL
            if (!is.null(eg_row_local) && nrow(eg_row_local) > 0 &&
                !is.na(eg_row_local$egger_eff[1]) && !is.na(eg_row_local$egger_bias[1])) {
              eff_v  <- eg_row_local$egger_eff[1]
              bias_v <- eg_row_local$egger_bias[1]
              reg_df <- data.frame(
                x = eff_v, xend = eff_v + bias_v * se_max,
                y = 0,     yend = se_max
              )
              p <- p +
                geom_segment(data = reg_df,
                             aes(x = x, y = y, xend = xend, yend = yend),
                             colour = "#c0392b", linetype = "dashed",
                             linewidth = 0.9, inherit.aes = FALSE)
            }

            ggplotly(p, tooltip = "text")
          })

          # Trim-and-fill summary note (shown below funnel in modal)
          output[[paste0("modal_trimfill_note_", sid_i)]] <- renderUI({
            sub <- df_pw %>%
              filter((t1 == t1_i & t2 == t2_i) | (t1 == t2_i & t2 == t1_i)) %>%
              mutate(y_can = ifelse(t1 == t1_i & t2 == t2_i, y, -y))
            if (nrow(sub) < 2) return(NULL)
            # Trim-and-fill requires ≥ 10 studies
            if (nrow(sub) < 10) {
              return(div(style = "font-size:0.87em; color:#6c757d; margin-top:6px;",
                         icon("info-circle"),
                         " Trim-and-fill not shown \u2014 \u2265\u202f10 studies required",
                         paste0(" (k\u202f=\u202f", nrow(sub), ").")))
            }

            tf_info <- tryCatch({
              m  <- metagen(TE = sub$y_can, seTE = sub$se, studlab = sub$studlab,
                            sm = "MD", common = FALSE, random = TRUE)
              tf <- trimfill(m)
              list(
                n_trimmed = tf$k - m$k,
                pooled_te = tf$TE.random,
                pooled_lo = tf$lower.random,
                pooled_hi = tf$upper.random
              )
            }, error = function(e) list(n_trimmed = -1))

            if (tf_info$n_trimmed < 0) return(NULL)
            if (tf_info$n_trimmed == 0) {
              return(div(class = "alert alert-success",
                         style = "font-size:0.87em; margin-top:6px;",
                         icon("check-circle"),
                         strong(" Trim-and-fill: "), "No studies imputed.",
                         " Funnel plot appears symmetric — no evidence of asymmetry."))
            }
            te_str <- paste0(round(tf_info$pooled_te, 3),
                             " [", round(tf_info$pooled_lo, 3),
                             ", ", round(tf_info$pooled_hi, 3), "]")
            div(class = "alert alert-warning",
                style = "font-size:0.87em; margin-top:6px;",
                icon("exclamation-circle"),
                strong(" Trim-and-fill: "),
                paste0(tf_info$n_trimmed,
                       " stud", if (tf_info$n_trimmed == 1) "y" else "ies",
                       " imputed (open red circles in plot)."),
                " Adjusted estimate: ", strong(te_str), ".",
                " Possible publication bias — consider alongside Egger's test.")
          })
        })
      }
    }, ignoreNULL = TRUE, ignoreInit = FALSE)


    # ------------------------------------------------------------------
    # RETURN
    # ------------------------------------------------------------------
    # What the Review screen needs to know: which comparisons still carry a
    # provisional judgement, whether the review-wide questions are answered,
    # and the study counts behind the Reporting bias overview.
    review_state <- reactive({
      wa <- within_auto_df()
      aa <- across_auto_df()
      rows <- data.frame(
        comp_key = wa$comp_key, grp = wa$grp, within_rating = wa$rating,
        within_provisional = wa$provisional,
        across_rating = aa$rating[match(wa$comp_key, aa$comp_key)],
        across_provisional = aa$provisional[match(wa$comp_key, aa$comp_key)],
        across_source = aa$source[match(wa$comp_key, aa$comp_key)],
        stringsAsFactors = FALSE
      )
      # A kept ③ choice whose proposal has changed is provisional again, and
      # a new set of such choices asks for step 2 again (the item reappears).
      stale <- pw_stale_keys()
      list(
        provisional_keys = union(robmen_auto_summary(rows)$prov_keys, stale),
        questions_answered = length(bias_order()) > 0 || length(novel_agents()) > 0 ||
          any(unlist(qual_conditions())),
        answers_key = paste(c(unlist(qual_conditions()), bias_order(), "|", novel_agents(),
                              "|", stale), collapse = ",")
      )
    })

    # The automatic evaluations behind each rating, and how many ratings a
    # 10 or 20 pp contribution threshold would change.
    ratings_review <- reactive({
      auto <- robmen_auto_df()
      req(!is.null(auto), nrow(auto) > 0)
      ne <- nma_estimates()
      pb <- tryCatch(pct_biased(), error = function(e) NULL)
      idx <- if (is.null(pb)) rep(NA_integer_, nrow(auto)) else
        match(auto$comparison, pb$comparison)
      rows <- cbind(auto,
        evidence_type = ne$evidence_type[match(auto$comparison, ne$comparison)],
        pct_fav_t1 = if (is.null(pb)) NA_real_ else pb$pct_fav_t1[idx],
        pct_fav_t2 = if (is.null(pb)) NA_real_ else pb$pct_fav_t2[idx])
      changes <- vapply(ROBMEN_SENSITIVITY_PP, function(threshold) {
        count_threshold_changes(rows, threshold)
      }, integer(1))
      list(auto = auto, changes = stats::setNames(changes, ROBMEN_SENSITIVITY_PP))
    })

    study_counts <- reactive({
      comps <- all_comps_df()
      totals <- sr_totals()
      reported <- ifelse(comps$is_direct, comps$n_direct, 0L)
      in_review <- totals$k_sr[match(comps$comp_key, totals$comp_key)]
      data.frame(comp_key = comps$comp_key, reported = reported,
                 in_review = ifelse(is.na(in_review), reported, in_review),
                 input_id = ns(paste0("n_sr_k_", safe_id(comps$comp_key))),
                 stringsAsFactors = FALSE)
    })

    # The Pairwise Comparisons Table as the official app writes it to CSV.
    pairwise_table <- reactive({
      comps <- tryCatch(all_comps_df(), error = function(e) NULL)
      req(!is.null(comps), nrow(comps) > 0)
      wa <- tryCatch(within_auto_df(), error = function(e) NULL)
      aa <- tryCatch(across_auto_df(), error = function(e) NULL)
      totals <- tryCatch(sr_totals(), error = function(e) NULL)
      rows <- lapply(seq_len(nrow(comps)), function(i) {
        ck <- comps$comp_key[i]
        sid <- safe_id(ck)
        grp <- if (!is.null(wa)) wa$grp[match(ck, wa$comp_key)] else NA_character_
        within <- if (identical(grp, "C")) "" else pw_within_from_inputs(sid, ck)
        across <- pw_across_from_inputs(sid, ck, aa)
        total_idx <- if (is.null(totals)) NA_integer_ else match(ck, totals$comp_key)
        data.frame(
          comp_key = ck, t1 = comps$t1[i], t2 = comps$t2[i],
          group = grp %||% NA_character_,
          k = if (isTRUE(comps$is_direct[i])) comps$n_direct[i] else 0L,
          n = if (isTRUE(comps$is_direct[i])) comps$n_total[i] else NA_real_,
          k_sr = if (is.na(total_idx)) NA_real_ else totals$k_sr[total_idx],
          n_sr = if (is.na(total_idx)) NA_real_ else totals$n_sr[total_idx],
          within = within, across = across,
          proposed = compute_overall_pw(within, across, comps$t1[i], comps$t2[i]),
          overall = pw_overall_from_inputs(sid, ck, comps$t1[i], comps$t2[i], aa),
          stringsAsFactors = FALSE)
      })
      build_pairwise_export_df(bind_rows(rows))
    })

    restore_review <- function(review) {
      set_review(review)
      values <- review$answers$values
      radio_ids <- c(grey = "q_grey", pub_bias = "q_pub_bias", registration = "q_registration",
                     unpublished = "q_unpublished")
      for (field in names(radio_ids)) {
        if (!is.null(values[[field]])) updateRadioButtons(session, radio_ids[[field]],
                                                          selected = values[[field]])
      }
      updateSelectizeInput(session, "novel_agents", selected = values$novel_agents %||% character())
      order <- as.character(values$bias_order %||% character())
      n_next_order(max(0L, length(order) - 1L))
      restored_order(order)
    }
    staged_progress <- robmen_staged_server(input, output, session, list(
      assemble = assemble_review, set_review = set_review, restore = restore_review,
      comps = all_comps_df, totals = sr_totals, across = across_auto_df, egger = egger_df,
      estimates = nma_estimates, auto = robmen_auto_df, shares = pct_biased,
      nmr = network_sse_df, core = nma_core, pairwise_data = pairwise_data,
      bias_order = bias_order, treatments = treatments, threshold = contrib_threshold_pp,
      decision_log = cinema_module$decision_log, next_domain = next_domain,
      answer_values = function() list(
        grey = input$q_grey %||% "unsure", pub_bias = input$q_pub_bias %||% "unsure",
        registration = input$q_registration %||% "unsure",
        unpublished = input$q_unpublished %||% "none",
        bias_order = bias_order(), novel_agents = novel_agents())))

    return(list(
      staged_progress = staged_progress,
      robmen_results = robmen_results,
      pairwise_table = pairwise_table,
      review_state = review_state,
      ratings_review = ratings_review,
      study_counts = study_counts
    ))
  })
}
