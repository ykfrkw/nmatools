/* Purpose: Draw ROB-MEN tables and the selected row using bound judgement groups.
   Inputs: staged rows, draft judgements and panel state.
   Outputs: table and panel markup with the current selections.
   Depends: staged_common.js, judgement_choice.js, _robmen_staged_ui.R. */
window.robmenView = function (root, data, current, funnels, openHelp, select, stepOf, rules) {
  "use strict";
  const { withinOf, suggestedOverall, suggestedFinal, isChanged } = rules;
  var NO = "No bias detected", SUS = "Suspected bias favouring ";
  var common = window.NmaStaged;
  var HELP = {
    within: "Some studies we found measured this outcome but did not report it. If results were left out because " +
      "they looked unfavourable, the reported results are biased (the ROB-ME approach). If the missing studies are " +
      "few or small next to the reported ones, “No” is a reasonable answer.",
    across: "Whole studies may never have been published, often small studies with disappointing results. The " +
      "judgement starts from your four review-wide answers. With 10 or more studies, a funnel plot and Egger’s " +
      "test add evidence, but you still decide.",
    funnel: "Each dot is a study: effect across, precision up. Without bias the dots form a symmetric funnel. A gap " +
      "at the bottom on one side, inside the white (non-significant) area, suggests missing small studies. " +
      "Egger’s test checks this asymmetry; p < 0.05 is a warning, not proof. The test is weak with few studies.",
    contribution: "How much of this estimate comes from comparisons you judged in part A as suspected of bias. " +
      "The threshold sets what counts as substantial.",
    indirect: "For estimates with only indirect evidence: the overall part A judgement of this comparison, carried over.",
    sse: "Compares the network estimate with one adjusted for small-study effects (network meta-regression on " +
      "the variance). If the two clearly differ, small studies may be pulling the result.",
    final: "Combines the parts above with the ROB-MEN rule (Chiocchia 2023, Table 2). It becomes the Reporting bias " +
      "rating: low risk = No concerns, some concerns = Some concerns, high risk = Major concerns.",
    overall: "Either part suspected of bias carries its direction; otherwise the across-study judgement decides."
  };
  var esc = common.esc;
  var isDone = common.isDone;
  var rowsOf = function (step) { return step === 1 ? data.pairs : data.estimates; };
  // ---------- labels ----------
  var shortLabel = function (value) {
    if (value === "" || value === null || value === undefined) return "Not applicable";
    var labels = data.labels;
    if (labels.final[value]) return labels.final[value];
    if (labels.sse[value]) return labels.sse[value];
    return String(value).replace(SUS, "Suspected: ");
  };
  var contribLabel = function (row, value) { return row.contrib_labels[value] || shortLabel(value); };
  var tone = function (value) {
    if (/^High risk|^Major/.test(value)) return "major";
    if (/^Suspected|^Some|^Substantial|reinforcing/.test(value)) return "some";
    if (value === "" || value === "Could not be judged") return "na";
    return "no";
  };
  var pill = function (value, label, isSuggested) {
    return '<span class="pill ' + tone(value) + (isSuggested ? " is-suggested" : "") + '">' + esc(label || shortLabel(value)) +
      (isSuggested ? ' <span class="sug">(suggested)</span>' : "") + "</span>";
  };
  var help = function (key, label) { return common.help(key, label, HELP[key], openHelp[key]); };
  const slot = key => '<div data-slot="' + key + '"></div>';
  function choiceField(key, suggestion, label, labelOf = shortLabel) {
    return '<div class="mini">' + esc(label) + " (suggested: " + esc(labelOf(suggestion)) +
      ")</div>" + slot(key);
  }

  function populateChoices(panel, bank, row, draft) {
    panel.querySelectorAll("[data-slot]").forEach(container => {
      const key = container.dataset.slot;
      const group = bank.querySelector('[data-key="' + key + '"]');
      const treatments = [row.t1, row.t2];
      group.querySelectorAll("button").forEach((button, index) => {
        if (key === "q2") {
          button.value = treatments[index];
          button.textContent = "Favouring " + button.value;
        } else if (key === "across" || key === "overall") {
          button.value = row.choices[index];
          button.textContent = shortLabel(button.value);
        } else if (key === "contrib") button.textContent = contribLabel(row, button.value);
      });
      // Synchronise outside the panel so change only edits a draft on user input.
      window.NmaJudgement.select(group, draft[key], false, true);
      container.append(group);
    });
  }

  // A confirmed row whose answers still match its record has nothing left to confirm: Confirm drops to an outline.
  var isUnchangedConfirmed = function (row, d) {
    var record = row.record;
    if (!record || !isDone(row.status)) return false;
    var keys = stepOf(row) === 1 ? ["q1", "q2", "across", "overall"] : ["contrib", "sse", "final"];
    return keys.every(function (key) { return d[key] === record[key]; }) && (d.reason || "") === (record.reason || "");
  };
  var confirmBlock = function (row, d) {
    var changed = isChanged(row, d);
    return (changed ? '<div class="reason"><label for="rb-f-reason">Reason for the change (required)</label>' +
            '<input type="text" id="rb-f-reason" value="' + esc(d.reason) + '" placeholder="Why you changed the suggestion"></div>' : "") +
      '<p class="needreason" id="rb-f-warn" hidden>Add a reason first.</p>' +
      '<button class="btn btn-primary bigconfirm' + (isUnchangedConfirmed(row, d) ? " is-confirmed" : "") +
      '" type="button" id="rb-f-confirm">Confirm' +
      (changed ? " with change" : "") + "</button>" +
      '<p class="hint">Enter confirms. The next unconfirmed row opens.</p>';
  };
  var countLine = function (row) {
    return '<p class="rb-count">Part ' + (stepOf(row) === 1 ? "A" : "B") + "</p>";
  };
  var recheckLine = function (row) {
    if (row.status !== "recheck") return "";
    var before = row.record ? " Before: " + esc(stepOf(row) === 1 ? shortLabel(row.record.overall)
                                                                    : shortLabel(row.record.final)) + "." : "";
    return '<p class="recheck">! An earlier judgement changed. Look at this row again.' + before + "</p>";
  };

  var countsEditor = function (row) {
    return '<details class="counts"><summary>Change the study counts</summary>' +
      '<label class="mini" for="rb-f-ksr">Studies found in the review</label><input type="number" min="0" step="1" id="rb-f-ksr" value="' + esc(row.k_sr) + '">' +
      '<label class="mini" for="rb-f-nsr">Participants in those studies</label><input type="number" min="0" step="1" id="rb-f-nsr" value="' + esc(row.n_sr === null ? "" : row.n_sr) + '">' +
      '<button class="btn btn-default btn-sm" type="button" id="rb-f-counts">Apply counts</button>' +
      '<p class="hint">New counts reopen this comparison.</p></details>';
  };

  var pairPanel = function (row, d) {
    var html = "<h4>Within studies " + help("within", "within studies") + "</h4>";
    if (row.group === "C") html += "<p>No study in the review compared these treatments. Not applicable.</p>";
    else if (row.missing_k <= 0) {
      html += "<p>All " + esc(row.k_sr) + " studies found reported this outcome.</p><p>Result: " + pill(NO) + "</p>";
    } else {
      var people = row.missing_n === null ? "" : " · " + esc(row.missing_n) + " participants";
      html += '<dl class="kv"><dt>Reported</dt><dd>' + esc(row.k) + " studies" + (row.n === null ? "" : " · " + esc(row.n) + " participants") +
        "</dd><dt>Found in the review</dt><dd>" + esc(row.k_sr) + " studies" + (row.n_sr === null ? "" : " · " + esc(row.n_sr) + " participants") +
        "</dd><dt>Missing</dt><dd><strong>" + esc(row.missing_k) + (row.missing_k === 1 ? " study" : " studies") + people +
        " (" + esc(row.share) + "%)</strong></dd></dl>";
      var q1hint = row.q1_suggest === "no" ? "Suggested: No, the missing share is under 10%." :
        "Suggested: Yes, the missing share is 10% or more.";
      html += '<fieldset class="ask"><legend>Q1. Could the missing results change the conclusion?</legend>' +
        slot("q1") + '<p class="hint">' + q1hint + "</p></fieldset>";
      if (d.q1 === "yes") {
        html += '<fieldset class="ask" data-reveal><legend>Q2. Which way is the current result likely biased?</legend>' +
          slot("q2") +
          '<p class="hint">' + (row.q2_suggest ? "Suggested from your bias-favour order." :
            "ROB-MEN has no “unclear” choice. Pick the treatment the missing results would most likely have favoured, often the newer or sponsored one.") +
          "</p></fieldset>";
      }
      var within = withinOf(row, d);
      if (within) html += "<p>Result: " + pill(within) + "</p>";
    }
    if (row.group !== "C") html += countsEditor(row);
    if (withinOf(row, d) === null) return html;
    html += '<h4 class="gap" data-reveal>Across studies ' + help("across", "across studies") + "</h4>" +
      "<p>From your review-wide answers: " + pill(row.across_suggest) + "</p>";
    if (row.egger_p !== null && row.egger_p !== undefined && row.egger_p !== "NA") {
      html += "<p><strong>" + esc(row.n_egger) + " studies</strong>, so the funnel plot and Egger’s test are shown. " +
        help("funnel", "the funnel plot and Egger’s test") + "</p>" +
        (funnels[row.key] ? '<img src="' + funnels[row.key] + '" alt="Contour-enhanced funnel plot for ' + esc(row.name) + '">' : "") +
        "<p>Egger’s test p = " + esc(row.egger_p) + ".</p>" +
        (row.egger_flag ? '<p class="warn">The test suggests asymmetry while your answers say “No bias detected”. Change across studies if you agree.</p>' : "");
    } else {
      html += '<p class="hint">' + (row.k ? "Fewer than 10 studies, so no funnel plot or test." : "No studies, so no funnel plot or test.") + "</p>";
    }
    html += choiceField("across", row.across_suggest, "Across studies");
    html += '<h4 class="gap">Overall for this comparison ' + help("overall", "the overall judgement") + "</h4>" +
      choiceField("overall", suggestedOverall(row, d), "Overall") + confirmBlock(row, d);
    return html;
  };

  var chart = function (c) {
    var values = [0].concat(c.nma, c.nmr).filter(function (v) { return v !== null && v !== "NA" && isFinite(v); });
    if (values.length < 2 || c.nma[0] === null) return "";
    var lo = Math.min.apply(null, values), hi = Math.max.apply(null, values), pad = (hi - lo) * 0.08 || 1;
    var x = function (v) { return 10 + 280 * (v - lo + pad) / (hi - lo + 2 * pad); };
    var line = function (v, y, colour, round) {
      if (v[0] === null || v[0] === "NA") return "";
      return '<line x1="' + x(v[1]) + '" x2="' + x(v[2]) + '" y1="' + y + '" y2="' + y + '" stroke="' + colour + '" stroke-width="2"/>' +
        (round ? '<circle cx="' + x(v[0]) + '" cy="' + y + '" r="4" fill="' + colour + '"/>'
               : '<rect x="' + (x(v[0]) - 4) + '" y="' + (y - 4) + '" width="8" height="8" fill="' + colour + '"/>');
    };
    return '<svg viewBox="0 0 300 44" role="img" aria-label="Network estimate ' + esc(c.nma_text) +
      (c.nmr_text ? "; adjusted for small studies " + esc(c.nmr_text) : "; no adjusted estimate") + '">' +
      '<line x1="' + x(0) + '" x2="' + x(0) + '" y1="2" y2="42" stroke="#C9D3E0"/>' +
      line(c.nma, 14, "#15233A", false) + line(c.nmr, 30, "#2D6FA3", true) + "</svg>" +
      '<p class="legend">■ Network ' + esc(c.nma_text) + "<br>" +
      (c.nmr_text ? "● Adjusted for small studies " + esc(c.nmr_text) : "No adjusted estimate (the regression could not be fitted)") +
      (c.is_ratio ? "<br>Log scale" : "") + "</p>";
  };
  var bar = function (row) {
    return '<div class="bar" aria-hidden="true"><span class="f1" style="width:' + row.pct_t1 + '%"></span>' +
      '<span class="f2" style="width:' + row.pct_t2 + '%"></span></div><div class="legend">' + esc(row.pct_t1) +
      "% favouring " + esc(row.t1) + "<br>" + esc(row.pct_t2) + "% favouring " + esc(row.t2) + "</div>";
  };

  var estimatePanel = function (row, d) {
    var html = "<h4>Contribution from suspected bias " + help("contribution", "contribution") + "</h4>" + bar(row) +
      '<p class="hint">Substantial: ' + esc(data.threshold) + " percentage points or more.</p>" +
      choiceField("contrib", row.contrib_suggest, "Contribution",
             function (v) { return contribLabel(row, v); });
    if (row.evidence === "Indirect only") {
      html += '<h4 class="gap">Bias in indirect evidence ' + help("indirect", "indirect evidence") + "</h4><p>" +
        (row.indirect ? pill(row.indirect) : pill("", "Not judged")) + "</p>";
    }
    html += '<h4 class="gap">Small-study effects ' + help("sse", "small-study effects") + "</h4>" + chart(row.chart) +
      (row.is_outside ? '<p class="hint">The network estimate lies outside the adjusted interval, which the original paper also counts as a difference.</p>' : "") +
      choiceField("sse", row.sse_suggest, "Small-study effects");
    var proposed = suggestedFinal(row, d);
    html += '<h4 class="gap">Final ' + help("final", "the final rating") + "</h4>" +
      '<p class="hint">Rule: ' + esc(contribLabel(row, d.contrib)) + " and " + esc(shortLabel(d.sse)).toLowerCase() +
      " → " + esc(shortLabel(proposed)).toLowerCase() + ".</p>" +
      choiceField("final", proposed, "Final") + confirmBlock(row, d);
    return html;
  };

  var guidePanel = function () {
    var p = data.progress;
    if (p.is_done) return "<h3>All rows confirmed</h3><p>Every comparison and estimate is confirmed. Go on to the next domain below.</p>";
    return "<h3>Reporting bias</h3>" +
      '<div class="sub">Select a row to answer it here. ' + common.helpHtml("guide", "how this page works",
        '<ol class="guide"><li>Answer four questions about the whole review.</li>' +
        "<li><strong>Part A</strong>: each comparison opens here. Answer the questions, then Confirm.</li>" +
        "<li><strong>Part B</strong> opens when part A is done, because it uses every part A judgement.</li></ol>" +
        '<p class="hint">Enter accepts what is selected and moves on.</p>', openHelp.guide) + "</div>";
  };


  function drawPanel(panel, row, draft) {
    const bank = root.querySelector(".rb-choices");
    panel.querySelectorAll(".judgement-choice").forEach(group => bank.append(group));
    if (!row) { panel.innerHTML = guidePanel(); return; }
    var sub = stepOf(row) === 1 ? "Part A · Missing results · " + row.group_label : "Part B · Risk of bias in the estimate · " + row.evidence;
    panel.innerHTML = countLine(row) + "<h3>" + esc(row.name) + '</h3><p class="sub">' + esc(sub) + "</p>" + recheckLine(row) +
      (stepOf(row) === 1 ? pairPanel(row, draft) : estimatePanel(row, draft));
    populateChoices(panel, bank, row, draft);
  }

  // ---------- tables ----------
  var statusCell = common.statusCell;
  var shown = function (value, isSuggestion, label) {
    if (value === null || value === undefined) return '<span class="sub">To answer</span>';
    return pill(value, label, isSuggestion);
  };
  var rowHead = function (row, sub) {
    return '<tr data-row="' + row.id + '" data-state="' + row.status + '" tabindex="0"' + (row.id === current ? ' class="sel"' : "") +
      ' aria-label="Open ' + esc(row.name) + ' in the panel"><th scope="row">' + esc(row.name) +
      '<div class="sub">' + esc(sub) + "</div>" + (row.is_closer && row.why ? '<div class="whyline">' + esc(row.why) + "</div>" : "");
  };
  var groupRows = function (step, render) {
    var rows = rowsOf(step), closer = rows.filter(function (r) { return r.is_closer; });
    var rule = rows.filter(function (r) { return !r.is_closer; });
    var html = "";
    if (closer.length) html += '<tr class="group"><td colspan="6">Needs a closer look · ' + closer.length + "</td></tr>" + closer.map(render).join("");
    if (rule.length) html += '<tr class="group"><td colspan="6">Judged by the rule you chose · ' + rule.length + "</td></tr>" + rule.map(render).join("");
    return html;
  };
  var pairRow = function (row) {
    var v = row.values, isSuggestion = !isDone(row.status);
    var within = row.group === "C" ? "" : (isSuggestion && row.missing_k > 0 && !row.record ? null : v.within);
    var counts = (row.k ? row.k + (row.n !== null && row.n ? " (" + row.n + ")" : "") : "—") + " / " +
      (row.k_sr ? row.k_sr + (row.n_sr !== null && row.n_sr ? " (" + row.n_sr + ")" : "") : "—");
    return rowHead(row, row.group_label) + '</th><td class="num">' + esc(counts) + "</td><td>" + shown(within, isSuggestion) +
      "</td><td>" + shown(v.across, isSuggestion) + "</td><td>" + shown(within === null ? null : v.overall, isSuggestion) +
      "</td>" + statusCell(row.status) + "</tr>";
  };
  var estimateRow = function (row) {
    var v = row.values, isSuggestion = !isDone(row.status);
    return rowHead(row, row.evidence) + "</th><td>" + bar(row) + "<div>" + shown(v.contrib, isSuggestion, contribLabel(row, v.contrib)) +
      "</div></td><td>" + (row.evidence === "Indirect only" ? esc(shortLabel(row.indirect)) : "—") + "</td><td>" +
      shown(v.sse, isSuggestion) + "</td><td>" + shown(v.final, isSuggestion) + "</td>" + statusCell(row.status) + "</tr>";
  };
  var renderTables = function () {
    var p = data.progress;
    var s1 = root.querySelector('.rb-stage[data-step="1"]'), s2 = root.querySelector('.rb-stage[data-step="2"]');
    s1.querySelector(".rb-content").innerHTML = '<div class="sub">Select a row; the questions appear on the right. The table only shows the results.</div>' +
      '<table class="rb-grid"><thead><tr><th>Comparison</th><th class="num">Studies k (N)<br>reported / in review</th>' +
      "<th>Within studies</th><th>Across studies</th><th>Overall</th><th>Status</th></tr></thead><tbody>" +
      groupRows(1, pairRow) + "</tbody></table>";
    s2.querySelector(".rb-content").innerHTML = '<p class="sub">Substantial contribution: ' + esc(data.threshold) +
      " percentage points or more. Final ratings go to the Reporting bias column as No, Some or Major concerns, and every change and its reason is kept in the log.</p>" +
      '<table class="rb-grid"><thead><tr><th>Estimate</th><th>Contribution from suspected bias</th><th>Bias in indirect<br>evidence</th>' +
      "<th>Small-study<br>effects</th><th>Final</th><th>Status</th></tr></thead><tbody>" + groupRows(2, estimateRow) + "</tbody></table>";
    s2.querySelector("[data-lock]").textContent = "🔒 Opens when every comparison in part A is confirmed. Part B uses all part A judgements.";
    root.querySelectorAll("tr[data-row]").forEach(function (tr) {
      tr.addEventListener("click", function () { select(tr.dataset.row, false); });
      tr.addEventListener("keydown", function (e) { if (e.key === "Enter") { e.preventDefault(); select(tr.dataset.row, false); } });
    });
  };

  var SHORT_QUESTIONS = ["Grey literature searched", "Earlier publication bias", "Trials registered",
                         "Unpublished data agree"];
  var answerSummary = function () {
    var parts = [];
    root.querySelectorAll(".rb-s0-open .judgement-choice").forEach(function (group, i) {
      var checked = group.querySelector('[aria-checked="true"]');
      if (checked && SHORT_QUESTIONS[i]) parts.push(SHORT_QUESTIONS[i] + ": " + checked.textContent.trim().toLowerCase());
    });
    return "✓ Answered · " + parts.join(" · ") + ". ";
  };
  var renderAnswers = function (editingAnswers) {
    var isAnswered = data.answers.is_confirmed;
    var open = root.querySelector(".rb-s0-open"), done = root.querySelector(".rb-s0-done");
    var showOpen = !isAnswered || editingAnswers;
    open.querySelector(".rb-s0-confirm").disabled = !data.answers.can_confirm;
    open.querySelectorAll("[data-hint]").forEach(hint => {
      const suggestion = data.answers.hints[hint.dataset.hint];
      hint.textContent = suggestion ? "Suggested: " + suggestion : "";
    });
    open.hidden = !showOpen;
    done.hidden = showOpen;
    if (!showOpen) done.querySelector(".rb-s0-summary").textContent = answerSummary();
  };

  return { drawPanel, renderTables, renderAnswers };
};
