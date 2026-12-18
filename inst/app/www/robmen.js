/* Purpose: the staged Reporting bias (ROB-MEN) screen. Tables only show results; the right panel asks the
   questions for the selected row in order and ends with Confirm, which moves to the next unconfirmed row.
   Steps unlock in order (0.4 s reveal, none with prefers-reduced-motion). Accepting every suggestion needs
   only Enter.
   Inputs: the "robmenStaged" message from _robmen_staged_server.R (rows, suggestions, records, progress).
   Outputs: Shiny events <ns>staged_answers, <ns>staged_confirm, <ns>staged_counts and the next-domain event.
   Depends: robmen.css, _robmen_staged_ui.R markup, Shiny. */
(function () {
  "use strict";
  var NO = "No bias detected", SUS = "Suspected bias favouring ";
  var DONE = ["ok", "changed"];
  var STATUS = { todo: ["○", "Not confirmed"], ok: ["✓", "Confirmed"], changed: ["✎", "Confirmed with a change"],
                 recheck: ["!", "Check again: an earlier judgement changed"] };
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
    contribution: "How much of this estimate comes from comparisons you judged in step 1 as suspected of bias. " +
      "The threshold sets what counts as substantial.",
    indirect: "For estimates with only indirect evidence: the overall step 1 judgement of this comparison, carried over.",
    sse: "Compares the network estimate with one adjusted for small-study effects (network meta-regression on " +
      "the variance). If the two clearly differ, small studies may be pulling the result.",
    final: "Combines the parts above with the ROB-MEN rule (Chiocchia 2023, Table 2). It becomes the Reporting bias " +
      "rating: low risk = No concerns, some concerns = Some concerns, high risk = Major concerns.",
    overall: "Either part suspected of bias carries its direction; otherwise the across-study judgement decides."
  };
  var isReduced = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  var data = null, root = null, current = null, drafts = {}, openHelp = {}, pending = null, opened = null;
  var editingAnswers = false, wasAnswered = null;
  // Sent in their own messages so the row payload stays small.
  var funnels = {}, nextDomain = null;

  var esc = function (text) {
    return String(text === null || text === undefined ? "" : text).replace(/[&<>"']/g, function (c) {
      return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c];
    });
  };
  var send = function (name, value) { Shiny.setInputValue(data.ns + name, value, { priority: "event" }); };
  var isDone = function (status) { return DONE.indexOf(status) >= 0; };
  var rowsOf = function (step) { return step === 1 ? data.pairs : data.estimates; };
  var find = function (id) {
    var all = data.pairs.concat(data.estimates);
    for (var i = 0; i < all.length; i++) if (all[i].id === id) return all[i];
    return null;
  };
  var stepOf = function (row) { return data.pairs.indexOf(row) >= 0 ? 1 : 2; };
  var ordered = function (step) {
    var rows = rowsOf(step);
    return rows.filter(function (r) { return r.is_closer; }).concat(rows.filter(function (r) { return !r.is_closer; }));
  };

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
  var pill = function (value, label) {
    return '<span class="pill ' + tone(value) + '">' + esc(label || shortLabel(value)) + "</span>";
  };
  var help = function (key, label) {
    return '<details class="help" data-help="' + key + '"' + (openHelp[key] ? " open" : "") + ">" +
      '<summary aria-label="About ' + esc(label) + '">?</summary><div class="helpbody"><p>' + esc(HELP[key]) +
      "</p></div></details>";
  };

  // ---------- drafts: the panel's working copy of one row ----------
  var withinOf = function (row, d) {
    if (row.group === "C") return "";
    if (row.missing_k <= 0 || d.q1 === "no") return NO;
    if (d.q1 === "yes" && d.q2) return SUS + d.q2;
    return null;
  };
  var suggestedOverall = function (row, d) {
    var within = withinOf(row, d);
    return within === null ? null : row.overall_table[within + "|" + d.across];
  };
  var suggestedFinal = function (row, d) { return row.final_table[d.contrib + "|" + d.sse]; };
  var newDraft = function (row) {
    var record = row.record;
    if (stepOf(row) === 1) {
      if (record) return { q1: record.q1, q2: record.q2, across: record.across, overall: record.overall,
                           reason: record.reason || "" };
      return { q1: row.q1_suggest, q2: row.q2_suggest, across: row.across_suggest, overall: null, reason: "" };
    }
    if (record && isDone(row.status)) return { contrib: record.contrib, sse: record.sse, final: record.final,
                                               reason: record.reason || "" };
    return { contrib: row.contrib_suggest, sse: row.sse_suggest, final: null, reason: "" };
  };
  var draftOf = function (row) {
    if (!drafts[row.id]) drafts[row.id] = newDraft(row);
    var d = drafts[row.id];
    if (stepOf(row) === 1 && d.overall === null) d.overall = suggestedOverall(row, d);
    if (stepOf(row) === 2 && d.final === null) d.final = suggestedFinal(row, d);
    return d;
  };
  var isChanged = function (row, d) {
    if (stepOf(row) === 1) return d.across !== row.across_suggest || d.overall !== suggestedOverall(row, d);
    return d.contrib !== row.contrib_suggest || d.sse !== row.sse_suggest || d.final !== suggestedFinal(row, d);
  };

  // ---------- panel ----------
  var radio = function (name, value, label, chosen) {
    return '<label class="radio-line"><input type="radio" name="rb-' + name + '" value="' + esc(value) + '"' +
      (chosen === value ? " checked" : "") + "> " + esc(label) + "</label>";
  };
  var selectField = function (key, values, chosen, suggestion, label, labelOf) {
    labelOf = labelOf || shortLabel;
    return '<label class="mini" for="rb-f-' + key + '">' + esc(label) + " (suggested: " + esc(labelOf(suggestion)) +
      ')</label><select id="rb-f-' + key + '" data-key="' + key + '">' + values.map(function (v) {
        return '<option value="' + esc(v) + '"' + (v === chosen ? " selected" : "") + ">" + esc(labelOf(v)) + "</option>";
      }).join("") + "</select>";
  };
  var confirmBlock = function (row, d) {
    var changed = isChanged(row, d);
    return (changed ? '<div class="reason"><label for="rb-f-reason">Reason for the change (required)</label>' +
            '<input type="text" id="rb-f-reason" value="' + esc(d.reason) + '" placeholder="Why you changed the suggestion"></div>' : "") +
      '<p class="needreason" id="rb-f-warn" hidden>Add a reason first.</p>' +
      '<button class="btn btn-primary bigconfirm" type="button" id="rb-f-confirm">Confirm' +
      (changed ? " with change" : "") + "</button>" +
      '<p class="hint">Enter confirms. The next unconfirmed row opens.</p>';
  };
  var countLine = function (row) {
    var step = stepOf(row), rows = rowsOf(step);
    var n = rows.filter(function (r) { return isDone(r.status); }).length;
    return '<p class="rb-count">Step ' + step + " · " + n + " of " + rows.length + " confirmed</p>";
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
        radio("q1", "yes", "Yes", d.q1) + radio("q1", "no", "No", d.q1) + '<p class="hint">' + q1hint + "</p></fieldset>";
      if (d.q1 === "yes") {
        html += '<fieldset class="ask" data-reveal><legend>Q2. Which way is the current result likely biased?</legend>' +
          radio("q2", row.t1, "Favouring " + row.t1, d.q2) + radio("q2", row.t2, "Favouring " + row.t2, d.q2) +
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
    html += selectField("across", row.choices, d.across, row.across_suggest, "Across studies");
    html += '<h4 class="gap">Overall for this comparison ' + help("overall", "the overall judgement") + "</h4>" +
      selectField("overall", row.choices, d.overall, suggestedOverall(row, d), "Overall") + confirmBlock(row, d);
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
    var labels = data.labels;
    var html = "<h4>Contribution from suspected bias " + help("contribution", "contribution") + "</h4>" + bar(row) +
      '<p class="hint">Substantial: ' + esc(data.threshold) + " percentage points or more.</p>" +
      selectField("contrib", labels.contrib_levels, d.contrib, row.contrib_suggest, "Contribution",
             function (v) { return contribLabel(row, v); });
    if (row.evidence === "Indirect only") {
      html += '<h4 class="gap">Bias in indirect evidence ' + help("indirect", "indirect evidence") + "</h4><p>" +
        (row.indirect ? pill(row.indirect) : pill("", "Not judged")) + "</p>";
    }
    html += '<h4 class="gap">Small-study effects ' + help("sse", "small-study effects") + "</h4>" + chart(row.chart) +
      (row.is_outside ? '<p class="hint">The network estimate lies outside the adjusted interval, which the original paper also counts as a difference.</p>' : "") +
      selectField("sse", labels.sse_levels, d.sse, row.sse_suggest, "Small-study effects");
    var proposed = suggestedFinal(row, d);
    html += '<h4 class="gap">Final ' + help("final", "the final rating") + "</h4>" +
      '<p class="hint">Rule: ' + esc(contribLabel(row, d.contrib)) + " and " + esc(shortLabel(d.sse)).toLowerCase() +
      " → " + esc(shortLabel(proposed)).toLowerCase() + ".</p>" +
      selectField("final", labels.final_levels, d.final, proposed, "Final") + confirmBlock(row, d);
    return html;
  };

  var guidePanel = function () {
    var p = data.progress;
    if (p.is_done) return "<h3>All rows confirmed</h3><p>Every comparison and estimate is confirmed. Go on to the next domain below.</p>";
    return '<h3>How this page works</h3><ol class="guide"><li>Answer four questions about the whole review.</li>' +
      "<li><strong>Step 1</strong>: each comparison opens here. Answer the questions, then Confirm.</li>" +
      "<li><strong>Step 2</strong> opens when step 1 is done, because it uses every step 1 judgement.</li></ol>" +
      '<p class="hint">Enter accepts what is selected and moves on.</p>';
  };

  var side = function () { return root.querySelector(".rb-side"); };
  var renderPanel = function (focusSelector) {
    var panel = side();
    var row = current && find(current);
    if (!row) { panel.innerHTML = guidePanel(); return; }
    var d = draftOf(row);
    var sub = stepOf(row) === 1 ? "Step 1 · Missing results · " + row.group_label : "Step 2 · Risk of bias in the estimate · " + row.evidence;
    panel.innerHTML = countLine(row) + "<h3>" + esc(row.name) + '</h3><p class="sub">' + esc(sub) + "</p>" + recheckLine(row) +
      (stepOf(row) === 1 ? pairPanel(row, d) : estimatePanel(row, d));
    bindPanel(row, d);
    var target = focusSelector && panel.querySelector(focusSelector);
    if (target) target.focus({ preventScroll: true });
  };

  var reveal = function (element) {
    if (!element) return;
    element.hidden = false;
    if (isReduced || !element.animate) return;
    element.animate([{ height: "0px", opacity: 0 }, { height: element.scrollHeight + "px", opacity: 1 }],
                    { duration: 400, easing: "ease-out" });
  };

  var firstQuestion = function (row, d) {
    if (stepOf(row) === 1 && row.group !== "C" && row.missing_k > 0) {
      if (!d.q1) return 'input[name="rb-q1"]';
      return 'input[name="rb-q1"]:checked';
    }
    return "#rb-f-confirm";
  };
  var afterQuestion = function (name, d) {
    if (name === "q1" && d.q1 === "yes") return d.q2 ? 'input[name="rb-q2"]:checked' : 'input[name="rb-q2"]';
    return "#rb-f-confirm";
  };

  var answer = function (row, d, input) {
    var name = input.name.replace("rb-", "");
    d[name] = input.value;
    if (name === "q1" && d.q1 !== "yes") d.q2 = null;
    d.overall = null;
    draftOf(row);
    renderPanel(afterQuestion(name, d));
    if (name === "q1" && d.q1 === "yes") reveal(side().querySelector("fieldset[data-reveal]"));
  };

  var bindPanel = function (row, d) {
    var panel = side();
    panel.querySelectorAll("details.help").forEach(function (el) {
      el.addEventListener("toggle", function () { openHelp[el.dataset.help] = el.open; });
    });
    panel.querySelectorAll('input[type="radio"]').forEach(function (input) {
      input.addEventListener("change", function () { answer(row, d, input); });
      input.addEventListener("keydown", function (e) {
        if (e.key !== "Enter") return;
        e.preventDefault();
        input.checked = true;
        answer(row, d, input);
      });
    });
    panel.querySelectorAll("select[data-key]").forEach(function (sel) {
      sel.addEventListener("change", function () {
        d[sel.dataset.key] = sel.value;
        if (sel.dataset.key === "across") d.overall = null;
        if (sel.dataset.key === "contrib" || sel.dataset.key === "sse") d.final = null;
        draftOf(row);
        renderPanel("#rb-f-" + sel.dataset.key);
      });
      sel.addEventListener("keydown", function (e) {
        if (e.key !== "Enter") return;
        e.preventDefault();
        var next = panel.querySelector("#rb-f-reason") || panel.querySelector("#rb-f-confirm");
        if (next) next.focus();
      });
    });
    var reason = panel.querySelector("#rb-f-reason");
    if (reason) {
      reason.addEventListener("input", function () { d.reason = reason.value; });
      reason.addEventListener("keydown", function (e) {
        if (e.key === "Enter") { e.preventDefault(); confirmRow(row, d); }
      });
    }
    var confirm = panel.querySelector("#rb-f-confirm");
    if (confirm) confirm.addEventListener("click", function () { confirmRow(row, d); });
    var counts = panel.querySelector("#rb-f-counts");
    if (counts) counts.addEventListener("click", function () {
      delete drafts[row.id];
      send("staged_counts", { key: row.key, k_sr: panel.querySelector("#rb-f-ksr").value,
                              n_sr: panel.querySelector("#rb-f-nsr").value, nonce: Date.now() });
    });
  };

  var confirmRow = function (row, d) {
    if (isChanged(row, d) && !String(d.reason || "").trim()) {
      side().querySelector("#rb-f-warn").hidden = false;
      var reason = side().querySelector("#rb-f-reason");
      if (reason) reason.focus();
      return;
    }
    var button = side().querySelector("#rb-f-confirm");
    if (button) button.disabled = true;
    var event = stepOf(row) === 1
      ? { step: 1, key: row.key, q1: d.q1, q2: d.q2, across: d.across, overall: d.overall, reason: d.reason }
      : { step: 2, key: row.key, contrib: d.contrib, sse: d.sse, final: d.final, reason: d.reason };
    event.nonce = Date.now();
    pending = row.id;
    send("staged_confirm", event);
  };

  // ---------- tables ----------
  var statusCell = function (status) {
    return '<td class="status"><span class="sym" aria-hidden="true">' + STATUS[status][0] + '</span><span class="sr">' +
      STATUS[status][1] + "</span></td>";
  };
  var shown = function (value, isSuggestion, label) {
    if (value === null || value === undefined) return '<span class="sub">To answer</span>';
    return isSuggestion ? '<span class="sub">' + esc(label || shortLabel(value)) + "</span>" : pill(value, label);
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
    if (rule.length) html += '<tr class="group"><td colspan="6">Decided by the rule · ' + rule.length + "</td></tr>" + rule.map(render).join("");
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
    s1.querySelector(".rb-content").innerHTML = '<p class="sub">Select a row; the questions appear on the right. The table only shows the results.</p>' +
      '<table class="rb-grid"><thead><tr><th>Comparison</th><th class="num">Studies k (N)<br>reported / in review</th>' +
      "<th>Within studies</th><th>Across studies</th><th>Overall</th><th>Status</th></tr></thead><tbody>" +
      groupRows(1, pairRow) + "</tbody></table>";
    s2.querySelector(".rb-content").innerHTML = '<p class="sub">Substantial contribution: ' + esc(data.threshold) +
      " percentage points or more. Final ratings go to the Reporting bias column as No, Some or Major concerns, and every change and its reason is kept in the log.</p>" +
      '<table class="rb-grid"><thead><tr><th>Estimate</th><th>Contribution from suspected bias</th><th>Bias in indirect<br>evidence</th>' +
      "<th>Small-study<br>effects</th><th>Final</th><th>Status</th></tr></thead><tbody>" + groupRows(2, estimateRow) + "</tbody></table>";
    s1.querySelector(".rb-count").textContent = p.pairs_done + " of " + p.n_pairs + " confirmed";
    s2.querySelector(".rb-count").textContent = p.estimates_done + " of " + p.n_estimates + " confirmed";
    s2.querySelector("[data-lock]").textContent = "🔒 Opens when every comparison in step 1 is confirmed (" +
      p.pairs_done + " of " + p.n_pairs + "). Step 2 uses all step 1 judgements.";
    root.querySelectorAll("tr[data-row]").forEach(function (tr) {
      tr.addEventListener("click", function () { select(tr.dataset.row, false); });
      tr.addEventListener("keydown", function (e) { if (e.key === "Enter") { e.preventDefault(); select(tr.dataset.row, false); } });
    });
  };

  var setOpen = function (step, isOpen, animate) {
    var section = root.querySelector('.rb-stage[data-step="' + step + '"]');
    var wasOpen = !section.classList.contains("locked");
    section.classList.toggle("locked", !isOpen);
    section.querySelector("[data-lock]").hidden = isOpen;
    var content = section.querySelector(".rb-content");
    if (isOpen && !wasOpen && animate) {
      reveal(content);
      section.scrollIntoView({ behavior: isReduced ? "auto" : "smooth", block: "start" });
    } else content.hidden = !isOpen;
  };

  var SHORT_QUESTIONS = ["Grey literature searched", "Earlier publication bias", "Trials registered",
                         "Unpublished data agree"];
  var answerSummary = function () {
    var parts = [];
    root.querySelectorAll(".rb-s0-open .shiny-input-radiogroup").forEach(function (group, i) {
      var checked = group.querySelector("input:checked");
      if (checked && SHORT_QUESTIONS[i]) parts.push(SHORT_QUESTIONS[i] + ": " + checked.parentNode.textContent.trim().toLowerCase());
    });
    return "✓ Answered · " + parts.join(" · ") + ". ";
  };
  var renderAnswers = function () {
    var isAnswered = data.answers.is_confirmed;
    var open = root.querySelector(".rb-s0-open"), done = root.querySelector(".rb-s0-done");
    var showOpen = !isAnswered || editingAnswers;
    open.hidden = !showOpen;
    done.hidden = showOpen;
    if (!showOpen) done.querySelector(".rb-s0-summary").textContent = answerSummary();
  };

  var nextOpen = function (fromId) {
    var order = ordered(1).concat(data.progress.is_step2_open ? ordered(2) : []).map(function (r) { return r.id; });
    var start = order.indexOf(fromId);
    var rotated = order.slice(start + 1).concat(order.slice(0, start + 1));
    for (var i = 0; i < rotated.length; i++) if (!isDone(find(rotated[i]).status)) return rotated[i];
    return null;
  };

  var select = function (id, isAuto) {
    current = id;
    var row = find(id);
    if (!row) return;
    if (!drafts[id] || isDone(row.status) || row.status === "recheck") drafts[id] = newDraft(row);
    root.querySelectorAll("tr[data-row]").forEach(function (tr) { tr.classList.toggle("sel", tr.dataset.row === id); });
    renderPanel(firstQuestion(row, draftOf(row)));
    if (isAuto) {
      var tr = root.querySelector('tr[data-row="' + id + '"]');
      if (tr) tr.scrollIntoView({ behavior: isReduced ? "auto" : "smooth", block: "nearest" });
    }
  };

  var renderNext = function () {
    var button = root.querySelector(".rb-next"), hint = root.querySelector(".rb-next-hint"), p = data.progress;
    var next = nextDomain;
    button.textContent = "Next: " + (next ? next.label : "next domain") + " →";
    button.disabled = !p.is_done;
    var total = p.n_pairs + p.n_estimates, done = p.pairs_done + p.estimates_done;
    hint.textContent = p.is_done ? "All rows confirmed." :
      "Confirm every row in both steps to continue (" + done + " of " + total + ").";
  };

  var isVisible = function () { return root && root.offsetParent !== null; };
  var focusEntry = function () {
    if (!isVisible()) return;
    if (!data.answers.is_confirmed || editingAnswers) {
      root.querySelector(".rb-s0-confirm").focus({ preventScroll: true });
      return;
    }
    if (data.progress.is_done) { root.querySelector(".rb-next").focus({ preventScroll: true }); return; }
    var row = current && find(current);
    if (row && !isDone(row.status)) { renderPanel(firstQuestion(row, draftOf(row))); return; }
    var next = nextOpen(current);
    if (next) select(next, true);
  };

  var render = function (payload) {
    var isFirst = data === null || !root || root.id !== payload.id;
    data = payload;
    root = document.getElementById(payload.id);
    if (!root) return;
    if (isFirst) bindStatic();
    var answeredNow = data.answers.is_confirmed && wasAnswered === false;
    wasAnswered = data.answers.is_confirmed;
    if (answeredNow) editingAnswers = false;
    renderAnswers();
    renderTables();
    var animate = opened !== null;
    setOpen(1, data.answers.is_confirmed, animate);
    setOpen(2, data.answers.is_confirmed && data.progress.is_step2_open, animate);
    opened = true;
    renderNext();
    if (current && !find(current)) current = null;
    if (pending) {
      var row = find(pending);
      if (row && isDone(row.status)) {
        var next = nextOpen(pending);
        pending = null;
        delete drafts[row.id];
        if (next) select(next, true);
        else { current = null; renderPanel(); root.querySelector(".rb-next").focus(); }
        return;
      }
      if (row) { pending = null; delete drafts[row.id]; select(row.id, false); return; }
    }
    if (answeredNow) {
      current = null;
      var first = nextOpen(null);
      if (first) select(first, true); else renderPanel();
      return;
    }
    if (current) {
      var selected = find(current);
      if (selected && (isDone(selected.status) || selected.status === "recheck")) drafts[current] = newDraft(selected);
      // Keep the keyboard in the panel when its contents are redrawn.
      var active = document.activeElement;
      var hadFocus = active === document.body || side().contains(active);
      renderPanel(hadFocus && selected ? firstQuestion(selected, draftOf(selected)) : null);
    } else {
      renderPanel();
      if (isFirst) focusEntry();
    }
    // When the last row is confirmed, Enter should go straight to the next domain.
    var focused = document.activeElement;
    var isFocusLost = focused === document.body || side().contains(focused);
    if (data.progress.is_done && isFocusLost && isVisible()) {
      root.querySelector(".rb-next").focus({ preventScroll: true });
    }
  };

  var bindStatic = function () {
    root.querySelector(".rb-s0-confirm").addEventListener("click", function () {
      editingAnswers = false;
      wasAnswered = false;
      send("staged_answers", Date.now());
    });
    root.querySelector(".rb-s0-edit").addEventListener("click", function () {
      editingAnswers = true;
      renderAnswers();
      reveal(root.querySelector(".rb-s0-open"));
      root.querySelector(".rb-s0-confirm").focus();
    });
    root.querySelector(".rb-next").addEventListener("click", function () {
      if (!nextDomain) return;
      Shiny.setInputValue(nextDomain.input, nextDomain.domain, { priority: "event" });
    });
  };

  $(document).on("shown.bs.tab", function () { if (data) setTimeout(focusEntry, 50); });
  document.addEventListener("fieldfocus", function (e) {
    if (data && root && (e.target.contains(root) || root.contains(e.target))) focusEntry();
  });
  var receiveFunnels = function (message) {
    funnels = message.funnels || {};
    var row = data && current && find(current);
    if (row && row.key && funnels[row.key] !== undefined && !side().querySelector("img")) renderPanel();
  };
  var receiveNext = function (message) {
    nextDomain = message.next_domain || null;
    if (data && root) renderNext();
  };
  var register = function () {
    Shiny.addCustomMessageHandler("robmenStaged", render);
    Shiny.addCustomMessageHandler("robmenStagedFunnels", receiveFunnels);
    Shiny.addCustomMessageHandler("robmenStagedNext", receiveNext);
  };
  if (window.Shiny) register();
  else document.addEventListener("DOMContentLoaded", register);
})();
