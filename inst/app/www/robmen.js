/* Purpose: the staged Reporting bias (ROB-MEN) screen. Tables only show results; the right panel asks the
   questions for the selected row in order and ends with Confirm, which moves to the next unconfirmed row.
   Steps unlock in order (0.4 s reveal, none with prefers-reduced-motion). Accepting every suggestion needs
   only Enter.
   Inputs: the "robmenStaged" message from _robmen_staged_server.R (rows, suggestions, records, progress).
   Outputs: Shiny events <ns>staged_answers, <ns>staged_confirm, <ns>staged_counts and the next-domain event.
   Depends: robmen_view.js, staged_common.js (window.NmaStaged), robmen.css, _robmen_staged_ui.R markup, Shiny. */
(function () {
  "use strict";
  var CONFIRM_RETRY_MS = window.NmaStaged.CONFIRM_RETRY_MS, retryTimer = null;
  var NO = "No bias detected", SUS = "Suspected bias favouring ";
  var common = window.NmaStaged;
  var isReduced = common.isReduced;
  var data = null, root = null, current = null, drafts = {}, openHelp = {}, pending = null, opened = null;
  var editingAnswers = false, wasAnswered = null;
  var funnels = {}, nextDomain = null;

  var send = function (name, value) { Shiny.setInputValue(data.ns + name, value, { priority: "event" }); };
  var isDone = common.isDone;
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
  function view() {
    return window.robmenView(root, data, current, funnels, openHelp, select, stepOf,
                             { withinOf, suggestedOverall, suggestedFinal, isChanged });
  }
  var side = function () { return root.querySelector(".rb-side"); };
  var renderPanel = function (focusSelector) {
    var panel = side();
    var row = current && find(current);
    var draft = row && draftOf(row);
    view().drawPanel(panel, row, draft);
    if (!row) { common.setCalculating(panel, false); return; }
    bindPanel(row, draft);
    common.setCalculating(panel, Boolean(pending));
    var target = focusSelector && panel.querySelector(focusSelector);
    if (target) target.focus({ preventScroll: true });
  };
  var reveal = common.reveal;
  const focusChoice = key => '[data-key="' + key + '"] [tabindex="0"]';
  function firstQuestion(row) {
    return stepOf(row) === 1 && row.group !== "C" && row.missing_k > 0
      ? focusChoice("q1") : "#rb-f-confirm";
  }
  function changeChoice(event) {
    const group = event.target.closest(".judgement-choice");
    if (!group) return;
    const key = group.dataset.key;
    const row = find(current);
    const draft = draftOf(row);
    draft[key] = group.querySelector('[aria-checked="true"]').value;
    if (key === "q1" && draft.q1 !== "yes") draft.q2 = null;
    if (["q1", "q2", "across"].includes(key)) draft.overall = null;
    if (["contrib", "sse"].includes(key)) draft.final = null;
    const askDirection = key === "q1" && draft.q1 === "yes";
    renderPanel(focusChoice(askDirection ? "q2" : key));
    if (askDirection) reveal(side().querySelector("fieldset[data-reveal]"));
  }
  var bindPanel = function (row, d) {
    var panel = side();
    panel.querySelectorAll("details.help").forEach(function (el) {
      el.addEventListener("toggle", function () { openHelp[el.dataset.help] = el.open; });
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
    if (pending) return;
    clearTimeout(retryTimer);
    common.setCalculating(side(), true);
    var event = stepOf(row) === 1
      ? { step: 1, key: row.key, q1: d.q1, q2: d.q2, across: d.across, overall: d.overall, reason: d.reason }
      : { step: 2, key: row.key, contrib: d.contrib, sse: d.sse, final: d.final, reason: d.reason };
    event.nonce = Date.now();
    pending = row.id;
    send("staged_confirm", event);
    // The server may refuse without a redraw; never leave the button dead.
    retryTimer = setTimeout(function () {
      if (pending !== row.id) return;
      pending = null;
      common.setCalculating(side(), false);
    }, CONFIRM_RETRY_MS);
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
    renderPanel(firstQuestion(row));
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
    hint.textContent = p.is_done ? "All rows confirmed." : "Confirm every row in parts A and B to continue.";
  };

  var isVisible = function () { return root && root.offsetParent !== null; };
  var focusEntry = function () {
    if (!isVisible()) return;
    if (!data.answers.is_confirmed || editingAnswers) {
      const unanswered = root.querySelector('.rb-s0-open .judgement-choice:not(:has([aria-checked="true"]))');
      const target = unanswered ? unanswered.querySelector("button") : root.querySelector(".rb-s0-confirm");
      target.focus({ preventScroll: true });
      return;
    }
    if (data.progress.is_done) { root.querySelector(".rb-next").focus({ preventScroll: true }); return; }
    var row = current && find(current);
    if (row && !isDone(row.status)) { renderPanel(firstQuestion(row)); return; }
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
    view().renderAnswers(editingAnswers);
    view().renderTables();
    var animate = opened !== null;
    setOpen(1, data.answers.is_confirmed, animate);
    setOpen(2, data.answers.is_confirmed && data.progress.is_step2_open, animate);
    opened = true;
    renderNext();
    if (!data.answers.is_confirmed || answeredNow) { drafts = {}; current = pending = null; }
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
      renderPanel(hadFocus && selected ? firstQuestion(selected) : null);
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

  function bindStatic() {
    side().addEventListener("change", changeChoice);
    side().addEventListener("keydown", event => {
      if (event.key !== "Enter" || event.isComposing || !event.target.closest(".judgement-choice")) return;
      if (!side().querySelector("#rb-f-confirm")) return;
      event.preventDefault();
      const row = find(current);
      confirmRow(row, draftOf(row));
    });
    root.querySelector(".rb-s0-confirm").addEventListener("click", function () {
      editingAnswers = false;
      wasAnswered = false;
      send("staged_answers", Date.now());
    });
    root.querySelector(".rb-s0-edit").addEventListener("click", function () {
      editingAnswers = true;
      view().renderAnswers(editingAnswers);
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
