/* Purpose: the right panel of the staged screens of the other CINeMA domains and Confidence: the drafts
   (the panel's working copy of a row), the question with the suggestion selected, the reason when it is
   changed, and Confirm. The table, the order of rows and the Shiny messages are in domain_staged.js.
   Inputs: the row data of one "domainStaged" message. Outputs: window.NmaStaged.DomainInstance.
   Depends: staged_common.js (window.NmaStaged), robmen.css. Load before domain_staged.js. */
(function () {
  "use strict";
  var common = window.NmaStaged;
  var esc = common.esc, isDone = common.isDone;
  var HELP = {
    1: "Studies at high risk of bias can make an estimate look better or worse than it is. The bar shows how much " +
      "of this estimate comes from studies at low, some and high risk; the rule turns that into a suggestion.",
    3: "Studies whose patients, treatments or outcomes differ from your question answer it only indirectly. The bar " +
      "shows how much of this estimate comes from such studies; the rule turns that into a suggestion.",
    4: "Imprecision asks whether the 95% confidence interval reaches past the clinically important effect size (δ). " +
      "If the interval spans effects that would lead to different decisions, the result is imprecise.",
    5: "Heterogeneity asks whether studies disagree in a way that matters. The prediction interval shows where the " +
      "effect of a new study may fall; if it crosses more δ boundaries than the confidence interval, that matters.",
    6: "Incoherence asks whether direct and indirect evidence disagree. The test is weak with few studies, so " +
      "compare the direct and indirect intervals too.",
    7: "Review the six judgements below. You can choose a different confidence level with a reason."
  };
  var Instance = function (id) {
    this.id = id;
    this.data = null;
    this.root = null;
    this.current = null;
    this.drafts = {};
    this.pending = null;
    this.openHelp = {};
    this.editingRule = false;
    this.wasConfirmed = null;
    this.opened = false;
    this.wantedKey = null;
    this.bulkPending = false;
  };
  var proto = Instance.prototype;

  proto.send = function (name, value) { Shiny.setInputValue(this.data.ns + name, value, { priority: "event" }); };
  proto.find = function (id) {
    var rows = this.data.rows;
    for (var i = 0; i < rows.length; i++) if (rows[i].id === id) return rows[i];
    return null;
  };
  proto.ordered = function () {
    var rows = this.data.rows;
    return rows.filter(function (r) { return r.is_closer; }).concat(rows.filter(function (r) { return !r.is_closer; }));
  };
  proto.isRuleOpen = function () { return !this.data.rule.has_rule || this.data.rule.is_confirmed; };
  // The rule step fills the panel until the rule is confirmed, and again while the owner changes it.
  proto.isRuleStep = function () { return this.data.rule.has_rule && (!this.data.rule.is_confirmed || this.editingRule); };

  var pill = function (value, isSuggested) { return common.badge(value, isSuggested); };

  // ---------- drafts: the panel's working copy of one row ----------
  proto.newDraft = function (row) {
    var record = row.record;
    if (record && isDone(row.status)) return { value: record.value, reason: record.reason || "" };
    // A changed basis asks again: a followed suggestion starts from the new one, an own change stays.
    if (record && row.status === "recheck" && record.status === "changed") {
      return { value: record.value, reason: record.reason || "" };
    }
    return { value: row.suggest, reason: "" };
  };
  proto.draftOf = function (row) {
    if (!this.drafts[row.id]) this.drafts[row.id] = this.newDraft(row);
    return this.drafts[row.id];
  };
  var isChanged = function (row, d) { return d.value !== row.suggest; };
  // An open row that is confirmed and untouched has nothing left to confirm, so Confirm drops to an outline.
  var isUnchangedConfirmed = function (row, d) {
    var record = row.record;
    return !!record && isDone(row.status) && d.value === record.value && (d.reason || "") === (record.reason || "");
  };

  // ---------- panel ----------
  proto.side = function () { return this.root.querySelector(".rb-side"); };
  proto.helpFor = function (key, label, text) { return common.help(key, label, text, this.openHelp[key]); };

  proto.renderActions = function (row, draft) {
    var changed = isChanged(row, draft);
    var actions = this.side().querySelector(".ds-actions");
    actions.innerHTML =
      (changed ? '<div class="reason"><label for="ds-reason-' + this.data.domain + '">Reason for the change (required)</label>' +
        '<input type="text" class="ds-reason" id="ds-reason-' + this.data.domain + '" value="' + esc(draft.reason) +
        '" placeholder="Why you changed the suggestion"></div>' : "") +
      '<p class="needreason" hidden>Add a reason first.</p>' +
      '<button class="btn btn-primary bigconfirm ds-confirm' +
        (isUnchangedConfirmed(row, draft) ? " is-confirmed" : "") + '" type="button">Confirm' + (changed ? " with change" : "") +
      "</button>" + '<p class="hint">Press 1–' + row.choices.length + ' to choose. Enter confirms and opens the next row.</p>';
    var self = this;
    var confirm = actions.querySelector(".ds-confirm");
    var reason = actions.querySelector(".ds-reason");
    if (reason) {
      reason.required = true;
      confirm.disabled = !reason.value.trim();
      reason.addEventListener("input", function () {
        draft.reason = reason.value;
        confirm.disabled = !draft.reason.trim();
        actions.querySelector(".needreason").hidden = !confirm.disabled;
      });
      reason.addEventListener("keydown", function (e) {
        if (e.key === "Enter" && !e.isComposing) { e.preventDefault(); self.confirmRow(row, draft); }
      });
    }
    confirm.addEventListener("click", function () { self.confirmRow(row, draft); });
  };

  proto.guidePanel = function () {
    var p = this.data.progress;
    if (p.is_done) return "<h3>All rows confirmed</h3><p>Every comparison is confirmed. Go on with Next below.</p>";
    return "<h3>" + esc(this.data.title) + "</h3>" +
      '<div class="sub">Select a row to review it here. ' + common.helpHtml("guide", "how this page works",
        '<ol class="guide">' + (!this.isRuleOpen() ? "<li>Confirm the rule for all comparisons.</li>" : "") +
        (this.hasBulk() ? "<li>Accept every suggested judgement at once, or select a row to change one.</li>" : "") +
        "<li>Each comparison opens here. Look at the evidence, keep or change the judgement, then Confirm.</li>" +
        "<li>Confirm opens the next comparison that is not confirmed yet.</li></ol>" +
        '<p class="hint">Enter accepts what is selected and moves on.</p>', this.openHelp.guide) + "</div>";
  };

  proto.renderPanel = function (focusSelector) {
    var side = this.side(), head = side.querySelector(".ds-head"), ask = side.querySelector(".ds-ask");
    var evidence = side.querySelector(".ds-evidence");
    var row = this.current && this.find(this.current);
    var ruleStep = side.querySelector(".ds-rule");
    var isRuleStep = this.isRuleStep();
    if (ruleStep) ruleStep.hidden = !isRuleStep;
    head.hidden = isRuleStep;
    ask.hidden = isRuleStep || !row || !this.isRuleOpen();
    if (isRuleStep) {
      common.setCalculating(side, false);
      evidence.hidden = true;
      return;
    }
    if (ask.hidden) {
      common.setCalculating(side, false);
      head.innerHTML = this.guidePanel();
      evidence.hidden = true;
      return;
    }
    var d = this.draftOf(row), p = this.data.progress;
    var before = row.record ? " Before: " + esc(row.record.value) + "." : "";
    head.innerHTML = "<h3>" + esc(row.name) +
      '</h3><p class="sub">' + esc(this.data.title) + " " +
      this.helpFor("domain", this.data.title, HELP[this.data.domain]) + "</p>" +
      (row.status === "recheck" ? '<p class="recheck">! Something this judgement rests on changed (the rule, δ or ' +
        "an earlier domain). Look at this row again." + before + "</p>" : "");
    evidence.hidden = false;
    ask.querySelector(".ds-suggestion").textContent = "Suggested: " + row.suggest + ". " + row.explain;
    var group = ask.querySelector(".judgement-choice");
    // A row can offer an extra suggestion such as “Not assessed”.
    group.querySelector("[data-extra]")?.remove();
    if (row.choices.length > group.childElementCount) {
      var extra = group.firstElementChild.cloneNode(false);
      extra.dataset.extra = "";
      extra.dataset.tone = "na";
      extra.textContent = extra.value = row.choices[group.childElementCount];
      group.appendChild(extra);
    }
    group.onchange = null;
    window.NmaJudgement.select(group, d.value);
    group.onchange = () => {
      var selected = group.querySelector('[aria-checked="true"]');
      if (!selected || selected.value === d.value) return;
      d.value = selected.value;
      this.renderActions(row, d);
    };
    group.onkeydown = event => {
      if (event.key !== "Enter" || event.isComposing) return;
      event.preventDefault();
      this.confirmRow(row, d);
    };
    this.renderActions(row, d);
    var self = this;
    head.querySelectorAll("details.help").forEach(function (el) {
      el.addEventListener("toggle", function () { self.openHelp[el.dataset.help] = el.open; });
    });
    // Any pending row keeps this panel busy too, so a Confirm here is never ignored silently.
    common.setCalculating(side, Boolean(this.pending));
    var target = focusSelector && side.querySelector(focusSelector);
    if (target) target.focus({ preventScroll: true });
  };

  proto.confirmRow = function (row, d) {
    var side = this.side();
    if (this.pending || !this.isRuleOpen()) return;
    if (isChanged(row, d) && !String(d.reason || "").trim()) {
      side.querySelector(".needreason").hidden = false;
      var reason = side.querySelector(".ds-reason");
      if (reason) reason.focus();
      return;
    }
    this.pending = row.id;
    common.setCalculating(side, true);
    var self = this;
    clearTimeout(this.retryTimer);
    this.retryTimer = setTimeout(function () {
      if (self.pending !== row.id) return;
      self.pending = null;
      common.setCalculating(self.side(), false);
    }, common.CONFIRM_RETRY_MS);
    this.send("domain_confirm", { domain: this.data.domain, key: row.key, value: d.value,
                                  reason: isChanged(row, d) ? d.reason : "", nonce: Date.now() });
  };

  Instance.pill = pill;
  common.DomainInstance = Instance;
})();
