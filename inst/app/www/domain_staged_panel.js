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
    7: "Confidence starts at High. Some concerns lower it one level and major concerns two; for imprecision, " +
      "heterogeneity and incoherence only the largest step counts. You can choose a different level with a reason."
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

  var tone = function (value) {
    if (/^Major|^Very low|^Low$/.test(value)) return "major";
    if (/^Some|^Moderate/.test(value)) return "some";
    if (/^Not assessed/.test(value)) return "na";
    return "no";
  };
  var pill = function (value) { return '<span class="pill ' + tone(value) + '">' + esc(value) + "</span>"; };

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

  // ---------- panel ----------
  proto.side = function () { return this.root.querySelector(".rb-side"); };
  proto.helpFor = function (key, label, text) { return common.help(key, label, text, this.openHelp[key]); };

  proto.askBlock = function (row, d) {
    var name = "ds-value-" + this.data.domain;
    var radios = row.choices.map(function (choice) {
      return '<label class="radio-line"><input type="radio" name="' + name + '" value="' + esc(choice) + '"' +
        (choice === d.value ? " checked" : "") + "> " + esc(choice) +
        (choice === row.suggest ? ' <span class="sub">(suggested)</span>' : "") + "</label>";
    }).join("");
    var changed = isChanged(row, d);
    return '<fieldset class="ask"><legend>Your judgement · ' + esc(this.data.title) + "</legend>" + radios +
      '<p class="hint">Suggested: ' + esc(row.suggest) + ". " + esc(row.explain) + "</p></fieldset>" +
      (changed ? '<div class="reason"><label for="ds-reason-' + this.data.domain + '">Reason for the change (required)</label>' +
        '<input type="text" class="ds-reason" id="ds-reason-' + this.data.domain + '" value="' + esc(d.reason) +
        '" placeholder="Why you changed the suggestion"></div>' : "") +
      '<p class="needreason" hidden>Add a reason first.</p>' +
      '<button class="btn btn-primary bigconfirm ds-confirm" type="button">Confirm' + (changed ? " with change" : "") +
      "</button>" + '<p class="hint">Enter confirms. The next unconfirmed row opens.</p>';
  };

  proto.guidePanel = function () {
    var p = this.data.progress;
    if (p.is_done) return "<h3>All rows confirmed</h3><p>Every comparison is confirmed. Go on with Next below.</p>";
    return '<h3>How this page works</h3><ol class="guide">' +
      (this.data.rule.has_rule ? "<li>Confirm the rule for all comparisons.</li>" : "") +
      "<li>Each comparison opens here. Look at the evidence, keep or change the judgement, then Confirm.</li>" +
      "<li>Confirm opens the next comparison that is not confirmed yet.</li></ol>" +
      '<p class="hint">Enter accepts what is selected and moves on.</p>';
  };

  proto.renderPanel = function (focusSelector) {
    var side = this.side(), head = side.querySelector(".ds-head"), ask = side.querySelector(".ds-ask");
    var evidence = side.querySelector(".ds-evidence");
    var row = this.current && this.find(this.current);
    if (!row) {
      head.innerHTML = this.guidePanel();
      ask.innerHTML = "";
      evidence.hidden = true;
      return;
    }
    var d = this.draftOf(row), p = this.data.progress;
    var before = row.record ? " Before: " + esc(row.record.value) + "." : "";
    head.innerHTML = '<p class="rb-count">' + esc(p.done) + " of " + esc(p.n) + " confirmed</p><h3>" + esc(row.name) +
      '</h3><p class="sub">' + esc(this.data.title) + " " +
      this.helpFor("domain", this.data.title, HELP[this.data.domain]) + "</p>" +
      (row.status === "recheck" ? '<p class="recheck">! Something this judgement rests on changed (the rule, δ or ' +
        "an earlier domain). Look at this row again." + before + "</p>" : "");
    evidence.hidden = false;
    ask.innerHTML = this.askBlock(row, d);
    this.bindPanel(row, d);
    var target = focusSelector && side.querySelector(focusSelector);
    if (target) target.focus({ preventScroll: true });
  };

  proto.afterAnswer = function (row, d) { return isChanged(row, d) ? ".ds-reason" : ".ds-confirm"; };

  proto.bindPanel = function (row, d) {
    var self = this, side = this.side();
    side.querySelectorAll("details.help").forEach(function (el) {
      el.addEventListener("toggle", function () { self.openHelp[el.dataset.help] = el.open; });
    });
    side.querySelectorAll('.ds-ask input[type="radio"]').forEach(function (input) {
      var answer = function () {
        d.value = input.value;
        self.renderPanel(self.afterAnswer(row, d));
      };
      input.addEventListener("change", answer);
      input.addEventListener("keydown", function (e) {
        if (e.key !== "Enter") return;
        e.preventDefault();
        input.checked = true;
        answer();
      });
    });
    var reason = side.querySelector(".ds-reason");
    if (reason) {
      reason.addEventListener("input", function () { d.reason = reason.value; });
      reason.addEventListener("keydown", function (e) {
        if (e.key === "Enter") { e.preventDefault(); self.confirmRow(row, d); }
      });
    }
    side.querySelector(".ds-confirm").addEventListener("click", function () { self.confirmRow(row, d); });
  };

  proto.confirmRow = function (row, d) {
    var side = this.side();
    if (isChanged(row, d) && !String(d.reason || "").trim()) {
      side.querySelector(".needreason").hidden = false;
      var reason = side.querySelector(".ds-reason");
      if (reason) reason.focus();
      return;
    }
    side.querySelector(".ds-confirm").disabled = true;
    this.pending = row.id;
    this.send("domain_confirm", { domain: this.data.domain, key: row.key, value: d.value,
                                  reason: isChanged(row, d) ? d.reason : "", nonce: Date.now() });
  };

  Instance.pill = pill;
  common.DomainInstance = Instance;
})();
