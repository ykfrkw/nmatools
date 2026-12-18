/* Purpose: the staged screens of Within-study bias, Indirectness, Imprecision, Heterogeneity, Incoherence and
   Confidence, built like the staged Reporting bias screen. The table only shows results and status; the right
   panel shows the evidence of the selected row, asks for the judgement (the suggestion is selected) and ends with
   Confirm, which opens the next unconfirmed row. With the suggestions, Enter alone finishes the screen.
   Inputs: the "domainStaged" message from _domain_staged_server.R (one per domain), "domainStagedSelect".
   Outputs: Shiny events <ns>domain_rule, <ns>domain_confirm, <ns>domain_select and the next-domain event.
   Depends: staged_common.js, domain_staged_panel.js (the right panel), robmen.css,
   _domain_staged_ui.R markup, Shiny. */
(function () {
  "use strict";
  var common = window.NmaStaged;
  var esc = common.esc, isDone = common.isDone;
  var Instance = common.DomainInstance, proto = Instance.prototype, pill = Instance.pill;
  var instances = {};
  var selectedChoice = '.judgement-choice [aria-checked="true"]';

  // ---------- table ----------
  proto.rowHtml = function (row) {
    var shown = isDone(row.status) ? pill(row.value) :
      '<span class="sub">' + esc(row.value) + (row.value === row.suggest ? " (suggested)" : "") + "</span>";
    return '<tr data-row="' + row.id + '" data-state="' + row.status + '" tabindex="0"' +
      (row.id === this.current ? ' class="sel"' : "") + ' aria-label="Open ' + esc(row.name) + ' in the panel">' +
      '<th scope="row">' + esc(row.name) + (row.is_closer && row.why ? '<div class="whyline">' + esc(row.why) + "</div>" : "") +
      "</th>" + row.cells.map(function (cell) { return "<td>" + cell + "</td>"; }).join("") +
      "<td>" + shown + "</td>" + common.statusCell(row.status) + "</tr>";
  };
  proto.renderTable = function () {
    var self = this, rows = this.data.rows, span = this.data.columns.length + 3;
    var closer = rows.filter(function (r) { return r.is_closer; });
    var rule = rows.filter(function (r) { return !r.is_closer; });
    var render = function (r) { return self.rowHtml(r); };
    var body = (closer.length ? '<tr class="group"><td colspan="' + span + '">Needs a closer look · ' + closer.length +
                "</td></tr>" + closer.map(render).join("") : "") +
      (rule.length ? '<tr class="group"><td colspan="' + span + '">Judged by the rule you chose · ' + rule.length +
                "</td></tr>" + rule.map(render).join("") : "");
    var section = this.root.querySelector('.rb-stage[data-step="1"]');
    var hasBulk = this.hasBulk();
    section.querySelector(".rb-content").innerHTML = this.bulkHtml() +
      '<p class="sub">' + (hasBulk ? "Each row shows the suggested judgement. Select a row to change one; the question appears on the right."
        : "Select a row; the question appears on the right. The table only shows the results.") + "</p>" +
      '<table class="rb-grid"><thead><tr><th>Comparison</th>' +
      this.data.columns.map(function (c) { return "<th>" + esc(c) + "</th>"; }).join("") +
      "<th>Judgement</th><th>Status</th></tr></thead><tbody>" + body + "</tbody></table>";
    var accept = section.querySelector(".ds-accept-all");
    if (accept) accept.addEventListener("click", function () { self.acceptAll(accept); });
    var byRow = section.querySelector(".ds-by-row");
    if (byRow) byRow.addEventListener("click", function () {
      var first = self.nextOpen(null);
      if (first) self.select(first, true);
    });
    section.querySelectorAll("tr[data-row]").forEach(function (tr) {
      tr.addEventListener("click", function () { self.select(tr.dataset.row, false); });
      tr.addEventListener("keydown", function (e) {
        if (e.key === "Enter") { e.preventDefault(); self.select(tr.dataset.row, false); }
      });
    });
  };

  // ---------- one click for every row with a suggestion (domains 3-6) ----------
  proto.hasBulk = function () {
    var bulk = this.data.bulk;
    return Boolean(bulk && bulk.is_available && bulk.n_ready > 0);
  };
  proto.bulkHtml = function () {
    var bulk = this.data.bulk;
    if (!bulk || !bulk.is_available) return "";
    var manual = bulk.n_manual > 0 ? '<p class="ds-bulk-note">' + bulk.n_manual +
      (bulk.n_manual === 1 ? " comparison has" : " comparisons have") +
      " no suggestion and needs your judgement. Select it in the table.</p>" : "";
    if (!bulk.n_ready) return manual ? '<div class="ds-bulk">' + manual + "</div>" : "";
    var all = bulk.n_ready === this.data.progress.n;
    var label = "Accept the suggested judgement for " + (all ? "all " : "the remaining ") + bulk.n_ready +
      (bulk.n_ready === 1 ? " comparison" : " comparisons");
    return '<div class="ds-bulk"><button type="button" class="btn btn-primary ds-accept-all">' + esc(label) +
      '</button> <button type="button" class="review-link ds-by-row">Check row by row</button>' + manual + "</div>";
  };
  proto.acceptAll = function (button) {
    if (this.bulkPending) return;
    this.bulkPending = true;
    button.disabled = true;
    this.send("domain_accept_all", { domain: this.data.domain, nonce: Date.now() });
  };

  proto.setOpen = function (isOpen, animate) {
    var section = this.root.querySelector('.rb-stage[data-step="1"]');
    var wasOpen = !section.classList.contains("locked");
    section.classList.toggle("locked", !isOpen);
    section.querySelector("[data-lock]").hidden = isOpen;
    var content = section.querySelector(".rb-content");
    if (isOpen && !wasOpen && animate) {
      common.reveal(content);
      section.scrollIntoView({ behavior: common.isReduced ? "auto" : "smooth", block: "start" });
    } else content.hidden = !isOpen;
  };

  proto.renderRule = function () {
    var rule = this.data.rule;
    if (!rule.has_rule) return;
    var open = this.root.querySelector(".rb-s0-open"), done = this.root.querySelector(".rb-s0-done");
    var showOpen = !rule.is_confirmed || this.editingRule;
    open.hidden = !showOpen;
    done.hidden = showOpen;
    open.querySelector(".rb-s0-confirm").hidden = rule.is_confirmed;
    if (!showOpen) done.querySelector(".rb-s0-summary").textContent = "Rule: " + rule.label + ". ";
  };

  proto.renderNext = function () {
    var button = this.root.querySelector(".rb-next"), hint = this.root.querySelector(".rb-next-hint");
    var p = this.data.progress, next = this.data.next_domain;
    button.textContent = "Next: " + (next ? next.label : "next domain") + " →";
    button.disabled = !p.is_done;
    hint.textContent = p.is_done ? "All rows confirmed." :
      "Confirm every row to continue.";
  };

  proto.nextOpen = function (fromId) {
    var order = this.ordered().map(function (r) { return r.id; });
    var start = order.indexOf(fromId);
    var rotated = order.slice(start + 1).concat(order.slice(0, start + 1));
    for (var i = 0; i < rotated.length; i++) if (!isDone(this.find(rotated[i]).status)) return rotated[i];
    return null;
  };

  proto.select = function (id, isAuto) {
    var row = this.find(id);
    if (!row || !this.isRuleOpen()) return;
    this.current = id;
    if (!this.drafts[id] || isDone(row.status) || row.status === "recheck") this.drafts[id] = this.newDraft(row);
    this.root.querySelectorAll("tr[data-row]").forEach(function (tr) { tr.classList.toggle("sel", tr.dataset.row === id); });
    this.send("domain_select", { domain: this.data.domain, key: row.key, nonce: Date.now() });
    this.renderPanel(selectedChoice);
    if (isAuto) {
      var tr = this.root.querySelector('tr[data-row="' + id + '"]');
      if (tr) tr.scrollIntoView({ behavior: common.isReduced ? "auto" : "smooth", block: "nearest" });
    }
  };
  proto.selectKey = function (key) {
    for (var i = 0; i < this.data.rows.length; i++) {
      if (this.data.rows[i].key === key) return this.select(this.data.rows[i].id, true);
    }
  };

  proto.isVisible = function () { return this.root && this.root.offsetParent !== null; };
  proto.focusEntry = function () {
    if (!this.isVisible()) return;
    if (!this.isRuleOpen()) {
      this.root.querySelector(".rb-s0-confirm").focus({ preventScroll: true });
      return;
    }
    var row = this.current && this.find(this.current);
    if (row) { this.select(row.id, false); return; }
    if (this.data.progress.is_done) { this.root.querySelector(".rb-next").focus({ preventScroll: true }); return; }
    if (this.hasBulk()) {
      var accept = this.root.querySelector(".ds-accept-all");
      if (accept) accept.focus({ preventScroll: true });
      return;
    }
    var next = this.nextOpen(null);
    if (next) this.select(next, true);
  };

  proto.render = function (payload) {
    var isFirst = this.data === null;
    this.data = payload;
    this.root = document.getElementById(payload.id);
    if (!this.root) return;
    if (isFirst) this.bindStatic();
    var confirmedNow = this.data.rule.is_confirmed && this.wasConfirmed === false;
    this.wasConfirmed = this.data.rule.is_confirmed;
    // Switching back to the default rule confirms it without a click, so the
    // editor must close on any change of a confirmed rule, too.
    var ruleChanged = this.prevRuleLabel !== undefined && this.prevRuleLabel !== this.data.rule.label;
    this.prevRuleLabel = this.data.rule.label;
    if (confirmedNow || (this.data.rule.is_confirmed && ruleChanged)) this.editingRule = false;
    this.renderRule();
    this.renderTable();
    this.setOpen(this.isRuleOpen(), this.opened);
    this.opened = true;
    this.renderNext();
    if (!this.isRuleOpen()) {
      this.current = null;
      this.drafts = {};
      this.renderPanel();
      return;
    }
    if (this.current && !this.find(this.current)) this.current = null;
    if (this.wantedKey) { var key = this.wantedKey; this.wantedKey = null; this.selectKey(key); return; }
    if (this.pending) {
      var row = this.find(this.pending);
      if (row && isDone(row.status)) {
        var next = this.nextOpen(this.pending);
        this.pending = null;
        delete this.drafts[row.id];
        if (next) this.select(next, true);
        else { this.current = null; this.renderPanel(); this.root.querySelector(".rb-next").focus(); }
        return;
      }
      if (row) { this.pending = null; delete this.drafts[row.id]; this.select(row.id, false); return; }
    }
    if (this.bulkPending) {
      // The bulk accept came back: go on as after the last row, or to the rows left.
      this.bulkPending = false;
      this.current = null;
      var left = this.nextOpen(null);
      if (left) this.select(left, true);
      else { this.renderPanel(); this.root.querySelector(".rb-next").focus(); }
      return;
    }
    if (confirmedNow && this.isVisible()) {
      this.current = null;
      if (this.hasBulk()) { this.renderPanel(); return; }
      var first = this.nextOpen(null);
      if (first) this.select(first, true); else this.renderPanel();
      return;
    }
    var active = document.activeElement, side = this.side();
    var hadFocus = active === document.body || side.contains(active);
    var selected = this.current && this.find(this.current);
    if (selected && (isDone(selected.status) || selected.status === "recheck")) this.drafts[selected.id] = this.newDraft(selected);
    this.renderPanel(hadFocus && selected && this.isVisible() ? selectedChoice : null);
    if (this.data.progress.is_done && hadFocus && !selected && this.isVisible()) {
      this.root.querySelector(".rb-next").focus({ preventScroll: true });
    }
  };

  proto.bindStatic = function () {
    var self = this, root = this.root;
    var confirmRule = root.querySelector(".rb-s0-confirm");
    if (confirmRule) confirmRule.addEventListener("click", function () {
      self.editingRule = false;
      self.wasConfirmed = false;
      self.send("domain_rule", { domain: self.data.domain, nonce: Date.now() });
    });
    var editRule = root.querySelector(".rb-s0-edit");
    if (editRule) editRule.addEventListener("click", function () {
      self.editingRule = true;
      self.renderRule();
      common.reveal(root.querySelector(".rb-s0-open"));
      root.querySelector(".rb-s0-open input, .rb-s0-open select:not(.selectized)")?.focus();
    });
    root.querySelector(".rb-next").addEventListener("click", function () {
      var next = self.data.next_domain;
      if (next) Shiny.setInputValue(next.input, next.domain, { priority: "event" });
    });
  };

  var instanceFor = function (id) {
    if (!instances[id]) instances[id] = new Instance(id);
    return instances[id];
  };
  $(document).on("shown.bs.tab", function () {
    setTimeout(function () {
      Object.keys(instances).forEach(function (id) {
        var inst = instances[id];
        if (inst.data && inst.isVisible()) inst.focusEntry();
      });
    }, 50);
  });
  var register = function () {
    Shiny.addCustomMessageHandler("domainStaged", function (message) {
      var inst = instanceFor(message.id);
      // A partial message carries only the rows that changed; the rest are kept.
      if (message.is_partial && inst.data) {
        var known = {};
        inst.data.rows.forEach(function (row) { known[row.key] = row; });
        message.rows.forEach(function (row) { known[row.key] = row; });
        message.rows = message.keys.map(function (key) { return known[key]; })
          .filter(function (row) { return row; });
      }
      inst.render(message);
    });
    // The server refused a confirmation: give the Confirm button back.
    Shiny.addCustomMessageHandler("domainStagedReject", function (message) {
      var inst = instanceFor(message.id);
      inst.pending = null;
      inst.bulkPending = false;
      var accept = inst.root && inst.root.querySelector(".ds-accept-all");
      if (accept) accept.disabled = false;
      var side = inst.root && inst.side();
      common.setCalculating(side, false);
      var button = side && side.querySelector(".ds-confirm");
      if (button) button.focus();
    });
    Shiny.addCustomMessageHandler("domainStagedSelect", function (message) {
      var inst = instanceFor(message.id);
      inst.current = null;
      if (inst.data) inst.selectKey(message.key); else inst.wantedKey = message.key;
    });
  };
  if (window.Shiny) register();
  else document.addEventListener("DOMContentLoaded", register);
})();
