/* Purpose: the rule step of Within-study bias and Indirectness: the rule is confirmed once in the right panel
   before any row opens; afterwards the table area keeps a one-line "Rule: ... Change" reminder.
   Inputs: the rule part of one "domainStaged" message (has_rule, is_confirmed, label).
   Outputs: Shiny event <ns>domain_rule; methods renderRule, bindRule, focusRule on DomainInstance.
   Depends: staged_common.js, domain_staged_panel.js, _domain_staged_ui.R markup. Load before domain_staged.js. */
(function () {
  "use strict";
  var common = window.NmaStaged;
  var proto = common.DomainInstance.prototype;

  // The reminder line is shown while a rule is confirmed; the panel shows the step otherwise.
  proto.renderRule = function () {
    var rule = this.data.rule;
    if (!rule.has_rule) return;
    var line = this.root.querySelector(".ds-rule-line");
    line.hidden = !rule.is_confirmed;
    line.querySelector(".ds-rule-summary").textContent = "Rule: " + rule.label;
    var confirm = this.side().querySelector(".ds-rule-confirm");
    if (confirm) confirm.textContent = rule.is_confirmed ? "Keep this rule" : "Confirm rule";
  };

  proto.focusRule = function () {
    var side = this.side();
    var target = side.querySelector(".ds-rule input:checked") || side.querySelector(".ds-rule-confirm");
    if (target) target.focus({ preventScroll: true });
  };

  proto.confirmRule = function () {
    var wasConfirmed = this.data.rule.is_confirmed;
    this.editingRule = false;
    if (wasConfirmed) { this.renderRule(); this.renderPanel(); return; }
    this.wasConfirmed = false;
    this.send("domain_rule", { domain: this.data.domain, nonce: Date.now() });
  };

  proto.bindRule = function () {
    var self = this, side = this.side();
    var confirm = side.querySelector(".ds-rule-confirm");
    if (!confirm) return;
    confirm.addEventListener("click", function () { self.confirmRule(); });
    // Enter on an option confirms; the radio group has no other use for it.
    side.querySelector(".ds-rule").addEventListener("keydown", function (e) {
      if (e.key !== "Enter" || e.isComposing || e.target.closest("button")) return;
      e.preventDefault();
      self.confirmRule();
    });
    this.root.querySelector(".ds-rule-change").addEventListener("click", function () {
      self.editingRule = true;
      self.renderPanel();
      self.focusRule();
    });
  };
})();
