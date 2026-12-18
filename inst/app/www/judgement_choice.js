/* Purpose: Bind segmented judgement buttons to Shiny and support keyboard selection.
   Inputs: judgement_choice markup and server value messages.
   Outputs: one value per group and a bubbling change event.
   Depends: Shiny and jQuery. */
(function () {
  "use strict";
  const selector = ".judgement-choice";
  const buttons = group => Array.from(group.querySelectorAll('[role="radio"]'));
  // quiet: redraws set the shown value without telling the server again.
  function select(group, value, focus = false, quiet = false) {
    const options = buttons(group);
    const active = options.find(button => button.value === value);
    if (!active && value != null) return;
    options.forEach(button => {
      button.setAttribute("aria-checked", String(button === active));
      button.tabIndex = button === (active || options[0]) ? 0 : -1;
    });
    if (focus && active) active.focus();
    if (!quiet) group.dispatchEvent(new Event("change", { bubbles: true }));
  }

  const binding = new Shiny.InputBinding();
  Object.assign(binding, {
    find(scope) { return $(scope).find(selector); },
    getValue(group) { return group.querySelector('[aria-checked="true"]')?.value ?? null; },
    setValue: select,
    receiveMessage(group, message) { select(group, message.value); },
    subscribe(group, callback) {
      $(group).on("change.judgement", () => callback(false))
        .on("click.judgement", "button", function () { select(group, this.value, true); });
    },
    unsubscribe(group) { $(group).off(".judgement"); }
  });
  Shiny.inputBindings.register(binding, "nmatools.judgement");

  document.addEventListener("keydown", event => {
    if (event.defaultPrevented || event.isComposing || event.altKey || event.ctrlKey ||
        event.metaKey || event.shiftKey || event.target.isContentEditable ||
        event.target.closest("input, textarea, select, [role=textbox]")) return;
    const focused = event.target.closest(selector);
    const number = /^[1-9]$/.test(event.key);
    // A digit outside a group may only pick when the area holds one group;
    // otherwise it would silently change the first question.
    const areaGroups = number ? event.target.closest("[data-judgement-area]")?.querySelectorAll(selector) : null;
    const group = focused || (areaGroups && areaGroups.length === 1 ? areaGroups[0] : null);
    if (!group || !group.getClientRects().length || group.closest(".is-calculating")) return;
    const options = buttons(group);
    let index = options.indexOf(event.target);
    if (number) index = Number(event.key) - 1;
    else if (["ArrowRight", "ArrowDown"].includes(event.key)) index = (index + 1) % options.length;
    else if (["ArrowLeft", "ArrowUp"].includes(event.key)) index = (index + options.length - 1) % options.length;
    else return;
    if (!options[index]) return;
    event.preventDefault();
    select(group, options[index].value, true);
  });
  window.NmaJudgement = { select };
})();
