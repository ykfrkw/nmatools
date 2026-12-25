/* Purpose: the parts every staged review screen shares (Reporting bias and the other CINeMA domains):
   status marks, escaping, the 0.4 s reveal and the "?" help.
   Inputs: none. Outputs: window.NmaStaged.
   Depends: robmen.css (.sym, .sr, details.help). Load before robmen.js and domain_staged.js. */
(function () {
  "use strict";
  var DONE = ["ok", "changed"];
  var STATUS = { todo: ["○", "Not confirmed"], ok: ["✓", "Confirmed"], changed: ["✎", "Confirmed with a change"],
                 recheck: ["!", "Check again: an earlier judgement changed"] };
  var isReduced = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  var esc = function (text) {
    return String(text === null || text === undefined ? "" : text).replace(/[&<>"']/g, function (c) {
      return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c];
    });
  };
  // One mapping from a judgement to its colour family (the families are in robmen.css and equal the pastel
  // palette; the same names are in JUDGEMENT_TONES in _review.R, and a test keeps them equal).
  var TONE_OF = { "No concerns": "no", "Some concerns": "some", "Major concerns": "major", "Not assessed": "na",
                  "High": "no", "Moderate": "mod", "Low": "some", "Very low": "major" };
  var toneOf = function (value) { return TONE_OF[value] || "na"; };
  // The coloured badge of a judgement; a suggestion keeps the colour and carries a small marker.
  var badge = function (value, isSuggested) {
    return '<span class="pill ' + toneOf(value) + (isSuggested ? " is-suggested" : "") + '">' + esc(value) +
      (isSuggested ? ' <span class="sug">(suggested)</span>' : "") + "</span>";
  };
  var isDone = function (status) { return DONE.indexOf(status) >= 0; };
  var statusCell = function (status) {
    return '<td class="status"><span class="sym" aria-hidden="true">' + STATUS[status][0] + '</span><span class="sr">' +
      STATUS[status][1] + "</span></td>";
  };
  // Opens a block in 0.4 s; nothing moves when the person asked for reduced motion.
  var reveal = function (element) {
    if (!element) return;
    element.hidden = false;
    if (isReduced || !element.animate) return;
    element.animate([{ height: "0px", opacity: 0 }, { height: element.scrollHeight + "px", opacity: 1 }],
                    { duration: 400, easing: "ease-out" });
  };
  var help = function (key, label, text, isOpen) {
    return '<details class="help" data-help="' + key + '"' + (isOpen ? " open" : "") + ">" +
      '<summary aria-label="About ' + esc(label) + '">?</summary><div class="helpbody"><p>' + esc(text) +
      "</p></div></details>";
  };

  // While the server answers a Confirm, the panel shows "Calculating…" and the
  // row's Confirm and judgement buttons stay off, so a click is never lost silently.
  var setCalculating = function (side, isOn) {
    if (!side) return;
    side.classList.toggle("is-calculating", isOn);
    // Re-enable only what this function turned off, so a Confirm that waits
    // for a reason stays disabled.
    if (isOn) {
      side.querySelectorAll(".bigconfirm:not(:disabled), .judgement-choice button:not(:disabled)")
        .forEach(function (button) { button.disabled = true; button.dataset.calcOff = "1"; });
    } else {
      side.querySelectorAll("[data-calc-off]").forEach(function (button) {
        button.disabled = false; delete button.dataset.calcOff;
      });
    }
    var note = side.querySelector(".calc");
    if (!isOn) { if (note) note.remove(); return; }
    if (note) return;
    var confirm = side.querySelector(".bigconfirm");
    if (!confirm) return;
    note = document.createElement("p");
    note.className = "calc";
    note.setAttribute("role", "status");
    note.textContent = "Calculating…";
    // Before the sticky Confirm so the note is visible wherever the panel is scrolled.
    confirm.insertAdjacentElement("beforebegin", note);
  };

  // Same "?" help, with markup the caller has already escaped (a list of steps).
  var helpHtml = function (key, label, html, isOpen) {
    return '<details class="help" data-help="' + key + '"' + (isOpen ? " open" : "") + ">" +
      '<summary aria-label="About ' + esc(label) + '">?</summary><div class="helpbody">' + html + "</div></details>";
  };

  // A refused or lost Confirm may get no redraw; the busy state must still end.
  var CONFIRM_RETRY_MS = 15000;

  window.NmaStaged = { CONFIRM_RETRY_MS: CONFIRM_RETRY_MS, helpHtml: helpHtml, setCalculating: setCalculating, DONE: DONE, STATUS: STATUS, isReduced: isReduced, esc: esc, isDone: isDone,
                       TONE_OF: TONE_OF, toneOf: toneOf, badge: badge, statusCell: statusCell, reveal: reveal, help: help };
})();
