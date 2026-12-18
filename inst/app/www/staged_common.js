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
    side.querySelectorAll(".bigconfirm, .judgement-choice button").forEach(function (button) {
      button.disabled = isOn;
    });
    var note = side.querySelector(".calc");
    if (!isOn) { if (note) note.remove(); return; }
    if (note) return;
    var confirm = side.querySelector(".bigconfirm");
    if (!confirm) return;
    note = document.createElement("p");
    note.className = "calc";
    note.setAttribute("role", "status");
    note.textContent = "Calculating…";
    confirm.insertAdjacentElement("afterend", note);
  };

  // Same "?" help, with markup the caller has already escaped (a list of steps).
  var helpHtml = function (key, label, html, isOpen) {
    return '<details class="help" data-help="' + key + '"' + (isOpen ? " open" : "") + ">" +
      '<summary aria-label="About ' + esc(label) + '">?</summary><div class="helpbody">' + html + "</div></details>";
  };

  window.NmaStaged = { helpHtml: helpHtml, setCalculating: setCalculating, DONE: DONE, STATUS: STATUS, isReduced: isReduced, esc: esc, isDone: isDone,
                       statusCell: statusCell, reveal: reveal, help: help };
})();
