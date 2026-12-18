// The shell manages progress indicators, panels and keyboard navigation in review.
$(function() {
  const pill = document.createElement("div");
  pill.className = "nma-busy-pill";
  pill.setAttribute("role", "status");
  document.body.appendChild(pill);

  // The analysis runs as a chain of flushes, so Shiny reports idle for a few
  // milliseconds between steps. Showing waits SHOW_DELAY of continuous work;
  // hiding waits HIDE_GRACE, and a new busy inside the grace keeps the display.
  const SHOW_DELAY = 300;
  const HIDE_GRACE = 250;
  let showTimer = null;
  let hideTimer = null;
  let isShown = false;
  let runButton;
  $(document).on("click", ".run-row .btn-primary", function() {
    runButton = this;
  });

  function show() {
    showTimer = null;
    if (hideTimer) return; // Shiny went idle meanwhile; nothing to show
    isShown = true;
    document.documentElement.classList.add("nma-busy");
    pill.textContent = "Calculating…";
    runButton?.setAttribute("aria-busy", "true");
  }

  function hide() {
    window.clearTimeout(showTimer);
    showTimer = null;
    hideTimer = null;
    isShown = false;
    document.documentElement.classList.remove("nma-busy");
    pill.textContent = "";
    runButton?.removeAttribute("aria-busy");
    runButton = null;
  }

  function busy() {
    window.clearTimeout(hideTimer);
    hideTimer = null;
    if (isShown || showTimer) return;
    showTimer = window.setTimeout(show, SHOW_DELAY);
  }

  $(document).on("shiny:busy", busy);
  $(document).on("shiny:idle", function() {
    window.clearTimeout(hideTimer);
    hideTimer = window.setTimeout(hide, HIDE_GRACE);
  });
  $(document).on("shiny:disconnected", hide);
  if (document.documentElement.classList.contains("shiny-busy")) busy();
});

let drawerOpener = null;

function setDrawer(open, opener) {
  const drawer = document.getElementById("drawer");
  if (drawer.hidden !== open) return;
  drawer.hidden = !open;
  document.getElementById("advanced").setAttribute("aria-expanded", String(open));
  window.dispatchEvent(new Event("resize"));
  if (open) {
    drawerOpener = opener || document.getElementById("advanced");
    drawer.querySelector("input, select, button")?.focus({preventScroll: true});
  } else {
    // Focus goes back to whatever opened the drawer.
    (drawerOpener || document.getElementById("advanced")).focus();
    drawerOpener = null;
  }
}

function openDrawer(opener) { setDrawer(true, opener); }
function closeDrawer() { setDrawer(false); }
function togglePanel(button) {
  setDrawer(document.getElementById("drawer").hidden, button);
}

// A click anywhere outside the drawer, or Esc, closes it.
document.addEventListener("click", function(event) {
  const drawer = document.getElementById("drawer");
  if (!drawer || drawer.hidden || !document.contains(event.target)) return;
  if (event.target.closest("#drawer, [data-opens-drawer], .selectize-dropdown, .modal")) return;
  setDrawer(false);
});
document.addEventListener("keydown", function(event) {
  const drawer = document.getElementById("drawer");
  if (event.key !== "Escape" || !drawer || drawer.hidden) return;
  if (event.target.closest?.(".selectize-control.dropdown-active")) return;
  event.preventDefault();
  setDrawer(false);
});

Shiny.addCustomMessageHandler("analysisStep", function(step) {
  const overlay = document.getElementById("running");
  overlay.hidden = !step;
  overlay.querySelectorAll("li").forEach((item, i) => {
    item.className = i + 1 < step ? "done" : i + 1 === step ? "active" : "";
    item.setAttribute("aria-current", i + 1 === step ? "step" : "false");
  });
});

function validateJudgement(form) {
  const selected = form.querySelector('[aria-pressed="true"]');
  const required = selected && selected.value !== form.dataset.auto;
  const reason = form.querySelector("textarea");
  reason.required = !!required;
  form.querySelector("label span").hidden = !required;
  const missing = required && !reason.value.trim();
  form.querySelector('[role="alert"]').hidden = !missing;
  form.querySelector(".apply-rating").disabled = !selected || missing;
}

$(document).on("input", ".judgement textarea", function() {
  validateJudgement(this.closest(".judgement"));
});

function sendReview(id, value) {
  Shiny.setInputValue(id, value, {priority: "event"});
}

Shiny.addCustomMessageHandler("reviewSaved", function(message) {
  const review = document.getElementById(message.id);
  const notice = review.querySelector(".review-notice");
  clearTimeout(notice.timer);
  notice.hidden = !message.token;
  notice.timer = setTimeout(() => { notice.hidden = true; }, 5000);
  notice.querySelector("button").onclick = () => {
    notice.hidden = true;
    sendReview(review.dataset.undo, message.token);
  };
});

function signalSelector(target) {
  return `.signal[data-row="${target.row}"][data-domain="${target.domain}"]`;
}

function findSignals(review, target) {
  return review.querySelectorAll(signalSelector(target));
}

// The same cell can sit in the table and in a domain overview; prefer the visible one.
function findSignal(review, target) {
  return review.querySelector(`.tab-pane.active ${signalSelector(target)}`) ||
    review.querySelector(signalSelector(target));
}

// Remember which screen a cell was opened from, so Confirm can return there.
$(document).on("click", ".review .signal, .review-queue button", function() {
  const review = this.closest(".review");
  review.dataset.origin = this.matches(".signal")
    ? this.closest(".tab-pane").dataset.value : "table";
});

$(document).on("click", ".judgement button", function() {
  const form = this.closest(".judgement");
  if (this.matches("[aria-pressed]")) {
    form.querySelectorAll("[aria-pressed]").forEach(button => {
      button.setAttribute("aria-pressed", String(button === this));
    });
    validateJudgement(form);
    return;
  }

  const review = form.closest(".review");
  const reset = this.matches(".reset-rating");
  const choice = reset ? this : form.querySelector('[aria-pressed="true"]');
  const value = reset || !choice ? form.dataset.auto : choice.value;
  findSignals(review, form.dataset).forEach(signal => {
    signal.textContent = value;
    if (choice) signal.style.cssText = choice.dataset.style;
    if (value !== form.dataset.auto) {
      const mark = document.createElement("span");
      mark.className = "changed";
      mark.textContent = "✎";
      signal.append(mark);
    }
  });
  const origin = review.dataset.origin || "table";
  review.querySelector(`.nav a[data-value="${origin}"]`).click();
  sendReview(form.dataset.confirm, {
    row: Number(form.dataset.row), domain: Number(form.dataset.domain),
    value, reason: reset ? "" : form.querySelector("textarea").value
  });
});

// The overview renders after its tab opens, so retry until the target is visible.
Shiny.addCustomMessageHandler("focusField", function(message) {
  let tries = 0;
  const attempt = () => {
    const field = document.getElementById(message.id);
    if (!field || field.offsetParent === null) {
      if (++tries < 30) setTimeout(attempt, 100);
      return;
    }
    field.scrollIntoView({block: "center"});
    const control = (message.focus && document.getElementById(message.focus)) ||
      (field.matches("input, select, textarea, button") ? field :
       field.querySelector("input, select, textarea, button"));
    control?.focus({preventScroll: true});
    // A screen with its own entry point (the staged ROB-MEN screen) can move focus on.
    field.dispatchEvent(new CustomEvent("fieldfocus", {bubbles: true}));
  };
  attempt();
});

$(document).on("click", ".overview-table tbody tr", function(event) {
  if (event.target.closest("button, input, select, a")) return;
  this.querySelector(".signal")?.click();
});

$(document).on("click", ".review [data-back]", function() {
  sendReview(this.dataset.back, true);
});
$(document).on("change", ".review-filters select", function() {
  sendReview(this.dataset.filter, this.value);
});
$(document).on("click", ".review-filters button", function() {
  sendReview(this.parentElement.querySelector("select").dataset.filter, "All");
});
$(document).on("click", ".signals [data-sort]", function() {
  sendReview(this.dataset.sort, true);
});
$(document).on("click", ".shortcut-help", function() {
  this.closest(".review").querySelector("dialog").showModal();
});

function focusSignal(signal) {
  if (!signal) return;
  signal.focus({preventScroll: true});
  signal.scrollIntoView({block: "nearest", inline: "nearest"});
}

$(document).on("shown.bs.tab", ".review .nav a", function() {
  const review = this.closest(".review");
  const form = review.querySelector(".judgement");
  if (this.dataset.value === "detail") {
    review.querySelector(".review-strip [aria-current]")?.focus();
  } else if (form) {
    focusSignal(findSignal(review, form.dataset));
  }
});

// Shiny replaces the entire table on save, filter or sort.
$(document).on("shiny:value", ".review .shiny-html-output", function(event) {
  if (event.target !== this) return;
  const scroll = this.querySelector(".signal-scroll");
  const focused = document.activeElement;
  if (!scroll && !this.querySelector(".judgement")) return;
  const ownsFocus = this.contains(focused);
  const left = scroll?.scrollLeft;
  const top = scroll?.scrollTop;
  requestAnimationFrame(() => {
    const next = this.querySelector(".signal-scroll");
    if (scroll && next) next.scrollTo(left, top);
    if (!ownsFocus || document.activeElement !== document.body) return;
    if (focused.matches(".signal")) {
      focusSignal(findSignal(this, focused.dataset) || this.querySelector(".signal"));
    } else if (focused.matches("[data-sort]")) {
      this.querySelector("[data-sort]")?.focus();
    } else if (focused.closest(".review-filters")) {
      this.querySelector(".review-filters select")?.focus();
    } else if (!scroll) {
      this.querySelector(".review-strip [aria-current]")?.focus();
    }
  });
});

$(document).on("keydown", function(event) {
  const review = $(".review:visible")[0];
  if (!review || event.isComposing || event.originalEvent?.isComposing ||
      $(".modal:visible, #drawer:visible, #running:visible, dialog[open]").length) return;
  const target = event.target;
  const key = event.key;
  const form = $(review).find(".judgement:visible")[0];
  const modified = event.ctrlKey || event.metaKey;
  if (event.altKey) return;
  if (form && key === "Enter" && modified && target.matches("textarea")) {
    event.preventDefault();
    form.querySelector(".apply-rating").click();
    return;
  }
  if (modified) return;
  if (form && key === "Escape") {
    event.preventDefault();
    review.querySelector("[data-back]").click();
    return;
  }
  if (target.matches("textarea, input, select, [contenteditable]")) return;
  if (key === "?") {
    event.preventDefault();
    review.querySelector(".shortcut-help").click();
    return;
  }
  if (target !== document.body && !review.contains(target)) return;
  if (target.closest(".review-link, .signals thead, .review-filters, a")) return;
  if (form && /^[1-4]$/.test(key)) {
    event.preventDefault();
    form.querySelectorAll(".choices button")[Number(key) - 1]?.click();
    return;
  }
  if (form && key === "Enter") {
    event.preventDefault();
    form.querySelector(".apply-rating").click();
    return;
  }
  const signal = form ? findSignal(review, form.dataset) : target.closest(".signal");
  if (!signal) {
    if (!form && key.startsWith("Arrow") && $(review).find(".signals:visible").length) {
      event.preventDefault();
      focusSignal($(review).find(".signal:visible")[0]);
    }
    return;
  }
  const cell = signal.closest("td");
  const row = cell.parentElement;
  const adjacent = {
    ArrowLeft: cell.previousElementSibling,
    ArrowRight: cell.nextElementSibling,
    ArrowUp: row.previousElementSibling?.cells[cell.cellIndex],
    ArrowDown: row.nextElementSibling?.cells[cell.cellIndex]
  };
  if (!Object.hasOwn(adjacent, key)) return;
  event.preventDefault();
  const next = adjacent[key]?.querySelector(".signal");
  if (form) next?.click();
  else focusSignal(next);
});

// The rotation slider follows the pointer: the figure is redrawn about every 60 ms while
// dragging. With "reduce motion" the redraw waits for the pause, so nothing flickers.
// Patched at load: Shiny reads the policy when it binds the slider.
(function() {
  const binding = Shiny.inputBindings.bindingNames["shiny.sliderInput"]?.binding;
  if (!binding) return;
  const original = binding.getRatePolicy.bind(binding);
  binding.getRatePolicy = function(el) {
    if (!el.id.endsWith("netgraph_rotate")) return original(el);
    const reduce = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
    return {policy: reduce ? "debounce" : "throttle", delay: reduce ? 250 : 60};
  };
})();
