function togglePanel(button) {
  const panel = document.getElementById(button.getAttribute("aria-controls"));
  panel.hidden = !panel.hidden;
  button.setAttribute("aria-expanded", String(!panel.hidden));
  window.dispatchEvent(new Event("resize"));
}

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
$(document).on("click", ".judgement button", function() {
  const form = this.closest(".judgement");
  if (this.matches("[aria-pressed]")) {
    form.querySelectorAll("[aria-pressed]").forEach(button => {
      button.setAttribute("aria-pressed", String(button === this));
    });
    validateJudgement(form);
  } else {
    const choice = form.querySelector('[aria-pressed="true"]');
    Shiny.setInputValue(form.dataset.confirm, {
      value: choice.value, reason: form.querySelector("textarea").value
    }, {priority: "event"});
  }
});
