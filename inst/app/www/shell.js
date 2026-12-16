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
