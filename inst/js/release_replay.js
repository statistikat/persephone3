(() => {
  const panel = document.currentScript.parentElement;
  const picker = panel.querySelector("select");
  const viewport = panel.querySelector(".replay-chart-scroll");
  const buttons = new Map(Array.from(viewport.querySelectorAll("button"),
    button => [button.dataset.period, button]));
  const readouts = panel.querySelectorAll("[data-readout]");
  const badge = panel.querySelector(".replay-chart-badge");
  let selected = buttons.get(picker.value);

  function centerSelection() {
    viewport.scrollLeft = selected.parentElement.offsetLeft - (viewport.clientWidth - selected.offsetWidth) / 2;
  }

  function selectPeriod(button, center) {
    selected.setAttribute("aria-pressed", "false");
    selected = button;
    selected.setAttribute("aria-pressed", "true");
    picker.value = selected.dataset.period;
    readouts.forEach(readout => {
      readout.textContent = selected.dataset[readout.dataset.readout];
    });
    badge.hidden = selected.dataset.reversed !== "true";
    if (center) centerSelection();
  }

  viewport.addEventListener("click", event => {
    const button = event.target.closest(".replay-chart-period");
    if (button) selectPeriod(button, false);
  });
  picker.addEventListener("change", () => selectPeriod(buttons.get(picker.value), true));
  new ResizeObserver(centerSelection).observe(viewport);
})();
