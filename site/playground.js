(() => {
  const desktop = document.getElementById("desktop");
  const layouts = [...desktop.querySelectorAll("[data-layout]")];
  const windows = [...desktop.querySelectorAll(".dock button")].map(b => b.dataset.focus);
  const [master, second] = windows;
  const initial = { layout: layouts[0].dataset.layout, focus: master, stacked: second };
  const key = "rhizome.playground";
  let state = initial;

  // Storage is optional: a blocked or unavailable store must not disable clicks.
  try {
    const saved = JSON.parse(sessionStorage.getItem(key));
    if (saved && layouts.some(b => b.dataset.layout === saved.layout) &&
        windows.includes(saved.focus) && windows.slice(1).includes(saved.stacked)) {
      state = saved;
    }
  } catch {}

  function render({ layout, focus, stacked }) {
    const selected = layouts.find(b => b.dataset.layout === layout);
    for (const button of layouts) {
      button.setAttribute("aria-pressed", button === selected);
    }
    for (const button of desktop.querySelectorAll("[data-focus]")) {
      const name = button.dataset.focus;
      button.setAttribute("aria-pressed", name === focus);
      const tile = button.closest(".tile");
      if (!tile) continue;
      tile.classList.toggle("focused", name === focus);
      tile.hidden = layout === "monocle" ? name !== focus :
        layout === "master-stack" && name !== master && name !== stacked;
    }
    desktop.querySelector(".tiles").className = `tiles ${layout}`;
    desktop.querySelector(".bar strong").textContent = selected.textContent.trim();
    desktop.querySelector(".Editor pre i").textContent = `:${layout}`;
    desktop.querySelector(".Terminal pre i").textContent = layout.toUpperCase();
    desktop.querySelector(".readout i").textContent = `:${layout}`;
    desktop.querySelector(".readout p").textContent = `${selected.dataset.description} Focus: ${focus}.`;
  }

  desktop.addEventListener("click", event => {
    const button = event.target.closest("button");
    if (!button) return;
    const { layout, focus } = button.dataset;
    if (layout) state = { ...state, layout };
    else if (focus) {
      // Focusing the editor leaves the top window of the right-hand stack intact.
      state = { ...state, focus, stacked: focus === master ? state.stacked : focus };
    } else if (button.classList.contains("reset")) state = initial;
    render(state);
    try {
      sessionStorage.setItem(key, JSON.stringify(state));
    } catch {}
  });
  render(state);
})();
