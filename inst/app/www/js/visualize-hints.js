// The checkbox and radio labels already include their descriptions for
// screen readers. Only one visual hint may be active, even if a keyboard
// user leaves the pointer resting on an earlier control.
(() => {
  let active;
  function clear() {
    active?.classList.remove("vis-show-hint");
    active = null;
  }
  function show(label) {
    clear();
    const symbol = label.querySelector(".vis-symbol");
    const hint = symbol?.querySelector(".vis-symbol-tip");
    if (!hint) return;
    const rect = symbol.getBoundingClientRect();
    const width = hint.offsetWidth;
    const left = Math.max(10, Math.min(rect.left + (rect.width - width) / 2,
      document.documentElement.clientWidth - width - 10));
    hint.style.setProperty("--hint-left", (left - rect.left) + "px");
    hint.classList.toggle("vis-below", rect.top < hint.offsetHeight + 10);
    hint.classList.add("vis-show-hint");
    active = hint;
  }
  const owner = el => el?.closest?.(".vis-symbol-group label");
  document.addEventListener("pointerover", event => {
    const label = owner(event.target);
    if (label && label !== owner(event.relatedTarget)) show(label);
  });
  document.addEventListener("pointerout", event => {
    const label = owner(event.target);
    if (active && label?.contains(active) && label !== owner(event.relatedTarget)) clear();
  });
  document.addEventListener("focusin", event => {
    const label = owner(event.target);
    if (label) show(label);
    else clear();
  });
  document.addEventListener("focusout", clear);
  document.addEventListener("keydown", event => { if (event.key === "Escape") clear(); });
  window.addEventListener("resize", clear);
})();
