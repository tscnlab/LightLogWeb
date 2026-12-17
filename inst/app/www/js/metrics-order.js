// R sends the display order for each column, including the two mean options.
// Move intact row groups so the open details and links travel with each person.
(() => {
  const choices = new Map();
  const originals = new WeakMap();
  const directions = {
    original: { icon: "↕", next: "high", hint: "Highest first" },
    high: { icon: "↓", next: "low", hint: "Highest first. Select for lowest first" },
    low: { icon: "↑", next: "original", hint: "Lowest first. Select for original order" }
  };

  function arrange(scope) {
    const choice = choices.get(scope.dataset.mcScope);
    const buttons = Array.from(scope.querySelectorAll(".mc-order"));
    const active = choice && buttons.find(b => b.dataset.card === choice.card);
    if (choice && !active) return;
    const panel = scope.closest(".mv-answers");
    const full = panel.querySelector('input[id$="-complete_means"]')?.checked;
    const days = panel.querySelector('.mc-weight input[value="days"]')?.checked;
    const focused = document.activeElement;
    const status = choice ? active.dataset.number + (choice.direction === "high" ? " · Highest first" : " · Lowest first") :
      "Original order";
    for (const label of scope.querySelectorAll(".mc-order-state"))
      if (label.textContent !== status) label.textContent = status;
    for (const set of scope.querySelectorAll("[data-mc-orders]")) {
      if (!originals.has(set)) {
        const rows = Array.from(set.children).filter(el => el.matches("section, tbody, tr"));
        originals.set(set, { rows, orders: JSON.parse(set.dataset.mcOrders) });
      }
      const { rows, orders } = originals.get(set);
      const complete = full && orders.complete;
      const order = complete ? (days && orders.completeDays || complete) :
        (days && orders.days || orders.groups);
      const sequence = choice && order[choice.card]?.[choice.direction];
      const desired = sequence ? sequence.map(i => rows[i - 1]) : rows;
      // Avoid unnecessary DOM mutations on a filter change or lazy rendering.
      if (desired.some((row, i) => row.nextElementSibling !== (desired[i + 1] || null)))
        set.append(...desired);
    }
    for (const button of buttons) {
      const current = choice?.card === button.dataset.card ? choice.direction : "original";
      const direction = directions[current];
      const th = button.closest("th");
      const name = button.dataset.label;
      const hint = current === "original" ? "Sort by " + name + " · Highest first" :
        name + " · " + direction.hint;
      if (th) {
        if (current === "original") th.removeAttribute("aria-sort");
        else th.setAttribute("aria-sort", current === "high" ? "descending" : "ascending");
      }
      button.dataset.direction = current;
      button.title = hint;
      button.setAttribute("aria-label", hint);
      button.querySelector(".mc-direction").textContent = direction.icon;
    }
    if (focused && focused !== document.activeElement && scope.contains(focused))
      focused.focus({ preventScroll: true });
  }

  // A browser can consider a partly visible link in view, even when
  // the sticky person column hides its first characters. Reveal the
  // entire result column as the user tabs across the headings.
  document.addEventListener("focusin", event => {
    const cell = event.target.closest(".mc-flat thead th");
    if (!cell || !event.target.matches(":focus-visible")) return;
    const box = cell.closest(".mc-flat-scroll");
    const start = cell.parentElement.firstElementChild.getBoundingClientRect().right;
    const end = box.getBoundingClientRect().left + box.clientWidth;
    const { left, right } = cell.getBoundingClientRect();
    const delta = left < start - 1 ? left - start : right > end + 1 ? right - end : 0;
    if (delta) box.scrollBy({left: delta, behavior: "instant"});
  });

  document.addEventListener("click", event => {
    const button = event.target.closest(".mc-order");
    if (!button) return;
    const scope = button.closest(".mc-order-scope");
    const key = scope.dataset.mcScope;
    const direction = directions[button.dataset.direction || "original"].next;
    if (direction === "original") choices.delete(key);
    else choices.set(key, { card: button.dataset.card, direction });
    arrange(scope);
  });

  document.addEventListener("change", event => {
    if (event.target.matches('.mc-weight input, input[id$="-complete_means"]'))
      event.target.closest(".mv-answers")?.querySelectorAll(".mc-order-scope").forEach(arrange);
  });

  // Shiny can defer participant and date tables until their parent is opened.
  const observer = new MutationObserver(records => {
    if (!choices.size) return;
    const pending = new Set();
    for (const record of records) {
      if (!record.target.matches?.(".shiny-html-output")) continue;
      const outer = record.target.closest(".mc-order-scope");
      if (outer) pending.add(outer);
      else if (record.target.id.endsWith("-comparison"))
        record.target.querySelectorAll(".mc-order-scope").forEach(scope => pending.add(scope));
    }
    for (const scope of pending)
      if (scope.isConnected && choices.has(scope.dataset.mcScope)) arrange(scope);
  });
  observer.observe(document.documentElement, { childList: true, subtree: true });
})();
