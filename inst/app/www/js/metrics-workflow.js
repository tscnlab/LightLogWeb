// Category disclosures and navigation belong to the current workspace.
// A new card changes the shelf's links, but leaves its trigger in place.
(() => {
  function showCategory(button, open) {
    const group = button.closest(".mc-families");
    for (const other of group.querySelectorAll(".mc-family"))
      other.setAttribute("aria-expanded", String(open && other === button));
  }

  document.addEventListener("click", event => {
    const button = event.target.closest(".mc-family");
    if (button) {
      const open = button.getAttribute("aria-expanded") !== "true";
      showCategory(button, open);
      if (open && event.detail === 0)
        document.getElementById(button.getAttribute("aria-controls"))?.querySelector("a")?.focus();
    }
  });

  document.addEventListener("keydown", event => {
    if (event.key !== "Escape") return;
    const trigger = event.target.closest(".mc-library")?.querySelector('.mc-family[aria-expanded="true"]');
    if (!trigger) return;
    showCategory(trigger, false);
    trigger.focus();
  });

  // Enter followed immediately by Tab can precede both the modal closing
  // and the server inserting the card. Only defer that specific Tab.
  let pending;
  function cancel() {
    if (!pending) return;
    pending.observer?.disconnect();
    clearTimeout(pending.timer);
    pending = null;
  }
  function enterCard() {
    if (!pending) return;
    const { slot, next } = pending;
    const card = slot.querySelector(".mc-active");
    if (!card || document.querySelector(".modal.show")) return;
    const target = next ? card.querySelector('.mc-row input[type="number"], .mc-roles select, summary') : slot;
    cancel();
    if (target?.getClientRects().length) {
      target.focus({preventScroll: true});
      card.scrollIntoView({block: "nearest", behavior: "instant"});
    }
  }
  document.addEventListener("pointerdown", cancel, true);
  document.addEventListener("click", event => {
    const link = event.target.closest(".mc-tile, .mc-pick");
    if (!link || event.detail !== 0) return;
    const slot = document.getElementById(link.hash.slice(1));
    if (!slot) return;
    cancel();
    pending = {slot, timer: setTimeout(cancel, 4000), observer: new MutationObserver(enterCard)};
    pending.observer.observe(slot, {childList: true});
    requestAnimationFrame(enterCard);
  }, true);
  document.addEventListener("hidden.bs.modal", enterCard);
  document.addEventListener("keydown", event => {
    if (!pending) return;
    if (event.key !== "Tab" || event.shiftKey || pending.next) return cancel();
    event.preventDefault();
    pending.next = true;
    enterCard();
  }, true);

  // Shiny replaces the event sections when their period or cards change.
  // Keep the user's disclosures with the original cards in this workspace.
  function rememberTimeline(timeline) {
    const expanded = new Set();
    timeline.addEventListener("toggle", ({target}) => {
      const key = target.dataset.mtFold;
      if (!key) return;
      if (target.open) expanded.add(key);
      else expanded.delete(key);
    }, true);
    const changes = new MutationObserver(records => {
      for (const {addedNodes} of records) {
        for (const node of addedNodes) {
          if (node.nodeType !== Node.ELEMENT_NODE) continue;
          if (expanded.has(node.dataset.mtFold)) node.open = true;
          for (const detail of node.querySelectorAll("details[data-mt-fold]"))
            if (expanded.has(detail.dataset.mtFold)) detail.open = true;
        }
      }
    });
    for (const output of timeline.querySelectorAll('[id$="-intervals"], [id$="-code"], [id$="-head"]'))
      changes.observe(output, {childList: true});
  }

  // The shorter column follows the longer one. When either column is
  // taller than the viewport, let the page reveal its last row first.
  const columns = new ResizeObserver(entries => {
    for (const entry of entries) {
      const el = entry.target;
      const height = Math.ceil(el.getBoundingClientRect().height);
      if (!height) continue;
      if (el.matches(".mc-command"))
        el.parentElement.style.setProperty("--mc-action-height", height + "px");
      else el.style.setProperty("--mc-height", height + "px");
    }
  });
  // A browser can consider an input visible while it is behind Calculate.
  // Account for both the sticky column and its independently sticky header.
  document.addEventListener("focusin", ({target}) => {
    const column = target.closest(".mc-left");
    if (!column || target.closest(".mc-command")) return;
    requestAnimationFrame(() => {
      if (target !== document.activeElement || !target.matches(":focus-visible")) return;
      const command = column.querySelector(".mc-command");
      const field = target.closest(".mc-shared .shiny-input-container, .llw-measure-field") || target;
      const top = field.getBoundingClientRect().top;
      const edge = Math.max(command.getBoundingClientRect().bottom,
        document.getElementById("llw-session")?.getBoundingClientRect().bottom || 0);
      if (top >= edge + 2) return;
      const stuck = Math.max(0, column.getBoundingClientRect().top - column.parentElement.getBoundingClientRect().top);
      window.scrollBy({top: top - edge - stuck - 8, behavior: "instant"});
    });
  });
  document.addEventListener("DOMContentLoaded", () => {
    Shiny.addCustomMessageHandler("llw-metric-numbers", cards => {
      for (const {target, number} of cards) {
        const card = document.getElementById(target);
        if (!card) continue;
        for (const label of card.querySelectorAll(".mc-number")) label.textContent = number;
        card.querySelector(".mc-remove a").title = "Remove " + number;
      }
    });
    const workspaces = document.querySelector(".mc-main [id$='-workspaces']");
    if (!workspaces) return;
    function observe(panel, added) {
      if (added) panel.querySelectorAll?.(".mt-work").forEach(rememberTimeline);
      for (const el of panel.querySelectorAll?.(".mc-left, .mc-command, .mv-answers") || [])
        if (added) columns.observe(el);
        else columns.unobserve(el);
    }
    observe(workspaces, true);
    new MutationObserver(records => {
      for (const record of records) {
        for (const panel of record.addedNodes) observe(panel, true);
        for (const panel of record.removedNodes) observe(panel, false);
      }
    }).observe(workspaces, {childList:true});
  });
})();
