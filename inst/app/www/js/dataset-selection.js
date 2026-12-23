// Keep the status controls mounted. No measurements or analysis are held here.
(() => {
  const sources = new Set(["datasets-dataset_select", "visualize-source", "summary-source", "metrics-source"]);
  const byId = id => document.getElementById(id);
  const el = key => byId("llw-" + key);
  const text = (node, value) => { if (node && node.textContent !== value) node.textContent = value; };
  const button = (key, value, tone = "") => {
    const node = el(key);
    text(node.querySelector("span:last-child"), value);
    node.dataset.tone = tone;
  };
  let record, destination, pending, sequence = 0, acknowledged = false;
  let delivery, settle, busyDelay, busy = false, change = false, active = [], history = [];
  let blocked = false, trigger = "", action = "";
  const phase = {queued: "Queued", running: "Running", finalizing: "Finishing", complete: "Finished",
    stale: "Outdated", cancelled: "Cancelled", error: "Failed", warning: "Check warnings"};
  const detail = (key, value) => text(el("detail-" + key).querySelector(".llw-detail-text"), value);

  // A local progress callout can span two server flushes. Keep it visible
  // in the session bar without reporting a second worker or history entry.
  function pendingView() {
    if (document.querySelector("#append-preview_status .llw-status--action")?.getClientRects().length)
      return "Updating Append";
    if (document.querySelector("#summary-notice .llw-status--action")?.getClientRects().length)
      return "Updating Summary";
    return "";
  }

  function activity() {
    const work = active[0];
    const current = work ? phase[work.state] + " · " + work.operation +
      (active.length > 1 ? " +" + (active.length - 1) : "") : "";
    const idle = history[0]?.state === "error" ? "Idle · Review error" : "Idle";
    const view = pendingView() || (busy ? action || "Updating view" : "");
    const label = blocked ? action || "Opening dataset" : current || view || idle;
    button("activity", label, work || view || blocked ? "busy" : history[0]?.state === "error" ? "review" : "");
    const lines = items => items.map(e => [phase[e.state], e.operation, e.source,
      e.started].filter(Boolean).join(" · ") + (e.note ? "\n" + e.note : "")).join("\n\n");
    detail("activity", (blocked ? "Opening " + (pending?.name || destination?.name || "dataset") + "\n" : "") +
      (work ? lines(active) : view || "No running calculations.") +
      (history.length ? "\n\nRecent work · server start times\n" + lines(history) : ""));
    text(el("live"), (blocked ? "Opening " + (pending?.name || destination?.name || "dataset") :
      record?.name || "") + " · " + label);
  }

  function paint() {
    const name = pending?.name || destination?.name || record?.name || "Session";
    if (blocked) {
      button("library", name);
      button("size", "Checking size");
      button("quality", "Checking coverage");
      text(el("curtain").lastElementChild, (action || "Opening " + name) + "…");
    } else if (record) {
      const who = record.people ? " · " + record.people + (record.people === 1 ? " person" : " people") : "";
      button("library", record.name + who + (record.id ? " · r" + record.revision : ""));
      el("library").title = [record.name, record.zone, "Show session datasets"].filter(Boolean).join(" · ");
      button("size", record.rows ? record.rows + " / " + record.limit : "No size", record.over ? "review" : "");
      button("quality", record.quality ? "Dashboard · " + record.quality.label : "Not checked", record.quality?.review ? "review" : "");
      el("quality").title = record.quality ? "Dashboard · " + record.quality.label + " · Review coverage" : "No coverage";
      el("size").title = record.rows ? record.rows + (record.over ? " · Above the full plot limit" : " · View limits") : "No size";
      detail("size", record.size || "No recording selected.");
      detail("quality", record.quality?.detail || "Open a recording to see coverage.");
    }
    for (const id of ["size", "quality"]) {
      el(id).disabled = blocked || !record?.rows;
      if (el(id).disabled) el("detail-" + id).hidePopover?.();
    }
    activity();
  }

  function shield(on) {
    if (on === blocked) return;
    blocked = on;
    document.documentElement.classList.toggle("llw-opening", on);
    el("curtain").hidden = !on;
    const tabs = byId("llw-main-content")?.nextElementSibling;
    if (tabs) tabs.inert = on;
    document.querySelectorAll(".llw-dataset-sidebar .d-grid,#datasets-selected_summary").forEach(n => n.inert = on);
    if (on) el("library").title = "Show session datasets";
  }

  // The pending choice is shared by the library and all three tab pickers.
  // Native property assignments do not send another change event. In particular,
  // the old radio must be selectable again before the server has responded.
  function reflectChoice(id) {
    if (!id) return;
    for (const key of sources) {
      const field = byId(key);
      if (field?.tagName === "SELECT") {
        if (field.value !== id && Array.from(field.options).some(o => o.value === id)) field.value = id;
      } else if (field) {
        const radio = Array.from(field.querySelectorAll("input[type=radio]")).find(n => n.value === id);
        if (radio) radio.checked = true;
      }
    }
  }

  // Wait for the acknowledged selection AND the R snapshot. A late reply
  // cannot reveal an older request, even on an A -> B -> A round trip.
  function release() {
    clearTimeout(settle);
    if (!blocked || change || !record || (pending && (!acknowledged || pending.id !== record.id))) return;
    settle = setTimeout(() => {
      if (change || (pending && (!acknowledged || pending.id !== record.id))) return;
      if (document.documentElement.classList.contains("shiny-busy")) return;
      const focus = trigger;
      trigger = "";
      pending = destination = null;
      reflectChoice(record.id);
      shield(false);
      paint();
      if (focus && document.activeElement === document.body) {
        const node = focus === "datasets-dataset_select" ?
          document.querySelector("#datasets-dataset_select input:checked") : byId(focus);
        node?.focus({preventScroll: true});
      }
    }, 120);
  }

  $(document).on("shiny:inputchanged.llwSelection", event => {
    if (event.binding && sources.has(event.name)) event.preventDefault();
  });
  $(document).on("shiny:updateinput.llwSelection", event => {
    if (pending && sources.has(event.target.id))
      queueMicrotask(() => { if (pending) reflectChoice(pending.id); });
  });
  function requestChoice(field) {
    const name = field.type === "radio" ? field.name : field.id;
    if (!sources.has(name) || !field.value || pending?.id === field.value) return;
    clearTimeout(delivery);
    clearTimeout(settle);
    const label = field.type === "radio" ? field.closest("label") : field.selectedOptions[0];
    pending = {id: field.value, token: ++sequence, name: label?.textContent.trim() || "dataset"};
    acknowledged = false;
    trigger = name;
    reflectChoice(pending.id);
    shield(true);
    paint();
    const choice = pending;
    delivery = setTimeout(() => Shiny.setInputValue("llw_choice",
      {id: choice.id, token: choice.token}, {priority: "event"}), name === "metrics-source" ? 240 : 70);
  }
  document.addEventListener("change", event => requestChoice(event.target), true);
  document.addEventListener("click", event => {
    // A re-render can briefly restore an already checked radio. Honour an
    // explicit return even when the browser emits a click without a change.
    if (pending && event.target.name === "datasets-dataset_select") requestChoice(event.target);
  }, true);
  Shiny.addCustomMessageHandler("llw-split-focus", message => requestAnimationFrame(() => {
    document.getElementById("split-title")?.focus({preventScroll:true});
    window.scrollTo({top:0, behavior:"instant"});
  }));
  Shiny.addCustomMessageHandler("llw-choice-done", message => {
    if (pending?.token !== message.token) return;
    if (!message.ok) pending = null;
    acknowledged = true;
    release();
  });
  Shiny.addCustomMessageHandler("llw-selection-restored", message => {
    if (!pending) reflectChoice(message.id);
  });
  Shiny.addCustomMessageHandler("llw-changing", value => {
    destination = value;
    change = true;
    if (value.refresh && !blocked && !pending && record?.id === value.id) {
      button("activity", "Updating metadata", "busy");
      button("quality", "Checking coverage");
      el("quality").disabled = true;
      el("detail-quality").hidePopover?.();
      return;
    }
    shield(true);
    paint();
  });
  Shiny.addCustomMessageHandler("llw-record", value => {
    if (change && ((value.id ?? null) !== (destination.id ?? null) ||
      (value.revision ?? null) !== (destination.revision ?? null))) return;
    record = value;
    document.documentElement.classList.toggle("llw-no-dashboard", !value.id || !!value.unavailable);
    change = false;
    paint();
    release();
  });
  Shiny.addCustomMessageHandler("llw-activity", value => {
    const entries = value.entries || [];
    active = entries.filter(e => e.active);
    history = entries.filter(e => !e.active);
    activity();
  });
  // Use one bslib sidebar and one set of bound controls at every width.
  // Opening the library must work even while R is occupied.
  function libraryControls(nav, bar) {
    const panel = byId("datasets-library"), launcher = el("library");
    if (!panel || !launcher) return;
    const layout = panel.parentElement, narrow = matchMedia("(max-width: 1440px)");
    const main = layout.querySelector(":scope > .main");
    const shade = document.createElement("div");
    shade.className = "llw-library-shade";
    shade.hidden = true;
    panel.before(shade);
    const close = document.createElement("button");
    close.type = "button";
    close.className = "btn-close";
    close.setAttribute("aria-label", "Close session datasets");
    panel.querySelector(".sidebar-title").append(close);
    panel.setAttribute("aria-label", "Session datasets");
    launcher.setAttribute("aria-controls", panel.id);
    const sidebar = () => window.bslib.Sidebar.getInstance(layout);
    function sync() {
      const open = !layout.classList.contains("sidebar-collapsed");
      const overlay = open && narrow.matches;
      launcher.setAttribute("aria-expanded", String(open));
      shade.hidden = !overlay;
      close.hidden = !narrow.matches;
      if (overlay) {
        panel.setAttribute("role", "dialog");
        panel.setAttribute("aria-modal", "true");
      } else {
        panel.removeAttribute("role");
        panel.removeAttribute("aria-modal");
      }
      for (const item of [nav, bar, main]) if (item) item.inert = overlay;
    }
    let opener = launcher;
    function dismiss() {
      if (shade.hidden) return;
      sidebar().toggle("close", true);
      (opener.getClientRects().length ? opener : launcher).focus({preventScroll:true});
    }
    function openLibrary(event) {
      opener = event.currentTarget;
      sidebar().toggle("open", true);
      const examples = byId("datasets-example_key");
      const target = opener === launcher ?
        panel.querySelector("input[type=radio]:checked") || byId("datasets-load_example") :
        examples?.selectize?.$control_input[0] || examples;
      (target?.closest("[inert]") ? close : target)?.focus({preventScroll:true});
      if (target && document.activeElement === target) target.scrollIntoView({block:"nearest"});
    }
    launcher.addEventListener("click", openLibrary);
    byId("llw-examples")?.addEventListener("click", openLibrary);
    shade.addEventListener("click", dismiss);
    close.addEventListener("click", dismiss);
    panel.addEventListener("keydown", event => {
      if (shade.hidden) return;
      if (event.key === "Escape" && !event.defaultPrevented && !panel.querySelector(".dropdown-active")) {
        event.preventDefault();
        dismiss();
      }
      if (event.key === "Enter" && event.target.type === "radio") dismiss();
      if (event.key !== "Tab") return;
      const targets = [...panel.querySelectorAll("button,input:not([type=radio]),input:checked,select,a[href],[tabindex]")]
        .filter(n => n.tabIndex >= 0 && !n.disabled && !n.closest("[inert]") && n.getClientRects().length);
      const first = targets[0], last = targets.at(-1);
      if (event.target === (event.shiftKey ? first : last)) {
        event.preventDefault();
        (event.shiftKey ? last : first).focus();
      }
    });
    panel.addEventListener("click", event => {
      // Arrow keys may step through several radios before Enter.
      if (event.target.closest("button.action-button")) dismiss();
      if (event.detail > 0 && event.target.closest("#datasets-dataset_select label"))
        setTimeout(dismiss, 0);
    });
    panel.addEventListener("bslib.sidebar", sync);
    narrow.addEventListener("change", () => {
      const restore = narrow.matches && panel.contains(document.activeElement);
      sidebar().toggle(narrow.matches ? "close" : "open", true);
      if (restore) launcher.focus({preventScroll:true});
    });
    sync();
  }
  $(document).on("shiny:busy", () => {
    clearTimeout(settle);
    clearTimeout(busyDelay);
    busyDelay = setTimeout(() => { busy = true; activity(); }, 120);
  }).on("shiny:idle", () => {
    clearTimeout(busyDelay);
    action = "";
    busy = false;
    activity();
    release();
  }).on("shiny:value shiny:error", () => { if (blocked) release(); });
  const commands = {"append-apply":"Creating dataset", "prepare-apply":"Applying recipe",
    "datasets-duplicate_dataset_real":"Creating copy", "datasets-undo_reset":"Restoring",
    "datasets-reset_dataset_real":"Resetting", "datasets-load_example":"Loading example"};
  document.addEventListener("click", event => {
    const target = event.target.closest("button,a");
    if (!target) return;
    if (commands[target.id]) action = commands[target.id];
    if (target.closest("#main_nav")) window.scrollTo({top: 0, behavior: "instant"});
    if (target === el("open-split") && !blocked && record?.id) {
      el("detail-size").hidePopover();
      Shiny.setInputValue("llw_split", {id: record.id}, {priority:"event"});
    }
    if (target === el("open-quality") && !blocked && record?.id) {
      el("detail-quality").hidePopover();
      window.scrollTo({top: 0, behavior: "instant"});
      Shiny.setInputValue("llw_quality", {id: record.id}, {priority:"event"});
    }
  }, true);
  // A short row outside the scrolling workspace, including on sidebar layouts.
  document.addEventListener("DOMContentLoaded", () => {
    // Narrow screens and long dataset names can make the status bar taller.
    // Keep sticky analysis controls below its actual lower edge.
    const bar = el("session");
    const nav = byId("main_nav")?.closest("nav");
    if (nav && bar) nav.after(bar);
    libraryControls(nav, bar);
    const progress = new MutationObserver(activity);
    for (const id of ["append-preview_status", "summary-notice"]) {
      const area = byId(id);
      if (area) progress.observe(area, { childList: true, subtree: true });
    }
    $(document).on("shown.bs.tab", "#main_nav [data-value]", activity);
    for (const summary of document.querySelectorAll(".llw-preview-help, .llw-import-guide summary")) {
      summary.addEventListener("keydown", event => {
        if (event.key === "Escape") summary.closest("details").open = false;
      });
    }
    if (bar) new ResizeObserver(() => {
      document.documentElement.style.setProperty("--llw-session-height",
        Math.ceil(bar.getBoundingClientRect().height) + "px");
    }).observe(bar, {box: "border-box"});
    let returnTarget;
    $(document).on("show.bs.modal", event => {
      if (!event.target.matches?.(".modal")) return;
      // A pointer click in WebKit may leave focus outside the launcher.
      returnTarget = event.target.querySelector("#m13-route") ?
        byId("m13-show") : document.activeElement;
    })
      .on("shown.bs.modal", event => {
        if (!event.target.matches?.(".modal")) return;
        const confirm = event.target.querySelector("#datasets-delete_dataset_real,#datasets-reset_dataset_real");
        if (confirm) {
          // A click can focus a tooltip inside the trigger. Escape should
          // return to the button itself, or to the closed drawer's launcher.
          const trigger = byId(confirm.id.replace(/_real$/, ""));
          returnTarget = trigger?.getClientRects().length && !trigger.closest("[inert]") ?
            trigger : byId("llw-library");
          event.target.querySelector(".modal-footer button")?.focus();
        }
      }).on("hidden.bs.modal", event => {
        if (!event.target.matches?.(".modal")) return;
        const target = returnTarget;
        requestAnimationFrame(() => {
          if (target?.isConnected &&
              (document.activeElement === document.body || target.contains(document.activeElement))) target.focus();
        });
      });
    // The dependency can use either the Bootstrap or the Shiny modal path.
    const safeFocus = () => {
      const confirm = document.querySelector("#datasets-delete_dataset_real,#datasets-reset_dataset_real");
      const modal = confirm?.closest(".modal");
      if (modal && !modal.contains(document.activeElement))
        modal.querySelector(".modal-footer button")?.focus();
    };
    $(document).on("shiny:bound", event => {
      if (["datasets-delete_dataset_real","datasets-reset_dataset_real"].includes(event.target.id))
        requestAnimationFrame(safeFocus);
    });
  });
})();
