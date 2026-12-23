// The server owns the clock, the selection and the applied coverage rule.
// Send one explicit submission, including the value currently in the field.
(() => {
  function choose(node) {
    const finder = node.closest(".cov-finder");
    if (!finder) return;
    const prefix = finder.closest(".cov-panel").dataset.prefix;
    Shiny.setInputValue(prefix + "coverage_action", {
      token: finder.dataset.token, key: node.dataset.coverage, value: node.value
    }, {priority: "event"});
  }
  function draft(policy) {
    const field = policy.querySelector("input"), button = policy.querySelector("[data-apply]");
    const valid = field.validity.valid, changed = field.valueAsNumber !== Number(policy.dataset.minimum);
    button.disabled = !valid || !changed;
    policy.querySelector(".cov-rule-note").textContent = !valid ? "Enter a percentage from 0 to 100." :
      changed ? "Draft only. The applied rule still governs all views." : "";
  }
  function apply(policy) {
    const field = policy.querySelector("input");
    draft(policy);
    if (policy.querySelector("[data-apply]").disabled) return;
    policy.querySelector(".cov-rule-note").textContent = "Applying coverage rule…";
    policy.querySelector("[data-apply]").disabled = true;
    Shiny.setInputValue(policy.closest(".cov-panel").dataset.prefix + "apply_rule", {
      key: policy.dataset.record, previous: policy.dataset.minimum, value: field.value
    }, {priority: "event"});
  }
  function filterSections(field) {
    const query = field.value.trim().toLocaleLowerCase();
    const items = document.querySelectorAll("#ann_items .ann-list li");
    let visible = 0;
    for (const item of items) {
      const text = item.querySelector(".ann-row > div").textContent.toLocaleLowerCase();
      item.hidden = !text.includes(query) && !item.querySelector(".edited");
      if (!item.hidden) visible++;
    }
    document.getElementById("ann_found").textContent = query ?
      "Showing " + visible + " of " + items.length + ". Search only changes this view." : "";
  }
  // Compare the visible fields immediately. Shiny may still be waiting for
  // the last keystroke when the user asks to reopen the saved plot.
  function protectEdit(form) {
    const changed = [...form.querySelectorAll("input,option")].some(n =>
      n.matches("option") ? n.selected !== n.defaultSelected : n.value !== n.defaultValue);
    form.querySelector(".ann-edit-pending").hidden = !changed;
    form.closest(".modal").querySelector('[id$="ann_edit_sections"]').disabled = changed;
    return changed;
  }
  function restoreFields(form) {
    for (const field of form.querySelectorAll("input")) field.value = field.defaultValue;
    for (const option of form.querySelectorAll("option")) option.selected = option.defaultSelected;
  }
  document.addEventListener("click", e => {
    const go = e.target.closest('button[id$="ann_edit_sections"]');
    const form = go?.closest(".modal")?.querySelector(".ann-edit-values");
    if (form && protectEdit(form)) {
      e.preventDefault();
      e.stopImmediatePropagation();
    }
  }, true);
  document.addEventListener("input", e => {
    const form = e.target.closest(".ann-edit-values");
    if (form) protectEdit(form);
    if (e.target.matches(".cov-policy input")) draft(e.target.closest(".cov-policy"));
    if (e.target.id === "ann_search") filterSections(e.target);
    if (e.target.closest(".ann-modify")) e.target.closest(".ann-modify").classList.add("edited");
  });
  function sectionAction(node) {
    const form = node.closest(".ann-modify");
    const issue = document.querySelector("#ann_unsaved");
    if (issue) issue.textContent = "";
    if (node.closest(".modal") && [...document.querySelectorAll(".ann-modify.edited")].some(n => n !== form)) {
      if (issue) issue.textContent = "Update the edited section or reset its fields before continuing.";
      return;
    }
    // Keep a single Bootstrap dialog and its single page scroll lock. Cancel
    // restores the exact filtered list and the initiating button.
    const action = node.dataset.annAction;
    if (action === "discard" || action === "cancel_discard") {
      const dialog = node.closest(".modal-content");
      const ask = action === "discard";
      dialog.querySelector("#ann_list").hidden = ask;
      dialog.querySelector(".modal-footer").hidden = ask;
      dialog.querySelector("#ann_discard_prompt").hidden = !ask;
      dialog.querySelector(ask ? "#ann_cancel_discard" : "[data-ann-action=discard]").focus();
      return;
    }
    const token = (node.closest("[data-ann-token]") || document.querySelector("#ann_items [data-ann-token]"))?.dataset.annToken;
    const fields = {};
    if (form) for (const field of form.querySelectorAll("[name]")) fields[field.name] = field.value;
    Shiny.setInputValue("ann_action", {action: node.dataset.annAction, token, value: node.value,
      index: node.dataset.index, fields}, {priority: "event"});
  }
  document.addEventListener("keydown", e => {
    if (e.target.matches(".cov-policy input") && e.key === "Enter") {
      e.preventDefault();
      apply(e.target.closest(".cov-policy"));
    }
  });
  document.addEventListener("change", e => {
    const form = e.target.closest(".ann-edit-values");
    if (form) protectEdit(form);
    if (e.target.matches("select[data-ann-action]")) sectionAction(e.target);
    if (e.target.id === "ann_operator") {
      const field = document.getElementById("ann_threshold");
      field.disabled = e.target.value === "all";
      field.placeholder = field.disabled ? "Select a condition" : "Enter a value";
    }
    if (e.target.matches("select[data-coverage]")) choose(e.target);
  });
  document.addEventListener("click", e => {
    if (e.target.closest(".ann-revert")) {
      const form = e.target.closest(".ann-edit-values");
      restoreFields(form);
      for (const node of form.querySelectorAll("input,select"))
        node.dispatchEvent(new Event("change", {bubbles:true}));
      form.querySelector("input").focus();
      return;
    }
    if (e.target.closest(".ann-reset")) {
      const form = e.target.closest(".ann-modify");
      restoreFields(form);
      form.classList.remove("edited");
      document.querySelector("#ann_unsaved").textContent = "";
      const field = document.getElementById("ann_search");
      filterSections(field);
      (form.closest("li").hidden ? field : form.querySelector("input")).focus();
      return;
    }
    const item = e.target.closest("button[data-ann-action]");
    if (item && !item.disabled) return sectionAction(item);
    const save = e.target.closest("#ann_save, #ann_keep");
    if (save && !save.disabled) {
      const values = {};
      for (const field of ["start", "end", "operator", "threshold", "file", "use", "column", "label", "policy"]) {
        const value = document.getElementById("ann_" + field)?.value || "";
        values[field] = field === "start" || field === "end" ? value.trim() : value;
      }
      Shiny.setInputValue("ann_submit", {preview: save.dataset.preview, keep: save.id === "ann_keep", values}, {priority: "event"});
      return;
    }
    const button = e.target.closest("button[data-coverage],button[data-apply]");
    if (!button) return;
    if (button.hasAttribute("data-apply")) apply(button.closest(".cov-policy"));
    else choose(button);
  });
  function register() {
    // DT separates the scrolling header from the body. Align both with the
    // rendered ID column, allowing for long identifiers and sidebar changes.
    const sizes = new ResizeObserver(entries => {
      for (const {target} of entries) {
        const region = target.closest(".llw-dashboard-coverage-table");
        const scroller = region?.querySelector(".dataTables_scrollBody");
        const row = scroller?.querySelector("tbody tr");
        if (!row?.cells[1]) continue;
        const id = row.cells[0].getBoundingClientRect().width;
        const date = row.cells[1].getBoundingClientRect().width;
        region.style.setProperty("--cov-id", id + "px");
        region.style.setProperty("--cov-identifiers", (id + date) + "px");
        region.classList.toggle("cov-anchor", id > 0 && id + date <= scroller.clientWidth * .6 && scroller.clientWidth - id - date >= 260);
      }
    });
    $(document).on("draw.dt column-sizing.dt", ".llw-dashboard-coverage-table table", function() {
      const area = this.closest(".llw-dashboard-coverage-table");
      const scroll = area.querySelector(".dataTables_scrollBody");
      if (!scroll) return;
      scroll.tabIndex = 0;
      scroll.setAttribute("role", "region");
      scroll.setAttribute("aria-label", "Scroll daily coverage columns");
      sizes.disconnect();
      sizes.observe(scroll);
      for (const cell of [...(this.tBodies[0]?.rows[0]?.cells || [])].slice(0, 2)) sizes.observe(cell);
    });
    // Shiny sends the point on mouse-down even for a drag. Wait for release
    // so the point cannot replace the plot while the brush is still active.
    let dragging = false, point = null, range = null;
    document.addEventListener("mousedown", e => {
      if (e.button !== 0 || !e.target.closest("#coverage_plot")) return;
      dragging = true;
      point = range = null;
    }, true);
    $(document).on("shiny:inputchanged", e => {
      if (dragging && e.name === "ann_point" && e.value) {
        e.preventDefault();
        point = e.value;
      }
      if (e.name !== "ann_brush" || !e.value) return;
      e.preventDefault();
      if (dragging) range = e.value;
    });
    function finishDrag(commit) {
      if (!dragging) return;
      dragging = false;
      Shiny.resetBrush("ann_brush");
      if (commit && range)
        Shiny.setInputValue("ann_drag", {xmin: range.xmin, xmax: range.xmax}, {priority: "event"});
      else if (commit && point)
        Shiny.setInputValue("ann_point", {x: point.x}, {priority: "event"});
      point = range = null;
    }
    window.addEventListener("mouseup", () => finishDrag(true));
    window.addEventListener("blur", () => finishDrag(false));
    $(document).on("shiny:bound", e => {
      if (e.target.id === "ann_items") {
        // Keep the search and scroll position when an individual row changes.
        const panel = e.target;
        let search = "", scroll = 0;
        panel.addEventListener("input", event => {
          if (event.target.id === "ann_search") search = event.target.value;
        });
        panel.addEventListener("scroll", event => {
          if (event.target.matches(".ann-list")) scroll = event.target.scrollTop;
        }, true);
        new MutationObserver(() => {
          const field = panel.querySelector("#ann_search");
          const list = panel.querySelector(".ann-list");
          if (field && list) {
            field.value = search;
            filterSections(field);
            list.scrollTop = scroll;
          }
        }).observe(panel, {childList:true});
      }
      if (e.target.id === "ann_threshold")
        e.target.disabled = document.getElementById("ann_operator")?.value === "all";
    });
    Shiny.addCustomMessageHandler("llw-coverage-focus", message => {
      let attempts = 0;
      function restore() {
        const node = document.getElementById(message.id);
        if (!node || !node.getClientRects().length || node.closest("[inert], .recalculating") ||
            (message.id === "ann_manage" && document.getElementById("ann_list"))) {
          if (++attempts < 50) window.setTimeout(restore, 40);
          return;
        }
        const target = node.disabled && ["ann_earlier","ann_later"].includes(node.id)
          ? document.getElementById("ann_date") : node;
        target.focus({preventScroll: true});
        const rect = target.getBoundingClientRect();
        const visible = document.elementFromPoint(rect.x + rect.width/2, rect.y + rect.height/2);
        if (message.reveal || !target.closest(".ann-nav") || !target.contains(visible))
          target.scrollIntoView({block: message.reveal ? "center" : "nearest", behavior: "instant"});
      }
      requestAnimationFrame(() => requestAnimationFrame(restore));
    });
  }
  if (window.Shiny) register();
  else document.addEventListener("DOMContentLoaded", register, {once: true});
})();
