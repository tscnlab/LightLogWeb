// Presentation only: position and focus an explicitly selected Prepare view.
// Recipe state and tab selection remain owned by Shiny.
(() => {
  const pending = new Map();
  const gestures = ["pointerdown", "keydown", "wheel", "touchstart"];
  const register = () => {
    // A worker finishing does not mean the browser has drawn that comparison.
    // Only the visible plot(s) must load. Hidden panels may be suspended.
    const receipt = root => {
      const marker = root.querySelector("[data-comparison]");
      if (!marker?.getClientRects().length) return;
      const prefix = root.id.slice(0, -"flow_root".length);
      for (const id of ["plot", "plot_source", "plot_preview"]) {
        const panel = document.getElementById(prefix + id);
        if (!panel?.getClientRects().length) continue;
        const img = panel.querySelector("img");
        if (!img?.complete || !img.naturalWidth || panel.matches(".recalculating") ||
            !img.alt.endsWith("Comparison " + marker.dataset.comparison + ".")) return;
      }
      return marker.dataset.comparison;
    };
    let frame;
    const check = () => {
      cancelAnimationFrame(frame);
      frame = requestAnimationFrame(() => {
        frame = requestAnimationFrame(() => {
          if (document.documentElement.classList.contains("shiny-busy")) return;
          document.querySelectorAll(".llw-prepare-flow").forEach(root => {
            const id = receipt(root);
            if (id && root.dataset.displayed !== id) {
              root.dataset.displayed = id;
              Shiny.setInputValue(root.id.replace(/flow_root$/, "displayed_preview"), id);
            }
          });
        });
      });
    };
    window.jQuery(document).on("shiny:idle.llwReceipt shiny:value.llwReceipt shown.bs.tab", check);
    document.addEventListener("load", e => {
      if (e.target.closest?.(".llw-prepare-flow .shiny-plot-output")) check();
    }, true);
    document.addEventListener("click", e => {
      const apply = e.target.closest(".llw-prepare-flow button[id$='-apply']");
      if (!apply) return;
      const root = apply.closest(".llw-prepare-flow");
      const id = receipt(root);
      if (!id || id !== root.dataset.displayed) {
        e.preventDefault();
        e.stopImmediatePropagation();
        check();
        return;
      }
      Shiny.setInputValue(apply.id + "_preview", id, {priority:"event"});
    }, true);
    Shiny.addCustomMessageHandler("llw-prepare-flow-navigate", message => {
      if (!message || typeof message.root !== "string" ||
          typeof message.target !== "string") return;
      pending.get(message.root)?.();
      let frame;
      let stable = 0;
      let previousTop;
      const started = performance.now();
      const stop = () => {
        cancelAnimationFrame(frame);
        gestures.forEach(type => document.removeEventListener(type, stop));
        if (pending.get(message.root) === stop) pending.delete(message.root);
      };
      pending.set(message.root, stop);
      // A later user gesture takes precedence over a delayed navigation reply.
      gestures.forEach(type => document.addEventListener(type, stop, { passive: true }));
      const position = () => {
        const root = document.getElementById(message.root);
        const target = document.getElementById(message.target);
        const main = target?.closest(".llw-flow-main");
        const pane = target?.closest(".tab-pane");
        const ready = root?.matches(".llw-prepare-flow") &&
          target?.matches(".llw-flow-destination") && root.contains(target) &&
          main && pane?.classList.contains("active") &&
          target.getClientRects().length > 0 && !document.querySelector(".modal.show");
        if (ready) {
          const top = main.getBoundingClientRect().top;
          stable = top === previousTop ? stable + 1 : 0;
          previousTop = top;
          if (stable >= 2) {
            // Include status above the heading; do not hide validation/busy feedback.
            const feedback = root.querySelector(".llw-flow-feedback");
            (feedback || main).scrollIntoView({ block: "start", behavior: "instant" });
            target.focus({ preventScroll: true });
            stop();
            return;
          }
        }
        if (performance.now() - started < 1000) {
          frame = requestAnimationFrame(position);
        } else stop();
      };
      frame = requestAnimationFrame(position);
    });
  };
  if (window.Shiny) register();
  else window.jQuery(document).one("shiny:connected.llwPrepareFlow", register);
})();
