// Four controls mirror one session dataset. A server update to a mirror
// can arrive after the next choice. Only native changes request a switch.
(() => {
  const sources = new Set(["datasets-dataset_select", "visualize-source", "summary-source", "metrics-source"]);
  let pending = null;
  let timer;

  function showPending(id) {
    pending = id;
    const message = document.getElementById("metrics-opening");
    if (message) message.hidden = !id;
    for (const key of ["context", "sampling", "workspaces"]) {
      const area = document.getElementById("metrics-" + key);
      if (!area) continue;
      area.inert = !!id;
      area.style.visibility = id ? "hidden" : "";
    }
  }

  $(document).on("shiny:inputchanged.llwSelection", event => {
    if (event.binding && sources.has(event.name)) event.preventDefault();
  });

  document.addEventListener("change", event => {
    const field = event.target;
    const name = field.type === "radio" ? field.name : field.id;
    if (!sources.has(name)) return;
    clearTimeout(timer);
    const value = field.value;
    const send = () => Shiny.setInputValue(name, value, {priority: "event"});
    if (name === "metrics-source") {
      showPending(value);
      // A typed prefix can select several matches in rapid succession.
      timer = setTimeout(send, 240);
    } else {
      showPending(null);
      send();
    }
  }, true);

  $(document).on("shiny:updateinput.llwSelection", event => {
    if (!pending || event.target.id !== "metrics-source") return;
    if (String(event.message.value) === pending) showPending(null);
    else event.preventDefault();
  });

  Shiny.addCustomMessageHandler("llw-selection-restored", message => {
    showPending(null);
    const picker = document.getElementById("metrics-source");
    if (picker && message.id) picker.value = message.id;
  });
})();
