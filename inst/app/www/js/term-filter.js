// The server filters terms using the same metadata as planning. Keep a
// user's current choice when a reply to an earlier keystroke arrives.
(function () {
  function install() {
    Shiny.addCustomMessageHandler("llw-glc-terms", function (message) {
      const field = document.getElementById(message.id);
      const search = document.getElementById(message.search);
      const modality = document.getElementById(message.modality);
      if (!field || !search || search.value !== message.query ||
          (modality?.value || "") !== message.scope) return;

      const current = field.value;
      const options = [new Option("No term filter", "")];
      message.values.forEach((value, i) => {
        options.push(new Option(message.labels[i], value));
      });
      field.replaceChildren(...options);
      field.value = message.values.includes(current) ? current : "";
      if (current !== field.value) {
        field.dispatchEvent(new Event("change", { bubbles: true }));
      }
    });
  }
  if (window.Shiny) install();
  else document.addEventListener("DOMContentLoaded", install, { once: true });
})();
