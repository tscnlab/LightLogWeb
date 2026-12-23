import_files_available <- function(files) {
  is.data.frame(files) && nrow(files) > 0L && length(files$datapath) == nrow(files) &&
    !anyNA(files$datapath) && all(file.exists(files$datapath)) && !any(dir.exists(files$datapath))
}

wizard_controls <- function() {
  htmltools::singleton(tags$script(HTML("
    $(function() {
      // A stale preview changes the button label after a debounced name edit.
      // Keep focus only if the user was on Preview when Shiny replaced it.
      $(document).on('shiny:value', '.llw-append-create-panel .shiny-html-output', function(e) {
        const button = document.activeElement;
        if (button?.tagName !== 'BUTTON' || !button.id.endsWith('-preview') || !this.contains(button)) return;
        requestAnimationFrame(function() {
          if (document.activeElement === document.body && !button.isConnected)
            document.getElementById(button.id)?.focus({preventScroll: true});
        });
      });
      Shiny.addCustomMessageHandler('llw-wizard-check', function(m) {
        const el = document.getElementById(m.id);
        if (!el) return;
        if ('disabled' in m) {
          el.disabled = m.disabled;
          el.setAttribute('aria-disabled', String(m.disabled));
        }
        if (m.focus) {
          requestAnimationFrame(function() {
            if (el.selectize) el.selectize.focus();
            else if (el.type === 'file') {
              const browse = el.closest('label');
              if (browse) {
                browse.tabIndex = 0;
                browse.onkeydown = function(e) {
                  if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); el.click(); }
                };
                browse.focus();
              }
            } else el.focus();
          });
        }
      });
    });
  ")))
}

wizard_check <- function(session, id, disabled = NULL, focus = FALSE) {
  msg <- list(id = session$ns(id), focus = focus)
  if (!is.null(disabled)) msg$disabled <- disabled
  session$sendCustomMessage("llw-wizard-check", msg)
}
