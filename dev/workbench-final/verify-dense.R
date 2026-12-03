# Browser-only stress fixture for the 65,000-slot guard. These are synthetic inputs.
port <- httpuv::randomPort()
server <- callr::r_bg(function(root, port) {
  setwd(root)
  source("dev/workbench-final/app.R", local = TRUE)
  seconds <- seq_len(67000L) - 1L
  samples <- data.frame(Id = "Synthetic 1 Hz",
    Datetime = as.POSIXct("2025-01-03", tz = "UTC") + c(seconds, seconds + 86400),
    MEDI = rep(c(0, 1, 5), length.out = 2L * length(seconds)))
  samples$MEDI[1:300] <- NA_real_
  record <- grouping_initialize_record(new_dataset_record(samples, "Synthetic dense-day stress test",
    new_source_manifest("Synthetic guard check", source_timezone = "UTC"),
    factual_metadata = list(variables = list(MEDI = list(label = "Test signal", unit = "lx"))),
    analysis_settings = list(primary_variable = "MEDI")))
  shiny::runApp(visualize_app(record), host = "127.0.0.1", port = port, launch.browser = FALSE)
}, args = list(normalizePath("."), port), supervise = TRUE, stdout = "|", stderr = "|")

check_dense <- function() {
  on.exit(if (server$is_alive()) server$kill())
  for (i in seq_len(200)) {
    if (server$is_alive() && any(grepl("Listening on", server$read_error_lines()))) break
    if (!server$is_alive()) stop(paste(server$read_error_lines(), collapse = "\n"))
    Sys.sleep(.1)
  }
  browser <- chromote::ChromoteSession$new()
  on.exit(browser$close(), add = TRUE)
  js <- function(code) browser$Runtime$evaluate(code, returnByValue = TRUE)$result$value
  wait <- function(expression) {
    for (i in seq_len(200)) {
      if (isTRUE(js(paste0("(()=>{const q=s=>document.querySelector(s),t=s=>q(s)?.innerText||'';return !document.documentElement.classList.contains('shiny-busy')&&(",expression,")})()")))) return()
      Sys.sleep(.1)
    }
    stop(expression, "\n", js("document.querySelector('main')?.innerText.slice(-1800)"))
  }
  browser$Page$navigate(sprintf("http://127.0.0.1:%d/", port))
  wait("!!q('#visualize-map img') && !!q('#visualize-pick1')")
  js("document.querySelector('#visualize-view [data-value=day]').click()")
  wait("!!q('#visualize-trace img') && t('#visualize-trace_note').includes('mean of observed readings')")
  js("document.querySelector('#visualize-compare input[value=date]').click()")
  wait("!!q('#visualize-trace_note .vis-peer-point') && q('#visualize-trace img')?.alt.includes('dense day')")
  js("(()=>{const e=document.querySelector('#visualize-width');e.value='300';e.dispatchEvent(new Event('change',{bubbles:true}))})()")
  wait("t('#visualize-readout').includes('0 of 300 expected readings')")
  js("(()=>{const e=document.querySelector('#visualize-clock');e.value='300';e.dispatchEvent(new Event('change',{bubbles:true}))})()")
  wait("t('#visualize-readout').includes('300 of 300 expected readings') && /^2\\s*lx$/.test(t('#visualize-readout .vis-value').trim())")
  js("document.querySelector('#visualize-view [data-value=patterns]').click()")
  wait("t('#visualize-pattern_readout').includes('Open Day profile')")
  js("document.getElementById('visualize-pattern_day').click()")
  wait("!!q('#visualize-trace img') && t('#visualize-readout').includes('300 of 300 expected readings')")
  cat("Dense profile and direct comparison, a fully missing cell, 300 original readings in the next cell, and return from the guarded timeline passed.\n")
}
check_dense()
