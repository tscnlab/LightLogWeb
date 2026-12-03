# Exercise the same native inputs, buttons and keyboard events available to the owner.
port <- as.integer(Sys.getenv("LLW_FINAL_PORT", "7587"))
verify <- function() {
  b <- chromote::ChromoteSession$new()
  on.exit(b$close())
  js <- function(code) {
    answer <- b$Runtime$evaluate(code, returnByValue = TRUE)
    if (!is.null(answer$exceptionDetails)) stop(answer$exceptionDetails$exception$description)
    answer$result$value
  }
  wait <- function(expression) {
    for (i in seq_len(240)) {
      ok <- js(paste0("(()=>{const q=s=>document.querySelector(s),t=s=>q(s)?.innerText||'',",
        "shown=s=>!!q(s)?.getClientRects().length,drawn=s=>shown(s+' img')&&q(s+' img').complete&&q(s+' img').naturalWidth>0;",
        "return !!document.documentElement && !document.documentElement.classList.contains('shiny-busy')&&!!(", expression, ")})()"))
      if (isTRUE(ok)) return(invisible(TRUE))
      Sys.sleep(.12)
    }
    stop(expression, "\n", js("document.querySelector('.llw-visualize')?.innerText.slice(0,3200)"))
  }
  click <- function(selector) {
    pos <- js(sprintf("(()=>{const e=document.querySelector(%s);if(!e||!e.checkVisibility())throw Error('Control hidden: '+%s);e.scrollIntoView({block:'center',behavior:'instant'});const r=e.getBoundingClientRect();return {x:r.x+Math.min(25,r.width/2),y:r.y+r.height/2}})()",
      jsonlite::toJSON(selector, auto_unbox = TRUE), jsonlite::toJSON(selector, auto_unbox = TRUE)))
    b$Input$dispatchMouseEvent(type = "mousePressed", x = pos$x, y = pos$y, button = "left", clickCount = 1L)
    b$Input$dispatchMouseEvent(type = "mouseReleased", x = pos$x, y = pos$y, button = "left", clickCount = 1L)
  }
  select <- function(id, value) {
    js(sprintf("(()=>{const e=document.getElementById('visualize-%s');if(!e?.checkVisibility())throw Error('Hidden: %s');e.value='%s';if(e.value!=='%s')throw Error('Unknown option: %s');e.dispatchEvent(new Event('change',{bubbles:true}))})()", id, id, value, value, value))
  }
  nav <- function(value) click(sprintf("#visualize-view [data-value='%s']", value))
  key <- function(name, code) {
    physical <- if (name == " ") "Space" else name
    b$Input$dispatchKeyEvent(type = "keyDown", key = name, code = physical, windowsVirtualKeyCode = as.integer(code))
    b$Input$dispatchKeyEvent(type = "keyUp", key = name, code = physical, windowsVirtualKeyCode = as.integer(code))
  }
  view <- function(px) b$Emulation$setDeviceMetricsOverride(width = as.integer(px), height = 975L, deviceScaleFactor = 1, mobile = FALSE)
  shared_layout <- function(controls) js(paste0("(()=>{const base=document.querySelector('#visualize-view').getBoundingClientRect();const box=e=>{const r=e.getBoundingClientRect();return [Math.round(r.left-base.left),Math.round(r.top-base.top),Math.round(r.width),Math.round(r.height)]};",
    "return ", jsonlite::toJSON(paste0("#visualize-",controls)), ".map(s=>box(document.querySelector(s)))",
    ".concat([...document.querySelectorAll('#visualize-group_control .selectize-input .item')].map(box))})()"))
  check_layout <- function(controls, reference, width, destination) {
    actual <- shared_layout(controls)
    if (!identical(actual, reference)) stop(sprintf("Shared positions at %d px on %s:\nDay %s\nNow %s", width, destination,
      jsonlite::toJSON(reference, auto_unbox = TRUE), jsonlite::toJSON(actual, auto_unbox = TRUE)))
  }
  check_control_flow <- function(selectors, single_row) {
    wait(paste0("(()=>{const rects=", jsonlite::toJSON(selectors),
      ".map(s=>q(s)?.getBoundingClientRect());",
      "const sameRow=(a,b)=>Math.abs(a.top-b.top)<6;",
      "return rects.every((r,i)=>r?.width>0 && r.left>=0 && r.right<=innerWidth+1 && ",
      if (single_row) "sameRow(r,rects[0]) && ",
      "(i===0 || (sameRow(r,rects[i-1]) ? r.left>=rects[i-1].right-1 : r.top>=rects[i-1].bottom-1)))})()"))
  }
  screenshot <- function(name) {
    directory <- Sys.getenv("LLW_FINAL_SCREENSHOTS")
    if (nzchar(directory)) writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(format = "png")$data),
      file.path(directory, paste0(name, ".png")))
  }
  time <- function(label, action, expression) {
    start <- proc.time()[["elapsed"]]
    force(action)
    wait(expression)
    cat(sprintf("%s %.2f s\n", label, proc.time()[["elapsed"]] - start))
  }
  check_navigation <- function() {
    for (px in c(1540L, 1390L, 1280L, 1024L, 768L, 390L, 320L)) {
      view(px)
      wait("drawn('#visualize-trace') && shown('#visualize-clock') && !q('.vis-calendar') && document.documentElement.scrollWidth<=innerWidth")
      check_control_flow(c("#visualize-recording", "#visualize-day", "#visualize-style .vis-symbol",
        "#visualize-compare .vis-symbol", "#visualize-layers .vis-symbol", ".vis-help"), single_row = px >= 1280L)
      check_control_flow(c("#visualize-layers .vis-symbol", ".vis-help"), single_row = TRUE)
      common <- c("variable", "group_control .selectize-input", "width")
      navigation <- c(common, "clock", "recording", "day")
      dated <- c(common, "window")
      day_layout <- shared_layout(navigation)
      date_filter_layout <- shared_layout(dated)
      nav("patterns")
      wait("drawn('#visualize-pattern_plot') && q('#visualize-family input:checked').value==='timeline' && shown('#visualize-clock')")
      check_control_flow(c("#visualize-recording", "#visualize-day", "#visualize-family .vis-symbol",
        "#visualize-temporal_style .vis-symbol", "#visualize-layers .vis-symbol"), single_row = px >= 1280L)
      check_layout(navigation, day_layout, px, "Timeline")
      click("#visualize-family label:has(input[value='distribution']) .vis-symbol")
      wait("drawn('#visualize-pattern_plot') && shown('#visualize-clock') && shown('#visualize-window')")
      check_layout(dated, date_filter_layout, px, "Distributions")
      click("#visualize-family label:has(input[value='timeline']) .vis-symbol")
      nav("map")
      wait("drawn('#visualize-map') && shown('#visualize-window')")
      check_layout(dated, date_filter_layout, px, "Exposure map")
      nav("day")
      wait("drawn('#visualize-trace') && shown('#visualize-clock')")
    }
    view(1390)
    select("day", "4/2025-01-24")
    select("clock", "43200")
    wait("t('#visualize-day_title').includes('Friday') && t('#visualize-readout').includes('12:00')")
    wait("q('#visualize-day').selectedOptions[0].text.includes('Fri 24 Jan 2025') && q('#visualize-day').length===5")
    screenshot("day-control-row")
    js("document.querySelector('#visualize-next_date').focus()")
    key(" ", 32)
    wait("t('#visualize-day_title').includes('Saturday') && document.activeElement===q('#visualize-next_date') && q('#visualize-clock').value==='43200'")
    click("#visualize-next_date")
    wait("q('#visualize-next_date').disabled && t('#visualize-day_title').includes('Sunday') && q('#visualize-next_record').disabled")
    click("#visualize-previous_record")
    wait("t('#visualize-day_title').includes('S003') && q('#visualize-day').value.endsWith('2025-01-12') && q('#visualize-clock').value==='43200'")
    click("#visualize-previous_record")
    wait("t('#visualize-day_title').includes('S002') && q('#visualize-day').value.endsWith('2025-01-12')")
    wait("shown('#visualize-style') && shown('#visualize-compare') && shown('#visualize-layers') && !shown('#visualize-size')")
  }
  view(1390)
  time("First four-person map", b$Page$navigate(sprintf("http://127.0.0.1:%d/", port)),
    "drawn('#visualize-map') && t('#visualize-scope').includes('24 dated rows') && shown('#visualize-pick4')")
  cat(js("document.querySelector('footer.container')?.innerText"), "\n")
  if ("--navigation" %in% commandArgs(trailingOnly = TRUE)) {
    click("#visualize-pick4")
    wait("drawn('#visualize-trace') && t('#visualize-day_title').includes('S004')")
    check_navigation()
    click("#visualize-style label:has(input[value='box']) .vis-symbol")
    click("#visualize-compare label:has(input[value='date']) .vis-symbol")
    wait("drawn('#visualize-trace') && shown('#visualize-peer') && q('#visualize-clock').value==='43200'")
    nav("coverage")
    view(320)
    wait("drawn('#visualize-coverage') && shown('#visualize-previous_date') && document.documentElement.scrollWidth<=innerWidth")
    click("#visualize-previous_date")
    wait("q('#visualize-day').value.endsWith('2025-01-11') && t('#visualize-counts').includes('11 Jan')")
    screenshot("date-navigation-320")
    cat("Compact rows, responsive wrapping, retained selections and keyboard date navigation passed.\n")
    return(invisible())
  }
  view(1024)
  wait("drawn('#visualize-map') && window.innerWidth===1024 && q('#visualize-question').selectedOptions[0].text==='When is light brightest?'")
  stopifnot(isTRUE(js("(()=>{const e=document.getElementById('visualize-question'),s=getComputedStyle(e),c=document.createElement('canvas').getContext('2d');c.font=s.font;return [...e.options].every(o=>c.measureText(o.text).width+parseFloat(s.paddingLeft)+parseFloat(s.paddingRight)<e.clientWidth)})()")))
  screenshot("map-laptop")
  view(1390)
  wait("shown('#visualize-variable') && shown('#visualize-group_control .selectize-input') && shown('#visualize-window') && shown('#visualize-banded') && !shown('#visualize-scale')")
  select("variable", "TEMPERATURE")
  wait("drawn('#visualize-map') && t('#visualize-map_key').includes('Temperature') && t('#visualize-scope').includes('linear scale')")
  click("#visualize-banded")
  wait("t('#visualize-map_key').includes('°C') && t('#visualize-scope').includes('bands')")
  click("#visualize-banded")
  select("variable", "MEDI")
  wait("drawn('#visualize-map') && t('#visualize-scope').includes('symlog scale')")
  nav("patterns")
  click("#visualize-family label:has(input[value='distribution']) .vis-symbol")
  wait("drawn('#visualize-pattern_plot') && shown('#visualize-range_mode') && !shown('.vis-navigator') && !shown('#visualize-size')")
  click("#visualize-range_mode label:has(input[value='day']) .vis-symbol")
  wait("t('#visualize-pattern_pick4').includes('7,200') && t('#visualize-pattern_pick1').includes('10,080') && !shown('#visualize-width') && !shown('#visualize-clock')")
  click("#visualize-range_mode label:has(input[value='custom']) .vis-symbol")
  select("range_from", "21600")
  select("range_until", "32400")
  wait("t('#visualize-pattern_pick4').includes('900') && t('#visualize-pattern_readout').includes('06:00–09:00')")
  select("range_until", "36000")
  wait("t('#visualize-pattern_pick1').includes('1,680') && t('#visualize-pattern_pick4').includes('1,200') && shown('#visualize-width')")
  select("window", "first")
  wait("t('#visualize-pattern_pick4').includes('720')")
  select("window", "all")
  wait("t('#visualize-pattern_pick4').includes('1,200')")
  js("window.scrollTo(0,0)")
  screenshot("distributions-morning")
  click("#visualize-pattern_pick4")
  wait("drawn('#visualize-trace') && t('#visualize-day_title').includes('S004') && shown('#visualize-style')")
  nav("patterns")
  wait("drawn('#visualize-pattern_plot') && q('#visualize-range_mode input:checked').value==='custom' && t('#visualize-pattern_pick4').includes('1,200')")
  click("#visualize-range_mode label:has(input[value='cell']) .vis-symbol")
  wait("shown('#visualize-clock') && !shown('#visualize-range_from')")
  click("#visualize-family label:has(input[value='timeline']) .vis-symbol")
  nav("map")
  time("Map to S004 day", click("#visualize-pick4"), "drawn('#visualize-trace') && t('#visualize-day_title').includes('S004')")
  check_navigation()
  click(".vis-appearance-button")
  select("scale", "linear")
  select("extent", "dataset")
  select("size", "tall")
  click("#visualize-raw_labels")
  wait("t('#visualize-day_title').includes('S002') && t('#visualize-readout').includes('MEDI') && t('#visualize-scope').includes('linear scale') && [...q('#visualize-scale').options].map(o=>o.value).join(',')==='auto,symlog,linear'")
  key("Escape", 27)
  wait("!shown('#visualize-size') && document.activeElement===q('.vis-appearance-button')")
  nav("map")
  click(".vis-appearance-button")
  select("palette", "E")
  select("layout", "one")
  wait("drawn('#visualize-map') && t('#visualize-scope').includes('linear scale')")
  click(".vis-appearance-panel .btn-close")
  click(".vis-settings > summary")
  wait("q('.vis-settings').open && shown('#visualize-save')")
  click("#visualize-save")
  wait("t('#visualize-save_note').includes('saved') && JSON.parse(t('#visualize-spec')).palette==='E'")
  click(".vis-appearance-button")
  select("layout", "two")
  select("palette", "A")
  wait("JSON.parse(t('#visualize-spec')).layout==='two'")
  click(".vis-appearance-panel .btn-close")
  click("#visualize-replay")
  wait("q('#visualize-layout').value==='one' && q('#visualize-palette').value==='E' && t('#visualize-save_note').includes('Replayed')")
  select("source", "dataset_m10twostates")
  wait("t('#visualize-scope').includes('1 display group') && t('#visualize-context').includes('revision 1')")
  click("#visualize-replay")
  wait("t('#visualize-save_note').includes('earlier prepared data')")
  nav("day")
  wait("drawn('#visualize-trace') && t('#visualize-day_title').includes('S004')")
  click("#visualize-layers label:has(input[value='solar']) .vis-symbol")
  click("#visualize-layers label:has(input[value='state']) .vis-symbol")
  wait("shown('#visualize-state_column') && t('#visualize-trace_note').includes('Night')")
  select("state_column", "temperature.state")
  time("Day to timeline with overlays", nav("patterns"), "drawn('#visualize-pattern_plot') && t('#visualize-pattern_key').includes('temperature.state') && t('#visualize-pattern_key').includes('Night')")
  click("#visualize-family label:has(input[value='distribution']) .vis-symbol")
  wait("drawn('#visualize-pattern_plot') && t('#visualize-pattern_heading')==='Compare distributions' && !shown('.vis-navigator')")
  click("#visualize-range_mode label:has(input[value='day']) .vis-symbol")
  wait("t('#visualize-pattern_readout').includes('7,200') && shown('#visualize-pattern_pick1')")
  nav("map")
  time("Open 17-recording source", select("source", "dataset_m10full"), "drawn('#visualize-map') && t('#visualize-context').includes('revision 0') && t('#visualize-scope').includes('4 display groups') && document.querySelector('#visualize-group_control select')?.selectize && Object.keys(document.querySelector('#visualize-group_control select').selectize.options).length===17")
  click("#visualize-restore")
  wait("drawn('#visualize-map') && q('#visualize-size').value==='standard' && q('#visualize-scale').value==='auto' && q('#visualize-layout').value==='auto'")
  js("document.querySelector('#visualize-group_control select').selectize.clear()")
  wait("t('#visualize-scope').includes('choose a display group')")
  js("(()=>{const e=document.querySelector('#visualize-group_control select').selectize;e.addItem(Object.keys(e.options).find(k=>e.options[k][e.settings.labelField].endsWith('S017')))})()")
  wait("drawn('#visualize-map') && t('#visualize-scope').includes('1 display group') && t('#visualize-guide').includes('S017')")
  nav("day")
  wait("drawn('#visualize-trace') && t('#visualize-day_title').includes('S017') && q('#visualize-previous_record').disabled && q('#visualize-next_record').disabled")
  click("#visualize-restore")
  wait("drawn('#visualize-map') && t('#visualize-scope').includes('24 dated rows')")
  js("(()=>{const e=document.querySelector('#visualize-group_control select').selectize;e.setValue(Object.keys(e.options).slice(0,9))})()")
  wait("t('#visualize-scope').includes('up to eight')")
  time("Eight groups on full source",
    js("(()=>{const e=document.querySelector('#visualize-group_control select').selectize;e.setValue(Object.keys(e.options).slice(0,8))})()"),
    "drawn('#visualize-map') && t('#visualize-scope').includes('8 display groups') && shown('#visualize-pick8')")
  nav("coverage")
  wait("drawn('#visualize-coverage') && shown('.vis-navigator') && t('#visualize-counts').includes('Outside file')")
  for (px in c(320L,390L)) {
    view(px)
    wait(sprintf("drawn('#visualize-coverage') && window.innerWidth===%d && document.documentElement.scrollWidth<=%d", px,px))
    wait("shown('#visualize-day') && shown('#visualize-next_date') && q('#visualize-day').length>1 && !q('.vis-calendar')")
    screenshot(paste0("date-navigation-", px))
    click(".vis-appearance-button")
    wait("shown('#visualize-size') && !shown('#visualize-scale') && document.documentElement.scrollWidth<=window.innerWidth && (()=>{const r=q('.vis-appearance-panel').getBoundingClientRect();return r.left>=0 && r.right<=innerWidth+1 && r.top>=0 && r.bottom<=innerHeight+1})()")
    click(".vis-appearance-panel .btn-close")
    nav("patterns")
    click("#visualize-family label:has(input[value='distribution']) .vis-symbol")
    click("#visualize-range_mode label:has(input[value='custom']) .vis-symbol")
    wait("shown('#visualize-range_from') && shown('#visualize-range_until') && !shown('#visualize-size') && document.documentElement.scrollWidth<=innerWidth")
    js("document.querySelector('#visualize-range_mode input:checked').focus()")
    key("ArrowLeft", 37)
    wait("q('#visualize-range_mode input:checked').value==='day' && !shown('#visualize-range_from')")
    screenshot(paste0("distribution-", px))
    nav("coverage")
  }
  cat("Direct plot controls, three clock windows, keyboard navigation, appearance and replay, overlays, full-source recovery and phone widths passed.\n")
}
verify()
