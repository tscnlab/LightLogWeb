# Run against the accepted integration build and its successor, in fresh sessions.
# This exercises the public UI and records distances in CSS pixels at normal zoom.
source("dev/summary-vision/runtime.R")

workflow <- function(port, folder, keys = FALSE, recovery = FALSE, ranges = FALSE, points = FALSE) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  b <- chromote::ChromoteSession$new()
  on.exit(b$close())
  b$default_timeout <- 45
  errors <- character()
  b$Runtime$enable()
  b$Runtime$exceptionThrown(function(event) errors <<- c(errors, event$exceptionDetails$text))
  js <- function(code) {
    response <- b$Runtime$evaluate(paste0("(() => {
      const q = s=>document.querySelector(s), t=s=>q(s)?.innerText||'',
      all=s=>Array.from(document.querySelectorAll(s)), rect=s=>q(s)?.getBoundingClientRect();
      ", code, "})()"), returnByValue = TRUE)
    if (!is.null(response$exceptionDetails)) stop(response$exceptionDetails$exception$description)
    response$result$value
  }
  wait <- function(expression) {
    for (i in seq_len(350L)) {
      if (isTRUE(js(paste0("return !!(", expression, ")")))) return(invisible(TRUE))
      Sys.sleep(.12)
    }
    stop(expression, "\nFocus ", js("return document.activeElement?.outerHTML.slice(0,100)"),
      "\n", js("return document.body.innerText.slice(0,1000)"), "\n", paste(errors, collapse=" "))
  }
  click <- function(s) js(sprintf("q('%s').click()", s))
  nav <- function(tab) {
    click(paste0("#main_nav a[data-value=", tab, "]"))
    wait(paste0("q('#main_nav a[data-value=", tab, "]').classList.contains('active') && !q('html.shiny-busy')"))
  }
  record <- function(name) {
    Sys.sleep(.4) # allow native collapse transitions to finish
    cat(name, js("const parts = ['.mc-bar .btn','#metrics-w1-view','#metrics-w1-card_M3',
      '.mv-answers .mc-overall','.mv-answers .mc-person','.mv-answers .mc-view-row','.mv-answers'];
      return ['scroll='+Math.round(scrollY), 'overflow='+(document.documentElement.scrollWidth-innerWidth),
        ...parts.map(s=>{const r=rect(s);return s+'='+(r&&r.height?Math.round(r.top)+'..'+Math.round(r.bottom):'-')})].join(' ')"), "\n")
    writeBin(jsonlite::base64_dec(b$Page$captureScreenshot()$data), file.path(folder, paste0(name, ".png")))
  }
  resize <- function(w,h) b$Emulation$setDeviceMetricsOverride(width=w, height=h, deviceScaleFactor=1, mobile=FALSE)
  sizes <- list(c(1366L,768L), c(1600L,1000L), c(390L,844L), c(320L,690L))
  capture <- function(name, at = NULL) {
    for (size in sizes) {
      resize(size[1],size[2])
      if (is.null(at)) js("scrollTo({top:0,behavior:'instant'})")
      else js(sprintf("q('%s').scrollIntoView({block:'center',behavior:'instant'})", at))
      record(paste(name, size[1], size[2], sep="-"))
    }
    resize(1366L,768L)
    js("scrollTo({top:0,behavior:'instant'})")
  }
  edit <- function(s, value) {
    js(sprintf("const e=q('%s');e.focus();e.value='%s';
      for(const type of ['input','change'])e.dispatchEvent(new Event(type,{bubbles:true}));e.blur()", s, value))
    wait("!q('#metrics-w1-calculate').disabled && t('#metrics-w1-status').includes('Settings changed')")
  }
  resize(1366L,768L)
  b$Page$navigate(paste0("http://127.0.0.1:",port))
  wait("q('#metrics-w1-add_minutes') && t('#metrics-w1-card_M2 h3') && document.fonts.status==='loaded'")
  cat(js("return t('footer.small')"), "\n")
  if (points) {
    resize(1358L, 1089L)
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('3 calculated') && !q('html.shiny-busy')")
    click("#metrics-w1-explore-mode input[value=distribution]")
    wait("q('#metrics-w1-explore-inspect')?.options.length===61 &&
      q('#metrics-w1-explore-plot img')?.naturalWidth && !q('html.shiny-busy')")
    js("q('#metrics-w1-answers').scrollIntoView({block:'start',behavior:'instant'})")
    select_point <- function(day, file) {
      js(sprintf("const e=q('#metrics-w1-explore-inspect');
        e.value=Array.from(e.options).find(o=>o.text.includes('%s')).value;
        e.dispatchEvent(new Event('change',{bubbles:true}))", day))
      wait(sprintf("t('#metrics-w1-explore-picked').includes('%s') &&
        all('#metrics-w1-explore-picked .mc-chart-day').length===1 &&
        q('#metrics-w1-explore-plot img').complete && !q('html.shiny-busy')", day))
      js("q('#metrics-w1-explore-plot img').scrollIntoView({block:'center',behavior:'instant'})")
      record(file)
      box <- unlist(js("const r=rect('#metrics-w1-explore-plot img');return [r.x,r.y,r.width,r.height]"))
      image <- png::readPNG(file.path(folder, paste0(file, ".png")))
      chart <- image[round(box[2])+seq_len(floor(box[4])),round(box[1])+seq_len(floor(box[3])), ]
      pixels <- which(chart[,,1]<.04 & chart[,,2]<.04 & chart[,,3]<.04, arr.ind=TRUE)
      stopifnot(nrow(pixels)>20L, all(apply(pixels, 2, function(x) diff(range(x))) < 26L))
      colMeans(pixels)
    }
    one <- select_point("IZTECH_S002 · 11 Jan 2025", "selected-day")
    two <- select_point("IZTECH_S011 · 16 Apr 2025", "changed-day")
    stopifnot(max(abs(two - one)) > 25, !length(errors))
    cat("PASS · Inspect point moves a single black ring to the newly selected day\n")

    # S002 has four dates at four pulses. The count used to be clipped
    # above the selection ring and the next count landed on the same dot.
    click("#metrics-panel_w1 .mc-preset")
    wait("q('#metrics-w1-preset')?.checkVisibility()")
    js("const e=q('#metrics-w1-preset'); e.value='episodes';
        e.dispatchEvent(new Event('change',{bubbles:true}))")
    wait("t('#metrics-w1-metric-presets').includes('Compare pulses')")
    click("#metrics-w1-use_preset")
    wait("q('#metrics-w1-card_M6') && !q('#metrics-w1-calculate').disabled")
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('3 calculated') && q('#metrics-w1-calculate').disabled")
    click("#metrics-w1-explore-mode input[value=distribution]")
    wait("q('#metrics-w1-explore-plot img')?.alt.startsWith('Distribution Pulses') &&
          q('#metrics-w1-explore-inspect')?.options.length===61 && !q('html.shiny-busy')")
    for (size in list(c(1381L,1089L), c(390L,844L), c(320L,690L))) {
      resize(size[1],size[2])
      wait("Math.abs(q('#metrics-w1-explore-plot img').naturalWidth -
            rect('#metrics-w1-explore-plot').width)<2 && !q('html.shiny-busy')")
      file <- paste0("top-count-",size[1])
      centre <- select_point("IZTECH_S002 · 07 Jan 2025", file)
      origin <- unlist(js("const r=rect('#metrics-w1-explore-plot img');return [r.y,r.x]"))
      stopifnot(centre[1] > 26)
      at <- round(origin + centre)
      image <- png::readPNG(file.path(folder, paste0(file, ".png")))
      label <- image[at[1] + (-25:-11),at[2] + (-9:9),1:3]
      ink <- which(apply(label, 1:2, max) < .6, arr.ind = TRUE)
      stopifnot(nrow(ink) > 10, diff(range(ink[,1])) >= 6, diff(range(ink[,2])) >= 10)
      for (type in c("mousePressed", "mouseReleased"))
        b$Input$dispatchMouseEvent(type=type, x=at[2], y=at[1], button="left", clickCount=1)
      # On narrow screens the click radius can include a neighbouring dot.
      # Check the four dates at this coordinate, independent of nearby dots.
      wait("['07','10','11','12'].every(day=>all('#metrics-w1-explore-picked .mc-picked')
        .some(e=>e.innerText.includes('IZTECH_S002 · '+day+' Jan 2025 · 4 pulses') &&
          e.querySelector('.mc-chart-day'))) && !q('html.shiny-busy')")
      cat(size[1], js("return t('#metrics-w1-explore-picked')"), "\n")
    }
    stopifnot(!length(errors))
    cat("PASS · The first row shows the full count and all four dates at desktop and phone widths\n")
    return(invisible(NULL))
  }
  if (ranges) {
    resize(1358L,1089L)
    click("#metrics-panel_w1 .mc-preset")
    wait("q('#metrics-w1-preset')?.checkVisibility() && q('#metrics-w1-preset').value==='typical'")
    record("preset-windows")
    click("#metrics-w1-use_preset")
    wait("t('#metrics-w1-M14_summary').includes('L10 log mean') &&
          t('#metrics-w1-M16_summary').includes('L10 log midpoint') && !q('#metrics-w1-calculate').disabled")
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('15 calculated') && q('#metrics-w1-M12_focus:enabled') &&
          t('#metrics-w1-comparison').includes('L10 log midpoint')")
    for (size in c(list(c(1358L,1089L)), sizes)) {
      resize(size[1],size[2])
      js("q('#metrics-w1-card_M12').scrollIntoView({block:'center',behavior:'instant'})")
      record(paste0("range-",size[1]))
      cat(size[1], js("return ['M11','M12','M13'].map(id=>id+'='+Math.round(rect('#metrics-w1-card_'+id).height)).join(' ')"), "\n")
      if (size[1] == 1358L)
        stopifnot(js("const h=rect('#metrics-w1-card_M12').height;
          return ['M11','M13'].every(id=>Math.abs(rect('#metrics-w1-card_'+id).height-h)<1)"))
      stopifnot(js("const box=rect('#metrics-w1-card_M12'),
        lo=rect('#metrics-w1-M12_value'), hi=rect('#metrics-w1-M12_upper');
        return lo.left>=box.left && lo.right<hi.left && hi.right<=box.right && Math.abs(lo.top-hi.top)<1 &&
          [lo,hi].every(r=>document.elementFromPoint(r.left+r.width/2,r.top+r.height/2)?.tagName==='INPUT') &&
          document.documentElement.scrollWidth<=innerWidth"))
    }
    resize(1358L,1089L)
    click("#metrics-w1-M12_focus")
    wait("q('#metrics-w1-M12_focus .mc-chosen')")
    click("#metrics-w1-card_M12 summary")
    wait("q('#metrics-w1-card_M12 .mc-range')?.checkVisibility()")
    edit("#metrics-w1-M12_value", 2)
    edit("#metrics-w1-M12_upper", 8)
    wait("t('#metrics-w1-M12_summary').includes('2–<8')")
    edit("#metrics-w1-M12_comparison", "above")
    wait("!q('#metrics-w1-M12_upper').checkVisibility() && !q('#metrics-w1-card_M12 .mc-range').checkVisibility()")
    edit("#metrics-w1-M12_comparison", "between")
    wait("q('#metrics-w1-M12_upper').checkVisibility() && t('#metrics-w1-M12_summary').includes('2–<8')")
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('1 calculated · 14 reused')")
    edit("#metrics-w1-M14_value", 8)
    wait("t('#metrics-w1-M14_summary').includes('L8 log mean') && t('#metrics-w1-M16_summary').includes('L10 log midpoint')")
    stopifnot(!length(errors))
    cat("PASS · paired range inputs, focus, edits and independent 10 h dark window defaults\n")
    return(invisible(NULL))
  }
  if (keys) {
    press <- function(key) {
      code <- c(Tab = 9L, Enter = 13L, Escape = 27L, ArrowRight = 39L)
      for (type in c("keyDown", "keyUp"))
        b$Input$dispatchKeyEvent(type = type, key = key, code = key, windowsVirtualKeyCode = code[[key]],
          text = if (type == "keyDown" && key == "Enter") "\r" else "")
    }
    resize(390L,844L)
    click("#metrics-w1-calculate")
    wait("q('#metrics-w1-comparison .mc-person') && !q('html.shiny-busy')")
    wait("q('#metrics-panel_w1 .mc-quick-row a')?.checkVisibility()")
    click("#metrics-panel_w1 .mc-quick-row a")
    wait("document.activeElement?.id==='metrics-w1-answers' && rect('#metrics-w1-answers').bottom < innerHeight")
    click("#metrics-panel_w1 .mv-result-head .mv-jump")
    wait("document.activeElement?.id==='metrics-w1-selected' &&
      rect('#metrics-w1-variable').top >= rect('#metrics-panel_w1 .mc-command').bottom &&
      rect('#metrics-w1-card_M1').bottom < innerHeight")
    cat("PASS · jump to results and back to the first card\n")
    click("#metrics-panel_w1 .mc-links .mc-add")
    wait("q('#metrics-w1-append_minutes a')?.checkVisibility()")
    js("q('#metrics-w1-append_minutes a').focus()")
    press("Enter")
    press("Tab")
    wait("document.activeElement?.id==='metrics-w1-M4_value' && t('#metrics-w1-M4_summary')")
    record("rapid-add")
    cat("PASS · immediate Tab after adding via the dialog\n")
    js("q('[data-family=Spectrum]').focus()")
    press("Enter")
    wait("document.activeElement===q('#metrics-w1-add_mder a')")
    press("Escape")
    wait("document.activeElement===q('[data-family=Spectrum]') && !q('#metrics-w1-add_mder a').checkVisibility()")
    press("Enter")
    press("Enter")
    wait("q('#metrics-w1-M5_numerator')?.checkVisibility()")
    for (entry in list(c("M5_numerator","MEDI"),c("M5_denominator","LIGHT"),c("M2_variable","LIGHT"))) {
      js(sprintf("const e=q('#metrics-w1-%s');e.value='%s';e.dispatchEvent(new Event('change',{bubbles:true}))",entry[1],entry[2]))
    }
    wait("!q('#metrics-w1-calculate').disabled && t('#metrics-w1-M5_summary').includes('MEDI / LIGHT') && !q('html.shiny-busy')")
    click("#metrics-w1-calculate")
    wait("q('#metrics-w1-pair_day') && t('#metrics-w1-status').includes('3 calculated')")
    js("q('#metrics-w1-pair_day').closest('details').querySelector('summary').click()")
    wait("q('.mc-ratio-scroll td')?.checkVisibility()")
    for (size in sizes[3:4]) {
      resize(size[1], size[2])
      js("q('.mc-ratio-scroll').scrollIntoView({block:'center',behavior:'instant'})")
      record(paste0("ratio-", size[1]))
      stopifnot(js("const box=rect('.mc-ratio-scroll');return rect('.mc-ratio-scroll td:nth-child(2)').right<=box.right && box.right<=innerWidth"))
    }
    cat("PASS · category keyboard controls and full first ratio column\n")
    resize(1366L,768L)
    click("#metrics-w1-explore-mode input[value=scatter]")
    wait("q('#metrics-w1-explore-inspect')?.options.length>1 && q('#metrics-w1-explore-plot img')?.checkVisibility()")
    js("q('#metrics-w1-explore-inspect').focus()")
    # Native selects on macOS use ArrowDown to open the system menu.
    # Type the first letter of an IZTECH identifier to choose a result.
    for (type in c("keyDown", "keyUp"))
      b$Input$dispatchKeyEvent(type = type, key = "i", code = "KeyI", windowsVirtualKeyCode = 73L,
        text = if (type == "keyDown") "i" else "")
    wait("q('#metrics-w1-explore-inspect').selectedIndex===1 &&
      t('#metrics-w1-explore-picked').includes('IZTECH_S002') &&
      all('#metrics-w1-explore-picked .mc-chart-day').length===2")
    press("Tab")
    press("Tab")
    wait("document.activeElement===all('#metrics-w1-explore-picked .mc-chart-day')[1]")
    record("chart-keys")
    origin <- js("return document.activeElement.id")
    press("Enter")
    wait("q('#visualize-back_metrics')?.checkVisibility() && q('#visualize-trace img') && q('#visualize-variable').value==='LIGHT'")
    js("q('#visualize-style').scrollIntoView({block:'center',behavior:'instant'})")
    p <- js("const r=rect('#visualize-style label:has(input[value=points])');return [r.left+r.width/2,r.top+r.height/2]")
    b$Input$dispatchMouseEvent(type="mouseMoved", x=p[[1]], y=p[[2]])
    Sys.sleep(.7)
    wait("q('#visualize-style .vis-show-hint') && !q('#visualize-compare .vis-show-hint')")
    press("Escape")
    wait("!q('.vis-show-hint')")
    js("q('#visualize-style input:checked').focus()")
    press("ArrowRight")
    press("Tab")
    wait("q('#visualize-compare .vis-show-hint') && !q('#visualize-style .vis-show-hint')")
    click("#visualize-back_metrics")
    wait(paste0("document.activeElement?.id==='",origin,"'"))
    stopifnot(!length(errors))
    cat("PASS · keyboard scatterplot, second measurement, hint dismissal and return\n")
    return(invisible(NULL))
  }
  nav("dashboard")
  wait("t('.llw-dashboard-shell').includes('IZTECH')")
  record("dashboard")
  nav("summary")
  wait("t('#summary-counts').includes('60 of 60')")
  record("summary")
  nav("metrics")
  wait("q('#metrics-w1-calculate')?.checkVisibility()")
  capture("starter")
  click("#metrics-w1-calculate")
  wait("t('#metrics-w1-status').includes('3 calculated') && q('#metrics-w1-comparison .mc-person .sum-fold')?.checkVisibility()")
  capture("results")
  edit("#metrics-w1-M2_value",750)
  click("#metrics-w1-calculate")
  wait("t('#metrics-w1-status').includes('1 calculated · 2 reused') && q('#metrics-w1-comparison .mc-person .sum-fold')?.checkVisibility()")
  click("#metrics-w1-comparison .mc-person .sum-fold")
  wait("q('#metrics-w1-comparison a.mv-date')?.checkVisibility()")
  capture("expanded", "#metrics-w1-comparison a.mv-date")
  origin <- js("return q('#metrics-w1-comparison a.mv-date').id")
  click(paste0("#",origin))
  wait("q('#visualize-back_metrics')?.checkVisibility() && q('#visualize-trace img') && t('#visualize-day_title').includes('S002')")
  record("day")
  click("#visualize-back_metrics")
  wait(paste0("document.activeElement?.id==='",origin,"' && q('#metrics-w1-M2_value').value==='750'"))
  record("return")
  if (recovery) stopifnot(js("return document.activeElement.getBoundingClientRect().top >= 5"))
  click("#metrics-panel_w1 .mc-preset")
  wait("q('#metrics-w1-preset')?.checkVisibility() && q('#metrics-w1-preset').value==='typical'")
  click("#metrics-w1-use_preset")
  wait("q('#metrics-w1-card_M18') && !q('#metrics-w1-calculate').disabled && !q('#metrics-w1-card_M1')")
  click("#metrics-w1-calculate")
  wait("t('#metrics-w1-status').includes('15 calculated') && q('#metrics-w1-comparison .mc-overall button')")
  capture("typical")
  click("#metrics-w1-card_M16 summary")
  wait("q('#metrics-w1-M16_label')?.checkVisibility()")
  if (recovery) {
    # Walk both ways through the invalid state, preserving the saved run.
    # After an actual Tab the next control must be clear of the sticky bar.
    invalid <- function() {
      js("const f=q('#metrics-w1-M16_value');
        f.scrollIntoView({block:'center',behavior:'instant'}); f.focus(); f.value='0';
        for(const type of ['input','change'])f.dispatchEvent(new Event(type,{bubbles:true}))")
      for (type in c("keyDown", "keyUp"))
        b$Input$dispatchKeyEvent(type = type, key = "Tab", code = "Tab", windowsVirtualKeyCode = 9L)
      wait("q('#metrics-w1-calculate').disabled &&
        t('#metrics-w1-quick_results').includes('M13') && t('#metrics-w1-quick_results').includes('1 to 23') &&
        t('#metrics-w1-quick_results').includes('View previous results')")
    }
    for (size in sizes) {
      resize(size[1],size[2])
      invalid()
      record(paste0("correction-",size[1]))
      stopifnot(js("const f=document.activeElement, r=f.getBoundingClientRect();
        return !!f.closest('#metrics-w1-card_M16') && r.bottom<=innerHeight &&
          rect('#metrics-panel_w1 .mc-command').bottom <= r.top &&
          rect('#metrics-w1-quick_results .mc-correction').top >= 0 &&
          f.contains(document.elementFromPoint(r.left+r.width/2,r.top+r.height/2))"))
      js("const f=q('#metrics-w1-M16_value'); f.focus();f.value='10';
        for(const type of ['input','change'])f.dispatchEvent(new Event(type,{bubbles:true}));f.blur()")
      wait("t('#metrics-w1-calculate').trim()==='Up to date' &&
        !q('#metrics-w1-quick_results .mc-correction') && t('#metrics-w1-status').includes('15 calculated')")
    }
    invalid()
    click("#metrics-w1-quick_results a")
    wait("document.activeElement?.id==='metrics-w1-answers' && rect('#metrics-w1-answers').bottom < innerHeight &&
      t('#metrics-w1-status').includes('Showing calculation') && q('#metrics-w1-comparison .mc-overall')")
    cat("PASS · invalid window, visible correction, restore and read saved results\n")
  }
  edit("#metrics-w1-M16_value",4)
  capture("edit16","#metrics-w1-M16_value")
  click("#metrics-w1-calculate")
  wait("t('#metrics-w1-status').includes('1 calculated · 14 reused')")
  stopifnot(!length(errors))
  cat("PASS · edit, detail, return, long preset, edit and reuse\n")
}
args <- commandArgs(trailingOnly = TRUE)
workflow(as.integer(args[1]), args[2], "keys" %in% args, "recovery" %in% args, "ranges" %in% args, "points" %in% args)
