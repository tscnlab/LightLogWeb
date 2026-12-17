# Exercise a fresh session in headless Chromium. Numerical checks run separately in R.
source("dev/summary-vision/runtime.R")
source("dev/metrics-integration/intervals.R")
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[1]) else 7672L

check_app <- function() {
  b <- chromote::ChromoteSession$new()
  on.exit(b$close())
  b$default_timeout <- 45
  quote_js <- function(x) as.character(jsonlite::toJSON(x,auto_unbox = TRUE))
  js <- function(code) {
    ans <- b$Runtime$evaluate(code, returnByValue = TRUE)
    if (!is.null(ans$exceptionDetails)) stop(ans$exceptionDetails$exception$description)
    ans$result$value
  }
  wait <- function(expression) {
    for (i in seq_len(380L)) {
      ok <- js(paste0("(()=>{const q=s=>document.querySelector(s),t=s=>q(s)?.innerText||'';return !!(",
        expression, ");})()"))
      if (isTRUE(ok)) return(invisible(TRUE))
      Sys.sleep(.12)
    }
    stop("Browser did not reach ", expression, "\n", js("document.body.innerText.slice(-870)"), "\n", paste(errors, collapse=" "))
  }
  choose <- function(selector, value) {
    wait(paste0("q(",quote_js(selector),")?.checkVisibility()"))
    js(sprintf("(()=>{let e=document.querySelector(%s);e.value=%s;e.dispatchEvent(new Event('change',{bubbles:true}));})()",
      quote_js(selector), quote_js(value)))
  }
  click <- function(selector) js(sprintf("document.querySelector(%s).click()",quote_js(selector)))
  button <- function(selector, state = "current") {
    label <- switch(state, current = "Up to date", busy = "Calculating…", "Calculate")
    wait(sprintf("t('%s').trim() === '%s' && q('%s').disabled === %s",
      selector, label, selector, if (state == "ready") "false" else "true"))
  }
  edit <- function(selector, value) {
    wait(paste0("q(", quote_js(selector), ")?.checkVisibility()"))
    js(sprintf("(()=>{const e=document.querySelector(%s);e.focus();e.value=%s;
      for (const type of ['input','change']) e.dispatchEvent(new Event(type,{bubbles:true}));e.blur()})()",
      quote_js(selector), quote_js(as.character(value))))
  }
  # R23. The old server kept sending roughly 40 busy/idle pairs per
  # second, even with no work pending. Allow brief updates as plots settle.
  check_idle <- function() {
    wait("!q('html.shiny-busy')")
    Sys.sleep(1)
    js("window.busyCount=0; $(document).on('shiny:busy.m12check',()=>window.busyCount++); true")
    Sys.sleep(2.5)
    busy <- js("$(document).off('shiny:busy.m12check'); window.busyCount")
    cat("Busy events during 2.5 idle seconds:",busy,"\n")
    stopifnot(busy < 10)
  }
  errors <- character()
  b$Runtime$enable()
  b$Runtime$exceptionThrown(function(event) {
    detail <- event$exceptionDetails
    message <- detail$exception$description %||% detail$exception$value %||% detail$text
    errors <<- c(errors, paste(detail$url, detail$lineNumber, message))
    cat("Browser exception", tail(errors, 1L), "\n")
  })
  b$Emulation$setDeviceMetricsOverride(width=1366L,height=768L,deviceScaleFactor=1,mobile=FALSE)
  b$Page$navigate(paste0("http://127.0.0.1:",port))
  wait("q('#metrics-w1-calculate')?.checkVisibility() && q('#metrics-w1-add_minutes')")
  cat("Initial view ready.\n")
  if ("lightlogr" %in% args) {
    # Use the actual library and its worker rather than a preinstalled copy.
    wait("q('#datasets-example_key')?.selectize && q('#datasets-load_example') && !q('html.shiny-busy')")
    if (!isTRUE(js("document.querySelector('#datasets-load_example').checkVisibility()")))
      click("button[aria-controls=datasets-library]")
    wait("q('#datasets-load_example').checkVisibility()")
    js("document.querySelector('#datasets-example_key').selectize.setValue('sample');true")
    click("#datasets-load_example")
    wait("q('#main_nav a[data-value=dashboard]').classList.contains('active')")
    click("#main_nav a[data-value=metrics]")
    wait("q('#metrics-source').selectedOptions[0].text.includes('sample.data.environment') &&
      t('#metrics-context').includes('Sampling 10 s, 30 s') && q('#metrics-w2-calculate')?.checkVisibility()")
    button("#metrics-w2-calculate", "ready")
    click("#metrics-w2-calculate")
    wait("q('#metrics-w2-comparison .mc-person .sum-fold') && !q('html.shiny-busy')")
    button("#metrics-w2-calculate")
    rows <- js("Array.from(document.querySelectorAll('#metrics-w2-comparison .mv-detail tbody tr'),
      tr=>Array.from(tr.cells,td=>td.textContent.trim()))")
    rows <- do.call(rbind, lapply(rows, unlist))
    stopifnot(nrow(rows) == 36L, all(rows[,14] == "Complete"),
      all(rows[rows[,1] == "Environment",10] == "30 s"),
      all(rows[rows[,1] == "Participant",10] == "10 s"))
    for (name in c("Participant", "Environment")) {
      choose("#metrics-w2-view", name)
      interval <- if (name == "Participant") "10" else "30"
      wait(sprintf("q('#metrics-w2-comparison pre code')?.textContent.includes('epoch = \"%s sec\"') &&
        !q('html.shiny-busy')", interval))
      button("#metrics-w2-calculate")
      stopifnot(js(sprintf("document.querySelector('#metrics-w2-comparison pre').parentElement.textContent.includes('Sampling %s s')", interval)))
      cat(name, "filtered example uses", interval, "s\n")
    }
    choose("#metrics-w2-view", "all")
    click("#metrics-w2-explore-mode input[value=scatter]")
    choose("#metrics-w2-explore-colour", "participant")
    wait("t('#metrics-w2-explore-counts').includes('12 of 12 pairs') &&
      t('#metrics-w2-explore-legend').includes('Environment') &&
      t('#metrics-w2-explore-legend').includes('Participant')")
    stopifnot(!length(errors))
    click("#metrics-w2-explore-mode input[value=table]")
    click("#metrics-panel_w2 .mc-preset")
    wait("q('#metrics-w2-preset')?.checkVisibility()")
    choose("#metrics-w2-preset", "timing")
    wait("q('#metrics-w2-preset').value==='timing' && !q('html.shiny-busy')")
    click("#metrics-w2-use_preset")
    wait("q('#metrics-w2-card_M8') && !q('#metrics-w2-card_M1')")
    button("#metrics-w2-calculate", "ready")
    click("#metrics-w2-calculate")
    wait("t('#metrics-w2-status').includes('5 calculated') && q('#metrics-w2-comparison .mc-overall')")
    wait("q('#metrics-w2-comparison .mv-detail tbody tr') && !q('html.shiny-busy')")
    timing <- js("Array.from(document.querySelectorAll('#metrics-w2-comparison .mv-detail tbody tr'),
      tr=>tr.cells[13].textContent.trim())")
    stopifnot(length(timing) == 40L, all(unlist(timing) == "Complete"), !length(errors))
    calc <- "#metrics-w2-calculate"
    button(calc)
    cat("PASS · LightLogR sidebar example, both intervals, details, filtered R, scatterplot and timing preset\n")
    # A click on a current result is inert. Edits and reversions must work
    # even when the previous calculation contains a mix of group types.
    before <- js("document.querySelector('#metrics-w2-status').innerText")
    click(calc)
    button(calc)
    stopifnot(identical(before, js("document.querySelector('#metrics-w2-status').innerText")))
    edit("#metrics-w2-M6_value", 25)
    button(calc, "invalid")
    wait("q('#metrics-w2-quick_results .mc-correction')?.checkVisibility() &&
      t('#metrics-w2-quick_results').includes('M3') && t('#metrics-w2-quick_results').includes('1 to 23')")
    edit("#metrics-w2-M6_value", 8)
    button(calc, "ready")
    wait("!q('#metrics-w2-quick_results .mc-correction')")
    edit("#metrics-w2-M6_value", 10)
    button(calc)
    edit("#metrics-w2-M6_value", 8)
    button(calc, "ready")
    click(calc)
    wait("t('#metrics-w2-status').includes('1 calculated · 4 reused')")
    button(calc)
    click("#metrics-w2-card_M6 summary")
    edit("#metrics-w2-M6_label", "Morning check")
    button(calc, "ready")
    click(calc)
    wait("t('#metrics-w2-status').includes('0 calculated · 5 reused') &&
      t('#metrics-w2-comparison').includes('Morning check')")
    button(calc)
    stopifnot(!length(errors))
    cat("PASS · Calculate disabled when current or invalid, edit, revert, update, and rename without a worker\n")
    return(invisible(NULL))
  }
  if ("alignment" %in% args) {
    visible <- function(s) wait(sprintf("q('%s')?.checkVisibility() && !q('html.shiny-busy')", s))
    selectize <- function(key, value) {
      wait(sprintf("q('#prepare-%s')?.selectize && q('#prepare-%s').selectize.$control[0].checkVisibility()", key, key))
      js(sprintf("document.querySelector('#prepare-%s').selectize.setValue('%s');true", key, value))
    }
    set_source <- function(step) {
      choose("#metrics-source", step)
      wait("!q('html.shiny-busy') && q('#metrics-opening').hidden")
    }
    open_step <- function(key) {
      wait("q('#prepare-flow_add')?.checkVisibility() && !q('#prepare-flow_add').disabled && t('#prepare-flow_root').includes('Simulated · 1 min') && !q('html.shiny-busy')")
      click("#prepare-flow_add")
      visible(paste0("#prepare-flow_pick_", key))
      click(paste0("#prepare-flow_pick_", key))
      wait("q('#prepare-save_new')?.checkVisibility() && !q('#prepare-save_new').disabled && !q('html.shiny-busy')")
    }
    set_source("dataset_m12sim60")
    visible("#metrics-w2-calculate")
    click("#main_nav a[data-value=prepare]")
    open_step("aggregate")
    selectize("aggregate_interval", "5 minutes")
    selectize("aggregate_alignment", "round")
    selectize("aggregate_missing", "available")
    wait("!q('#prepare-save_new').disabled && !q('html.shiny-busy')")
    click("#prepare-save_new")
    wait("t('#prepare-flow_root').includes('5 minutes · nearest · mean') && !q('#prepare-apply').disabled && !q('html.shiny-busy')")
    click("#prepare-apply")
    wait("t('#prepare-action_status').includes('Recipe applied')")
    cat("Nearest alignment applied.\n")
    edit <- "button[id^=prepare-recipe_edit_]"
    visible(edit)
    click(edit)
    visible("#prepare-save_step")
    wait("q('#prepare-aggregate_alignment').value==='round' && q('#prepare-aggregate_interval').value==='5 minutes'")
    selectize("aggregate_alignment", "ceiling")
    wait("!q('#prepare-save_step').disabled && !q('html.shiny-busy')")
    click("#prepare-save_step")
    wait("t('#prepare-flow_root').includes('5 minutes · ceiling · mean') && !q('#prepare-apply').disabled && !q('html.shiny-busy')")
    click("#prepare-apply")
    wait("t('#prepare-action_status').includes('Recipe applied')")
    click("#main_nav a[data-value=metrics]")
    visible("#metrics-w2-calculate")
    click("#metrics-w2-calculate")
    wait("t('#metrics-w2-comparison').includes('5 min') && t('#metrics-w2-status').includes('3 calculated')")
    stopifnot(!length(errors))
    cat("Saved alignment reopened, changed to Ceiling and recalculated in Metrics.\n")
    return(invisible(NULL))
  }
  if ("adding" %in% args) {
    # Test-only browser timings. Compare like-for-like on an idle server
    # without imposing an absolute limit on different machines.
    start <- function(w) paste0("#metrics-w",w,"-")
    pre <- start(1)
    id <- function(k) paste0(pre,k)
    ready <- function(k) wait(paste0("q('",id(k),"')?.checkVisibility() && !q('html.shiny-busy')"))
    contains <- function(k,v) wait(paste0("t('",id(k),"').includes(",quote_js(v),")"))
    go <- function(source,w) {
      cat("Switch",w,source,"\n")
      choose("#metrics-source",paste0("dataset_m12",source))
      pre <<- start(w)
      ready("calculate")
      click(paste0("#metrics-panel_w", w, " [data-family=Duration]"))
      ready("add_minutes a")
      ready("M3_summary")
    }
    edit <- function(k,v) js(sprintf("(()=>{const e=document.querySelector('%s');e.focus();e.value='%s'; for(const type of ['input','change'])e.dispatchEvent(new Event(type,{bubbles:true}));e.blur()})()",id(k), v))
    calc <- function(n=3) {
      started <- Sys.time()
      click(id("calculate"))
      contains("status",paste(n,"calculated"))
      ready("comparison .mc-overall")
      cat("Click to calculated table (s)", as.numeric(Sys.time() - started, units = "secs"), "\n")
      Sys.sleep(1)
    }
    js("(() => {
      window.llwRecord = null;
      window.llwAdd=(prefix,button,number)=>{
        const q=key=>document.querySelector(prefix+key);
        const old=q('comparison').firstElementChild, initial = q('shelf_options').firstElementChild;
        const r=window.llwRecord={t:performance.now(),ifs:document.querySelectorAll('[data-display-if]').length};
        q(button+' a').click();
        const watch = () => {
          let c=q('card_M'+number);
          if(c && !r.appear){r.appear=Math.round(performance.now()-r.t)}
          if(c && q('M'+number+'_summary')?.textContent?.trim()){
            r.ready=Math.round(performance.now()-r.t);
            r.redraw = old!==q('comparison').firstElementChild;
            r.tiles = initial!==q('shelf_options').firstElementChild;
          }else requestAnimationFrame(watch);
        };
        requestAnimationFrame(watch);
      };
    })()")
    add <- function(n,entry="minutes",label="",modal=FALSE) {
      if(modal){
        click(id("card-list + .mc-links .mc-add"))
        ready(paste0("append_",entry," a"))
        Sys.sleep(.35)
      }
      ready(paste0(if(modal)"append_" else "add_",entry," a"))
      Sys.sleep(.25)
      js(sprintf("window.llwAdd('%s','%s',%d)",pre,paste0(if(modal)"append_" else "add_",entry),n))
      wait("window.llwRecord?.ready && !q('html.shiny-busy')")
      Sys.sleep(.45)
      hit <- js("window.llwRecord")
      js("window.llwRecord=null")
      if(label %in% c("saved", "multi")) stopifnot(!hit$redraw)
      cat(sprintf("%s M%d (%s) %d panels | inserted %d ms | ready %d ms | redraw %s | tiles %s\n",
         label,n,entry,hit$ifs,hit$appear,hit$ready,hit$redraw,hit$tiles))
      ready(paste0("M",n,"_summary"))
    }
    Sys.sleep(2)
    # The first three workspaces have saved results when we reach Temperature.
    {
      click("#metrics-panel_w1 [data-family=Duration]")
      add(4,label="cold")
      add(5,"recorded","cold")
      calc(5)
      add(6,label="saved")
      add(7,label="saved")
      add(8,"recorded","saved",TRUE)
      go("iztechpartial",2)
      calc()
      go("sim1",3)
      calc()
      go("sim10",4)
    }
    choose(id("variable"),"TEMP")
    contains("M1_unit","°C")
    edit("M1_value",10)
    edit("M2_value",20)
    add(4,"pulse_duration","temp")
    edit("M4_value",10)
    click(id("card_M4 summary"))
    ready("M4_across")
    click(id("M4_across"))
    click(id("card_M4 summary"))
    add(5,"recorded","temp")
    calc(5)
    contains("comparison", "Temperature")
    contains("comparison", "330 min")
    stopifnot(!grepl("Check the thresholds", js(sprintf("document.querySelector('%s').innerText", id("problem")))))
    add(6,label="multi")
    add(7,label="multi")
    add(8,label="multi",modal=TRUE)
    stopifnot(!length(errors))
    cat("Repeated card insertions preserved the saved result nodes.\n")
    return(invisible(NULL))
  }
  if ("switch" %in% args) {
    # R28. A selection made while another is still loading used to cause
    # the sidebar and hidden tabs to switch datasets indefinitely.
    original <- "dataset_m12iztechsix"
    gaps <- "dataset_m12simgaps"
    one <- "dataset_m12sim1"
    settled <- function(id) {
      expected <- quote_js(id)
      wait(paste0("q('#metrics-source').value===", expected,
        " && q('#visualize-source').value===", expected,
        " && q('#datasets-dataset_select input:checked')?.value===", expected,
        " && q('#metrics-opening').hidden && !q('#metrics-workspaces').inert && !q('html.shiny-busy')"))
    }
    rapid <- function(via, target, delay) {
      choose("#metrics-source", via)
      Sys.sleep(delay)
      choose("#metrics-source", target)
      wait("!q('#metrics-opening').hidden && q('#metrics-sampling').inert && q('#metrics-workspaces').inert")
      settled(target)
      check_idle()
      settled(target)
    }
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('3 calculated')")
    rapid(one, gaps, .16)
    wait("t('#metrics-sampling').includes('00:45:00') && q('#metrics-exclude_irregular')?.checkVisibility()")
    click("#metrics-exclude_irregular")
    wait("t('#metrics-sampling').includes('2 remaining')")
    wait("Array.from(document.querySelectorAll('#metrics-workspaces [id$=calculate]')).some(e=>e.checkVisibility())")
    js("Array.from(document.querySelectorAll('#metrics-workspaces [id$=calculate]')).find(e=>e.checkVisibility()).click()")
    wait("t('#metrics-workspaces').includes('Recordings excluded from this calculation')")
    click("#metrics-restore_recordings")
    wait("q('#metrics-fix_grid')?.checkVisibility() && q('#metrics-exclude_irregular')?.checkVisibility()")
    click("#metrics-fix_grid")
    wait("q('#main_nav a[data-value=prepare]')?.classList.contains('active')")
    click("#main_nav a[data-value=metrics]")
    settled(gaps)
    rapid(one, original, .42)
    wait("q('#metrics-w1-comparison .mc-overall')?.checkVisibility() && t('#metrics-w1-status').includes('Calculation 1')")
    click("#main_nav a[data-value=visualize]")
    wait("q('#visualize-source')?.checkVisibility()")
    choose("#visualize-source", gaps)
    settled(gaps)
    click("#main_nav a[data-value=summary]")
    wait("q('#summary-source')?.checkVisibility() && q('#summary-source').value==='dataset_m12simgaps'")
    choose("#summary-source", original)
    settled(original)
    click("#main_nav a[data-value=metrics]")
    wait("q('#metrics-w1-comparison .mc-overall')?.checkVisibility()")
    stopifnot(!length(errors))
    cat("PASS · rapid switches both ways, exclusion, Undo, Prepare, Visualize, Summary and saved result\n")
    return(invisible(NULL))
  }
  if ("intervals" %in% args) {
    for (i in seq_along(metric_intervals)) {
      seconds <- metric_intervals[i]
      pre <- paste0("#metrics-w", i + 1L, "-")
      pick <- function(field) paste0(pre, field)
      ready <- function(field) wait(paste0("q('", pick(field), "')?.checkVisibility()"))
      contains <- function(field, value) wait(paste0("t('", pick(field), "').includes(", quote_js(value), ")"))
      choose("#metrics-source", paste0("dataset_m12sim", seconds))
      ready("calculate")
      click(paste0("#metrics-panel_w", i + 1L, " [data-family=Duration]"))
      ready("add_minutes a")
      choose(pick("variable"), "PROBE")
      contains("M1_unit", "unit not specified")
      edit(pick("M1_value"), 1)
      click(pick("add_recorded a"))
      ready("card_M4")
      contains("problem", "Check the thresholds")
      click(pick("calculate"))
      contains("status", "4 calculated")
      wait(paste0("!t('", pick("problem"), "').includes('Check the thresholds')"))
      ready("comparison .mc-overall .sum-fold")
      click(pick("comparison .mc-overall .sum-fold"))
      ready("comparison .mc-days a.mv-date")
      contains("comparison", "Single hit")
      # Compare the displayed durations with the simulated hit and gap in R.
      text <- js(sprintf("Array.from(document.querySelectorAll('%s .mc-days tbody tr')).filter(e=>e.checkVisibility()).map(e=>e.innerText)", pick("comparison")))
      cat("Single hit ·", seconds, "s ·", paste(text, collapse = " / "), "\n")
      stopifnot(length(text) == 2L,
        grepl(if (seconds < 60) paste(seconds, "s") else paste(seconds / 60, "min"), text[[1]], fixed = TRUE),
        grepl("0 min", text[[2]], fixed = TRUE), grepl("Observed only", text[[2]], fixed = TRUE))
      edit(pick("M1_value"), 2)
      contains("status", "Settings changed")
      click(pick("calculate"))
      contains("status", "1 calculated · 3 reused")
      button(pick("calculate"))
      choose(pick("variable"), "TEMP")
      contains("M1_unit", "°C")
      contains("problem", "Check the thresholds")
      edit(pick("M1_value"), -1.5)
      edit(pick("M2_value"), 0)
      click(pick("calculate"))
      contains("comparison", "Temperature (°C)")
      contains("comparison", "≥ -1.5 °C")
      wait(paste0("!t('", pick("problem"), "').includes('Check the thresholds')"))
      for (mode in c("distribution", "scatter")) {
        click(pick(paste0("explore-mode input[value=", mode, "]")))
        ready("explore-plot img")
        contains("explore-heading", "°C")
        wait("!q('html.shiny-busy')")
      }
      click(pick("explore-mode input[value=table]"))
      ready("comparison .mc-days a.mv-date")
      if (seconds %in% c(1, 300, 3600)) {
        click(pick("comparison .mc-days a.mv-date"))
        wait("q('#visualize-back_metrics')?.checkVisibility() && q('#visualize-trace img')?.checkVisibility()")
        wait("q('#visualize-resolution')?.checkVisibility()")
        if (seconds == 1) {
          wait("t('#visualize-legend').includes('65,000') || document.body.innerText.includes('65,000 sampling slots')")
          # Simulate rapid native selects while the dense plot is rendering.
          choose("#visualize-clock", "3600")
          Sys.sleep(.11)
          choose("#visualize-clock", "21600")
          wait("q('#visualize-clock').value==='21600' && document.body.innerText.includes('06:00–') && !q('html.shiny-busy')")
          check_idle()
          choose("#visualize-resolution", "full")
          wait("q('#visualize-style')?.checkVisibility() && !document.body.innerText.includes('Each point averages') && !q('html.shiny-busy')")
          stopifnot(identical(js("document.querySelector('#visualize-clock').value"), "21600"))
          choose("#visualize-resolution", "means")
          wait("document.body.innerText.includes('Each point averages') && !q('#visualize-style').checkVisibility() && !q('html.shiny-busy')")
          stopifnot(identical(js("document.querySelector('#visualize-clock').value"), "21600"))
          choose("#visualize-resolution", "auto")
          wait("document.body.innerText.includes('65,000 sampling slots')")
        }
        click("#visualize-back_metrics")
        ready("comparison .mc-days a.mv-date")
      }
      cat("PASS ·", seconds, "s · add, edit, reuse, signed threshold and charts\n")
    }
    choose("#metrics-source", "dataset_m12simgaps")
    wait("q('#metrics-exclude_irregular')?.checkVisibility() && t('#metrics-sampling').includes('00:45:00')")
    wait("!Array.from(document.querySelectorAll('#metrics-workspaces [id$=calculate]')).some(e=>e.checkVisibility())")
    click("#metrics-exclude_irregular")
    pre <- "#metrics-w8-"
    ready("calculate")
    click(pick("calculate"))
    contains("status", "3 calculated")
    contains("comparison", "2 people")
    contains("comparison", "Recordings excluded from this calculation")
    choose(pick("variable"), "ACTIVITY")
    contains("M1_unit", "counts")
    edit(pick("M1_value"), 50)
    edit(pick("M2_value"), 0)
    click(pick("card_M2 summary"))
    choose(pick("M2_comparison"), "below")
    contains("card_M2 h3", "at or below")
    click(pick("calculate"))
    contains("comparison", "Activity (counts)")
    contains("comparison", "≤ 0 counts")
    click("#metrics-restore_recordings")
    wait("q('#metrics-exclude_irregular')?.checkVisibility() && !q('#metrics-w8-calculate').checkVisibility()")
    click("#metrics-fix_grid")
    wait("q('#main_nav a[data-value=prepare]')?.classList.contains('active')")
    click("#main_nav a[data-value=metrics]")
    wait("q('#metrics-exclude_irregular')?.checkVisibility()")
    choose("#metrics-source", "dataset_m12simspacing")
    wait("t('#metrics-sampling').includes('Duplicate timestamp') && t('#metrics-sampling').includes('Uneven spacing') && t('#metrics-sampling').includes('15 min apart')")
    click("#metrics-exclude_irregular")
    wait("q('#metrics-w9-calculate')?.checkVisibility() && t('#metrics-sampling').includes('1 remaining')")
    choose("#metrics-source", "dataset_m12simmixed")
    pre <- "#metrics-w10-"
    ready("calculate")
    choose(pick("variable"), "TEMP")
    contains("M1_unit", "°C")
    edit(pick("M1_value"), 10)
    click(pick("calculate"))
    contains("status", "3 calculated")
    contains("comparison", "45 s, 90 s, 30 min")
    contains("comparison", "330 min")
    click(pick("flat"))
    ready("comparison .mc-flat")
    contains("comparison", "360 min")
    contains("comparison", "300 min")
    wait("!q('html.shiny-busy')")
    stopifnot(!length(errors))
    cat("PASS · activity, gap detection, exclusion, undo, Prepare and mixed rates\n")
    return(invisible(NULL))
  }
  if ("days" %in% args) {
    b$Emulation$setDeviceMetricsOverride(width=1356L,height=1200L,deviceScaleFactor=1,mobile=FALSE)
    choose("#metrics-source","dataset_m12iztechpartial")
    wait("q('#metrics-w2-calculate')?.checkVisibility() && !q('#metrics-w1-calculate').checkVisibility()")
    click("#metrics-w2-calculate")
    wait("q('#metrics-w2-comparison .mc-overall') && t('#metrics-w2-comparison').includes('Weekend')")
    wait("!q('#metrics-w2-comparison .collapsing') && document.fonts.status==='loaded'")
    Sys.sleep(.7)
    gaps <- unlist(js("(() => {
      const r = Array.from(document.querySelectorAll('#metrics-w2-comparison tr.mc-overall'),
        e => e.getBoundingClientRect());
      return [r[1].top-r[0].bottom, r[2].top-r[1].bottom];
    })()"))
    cat("Overall, Weekday, Weekend gaps", gaps, "\n")
    stopifnot(abs(diff(gaps)) < 1, all(gaps > 0))

    # Click a visible complete-day marker. Use the rendered colour and plot
    # bounds so different axis label widths do not shift clicks onto empty space.
    for (mode in c("distribution","scatter")) {
      click(paste0("#metrics-w2-explore-mode input[value=", mode, "]"))
      # The previous plot and its link remain visible during a mode change.
      # Click only when the new plot is ready and the old selection has cleared.
      alt <- if (mode == "scatter") "Scatterplot" else "Distribution"
      wait(sprintf("q('#metrics-w2-explore-plot img')?.alt.startsWith('%s') &&
        q('#metrics-w2-explore-plot img').naturalWidth>0 && q('#metrics-w2-explore-plot img').checkVisibility() &&
        !q('#metrics-w2-explore-picked .mc-chart-day') && !q('html.shiny-busy')", alt))
      Sys.sleep(1)
      js("document.querySelector('#metrics-w2-explore-plot img').scrollIntoView({block:'center',behavior:'instant'})")
      Sys.sleep(.6)
      box <- unlist(js("(() => {
        const r = document.querySelector('#metrics-w2-explore-plot img').getBoundingClientRect();
        return [r.x, r.y, r.width, r.height];
      })()"))
      im <- png::readPNG(jsonlite::base64_dec(b$Page$captureScreenshot()$data))
      xy <- which(abs(im[,,1]-19/255)<.003 & abs(im[,,2]-103/255)<.003 & abs(im[,,3]-110/255)<.003,
        arr.ind = TRUE)
      xy <- xy[xy[,2]>box[1]+4 & xy[,2]<box[1]+box[3]-3 & xy[,1]>box[2]+3 &
        xy[,1]<box[2]+.71*box[4], , drop = FALSE]
      stopifnot(nrow(xy) > 0L)
      pixel <- xy[which.min((xy[,2]-box[1]-.5*box[3])^2 + (xy[,1]-box[2]-.45*box[4])^2), ]
      for (type in c("mousePressed", "mouseReleased"))
        b$Input$dispatchMouseEvent(type=type, x=pixel[2], y=pixel[1], button="left", clickCount=1)
      wait("q('#metrics-w2-explore-picked .mc-chart-day')?.checkVisibility()")
      wait("!q('html.shiny-busy') && q('#metrics-w2-explore-plot img').complete")
      # Only the outer selection ring uses black. Check at the point that
      # received the click, allowing the plot to move as details appear.
      offset <- unlist(js("(() => {
        const r = document.querySelector('#metrics-w2-explore-plot img').getBoundingClientRect();
        return [r.y, r.x];
      })()")) - rev(box[1:2])
      centre <- round(pixel + offset)
      selected <- png::readPNG(jsonlite::base64_dec(b$Page$captureScreenshot()$data))
      region <- selected[centre[1] + (-20:20), centre[2] + (-20:20), 1:3]
      stopifnot(sum(apply(region, 1:2, max) < .04) > 20L)
      day <- js("document.querySelector('#metrics-w2-explore-picked .mc-chart-day').id")
      choose("#metrics-w2-explore-colour", "day_type")
      wait("q('#metrics-w2-explore-plot img').alt.includes('Coloured by Weekday/weekend') &&
        t('#metrics-w2-explore-legend').includes('Partial') && t('#metrics-w2-explore-legend').includes('Weekend')")
      stopifnot(identical(js("document.querySelector('#metrics-w2-explore-picked .mc-chart-day').id"), day))
      target <- js("document.querySelector('#metrics-w2-explore-picked .mc-picked > span').innerText.split(' · ').slice(0,2)")
      click(paste0('#', day))
      wait("document.activeElement?.id==='visualize-back_metrics' && q('#visualize-trace img')?.checkVisibility()")
      for (value in target) wait(paste0("t('#visualize-scope').includes(", quote_js(value), ")"))
      click("#visualize-back_metrics")
      wait(paste0("document.activeElement?.id==='", day, "'"))
      Sys.sleep(.8)
      stopifnot(identical(js("document.activeElement.id"), day))
      stopifnot(identical(js("document.querySelector('#metrics-w2-explore-colour').value"), "day_type"))
      choose("#metrics-w2-explore-colour", "window")
      cat(mode, "day and return passed.\n")
    }
    click("#metrics-w2-explore-mode input[value=distribution]")
    choose("#metrics-w2-explore-style", "histogram")
    wait("!q('#metrics-w2-explore-picked .mc-chart-day') && !q('html.shiny-busy')")
    stopifnot(!length(errors))
    return(invisible(NULL))
  }
  if ("typical" %in% args) {
    click("#metrics-panel_w1 .mc-preset")
    wait("q('#metrics-w1-preset')?.checkVisibility() && q('#metrics-w1-preset').value==='typical'")
    click("#metrics-w1-use_preset")
    wait("q('#metrics-w1-card_M18') && !q('#metrics-w1-card_M1')")
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('15 calculated') && q('#metrics-w1-comparison .mc-overall button')")
    check_idle()
    click("#metrics-w1-comparison .mc-overall button")
    wait("q('#metrics-w1-comparison .mc-means:not(.mc-top) button')?.checkVisibility()")
    click("#metrics-w1-comparison .mc-means:not(.mc-top) button")
    wait("q('#metrics-w1-comparison a.mv-date')?.checkVisibility()")
    button("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('15 calculated') && q('#metrics-w1-comparison a.mv-date')?.checkVisibility()")
    check_idle()
    cat("Typical preset, folds and disabled Calculate passed.\n")
    stopifnot(!length(errors))
    return(invisible(NULL))
  }
  if ("background" %in% args) {
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('Calculating')")
    click("#main_nav a[data-value=group]")
    wait("q('#main_nav a[data-value=group]').classList.contains('active')")
    button("#metrics-w1-calculate")
    click("#main_nav a[data-value=metrics]")
    wait("q('#metrics-w1-comparison .mc-overall')?.checkVisibility() && t('#metrics-w1-status').includes('3 calculated')")
    cat("Background calculation survived the visit to Group.\n")
    stopifnot(!length(errors))
    return(invisible(NULL))
  }
  if ("numbering" %in% args) {
    cards <- function(count) {
      expected <- paste0("M", seq_len(count), recycle0 = TRUE)
      wait(sprintf("Array.from(document.querySelectorAll('#metrics-w1-card-list .mc-id .mc-number'),
        n=>n.textContent).join(',')==='%s' && !q('html.shiny-busy')", paste(expected, collapse = ",")))
      stopifnot(js("Array.from(document.querySelectorAll('#metrics-w1-card-list article')).every((card,i)=>
        card.querySelector('.mc-remove a').title==='Remove M'+(i+1) &&
        Array.from(card.querySelectorAll('.mc-number')).every(e=>e.textContent==='M'+(i+1)))"))
    }
    preset <- function(value, n) {
      click("#metrics-panel_w1 .mc-preset")
      choose("#metrics-w1-preset", value)
      wait(sprintf("q('#metrics-w1-preset').value==='%s' && !q('html.shiny-busy')", value))
      click("#metrics-w1-use_preset")
      cards(n)
    }
    cards(3)
    preset("typical", 15)
    preset("episodes", 3)
    wait("q('#metrics-w1-M21_value')?.checkVisibility()")
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('3 calculated') && t('#metrics-w1-timeline-head').includes('M3')")
    click("#metrics-w1-M21_remove a")
    cards(2)
    wait("t('#metrics-w1-timeline-head').includes('P3') && t('#metrics-w1-status').includes('P numbers')")
    click("[data-family=Level]")
    click("#metrics-w1-add_level a")
    wait("q('#metrics-w1-M22_value')?.checkVisibility() && t('#metrics-w1-notice').includes('Added M3')")
    cards(3)
    wait("q('#metrics-w1-M22_focus').disabled && !q('#metrics-w1-timeline-head a[href$=card_M22]')")
    click("#metrics-w1-card_M20 summary")
    edit("#metrics-w1-M20_value", 975)
    click("#metrics-w1-M20_focus")
    wait("t('#metrics-w1-focus_names').includes('M2')")
    click("#metrics-w1-M19_remove a")
    cards(2)
    wait("t('#metrics-w1-focus_names').trim()==='Focused · M1' &&
      t('#metrics-w1-timeline-head a[href$=card_M20]').includes('M1') &&
      q('#metrics-w1-card_M20 .mc-settings').open && q('#metrics-w1-M20_value').value==='975'")
    edit("#metrics-w1-M20_value", 250)
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('1 calculated · 1 reused') && !q('html.shiny-busy')")
    click("#metrics-w1-clear_focus")
    click("#metrics-w1-explore-mode input[value=table]")
    wait("t('#metrics-w1-comparison a[href$=card_M22]').includes('M2') &&
      t('#metrics-w1-comparison a[href$=card_M20]').includes('M1')")
    click("#metrics-w1-explore-mode input[value=scatter]")
    wait("q('#metrics-w1-explore-x')?.selectedOptions[0].text.endsWith('M1') &&
      q('#metrics-w1-explore-y')?.selectedOptions[0].text.endsWith('M2')")
    click("#metrics-w1-M20_remove a")
    cards(1)
    click("#metrics-w1-M22_remove a")
    cards(0)
    click("#metrics-w1-add_level a")
    wait("q('#metrics-w1-M23_value')?.checkVisibility()")
    cards(1)
    click("#metrics-w1-calculate")
    wait("t('#metrics-w1-status').includes('1 calculated · 0 reused')")
    stopifnot(!length(errors))
    cat("PASS · presets, removal, replacement, stale results, focus, links, reuse, and restart at M1\n")
    return(invisible(NULL))
  }
  if ("timeline" %in% args) {
    # Replace an existing calculation to exercise date link cleanup.
    click("#metrics-w1-calculate")
    wait("q('#metrics-w1-comparison .mc-overall')")
    click("#metrics-panel_w1 .mc-preset")
    wait("q('#metrics-w1-preset')?.checkVisibility()")
    choose("#metrics-w1-preset","episodes")
    wait("t('#metrics-w1-metric-presets').includes('Compare pulses')")
    click("#metrics-w1-use_preset")
    wait("q('#metrics-w1-card_M6') && !q('#metrics-w1-card_M1')")
    button("#metrics-w1-calculate", "ready")
    click("#metrics-w1-calculate")
    wait("q('#metrics-w1-to_timeline_M6 a')?.checkVisibility()")
    click("#metrics-w1-to_timeline_M6 a")
    wait("q('#metrics-w1-timeline-plot img')?.checkVisibility() && q('#metrics-w1-timeline-period').options.length>1")
    wait("!q('.mt-hour').checkVisibility() && t('#metrics-w1-timeline-head').includes('M3') &&
      t('#metrics-w1-card_M4 .mc-id').includes('M1') && t('#metrics-w1-card_M5 .mc-id').includes('M2')")
    click("#metrics-w1-timeline-intervals .mt-events:nth-child(2) summary")
    click("#metrics-w1-timeline-code summary")
    click(".mt-work details:has(#metrics-w1-timeline-minutes) > summary")
    wait("q('#metrics-w1-timeline-sample_page')?.options.length===12 &&
      t('#metrics-w1-timeline-minutes').includes('00:00')")
    choose("#metrics-w1-timeline-range", "events")
    wait("t('#metrics-w1-timeline-window').includes('Event window') && !q('.mt-hour').checkVisibility() &&
      q('#metrics-w1-timeline-sample_page')?.options.length===2 &&
      q('#metrics-w1-timeline-minutes tbody td')?.innerText.startsWith('11:')")
    expanded <- "q('.mt-events:nth-child(2)').open && !q('.mt-events:first-child').open &&
      q('#metrics-w1-timeline-minutes').closest('details').open && q('#metrics-w1-timeline-code details').open"
    wait(expanded)
    day <- js("document.querySelector('#metrics-w1-timeline-period').options[1].value")
    choose("#metrics-w1-timeline-period", day)
    choose("#metrics-w1-timeline-range", "hour")
    wait("t('#metrics-w1-timeline-info').includes('08 Jan') && q('#metrics-w1-timeline_day')?.checkVisibility()")
    wait("q('.mt-hour').checkVisibility() && !q('#metrics-w1-timeline-sample_page') &&
      t('#metrics-w1-timeline-window').includes('11:00') && !q('html.shiny-busy')")
    wait(expanded)
    for (width in c(1381L, 390L, 320L)) {
      b$Emulation$setDeviceMetricsOverride(width=width,height=1089L,deviceScaleFactor=1,mobile=FALSE)
      wait("q('.mt-stepper .selectize-input')?.checkVisibility() && !q('html.shiny-busy')")
      rects <- do.call(rbind, lapply(js("Array.from(document.querySelectorAll('.mt-stepper .btn, .mt-stepper .selectize-input'),
        e=>{const r=e.getBoundingClientRect();return [r.top,r.bottom,r.right]})"), unlist))
      cat(width, "hour control heights", rects[,2]-rects[,1], "\n")
      stopifnot(nrow(rects)==3, diff(range(rects[,1])) < 1, diff(range(rects[,2])) < 1, max(rects[,3])<=width)
    }
    b$Emulation$setDeviceMetricsOverride(width=1381L,height=1089L,deviceScaleFactor=1,mobile=FALSE)
    js("window.openEvents=document.querySelectorAll('.mt-events')[1];true")
    click("#metrics-w1-timeline-next_hour")
    wait("t('#metrics-w1-timeline-window').includes('12:00–13:00') &&
      q('#metrics-w1-timeline-minutes tbody td').innerText==='12:00' && !q('html.shiny-busy')")
    wait(expanded)
    stopifnot(js("window.openEvents===document.querySelectorAll('.mt-events')[1]"))
    click("#metrics-w1-timeline-previous_hour")
    wait("t('#metrics-w1-timeline-window').includes('11:00–12:00')")
    wait(expanded)
    cat("Timeline range, readings, disclosure persistence and stepper passed.\n")
    click("#metrics-w1-card_M6 summary")
    wait("q('#metrics-w1-M6_across')?.checkVisibility()")
    click("#metrics-w1-M6_across")
    wait("q('#metrics-w1-M6_label')?.placeholder?.endsWith('⇥')")
    button("#metrics-w1-calculate", "ready")
    click("#metrics-w1-calculate")
    wait("q('#metrics-w1-timeline-plot img')?.checkVisibility() && t('#metrics-w1-timeline-head').includes('⇥') && t('#metrics-w1-status').includes('1 calculated · 2 reused')")
    wait("t('#metrics-w1-timeline-info').includes('08 Jan') && q('#metrics-w1-timeline-range').value==='hour'")
    cat("Timeline and automatic name passed.\n")
    click("#metrics-w1-M6_focus")
    wait("t('#metrics-w1-timeline-range').includes('Whole recording')")
    choose("#metrics-w1-timeline-range", "recording")
    wait("t('#metrics-w1-timeline-window').includes('Whole recording') && !q('.mt-hour').checkVisibility() &&
      q('#metrics-w1-timeline-sample_page')?.options.length===72")
    choose("#metrics-w1-timeline-range", "hour")
    wait("q('#metrics-w1-timeline_day')?.checkVisibility()")
    date <- js("document.querySelector('#metrics-w1-timeline-period').value")
    click("#metrics-w1-timeline_day")
    wait("q('#visualize-back_metrics')?.checkVisibility() && q('#visualize-trace img')")
    click("#visualize-back_metrics")
    wait("document.activeElement?.id==='metrics-w1-timeline_day' && q('#metrics-w1-timeline-range').value==='hour'")
    wait("document.activeElement.getBoundingClientRect().top >= 5")
    stopifnot(identical(js("document.querySelector('#metrics-w1-timeline-period').value"), date))
    click("#metrics-w1-explore-mode input[value=table]")
    wait("q('#metrics-w1-to_timeline_M6 a')?.checkVisibility()")
    click("#metrics-w1-to_timeline_M6 a")
    wait("q('#metrics-w1-timeline-plot img')?.checkVisibility()")
    cat("Timeline day return and table link passed.\n")
    click("#metrics-policy")
    wait("q('#dashboard-daily_policy input')?.checkVisibility()")
    choose("#dashboard-daily_policy input", "90")
    click("#dashboard-daily_policy button.action-button")
    wait("t('#dashboard-daily_policy').includes('90%') && t('#dashboard-daily_policy').includes('Summary and Metrics')")
    click("#main_nav a[data-value=metrics]")
    wait("t('#metrics-w1-status').includes('Settings changed') && !q('#metrics-w1-timeline_day')")
    cat("Dashboard change invalidates links.\n")
    stopifnot(!length(errors))
    return(invisible(NULL))
  }
  # On a desktop the category and threshold label share a row, even when
  # Focus appears. Check positions instead of depending on a particular font.
  check_card <- function() {
    stopifnot(isTRUE(js("(() => {
      const card = document.querySelector('#metrics-w1-card_M2');
      const box = s => card.querySelector(s).getBoundingClientRect();
      const badge = box('.mc-id'), label = box('.mc-levels label'), focus = box('.mc-focus');
      const title = box('h3'), field = box('.mc-levels input');
      return badge.top < label.bottom && label.top < badge.bottom &&
        Math.max(badge.right, focus.right) <= label.left &&
        title.left < field.left && title.top < field.bottom && field.top < title.bottom &&
        field.right <= box('.mc-remove a').left && field.bottom <= box('summary').top;
    })()")))
  }
  wait("t('#metrics-w1-card_M2 h3') && document.fonts.status==='loaded'")
  check_card()
  click("#metrics-w1-calculate")
  wait("q('#metrics-w1-comparison .mc-overall') && q('#metrics-w1-M2_focus:enabled')")
  check_card()
  cat("Calculated.", js("document.querySelector('#metrics-w1-status').innerText"), "\n")
  wait("q('#metrics-w1-comparison .mc-means:not(.mc-top) button')?.checkVisibility()")
  click("#metrics-w1-comparison .mc-means:not(.mc-top) button")
  wait("q('#metrics-w1-comparison a.mv-date')?.checkVisibility()")
  origin <- js("document.querySelector('#metrics-w1-comparison a.mv-date').id")
  click(paste0("#",origin))
  wait("q('#visualize-back_metrics')?.checkVisibility() && t('#visualize-back_metrics').includes('Metrics') && q('#visualize-trace img')")
  click("#visualize-back_metrics")
  wait(paste0("document.activeElement?.id==='",origin,"'"))
  check_idle()
  cat("Date return passed.\n")
  choose("#metrics-source","dataset_m12iztechpartial")
  wait("q('#metrics-w2-calculate')?.checkVisibility() && !q('#metrics-w1-calculate').checkVisibility()")
  click("#metrics-w2-calculate")
  wait("q('#metrics-w2-comparison .mc-overall') && t('#metrics-w2-comparison').includes('Weekend')")
  wait("t('#metrics-w2-comparison').includes('Each person’s mean counts once within each group')")
  click("#metrics-w2-mean_weight input[value=days]")
  wait("t('#metrics-w2-comparison').includes('Each eligible daily result counts once')")
  click("#metrics-w2-complete_means")
  wait("q('#metrics-w2-complete_means').checked && t('#metrics-w2-comparison').includes('Each eligible daily result counts once')")
  check_idle()
  # Open Weekend and S002 inside the nested Overall section. Keyboard
  # focus should return to the same date, even with both filters changed.
  group <- js("Array.from(document.querySelectorAll('#metrics-w2-comparison .mc-overall button')).find(e=>e.innerText.includes('Weekend')).id")
  click(paste0("#",group))
  section <- paste0("#",js(sprintf("document.getElementById('%s').getAttribute('aria-controls')",group)))
  person <- paste(section,".mc-means:not(.mc-top) button")
  wait(paste0("q('",person,"')?.checkVisibility()"))
  click(person)
  wait(paste0("q('",section," a.mv-date')?.checkVisibility()"))
  link <- js(sprintf("Array.from(document.querySelectorAll('%s a.mv-date')).find(e=>e.innerText.includes('12 Jan')&&e.checkVisibility()).id",section))
  for (i in 1:2) {
    click(paste0("#",link))
    wait("q('#visualize-back_metrics')?.checkVisibility() && q('#visualize-trace img')")
    click("#visualize-back_metrics")
    wait(paste0("document.activeElement?.id==='",link,"'"))
    Sys.sleep(1.2)
    stopifnot(identical(js("document.activeElement.id"),link))
    b$Input$dispatchKeyEvent(type = "keyDown", key = "Tab", code = "Tab", windowsVirtualKeyCode = 9L)
    b$Input$dispatchKeyEvent(type = "keyUp", key = "Tab", code = "Tab", windowsVirtualKeyCode = 9L)
    next_id <- js("document.activeElement.id")
    cat("Return from Weekend date, next focus:", next_id, "\n")
    stopifnot(startsWith(next_id, "metrics-w2-fold_"))
  }
  choose("#metrics-source","dataset_m12iztechsix")
  wait("q('#metrics-w1-comparison a.mv-date')?.checkVisibility()")
  cat("Weekday/weekend and session switch passed.\n")
  click("#metrics-panel_w1 [data-family=Duration]")
  click("#metrics-w1-shelf_options .mc-tile")
  wait("!!q('#metrics-w1-card_M4')")
  button("#metrics-w1-calculate", "ready")
  click("#metrics-w1-calculate")
  wait("t('#metrics-w1-status').includes('1 calculated · 3 reused')")
  cat("Incremental calculation passed.\n")
  wait("q('#metrics-w1-explore-mode input[value=scatter]')?.checkVisibility() && !q('html.shiny-busy')")
  click("#metrics-w1-explore-mode input[value=scatter]")
  wait("q('#metrics-w1-explore-plot img')?.checkVisibility() && t('#metrics-w1-explore-legend').includes('Pearson')")
  cat("Scatterplot ready.\n")
  choose("#metrics-source","dataset_m12iztech")
  wait("q('#metrics-w3-calculate')?.checkVisibility() && q('#metrics-w3-variable').value==='LIGHT'")
  click("#metrics-w3-calculate")
  wait("t('#metrics-w3-comparison').includes('UTC') && q('#metrics-w3-comparison .mc-overall')")
  check_idle()
  cat("Scatterplot and UTC dataset passed.\n")
  stopifnot(!length(errors))
}
check_app()
