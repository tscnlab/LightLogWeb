# Drive a new session of the normal app. Optional screenshots go to the
# directory in LLW_SUMMARY_CAPTURE_DIR. Scientific checks live in verify.R.
source("dev/summary-vision/runtime.R")
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[1]) else 7602L

check_app <- function() {
  b <- chromote::ChromoteSession$new()
  on.exit(b$close())
  quote_js <- function(x) as.character(jsonlite::toJSON(x,auto_unbox = TRUE))
  js <- function(code) {
    ans <- b$Runtime$evaluate(code, returnByValue = TRUE)
    if (!is.null(ans$exceptionDetails)) stop(ans$exceptionDetails$exception$description)
    ans$result$value
  }
  wait <- function(expression) {
    for (i in seq_len(650L)) {
      ok <- js(paste0("(()=>{const q=s=>document.querySelector(s),t=s=>q(s)?.innerText||'',img=q('#summary-distribution img');return (",
        expression, ");})()"))
      if (isTRUE(ok)) return(invisible(TRUE))
      Sys.sleep(.12)
    }
    stop("Browser did not reach ",expression,"\n",js("JSON.stringify({tab:document.querySelector('#main_nav .active')?.dataset.value,point:window.summaryPointEvents,dayEvents:window.summaryDayEvents?.slice(-8),focus:document.activeElement?.outerHTML.slice(0,150),profile:document.querySelector('#visualize-trace img')?.alt,scope:document.querySelector('#summary-chart_caption')?.innerText,dates:document.querySelector('#summary-window')?.innerText,tree:document.querySelector('#summary-tree')?.innerText.slice(0,700),errors:[...document.querySelectorAll('.shiny-output-error')].filter(e=>e.checkVisibility()).map(e=>e.innerText)})"))
  }
  choose <- function(selector, value) {
    wait(paste0("q(",quote_js(selector),")?.checkVisibility()"))
    js(sprintf("(()=>{let e=document.querySelector(%s);e.value=%s;e.dispatchEvent(new Event('change',{bubbles:true}));})()",
      quote_js(selector), quote_js(value)))
  }
  click <- function(selector) js(sprintf("document.querySelector(%s).click()",quote_js(selector)))
  open_person <- function(id) {
    selector <- quote_js(paste0("button[data-participant=",id,"]"))
    wait(paste0("!!q(",selector,")"))
    js(paste0("{const el=document.querySelector(",selector,");const parent=el.closest('.collapse');if(parent && !parent.classList.contains('show'))document.querySelector('[aria-controls=\"'+parent.id+'\"]').click()}"))
    wait(paste0("q(",selector,")?.checkVisibility()"))
    js(paste0("{const el=document.querySelector(",selector,");if(el.getAttribute('aria-expanded')!=='true')el.click()}"))
  }
  keyboard <- function(selector) {
    wait(paste0("q(",quote_js(selector),")?.checkVisibility()"))
    js(sprintf("document.querySelector(%s).focus()", quote_js(selector)))
    b$Input$dispatchKeyEvent(type = "keyDown", key = "Enter", code = "Enter", windowsVirtualKeyCode = 13L)
    b$Input$dispatchKeyEvent(type = "keyUp", key = "Enter", code = "Enter", windowsVirtualKeyCode = 13L)
  }
  press_enter <- function() {
    b$Input$dispatchKeyEvent(type = "keyDown", key = "Enter", code = "Enter", text = "\r", unmodifiedText = "\r", windowsVirtualKeyCode = 13L)
    b$Input$dispatchKeyEvent(type = "keyUp", key = "Enter", code = "Enter", windowsVirtualKeyCode = 13L)
  }
  person_chip <- function(id) paste0("#summary-people_control .selectize-input .item[data-value='id:",id,"']")
  add_person <- function(id, query = id) {
    click("#summary-people_control .selectize-input input")
    for (letter in strsplit(query, "", fixed = TRUE)[[1]]) {
      code <- utf8ToInt(toupper(letter))
      b$Input$dispatchKeyEvent(type = "keyDown", key = letter, text = letter, windowsVirtualKeyCode = code)
      b$Input$dispatchKeyEvent(type = "keyUp", key = letter, windowsVirtualKeyCode = code)
    }
    option <- paste0("#summary-people_control .option[data-value='id:", id, "']")
    wait(paste0("q(",quote_js(option),")?.checkVisibility()"))
    press_enter()
    wait(paste0("q(",quote_js(person_chip(id)),")?.checkVisibility()"))
  }
  clear_people <- function() {
    if (isTRUE(js("!!document.querySelector('#summary-people_control .item')"))) {
      wait("q('#summary-clear_person')?.checkVisibility()")
      click("#summary-clear_person")
      wait("!q('#summary-people_control .item')")
    }
  }
  only_person <- function(id) {
    if (!isTRUE(js(paste0("document.querySelectorAll('#summary-people_control .item').length===1 && !!document.querySelector(",quote_js(person_chip(id)),")")))) {
      clear_people()
      add_person(id)
    }
  }
  size <- function(w) b$Emulation$setDeviceMetricsOverride(width=as.integer(w), height=900L, deviceScaleFactor=1, mobile=FALSE)
  snap <- function(name) {
    dir <- Sys.getenv("LLW_SUMMARY_CAPTURE_DIR")
    if (nzchar(dir)) writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(format="png")$data), file.path(dir,name))
  }
  errors <- character()
  b$Runtime$enable()
  b$Runtime$exceptionThrown(function(event) errors <<- c(errors,event$exceptionDetails$text))
  size(1440)
  b$Page$navigate(paste0("http://127.0.0.1:",port))
  initial <- "t('#summary-value_overall')==='113.9 min' && t('#summary-counts').includes('36 of 36') && img?.complete && img.alt.includes('6 participants')"
  wait(initial)
  wait("Array.from(q('#summary-tree').querySelectorAll('button[data-participant]')).every(b=>!b.checkVisibility()) && Array.from(q('#summary-tree').querySelectorAll('button[aria-expanded]')).every(b=>b.getAttribute('aria-expanded')==='false')")
  if ("workflow" %in% args) {
    source("dev/summary-integration/verify-workflow.R", local = TRUE)
    return(invisible(TRUE))
  }
  if ("broader" %in% args) {
    source("dev/summary-integration/verify-broader-browser.R", local = TRUE)
    return(invisible(TRUE))
  }
  if ("grouping" %in% args) {
    click("#summary-group")
    wait("q('#grouping-go_prepare')?.checkVisibility()")
    click("#grouping-go_prepare")
    wait("q('#prepare-grouping_add')?.checkVisibility() && t('#prepare-grouping_chain').includes('Participant')")
    js("document.querySelector('#prepare-grouping_new_key').selectize.setValue('local_date')")
    wait("q('#prepare-grouping_new_key').value==='local_date'")
    click("#prepare-grouping_add")
    wait("t('#prepare-grouping_chain').includes('Local date') && q('#prepare-save_step')?.checkVisibility() && !q('#prepare-save_step').disabled")
    click("#prepare-save_step")
    wait("q('#prepare-apply')?.checkVisibility() && !q('#prepare-apply').disabled")
    click("#prepare-apply")
    wait("t('#prepare-apply').trim()==='Applied'")
    click("#main_nav [data-value=summary]")
    wait("t('#summary-group').includes('Local date') && t('#summary-browse_location')==='Overall' && t('#summary-counts').includes('36 of 36') && t('#summary-tree').includes('113.9 min')")
    open_branch <- function(label) {
      button <- paste0("[...document.querySelectorAll('#summary-tree a.sum-fold')].find(e=>e.checkVisibility() && e.textContent.trim()===",quote_js(label),")")
      wait(paste0("!!",button))
      js(paste0(button,".click()"))
      wait(paste0("t('#summary-browse_location')===",quote_js(label)))
    }
    open_branch("Male")
    wait("t('#summary-counts').includes('12 of 12') && img?.alt.includes('Male') && t('#summary-tree').includes('149.4 min')")
    open_branch("IZTECH_S007")
    wait("t('#summary-counts').includes('6 of 6') && t('#summary-tree').includes('02 Mar 2025')")
    open_branch("02 Mar 2025")
    wait("t('#summary-counts').includes('1 of 1') && !!q('#summary-tree a[aria-label*=Visualize]')")
    cat("Prepare applied Sex → Participant → Local date. The overview, group, participant and date showed 36, 12, 6 and 1 eligible participant-days.\n")
    return(invisible(TRUE))
  }
  snap("summary-integrated-desktop.png")
  open_person("IZTECH_S001")
  wait("q('[data-dates-for=IZTECH_S001]').checkVisibility() && t('[data-dates-for=IZTECH_S001]').includes('Not reached')")
  for (w in c(1440,1200,1024,768,390,320)) {
    size(w)
    wait("q('.llw-summary').getBoundingClientRect().right<=innerWidth+1 && Array.from(q('.llw-summary').querySelectorAll('table')).filter(e=>e.checkVisibility()).every(e=>e.getBoundingClientRect().right<=innerWidth+1)")
    wait("q('[data-dates-for=IZTECH_S001] a')?.getBoundingClientRect().height>0 && q('[data-dates-for=IZTECH_S001]').closest('.collapse.show')?.getBoundingClientRect().height>200")
    if (w >= 1200) wait("q('#summary-measure_control select').getBoundingClientRect().right < q('#summary-people_control .selectize-input').getBoundingClientRect().left && q('#summary-people_control .selectize-input').getBoundingClientRect().right < q('#summary-focus').getBoundingClientRect().left")
    if (w == 390) {
      js("document.querySelector('[data-dates-for=IZTECH_S001] a').scrollIntoView({block:'center',behavior:'instant'})")
      snap("summary-integrated-mobile-days.png")
    }
    cat("Fits",w,"CSS pixels with S001's days open.\n")
  }
  size(390)
  second_day <- "[data-dates-for=IZTECH_S001] tbody tr:nth-child(2) a"
  for (visit in 1:2) {
    keyboard(second_day)
    wait("q('#visualize-back_summary')?.checkVisibility() && t('#visualize-day_title').includes('25 December 2024')")
    keyboard("#visualize-back_summary")
    wait("q('#main_nav .active[data-value=summary]') && document.activeElement===q('[data-dates-for=IZTECH_S001] tbody tr:nth-child(2) a')")
  }
  for (type in c("keyDown", "keyUp")) b$Input$dispatchKeyEvent(type = type, key = "Tab", code = "Tab", windowsVirtualKeyCode = 9L)
  wait("document.activeElement===q('[data-dates-for=IZTECH_S001] tbody tr:nth-child(3) a')")
  cat("Two returns to S001's 25 December date restored keyboard focus on a phone. The next Tab reached 26 December.\n")
  size(1440)
  choose("#summary-weight","days")
  wait("t('#summary-value_overall')==='97.9 min' && q('[data-dates-for=IZTECH_S001]').checkVisibility()")
  choose("#summary-chart","hist_groups")
  wait("img?.alt.includes('Female:') && img.alt.includes('Male:')")
  choose("#summary-focus","dose")
  wait("t('#summary-value_overall').includes('lx·h') && img?.alt.includes('Daily light dose') && q('[data-dates-for=IZTECH_S001]').checkVisibility()")
  measure <- "select[id^='summary-measurement_']"
  select_last <- function() {
    only_person("IZTECH_S007")
    wait("img?.alt.includes('IZTECH_S007') && t('#summary-chart_caption').includes('IZTECH_S007') && t('#summary-counts').includes('6 of 6')")
  }
  cat("First participant edit:",system.time(select_last())[['elapsed']],"s\n")
  for (i in seq_len(if ("repeats" %in% args) 4L else 1L)) {
    clear_people()
    wait("t('#summary-counts').includes('36 of 36') && img?.alt.includes('6 participants')")
    cat("Repeat participant edit", i, "in", system.time(select_last())[['elapsed']], "s\n")
  }
  if ("repeats" %in% args) {
    stopifnot(!length(errors))
    return(invisible(TRUE))
  }
  open_person("IZTECH_S007")
  date_link <- "[data-dates-for=IZTECH_S007] tbody tr:nth-child(2) a"
  wait("q('[data-dates-for=IZTECH_S007] tbody tr:nth-child(2) a')?.checkVisibility()")
  melanopic_date_id <- js(sprintf("document.querySelector(%s).id", quote_js(date_link)))
  keyboard("[data-dates-for=IZTECH_S007] tbody tr:nth-child(3) a")
  wait("q('#visualize-back_summary')?.checkVisibility() && t('#visualize-day_title').includes('27 February 2025') && t('#visualize-day_title').includes('IZTECH_S007') && q('#visualize-day')?.selectedOptions[0]?.textContent.includes('27 Feb 2025') && q('#visualize-variable').value==='MEDI'")
  click("#visualize-next_date"); wait("t('#visualize-day_title').includes('28 February 2025')")
  click("#visualize-previous_date"); wait("t('#visualize-day_title').includes('27 February 2025')")
  keyboard("#visualize-back_summary")
  wait("document.activeElement===q('[data-dates-for=IZTECH_S007] tbody tr:nth-child(3) a')")
  only_person("IZTECH_S001"); open_person("IZTECH_S001")
  wait("q('[data-dates-for=IZTECH_S001] tbody tr:nth-child(5) a')?.checkVisibility()")
  keyboard("[data-dates-for=IZTECH_S001] tbody tr:nth-child(5) a")
  wait("q('#visualize-back_summary')?.checkVisibility() && t('#visualize-day_title').includes('28 December 2024') && q('#visualize-day')?.selectedOptions[0]?.textContent.includes('28 Dec 2024') && t('#visualize-day_title').includes('IZTECH_S001')")
  keyboard("#visualize-back_summary")
  wait("document.activeElement===q('[data-dates-for=IZTECH_S001] tbody tr:nth-child(5) a')")
  cat("The first trip after each person change opened S007 on 27 February and S001 on 28 December. Visualize's next and previous dates also worked.\n")
  select_last()
  choose(measure,"LIGHT")
  wait("img?.alt.includes('Photopic') && t('#summary-value_overall').includes('lx·h')")
  open_person("IZTECH_S007")
  wait("q('[data-dates-for=IZTECH_S007] a.action-button')?.checkVisibility()")
  js("window.summaryDayEvents=[];document.addEventListener('keydown',e=>{if(e.key==='Enter')window.summaryDayEvents.push(['key',e.target.id,e.target.className])},true);document.addEventListener('click',e=>{const a=e.target.closest('a');if(a)window.summaryDayEvents.push(['link',a.id,a.innerText])},true);window.jQuery(document).on('shiny:inputchanged.m11daytest',e=>{if(e.name.startsWith('summary-day_') && e.value)window.summaryDayEvents.push(['input',e.name,e.value])})")
  chosen_date <- as.Date(js(sprintf("document.querySelector(%s).innerText",quote_js(date_link))),"%d %b %Y")
  keyboard(date_link)
  wait(paste0("q('#visualize-back_summary')?.checkVisibility() && t('#visualize-day_title').includes('IZTECH_S007') && t('#visualize-day_title').includes(",
    quote_js(format(chosen_date,"%d %B %Y")),") && q('#visualize-variable').value==='LIGHT' && t('#visualize-context').includes('Europe/Istanbul')"))
  keyboard("#visualize-back_summary")
  wait("q('#main_nav .active[data-value=summary]') && document.activeElement===q('[data-dates-for=IZTECH_S007] tbody tr:nth-child(2) a') && q('#summary-focus').value==='dose' && q('#summary-chart').value==='hist_groups' && q('#summary-weight').value==='days' && img?.alt.includes('IZTECH_S007')")
  stopifnot(identical(js(sprintf("document.querySelector(%s).id", quote_js(date_link))), melanopic_date_id))
  for (type in c("keyDown", "keyUp")) b$Input$dispatchKeyEvent(type = type, key = "Tab", code = "Tab", windowsVirtualKeyCode = 9L)
  wait("document.activeElement===q('[data-dates-for=IZTECH_S007]').querySelectorAll('a')[2]")
  cat("The keyboard date opened the correct recording, day, measurement and zone, and Back restored the open person.\n")

  only_person("IZTECH_S001"); choose(measure,"MEDI"); choose("#summary-focus","duration_above_250"); choose("#summary-chart","dots")
  wait("img?.complete && img.naturalWidth>0 && img.alt.startsWith('1 of 6 participants · IZTECH_S001') && img.alt.includes('Each dot opens') && img.alt.includes('Melanopic') && img.alt.includes('250 lx') && t('#summary-chart_caption').startsWith('1 of 6 participants · IZTECH_S001') && t('#summary-value_overall')==='41.3 min' && !document.documentElement.classList.contains('shiny-busy') && !q('#summary-distribution').classList.contains('recalculating')")
  # Click the upper of the two leftmost measured-zero dots. Find it from the
  # rendered ink, so the test exercises the same click target as the user.
  js("window.summaryPointEvents=[];window.jQuery(document).on('shiny:inputchanged.m11test',e=>{if(e.name==='summary-point' && e.value)window.summaryPointEvents.push({x:e.value.x,y:e.value.y,facet:e.value.panelvar1});});document.addEventListener('click',e=>{if(e.target.closest('#summary-distribution'))window.summaryPointEvents.push({clicked:e.target.tagName})});")
  point <- js("(() => {
    const img = document.querySelector('#summary-distribution img');
    img.scrollIntoView({block:'center',behavior:'instant'});
    const canvas = document.createElement('canvas');
    canvas.width = img.naturalWidth;
    canvas.height = img.naturalHeight;
    const ctx = canvas.getContext('2d');
    ctx.drawImage(img,0,0);
    const rgba = ctx.getImageData(0,0,canvas.width,canvas.height).data;
    const isDot = (x,y) => {
      const i = 4*(x+y*canvas.width);
      return rgba[i]===9 && rgba[i+1]===109 && rgba[i+2]===114;
    };
    let left = canvas.width;
    for (let x=0; x<canvas.width && left===canvas.width; x++) {
      for (let y=0; y<canvas.height; y++) if (isDot(x,y)) { left=x; break; }
    }
    if (left===canvas.width) throw Error('No teal dot found');
    const probe = left+2;
    let top = 0;
    while (top<canvas.height && !isDot(probe,top)) top++;
    if (top===canvas.height) throw Error('No visible zero dot');
    let bottom = top;
    while (bottom+1<canvas.height && isDot(probe,bottom+1)) bottom++;
    const row = Math.round((top+bottom)/2);
    let first = probe, last = probe;
    while (first>0 && isDot(first-1,row)) first--;
    while (last+1<canvas.width && isDot(last+1,row)) last++;
    const box = img.getBoundingClientRect();
    const x = box.x+((first+last)/2+0.5)*box.width/canvas.width, y = box.y+(row+0.5)*box.height/canvas.height;
    if (document.elementFromPoint(x,y)!==img) throw Error('Dot not visible at the test pointer');
    return {x,y};
  })()")
  b$Input$dispatchMouseEvent(type="mousePressed",x=point$x,y=point$y,button="left",clickCount=1L)
  b$Input$dispatchMouseEvent(type="mouseReleased",x=point$x,y=point$y,button="left",clickCount=1L)
  wait("window.summaryPointEvents.some(e=>Number.isFinite(e.x))")
  cat("Rendered dot click:", js("JSON.stringify(window.summaryPointEvents)"), "\n")
  wait("q('#visualize-back_summary')?.checkVisibility() && t('#visualize-day_title').includes('IZTECH_S001') && t('#visualize-day_title').includes('25 December 2024') && q('#visualize-day')?.selectedOptions[0]?.textContent.includes('25 Dec 2024') && q('#visualize-variable').value==='MEDI'")
  click("#visualize-back_summary")
  wait("q('#main_nav .active[data-value=summary]') && document.activeElement===q('#summary-distribution_heading') && img?.alt.includes('IZTECH_S001')")
  cat("A measured-zero plot dot opened S001, 25 December, on the first attempt after S007.\n")

  choose("#summary-source","dataset_m11utc")
  utc <- "t('#summary-counts').includes('11 of 13') && t('#summary-coverage_note').includes('80%') && img?.alt.includes('UTC') && img.alt.includes('Photopic')"
  wait(utc)
  cat("The second dataset opened with its own photopic primary and 11 of 13 eligible UTC dates.\n")
  click("#summary-policy")
  policy <- "#dashboard-minimum_dataset_m11utc_1"
  wait("q('#dashboard-minimum_dataset_m11utc_1')?.checkVisibility()")
  choose(policy,"95")
  click("#main_nav a[data-value=summary]"); wait(utc)
  click("#summary-policy")
  wait("q('#dashboard-minimum_dataset_m11utc_1')?.checkVisibility()")
  choose(policy,"95")
  click("#dashboard-apply_minimum_dataset_m11utc_1")
  wait("t('#dashboard-daily_policy').includes('95% recorded')")
  click("#main_nav a[data-value=summary]")
  wait("t('#summary-counts').includes('9 of 13') && t('#summary-coverage_note').includes('95%') && img?.alt.includes('9 included')")
  open_person("IZTECH_S002")
  wait("q('[data-dates-for=IZTECH_S002] a')?.checkVisibility() && t('[data-dates-for=IZTECH_S002]').includes('Excluded')")
  keyboard("[data-dates-for=IZTECH_S002] a")
  wait("q('#visualize-back_summary')?.checkVisibility() && t('#visualize-day_title').includes('06 January 2025') && t('#visualize-day_title').includes('IZTECH_S002') && q('#visualize-variable').value==='LIGHT' && t('#visualize-context').includes('UTC')")
  keyboard("#visualize-back_summary")
  wait("q('#main_nav .active[data-value=summary]') && document.activeElement===q('[data-dates-for=IZTECH_S002] a') && t('#summary-counts').includes('9 of 13')")
  click("#summary-policy"); wait("q('#dashboard-minimum_dataset_m11utc_1')?.checkVisibility()")
  choose(policy,"80"); click("#dashboard-apply_minimum_dataset_m11utc_1")
  wait("t('#dashboard-daily_policy').includes('80% recorded')")
  click("#main_nav a[data-value=summary]"); wait(utc)
  cat("UTC exclusions, unapplied and applied coverage edits, the UTC day profile and recovery passed.\n")
  choose("#summary-source","dataset_m11iztech")
  wait("q('#summary-source').selectedOptions[0].textContent==='MeLiDos IZTECH' && t('#summary-coverage_note').includes('80%') && img?.alt.includes('Europe/Istanbul')")
  only_person("IZTECH_S001"); open_person("IZTECH_S001")
  wait("q('[data-dates-for=IZTECH_S001] a')?.checkVisibility() && t('[data-dates-for=IZTECH_S001]').includes('24 Dec 2024') && !t('[data-dates-for=IZTECH_S001]').includes('2025') && Array.from(q('[data-dates-for=IZTECH_S001]').querySelectorAll('a')).every(a=>a.getAttribute('aria-label').includes('IZTECH_S001'))")
  cat("The returning S001 fold lists only S001's December dates after S002's January UTC fold.\n")
  clear_people(); choose(measure,"MEDI"); choose("#summary-weight","groups")
  wait(initial)
  for (tab in c("prepare", "group")) {
    click(paste0("#summary-",tab))
    wait(paste0("q('#main_nav .nav-link.active[data-value=", tab, "]')!==null"))
    click("#main_nav a[data-value=summary]"); wait(initial)
  }
  js("document.querySelector('#color_mode').shadowRoot.querySelector('button').click()")
  wait("document.documentElement.getAttribute('data-bs-theme')==='dark' && img?.complete && img.naturalWidth>0 && (()=>{const c=document.createElement('canvas'),g=c.getContext('2d');g.drawImage(img,0,0);const rgba=g.getImageData(1,1,1,1).data;return rgba[0]===16 && rgba[1]===40 && rgba[2]===47;})()")
  snap("summary-integrated-dark.png")
  js("document.querySelector('#color_mode').shadowRoot.querySelector('button').click()")
  wait("document.documentElement.getAttribute('data-bs-theme')==='light'")
  stopifnot(!length(errors), isTRUE(js("Array.from(document.querySelectorAll('.shiny-output-error')).filter(e=>e.checkVisibility()).length===0")))
  cat("Returned to 113.9 min and 36 days. No visible Shiny errors or browser exceptions.\n")
}
check_app()
