# Chrome drives the actual Shiny application. Scientific checks are in verify.R.
source("dev/summary-vision/runtime.R")
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[[1]]) else 7594L

check_browser <- function() {
  browser <- chromote::ChromoteSession$new()
  on.exit(browser$close())
  js <- function(code) {
    response <- browser$Runtime$evaluate(code, returnByValue = TRUE)
    if (!is.null(response$exceptionDetails)) stop(response$exceptionDetails$exception$description)
    response$result$value
  }
  wait_for <- function(what) {
    for (i in seq_len(140)) {
      ok <- js(paste0("(()=>{const q=s=>document.querySelector(s),t=s=>q(s)?.innerText||'',img=q('#distribution img'); return !document.documentElement.classList.contains('shiny-busy') && (",what,");})()"))
      if (isTRUE(ok)) return(invisible(TRUE))
      Sys.sleep(.1)
    }
    stop("Browser did not reach ",what,"\n",js("document.body.innerText.slice(0,4200)"))
  }
  choose <- function(id, value) {
    js(sprintf("(()=>{const e=document.getElementById('%s');if(!e.checkVisibility())throw Error('Hidden control '+e.id);e.value='%s';e.dispatchEvent(new Event('change',{bubbles:true}));})()",id,value))
  }
  click <- function(selector) js(sprintf("document.querySelector(%s).click()",jsonlite::toJSON(selector,auto_unbox=TRUE)))
  size <- function(width) browser$Emulation$setDeviceMetricsOverride(width=as.integer(width),
    height=900L, deviceScaleFactor=1, mobile=FALSE)
  screenshot <- function(file) {
    dir <- Sys.getenv("LLW_SUMMARY_CAPTURE_DIR")
    if (nzchar(dir)) writeBin(jsonlite::base64_dec(browser$Page$captureScreenshot(format="png")$data),file.path(dir,file))
  }
  errors <- character()
  browser$Runtime$enable()
  browser$Runtime$exceptionThrown(function(event) errors <<- c(errors,event$exceptionDetails$text))
  size(1200)
  browser$Page$navigate(paste0("http://127.0.0.1:",port))
  initial <- "t('#value_overall')==='113.9 min' && t('#counts').includes('36 of 36') && img?.complete && img.naturalWidth>0 && img.alt.includes('36 dots')"
  wait_for(initial)
  screenshot("summary-desktop.png")
  click("button[aria-controls='days_S001']")
  wait_for("q('#days_S001').checkVisibility() && t('#daily_S001').includes('Not reached') && t('#daily_S001').includes('24 Dec 2024') && !t('#daily_S001').includes('S006')")
  for (width in c(1440L,1200L,1024L,768L,390L,320L)) {
    size(width)
    wait_for("img?.complete && img.naturalWidth>0 && document.documentElement.scrollWidth <= innerWidth")
    if (width <= 390) {
      wait_for("q('#daily_S001 .sv-day-list')?.checkVisibility() && !q('#daily_S001 .sv-day-table').checkVisibility()")
      stopifnot(isTRUE(js("Array.from(document.querySelectorAll('#daily_S001 .sv-day-list dt,#daily_S001 .sv-day-list dd')).every(e=>e.getBoundingClientRect().right<=innerWidth)")))
    }
    cat("Fits",width,"CSS pixels with a participant open.\n")
  }
  screenshot("summary-mobile.png")
  size(1200)
  click("button[aria-controls='members_sex_female']")
  wait_for("!q('#members_sex_female').checkVisibility() && q('#members_sex_male').checkVisibility()")
  click("button[aria-controls='members_sex_female']")
  wait_for("q('#days_S001').checkVisibility()")
  choose("weight","days")
  wait_for("t('#value_overall')==='97.9 min' && t('#value_sex_female')==='72.2 min' && q('#days_S001').checkVisibility() && img?.alt.includes('36 dots')")
  choose("chart","hist_groups")
  wait_for("img?.complete && img.alt.includes('Female:') && img.alt.includes('Male:') && t('#chart_caption').includes('36 included')")
  screenshot("group-histogram.png")
  choose("focus","dose")
  wait_for("t('#value_overall').includes('lx·h') && img?.complete && img.alt.includes('Daily light dose') && q('#days_S001').checkVisibility() && !t('#daily_S001').includes('First reached')")
  choose("measure","LIGHT")
  wait_for("img?.complete && img.alt.includes('Photopic') && t('#question').includes('Photopic')")
  choose("chart","hist")
  wait_for("img?.complete && img.alt.includes('All 6 participants:') && !img.alt.includes('Female:')")
  choose("focus","duration_above_1000")
  wait_for("img?.complete && img.alt.includes('1,000 lx') && t('#question').includes('1,000 lx')")
  choose("focus","duration_below_1")
  wait_for("img?.complete && img.alt.includes('below 1 lx') && t('#question').includes('below 1 lx')")
  choose("chart","dots")
  choose("measure","MEDI")
  choose("focus","duration_above_250")
  choose("weight","groups")
  wait_for(initial)
  elapsed <- function(id, expect) {
    start <- proc.time()[["elapsed"]]
    choose("person",id)
    wait_for(expect)
    proc.time()[["elapsed"]] - start
  }
  one <- "t('#counts').includes('6 of 6') && t('#value_overall')==='52.8 min' && img?.complete && img.alt.includes('S002') && !img.alt.includes('S004')"
  first <- elapsed("IZTECH_S002",one)
  elapsed("all",initial)
  again <- elapsed("IZTECH_S002",one)
  elapsed("all",initial)
  cat(sprintf("First selection %.2f s, repeat %.2f s (browser wall time).\n",first,again))

  size(390)
  for (id in c("S002", "S003")) {
    choose("person", paste0("IZTECH_",id))
    wait_for(sprintf("q('#value_%s')?.checkVisibility() && !q('#value_S001') && t('#counts').includes('6 of 6') && t('#chart_caption').includes('Participant %s') && img?.complete && img.alt.includes('Participant %s')",id,id,id))
    click(sprintf("button[aria-controls='days_%s']",id))
    wait_for(sprintf("q('#days_%s').checkVisibility()", id))
    for (mode in c("hist", "hist_groups", "dots")) {
      choose("chart", mode)
      wait_for(sprintf("img?.complete && img.alt.includes('Participant %s') && !img.alt.includes('All participants') && t('#chart_caption').includes('Participant %s')",id,id))
      if (mode == "hist_groups") wait_for("img.alt.includes('Female:')")
      if (mode == "hist") wait_for(sprintf("img.alt.includes('Participant %s:')",id))
      if (mode == "dots") wait_for("img.alt.includes('6 dots')")
    }
  }
  choose("person","all")
  wait_for(initial)
  for (mode in c("hist","hist_groups","dots")) {
    choose("chart",mode)
    wait_for("img?.complete && img.alt.includes('All 6 participants') && t('#chart_caption').includes('All 6 participants')")
    if (mode == "hist") wait_for("img.alt.includes('All 6 participants:')")
    if (mode == "hist_groups") wait_for("img.alt.includes('Female:') && img.alt.includes('Male:')")
    if (mode == "dots") wait_for("img.alt.includes('36 dots')")
  }
  size(1200)
  click("#review_prepare")
  wait_for("q('#zone')?.checkVisibility()")
  choose("zone","UTC")
  wait_for("t('#draft_text').includes('Draft changes')")
  click("#apply")
  wait_for("t('#basis_text').includes('revision 2') && t('#counts').includes('36 of 42') && img?.complete && img.alt.includes('UTC')")
  click("button[aria-controls='days_S001']")
  wait_for("q('#days_S001').checkVisibility() && t('#daily_S001').includes('3 of 24 h') && t('#daily_S001').includes('Excluded') && t('#daily_S001').includes('0 min') && t('#daily_S001').includes('Not reached')")
  size(320)
  wait_for("q('#daily_S001 .sv-day-list').checkVisibility() && t('#daily_S001').includes('Unavailable') && document.documentElement.scrollWidth<=innerWidth")
  size(1200)
  click("#review_prepare")
  wait_for("q('#group')?.checkVisibility()")
  choose("group","person")
  choose("zone","Europe/Istanbul")
  click("#apply")
  wait_for("t('#basis_text').includes('revision 3') && !q('#value_sex_female') && t('#counts').includes('36 of 36') && img?.complete && img.alt.includes('Europe/Istanbul')")
  choose("chart","hist_groups")
  wait_for("img?.complete && img.alt.includes('S001:') && img.alt.includes('S007:')")
  click("#review_prepare")
  wait_for("q('#group')?.checkVisibility()")
  choose("group","sex")
  click("#apply")
  wait_for("q('#chart')?.checkVisibility() && t('#basis_text').includes('revision 4')")
  choose("chart","dots")
  wait_for(initial)
  stopifnot(!length(errors), !isTRUE(js("!!document.querySelector('.shiny-output-error')")))
  cat("Passed nested disclosures, both weights, dot and histogram views, all focus metrics, UTC exclusions and recovery.\n")
}
check_browser()
