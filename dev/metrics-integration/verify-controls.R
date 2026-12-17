# Rscript --vanilla dev/metrics-integration/verify-controls.R <frozen trial port> [screenshot folder]
# Follow the Metrics day link used in owner feedback. Test native controls
# and plot layout without altering the owner's browser session.
source("dev/summary-vision/runtime.R")

check_profile <- function(port, screenshots = NA_character_) {
  b <- chromote::ChromoteSession$new()
  on.exit(b$close())
  errors <- character()
  b$Runtime$enable()
  b$Runtime$exceptionThrown(function(event) errors <<- c(errors, event$exceptionDetails$text))
  resize <- function(width, height = 1200L) b$Emulation$setDeviceMetricsOverride(
    width = width, height = height, deviceScaleFactor = 1, mobile = FALSE)
  js <- function(code) {
    ans <- b$Runtime$evaluate(paste0("(() => {
      const q = s => document.querySelector(s), all = s => Array.from(document.querySelectorAll(s));
      ", code, "})()"), returnByValue = TRUE)
    if (!is.null(ans$exceptionDetails)) stop(ans$exceptionDetails$exception$description)
    ans$result$value
  }
  wait <- function(expression) {
    for (i in seq_len(350L)) {
      if (isTRUE(js(paste0("return !!(", expression, ")")))) return(invisible(TRUE))
      Sys.sleep(.12)
    }
    stop(expression, "\n", js("return document.body.innerText.slice(-700)"), "\n", paste(errors, collapse = " "))
  }
  click <- function(s) js(sprintf("q('%s').click()", s))

  resize(1564L)
  b$Page$navigate(paste0("http://127.0.0.1:", port))
  wait("q('#metrics-w1-calculate')?.checkVisibility() && q('#metrics-w1-card_M2 h3')?.innerText")
  click("#metrics-w1-calculate")
  wait("all('#metrics-w1-comparison .mc-person .sum-fold').some(e=>e.innerText.includes('S011')&&e.checkVisibility())")
  js("all('#metrics-w1-comparison .mc-person .sum-fold').find(e=>e.innerText.includes('S011')).click()")
  wait("all('#metrics-w1-comparison a.mv-date').some(e=>e.innerText.includes('16 Apr')&&e.checkVisibility())")
  origin <- js("return all('#metrics-w1-comparison a.mv-date').find(e=>e.innerText.includes('16 Apr')&&e.checkVisibility()).id")
  click(paste0("#",origin))
  wait("q('#visualize-trace img')?.checkVisibility() && q('#visualize-back_metrics')?.checkVisibility() && q('#visualize-style input:checked') && q('#visualize-day')?.value && !q('html.shiny-busy') && document.fonts.status==='loaded'")
  wait("q('#visualize-day_title').innerText.includes('S011')")
  cat("Day",js("return q('#visualize-day_title').innerText"),"\n")
  areas <- function() js("const bar = q('.vis-profile-controls'), y=bar.getBoundingClientRect().y;
    return ['.vis-profile-controls','.vis-navigator','#visualize-recording','#visualize-day','#visualize-resolution','#visualize-style .shiny-options-group','#visualize-compare .shiny-options-group','.vis-layer-tools','.vis-help'].map(v=>{
    const e=q(v),r=e.getBoundingClientRect();return [Math.round(r.left),Math.round(r.top-y),Math.round(r.width),Math.round(r.height)].join(',')}).join('  ')")
  save_controls <- function(label) {
    if(is.na(screenshots))return(invisible(NULL))
    box <- js("const e=q('.vis-profile-controls');e.scrollIntoView({block:'center',behavior:'instant'}); const r=e.getBoundingClientRect(); return {x:r.x-6+scrollX,y:r.y-8+scrollY,width:r.width+12,height:r.height+54,scale:1}")
    writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(clip=box, captureBeyondViewport=TRUE)$data),
      file.path(screenshots, paste0("controls-",label,".png")))
  }
  choose <- function(selector, value) {
    wait(sprintf("q('%s')?.checkVisibility() && all('%s option').some(o=>o.value==='%s')",selector,selector,value))
    js(sprintf("const e=q('%s');e.value='%s';e.dispatchEvent(new Event('change',{bubbles:true}))",selector,value))
  }
  for (px in c(1564L, 1445L, 1366L, 1280L, 1180L, 1024L, 768L, 390L, 320L)) {
    resize(px)
    Sys.sleep(.3)
    cat(px, areas(), "\n")
    save_controls(paste0(port,"-",px))
    stopifnot(js("const bar=q('.vis-profile-controls').getBoundingClientRect();
      return all('.vis-profile-controls :is(select,.vis-symbol,button)').filter(e=>e.checkVisibility())
        .every(e=>{const r=e.getBoundingClientRect();return r.left>=bar.left-1 && r.right<=bar.right+1 && r.width>=28})"))
    if (px >= 1280L) stopifnot(js("const ys=all('.vis-profile-controls :is(select,.vis-symbol,.vis-help)')
      .filter(e=>e.checkVisibility()).map(e=>e.getBoundingClientRect().top);
      return Math.max(...ys)-Math.min(...ys)<=6"))
  }
  resize(1564L)
  wait("q('#visualize-style input[value=area]')?.checked && !q('html.shiny-busy')")
  js("q('#visualize-style input:checked').focus()")
  for (type in c("keyDown", "keyUp"))
    b$Input$dispatchKeyEvent(type = type, key = "ArrowRight", code = "ArrowRight", windowsVirtualKeyCode = 39L)
  wait("q('#visualize-style input[value=points]').checked && document.activeElement===q('#visualize-style input[value=points]')")
  click('#visualize-compare input[value=date]')
  wait("q('#visualize-peer')?.checkVisibility() && q('#visualize-style input[value=points]').checked")
  click('#visualize-compare input[value=none]')
  click('#visualize-layers input[value=state]')
  wait("q('#visualize-layers input[value=state]').checked && !q('#visualize-peer').checkVisibility()")
  click('#visualize-layers input[value=state]')
  for (v in c("full", "means", "auto")) {
    choose("#visualize-resolution", v)
    wait("!q('html.shiny-busy') && q('#visualize-trace img')?.checkVisibility()")
  }
  click('#visualize-back_metrics')
  wait("q('#metrics-w1-calculate')?.checkVisibility() && !q('html.shiny-busy')")
  click("#metrics-w1-explore-mode input[value=scatter]")
  wait("q('#metrics-w1-explore-plot img')?.checkVisibility() && q('#metrics-w1-explore-legend')?.innerText.includes('Pearson')")
  fit <- js("return q('#metrics-w1-explore-legend strong').innerText")
  click("#metrics-w1-explore-regression")
  choose("#metrics-w1-explore-colour","participant")
  wait("q('#metrics-w1-explore-plot img').alt.includes('Coloured by Participant') && all('#metrics-w1-explore-legend .vis-swatch').length>=10 && !q('html.shiny-busy')")
  stopifnot(grepl(fit,js("return q('#metrics-w1-explore-legend').innerText"),fixed=TRUE))
  cat("Participant chart", js("return q('#metrics-w1-explore-legend').innerText"),"\n")
  stopifnot(js("const bar=q('#metrics-w1-explore-plot').closest('.mc-charts');
    return all('#metrics-w1-explore-legend > div, .mc-axes select').filter(e=>e.checkVisibility())
      .every(e=>e.getBoundingClientRect().right<=bar.getBoundingClientRect().right+1)"))
  if (!is.na(screenshots)) {
    Sys.sleep(.5)
    box <- js("const e=q('#metrics-w1-explore-plot').closest('.mc-charts');e.scrollIntoView({block:'center',behavior:'instant'});
      const r=e.getBoundingClientRect();return {x:r.x-14+scrollX,y:r.y-8+scrollY,width:r.width+28,height:r.height+16,scale:1}")
    writeBin(jsonlite::base64_dec(b$Page$captureScreenshot(clip=box, captureBeyondViewport=TRUE)$data),
      file.path(screenshots,paste0('chart-',port,'.png')))
  }
  choose("#metrics-w1-explore-colour","day_type")
  wait("q('#metrics-w1-explore-plot img').alt.includes('Weekday/weekend') && q('#metrics-w1-explore-legend').innerText.includes('Weekend')")
  click("#metrics-w1-explore-mode input[value=distribution]")
  wait("q('#metrics-w1-explore-plot img').alt.startsWith('Distribution') && all('#metrics-w1-explore-legend .vis-swatch').length>=2")
  choose("#metrics-w1-explore-style","histogram")
  wait("!q('#metrics-w1-explore-legend .mc-keys') && q('#metrics-w1-explore-legend .vis-swatch') && !q('html.shiny-busy')")
  resize(390L)
  Sys.sleep(.6)
  stopifnot(js("return document.documentElement.scrollWidth <= innerWidth+1"))
  cat("Grouped chart displays passed.\n")
  stopifnot(!length(errors), !js("return !!q('.shiny-output-error')"))
}
args <- commandArgs(trailingOnly = TRUE)
check_profile(as.integer(args[1]), args[2])
