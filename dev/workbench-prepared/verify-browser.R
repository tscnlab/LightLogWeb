# Drive the running integrated app and wait for actual Shiny outputs and plots.
port <- as.integer(Sys.getenv("LLW_PREPARED_PORT", "7570"))
check_browser <- function() {
  b <- chromote::ChromoteSession$new()
  on.exit(b$close())
  js <- function(code) {
    result <- b$Runtime$evaluate(code, returnByValue = TRUE)
    if (!is.null(result$exceptionDetails)) stop(result$exceptionDetails$exception$description)
    result$result$value
  }
  wait <- function(expression, label) {
    for (i in seq_len(180)) {
      ok <- js(paste0("(()=>{const q=s=>document.querySelector(s),t=s=>q(s)?.innerText||'',",
        "drawn=s=>{const el=q(s+' img');return !!el&&el.offsetWidth>0&&el.complete&&el.naturalWidth>0};",
        "return !!document.documentElement&&!document.documentElement.classList.contains('shiny-busy')&&(",expression,")})()"))
      if (isTRUE(ok)) return(invisible(TRUE))
      Sys.sleep(.1)
    }
    clicks <- js("window.visualTestClicks||[]")
    stop(label, ": ", js("['source','context','day','clock','day_title','readout','save_note'].map(k=>{const e=document.getElementById('visualize-'+k);return k+' '+(e?.value||e?.innerText||'').slice(0,180)}).join(' | ')+' | focus '+document.activeElement?.id"),
      " · Last plot inputs ", jsonlite::toJSON(clicks,auto_unbox=TRUE))
  }
  click <- function(id) js(sprintf("document.getElementById('%s').click()",id))
  choose <- function(id,value) js(sprintf("{const e=document.getElementById('%s');e.value='%s';e.dispatchEvent(new Event('change',{bubbles:true}))}",id,value))
  nav <- function(id,value) js(sprintf("document.querySelector('#%s [data-value=\"%s\"]').click()",id,value))
  record <- function(id) {
    value <- paste0("dataset_m10", id)
    choose("visualize-source", value)
    wait(sprintf("q('#visualize-source').value==='%1$s' && q('#datasets-dataset_select input:checked')?.value==='%1$s'", value),
      "native picker and session library agree")
  }
  clock <- function(value) choose("visualize-clock",value)
  timer <- function(label, action, expression) {
    start <- proc.time()[["elapsed"]]
    force(action)
    wait(expression,label)
    cat(sprintf("%s %.3f s\n",label,proc.time()[["elapsed"]]-start))
  }
  viewport <- function(width) b$Emulation$setDeviceMetricsOverride(width=as.integer(width),height=920L,deviceScaleFactor=1,mobile=FALSE)
  card_height <- function() {
    heights <- unlist(js("[...document.querySelectorAll('.vis-surface')].filter(e=>e.offsetWidth).map(e=>e.getBoundingClientRect().height)"))
    stopifnot(length(heights) == 2L, abs(diff(heights)) < 1)
    heights[1]
  }
  plot_click <- function(id, x, y = NULL, panel = 1L) {
    args <- jsonlite::toJSON(list(id=paste0("visualize-",id),x=x,y=y,panel=panel-1L),auto_unbox=TRUE,null="null")
    point <- js(paste0("((a)=>{const out=Shiny.shinyapp.$values[a.id],p=out.coordmap.panels[a.panel],d=p.domain,r=p.range;",
      "const el=document.querySelector('#'+a.id+' img');el.scrollIntoView({block:'center'});const box=el.getBoundingClientRect();",
      "const xp=r.left+(a.x-d.left)/(d.right-d.left)*(r.right-r.left);",
      "const yp=a.y===null?(r.top+r.bottom)/2:r.bottom+(a.y-d.bottom)/(d.top-d.bottom)*(r.top-r.bottom);",
      "const x=box.x+xp*box.width/out.coordmap.dims.width,y=box.y+yp*box.height/out.coordmap.dims.height;",
      "return {x,y,target:document.elementFromPoint(x,y)?.parentElement?.id,vars:p.panel_vars}})(",args,")"))
    if (!identical(point$target,paste0("visualize-",id))) stop("Click target for ",id,": ",jsonlite::toJSON(point,auto_unbox=TRUE))
    b$Input$dispatchMouseEvent(type="mousePressed",x=point$x,y=point$y,button="left",clickCount=1)
    b$Input$dispatchMouseEvent(type="mouseReleased",x=point$x,y=point$y,button="left",clickCount=1)
  }
  viewport(1360)
  timer("First four-group map and guided intervals",b$Page$navigate(sprintf("http://127.0.0.1:%d/",port)),
    "drawn('#visualize-map') && q('#visualize-pick4')?.offsetWidth>0 && t('#visualize-context').includes('IZTECH')")
  cat(js("document.querySelector('footer.container')?.innerText"),"\n")
  wait("q('button[aria-controls=datasets-library]').getAttribute('aria-expanded')==='false' && q('#visualize-view .nav-link.active svg') && t('#visualize-map_key').includes('14,560')","opening layout and uncrowded scale maximum")
  desktop_height <- card_height()
  wait("['0.1 lx','0.2 lx','0.9 lx','2 lx','3 lx','20 lx','30 lx'].every(v=>[...q('#visualize-map_key').querySelectorAll('.vis-minor-mark')].some(e=>e.title===v))","minor ticks inside the linear region and the log decades")
  wait("[...q('.vis-rank-head').children].every((e,i)=>Math.abs(e.getBoundingClientRect().left-q('#visualize-pick1 .action-label').children[i].getBoundingClientRect().left)<3)","aligned guide columns")
  click("visualize-banded")
  wait("q('#visualize-map_key .vis-bands')?.children.length===6","banded swatches")
  choose("visualize-variable","TEMPERATURE")
  wait("t('#visualize-map_title').includes('Temperature') && t('#visualize-map_key').includes('16 to <18') && !t('#visualize-map_key').includes('1,000') && q('#visualize-question').selectedOptions[0].text.includes('highest')","bands adapt in place from lux to Celsius")
  click("visualize-banded")
  wait("drawn('#visualize-map') && t('#visualize-map_scope').includes('linear scale') && t('#visualize-map_key').includes('°C') && !q('#visualize-map_key .vis-minor-mark')","temperature uses its continuous linear scale")
  choose("visualize-variable","MEDI")
  wait("t('#visualize-map_scope').includes('symlog scale') && q('#visualize-map_key .vis-minor-mark') && t('#visualize-guide').includes('brightest')","return to the light scale")
  js("window.visualTestClicks=[];$(document).on('shiny:inputchanged',e=>{if(e.name.startsWith('visualize-')&&e.name.includes('click')&&e.value)window.visualTestClicks.push([e.name,e.value.x,e.value.y,e.value.panelvar1])})")
  timer("Guided interval to profile",click("visualize-pick4"),
    "drawn('#visualize-trace') && t('#visualize-day_title').includes('S004') && t('#visualize-readout').includes('expected readings')")
  stopifnot(card_height() == desktop_height)
  wait("q('.vis-help')?.getAttribute('data-bs-toggle')==='popover'","plot help is ready")
  js("{const el=document.querySelector('.vis-help');window.visHelpShown=false;el.addEventListener('shown.bs.popover',()=>{window.visHelpShown=true},{once:true});el.focus()}")
  key <- function(key, code, physical = key, text = if (key == "Enter") "\r" else "") {
    b$Input$dispatchKeyEvent(type="keyDown",key=key,code=physical,windowsVirtualKeyCode=code,text=text)
    b$Input$dispatchKeyEvent(type="keyUp",key=key,code=physical,windowsVirtualKeyCode=code)
  }
  key("Enter",13L)
  wait("window.visHelpShown && t('.popover.show').includes('breaks at gaps')","keyboard opens the area explanation")
  key("Escape",27L)
  wait("!q('.popover.show')","keyboard closes plot help")
  choose("visualize-compare","calendar")
  wait("t('#visualize-trace_note').includes('S005') && t('#visualize-readout').includes('averaged') && t('#visualize-readout').includes('60 of 60 expected')","same-date mean and denominator")
  choose("visualize-compare","all")
  wait("t('#visualize-readout').includes('Dashed reference') && t('#visualize-readout').includes('4 recordings') && t('#visualize-readout').includes('23 complete')","group reference and contributors")
  choose("visualize-compare","calendar")
  wait("drawn('#visualize-trace') && Shiny.shinyapp.$values['visualize-trace']?.coordmap?.panels[0].panel_vars.panelvar1.includes('/calendar/') && t('#visualize-readout').includes('S005')","wait for the requested comparison chart")
  plot_click("trace",33300)
  wait("q('#visualize-clock').value==='32400' && t('#visualize-readout').startsWith('09:00')","select interval on the plot")
  click("visualize-coverage_link")
  wait("drawn('#visualize-coverage') && t('#visualize-counts').includes('60 seconds')","coverage")
  stopifnot(card_height() == desktop_height)
  plot_click("coverage",10,4)
  wait("drawn('#visualize-coverage') && t('#visualize-counts').includes('23 Jan')","select date on the coverage strip")
  click("visualize-coverage_to_map")
  wait("drawn('#visualize-map') && t('#visualize-map_key').includes('Outline = inspected interval')","inspected cell on map return")
  nav("visualize-view","coverage")
  nav("main_nav","prepare")
  wait("q('#main_nav [data-value=prepare]').classList.contains('active')","Prepare")
  nav("main_nav","visualize")
  wait("drawn('#visualize-coverage') && t('#visualize-counts').includes('S004')","return with selection")
  record("five")
  wait("drawn('#visualize-coverage') && t('#visualize-counts').includes('300 seconds')","five-minute recording")
  choose("visualize-day","1/2025-01-08")
  wait("t('#visualize-counts').includes('08 Jan')","selected day")
  click("visualize-day_link")
  choose("visualize-width","1800")
  wait("drawn('#visualize-trace') && q('#visualize-clock').options.length===48","half-hour control")
  clock("43200")
  wait("drawn('#visualize-trace') && t('#visualize-readout').includes('5 of 6')","five-minute gap")
  wait("[...q('#visualize-readout table').tBodies[0].rows[1].querySelectorAll('td')].every(e=>e.innerText==='N/A'&&e.scrollWidth<=e.clientWidth+1) && t('#visualize-readout').includes('0 observed comparison readings')","three missing comparison values fit with their explanation")
  js("document.querySelector('.vis-settings').open=true")
  click("visualize-save")
  wait("t('#visualize-save_note').includes('saved in this session')","save settings")
  choose("visualize-style","box")
  choose("visualize-width","300")
  wait("drawn('#visualize-trace') && t('#visualize-spec').includes('box')","five-minute boxes")
  click("visualize-replay")
  wait("q('#visualize-style').value==='area' && q('#visualize-width').value==='1800' && q('#visualize-clock').value==='43200' && t('#visualize-readout').includes('5 of 6')","exact replay")
  record("native")
  wait("t('#visualize-context').includes('ActLumus') && drawn('#visualize-trace')","mixed-rate source")
  wait("q('#visualize-clock').value==='43200' && t('#visualize-readout').startsWith('12:00') && t('#visualize-readout').includes('27,750')","clock control agrees with the new dataset readout")
  click("visualize-replay")
  wait("t('#visualize-save_note').includes('earlier prepared data')","stale replay")
  choose("visualize-day","2/2023-08-29")
  wait("t('#visualize-readout').includes('180 of 180')","ten-second participant")
  choose("visualize-day","1/2023-08-29")
  wait("t('#visualize-readout').includes('60 of 60')","thirty-second environment")
  record("irregular")
  wait("t('#visualize-context').includes('irregular') && drawn('#visualize-trace')","irregular source")
  choose("visualize-day","1/2025-01-08")
  wait("t('#visualize-day_title').includes('08 Jan')","irregular date")
  clock("43200")
  wait("t('#visualize-readout').includes('expected count is unavailable')","uncertain sampling")
  click("visualize-coverage_link")
  wait("drawn('#visualize-coverage') && t('#visualize-counts').includes('Irregular')","irregular coverage")
  record("five")
  wait("t('#visualize-context').includes('five-minute') && t('#visualize-counts').includes('300 seconds')","return to saved source")
  click("visualize-replay")
  wait("drawn('#visualize-trace') && t('#visualize-readout').includes('5 of 6') && t('#visualize-save_note').includes('Replayed')","replay after round trip")
  nav("visualize-view","map")
  wait("drawn('#visualize-map') && t('#visualize-map_scope').includes('1 display group') && q('#visualize-map img')?.alt.includes('five-minute gap')","return to current map")
  plot_click("map",44100,-2)
  wait("drawn('#visualize-trace') && t('#visualize-readout').includes('5 of 6') && t('#visualize-day_title').includes('08 Jan')","map cell to actual recording and interval")
  viewport(390)
  wait("drawn('#visualize-trace') && q('.llw-visualize').scrollWidth<=q('.llw-visualize').clientWidth+1","phone width")
  wait("[...q('#visualize-readout table').querySelectorAll('th,td')].every(e=>getComputedStyle(e).backgroundColor==='rgba(0, 0, 0, 0)')","transparent table")
  wait("[...q('#visualize-readout').querySelectorAll('td,th:not(:first-child)')].every(e=>getComputedStyle(e).whiteSpace==='nowrap')","one line for each statistic")
  record("iztech")
  nav("visualize-view","map")
  wait("drawn('#visualize-map') && t('#visualize-map_scope').includes('4 display groups') && (()=>{const p=Shiny.shinyapp.$values['visualize-map']?.coordmap?.panels;return p?.length===4&&p.every(q=>Math.abs(q.range.left-p[0].range.left)<2)})()","four mobile heatmaps in one column")
  viewport(320)
  wait("drawn('#visualize-map') && q('.llw-visualize').scrollWidth<=q('.llw-visualize').clientWidth+1 && (()=>{const a=[...q('#visualize-map_key').querySelectorAll('.vis-tick')];return ['0','1','10','100','1,000'].every(k=>a.some(e=>e.textContent===k))&&a.map(e=>e.getBoundingClientRect()).every((r,i,rects)=>rects.slice(0,i).every(p=>p.right+3<=r.left||r.right+3<=p.left||p.bottom<=r.top||r.bottom<=p.top))})()","landmark labels at 320 pixels")
  phone_height <- card_height()
  wait("(()=>{const f=q('#visualize-map').parentElement,img=f.querySelector('img');if(!img||f.scrollHeight<=f.clientHeight)return false;f.scrollTop=f.scrollHeight;return f.scrollTop>0 && img.getBoundingClientRect().bottom<=f.getBoundingClientRect().bottom+1 && q('#visualize-map_key .vis-gradient').offsetWidth>0})()","lower phone heatmaps are reachable")
  for (view in c("day","coverage","map")) {
    nav("visualize-view",view)
    output_id <- if (view == "day") "trace" else view
    wait(sprintf("drawn('#visualize-%s')",output_id),"visible phone chart")
    stopifnot(card_height() == phone_height)
  }
  fits <- function(id) js(sprintf("(()=>{const e=document.getElementById('%s'),s=getComputedStyle(e),c=document.createElement('canvas').getContext('2d');c.font=s.fontSize+' '+s.fontFamily;return c.measureText(e.selectedOptions[0].text).width+parseFloat(s.paddingLeft)+parseFloat(s.paddingRight)+(s.appearance==='auto'?18:0)<=e.clientWidth})()", id))
  stopifnot(fits("visualize-variable"))
  choose("visualize-variable","TEMPERATURE")
  wait("q('#visualize-question').selectedOptions[0].text==='When are readings highest?' && t('#visualize-map_scope').includes('linear scale')","temperature labels at 320 pixels")
  stopifnot(fits("visualize-variable"), fits("visualize-question"))
  choose("visualize-variable","MEDI")
  wait("t('#visualize-map_scope').includes('symlog scale')","return from temperature at phone width")
  js("document.querySelector('.vis-adjust > summary').click()")
  wait("q('#visualize-window').getBoundingClientRect().right<=innerWidth && q('#visualize-scale').offsetWidth>0","phone adjustment panel")
  js("document.querySelector('.vis-adjust > summary').click()")
  js("document.querySelector('#visualize-source').focus()")
  key("a",65L,"KeyA","a")
  wait("document.activeElement?.id==='visualize-source' && q('#visualize-source').value==='dataset_m10native' && q('#datasets-dataset_select input:checked')?.value==='dataset_m10native' && t('#visualize-context').includes('ActLumus')","native type-ahead changes the session dataset and keeps focus")
  record("iztech")
  wait("drawn('#visualize-map') && t('#visualize-map_scope').includes('4 display groups')","original source restored")
  cat("Verified ordinary, mixed-rate, missing, irregular, replay and narrow-screen routes.\n")
}
check_browser()
