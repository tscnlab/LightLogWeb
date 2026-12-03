# Run from the checkout root against the already running candidate. Uses a fresh browser session.
library(chromote)
port <- as.integer(Sys.getenv("LLW_VISION_PORT", "7553"))
b <- ChromoteSession$new()
run <- function() {
  on.exit(b$close())
  eval_js <- function(js) {
    result <- b$Runtime$evaluate(js, returnByValue = TRUE)
    if (!is.null(result$exceptionDetails)) stop(result$exceptionDetails$exception$description)
    result$result$value
  }
  wait_for <- function(js, label) {
    for (i in seq_len(200)) {
      if (isTRUE(eval_js(js))) return(invisible(TRUE))
      Sys.sleep(.05)
    }
    stop(label, ": ", eval_js("['lens','width','window','inspected_day','clock','comparison','scope','day_heading','coverage_counts','interval_readout'].map(id=>{const el=document.getElementById(id);return id+' '+(el?.value||el?.innerText||'').slice(0,260)}).join(' | ')"))
  }
  ready <- function(test, label) wait_for(paste0("(()=>{const q=s=>document.querySelector(s);",
    "const drawn=s=>{const img=q(s+' img');return !!img && img.complete && img.naturalWidth>0};",
    "return !document.documentElement.classList.contains('shiny-busy') && (", test, ")})()"), label)
  click <- function(id) eval_js(sprintf("document.getElementById('%s').click()",id))
  choose <- function(id, value) eval_js(sprintf(
    "{const el=document.getElementById('%s');el.value='%s';el.dispatchEvent(new Event('change',{bubbles:true}))}",id,value))
  navigate <- function(id, value) eval_js(sprintf("document.querySelector('#%s [data-value=\"%s\"]').click()",id,value))
  timer <- function(label, action, test) {
    t <- proc.time()[["elapsed"]]
    force(action)
    ready(test, label)
    cat(sprintf("%-34s %.3f s\n", label, proc.time()[["elapsed"]] - t))
  }
  viewport <- function(width, height) b$Emulation$setDeviceMetricsOverride(
    width = as.integer(width), height = as.integer(height), deviceScaleFactor = 1, mobile = FALSE)
  transparent_table <- function(selector) ready(sprintf("(()=>{
    const table=q('%s');
    return table?.offsetWidth>0 && [table,...table.querySelectorAll('thead,tbody,tfoot,tr,th,td')].every(
      e=>getComputedStyle(e).backgroundColor==='rgba(0, 0, 0, 0)');
  })()", selector), paste("transparent table", selector))
  legend_fits <- "(()=>{
    const key=q('.gradient-wrap'); if (!key?.offsetWidth) return false;
    const ticks=Array.from(key.querySelectorAll('.tick')).filter(e=>getComputedStyle(e).visibility==='visible');
    const labels=ticks.map(e=>e.textContent), last=key.querySelector('.tick.last');
    if(labels[0]!=='0') return false;
    if(q('#scale').value==='linear') {
      if(ticks.length!==3 || ticks.at(-1)!==last) return false;
    } else {
      if(!['1','10','100','1,000'].every(label=>labels.includes(label))) return false;
      const lastBox=last.getBoundingClientRect();
      const fits=ticks.filter(t=>t!==last).every(t=>lastBox.left-t.getBoundingClientRect().right>=7.9);
      if(ticks.includes(last)!==fits) return false;
    }
    const bounds=ticks.map(e=>e.getBoundingClientRect());
    const bar=key.getBoundingClientRect();
    return bounds.every((rect,i)=>rect.left>=bar.left-.1 && rect.right<=bar.right+.1 &&
      (i===0 || rect.left-bounds[i-1].right>=7.9));
  })()"
  plot_click <- function(id, x, row = NULL) {
    args <- jsonlite::toJSON(list(id = id, x = x, row = row), auto_unbox = TRUE, null = "null")
    point <- eval_js(paste0("((a)=>{
      const out=Shiny.shinyapp.$values[a.id], p=out.coordmap.panels[0], d=p.domain, r=p.range;
      const el=document.querySelector('#'+a.id+' img');
      el.scrollIntoView({block:'center'});
      const box=el.getBoundingClientRect();
      const xp=r.left+(a.x-d.left)/(d.right-d.left)*(r.right-r.left);
      const yp=a.row===null?(r.top+r.bottom)/2:r.bottom+(a.row-d.bottom)/(d.top-d.bottom)*(r.top-r.bottom);
      return {x:box.x+xp*box.width/out.coordmap.dims.width,y:box.y+yp*box.height/out.coordmap.dims.height};
    })(", args, ")"))
    b$Input$dispatchMouseEvent(type="mousePressed",x=point$x,y=point$y,button="left",clickCount=1)
    b$Input$dispatchMouseEvent(type="mouseReleased",x=point$x,y=point$y,button="left",clickCount=1)
  }
  viewport(1344, 900)
  default_map <- paste("['S001','S002','S003','S004'].every(id=>drawn('#map_'+id))",
    "&& q('#peak_S004')?.innerText.includes('3,196') && q('#scope').innerText.includes('24 participant-days')")
  timer("First four charts and guide", b$Page$navigate(sprintf("http://127.0.0.1:%d", port)), default_map)
  cat(eval_js("document.querySelector('.workbench footer').innerText"), "\n")
  timer("Guided interval to minute profile", click("peak_S004"),
    "drawn('#trace') && q('#trace img').alt.includes('2025-01-22') && q('#style').value==='ribbon' && !Array.from(q('#style').options).some(o=>o.value==='hex') && q('#day_heading').innerText.includes('22 January') && q('#interval_readout').innerText.includes('3,196') && q('#clock').value==='840'")
  ready("q('#comparison').getBoundingClientRect().bottom<=q('#trace').getBoundingClientRect().top && !q('#trace_legend').innerText.includes('area to zero')", "plot controls and clean legend")
  ready("(()=>{const labels=[...q('#trace_legend').children]; const mid=el=>{const r=document.createRange();r.selectNodeContents(el.lastChild);const b=r.getBoundingClientRect();return b.top+b.height/2};const y=labels.map(mid);return y.length===3 && Math.max(...y)-Math.min(...y)<1})()", "matching text baselines for solid, dashed and inspected keys")
  transparent_table(".interval-stats")
  eval_js("document.getElementById('help_trigger').focus()")
  ready("q('[role=tooltip]')?.innerText.includes('Click or tap')", "keyboard plot help")
  b$Input$dispatchKeyEvent(type="keyDown",key="Escape",code="Escape",windowsVirtualKeyCode=27L)
  b$Input$dispatchKeyEvent(type="keyUp",key="Escape",code="Escape",windowsVirtualKeyCode=27L)
  ready("!q('[role=tooltip]') && document.activeElement===q('#help_trigger')", "Escape dismisses help in place")
  click("help_trigger")
  ready("q('[role=tooltip]')?.innerText.includes('Click or tap')", "activation reopens help")
  click("help_trigger")
  ready("!q('[role=tooltip]') && document.activeElement===q('#help_trigger')", "second activation closes help")
  eval_js("document.getElementById('help_trigger').blur()")
  timer("Selected file coverage", click("to_coverage"),
    "drawn('#coverage') && q('#coverage_heading').innerText.includes('S004') && q('#coverage_counts').innerText.includes('2,772')")
  transparent_table(".coverage-stats")
  timer("Genuinely missing channel", choose("coverage_channel", "AMB.LIGHT"),
    "q('#coverage_counts').innerText.includes('7,200') && q('#coverage img')?.alt.includes('AMB.LIGHT') && drawn('#coverage')")
  navigate("main_nav", "prepare")
  wait_for("document.querySelector('#return_prepare').offsetWidth>0", "Prepare context")
  click("return_prepare")
  ready("q('#coverage_channel').value==='AMB.LIGHT' && q('#coverage_counts .status-row').offsetWidth>0", "return from Prepare")
  navigate("main_nav", "group")
  wait_for("document.querySelector('#return_group').offsetWidth>0", "Group context")
  click("return_group")
  ready("q('#coverage_channel').value==='AMB.LIGHT' && q('#coverage_counts .status-row').offsetWidth>0", "return to coverage")
  timer("Back to the comparison", click("coverage_to_map"),
    paste0(default_map, " && q('#colour_key').innerText.includes('Outline')"))
  timer("Repeat selection, another person", click("peak_S001"),
    "drawn('#trace') && q('#trace img').alt.includes('2024-12-30') && q('#day_heading').innerText.includes('S001') && q('#interval_readout').innerText.includes('179')")
  click("to_map")
  ready(paste0(default_map, " && q('#map_S001').offsetWidth>0"), "repeat return")
  choose("question","spread")
  ready("q('#peak_S004').innerText.includes('14,453')", "day-to-day spread")
  click("peak_S004")
  ready("q('#day_heading').innerText.includes('26 January') && q('#contrast_day')?.innerText.includes('25 Jan') && drawn('#trace')", "brighter extreme")
  click("contrast_day")
  ready("q('#day_heading').innerText.includes('25 January') && q('#contrast_day')?.innerText.includes('26 Jan') && drawn('#trace')", "other date")
  # Narrow both directions at S004, preserving the clock. The same replacement
  # must appear in the readout, on coverage and in the map settings after returning.
  eval_js("document.querySelector('.adjust').open=true")
  for (scenario in list(c("all", "2025-01-22", "last", "22 Jan"),
                        c("all", "2025-01-26", "first", "26 Jan"))) {
    choose("window", scenario[1])
    ready("q('#inspected_day').options.length===24 && q('#window').value==='all' && q('#scope').innerText.includes('5 dates in this person’s window') && !q('.window-note')", "all dates available")
    choose("inspected_day", paste0("IZTECH_S004/",scenario[2]))
    ready(sprintf("q('#trace img')?.alt.includes('%s')",scenario[2]), "start date for narrowing")
    choose("window", scenario[3])
    ready(sprintf("q('.window-note')?.innerText.includes('%s is outside') && q('#day_heading').innerText.includes('S004') && q('#day_heading').innerText.includes('24 January') && q('#clock').value==='840' && q('#trace img')?.alt.includes('2025-01-24') && q('#interval_readout').innerText.includes('60 of 60')",scenario[4]), "retained participant and nearest eligible day")
    click("to_coverage")
    ready("q('#coverage img')?.alt.includes('S004') && q('#inspected_day').value.endsWith('2025-01-24') && q('#coverage').offsetWidth>0","retained date on coverage")
    click("coverage_to_map")
    eval_js("document.querySelector('.footnote').open=true")
    ready("q('#colour_key').innerText.includes('Outline') && (()=>{const cell=JSON.parse(q('#spec').innerText || '{}').inspected_cell; return cell?.Id==='IZTECH_S004' && cell.date==='2025-01-24' && cell.start===840})() && q('#map_S004').offsetWidth>0", "retained date on map")
    navigate("lens","day")
    ready("q('#trace').offsetWidth>0 && q('#day_heading').innerText.includes('24 January')", "return to corrected date")
  }
  choose("window","all")
  ready("q('#inspected_day').options.length===24 && q('#day_heading').innerText.includes('24 January') && !q('.window-note')", "eligible date stays put")
  # Test the compact recovery in the affected detail view.
  eval_js("Array.from(document.querySelectorAll('#people input:checked')).forEach(i=>i.click())")
  ready("q('#scope').innerText.includes('No participants') && q('#trace').offsetWidth===0 && q('#interval_readout').offsetWidth===0", "single compact empty day")
  click("restore")
  ready("q('#peak_S004')?.offsetWidth>0 && q('#scope').innerText.includes('24 participant-days')", "restore after empty detail")
  eval_js("document.querySelector('.adjust').open=false")
  ready("q('#map_S002').offsetWidth>0 && drawn('#map_S002')", "return for cell click")
  # Real pointer input at 12:30 on the third S002 row (9 January). Map coords
  # translate the independently chosen time/date to pixels, not to Shiny inputs.
  point <- eval_js("(()=>{const id='map_S002',out=Shiny.shinyapp.$values[id],p=out.coordmap.panels[0],d=p.domain,r=p.range;const el=document.querySelector('#'+id+' img');el.scrollIntoView({block:'center'});const box=el.getBoundingClientRect();const day=-Date.UTC(2025,0,9)/86400000;return {x:box.x+(r.left+(45000-d.left)/(d.right-d.left)*(r.right-r.left))*box.width/out.coordmap.dims.width,y:box.y+(r.bottom+(day-d.bottom)/(d.top-d.bottom)*(r.top-r.bottom))*box.height/out.coordmap.dims.height}})()")
  b$Input$dispatchMouseEvent(type="mousePressed",x=point$x,y=point$y,button="left",clickCount=1)
  b$Input$dispatchMouseEvent(type="mouseReleased",x=point$x,y=point$y,button="left",clickCount=1)
  ready("q('#day_heading').innerText.includes('S002') && q('#day_heading').innerText.includes('09 January') && q('#clock').value==='720' && q('#trace').offsetWidth>0", "actual tile drill-down")
  click("to_map")
  eval_js("document.querySelector('.adjust').open=true")
  choose("question","peak")
  choose("scale","linear")
  choose("window","first")
  choose("width","15")
  choose("variable","LIGHT")
  ready("q('#scope').innerText.includes('12 participant-days') && q('#scope').innerText.includes('linear') && q('#colour_key').innerText.includes('Photopic') && q('#peak_S004').offsetWidth>0", "adjusted comparison")
  eval_js("Array.from(document.querySelectorAll('#people input:checked')).forEach(i=>i.click())")
  ready("q('#scope').innerText.includes('No participants')", "empty state")
  timer("Restore four-person selection", click("restore"), paste0(default_map,
    " && q('#variable').value==='MEDI' && q('#width').value==='60' && q('#scale').value==='symlog'"))
  eval_js("document.querySelector('.adjust').open=false")
  click("banded")
  ready("q('.band-key')?.innerText.includes('≥10,000') && q('#scope').innerText.includes('fixed light-level bands') && q('#peak_S004').innerText.includes('3,196')", "discrete heatmap legend")
  click("peak_S004")
  ready("q('#trace').offsetWidth>0 && q('#trace img')?.alt.includes('2025-01-22') && q('#inspected_day').value.endsWith('2025-01-22')", "guided date from banded map")
  choose("width","30")
  ready("q('#clock').options.length===48 && q('#interval_readout').innerText.includes('30 of 30')", "30-minute intervals")
  choose("inspected_day","IZTECH_S004/2025-01-26")
  choose("style","ribbon")
  ready("q('#trace img')?.alt.includes('Area to zero') && q('#trace img').alt.includes('2025-01-26') && q('#interval_readout').innerText.includes('30 of 30')", "area on the example date")
  timer("Day plot pointer to interval", plot_click("trace",(16*60+10)*60),
    "q('#clock').value==='960' && q('#trace img')?.alt.includes('16:00–16:30') && q('#interval_readout').innerText.includes('29,036')")
  choose("comparison","people")
  ready("q('#interval_readout').innerText.includes('4 contributing people equally and uses 23 complete intervals') && q('.interval-stats tbody').rows[1]?.innerText.includes('All selected people') && q('#trace_legend').innerText.includes('selected people')", "equal-person reference with pooled distribution")
  choose("comparison","calendar")
  ready("q('#interval_readout').innerText.includes('S005 on 26 Jan 2025 had an interval mean of 868 lx') && q('.interval-stats tbody').rows.length===2 && q('#trace_legend').innerText.includes('S005')", "same local date across all source people")
  choose("inspected_day","IZTECH_S001/2024-12-26")
  ready("q('#interval_readout').innerText.includes('No other participant recorded on this calendar date') && q('.interval-stats tbody').rows.length===1 && !q('#trace_legend').innerText.includes('S005')", "same local date without any peers")
  choose("inspected_day","IZTECH_S004/2025-01-26")
  choose("style","box")
  ready("q('#trace img')?.alt.includes('Boxplots')", "choose a different style before a date comparison")
  choose("comparison","date")
  ready("q('#style').value==='ribbon' && q('#reference_day').offsetWidth>0 && q('#reference_day').options.length===23 && q('#reference_day').value.endsWith('S004/2025-01-25')", "specific date opens as an area with nearest other date")
  choose("reference_day","IZTECH_S002/2025-01-10")
  ready("q('#interval_readout').innerText.includes('S002 on 10 Jan 2025') && q('#trace_legend').innerText.includes('S002')", "two specific day profiles")
  for (name in c("Line", "Boxplots", "Count tiles", "Points")) {
    choose("style", c("Line"="line","Boxplots"="box","Count tiles"="tile","Points"="point")[[name]])
    ready(sprintf("drawn('#trace') && q('#trace img').alt.includes('%s') && q('#clock').value==='960' && q('#interval_readout').innerText.includes('29,036')",name), paste(name,"profile"))
  }
  choose("comparison","none")
  ready("!q('#trace_legend').innerText.includes('median') && !q('#interval_readout').innerText.includes('S002')", "comparison off")
  choose("inspected_day","IZTECH_S004/2025-01-24")
  choose("clock","600")
  ready("q('.big-number').innerText.includes('7,145') && q('#interval_readout').innerText.includes('30 of 30')", "unmasked worked interval")
  eval_js("document.querySelector('.adjust').open=true")
  click("mask_high")
  eval_js("document.querySelector('.adjust').open=false")
  ready("q('#scope').innerText.includes('above 5,000 lx') && q('#interval_readout').innerText.includes('21 of 30') && q('.big-number').innerText.includes('489') && q('.interval-stats tbody').innerText.includes('1,095')", "nine high minutes masked without interpolation")
  choose("comparison","people")
  ready("q('.interval-stats tbody').rows[1]?.innerText.includes('690/690 min') && Array.from(q('.interval-stats tbody').rows[1].cells).slice(1).map(c=>c.textContent).join('|')==='0|23|4,567' && q('#interval_readout').innerText.includes('70 lx reference')", "complete all-selected comparison in masked half hour")
  choose("comparison","person")
  ready("q('.interval-stats tbody').rows[1]?.innerText.includes('120/120 min') && Array.from(q('.interval-stats tbody').rows[1].cells).slice(1).map(c=>c.textContent).join('|')==='0.02|39|4,567'", "other dates for the same person")
  choose("comparison","people")
  choose("width","5")
  ready("q('#clock').options.length===288 && q('#clock').value==='600' && q('#interval_readout').innerText.includes('5 of 5') && q('.interval-stats tbody').rows[1]?.innerText.includes('115/115 min')", "five-minute inspection on the one-minute source")
  choose("clock","625")
  ready("q('#trace img')?.alt.includes('10:25–10:30') && q('#interval_readout').innerText.includes('0 of 5 minutes observed') && q('.big-number').innerText==='No readings' && Array.from(q('.interval-stats tbody').rows[1].cells).slice(1).map(c=>c.textContent).join('|')==='0|40|4,567'", "missing five-minute focus retains the selected comparison")
  click("to_map")
  ready("drawn('#map_S004') && q('#map_S004 img').alt.includes('5 minute cells') && q('#map_S004').offsetWidth>0 && q('#scope').innerText.startsWith('4 participants · 24 participant-days') && q('#colour_key').innerText.includes('Outline')", "five-minute heatmap and guide")
  navigate("lens","day")
  ready("q('#trace').offsetWidth>0 && q('#clock').value==='625' && q('#scope').innerText.startsWith('S004 · one-minute measurements') && q('#trace img')?.alt.includes('10:25–10:30')", "five-minute selection survives map return")
  choose("width","30")
  ready("q('#clock').value==='600' && q('#interval_readout').innerText.includes('21 of 30')", "restoring half-hour aligns to its start")
  click("to_coverage")
  ready("q('.coverage-stats caption')?.innerText.includes('24 Jan') && Number(Array.from(q('.coverage-stats tbody').rows).find(r=>r.cells[0].textContent.trim()==='Missing')?.cells[1].textContent)>0", "masked day totals")
  click("to_day")
  ready("q('#trace').offsetWidth>0 && q('#interval_readout').innerText.includes('21 of 30')", "mask survives coverage")
  click("clear_mask")
  ready("!q('.mask-note') && q('.big-number').innerText.includes('7,145') && q('#interval_readout').innerText.includes('30 of 30')", "original measurements restored")
  ready("!Array.from(q('#inspected_day').options).some(o=>o.value==='IZTECH_S004/2025-01-21')", "day picker starts with each file")
  choose("comparison","calendar")
  ready("q('#trace').offsetWidth>0 && q('.interval-stats tbody').rows[1]?.innerText.includes('S005') && q('#interval_readout').innerText.includes('145 lx from 30 of 30 minutes')", "same-date peer on the selected recording date")
  choose("comparison","person")
  choose("inspected_day","IZTECH_S002/2025-01-12")
  choose("clock","840")
  ready("q('#trace img')?.alt.includes('2025-01-12')", "coverage trial participant")
  eval_js("document.querySelector('.adjust').open=true")
  choose("window","first")
  ready("q('#day_heading').innerText.includes('09 January')", "narrow S002 window")
  eval_js("document.querySelector('.adjust').open=false")
  click("to_coverage")
  ready("q('#coverage img')?.alt.includes('S002') && q('#coverage_counts').innerText.includes('5,659') && q('#coverage_counts').innerText.includes('2,981') && q('#coverage_counts').innerText.includes('Below zero')", "coverage by sign")
  ready("Array.from(q('#inspected_day').options).filter(o=>o.value.startsWith('IZTECH_S002/')).map(o=>o.value.slice(-2)).join(',')==='07,08,09,10,11,12' && q('.coverage-stats tfoot tr').cells[2].textContent==='8,640'", "keyboard dates and denominator use the same recording boundaries")
  plot_click("coverage",14.2,3)
  ready("q('#coverage').offsetWidth>0 && q('.coverage-stats caption').innerText.includes('10 Jan') && q('#clock').value==='840'", "recorded row selected in place")
  click("to_day")
  ready("q('#day_heading').innerText.includes('10 January') && q('#trace img')?.alt.includes('14:00–14:30') && q('#window').value==='first' && q('#scope').innerText.includes('outside the selected heatmap dates') && q('#interval_readout').innerText.includes('205')", "recorded strip outside the filter")
  click("to_coverage")
  ready("q('#coverage').offsetWidth>0 && drawn('#coverage')", "back to coverage before last date")
  plot_click("coverage",-2,1)
  ready("q('#coverage').offsetWidth>0 && q('.coverage-stats caption').innerText.includes('12 Jan') && Array.from(q('.coverage-stats tbody').rows).find(r=>r.cells[0].textContent.trim()==='Outside file')?.cells[2].textContent==='0' && q('#clock').value==='840'", "last strip is the last recording date")
  plot_click("coverage",9.25,5)
  ready("q('.coverage-stats caption').innerText.includes('08 Jan') && q('#coverage').offsetWidth>0 && q('#clock').value==='840'", "another strip preserves clock and coverage")
  click("to_day")
  ready("q('#day_heading').innerText.includes('08 January') && q('#trace img')?.alt.includes('14:00–14:30') && q('#trace').offsetWidth>0", "recorded date opens explicitly")
  click("to_map")
  ready("q('.band-key')?.offsetWidth>0 && q('#colour_key').innerText.includes('Outline')", "selected map cell in banded mode")
  click("banded")
  ready("q('.gradient-wrap')?.offsetWidth>0 && q('#colour_key').innerText.includes('Outline')", "restore continuous legend")
  ready(legend_fits, "unmasked continuous heatmap scale labels")
  eval_js("document.querySelector('.adjust').open=true")
  click("mask_high")
  eval_js("document.querySelector('.adjust').open=false")
  ready("q('.tick.last')?.textContent==='4,000' && q('#scope').innerText.includes('above 5,000')", "owner’s masked heatmap domain")
  ready(legend_fits, "masked half-hour scale favours 100 and 1,000")
  choose("width","5")
  ready("q('.tick.last')?.textContent==='5,000' && JSON.parse(q('#spec').textContent).fill_limits[1]===5000", "five-minute masked scale keeps its real upper bound")
  for (w in c(320,390,768,1024,1440)) {
    viewport(w, 800)
    wait_for(sprintf("window.innerWidth===%d && document.documentElement.scrollWidth <= window.innerWidth", w),
             paste("responsive width",w))
    ready(legend_fits, paste("separated masked symlog labels",w))
  }
  choose("width","15")
  ready("JSON.parse(q('#spec').textContent).bin_minutes===15 && q('#scope').innerText.includes('above 5,000')", "annotated masked 15-minute view")
  for (w in c(1370, 320, 390)) {
    viewport(w, 900)
    ready(legend_fits, paste("one lux and the decades on the masked 15-minute map at",w))
  }
  choose("scale","linear")
  ready("q('#scope').innerText.includes('linear')", "linear heatmap active")
  ready(legend_fits, "separated linear labels")
  choose("inspected_day","IZTECH_S003/2025-01-09")
  navigate("lens","coverage")
  ready("drawn('#coverage') && q('.coverage-stats caption').textContent.includes('09 Jan') && q('.coverage-stats tfoot tr').cells[2].textContent==='8,640' && Array.from(q('.coverage-stats tbody').rows).find(r=>r.cells[0].textContent.trim()==='Missing')?.cells[1].textContent==='22' && JSON.parse(q('#spec').textContent).window.join(',')==='2025-01-07,2025-01-12'", "masked S003 retains six real dates and interior missing minutes")
  cat("All routes passed, including the direct tile click, empty recovery and responsive containment.\n")
}
run()
