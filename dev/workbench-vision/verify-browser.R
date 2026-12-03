library(chromote)
b <- ChromoteSession$new()
on.exit(b$close())
ev <- function(js) b$Runtime$evaluate(js,returnByValue=TRUE)$result$value
wait <- function(js) {
  for(i in 1:300) {
    if(isTRUE(ev(js))) return(invisible(TRUE))
    Sys.sleep(.08)
  }
  stop(substr(ev("document.body.innerText"),1,5000))
}
ready <- function(test) wait(paste0("(()=>{const img=document.querySelector('#plot img');return !!img && img.complete && img.naturalWidth>0 && !document.documentElement.classList.contains('shiny-busy') && ",test,"})()"))
t <- proc.time()[3]
b$Page$navigate("http://127.0.0.1:7540")
ready("document.querySelector('#spec').textContent.includes('2025-01-22')")
cat("First default render (navigation to decoded chart and matching settings):",proc.time()[3]-t,"s\n")
cat(ev("document.body.innerText"),"\n")
img <- function() ev("document.querySelector('#plot img').src")
switch_to <- function(js,test) {
  ev("window.previousPlot=document.querySelector('#plot img').src")
  t <- proc.time()[3]
  ev(js)
  ready(paste0("img.src!==window.previousPlot && ",test))
  cat("Settled:",test,round(proc.time()[3]-t,3),"s\n")
}
switch_to("document.querySelector('#day').value='2';document.querySelector('#day').dispatchEvent(new Event('change',{bubbles:true}))","document.querySelector('#spec').textContent.includes('2025-01-23')")
switch_to("document.querySelector('input[value=coverage]').click()","document.querySelector('#key').textContent.includes('Measured zero') && document.querySelector('#spec').textContent.includes('minute status')")
switch_to("document.querySelector('#focus').value='IZTECH_S004';document.querySelector('#focus').dispatchEvent(new Event('change',{bubbles:true}))","document.querySelector('#spec').textContent.includes('IZTECH_S004')")
cat(ev("document.querySelector('#key').innerText"),"\n")
switch_to("document.querySelector('#channel').value='AMB.LIGHT';document.querySelector('#channel').dispatchEvent(new Event('change',{bubbles:true}))","document.querySelector('#key').textContent.includes('7,200') && document.querySelector('#spec').textContent.includes('AMB.LIGHT')")
switch_to("document.querySelector('input[value=daily]').click()","document.querySelector('#spec').textContent.includes('2025-01-23') && document.querySelectorAll('#people input:checked').length===4")
b$close()
