# Rscript --vanilla dev/metrics-integration/verify-order.R <frozen trial port> [screenshot folder]
# Check the shortened weekday/weekend fixture in a fresh headless session.
source("dev/summary-vision/runtime.R")

check_order <- function(port, screenshots = NA_character_) {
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
  ready <- function(s) wait(sprintf("q('%s')?.checkVisibility() && !q('#metrics-w2-comparison .collapsing')", s))
  labels <- function(s) unlist(js(sprintf("return all('%s').map(e => e.textContent.trim())", s)))
  fold <- function(rows, label) js(sprintf("return all('%s .sum-fold').find(
    e => e.querySelector('strong').textContent === '%s').dataset.bsTarget", rows, label))
  expand <- function(body) click(paste0("button[data-bs-target=\"", body, "\"]"))
  show_person <- function(id) js(sprintf("const s = q('#metrics-w2-view'); s.value = '%s';
      s.dispatchEvent(new Event('change', { bubbles: true }))", id))
  capture <- function(name) {
    if (is.na(screenshots)) return(invisible(NULL))
    js("q('#metrics-w2-comparison .mc-total').scrollIntoView({block:'start',behavior:'instant'})")
    Sys.sleep(.4)
    writeBin(jsonlite::base64_dec(b$Page$captureScreenshot()$data),
      file.path(screenshots, paste0("metrics-order-", name, ".png")))
  }
  # Read the rendered values and compare their order in R. The checks use
  # visible cells so they also catch stale sorting after a weighting change.
  check_column <- function(column, high, table) {
    cells <- js(sprintf("return all('%s').map(row => Array.from(row.querySelectorAll(
      ':scope > td:nth-of-type(%d) .mv-value > strong')).find(e => e.checkVisibility())?.innerText || '')",
      table, column))
    values <- as.numeric(sub(" .*", "", gsub(",", "", unlist(cells))))
    stopifnot(length(values) >= 2L, any(is.finite(values)),
      isTRUE(all.equal(values, sort(values, decreasing = high, na.last = TRUE))))
  }
  resize(1445L)
  b$Page$navigate(paste0("http://127.0.0.1:", port))
  ready("#metrics-w1-calculate")
  js("const s = q('#metrics-source'); s.value = 'dataset_m12iztechpartial';
      s.dispatchEvent(new Event('change', { bubbles: true }))")
  ready("#metrics-w2-calculate")
  cat("Shortened-days fixture ready.\n")
  click("#metrics-w2-calculate")
  total <- "#metrics-w2-comparison .mc-total"
  button <- paste(total, "thead .mc-order[data-card=M3]")
  group <- "#metrics-w2-comparison .mc-group .mc-overall"
  ready(paste(group, ".sum-fold"))
  wait("document.fonts.status === 'loaded'")
  capture("overview")
  groups <- function() labels(paste(group, ".mc-overall-label"))
  status <- function() labels(paste(total, ".mc-order-state"))[[1L]]
  original <- groups()
  stopifnot(setequal(original, c("Weekday", "Weekend")), status() == "Original order")
  click("#metrics-w2-flat")
  flat <- "#metrics-w2-comparison .mc-flat"
  raw <- paste(flat, "tbody tr")
  sort_flat <- paste(flat, ".mc-order[data-card=M2]")
  ready(sort_flat)
  stopifnot(length(labels(raw)) == 60L, !length(labels(group)))
  raw_order <- labels(paste(raw, "th"))
  click(sort_flat)
  check_column(2, TRUE, raw)
  top <- labels(paste(raw, "td:nth-of-type(2) strong"))[1]
  stopifnot(grepl("224 min", top), isTRUE(js(sprintf("return q('%s td:nth-of-type(2) .mv-track span').style.width === '100%%'", raw))))
  for (width in c(320L, 390L, 540L, 1366L)) {
    resize(width, switch(as.character(width), "320" = 700L, "390" = 844L, 768L))
    js("const s = q('.mc-flat-scroll'); s.scrollLeft = s.scrollWidth")
    Sys.sleep(.4)
    # A sticky row heading must leave the entire rightmost cell readable.
    stopifnot(isTRUE(js("const box = q('.mc-flat-scroll'), row = box.querySelector('tbody tr'),
      head = row.querySelector('th').getBoundingClientRect(), last = row.lastElementChild.getBoundingClientRect();
      return head.right <= last.left + 1 && last.right <= box.getBoundingClientRect().right + 1")))
    check_focus <- function(n) {
      wait(sprintf("document.activeElement === q('.mc-flat tbody tr:nth-child(%d) a.mv-date')", n))
      Sys.sleep(.35)
      stopifnot(isTRUE(js("const d = document.activeElement.getBoundingClientRect(),
        h = q('.mc-flat thead th').getBoundingClientRect(),
        box = q('.mc-flat-scroll').getBoundingClientRect();
        return d.top >= Math.max(0, h.bottom) && d.bottom <= Math.min(innerHeight, box.bottom) &&
          document.activeElement.contains(document.elementFromPoint(d.left + d.width/2, d.top + d.height/2))")))
    }
    tab <- function(shift = FALSE) {
      for (action in c("keyDown", "keyUp"))
        b$Input$dispatchKeyEvent(type = action, key = "Tab", code = "Tab",
          windowsVirtualKeyCode = 9L, modifiers = as.integer(shift) * 8L)
    }
    for (row in c(1L, 10L)) {
      day <- sprintf("%s tbody tr:nth-child(%d) a.mv-date", flat, row)
      if (row == 1L) stopifnot(grepl("25 Apr 2025", labels(day)[[1]]))
      js(sprintf("q('%s').scrollIntoView({block:'center',behavior:'instant'})", day))
      click(day)
      wait("q('#visualize-back_metrics')?.checkVisibility() && q('#visualize-trace img')")
      click("#visualize-back_metrics")
      check_focus(row)
      tab()
      check_focus(row + 1L)
      tab(TRUE)
      check_focus(row)
      stopifnot(isTRUE(js("return !!q('.mc-flat th[aria-sort=descending] [data-card=M2]')")))
      if (row == 1L && width < 600L) {
        # Move back through each sort control and card link, including
        # M2, which can otherwise be hidden under the frozen row headings.
        js("const box = q('.mc-flat-scroll'); box.scrollLeft = box.scrollWidth")
        Sys.sleep(.3)
        for (shift in c(rep(TRUE, 6), rep(FALSE, 5))) {
          tab(shift)
          Sys.sleep(.35)
          stopifnot(isTRUE(js("const a = document.activeElement, r = a.getBoundingClientRect(),
            box = q('.mc-flat-scroll'), h = q('.mc-flat thead th').getBoundingClientRect(),
            cell = a.closest('.mc-flat thead th')?.getBoundingClientRect();
            return !!cell && cell.left >= h.right - 1 &&
              cell.right <= box.getBoundingClientRect().left + box.clientWidth + 1 &&
              a.contains(document.elementFromPoint(r.left + r.width/2, r.top + r.height/2))")))
        }
      }
    }
    cat("Back to Metrics and keyboard focus visible at", width, "px.\n")
  }
  resize(1445L)
  js("q('.mc-flat-scroll').scrollLeft = 0")
  click(sort_flat)
  check_column(2, FALSE, raw)
  click(sort_flat)
  stopifnot(identical(labels(paste(raw, "th")), raw_order))
  click("#metrics-w2-flat")
  ready(paste(group, ".sum-fold"))
  cat("One table, 60 results, column maximum and all sort directions passed.\n")
  weekday <- fold(group, "Weekday")
  weekend <- fold(group, "Weekend")
  gaps <- unlist(js("const r = all('#metrics-w2-comparison tr.mc-overall').map(e => e.getBoundingClientRect());
    return [r[1].top-r[0].bottom, r[2].top-r[1].bottom]"))
  stopifnot(abs(diff(gaps)) < 1, all(gaps > 0))
  js(sprintf("q('%s').focus()", button))
  b$Input$dispatchKeyEvent(type = "keyDown", key = "Enter", code = "Enter", windowsVirtualKeyCode = 13L, text = "\r")
  b$Input$dispatchKeyEvent(type = "keyUp", key = "Enter", code = "Enter", windowsVirtualKeyCode = 13L)
  stopifnot(status() == "M3 · Highest first",
    isTRUE(js("return !!q('#metrics-w2-comparison .mc-total th[aria-sort=descending]')")))
  check_column(3, TRUE, group)
  click(paste(group, ".sum-fold"))
  # Opening after sorting exercises asynchronously mounted detail tables.
  people <- paste(weekend, ".mc-people .mc-person")
  ready(paste(people, ".sum-fold"))
  check_column(3, TRUE, people)
  person <- js(sprintf("return q('%s .sum-fold').id", people))
  details <- paste0("#", person)
  click(details)
  dates <- paste0("#", js(sprintf("return q('%s').getAttribute('aria-controls')", details)), " .mc-days tbody tr")
  ready(paste(dates, ".mv-date"))
  capture("sorted")
  if (!is.na(screenshots)) {
    js("document.documentElement.dataset.bsTheme = 'dark'")
    capture("dark")
    js("document.documentElement.dataset.bsTheme = 'light'")
  }
  check_column(3, TRUE, dates)
  click(button)
  check_column(3, FALSE, group)
  check_column(3, FALSE, people)
  check_column(3, FALSE, dates)
  click(button)
  stopifnot(identical(groups(), original))
  ready(paste(dates, "a.mv-date"))
  capture("original")
  resize(1366L, 768L)
  expand(weekday)
  others <- paste(weekday, ".mc-people .mc-person")
  ready(paste(others, ".sum-fold"))
  weekday_days <- fold(others, "IZTECH_S002")
  weekend_days <- fold(people, "IZTECH_S002")
  tied_days <- fold(others, "IZTECH_S011")
  for (body in c(weekday_days, weekend_days, tied_days)) {
    expand(body)
    ready(paste(body, "a.mv-date"))
  }
  people_order <- labels(paste(others, ".sum-fold strong"))
  date_order <- labels(paste(weekday_days, ".mv-date"))
  check_branches <- function(high) {
    for (table in c(group, people, others, paste(weekday_days, ".mc-days tbody tr"), paste(weekend_days, ".mc-days tbody tr")))
      check_column(1, high, table)
    stopifnot(grepl("07 Jan", tail(labels(paste(weekday_days, ".mv-date")), 1)))
    tied <- labels(paste(tied_days, ".mv-date"))
    stopifnot(match(TRUE, grepl("15 Apr", tied)) < match(TRUE, grepl("16 Apr", tied)))
  }
  first <- paste(total, "thead .mc-order[data-card=M1]")
  click(first)
  check_branches(TRUE)
  click(first)
  stopifnot(status() == "M1 · Lowest first")
  check_branches(FALSE)
  click(first)
  stopifnot(status() == "Original order", identical(labels(paste(others, ".sum-fold strong")), people_order),
    identical(labels(paste(weekday_days, ".mv-date")), date_order))
  # A link on a sorted weekend still reaches the same date and returns
  # focus to its link. Sorting also survives a change in participant.
  click(first)
  click(first)
  link <- js(sprintf("return all('%s a.mv-date').find(e => e.innerText.includes('12 Jan')).id", weekend_days))
  click(paste0("#", link))
  wait("document.activeElement?.id === 'visualize-back_metrics' && q('#visualize-trace img')?.checkVisibility()")
  wait("q('#visualize-scope').innerText.includes('12 Jan')")
  click("#visualize-back_metrics")
  wait(sprintf("document.activeElement?.id === '%s'", link))
  check_branches(FALSE)
  show_person("IZTECH_S002")
  wait("q('#metrics-w2-comparison .mc-total')?.innerText.includes('IZTECH_S002')")
  ready(paste(weekday, ".mc-days .mv-date"))
  check_column(1, FALSE, paste(weekday, ".mc-days tbody tr"))
  show_person("all")
  ready(paste(weekday_days, "a.mv-date"))
  ready(paste(weekend_days, "a.mv-date"))
  check_branches(FALSE)
  click(first)
  click(first)
  click("#metrics-w2-mean_weight input[value=days]")
  wait("q('#metrics-w2-mean_weight input[value=days]').checked && !q('html.shiny-busy')")
  check_column(1, TRUE, group)
  click("#metrics-w2-complete_means")
  wait("q('#metrics-w2-complete_means').checked && !q('html.shiny-busy')")
  check_column(1, TRUE, group)
  check_column(1, TRUE, people)
  ready(paste(dates, "a.mv-date"))
  # Numeric columns should stay aligned from Overall down to a single date.
  x <- js("return all('#metrics-w2-comparison .mv-comparison > tbody > tr:not(.mc-nested) > td:nth-of-type(2)')
    .filter(e => e.checkVisibility()).map(e => e.getBoundingClientRect().x)")
  stopifnot(diff(range(unlist(x))) < 1)
  # Editing a sorted metric should keep the selected order and open folds.
  js("const s = q('#metrics-w2-M1_value'); s.focus(); s.value = '120';
      for (const type of ['input','change']) s.dispatchEvent(new Event(type, { bubbles: true }));
      s.blur()")
  wait("q('#metrics-w2-status').innerText.includes('Settings changed')")
  click("#metrics-w2-calculate")
  wait("q('#metrics-w2-status').innerText.includes('1 calculated · 2 reused') &&
        q('#metrics-w2-comparison .mc-total th[aria-sort=descending]')")
  ready(paste(dates, "a.mv-date"))
  check_column(1, TRUE, group)
  check_column(1, TRUE, people)
  resize(390L, 844L)
  mobile <- paste(total, ".mv-mobile .mc-order[data-card=M1]")
  ready(mobile)
  capture("mobile")
  click(mobile)
  check_column(1, FALSE, group)
  ready(paste(dates, "a.mv-date"))
  click(mobile)
  stopifnot(identical(groups(), original), !length(errors))
  cat("Metric sorting, weighting, lazy detail, date links, column alignment, recalculation and mobile controls passed.\n")
}

args <- commandArgs(trailingOnly = TRUE)
check_order(as.integer(args[1]), args[2])
