# Compare the working areas of the same two journeys at 100% browser zoom.
# Source from verify-browser.R with "workflow" and the viewport width.
laptop <- "1366" %in% args
width <- if (laptop) 1366L else 1600L
height <- if (laptop) 768L else 1000L
b$Emulation$setDeviceMetricsOverride(width = width, height = height,
  deviceScaleFactor = 1, mobile = FALSE)
node_id <- function(selector) {
  root <- b$DOM$getDocument(depth = 0L)$root$nodeId
  b$DOM$querySelector(nodeId = root, selector = selector)$nodeId
}
extent <- function(selector) {
  id <- node_id(selector)
  if (!id) return(c(NA, NA))
  bounds <- b$DOM$getBoxModel(nodeId = id)$model$border
  round(range(unlist(bounds)[c(2, 4, 6, 8)]))
}
record <- function(step, extra = NULL) {
  fields <- c(mean = "#summary-tree tbody tr:first-child", plot = "#summary-distribution img",
              table = "#summary-tree table", extra)
  coords <- vapply(fields, extent, numeric(2))
  cat(width, "x", height, step, paste(names(fields), coords[1, ], coords[2, ],
     sep = ":", collapse = "  "), "\n")
  snap(paste0(step, "-", width, ".png"))
  # Print the same measurements for the earlier build. On the final layout
  # require the pieces needed for each comparison to share the viewport.
  if (node_id("#summary-table_start") > 0L) {
    visible <- switch(step,
      overview = c("mean", "table", "plot"),
      stacked = c("mean", "table", "plot", "legend"),
      expanded = c("day", "plot"),
      returned = c("day", "person", "plot"),
      weekday = c("mean", "paging", "plot", "legend"))
    stopifnot(all(coords[1, visible] >= 0), all(coords[2, visible] <= height))
  }
}
settle <- function() {
  # Allow the CSS expansion and plot resize to finish before reading geometry.
  Sys.sleep(.55)
}
click("#main_nav a[data-value=dashboard]")
wait("q('#dashboard-dataset_name h1')?.checkVisibility()")
click("#main_nav a[data-value=summary]")
wait(initial)
settle()
record("overview")
choose("#summary-weight", "days")
wait("t('#summary-value_overall')==='97.9 min'")
choose("#summary-weight", "groups")
choose("#summary-chart", "hist_groups")
wait("img?.alt.includes('Stacked bars with Female') && t('#summary-value_overall')==='113.9 min'")
settle()
record("stacked", c(legend = "#summary-bottom"))
open_person("IZTECH_S001")
date <- "[data-dates-for=IZTECH_S001] tbody tr:nth-child(2) a"
wait("t('[data-dates-for=IZTECH_S001]').includes('Not reached')")
settle()
record("expanded", c(day = date))
keyboard(date)
wait("t('#visualize-day_title').includes('25 December 2024') && q('#visualize-trace img')?.alt.includes('25 Dec 2024')")
keyboard("#visualize-back_summary")
wait(paste0("document.activeElement===q(",quote_js(date),")"))
settle()
record("returned", c(day = date, person = "button[data-participant=IZTECH_S001]"))
choose("#summary-source", "dataset_m11cohort")
wait("t('#summary-counts').includes('34 of 44') && t('#summary-tree').includes('135.3 min')")
first <- "#summary-tree .sum-hierarchy > tbody > tr:nth-child(2) :is(button,a.sum-fold)"
click(first)
wait("t('#summary-browse_location')==='IZTECH' && t('#summary-tree').includes('Weekday')")
click(first)
wait("t('#summary-browse_location')==='Weekday' && (img?.alt.includes('All 17 groups') || img?.alt.includes('groups 1 to 12 of 17'))")
settle()
pager <- if (node_id("#summary-next_groups")) "#summary-next_groups" else "#summary-page"
record("weekday", c(paging = pager, legend = "#summary-bottom"))
if (node_id("#summary-page") > 0L) {
  if (node_id("#summary-page_only") > 0L) {
    wait("!q('#summary-page_only').checked && img?.alt.includes('All 17 groups') && q('#summary-bottom').querySelectorAll('i').length===17")
    click("#summary-page_only")
    wait("img?.alt.includes('groups 1 to 12 of 17') && img.alt.includes('12 included participant-days')")
  }
  phone <- intersect(args, c("320", "390"))
  if (length(phone)) {
    width <- as.integer(phone[1])
    height <- if (width == 320L) 700L else 844L
    b$Emulation$setDeviceMetricsOverride(width = width, height = height,
      deviceScaleFactor = 1, mobile = FALSE)
    settle()
  }
  # The range selector follows the last row. Walk both pages in both
  # directions to catch links hidden below the list or its sticky heading.
  key <- function(name, code, shift = FALSE) {
    for (event in c("keyDown", "keyUp"))
      b$Input$dispatchKeyEvent(type = event, key = name, code = name,
        windowsVirtualKeyCode = code, modifiers = if (shift) 8L else 0L)
  }
  check_row <- function(i) {
    selector <- sprintf(".sum-rows tbody tr:nth-child(%d) a.sum-fold:focus", i + 1L)
    link <- extent(selector)
    limits <- c(max(0, extent(".sum-rows thead")[2]), min(height, extent(".sum-rows")[2]))
    cat("Row", i, "focus", link, "visible area", limits, "\n")
    if (anyNA(link) || link[1] < limits[1] || link[2] > limits[2]) {
      snap(paste0("focus-", width, "-", i, ".png"))
      stop("Focused group is outside the visible table rows")
    }
  }
  walk_rows <- function(n) {
    for (i in n:1) {
      key("Tab", 9L, shift = TRUE)
      settle()
      check_row(i)
    }
    for (i in 2:n) {
      key("Tab", 9L)
      settle()
      check_row(i)
    }
    key("Tab", 9L)
    wait("document.activeElement===q('#summary-page input:checked')")
  }
  check_range <- function(page) {
    wait("document.activeElement===q('#summary-page input:checked')")
    limits <- extent("#summary-page label:has(input:checked)")
    cat(width, "x", height, "range", page, "focus", limits, "\n")
    snap(paste0("range-", width, "-", page, ".png"))
    stopifnot(limits[1] >= 0, limits[2] <= height)
  }
  b$DOM$focus(nodeId = node_id("#summary-page input:checked"))
  key("ArrowRight", 39L)
  wait("img?.alt.includes('groups 13 to 17 of 17') && t('#summary-tree').includes('IZTECH_S017')")
  settle()
  check_range(2L)
  walk_rows(5L)
  key("ArrowLeft", 37L)
  wait("img?.alt.includes('groups 1 to 12 of 17') && t('#summary-tree').includes('IZTECH_S012')")
  settle()
  check_range(1L)
  walk_rows(12L)
  # Repeat from the last participant, with natural Tab focus on the range.
  key("ArrowRight", 39L)
  wait("img?.alt.includes('groups 13 to 17 of 17')")
  settle()
  check_range(2L)
  key("ArrowLeft", 37L)
  wait("img?.alt.includes('groups 1 to 12 of 17')")
  settle()
  check_range(1L)
}
stopifnot(!length(errors))
