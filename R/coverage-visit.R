# A short-lived Visualize visit. Keep original row and file identities, real
# instants and both sides of the break. Never send the full table to Chrome.
coverage_visit <- function(track, state, record) {
  d <- track$readings
  e <- coverage_event(track, state$index, state$event)
  if (!is.null(state$window)) {
    e$from <- state$window[1]
    e$to <- state$window[2]
  }
  instant <- e$kind %in% c("jitter", "duplicate")
  within <- d$time >= e$from & if (instant) d$time <= e$to else d$time < e$to
  before <- utils::tail(which(d$time < e$from), 1)
  after <- which(!within & d$time >= e$to)[1]
  neighbors <- c(before, after)
  neighbors <- neighbors[!is.na(neighbors)]
  margin <- max(if (track$known) track$epoch * 30 else 60, (e$to - e$from) / 8)
  left <- min(e$from, d$time[neighbors]) - margin
  right <- max(e$to, d$time[neighbors]) + margin
  if (e$kind == "day" && (any(within) || !is.null(state$window))) {
    left <- e$from
    right <- e$to
  }
  selected <- which(d$time >= left & d$time <= right)
  if (e$kind == "day" && (any(within) || !is.null(state$window))) selected <- which(within)
  # Edges of a missing run, plus the nearest readings when a day is empty.
  rows <- which(within)
  edges <- c(before, if (length(rows)) rows[c(1L, length(rows))], after)
  edges <- unique(edges[!is.na(edges)])
  evidence <- d[edges, , drop = FALSE]
  evidence$position <- ifelse(evidence$time < e$from, "Before", ifelse(within[edges], "Inside", "After"))
  # This detail plot draws raw points and supports selecting individual readings.
  too_many <- length(selected) > 500000L
  list(bands = coverage_bands(track, e), key = coverage_record_key(record), name = record$display_name, revision = record$revision,
    id = track$id, zone = track$zone, variable = track$variable, epoch = track$epoch, event = e,
    day = c(track$start[state$index], track$end[state$index]),
    unit = metadata_display_unit(dashboard_variable_metadata(record, track$variable)$unit),
    date = track$days$Date[state$index], inside = sum(within), usable = sum(within & d$observed),
    zeros = sum(d$value[within & d$observed] == 0), generated = sum(within & d$generated),
    split_files = length(analysis_keys(record, stats::setNames(vector("list", length(track$identity)), track$identity))) > 1L,
    files = track$files, xlim = c(left, right), edges = evidence, limited = too_many,
    shown = if (!too_many) d[selected, , drop = FALSE])
}

# Align ticks to the local wall clock, but plot at real instants. Generate
# candidate ticks for each offset in the window, retaining only those valid
# at the time. This keeps both repeated hours and skips a missing hour.
coverage_time_axis <- function(limits, zone, width) {
  span <- diff(limits)
  shift <- function(x) {
    instant <- as.POSIXct(x, origin = "1970-01-01", tz = zone)
    round(as.numeric(lubridate::force_tz(instant, "UTC")) - x)
  }
  offsets <- unique(shift(c(seq(limits[1], limits[2], by = 43200), limits[2])))
  grid <- function(step) {
    at <- lapply(offsets, function(offset) {
      first <- ceiling((limits[1] + offset) / step)
      last <- floor((limits[2] + offset) / step)
      if (first > last) return(numeric())
      ticks <- seq.int(first, last) * step - offset
      ticks[shift(ticks) == offset]
    })
    sort(unique(unlist(at, use.names = FALSE)))
  }
  midnight <- grid(86400)
  capacity <- max(2, min(10, floor((width - 100) / if (length(offsets) > 1L) 96 else 82)))
  minimum <- span / capacity
  steps <- c(1, 2, 5, 10, 15, 20, 30, 60 * c(1, 2, 5, 10, 15, 20, 30),
    3600 * c(1, 2, 3, 4, 6, 12), 86400 * c(1, 2, 3, 7, 14, 28, 56, 91, 182, 365))
  if (minimum < 1) steps <- c(c(1, 2, 5) * 10^floor(log10(minimum)), steps)
  step <- min(c(steps[steps >= minimum], ceiling(minimum / 86400) * 86400))
  if (step >= 86400 && length(midnight) < 2L) step <- 43200
  # For long spans label a subset of the local dates, starting with the
  # first visible midnight. Keep every midnight line, even between labels.
  at <- if (step >= 86400) midnight[seq(1L, length(midnight), by = step / 86400)] else grid(step)
  if (!length(at)) at <- limits[1]
  date <- coverage_clock(at, zone, "%d %b")
  if (step >= 86400) {
    labels <- date
    below <- if (length(unique(coverage_clock(at, zone, "%Y"))) > 1L)
      coverage_clock(at, zone, "%Y") else rep("", length(at))
  } else {
    labels <- coverage_clock(at, zone, if (step < 60) "%H:%M:%S" else "%H:%M")
    below <- ifelse(c(TRUE, date[-1] != date[-length(date)]), date, "")
    offset <- coverage_clock(at, zone, "%z")
    if (length(unique(offset)) > 1L && span < 43200) {
      change <- c(TRUE, offset[-1] != offset[-length(offset)])
      duplicate <- duplicated(paste(date, labels)) | duplicated(paste(date, labels), fromLast = TRUE)
      show <- change | duplicate
      below[show] <- coverage_offset_text(offset[show])
    }
  }
  list(at = at, labels = labels, below = below, midnight = midnight, step = step)
}

coverage_plot <- function(v, dark, width, selected = integer(), axis = annotation_axis(v)) {
  data <- v$shown
  data$value <- axis$y
  data$observed <- axis$visible
  values <- data$value[data$observed]
  ink <- if (dark) "#F0F6F4" else "#102A33"
  teal <- if (dark) "#7EDBD7" else "#006672"
  shade <- if (dark) "#92572169" else "#EDA25145"
  border <- if (dark) "#FFC36B" else "#9C4B13"
  axis_colour <- if (dark) "#B1C2C5" else "#506772"
  narrow <- width < 610
  clock <- coverage_time_axis(v$xlim, v$zone, width)
  right <- if (any(startsWith(clock$below, "UTC"))) 2.35 else 1.6
  old <- graphics::par(mar = c(3.6, if (narrow) 3.2 else 4.5, 1, right), bg = "transparent",
    fg = ink, col.axis = ink, col.lab = ink, cex.axis = .86)
  on.exit(graphics::par(old))
  y <- axis$limits
  graphics::plot.new()
  graphics::plot.window(xlim = v$xlim, ylim = y, xaxs = "i")
  limits <- graphics::par("usr")
  event <- v$event
  if (event$kind == "day" && !is.null(v$bands)) {
    draw_coverage_bands(v$bands, limits, width, dark)
  } else graphics::rect(event$from, limits[3], event$to, limits[4], col = shade, border = NA)
  if (length(clock$midnight)) {
    graphics::abline(v = clock$midnight, col = axis_colour, lwd = 1.65)
  }
  if (event$kind != "day") graphics::abline(v = c(event$from, event$to), col = border, lty = 2)
  if (!length(values)) {
    graphics::text(mean(v$xlim), mean(y), if (narrow) "No visible values" else "No visible values in this window", col = ink)
  } else {
    ticks <- axis$at
    graphics::abline(h = ticks, col = grDevices::adjustcolor(axis_colour, alpha.f = .18))
    graphics::axis(2, at = ticks, labels = axis$labels,
      las = 1, lwd = 0, lwd.ticks = 1, col = axis_colour, cex.axis = if (narrow) .69 else .83)
    # A line requires two usable adjacent observations in the same file at
    # the nominal cadence. Isolated observations and zeros remain visible.
    n <- nrow(data)
    if (is.finite(v$epoch) && n > 1L) {
      connected <- which(data$observed[-n] & data$observed[-1L] &
        (!isTRUE(v$split_files) | data$file[-n] == data$file[-1L]) &
        abs(diff(data$time) - v$epoch) <= max(1e-6, v$epoch * 1e-7))
      graphics::segments(data$time[connected], data$value[connected],
        data$time[connected + 1L], data$value[connected + 1L], col = teal, lwd = 1.1)
    }
    graphics::points(data$time[data$observed], values, pch = 16, col = teal, cex = if (n < 500) .65 else .3)
  }
  if (length(selected)) {
    colour <- if (dark) "#DFB4FF" else "#7C3898"
    graphics::rug(data$time[selected], side = 3, ticksize = .055, lwd = 2, col = colour)
    graphics::points(data$time[selected], data$value[selected], pch = 16, col = colour,
      cex = if (length(selected) > 250L) .5 else 1)
  }
  graphics::axis(1, at = clock$at, labels = FALSE, col = axis_colour, tcl = -.32)
  graphics::mtext(clock$labels, side = 1, at = clock$at, line = .55,
    col = ink, cex = if (narrow) .74 else .88)
  graphics::mtext(clock$below, side = 1, at = clock$at, line = 1.68,
    col = axis_colour, cex = if (narrow) .68 else .79, font = 2)
  invisible(graphics::par("plt")[1:2])
}

coverage_visit_ui <- function() {
  tags$main(class = "llw-main-shell cov-visit",
    tags$div(class = "cov-navigation",
      actionButton("coverage_back", "Back to coverage", icon = icon("arrow-left"), class = "btn-primary"),
      uiOutput("ann_entry"),
      actionButton("coverage_exit", "Show my Visualize workspace", class = "btn-outline-secondary")),
    uiOutput("coverage_heading"),
    uiOutput("ann_navigation"),
    # The brush is a transient gesture. Only the resolved rows should remain
    # highlighted when the image changes, including after edits and Cancel.
    plotOutput("coverage_plot", height = "275px", click = "ann_point",
      brush = brushOpts("ann_brush", direction = "x", delayType = "debounce", delay = 140,
        fill = "#9255AC", stroke = "#7C3898", resetOnNew = TRUE)),
    tags$div(class = "ann-track-panel",
      uiOutput("ann_tracks"),
      tags$label(class = "ann-expand",
        tags$input(type = "checkbox", id = "ann_all_tracks", `aria-controls` = "ann_tracks"),
        tags$span("Show all ", textOutput("ann_count", inline = TRUE), " columns"))),
    uiOutput("ann_editor"),
    conditionalPanel("output.annotating !== 'yes'", uiOutput("coverage_evidence")))
}

coverage_visit_heading <- function(v, axis = annotation_axis(v)) {
  tags$div(tags$p(class = "llw-eyebrow", paste(v$name, "\u00b7", paste0("r", v$revision),
      "\u00b7", v$id, "\u00b7", format(v$date, "%d %b %Y"), "\u00b7", v$zone)),
    tags$h1(if (is.null(v$span)) coverage_event_title(v$event$kind) else "Time window"),
    tags$p(class = "cov-times", tags$strong(coverage_interval_text(v$event, v$zone)), " \u00b7 ",
      if (is.null(v$span)) coverage_event_note(v$event) else paste(session_number(nrow(v$shown)), "rows in view.")),
    tags$div(class = "cov-head",
      tags$h2(paste(v$variable, "\u00b7", v$unit)),
      tags$span(if (!is.null(v$step)) "Before this step" else "Prepared readings",
        " \u00b7 ", axis$label, " \u00b7 local time")),
    if (!is.null(axis$note)) tags$p(class = "cov-times", axis$note),
    if (!v$limited && !is.null(v$bands)) coverage_band_key(v$bands),
    if (v$limited) tags$p("This interval exceeds the 500,000-row plot limit. Review the edges below or split the dataset.") else
      tags$p(class = "cov-guide", if (!is.null(v$span)) "Selected time window." else
        if (v$event$kind == "day") "Whole selected date." else
        "Amber marks the interval.",
        " Solid vertical lines mark midnight. Traces stop at missing values, changes of time series and irregular intervals."))
}

coverage_evidence <- function(v) {
  edges <- v$edges
  times <- coverage_stamps(edges$time, v$zone)
  tags$section(
    tags$p(class = "cov-tally", tags$strong("Within selection"), " \u00b7 ",
      paste(session_number(v$inside), "rows \u00b7", session_number(v$usable), "usable \u00b7",
        session_number(v$zeros), "measured zeros \u00b7", session_number(v$generated), "added or unverified")),
    tags$h2("Readings at the edges"),
    tags$div(class = "cov-readings", lapply(seq_len(nrow(edges)), function(i) {
      x <- edges[i, ]
      value <- if (x$generated) "Added or unverified" else if (!x$observed) "Missing value" else
        paste(format(x$value, digits = 10), v$unit)
      tags$div(tags$strong(x$position), tags$span(times[i]), tags$span(value),
        tags$span(paste0(v$files[x$file], " \u00b7 prepared row ", session_number(x$row))))
    })),
    tags$p(class = "cov-guide", "Only the coverage interval is open. Your Visualize settings are preserved."))
}

coverage_visit_server <- function(input, output, session, visit, dataset, prepare = NULL,
                                  budget = 1024^3, library_ids = NULL, axis_settings = NULL, open_day = NULL) {
  marked <- annotation_server(input, output, session, visit, dataset, prepare, budget, library_ids, open_day)
  output$coverage_mode <- renderText(if (is.null(visit())) "workspace" else "interval")
  outputOptions(output, "coverage_mode", suspendWhenHidden = FALSE)
  observeEvent(dataset(), {
    x <- visit()
    if (!is.null(x) && !identical(x$key, coverage_record_key(dataset()))) visit(NULL)
  }, ignoreNULL = FALSE, priority = 90)
  observeEvent(input$main_nav, {
    if (!identical(input$main_nav, "visualize")) visit(NULL)
  })
  axis <- reactive({
    v <- req(visit())
    settings <- if (!is.null(axis_settings)) tryCatch(axis_settings(), shiny.silent.error = function(e) NULL)
    if (is.null(settings)) settings <- preparation_axis_settings(dataset())
    annotation_axis(v, settings)
  })
  output$coverage_heading <- renderUI(coverage_visit_heading(req(visit()), axis()))
  output$coverage_evidence <- renderUI(coverage_evidence(req(visit())))
  # Match the actual plot panel, including wider margins for repeated hours.
  panel <- reactiveVal(NULL)
  output$ann_tracks <- renderUI(annotation_tracks_ui(marked$tracks(), req(panel())))
  output$ann_count <- renderText(length(annotation_track_columns(marked$tracks())))
  output$coverage_plot <- renderPlot({
    v <- req(visit())
    req(!v$limited)
    panel(coverage_plot(v, identical(input$color_mode, "dark"),
      session$clientData$output_coverage_plot_width %||% 700, marked$selection(), axis()))
  }, alt = reactive({
    v <- req(visit())
    paste(v$variable, v$id, v$zone, coverage_interval_text(v$event, v$zone), coverage_event_note(v$event),
      coverage_band_alt(v$bands), "See Readings at the edges for values and files.")
  }), bg = "transparent", res = 100, execOnResize = TRUE)
  observeEvent(input$coverage_back, {
    v <- req(visit())
    nav_select("main_nav", "dashboard", session = session)
    coverage_focus(session, v$return_id, TRUE)
  })
  observeEvent(input$coverage_exit, {
    marked$pause()
    visit(NULL)
    coverage_focus(session, "visualize-source", TRUE)
  })
  function(request, return_id) {
    if (is.null(return_id)) return(marked$reopen(request))
    if (!identical(request$key, coverage_record_key(dataset()))) return(invisible(FALSE))
    request$return_id <- return_id
    visit(request)
    nav_select("main_nav", "visualize", session = session)
    coverage_focus(session, "coverage_back", TRUE)
  }
}
