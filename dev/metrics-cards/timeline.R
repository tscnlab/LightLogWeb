# The timeline reads only the results saved by Calculate. Keep pulse
# samples and cluster boundaries distinct even when their counts agree.
pulse_summary <- function(pulse, dates = FALSE) {
  if (!pulse$n) return(tags$span(class = "mv-sub", "No pulse minutes"))
  clock <- function(x) format(x, if (dates) "%d %b %H:%M:%S" else "%H:%M:%S")
  minutes <- function(x) paste(number_label(round(as.numeric(x) / 60, 3)), "min")
  fields <- c(pulse$n, paste(number_label(signif(pulse$mean_level, 5)), "lx"),
    minutes(pulse$mean_duration), minutes(pulse$total_duration),
    clock(pulse$mean_onset), clock(pulse$mean_midpoint), clock(pulse$mean_offset))
  tags$details(class = "mc-related", tags$summary("Pulse summary"),
    lapply(paste(names(pulse_fields), fields, sep = " · "), function(x) tags$span(class = "mv-sub", x)),
    tags$span(class = "mv-sub", "Total uses the rounded mean duration in seconds × count."))
}

# The code below reproduces the saved group, even after a draft edit.
trace_code <- function(row) {
  trace <- row$related[[1]]
  if (!length(trace)) return(NULL)
  x <- row$variable
  range <- format(trace$bounds %||% range(trace$time), "%Y-%m-%d %H:%M:%S")
  pre <- sprintf('library(dplyr)
x <- readRDS("%s") |>
  ungroup() |>
  filter(Id == "%s",
         Datetime >= as.POSIXct("%s", tz = "Europe/Istanbul"),
         Datetime <= as.POSIXct("%s", tz = "Europe/Istanbul"))
', iztech_file, row$person, range[1], range[2])
  call <- switch(row$metric,
    cross = sprintf('count <- LightLogR::frequency_crossing_threshold(x$%s, %s)
above <- x$%s >= %s
i <- which(diff(above) != 0L) + 1L
stopifnot(length(i) == count)
list(count = count, readings = data.frame(
  before = x$Datetime[i - 1L], after = x$Datetime[i],
  from = x$%s[i - 1L], to = x$%s[i],
  direction = ifelse(above[i], "Up", "Down")))', x, row$setting, x, row$setting, x, x),
    pulse = {
      threshold <- if (row$comparison == "between")
        sprintf("c(%s, %s)", row$setting, row$upper) else row$setting
      sprintf('LightLogR::pulses_above_threshold(
  x$%s, x$Datetime, "%s", threshold = %s,
  min.length = "%s min", max.interrupt = "%s min",
  prop.interrupt = %s, epoch = "1 min", return.indices = TRUE)',
        x, if (row$comparison == "below") "below" else "above", threshold,
        row$min_length, row$max_break, row$break_percent / 100)
    },
    episode = {
      condition <- switch(row$comparison,
        above = paste(x, ">=", row$setting), below = paste(x, "<=", row$setting),
        between = paste(x, ">=", row$setting, "&", x, "<", row$upper))
      sprintf('x |>
  group_by(Id) |>
  LightLogR::extract_clusters(%s,
    cluster.duration = "%s min", interruption.duration = %s,
    drop.empty.groups = FALSE)', condition, row$min_length, row$max_break * 60)
    },
    ema = sprintf('x |>
  transmute(Datetime, %s, EMA = LightLogR::exponential_moving_average(
    %s, Datetime, decay = "%s min", epoch = "1 min"))', x, x, row$setting))
  paste0(pre, call)
}

trace_examples <- function(data) {
  data <- data[data$metric %in% trace_metrics & lengths(data$related) > 0, ]
  data <- data[!duplicated(data$instance), ]
  lapply(seq_len(nrow(data)), function(i) {
    row <- data[i, ]
    period <- row$calculation_period %||% row$period
    tags$div(tags$p(paste(row$instance, row$label, "·", row$person, "·", period)),
      tags$pre(tabindex = "0", tags$code(trace_code(row))))
  })
}

series_status <- function(data) {
  lapply(unique(data$instance), function(id) {
    rows <- data[data$instance == id, ]
    ok <- lengths(rows$related) > 0
    tags$section(class = "mt-series",
      result_heading(rows[1, ]), tags$p(paste(measurement_name(rows$variable[1]), "·", rows$grouping[1])),
      tags$div(class = "mt-open-row",
        tags$strong(if (nrow(rows) == 1L) {
          if (ok[1]) "Series available" else "Series unavailable"
        } else sprintf("%d of %d groups have a series", sum(ok), nrow(rows))),
        tags$span(class = "action-button", id = paste0("to_timeline_", id),
          tags$a(class = "btn btn-outline-secondary", href = "#answers",
            `aria-label` = paste("Open timeline for", id),
            visualization_icon("graph-up"), "Open timeline"))),
      tags$p(if (any(rows$continuous & ok))
        "Smoothing continues through midnight. View each day alongside daily cards or focus this series for the whole recording."
        else "Compare measured and smoothed light minute by minute."),
      if (any(!ok)) tags$details(tags$summary("Missing series and reasons"),
        lapply(which(!ok), function(i) tags$p(paste(short_person(rows$person[i]), rows$period[i],
          "·", rows$status[i], rows$reason[i], rows$diagnostic[i])))))
  })
}

# Follow saved series even when their corresponding drafts have been removed.
bind_timeline_buttons <- function(input, run, open) {
  handlers <- new.env(parent = emptyenv())
  shiny::observeEvent(run(), {
    cards <- run()$specs
    ids <- cards$instance[cards$metric == "ema"]
    for (id in setdiff(names(handlers), ids)) {
      handlers[[id]]$destroy()
      handlers[[id]] <- NULL
    }
    for (id in setdiff(ids, names(handlers))) local({
      key <- id
      handlers[[key]] <- shiny::observeEvent(input[[paste0("to_timeline_", key)]], {
        if (input[[paste0("to_timeline_", key)]] > 0) open(key)
      }, ignoreInit = TRUE)
    })
  })
}

timeline_sets <- function(rows, focus) {
  rows <- rows[rows$metric %in% trace_metrics & !duplicated(rows$instance), ]
  if (!nrow(rows)) return(list())
  ids <- intersect(focus, rows$instance)
  if (length(ids)) return(list(focus = ids))
  key <- paste(rows$variable, rows$timeline_ref)
  groups <- split(rows$instance, factor(key, levels = unique(key)))
  sets <- list()
  for (group in groups) for (part in split(group, ceiling(seq_along(group) / 3))) sets[[part[1]]] <- part
  sets
}

# Slice the original values and indices only. Keep both original endpoints
# of a midnight episode and the earlier reading of a midnight crossing.
trace_day <- function(trace, indices) {
  if (!length(indices)) return(NULL)
  trace$bounds <- range(trace$time)
  trace$time <- trace$time[indices]
  trace$measured <- trace$measured[indices]
  if (!is.null(trace$series)) trace$series <- trace$series[indices]
  if (!is.null(trace$indices)) trace$indices <- which(indices %in% trace$indices)
  if (!is.null(trace$intervals)) {
    intervals <- trace$intervals
    limits <- range(trace$time) + c(-30, 30)
    trace$intervals <- intervals[intervals$end > limits[1] & intervals$start < limits[2], ]
  }
  if (!is.null(trace$crossings))
    trace$crossings <- trace$crossings[trace$crossings$after %in% trace$time, ]
  trace
}

# Make date selectors from the saved calendar, including unavailable days.
# These rows only feed Timeline. Table and Scatterplot keep the original
# results and their calculation groups.
timeline_days <- function(rows, coverage, minimum) {
  split_day <- rows$continuous & rows$days > 1L & rows$n_people == 1L
  if (!any(split_day)) return(rows)
  rows$calculation_period <- rows$period
  dplyr::bind_rows(lapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    if (!split_day[i]) return(row)
    calendar <- coverage[[row$variable]]
    keys <- paste(calendar$Id, calendar$date, sep = "/")
    group <- strsplit(row$group_key, "|", fixed = TRUE)[[1]]
    dates <- calendar[match(group, keys), ]
    trace <- row$related[[1]]
    by_date <- if (length(trace))
      split(seq_along(trace$time), as.character(as.Date(trace$time, tz = "Europe/Istanbul")))
    day <- row[rep(1L, nrow(dates)), ]
    day$group_key <- group
    day$period <- format(dates$date, "%d %b %Y")
    day$days <- 1L
    day$recorded <- if (is.na(row$recorded)) NA_real_ else dates$measured
    day$included <- as.integer(dates$pass)
    day$partial_input <- day$recorded < 1440L
    day$related <- lapply(as.character(dates$date), function(date) trace_day(trace, by_date[[date]]))
    ok <- lengths(day$related) > 0
    day$status[ok] <- ifelse(day$partial_input[ok], "Observed only", "Complete")
    day$reason[ok & row$status == "Fewer complete days"] <- ""
    day$value <- NA_real_
    if (row$metric == "cross") day$value[ok] <- vapply(day$related[ok], function(x) nrow(x$crossings), 0L)
    if (row$metric == "episode") day$value[ok] <- vapply(day$related[ok], function(x) nrow(x$intervals), 0L)
    excluded <- !dates$pass & !dates$invalid & !is.na(day$recorded) & row$status != "Failed"
    day$status[excluded] <- "Excluded"
    day$reason[excluded] <- paste0("Below the ", minimum, "% daily minimum.")
    day
  }))
}

# These are runs of adjacent *returned* indices. They are never used
# to recalculate the package's pulse count, duration or mean times.
trace_spans <- function(trace) {
  if (!is.null(trace$crossings)) {
    x <- trace$crossings
    return(data.frame(start = x$after, end = x$after, direction = x$direction))
  }
  if (!is.null(trace$intervals)) {
    x <- trace$intervals
    return(data.frame(start = x$start, end = x$end, minutes = as.numeric(x$duration) / 60))
  }
  index <- trace$indices
  if (!length(index)) return(NULL)
  first <- index[c(TRUE, diff(index) != 1L)]
  last <- index[c(diff(index) != 1L, TRUE)]
  data.frame(start = trace$time[first], end = trace$time[last], minutes = last - first + 1L)
}

timeline_model <- function(rows) {
  observed <- which(lengths(rows$related) > 0)
  if (!length(observed)) return(list(rows = rows, samples = NULL, spans = list()))
  first <- rows$related[[observed[1]]]
  samples <- data.frame(time = first$time, measured = first$measured)
  spans <- list()
  for (i in observed) {
    trace <- rows$related[[i]]
    id <- rows$instance[i]
    stopifnot(identical(first$recording, trace$recording),
              identical(samples$time, trace$time), identical(samples$measured, trace$measured))
    if (rows$metric[i] == "ema") samples[[id]] <- trace$series else {
      spans[id] <- list(trace_spans(trace))
    }
  }
  list(rows = rows, samples = samples, spans = spans)
}

trace_period <- function(view, zoom) {
  time <- as.numeric(view$samples$time)
  limits <- range(time) + c(-30, 30)
  if (zoom == "events") {
    bounds <- unlist(lapply(view$spans, function(x) as.numeric(c(x$start, x$end))))
    if (length(bounds)) return(c(max(limits[1], min(bounds) - 600), min(limits[2], max(bounds) + 600)))
  }
  if (zoom == "hour") {
    from <- as.numeric(as.POSIXct(view$hour, tz = "Europe/Istanbul", format = "%Y-%m-%d %H"))
    return(from + c(-30, 3570))
  }
  limits
}

trace_colour <- function(rows, dark = FALSE) {
  category <- vapply(seq_len(nrow(rows)), function(i)
    card_identity(rows$metric[i], rows$field[i])$category, "")
  colour <- unname(card_colours[category])
  if (!dark || !length(colour)) return(colour)
  # Match the card ink in cards.css (37% family, 63% white, sRGB).
  grDevices::rgb(t(round(.37 * grDevices::col2rgb(colour) + .63 * 255)), maxColorValue = 255)
}

# The same mapping drives the legend and the plot, including when Focus
# reorders the cards. Event strips have their own card labels on the axis.
trace_lines <- function(view, dark) {
  ids <- setdiff(names(view$samples), c("time", "measured"))
  rows <- match(ids, view$rows$instance)
  style <- order(order(as.integer(sub("^M", "", ids))))
  data.frame(id = ids, colour = trace_colour(view$rows[rows, ], dark),
    stroke = c("solid", "dashed", "dotted")[style])
}

trace_legend <- function(view, dark) {
  lines <- trace_lines(view, dark)
  crossings <- view$rows[view$rows$metric == "cross" & lengths(view$rows$related) > 0L, ]
  tags$div(class = "mt-legend",
    tags$span(class = "mt-raw", "Measured (lx)"),
    lapply(seq_len(nrow(lines)), function(i) {
      tags$span(class = "mt-line", style = paste0("--trace:", lines$colour[i],
        ";--stroke:", lines$stroke[i]), lines$id[i])
    }),
    if (nrow(crossings))
      tags$span(tags$strong(style = paste0("color:", trace_colour(crossings[1, ], dark)),
        paste(crossings$instance, collapse = ", "), " ▲ Up · ▼ Down"), " at the first reading on the new side"))
}

# Look up the selected minute. A missing minute is a new selection too.
trace_readout <- function(samples, position, spans = list()) {
  if (!length(position) || !is.finite(position))
    return("Select a time on the plot or inspect an hour below.")
  requested <- as.POSIXct(floor((position + 30) / 60) * 60, origin = "1970-01-01",
    tz = "Europe/Istanbul")
  label <- format(requested, "%d %b %H:%M")
  i <- match(requested, samples$time)
  if (is.na(i)) {
    first <- samples$time[1]
    last <- tail(samples$time, 1)
    reason <- if (requested < first) paste("Recording starts at", format(first, "%H:%M"))
      else if (requested > last) paste("Last reading at", format(last, "%H:%M"))
      else "This minute is missing"
    return(paste0(label, " · No reading. ", reason, "."))
  }
  values <- vapply(samples[i, -1, drop = FALSE], function(y) number_label(signif(y, 4)), "")
  parts <- paste(names(values), values, "lx")
  for (id in names(spans)) {
    events <- spans[[id]]
    if (is.null(events$direction)) next
    change <- match(requested, events$start)
    if (!is.na(change)) parts <- c(parts, paste(id, events$direction[change]))
  }
  paste(c(label, parts), collapse = " · ")
}

trace_range_label <- function(view, zoom) {
  if (zoom == "hour") {
    from <- as.POSIXct(view$hour, tz = "Europe/Istanbul", format = "%Y-%m-%d %H")
    hour <- format(from, if (view$rows$days[1] > 1L) "%d %b %H:%M" else "%H:%M")
    end <- if (format(from, "%H") == "23") "24:00" else format(from + 3600, "%H:%M")
    first <- view$samples$time[1]
    last <- tail(view$samples$time, 1)
    return(paste0(hour, "–", end,
      if (first > from) paste(" · First reading", format(first, "%H:%M")),
      if (last < from + 3540) paste(" · Last reading", format(last, "%H:%M"))))
  }
  if (zoom == "recording") return("Whole recording")
  if (zoom != "events") return(if (view$rows$days[1] == 1L) "Recorded minutes" else "Whole period")
  if (any(vapply(view$spans, NROW, integer(1)) > 0)) "Event window" else "No events · Whole period"
}

# Draw every observation. The time axis is shared with the event strips.
# Day boundaries on this fixture have a fixed UTC offset.
timeline_plot <- function(view, zoom, log_scale, dark, width) {
  x <- view$samples
  zone <- "Europe/Istanbul"
  limits <- trace_period(view, zoom)
  time <- as.numeric(x$time)
  shown <- time >= limits[1] & time <= limits[2]
  ink <- if (dark) "#ecf4f3" else "#163741"
  grid <- if (dark) "#415558" else "#d7e3e3"
  raw <- if (dark) "#b1c6cb" else "#607f89"
  scale <- if (log_scale) log1p else identity
  peak <- max(1, unlist(x[shown, -1, drop = FALSE]))
  ticks <- if (log_scale) c(0, 1, 10^(1:7)) else pretty(c(0, peak), 4)
  ticks <- ticks[ticks >= 0 & ticks <= peak]
  if (length(ticks) > 5) ticks <- ticks[ticks != 1]
  top <- scale(peak) * 1.05
  duration <- diff(limits)
  step <- if (duration <= 1800) 300 else if (duration <= 3600) 900 else if (duration <= 6 * 3600) 3600 else
    if (duration <= 86400) 4 * 3600 else 86400
  if (width < 400 && duration > step * 4) step <- step * 2
  midnight <- as.numeric(lubridate::floor_date(x$time[1], "day"))
  at <- seq(midnight, limits[2] + 30, by = step)
  at <- at[at >= limits[1]]
  labels <- format(as.POSIXct(at, origin = "1970-01-01", tz = zone),
                   if (duration > 86400) "%d %b" else "%H:%M")
  if (duration <= 86400 && length(at) > 1L && tail(labels, 1) == "00:00") labels[length(at)] <- "24:00"
  at <- pmin(at, limits[2])
  lane <- -.16 * seq_along(view$spans) * top
  graphics::par(mar = c(2.2, 3.6, .6, 1.45), mgp = c(1, .35, 0), las = 1,
                xaxs = "i", yaxs = "i", cex = .9, fg = ink, col.axis = ink)
  graphics::plot(limits, c(min(0, lane - .09 * top), top), type = "n", axes = FALSE, xlab = "", ylab = "")
  graphics::abline(v = at, h = scale(ticks), col = grid)
  graphics::axis(1, at, labels, tick = FALSE, cex.axis = .88)
  graphics::axis(2, scale(ticks), format(ticks, scientific = FALSE, trim = TRUE), tick = FALSE, cex.axis = .87)
  graphics::lines(time, scale(x$measured), col = raw, lwd = 1.15)
  lines <- trace_lines(view, dark)
  for (j in seq_len(nrow(lines))) {
    graphics::lines(time, scale(x[[lines$id[j]]]), col = lines$colour[j],
      lty = lines$stroke[j], lwd = 2.4)
  }
  colours <- trace_colour(view$rows, dark)
  for (i in seq_len(nrow(view$rows))) {
    id <- view$rows$instance[i]
    colour <- colours[i]
    if (!id %in% names(view$spans)) next
    y <- lane[match(id, names(view$spans))]
    graphics::axis(2, y, id, col.axis = colour, tick = FALSE, font.axis = 2)
    graphics::segments(limits[1], y, limits[2], y, col = grid, lwd = 6, lend = 1)
    events <- view$spans[[id]]
    if (!NROW(events)) next
    if (view$rows$metric[i] == "cross") {
      up <- events$direction == "Up"
      graphics::points(as.numeric(events$start), y + ifelse(up, .022, -.022) * top,
        pch = ifelse(up, 24L, 25L), col = colour, bg = colour, cex = .94)
      next
    }
    # Draw pulse sample cells with the same width as the source epoch.
    padding <- if (view$rows$metric[i] == "pulse") 30 else 0
    left <- as.numeric(events$start) - padding
    right <- as.numeric(events$end) + padding
    graphics::segments(left, y, right, y, col = colour, lwd = 7, lend = 1)
    graphics::segments((left + right) / 2, y - .038 * top, (left + right) / 2, y + .038 * top, col = colour)
  }
}
trace_table <- function(columns, title) {
  tags$div(class = "mt-scroll", tabindex = "0", role = "region", `aria-label` = title,
    tags$table(tags$caption(class = "visually-hidden", title),
      tags$thead(tags$tr(lapply(names(columns), function(label) tags$th(scope = "col", label)))),
      tags$tbody(lapply(seq_along(columns[[1]]), function(i)
        tags$tr(lapply(columns, function(col) tags$td(col[[i]])))))))
}

trace_head <- function(view, linked) {
  data <- view$rows
  data$linked <- data$instance %in% linked
  tags$div(class = "mt-key",
    lapply(seq_len(nrow(data)), function(i) {
      row <- data[i, ]
      trace <- row$related[[1]]
      day <- length(trace$bounds) > 0L
      value <- if (!length(trace)) row$status else if (row$metric == "ema")
        paste(number_label(length(trace$series)), "readings") else if (day && row$metric == "pulse")
        paste(length(trace$indices), "min in pulses") else result_label(row)
      tags$div(class = "mt-summary",
        tags$div(result_heading(row), tags$strong(value)),
        if (row$metric == "pulse" && length(trace) && !day)
          tags$span(class = "mv-sub", paste(length(trace$indices), "min included")),
        if (row$metric == "episode" && length(trace)) {
          limits <- range(as.numeric(trace$time)) + c(-30, 30)
          seconds <- pmin(as.numeric(trace$intervals$end), limits[2]) -
            pmax(as.numeric(trace$intervals$start), limits[1])
          tags$span(class = "mv-sub", paste(sum(seconds) / 60, if (day) "min on this day" else "min in episodes"))
        },
        if (nzchar(row$reason)) tags$p(class = "mv-warning", row$reason),
        if (nzchar(row$diagnostic)) tags$details(tags$summary("LightLogR message"), tags$p(row$diagnostic)))
    }))
}

interval_detail <- function(view) {
  rows <- view$rows
  lapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    trace <- row$related[[1]]
    if (row$metric == "ema" || !length(trace)) return(NULL)
    day <- length(trace$bounds) > 0L
    if (row$metric == "cross") {
      events <- trace$crossings
      # Each observation travels with its own time and unit, even when
      # the two readings need to stack on a narrow phone.
      readings <- function(time, level) {
        clock <- format(time, "%d %b %H:%M")
        stamp <- format(time, "%Y-%m-%dT%H:%M")
        lapply(seq_along(time), function(j)
          tags$span(class = "mt-observation",
            tags$time(datetime = stamp[j], clock[j]), tags$span(paste(number_label(signif(level[j], 6)), "lx"))))
      }
      return(tags$details(class = "mt-events",
        tags$summary(row$instance, " · Threshold crossings",
          tags$span(class = "mt-scope", if (day) " · Selected day" else " · Whole period")),
        tags$p("LightLogR returns the count. Each marker shows the second of two consecutive readings on opposite sides of the threshold. A reading at the threshold counts as above."),
        if (nrow(events)) trace_table(list(Direction = events$direction,
          Before = readings(events$before, events$from), After = readings(events$after, events$to)),
          paste(row$instance, "·", row$label))
        else tags$p("No crossings in the observed minutes.")))
    }
    pulses <- row$metric == "pulse"
    spans <- view$spans[[row$instance]]
    # A midnight sample can start half an epoch on the previous date.
    # Keep both endpoints explicit on that row, even in a daily result.
    if (NROW(spans)) {
      dates <- row$days > 1L | format(spans$start, "%Y-%m-%d") != format(spans$end, "%Y-%m-%d")
      clock <- function(x) ifelse(dates, format(x, "%d %b %H:%M:%S"), format(x, "%H:%M:%S"))
    }
    tags$details(class = "mt-events",
      tags$summary(row$instance, " · ", if (pulses) "Pulse minutes" else "Episode boundaries",
                   tags$span(class = "mt-scope", if (day) " · Selected day" else " · Whole period")),
      if (day && !pulses) tags$p("Episodes touching this day are shown with their full duration. An overnight episode appears on both days and counts once in the recording."),
      tags$p(if (pulses) "First and last included readings in each run of pulse minutes. Accepted breaks count."
        else "Each reading covers 30 seconds before and after its timestamp. Accepted breaks count."),
      if (NROW(spans)) trace_table(
        stats::setNames(list(clock(spans$start), clock(spans$end), spans$minutes),
          if (pulses) c("First reading", "Last reading", "Minutes") else c("Start", "End", "Minutes")),
        paste(row$instance, "·", row$label))
      else tags$p("No matching intervals in the observed minutes."),
      if (pulses && trace$pulse$n && !day) pulse_summary(trace$pulse, row$days > 1L),
      if (day && pulses) tags$p("Table shows the pulse summary for the whole recording."))
  })
}

trace_minute_table <- function(view) {
  samples <- view$samples
  hours <- format(samples$time, "%Y-%m-%d %H")
  x <- samples[hours == view$hour, ]
  entries <- list(Time = format(x$time, "%H:%M"), "Measured (lx)" = number_label(signif(x$measured, 6)))
  rows <- view$rows
  for (i in seq_len(nrow(rows))) {
    id <- rows$instance[i]
    trace <- rows$related[[i]]
    if (!length(trace)) next
    if (id %in% names(x)) entries[[paste(id, "(lx)")]] <- number_label(signif(x[[id]], 6))
    else if (rows$metric[i] == "cross") {
      events <- trace$crossings
      change <- match(x$time, events$after)
      entries[[id]] <- ifelse(is.na(change), "·", events$direction[change])
    } else {
      included <- if (rows$metric[i] == "pulse") x$time %in% trace$time[trace$indices] else {
        spans <- trace$intervals
        findInterval(as.numeric(x$time), as.numeric(spans$start)) >
          findInterval(as.numeric(x$time), as.numeric(spans$end))
      }
      entries[[id]] <- ifelse(included, "Yes", "No")
    }
  }
  trace_table(entries, paste("Minute values for", view$hour))
}

timeline_ranges <- c("Full period" = "full", "Zoom to events" = "events", "Selected hour" = "hour")

# Index the recorded hours once per saved set. A daily result and the
# adjacent day can be neighbours without sharing calculation history.
timeline_hours <- function(rows) {
  rows <- rows[lengths(rows$related) > 0, ]
  rows <- rows[!duplicated(rows$group_key), ]
  if (!nrow(rows)) return(data.frame())
  index <- dplyr::bind_rows(lapply(seq_len(nrow(rows)), function(i) {
    trace <- rows$related[[i]]
    time <- trace$time
    first <- c(1L, which(diff(floor(as.numeric(time) / 3600)) != 0) + 1L)
    last <- c(first[-1] - 1L, length(time))
    label <- if (rows$days[i] > 1L) "%d %b · %H:00" else "%H:00"
    data.frame(period = rows$group_key[i], person = rows$person[i],
      recording = as.character(trace$recording), group = rows$timeline_ref[i],
      daily = rows$grouping[i] == "Participant + Local date" || length(trace$bounds) > 0L,
      first = as.numeric(time[first]), last = as.numeric(time[last]),
      stamp = format(time[first], "%Y-%m-%d %H"), label = format(time[first], label))
  }))
  index[order(index$person, index$first), ]
}

adjacent_hour <- function(index, i, step) {
  j <- i + step
  if (is.na(i) || j < 1L || j > nrow(index)) return(NA_integer_)
  same <- index$person[i] == index$person[j] && index$recording[i] == index$recording[j] &&
    index$group[i] == index$group[j] &&
    (index$period[i] == index$period[j] || (index$daily[i] && index$daily[j]))
  if (!isTRUE(same) || index$first[max(i,j)] - index$last[min(i,j)] != 60) return(NA_integer_)
  j
}

timeline_ui <- function(id) {
  ns <- shiny::NS(id)
  arrow <- function(id, label, icon) {
    shiny::actionButton(ns(id), NULL, icon = visualization_icon(icon), disabled = TRUE,
      class = "btn-outline-secondary", title = label, `aria-label` = label)
  }
  tags$section(class = "mt-work", `aria-label` = "Saved timelines",
    shiny::conditionalPanel("output.many === 'yes'", ns = ns,
      card_select(ns("set"), "Timeline cards", character())),
    tags$div(class = "mt-select",
      card_select(ns("period"), "Person and period", character()),
      card_select(ns("range"), "View", timeline_ranges)),
    shiny::uiOutput(ns("info"), role = "status"),
    shiny::uiOutput(ns("head")),
    shiny::conditionalPanel("output.available === 'yes'", ns = ns,
      tags$div(class = "mt-options",
        shiny::uiOutput(ns("window")),
        shiny::checkboxInput(ns("log"), "Log scale (lux + 1)", TRUE, width = "auto")),
      shiny::uiOutput(ns("legend")),
      shiny::plotOutput(ns("plot"), height = NULL, click = ns("point")),
      shiny::uiOutput(ns("reading"), role = "status"),
      tags$nav(class = "mt-hour", `aria-label` = "Hour navigation",
        tags$label(`for` = ns("hour-selectized"), "Inspect hour"),
        tags$div(class = "mt-stepper",
          arrow("previous_hour", "Previous hour", "chevron-left"),
          shiny::selectizeInput(ns("hour"), NULL, character(), width = "100%"),
          arrow("next_hour", "Next hour", "chevron-right"))),
      shiny::uiOutput(ns("intervals")),
      tags$details(tags$summary("Minute values and interval membership"),
        tags$p("Yes marks an included minute, including any accepted break. Up and Down mark threshold crossings. The selected hour controls this table."),
        shiny::uiOutput(ns("minutes")))),
    shiny::uiOutput(ns("code")))
}

timeline_server <- function(id, run, filter, focus, linked, dark, mode) {
  stopifnot(all(vapply(list(run, filter, focus, linked, dark, mode), shiny::is.reactive, logical(1))))
  shiny::moduleServer(id, function(input, output, session) {
    sets <- shiny::reactive({
      shiny::req(run(), mode() == "timeline")
      timeline_sets(run()$results, focus())
    })
    output$many <- shiny::renderText(if (length(sets()) > 1L) "yes" else "no")
    shiny::outputOptions(output, "many", suspendWhenHidden = FALSE)
    choose <- function(key, options, fallback = options[1]) {
      if (length(key) && key %in% options) key else unname(fallback)
    }
    # Sending unchanged choices can overwrite a newer browser selection
    # while the user is changing the date and zoom in quick succession.
    sent <- shiny::reactiveValues(range = timeline_ranges)
    update_choices <- function(id, choices, selected, sync = FALSE) {
      if (!identical(sent[[id]], choices)) {
        sent[[id]] <- choices
        shiny::updateSelectInput(session, id, choices = choices, selected = selected)
      } else if (sync && !identical(input[[id]], selected)) {
        shiny::updateSelectInput(session, id, selected = selected)
      }
    }
    preferred <- shiny::reactiveVal(NULL)
    open_card <- function(id) {
      groups <- timeline_sets(run()$results, focus())
      target <- which(vapply(groups, function(ids) id %in% ids, logical(1)))
      if (length(target)) preferred(names(groups)[target[1]])
    }
    shiny::observeEvent(input$set, {
      if (input$set %in% names(sets())) preferred(input$set)
    })
    # Keep a changed trace visible if it moved to another set.
    shiny::observeEvent(run(), {
      changed <- run()$calculated
      if (mode() == "timeline" && length(changed) == 1L) open_card(changed)
    }, priority = 4)
    current_set <- shiny::reactive(choose(preferred(), names(sets())))
    shiny::observeEvent(list(sets(), current_set()), {
      titles <- vapply(sets(), function(ids) paste(ids, collapse = " · "), "")
      update_choices("set", stats::setNames(names(sets()), titles), current_set(), sync = TRUE)
    })
    saved <- shiny::reactive({
      shiny::req(length(sets()))
      ids <- sets()[[current_set()]]
      rows <- run()$results
      rows <- rows[order(match(rows$instance, ids), na.last = NA), ]
      if (filter() != "all") rows <- rows[rows$person == filter() | rows$pooled, ]
      rows
    })
    days <- shiny::reactive(timeline_days(saved(), run()$coverage, run()$minimum))
    ranges <- shiny::reactive({
      rows <- saved()
      options <- timeline_ranges
      if (all(rows$n_people == 1L)) names(options)[1] <- "Selected day"
      if (all(rows$metric == "ema")) options <- options[options != "events"]
      if (all(rows$continuous & rows$n_people == 1L) && any(rows$days > 1L))
        options <- c(options, "Whole recording" = "recording")
      options
    })
    zoom <- shiny::reactive(choose(input$range, ranges()))
    data <- shiny::reactive({
      if (identical(zoom(), "recording")) saved() else days()
    })
    periods <- shiny::reactive({
      rows <- data()
      first <- rows[!duplicated(rows$group_key), ]
      stats::setNames(first$group_key, paste(short_person(first$person), first$period, sep = " · "))
    })
    index <- shiny::reactive(timeline_hours(data()))
    # A single cursor keeps both selectors, the plot and the minute table
    # on the same recorded hour when a step also changes the date.
    cursor <- shiny::reactiveVal(NULL)
    move_to <- function(period, stamp = NULL) {
      hours <- index()
      available <- which(hours$period == period)
      person <- data()$person[match(period, data()$group_key)]
      # An exclusion has no current hour. Remember the last usable one
      # separately so returning to the recording can restore the view.
      previous <- cursor()$usable
      selected <- NULL
      if (length(available)) {
        recording <- hours$recording[available[1]]
        if (is.null(stamp) && identical(previous$person, person) &&
            identical(previous$recording, recording)) stamp <- previous$stamp
        times <- hours$stamp[available]
        clock <- substr(times, 12, 13)
        i <- match(stamp %||% "", times)
        if (is.na(i) && length(stamp)) i <- match(substr(stamp, 12, 13), clock)
        if (is.na(i)) i <- match("11", clock, nomatch = 1L)
        selected <- times[i]
        previous <- list(person = person, recording = recording, stamp = selected)
      }
      cursor(list(period = unname(period), person = person, stamp = selected, usable = previous))
    }
    shiny::observeEvent(data(), {
      previous <- cursor()
      first <- choose("IZTECH_S002/2025-01-08", periods())
      target <- choose(previous$period, periods(), first)
      if (length(previous$stamp) && !previous$period %in% periods()) {
        hours <- index()
        match_time <- which(hours$person == previous$person & hours$stamp == previous$stamp)
        if (length(match_time)) target <- hours$period[match_time[1]]
      }
      move_to(target, previous$stamp)
      update_choices("range", ranges(), zoom())
    }, priority = 3)
    shiny::observeEvent(input$period, {
      if (input$period %in% periods() && !identical(input$period, cursor()$period))
        move_to(input$period, cursor()$stamp)
    }, priority = 2)
    shiny::observeEvent(input$hour, {
      hours <- index()
      i <- which(hours$period == cursor()$period & hours$label == input$hour)
      if (length(i)) move_to(hours$period[i], hours$stamp[i])
    })
    position <- shiny::reactive({
      hours <- index()
      which(hours$period == cursor()$period & hours$stamp == cursor()$stamp)[1L]
    })
    step <- function(delta) {
      hours <- index()
      i <- adjacent_hour(hours, position(), delta)
      if (!is.na(i)) move_to(hours$period[i], hours$stamp[i])
    }
    shiny::observeEvent(input$previous_hour, step(-1L))
    shiny::observeEvent(input$next_hour, step(1L))
    shiny::observeEvent(list(cursor(), index()), {
      update_choices("period", periods(), cursor()$period, sync = TRUE)
      hours <- index()
      i <- position()
      if (!is.na(i)) update_choices("hour", hours$label[hours$period == cursor()$period],
        hours$label[i], sync = TRUE)
      shiny::updateActionButton(session, "previous_hour", disabled = is.na(adjacent_hour(hours, i, -1L)))
      shiny::updateActionButton(session, "next_hour", disabled = is.na(adjacent_hour(hours, i, 1L)))
    })
    hour <- shiny::reactive(cursor()$stamp)
    model <- shiny::reactive({
      rows <- data()
      timeline_model(rows[rows$group_key == shiny::req(cursor()$period), ])
    })
    view <- shiny::reactive({
      result <- model()
      result$hour <- hour()
      result
    })
    output$info <- shiny::renderUI({
      x <- model()$rows
      ema <- x$metric == "ema" & lengths(x$related) > 0
      day <- x$days[1] == 1L
      tags$div(class = "mt-info",
        tags$strong(paste(if (day) "Selected day ·" else "Whole period ·", x$period[1])),
        paste(" ·", coverage_label(x[1, ]), "·", paste0(run()$minimum, "% minimum")),
        if (any(x$status == "Observed only")) tags$strong(" · Observed minutes only"),
        if (any(x$pooled)) tags$strong(" · Pooled recording"),
        tags$span(class = "mv-sub", paste(measurement_name(x$variable[1]), "·", run()$zone),
          if (any(ema & x$continuous)) paste(" ·", paste(x$instance[ema & x$continuous], collapse = ", "),
            "smoothing continues through midnight."),
          if (any(ema & !x$continuous)) paste(" ·", paste(x$instance[ema & !x$continuous], collapse = ", "),
            "smoothing restarts from zero at midnight.")),
        if (length(setdiff(focus(), x$instance))) tags$span(class = "mv-sub",
          "Cards without a timeline are available in Table."))
    })
    output$head <- shiny::renderUI(trace_head(model(), linked()))
    output$window <- shiny::renderUI({
      shiny::req(hour())
      tags$strong(trace_range_label(view(), zoom()))
    })
    output$legend <- shiny::renderUI(trace_legend(model(), dark()))
    output$available <- shiny::renderText(if (NROW(model()$samples)) "yes" else "no")
    shiny::outputOptions(output, "available", suspendWhenHidden = FALSE)
    output$plot <- shiny::renderPlot({
      shiny::req(NROW(model()$samples) > 0)
      width <- session$clientData[[paste0("output_", session$ns("plot"), "_width")]] %||% 650
      timeline_plot(view(), zoom(), isTRUE(input$log), dark(), width)
    }, res = 96, bg = "transparent", alt = shiny::reactive({
      x <- model()$rows
      paste("Measured light and saved results for", x$person[1], x$period[1],
        paste(x$instance, x$label, collapse = ", "), "Exact times and readings follow the plot.")
    }))
    picked <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(model(), input$range, hour()), picked(NULL), priority = 1)
    shiny::observeEvent(input$point, picked(input$point$x), ignoreNULL = FALSE)
    output$reading <- shiny::renderUI({
      x <- view()$samples
      if (!NROW(x)) return(NULL)
      tags$p(class = "mt-picked", trace_readout(x, picked(), view()$spans))
    })
    output$intervals <- shiny::renderUI(interval_detail(model()))
    output$minutes <- shiny::renderUI({
      shiny::req(hour())
      trace_minute_table(view())
    })
    output$code <- shiny::renderUI({
      x <- model()$rows
      if (any(lengths(x$related))) tags$details(tags$summary("R for these calculations"),
        tags$p("LightLogR ", run()$version, " · preparation revision ", run()$revision,
          ". Run from the project root on the included minutes.",
          if (any(x$continuous)) " Across-day calculations use the entire eligible recording."), trace_examples(x))
    })
    # Saved rows and plotted samples, plus the selected local hour for detail.
    list(model = model, hour = hour, open_card = open_card)
  })
}
