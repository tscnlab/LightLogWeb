# The timeline reads only the results saved by Calculate. Keep pulse
# samples and cluster boundaries distinct even when their counts agree.
pulse_summary <- function(pulse, dates = FALSE, input_unit = "lx", fold = NULL) {
  if (!pulse$n) return(tags$span(class = "mv-sub", "No pulses"))
  clock <- function(x) format(x, if (dates) "%d %b %H:%M:%S" else "%H:%M:%S")
  fields <- c(pulse$n, paste(number_label(signif(pulse$mean_level, 5)), input_unit),
    trace_duration(as.numeric(pulse$mean_duration)), trace_duration(as.numeric(pulse$total_duration)),
    clock(pulse$mean_onset), clock(pulse$mean_midpoint), clock(pulse$mean_offset))
  tags$details(class = "mc-related", `data-mt-fold` = fold, tags$summary("Pulse summary"),
    lapply(paste(names(pulse_fields), fields, sep = " \u00b7 "), function(x) tags$span(class = "mv-sub", x)),
    tags$span(class = "mv-sub", "Total uses the rounded mean duration in seconds \u00d7 count."))
}

# The code below reproduces the saved group, even after a draft edit.
trace_code <- function(row) {
  trace <- row$related[[1]]
  if (!length(trace)) return(NULL)
  x <- "reading"
  pre <- metric_sample_code(row)
  epoch <- metric_epoch(row)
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
  prop.interrupt = %s, epoch = "%s sec", return.indices = TRUE)',
        x, if (row$comparison == "below") "below" else "above", threshold,
        row$min_length, row$max_break, row$break_percent / 100, epoch)
    },
    episode = {
      condition <- switch(row$comparison,
        above = paste(x, ">=", row$setting), below = paste(x, "<=", row$setting),
        between = paste(x, ">=", row$setting, "&", x, "<", row$upper))
      # Metrics uses text identifiers. Unused factor levels would create
      # empty groups when extract_clusters keeps groups with no episodes.
      sprintf('x |>
  group_by(Id = as.character(Id)) |>
  LightLogR::extract_clusters(%s,
    cluster.duration = "%s min", interruption.duration = %s,
    drop.empty.groups = FALSE)', condition, row$min_length, row$max_break * 60)
    },
    ema = sprintf('x |>
  transmute(Datetime, %s, EMA = LightLogR::exponential_moving_average(
    %s, Datetime, decay = "%s min", epoch = "%s sec"))', x, x, row$setting, epoch))
  paste0(pre, call)
}

trace_examples <- function(data) {
  data <- data[data$metric %in% trace_metrics & lengths(data$related) > 0, ]
  data <- data[!duplicated(data$instance), ]
  lapply(seq_len(nrow(data)), function(i) {
    row <- data[i, ]
    period <- row$calculation_period %||% row$period
    tags$div(tags$p(paste(metric_number(row), row$label, "\u00b7", row$person, "\u00b7", period, "\u00b7", metric_example_sampling(row))),
      tags$pre(tabindex = "0", tags$code(trace_code(row))))
  })
}

series_status <- function(data) {
  lapply(unique(data$instance), function(id) {
    rows <- data[data$instance == id, ]
    ok <- lengths(rows$related) > 0
    tags$section(class = "mt-series",
      result_heading(rows[1, ]), tags$p(paste(rows$measurement[1], "\u00b7", rows$grouping[1])),
      tags$div(class = "mt-open-row",
        tags$strong(if (nrow(rows) == 1L) {
          if (ok[1]) "Series available" else "Series unavailable"
        } else sprintf("%d of %d groups have a series", sum(ok), nrow(rows))),
        tags$span(class = "action-button", id = metrics_ns(paste0("to_timeline_", id)),
          tags$a(class = "btn btn-outline-secondary", href = paste0("#", metrics_ns("answers")),
            `aria-label` = paste("Open timeline for", metric_number(rows)[1]),
            visualization_icon("graph-up"), "Open timeline"))),
      tags$p(if (any(rows$continuous & ok))
        "Smoothing continues through midnight. View each day alongside daily cards or focus this series for the whole recording."
        else "Compare each reading with its smoothed value."),
      if (any(!ok)) tags$details(tags$summary("Missing series and reasons"),
        lapply(which(!ok), function(i) tags$p(paste(short_person(rows$person[i]), rows$period[i],
          "\u00b7", rows$status[i], rows$reason[i], rows$diagnostic[i])))))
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
      base::remove(list = id, envir = handlers)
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
    limits <- range(trace$time) + c(-.5, .5) * trace$epoch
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
  single <- rows$continuous & rows$days == 1L & rows$n_people == 1L
  rows$group_key[single] <- metric_period_key(rows$scope_id[single], rows$date[single])
  split_day <- rows$continuous & rows$days > 1L & rows$n_people == 1L
  if (!any(split_day)) return(rows)
  rows$calculation_period <- rows$period
  dplyr::bind_rows(lapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    if (!split_day[i]) return(row)
    calendar <- coverage[[row$variable]]
    calendar <- calendar[calendar$Id == row$person, ]
    dates <- calendar[match(row$dates[[1]], calendar$date), ]
    trace <- row$related[[1]]
    by_date <- if (length(trace))
      split(seq_along(trace$time), as.character(as.Date(trace$time, tz = row$zone)))
    day <- row[rep(1L, nrow(dates)), ]
    day$date <- dates$date
    day$group_key <- metric_period_key(row$scope_id, dates$date)
    day$period <- format(dates$date, "%d %b %Y")
    day$days <- 1L
    day$recorded <- if (is.na(row$recorded)) NA_real_ else dates$measured * metric_epoch(row) / 60
    day$included <- as.integer(dates$pass)
    day$expected <- dates$expected
    day$partial_input <- dates$measured < dates$expected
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
  data.frame(start = trace$time[first], end = trace$time[last],
    minutes = (last - first + 1L) * trace$epoch / 60)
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
  list(rows = rows, samples = samples, spans = spans, epoch = first$epoch,
    input_unit = rows$input_unit[observed[1]])
}

trace_period <- function(view, zoom) {
  time <- as.numeric(view$samples$time)
  limits <- range(time) + c(-.5, .5) * view$epoch
  if (zoom == "events") {
    bounds <- unlist(lapply(view$spans, function(x) as.numeric(c(x$start, x$end))))
    pad <- max(600, view$epoch)
    if (length(bounds)) return(c(max(limits[1], min(bounds) - pad), min(limits[2], max(bounds) + pad)))
  }
  if (zoom == "hour") {
    from <- as.numeric(as.POSIXct(view$hour, tz = view$rows$zone[1], format = "%Y-%m-%d %H"))
    # Position each timestamp at the centre of its sampling interval.
    # The first reading of the hour may be offset from the wall clock.
    shift <- (time[1] - from) %% view$epoch
    return(from + c(0, 3600) + shift - view$epoch / 2)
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
  data.frame(id = ids, number = metric_number(view$rows)[rows], colour = trace_colour(view$rows[rows, ], dark),
    stroke = c("solid", "dashed", "dotted")[style])
}

trace_legend <- function(view, dark) {
  lines <- trace_lines(view, dark)
  crossings <- view$rows[view$rows$metric == "cross" & lengths(view$rows$related) > 0L, ]
  tags$div(class = "mt-legend",
    tags$span(class = "mt-raw", paste0("Measured (", view$input_unit, ")")),
    lapply(seq_len(nrow(lines)), function(i) {
      tags$span(class = "mt-line", style = paste0("--trace:", lines$colour[i],
        ";--stroke:", lines$stroke[i]), lines$number[i])
    }),
    if (nrow(crossings))
      tags$span(tags$strong(style = paste0("color:", trace_colour(crossings[1, ], dark)),
        paste(metric_number(crossings), collapse = ", "), " \u25b2 Up \u00b7 \u25bc Down"), " at the first reading on the new side"))
}

trace_clock <- function(time, epoch, dates = FALSE) {
  precision <- metric_clock_format(epoch)
  if (precision == "%H:%M" && any(as.numeric(time) %% 60 != 0)) precision <- "%H:%M:%S"
  format(time, paste0(if (dates) "%d %b ", precision))
}

# Round to the recording grid, including its offset from the wall clock.
trace_readout <- function(samples, position, spans = list(), epoch = 60, input_unit = "lx", numbers = NULL) {
  if (!length(position) || !is.finite(position))
    return("Select a time on the plot to see the reading.")
  first <- samples$time[1]
  requested <- first + floor((position - as.numeric(first)) / epoch + .5) * epoch
  label <- trace_clock(requested, epoch, TRUE)
  i <- match(requested, samples$time)
  if (is.na(i) && epoch %% 1 != 0)
    i <- which(abs(as.numeric(samples$time) - as.numeric(requested)) <= metric_time_tolerance(requested))[1]
  if (is.na(i)) {
    last <- utils::tail(samples$time, 1)
    reason <- if (requested < first) paste("Recording starts at", trace_clock(first, epoch))
      else if (requested > last) paste("Last reading at", trace_clock(last, epoch))
      else "This reading is missing"
    return(paste0(label, " \u00b7 No reading. ", reason, "."))
  }
  values <- vapply(samples[i, -1, drop = FALSE], function(y) number_label(signif(y, 4)), "")
  labels <- names(values)
  numbered <- labels %in% names(numbers)
  labels[numbered] <- numbers[labels[numbered]]
  parts <- paste(labels, values, input_unit)
  for (id in names(spans)) {
    events <- spans[[id]]
    if (is.null(events$direction)) next
    change <- match(samples$time[i], events$start)
    if (!is.na(change)) parts <- c(parts, paste(numbers[[id]] %||% id, events$direction[change]))
  }
  paste(c(label, parts), collapse = " \u00b7 ")
}

trace_range_label <- function(view, zoom) {
  if (zoom == "hour") {
    from <- as.POSIXct(view$hour, tz = view$rows$zone[1], format = "%Y-%m-%d %H")
    hour <- format(from, if (view$rows$days[1] > 1L) "%d %b %H:%M" else "%H:%M")
    end <- if (format(from, "%H") == "23") "24:00" else format(from + 3600, "%H:%M")
    first <- view$samples$time[1]
    last <- utils::tail(view$samples$time, 1)
    return(paste0(hour, "\u2013", end,
      if (first > from) paste(" \u00b7 First reading", trace_clock(first, view$epoch)),
      if (last < from + 3600 - view$epoch) paste(" \u00b7 Last reading", trace_clock(last, view$epoch))))
  }
  if (zoom == "recording") return("Whole recording")
  if (zoom != "events") return(if (view$rows$days[1] == 1L) "Selected day" else "Whole period")
  if (any(vapply(view$spans, NROW, integer(1)) > 0)) "Event window" else "No events \u00b7 Whole period"
}

trace_can_log <- function(view) {
  NROW(view$samples) > 0L && all(view$samples$measured >= 0)
}

# Draw every observation. The time axis is shared with the event strips.
timeline_plot <- function(view, zoom, log_scale, dark, width) {
  x <- view$samples
  zone <- view$rows$zone[1]
  limits <- trace_period(view, zoom)
  time <- as.numeric(x$time)
  shown <- trace_reading_indices(view, zoom, limits)
  ink <- if (dark) "#ecf4f3" else "#163741"
  grid <- if (dark) "#415558" else "#d7e3e3"
  raw <- if (dark) "#b1c6cb" else "#607f89"
  log_scale <- log_scale && trace_can_log(view)
  scale <- if (log_scale) log1p else identity
  extent <- range(0, unlist(x[shown, -1, drop = FALSE]))
  if (!diff(extent)) extent[2] <- 1
  ticks <- if (log_scale && extent[2] > 10) c(0, 10^(0:floor(log10(extent[2])))) else pretty(extent, 4)
  ticks <- ticks[ticks >= extent[1] & ticks <= extent[2]]
  bottom <- scale(extent[1]) * 1.05
  top <- scale(extent[2]) * 1.05
  height <- top - bottom
  duration <- diff(limits)
  step <- if (duration <= 1800) 300 else if (duration <= 3600) 900 else if (duration <= 6 * 3600) 3600 else
    if (duration <= 86400) 4 * 3600 else 86400
  if (width < 400 && duration > step * 4) step <- step * 2
  midnight <- as.numeric(lubridate::floor_date(x$time[1], "day"))
  at <- seq(midnight, limits[2], by = step)
  at <- at[at >= limits[1]]
  if (zoom == "hour" && view$epoch >= 900) at <- time[shown]
  labels <- format(as.POSIXct(at, origin = "1970-01-01", tz = zone),
                   if (duration > 86400) "%d %b" else "%H:%M")
  if (zoom == "hour" && view$epoch >= 900) labels <- trace_clock(x$time[shown], view$epoch)
  if (duration <= 86400 && length(at) > 1L && utils::tail(labels, 1) == "00:00") labels[length(at)] <- "24:00"
  lane <- bottom - .16 * seq_along(view$spans) * height
  graphics::par(mar = c(2.2, 3.6, .6, 1.45), mgp = c(1, .35, 0), las = 1,
                xaxs = "i", yaxs = "i", cex = .9, fg = ink, col.axis = ink)
  graphics::plot(limits, c(min(bottom, lane - .09 * height), top), type = "n", axes = FALSE, xlab = "", ylab = "")
  graphics::abline(v = at, h = scale(ticks), col = grid)
  graphics::axis(1, at, labels, tick = FALSE, cex.axis = .88)
  graphics::axis(2, scale(ticks), format(ticks, scientific = FALSE, trim = TRUE), tick = FALSE, cex.axis = .87)
  # A single hourly reading would be invisible in a line-only graph.
  draw <- function(values, colour, weight, stroke = "solid") {
    graphics::lines(time[shown], scale(values[shown]), col = colour, lty = stroke, lwd = weight)
    if (length(shown) <= 24L) graphics::points(time[shown], scale(values[shown]),
      col = colour, pch = 16, cex = 1)
  }
  draw(x$measured, raw, 1.15)
  lines <- trace_lines(view, dark)
  for (j in seq_len(nrow(lines))) {
    draw(x[[lines$id[j]]], lines$colour[j], 2.4, lines$stroke[j])
  }
  colours <- trace_colour(view$rows, dark)
  for (i in seq_len(nrow(view$rows))) {
    id <- view$rows$instance[i]
    colour <- colours[i]
    if (!id %in% names(view$spans)) next
    y <- lane[match(id, names(view$spans))]
    graphics::axis(2, y, metric_number(view$rows)[i], col.axis = colour, tick = FALSE, font.axis = 2)
    graphics::segments(limits[1], y, limits[2], y, col = grid, lwd = 6, lend = 1)
    events <- view$spans[[id]]
    if (!NROW(events)) next
    if (view$rows$metric[i] == "cross") {
      when <- as.numeric(events$start)
      visible <- when >= limits[1] & when <= limits[2]
      if (!any(visible)) next
      up <- events$direction[visible] == "Up"
      graphics::points(when[visible], y + ifelse(up, .022, -.022) * height,
        pch = ifelse(up, 24L, 25L), col = colour, bg = colour, cex = .94)
      next
    }
    # Draw pulse sample cells with the same width as the source epoch.
    padding <- if (view$rows$metric[i] == "pulse") view$epoch / 2 else 0
    left <- as.numeric(events$start) - padding
    right <- as.numeric(events$end) + padding
    visible <- right > limits[1] & left < limits[2]
    if (!any(visible)) next
    left <- left[visible]
    right <- right[visible]
    graphics::segments(left, y, right, y, col = colour, lwd = 7, lend = 1)
    graphics::segments((left + right) / 2, y - .038 * height, (left + right) / 2, y + .038 * height, col = colour)
  }
}
trace_table <- function(columns, title) {
  tags$div(class = "mt-scroll", tabindex = "0", role = "region", `aria-label` = title,
    tags$table(tags$caption(class = "visually-hidden", title),
      tags$thead(tags$tr(lapply(names(columns), function(label) tags$th(scope = "col", label)))),
      tags$tbody(lapply(seq_along(columns[[1]]), function(i)
        tags$tr(lapply(columns, function(col) tags$td(col[[i]])))))))
}

trace_head <- function(view, linked, card_ns) {
  data <- view$rows
  data$linked <- data$instance %in% linked
  tags$div(class = "mt-key",
    lapply(seq_len(nrow(data)), function(i) {
      row <- data[i, ]
      trace <- row$related[[1]]
      day <- length(trace$bounds) > 0L
      value <- if (!length(trace)) row$status else if (row$metric == "ema")
        paste(number_label(length(trace$series)), "readings") else if (day && row$metric == "pulse")
        paste(trace_duration(length(trace$indices) * trace$epoch), "in pulses") else result_label(row)
      tags$div(class = "mt-summary",
        tags$div(result_heading(row, ns = card_ns), tags$strong(value)),
        if (row$metric == "pulse" && length(trace) && !day)
          tags$span(class = "mv-sub", paste(trace_duration(length(trace$indices) * trace$epoch), "included")),
        if (row$metric == "episode" && length(trace)) {
          limits <- range(as.numeric(trace$time)) + c(-.5, .5) * trace$epoch
          seconds <- pmin(as.numeric(trace$intervals$end), limits[2]) -
            pmax(as.numeric(trace$intervals$start), limits[1])
          tags$span(class = "mv-sub", paste(trace_duration(sum(seconds)), if (day) "on this day" else "in episodes"))
        },
        if (nzchar(row$reason)) tags$p(class = "mv-warning", row$reason),
        if (nzchar(row$diagnostic)) tags$details(`data-mt-fold` = paste0("message-", row$instance),
          tags$summary("LightLogR message"), tags$p(row$diagnostic)))
    }))
}

trace_duration <- function(seconds) {
  if (seconds %% 60 == 0) return(paste(number_label(seconds / 60), "min"))
  if (seconds < 60) return(paste(number_label(seconds), "s"))
  paste(number_label(seconds %/% 60), "min", seconds %% 60, "s")
}

# Bound the number of rendered rows at high sample rates. Page controls
# live outside the table output so changing pages keeps details expanded.
trace_page_size <- 120L

trace_page_rows <- function(n, start) {
  first <- as.integer(start %||% 1L)
  if (!length(first) || is.na(first) || first < 1L || first > n) first <- 1L
  if (n) seq.int(first, min(first + trace_page_size - 1L, n)) else integer()
}

trace_page_picker <- function(time, id, label) {
  if (length(time) <= trace_page_size) return(NULL)
  first <- seq.int(1L, length(time), by = trace_page_size)
  last <- pmin(first + trace_page_size - 1L, length(time))
  dates <- format(time[1], "%Y-%m-%d") != format(time[length(time)], "%Y-%m-%d")
  precision <- if (any(as.numeric(time[first]) %% 1 != 0)) "%H:%M:%OS1" else "%H:%M:%S"
  clock <- function(x) format(x, paste0(if (dates) "%d %b ", precision))
  ranges <- paste(clock(time[first]), clock(time[last]), sep = "\u2013")
  card_select(id, label, stats::setNames(as.character(first), ranges))
}

trace_event_table <- function(view, i, start = NULL) {
  row <- view$rows[i, ]
  trace <- row$related[[1]]
  spans <- view$spans[[row$instance]]
  if (!NROW(spans)) return(NULL)
  keep <- trace_page_rows(nrow(spans), start)
  title <- paste(metric_number(row), "\u00b7", row$label)
  if (row$metric == "cross") {
    events <- trace$crossings[keep, ]
    readings <- function(time, level) {
      clock <- trace_clock(time, trace$epoch, TRUE)
      stamp <- format(time, "%Y-%m-%dT%H:%M:%S")
      lapply(seq_along(time), function(j)
        tags$span(class = "mt-observation",
          tags$time(datetime = stamp[j], clock[j]),
          tags$span(paste(number_label(signif(level[j], 6)), view$input_unit))))
    }
    return(trace_table(list(Direction = events$direction,
      Before = readings(events$before, events$from), After = readings(events$after, events$to)), title))
  }
  spans <- spans[keep, ]
  # A midnight sample can start half an interval on the previous date.
  # At one-second intervals the actual boundaries fall at half seconds.
  dates <- row$days > 1L | format(spans$start, "%Y-%m-%d") != format(spans$end, "%Y-%m-%d")
  stamp <- if (trace$epoch == 1 && row$metric == "episode") "%H:%M:%OS1" else "%H:%M:%S"
  clock <- function(x) ifelse(dates, format(x, paste("%d %b", stamp)), format(x, stamp))
  headings <- if (row$metric == "pulse") c("First reading", "Last reading") else c("Start", "End")
  duration <- if (trace$epoch < 60) round(spans$minutes * 60, 6) else spans$minutes
  trace_table(stats::setNames(list(clock(spans$start), clock(spans$end), duration),
    c(headings, if (trace$epoch < 60) "Seconds" else "Minutes")), title)
}

interval_detail <- function(view, ns = NULL) {
  rows <- view$rows
  lapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    trace <- row$related[[1]]
    if (row$metric == "ema" || !length(trace)) return(NULL)
    day <- length(trace$bounds) > 0L
    spans <- view$spans[[row$instance]]
    crossing <- row$metric == "cross"
    pulses <- row$metric == "pulse"
    title <- switch(row$metric, cross = "Threshold crossings", pulse = "Pulse readings", episode = "Episode boundaries")
    tags$details(class = "mt-events", `data-mt-fold` = row$instance,
      tags$summary(metric_number(row), " \u00b7 ", title,
        tags$span(class = "mt-scope", if (day) " \u00b7 Selected day" else " \u00b7 Whole period")),
      if (day && row$metric == "episode") tags$p("Episodes touching this day are shown with their full duration. An overnight episode appears on both days and counts once in the recording."),
      tags$p(switch(row$metric,
        cross = "LightLogR returns the count. Each marker shows the second of two consecutive readings on opposite sides of the threshold. A reading at the threshold counts as above.",
        pulse = "First and last included readings in each run. Accepted breaks count.",
        episode = paste("Each reading covers", trace_duration(trace$epoch / 2),
          "before and after its timestamp. Accepted breaks count."))),
      if (!NROW(spans)) tags$p(if (crossing) "No crossings in this period." else "No matching intervals in this period.")
      else if (!is.null(ns) && nrow(spans) > trace_page_size) shiny::tagList(
        trace_page_picker(spans$start, ns(paste0("event_page_", i)), paste("Show events for", metric_number(row))),
        shiny::uiOutput(ns(paste0("event_table_", i))))
      else trace_event_table(view, i),
      if (pulses && trace$pulse$n && !day) pulse_summary(trace$pulse, row$days > 1L, view$input_unit,
        paste0("pulse-", row$instance)),
      if (day && pulses) tags$p("Table shows the pulse summary for the whole recording."))
  })
}

trace_hour_indices <- function(view) {
  from <- as.numeric(as.POSIXct(view$hour, tz = view$rows$zone[1], format = "%Y-%m-%d %H"))
  time <- as.numeric(view$samples$time)
  which(time >= from & time < from + 3600)
}

# Page through exactly the readings in the plotted range. Keep the original
# indices so event membership and the EMA still refer to the saved series.
trace_reading_indices <- function(view, zoom, limits = trace_period(view, zoom)) {
  if (zoom == "hour") return(trace_hour_indices(view))
  if (zoom != "events") return(seq_len(nrow(view$samples)))
  time <- as.numeric(view$samples$time)
  which(time >= limits[1] & time <= limits[2])
}

trace_minute_table <- function(view, start = NULL, zoom = "hour") {
  idx <- trace_reading_indices(view, zoom)
  x <- view$samples[idx[trace_page_rows(length(idx), start)], ]
  unit <- paste0("(", view$input_unit, ")")
  entries <- list(Time = trace_clock(x$time, view$epoch, isTRUE(view$rows$days[1] > 1L)))
  entries[[paste("Measured", unit)]] <- number_label(signif(x$measured, 6))
  rows <- view$rows
  for (i in seq_len(nrow(rows))) {
    id <- rows$instance[i]
    number <- metric_number(rows)[i]
    trace <- rows$related[[i]]
    if (!length(trace)) next
    if (id %in% names(x)) entries[[paste(number, unit)]] <- number_label(signif(x[[id]], 6))
    else if (rows$metric[i] == "cross") {
      events <- trace$crossings
      change <- match(x$time, events$after)
      entries[[number]] <- ifelse(is.na(change), "\u00b7", events$direction[change])
    } else {
      included <- if (rows$metric[i] == "pulse") x$time %in% trace$time[trace$indices] else {
        spans <- trace$intervals
        findInterval(as.numeric(x$time), as.numeric(spans$start)) >
          findInterval(as.numeric(x$time), as.numeric(spans$end))
      }
      entries[[number]] <- ifelse(included, "Yes", "No")
    }
  }
  trace_table(entries, paste("Readings for", if (zoom == "hour") view$hour else trace_range_label(view, zoom)))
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
    first <- which(!duplicated(lubridate::floor_date(time, "hour")))
    last <- c(first[-1] - 1L, length(time))
    label <- if (rows$days[i] > 1L) "%d %b \u00b7 %H:00" else "%H:00"
    data.frame(period = rows$group_key[i], person = rows$person[i],
      recording = as.character(trace$recording), group = rows$scope_id[i],
      daily = rows$daily[i] && rows$by_person[i] || length(trace$bounds) > 0L,
      first = as.numeric(time[first]), last = as.numeric(time[last]), epoch = trace$epoch,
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
  if (!isTRUE(same) || index$epoch[i] != index$epoch[j] ||
      abs(index$first[max(i,j)] - index$last[min(i,j)] - index$epoch[i]) >
        metric_time_tolerance(index$first[i])) return(NA_integer_)
  j
}

timeline_ui <- function(id) {
  ns <- shiny::NS(id)
  arrow <- function(id, label, icon) {
    shiny::actionButton(ns(id), NULL, icon = visualization_icon(icon), disabled = TRUE,
      class = "btn-outline-secondary", title = label, `aria-label` = label)
  }
  tags$section(class = "mt-work", `aria-label` = "Saved timelines",
    metric_panel("output.many === 'yes'", ns = ns,
      card_select(ns("set"), "Timeline cards", character())),
    tags$div(class = "mt-select",
      card_select(ns("period"), "Person and period", character()),
      card_select(ns("range"), "View", timeline_ranges)),
    shiny::uiOutput(ns("info"), role = "status"),
    shiny::uiOutput(ns("head")),
    metric_panel("output.available === 'yes'", ns = ns,
      tags$div(class = "mt-options",
        shiny::uiOutput(ns("window")),
        metric_panel("output.can_log === 'yes'", ns = ns,
          shiny::checkboxInput(ns("log"), "Log scale (value + 1)", TRUE, width = "auto")),
        metric_panel("output.can_log === 'no'", ns = ns,
          tags$span(class = "mv-sub", "Linear scale for negative readings"))),
      shiny::uiOutput(ns("legend")),
      shiny::plotOutput(ns("plot"), height = NULL, click = ns("point")),
      shiny::uiOutput(ns("reading"), role = "status"),
      metric_panel("input.range === 'hour'", ns = ns,
        tags$nav(class = "mt-hour", `aria-label` = "Hour navigation",
          tags$label(`for` = ns("hour-selectized"), "Inspect hour"),
          tags$div(class = "mt-stepper",
            arrow("previous_hour", "Previous hour", "chevron-left"),
            shiny::selectizeInput(ns("hour"), NULL, character(), width = "100%"),
            arrow("next_hour", "Next hour", "chevron-right")))),
      shiny::uiOutput(ns("intervals")),
      tags$details(tags$summary("Readings and interval membership"),
        tags$p("Readings follow the time range shown on the plot. Yes marks a reading inside an interval, including any accepted break. Up and Down mark threshold crossings."),
        shiny::uiOutput(ns("sample_pages")),
        shiny::uiOutput(ns("minutes")))),
    shiny::uiOutput(ns("code")))
}

timeline_server <- function(id, run, filter, focus, linked, dark, mode, card_ns, can_visit) {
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
      cards <- run()$specs
      titles <- vapply(sets(), function(ids)
        paste(metric_number(cards)[match(ids, cards$instance)], collapse = " \u00b7 "), "")
      update_choices("set", stats::setNames(names(sets()), titles), current_set(), sync = TRUE)
    })
    saved <- shiny::reactive({
      shiny::req(length(sets()))
      ids <- sets()[[current_set()]]
      rows <- run()$results
      rows <- rows[order(match(rows$instance, ids), na.last = NA), ]
      if (filter() != "all") rows <- rows[rows$person == filter() | !rows$by_person, ]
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
      stats::setNames(first$group_key, paste(short_person(first$person), metric_period_label(first), sep = " \u00b7 "))
    })
    index <- shiny::reactive(timeline_hours(data()))
    # Only a period change needs to rebuild the saved series and event tables.
    # Advancing the clock within a day leaves those outputs and focus intact.
    period_key <- shiny::reactiveVal(NULL)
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
      period_key(unname(period))
      cursor(list(period = unname(period), person = person, stamp = selected, usable = previous))
    }
    shiny::observeEvent(data(), {
      previous <- cursor()
      first <- unname(periods()[1])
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
      timeline_model(rows[rows$group_key == shiny::req(period_key()), ])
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
        tags$strong(paste(if (day) "Selected day \u00b7" else "Whole period \u00b7", x$period[1])),
        paste(" \u00b7", coverage_label(x[1, ]), "\u00b7", paste0(run()$minimum, "% minimum")),
        if (can_visit() && metric_day_ok(x[1, ], run()$variables)) shiny::actionLink(card_ns("timeline_day"),
          tags$span(`data-selected-group` = x$period[1], paste("Open", x$period[1], "in Visualize")), class = "mv-sub"),
        if (any(x$status == "Observed only")) tags$strong(" \u00b7 Observed readings only"),
        if (any(x$pooled)) tags$strong(" \u00b7 Pooled recording"),
        tags$span(class = "mv-sub", paste(x$measurement[1], "\u00b7", run()$zone),
          if (is.finite(metric_epoch(x))) paste(" \u00b7 Sampling interval", metric_interval_label(metric_epoch(x))),
          if (any(ema & x$continuous)) paste(" \u00b7", paste(metric_number(x)[ema & x$continuous], collapse = ", "),
            "smoothing continues through midnight."),
          if (any(ema & !x$continuous)) paste(" \u00b7", paste(metric_number(x)[ema & !x$continuous], collapse = ", "),
            "smoothing restarts from zero at midnight.")),
        if (length(setdiff(focus(), x$instance))) tags$span(class = "mv-sub",
          "Cards without a timeline are available in Table."))
    })
    output$head <- shiny::renderUI(trace_head(model(), linked(), card_ns))
    output$window <- shiny::renderUI({
      shiny::req(hour())
      tags$strong(trace_range_label(view(), zoom()))
    })
    output$legend <- shiny::renderUI(trace_legend(model(), dark()))
    output$available <- shiny::renderText(if (NROW(model()$samples)) "yes" else "no")
    shiny::outputOptions(output, "available", suspendWhenHidden = FALSE)
    output$can_log <- shiny::renderText(if (trace_can_log(model())) "yes" else "no")
    shiny::outputOptions(output, "can_log", suspendWhenHidden = FALSE)
    output$plot <- shiny::renderPlot({
      shiny::req(NROW(model()$samples) > 0)
      width <- session$clientData[[paste0("output_", session$ns("plot"), "_width")]] %||% 650
      timeline_plot(view(), zoom(), isTRUE(input$log), dark(), width)
    }, res = 96, bg = "transparent", alt = shiny::reactive({
      x <- model()$rows
      paste(x$measurement[1], "and saved results for", x$person[1], x$period[1],
        paste(metric_number(x), x$label, collapse = ", "), "Exact times and readings follow the plot.")
    }))
    picked <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(model(), input$range, hour()), picked(NULL), priority = 1)
    shiny::observeEvent(input$point, picked(input$point$x), ignoreNULL = FALSE)
    output$reading <- shiny::renderUI({
      x <- view()$samples
      if (!NROW(x)) return(NULL)
      rows <- view()$rows
      tags$p(class = "mt-picked", trace_readout(x, picked(), view()$spans, view()$epoch, view()$input_unit,
        stats::setNames(metric_number(rows), rows$instance)))
    })
    output$intervals <- shiny::renderUI(interval_detail(model(), session$ns))
    for (i in seq_len(3L)) local({
      slot <- i
      output[[paste0("event_table_", slot)]] <- shiny::renderUI({
        shiny::req(nrow(model()$rows) >= slot)
        trace_event_table(model(), slot, input[[paste0("event_page_", slot)]])
      })
    })
    output$sample_pages <- shiny::renderUI({
      shiny::req(hour())
      trace_page_picker(view()$samples$time[trace_reading_indices(view(), zoom())],
        session$ns("sample_page"), "Show readings from")
    })
    output$minutes <- shiny::renderUI({
      shiny::req(hour())
      trace_minute_table(view(), input$sample_page, zoom())
    })
    output$code <- shiny::renderUI({
      x <- model()$rows
      if (any(lengths(x$related))) tags$details(`data-mt-fold` = "code", tags$summary("R for these calculations"),
        tags$p("LightLogR ", run()$version, " \u00b7 preparation revision ", run()$revision,
          ". ", metric_example_note,
          if (any(x$continuous)) " Across-day calculations use the entire eligible recording."), trace_examples(x))
    })
    # Saved rows and plotted samples, plus the selected local hour for detail.
    list(
      model = model,
      hour = hour,
      open_card = open_card,
      file_layers = shiny::reactive({
        if (!NROW(model()$samples)) return(NULL)
        list(
          kind = "timeline",
          view = view(),
          zoom = zoom(),
          log = isTRUE(input$log),
          dark = isTRUE(dark()),
          pixels = session$clientData[[paste0(
            "output_",
            session$ns("plot"),
            "_width"
          )]] %||%
            650
        )
      })
    )
  })
}
