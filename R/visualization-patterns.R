# The three temporal views follow one physical recording, including midnight.
# Distribution comparisons instead use the applied display groups and date window.
visualization_families <- c("Multi-day timeline" = "timeline", "Double plot" = "double",
  "Distributions" = "distribution", "Gaps and timing" = "gaps")

visualization_pattern_window <- function(observations, file, date, days = 7L) {
  x <- observations[observations$file == file, , drop = FALSE]
  first <- min(x$date)
  last <- max(x$date)
  left <- max(first, min(date - (days - 1L) %/% 2L, last - days + 1L))
  x[x$date >= left & x$date < left + days, , drop = FALSE]
}

# Prefer complete local dates around the selection when a native trace is dense.
visualization_temporal_window <- function(observations, file, date, days, min_days, budget = 65000L) {
  x <- visualization_pattern_window(observations, file, date, days)
  count <- days
  while (nrow(x) > budget && count > min_days) {
    count <- count - 1L
    x <- visualization_pattern_window(x, file, date, count)
  }
  list(data = x, shortened = count < days)
}

visualization_overlay_choices <- function(data, attached = character()) {
  columns <- names(data)[!startsWith(names(data), ".llw_")]
  solar <- grep("photoperiod\\.state$", columns, ignore.case = TRUE, value = TRUE)
  # Accept all category types available in Group. Keep numeric state codes
  # previously recognised by name, and put the latest attached state first.
  legacy <- grep("(^|[._])(state|sleep|wear|nonwear)$", columns, ignore.case = TRUE, value = TRUE)
  eligible <- function(key) {
    x <- data[[key]]
    if (is.character(x) || is.factor(x) || is.logical(x)) return(TRUE)
    if (!is.numeric(x) || inherits(x, c("POSIXt", "Date", "difftime"))) return(FALSE)
    (key %in% legacy && length(unique(x[!is.na(x)])) <= 8L) ||
      (any(!is.na(x)) && all(is.na(x) | x %in% c(0, 1)))
  }
  categories <- Filter(eligible, columns)
  first <- c(rev(attached), setdiff(legacy, solar))
  last <- c("Id", "file.name", "is.implicit")
  ordered <- unique(c(first, setdiff(categories, last), last))
  list(solar = setdiff(solar, attached), state = intersect(ordered, categories))
}

visualization_pattern_panels <- function(x, double, key) {
  if (!double) {
    x$panel <- key
    x$x <- as.numeric(x$instant)
    return(x)
  }
  anchors <- seq(min(x$date), max(x$date), by = "day")
  dplyr::bind_rows(lapply(utils::head(anchors, -1L), function(anchor) {
    part <- x[x$date == anchor | x$date == anchor + 1, , drop = FALSE]
    if (!nrow(part)) return(NULL)
    part$panel <- paste(key, anchor, sep = "|")
    part$x <- part$second + as.integer(part$date - anchor) * 86400
    part
  }))
}

visualization_pattern_runs <- function(x, span = diff(range(x$x))) {
  if (!nrow(x)) return(x)
  ordered <- dplyr::arrange(x, .data$panel, .data$instant)
  ordered$usable <- is.finite(ordered$value)
  if ("between" %in% names(ordered)) ordered$usable <- ordered$usable | ordered$between
  ordered <- dplyr::mutate(ordered, run = cumsum(!.data$regular | !.data$usable |
      !dplyr::lag(.data$usable, default = FALSE) |
      abs(dplyr::coalesce(.data$x - dplyr::lag(.data$x), 0) - .data$epoch) >
        dplyr::coalesce(.data$epoch * 1e-7, 0)), .by = "panel")
  ordered <- dplyr::filter(ordered, is.finite(.data$value))
  dplyr::mutate(ordered, linked = all(.data$regular) &&
    visualization_trace_line(.data$x, .data$value, span), .by = c("panel", "run"))
}

visualization_pattern_overlay <- function(x, data, column, solar = FALSE, value = NULL, combine = FALSE) {
  if (!nrow(x) || !length(column) || !column %in% names(data)) return(NULL)
  # An explicit gap row can have a category. A display slot without a
  # prepared row cannot. Neither provides a light reading.
  x$level <- as.character(data[[column]][x$row])
  x$level[is.na(x$row)] <- NA_character_
  if (solar && "is.implicit" %in% names(data)) {
    implicit <- data$is.implicit[x$row]
    x$level[is.na(implicit) | implicit] <- NA_character_
  }
  if (length(value)) x$level[!x$level %in% value] <- NA_character_
  if (combine) x$level[!is.na(x$level)] <- "Any known value"
  if (solar) x$level[!tolower(x$level) %in% c("day","night")] <- NA_character_
  x <- x[!is.na(x$level), , drop = FALSE]
  if (!nrow(x)) return(NULL)
  if (solar) x$level <- ifelse(tolower(x$level) == "night", "Night", "Day")
  x <- dplyr::arrange(x, .data$panel, .data$instant)
  x$end <- x$x + ifelse(x$regular, x$epoch, 0)
  x <- dplyr::mutate(x, run = cumsum(dplyr::row_number() == 1L |
      .data$level != dplyr::lag(.data$level, default = "") |
      abs(.data$x - dplyr::lag(.data$end, default = -Inf)) > 1e-6 | !.data$regular), .by = "panel")
  dplyr::summarise(x, left = min(.data$x), right = max(.data$end), .by = c("panel","run","level"))
}

# Use the prepared dawn/dusk instants. A solar interval can extend across
# a measurement gap. Only dates with prepared solar information contribute.
visualization_night_spans <- function(x, basis, column, clock_axis) {
  if (!nrow(x) || !length(column) || !column %in% names(basis$data)) return(NULL)
  prefix <- sub("photoperiod\\.state$", "", column, ignore.case = TRUE)
  events <- paste0(prefix, c("dawn","dusk"))
  if (!all(events %in% names(basis$data)) || !all(vapply(basis$data[events], inherits, logical(1), "POSIXct"))) {
    spans <- visualization_pattern_overlay(x, basis$data, column, solar = TRUE)
    return(spans[spans$level == "Night", , drop = FALSE])
  }
  source_zone <- basis$prepared_zone
  x$solar_date <- as.Date(x$instant, tz = source_zone)
  x$base <- if (clock_axis) x$x - x$second else 0
  x$dawn <- as.numeric(basis$data[[events[1]]][x$row])
  x$dusk <- as.numeric(basis$data[[events[2]]][x$row])
  dates <- dplyr::summarise(x, dawn = mean(.data$dawn, na.rm = TRUE), dusk = mean(.data$dusk, na.rm = TRUE),
    .by = c("panel","date","base","solar_date"))
  solar_day <- dashboard_day_boundaries(dates$solar_date, source_zone)
  local_day <- dashboard_day_boundaries(dates$date, basis$zone)
  dates$left <- pmax(as.numeric(solar_day$start), as.numeric(local_day$start))
  dates$right <- pmin(as.numeric(solar_day$end), as.numeric(local_day$end))
  morning <- dplyr::mutate(dates, right = pmin(.data$right, .data$dawn))
  evening <- dplyr::mutate(dates, left = pmax(.data$left, .data$dusk))
  spans <- rbind(morning, evening)
  spans <- spans[is.finite(spans$left) & is.finite(spans$right) & spans$right > spans$left, , drop = FALSE]
  if (clock_axis && nrow(spans)) {
    at_clock <- function(t) {
      local <- visualization_local_clock(.POSIXct(t, tz = basis$zone), basis$zone)
      spans$base + local$second + as.integer(local$date - spans$date) * 86400
    }
    spans$left <- at_clock(spans$left)
    spans$right <- at_clock(spans$right)
  }
  spans[c("panel","left","right")]
}

visualization_plot_overlays <- function(x, basis, solar, state, clock_axis, state_value = NULL) {
  night <- visualization_night_spans(x, basis, solar, clock_axis)
  levels <- if (length(state)) unique(as.character(basis$data[[state]]))
  levels <- levels[!is.na(levels)]
  # Use a compact key. A wide category column can be inspected one value
  # at a time without excluding any light readings or changing the recipe.
  combined <- FALSE
  if (length(levels) > 8L) {
    # Choose colours before highlighting so the selected band keeps its colour.
    levels <- unique(as.character(basis$data[[state]][x$row]))
    levels <- levels[!is.na(levels)]
    if (length(levels) > 8L) {
      combined <- !length(state_value)
      levels <- if (combined) "Any known value" else state_value
    }
  }
  spans <- visualization_pattern_overlay(x, basis$data, state, value = state_value, combine = combined)
  palette <- if (NROW(spans)) {
    stats::setNames(grDevices::hcl.colors(length(levels), "Dark 3"), sort(levels))
  }
  list(night = night, states = spans, palette = palette, combined = combined)
}

visualization_overlay_layers <- function(overlays, dark) {
  layers <- list()
  if (NROW(overlays$night)) {
    # gg_photoperiod() shades night behind the readings over the full height at alpha 0.2.
    night <- overlays$night
    bands <- night[night$right > night$left, , drop = FALSE]
    points <- night[night$right == night$left, , drop = FALSE]
    ink <- if (dark) "#e1e9ee" else "grey35"
    if (nrow(bands)) layers <- list(ggplot2::geom_rect(data = bands, inherit.aes = FALSE,
      ggplot2::aes(xmin = .data$left, xmax = .data$right), ymin = -Inf, ymax = Inf, alpha = .2, fill = ink))
    if (nrow(points)) layers <- c(layers, list(ggplot2::geom_rug(data = points, inherit.aes = FALSE,
      ggplot2::aes(x = .data$left), sides = "t", colour = ink)))
  }
  for (i in seq_along(overlays$palette)) {
    level <- names(overlays$palette)[i]
    spans <- overlays$states[overlays$states$level == level, , drop = FALSE]
    bands <- spans[spans$right > spans$left, , drop = FALSE]
    singles <- spans[spans$right == spans$left, , drop = FALSE]
    ink <- overlays$palette[[i]]
    if (nrow(bands)) layers <- c(layers, list(ggplot2::geom_rect(data = bands, inherit.aes = FALSE,
      ggplot2::aes(xmin = .data$left, xmax = .data$right), ymin = -Inf, ymax = -.1, fill = ink, alpha = .65)))
    if (nrow(singles)) layers <- c(layers, list(ggplot2::geom_point(data = singles, inherit.aes = FALSE,
      ggplot2::aes(x = .data$left), y = -.1, shape = 15, size = 1.5, colour = ink)))
  }
  layers
}

visualization_overlay_source <- function(record, column) {
  for (step in rev(record$recipe$steps)) {
    if (!isTRUE(step$enabled) || step$type != "add_photoperiod") next
    args <- step$parameters$arguments
    if (paste0(args$prefix, "photoperiod.state") != column) next
    location <- switch(args$method, manual = sprintf("reference coordinates %.3f\u00b0, %.3f\u00b0", args$latitude, args$longitude),
      fallback = sprintf("recording metadata with fallback %.3f\u00b0, %.3f\u00b0", args$latitude, args$longitude),
      "recording metadata")
    return(sprintf("Prepared with %s and a solar depression of %g\u00b0.", location, args$solar_depression))
  }
  NULL
}

visualization_clock_window <- function(mode, inspect, width, from = 21600, until = 36000) {
  if (mode == "day") return(c(start = 0, end = 86400))
  if (mode != "custom") return(c(start = inspect, end = inspect + width))
  start <- floor(from / width) * width
  end <- ceiling(until / width) * width
  # Outward rounding can cover the entire clock for an almost 24-hour window.
  if (until < from && end >= start) return(c(start = 0, end = 86400))
  c(start = start, end = if (until == from) start else end)
}

visualization_window_text <- function(bounds) {
  paste0(visualization_clock(bounds[["start"]]), "\u2013", visualization_clock(bounds[["end"]]),
    if (bounds[["end"]] < bounds[["start"]]) " (overnight)")
}

visualization_distributions <- function(observations, cells, start, width) {
  selected <- dplyr::distinct(cells, .data$group, .data$date)
  x <- observations[(observations$second - start) %% 86400 < width &
      is.finite(observations$value), , drop = FALSE]
  x <- dplyr::semi_join(x, selected, by = c("group","date"))
  if (!nrow(x)) {
    result <- dplyr::distinct(selected, .data$group)
    result$n <- result$dates <- integer(nrow(result))
    for (name in c("low","q1","midpoint","q3","high","second")) result[[name]] <- rep(NA_real_, nrow(result))
    result$file <- rep(NA_integer_, nrow(result))
    result$date <- rep(as.Date(NA), nrow(result))
    return(dplyr::arrange(result, .data$group))
  }
  summary <- dplyr::summarise(x, n = dplyr::n(), dates = dplyr::n_distinct(.data$file, .data$date),
    low = min(.data$value), q1 = as.numeric(stats::quantile(.data$value, .25)),
    midpoint = stats::median(.data$value), q3 = as.numeric(stats::quantile(.data$value, .75)),
    high = max(.data$value), .by = "group")
  days <- dplyr::summarise(x, daily = stats::median(.data$value),
    second = .data$second[which.min((.data$second - start) %% 86400)], .by = c("group","file","date"))
  days <- dplyr::inner_join(days, summary[c("group","midpoint")], by = "group")
  days <- dplyr::arrange(days, abs(.data$daily - .data$midpoint), .data$date, .data$file)
  examples <- dplyr::slice_head(days, n = 1, by = "group")
  result <- dplyr::left_join(dplyr::distinct(selected, .data$group), summary, by = "group")
  result <- dplyr::left_join(result, examples[c("group","file","date","second")], by = "group")
  result$n[is.na(result$n)] <- 0L
  result[order(result$group), , drop = FALSE]
}

visualization_gaps <- function(x, data) {
  retained <- !is.na(x$row)
  if ("is.implicit" %in% names(data)) retained <- retained & !is.na(data$is.implicit[x$row]) & !data$is.implicit[x$row]
  timing <- x[retained, c("instant","date","second"), drop = FALSE]
  timing$spacing <- c(NA_real_, diff(as.numeric(timing$instant)))[seq_len(nrow(timing))]
  missing <- x[!is.finite(x$value), , drop = FALSE]
  if (nrow(missing)) {
    elapsed <- c(Inf, diff(as.numeric(missing$instant)))
    missing$run <- cumsum(!missing$regular | elapsed > missing$epoch * 1.000001)
  } else missing$run <- integer()
  runs <- dplyr::summarise(missing, date = dplyr::first(.data$date), second = dplyr::first(.data$second),
    begin = dplyr::first(.data$instant), n = dplyr::n(), .by = "run")
  list(timing = timing, runs = dplyr::arrange(runs, dplyr::desc(.data$n), .data$begin),
    missing = missing, regular = isTRUE(x$regular[1]), epoch = x$epoch[1])
}

visualization_pattern_axis <- function(x, double, zone, pixels) {
  if (double) {
    breaks <- if (pixels < 470) c(0, 24, 48) else c(0, 12, 24, 36, 48)
    labels <- c("00:00", "12:00", "00:00\nnext day", "12:00", "24:00")
    return(ggplot2::scale_x_continuous("Local clock time", breaks = breaks * 3600,
      labels = labels[match(breaks, c(0,12,24,36,48))], limits = c(0, 172800), expand = c(0, 0),
      oob = function(x, range) x))
  }
  dates <- seq(min(x$date), max(x$date), by = "day")
  bounds <- dashboard_day_boundaries(dates, zone)
  if (length(dates) == 1L) {
    ticks <- seq(as.numeric(bounds$start), as.numeric(bounds$end), length.out = if (pixels < 470) 3 else 5)
    labels <- format(as.POSIXct(ticks, origin = "1970-01-01", tz = zone), "%H:%M", tz = zone)
  } else {
    stride <- ceiling(length(dates) / if (pixels < 470) 3 else 7)
    i <- seq(1L, length(dates), by = stride)
    ticks <- as.numeric(bounds$start[i])
    labels <- format(dates[i], "%a\n%d %b")
  }
  axis_label <- paste("Local time", zone, sep = " \u00b7 ")
  if (length(dates) == 1L) axis_label <- paste(axis_label, format(dates, "%a %d %b"), sep = " \u00b7 ")
  ggplot2::scale_x_continuous(axis_label, breaks = ticks, labels = labels,
    limits = c(as.numeric(bounds$start[1]), as.numeric(utils::tail(bounds$end, 1))), expand = c(0,0),
    oob = function(x, range) x)
}

visualization_pattern_y <- function(label, scale, compact = FALSE) {
  log_breaks <- function(limits) {
    ticks <- visualization_light_breaks(limits)
    if (!compact || length(ticks) <= 4L) return(ticks)
    sort(unique(c(ticks[round(seq(1, length(ticks), length.out = 4))], intersect(0, ticks))))
  }
  ggplot2::scale_y_continuous(label, transform = visualization_transform(scale),
    breaks = if (scale == "linear") ggplot2::waiver() else log_breaks, n.breaks = if (scale == "linear" && compact) 3L,
    labels = function(v) format(v, trim = TRUE, big.mark = ",", scientific = FALSE))
}

visualization_pair_labels <- function(ids, compact) {
  day <- as.Date(sub("^.*\\|", "", ids))
  next_day <- day + 1L
  first <- format(day, "%a %d %b")
  last <- format(next_day, "%a %d %b")
  if (!compact) return(paste(first, last, sep = " + "))
  same_month <- format(day, "%Y-%m") == format(next_day, "%Y-%m")
  ifelse(same_month, paste(format(day, "%a %d"), last, sep = " + "),
    paste(first, last, sep = "\n+ "))
}

visualization_temporal_plot <- function(x, basis, overlays, focus_date, start, width, scale, label, double, dark, pixels, style = "line") {
  ink <- if (dark) "#68c5c6" else "#096d72"
  p <- ggplot2::ggplot(x, ggplot2::aes(.data$x, .data$value)) +
    ggplot2::facet_wrap(ggplot2::vars(.data$panel), ncol = 1,
      labeller = ggplot2::as_labeller(function(ids) if (double) visualization_pair_labels(ids, pixels < 470)
        else rep("", length(ids)))) + visualization_theme(dark) +
    visualization_pattern_axis(x, double, basis$zone, pixels) + visualization_pattern_y(label, scale, double && length(unique(x$panel)) > 1L)
  if (double) p <- p + ggplot2::theme(strip.text = ggplot2::element_text(hjust = 0, face = "bold"))
  else p <- p + ggplot2::theme(strip.text = ggplot2::element_blank())
  p <- p + visualization_overlay_layers(overlays, dark)
  selected <- x[x$date == focus_date & x$second >= start & x$second < start + width, , drop = FALSE]
  if (nrow(selected)) {
    # Resolve each local hour offset separately so repeated clock hours keep their real instants.
    selected$left <- selected$x - (selected$second - start)
    spans <- unique(selected[c("panel","left")])
    p <- p + ggplot2::geom_rect(data = spans, ggplot2::aes(xmin = .data$left, xmax = .data$left + width),
      ymin = -Inf, ymax = Inf, inherit.aes = FALSE, fill = "#ecd7ab", alpha = .55)
  }
  if (double) p <- p + ggplot2::geom_vline(xintercept = 86400, linetype = "dashed", colour = if (dark) "#c6a9f3" else "#6941a5")
  runs <- visualization_pattern_runs(x, if (double) 2 * 86400 else diff(range(x$x)))
  if (style == "points") runs$linked <- rep(FALSE, nrow(runs))
  lines <- runs[runs$linked, , drop = FALSE]
  if (nrow(lines) && style == "area") p <- p + ggplot2::geom_ribbon(data = lines, ggplot2::aes(
    ymin = pmin(.data$value, 0), ymax = pmax(.data$value, 0), group = .data$run), stat = "identity",
    fill = ink, alpha = .20)
  if (nrow(lines)) p <- p + ggplot2::geom_line(data = lines, ggplot2::aes(group = .data$run), colour = ink, linewidth = .38, lineend = "round")
  points <- runs[!runs$linked, , drop = FALSE]
  if (nrow(points)) p <- p + ggplot2::geom_point(data = points, colour = ink, size = .85)
  p
}

visualization_distribution_plot <- function(summary, groups, scale, label, key, dark, pixels) {
  summary$panel <- key
  summary$position <- seq_len(nrow(summary))
  shown <- summary[summary$n > 0L, , drop = FALSE]
  tick_labels <- groups[summary$group]
  if (pixels < 480) tick_labels <- vapply(tick_labels, function(s) paste(strwrap(s, width = 13), collapse = "\n"), character(1))
  summary$baseline <- min(shown$low)
  ggplot2::ggplot(summary) + ggplot2::geom_blank(ggplot2::aes(.data$position, .data$baseline)) +
    ggplot2::geom_boxplot(data = shown, ggplot2::aes(x = .data$position, ymin = .data$low, lower = .data$q1,
      middle = .data$midpoint, upper = .data$q3, ymax = .data$high, group = .data$group), stat = "identity",
      orientation = "x", width = .45, fill = if (dark) "#459699" else "#add7d3", colour = if (dark) "#ccf3f0" else "#096d72") +
    ggplot2::facet_wrap(ggplot2::vars(.data$panel)) + visualization_theme(dark) +
    ggplot2::theme(strip.text = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(size = if (pixels < 480) 8 else 10)) +
    ggplot2::scale_x_continuous("Applied display group", breaks = summary$position, labels = tick_labels,
      guide = ggplot2::guide_axis(n.dodge = if (pixels < 600 && nrow(summary) > 2L) 2L else 1L)) +
    visualization_pattern_y(label, scale)
}

visualization_gap_plot <- function(gaps, x, key, zone, dark, pixels, date, start, width) {
  timing <- gaps$timing
  timing$panel <- rep(key, nrow(timing))
  timing$x <- as.numeric(timing$instant)
  p <- ggplot2::ggplot(data.frame(panel = key, x = as.numeric(x$instant[1]), y = 0),
      ggplot2::aes(.data$x, .data$y)) + ggplot2::geom_blank() +
    ggplot2::facet_wrap(ggplot2::vars(.data$panel)) + visualization_theme(dark) +
    ggplot2::theme(strip.text = ggplot2::element_blank()) + visualization_pattern_axis(x, FALSE, zone, pixels) +
    ggplot2::labs(y = "Seconds between timestamps")
  selected <- x[x$date == date & x$second >= start & x$second < start + width, , drop = FALSE]
  left <- unique(as.numeric(selected$instant) - (selected$second - start))
  if (length(left)) p <- p + ggplot2::annotate("rect", xmin = left, xmax = left + width, ymin = -Inf, ymax = Inf,
    fill = "#ecd7ab", alpha = .5)
  if (gaps$regular) p <- p + ggplot2::geom_hline(yintercept = gaps$epoch, linetype = "dashed",
    colour = if (dark) "#c6a9f3" else "#6941a5")
  p <- p + ggplot2::geom_point(data = timing[is.finite(timing$spacing), ], ggplot2::aes(y = .data$spacing),
    colour = if (dark) "#68c5c6" else "#096d72", alpha = .65, size = 1.35)
  if (nrow(gaps$missing)) p <- p + ggplot2::geom_point(data = gaps$missing,
    ggplot2::aes(x = as.numeric(.data$instant), y = 0), inherit.aes = FALSE, shape = 4,
    colour = if (dark) "#f3ac68" else "#ad5319", size = 2)
  p
}
