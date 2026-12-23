coverage_choices <- function(snapshot) {
  choices <- snapshot$focus_variable_choices
  inventory <- snapshot$variable_inventory
  ix <- match(unname(choices), inventory$Variable)
  missing <- inventory$Missing[ix]
  absent <- inventory[["Without channel"]][ix]
  labels <- names(choices) %||% unname(choices)
  if (length(absent)) labels[absent > 0] <- paste(labels[absent > 0], "\u00b7 check mapping")
  labels[missing > 0] <- paste0(labels[missing > 0], " \u00b7 ", session_number(missing[missing > 0]), " missing values")
  stats::setNames(unname(choices), labels)[order(-missing, unname(choices))]
}

coverage_menu <- function(ns, key, title, labels, values, current) {
  stopifnot(length(labels) == length(values), current %in% values)
  tags$div(class = "cov-field",
    tags$label(`for` = ns(key), title),
    tags$div(class = "cov-choice",
      tags$select(id = ns(key), class = "form-select", `data-coverage` = key,
        title = labels[match(current, values)],
        lapply(seq_along(values), function(i) {
          tags$option(value = values[i], selected = if (values[i] == current) "selected", labels[i])
        }))))
}

coverage_interval_label <- function(event, zone) {
  stamps <- coverage_stamps(c(event$from, event$to), zone, "%d %b %H:%M:%S")
  times <- if (event$from == event$to) stamps[1] else paste(stamps, collapse = " \u2192 ")
  unit <- switch(event$kind,
    duplicate = if (event$count == 1) "extra row" else "extra rows",
    jitter = "irregular interval",
    missing = , generated = if (event$count == 1) "timestamp" else "timestamps",
    if (event$count == 1) "slot" else "slots")
  amount <- if (event$kind == "jitter") paste(format(event$to - event$from, digits = 8), "s apart") else
    paste(session_number(event$count), unit)
  paste(coverage_event_title(event$kind), amount, times, sep = " \u00b7 ")
}

coverage_control <- function(ns, key, label, value = "", ...) {
  tags$button(id = ns(key), type = "button", `data-coverage` = key, value = value, ..., label)
}

# Draw actual elapsed positions within each local day. A narrow mark makes
# subpixel interruptions discoverable. Counts and clock times stay exact.
coverage_day_strip <- function(track, index) {
  if (!track$known) return(tags$span(class = "cov-strip cov-unknown"))
  a <- track$start[index]
  b <- track$end[index]
  runs <- track$series
  runs <- runs[runs$from < b & runs$to > a, , drop = FALSE]
  gaps <- track$events
  gaps <- gaps[gaps$kind %in% c("gap", "between") & gaps$from < b & gaps$to > a, ]
  spans <- rbind(runs, gaps[names(runs)])
  colours <- c(observed = "present", missing = "missing", generated = "masked",
    gap = "gap", between = "gap")
  start <- pmax(0, (spans$from - a) / (b - a))
  end <- pmin(1, (spans$to - a) / (b - a))
  # Bound DOM size for alternating missing/recorded readings. Render one
  # interval per occupied display bin, with gaps and missing values on top.
  type <- unname(colours[spans$kind])
  if (length(start) > 160L) {
    bins <- 160L
    bin <- rep("edge", bins)
    for (state in c("present", "missing", "masked", "gap")) {
      hit <- type == state
      lower <- pmin(bins, floor(start[hit] * bins) + 1L)
      upper <- pmin(bins, ceiling(end[hit] * bins))
      counts <- cumsum(tabulate(lower, bins) - tabulate(upper + 1L, bins))
      bin[counts > 0L] <- state
    }
    compressed <- rle(bin)
    end <- cumsum(compressed$lengths) / bins
    start <- c(0, utils::head(end, -1))
    type <- compressed$values
  }
  spans <- lapply(order(type != "present"), function(i) {
    tags$span(class = paste0("cov-", type[i]),
      style = sprintf("left:%.6f%%;width:%.6f%%", start[i] * 100, (end[i] - start[i]) * 100))
  })
  noon <- as.numeric(as.POSIXct(paste(track$days$Date[index], "12:00:00"), tz = track$zone))
  tags$span(class = "cov-strip", `aria-hidden` = "true", spans,
    if (is.finite(noon)) tags$i(class = "cov-noon", style = sprintf("left:%.6f%%", 100 * (noon - a) / (b - a))))
}

# Dates at the end can belong to two pages. Keep the current page when a
# day is selected within it. Align the last page to the last actual date.
coverage_calendar <- function(count, index, first = NULL) {
  if (count <= 8L) return(list(shown = seq_len(count)))
  last <- count - 6L
  if (is.null(first) || index < first || index > first + 6L) {
    first <- min(last, 1L + (index - 1L) %/% 7L * 7L)
  }
  list(shown = first + 0:6,
    earlier = if (first > 1L) 1L + (first - 2L) %/% 7L * 7L,
    later = if (first < last) min(first + 7L, last))
}

coverage_week_arrow <- function(ns, key, page, dates) {
  earlier <- key == "earlier"
  first <- page[[key]]
  label <- if (earlier) "Earlier dates" else "Later dates"
  if (!is.null(first)) {
    range <- format(dates[c(first, first + 6L)], "%d %b %Y")
    label <- paste(label, "\u00b7", range[1], "to", range[2])
  }
  coverage_control(ns, key, visualization_icon(if (earlier) "chevron-left" else "chevron-right"),
    class = "cov-week-arrow", title = label, `aria-label` = label,
    disabled = if (is.null(first)) "disabled")
}

coverage_day_button <- function(ns, track, i, index, minimum) {
  d <- track$days[i, , drop = FALSE]
  percent <- d[["Focus coverage (%)"]]
  status <- coverage_day_status(d, minimum)
  label <- if (is.finite(percent)) paste0(format(round(percent, 2), trim = TRUE), "%") else "?"
  info <- c("without timestamps" = d[["Implicit gap epochs"]], "missing values" = d[["Explicit missing focus epochs"]],
    "irregular intervals" = d[["Irregular timestamps"]], "extra rows" = d[["Duplicate rows"]])
  issues <- which(info > 0)
  note <- paste(paste(info, names(info))[issues], collapse = ", ")
  title <- paste(format(d$Date, "%A %d %b %Y"), label, status, paste0(minimum, "% minimum"), note)
  tags$button(type = "button", class = "cov-day", id = ns(paste0("day_", i)),
    `data-coverage` = "day", value = i, title = title, `aria-label` = title, `aria-pressed` = if (i == index) "true" else "false",
    tags$span(class = "cov-date", tags$span(class = "cov-weekday", paste0(format(d$Date, "%a"), " ")),
      format(d$Date, "%d %b")), coverage_day_strip(track, i),
    tags$strong(label), tags$span(class = if (status %in% c("Below", "Empty")) "cov-below", status,
      if (length(issues)) tags$span(" *")))
}

coverage_day_detail <- function(track, i, minimum) {
  d <- track$days[i, , drop = FALSE]
  details <- if (!track$known) {
    "The sampling interval is unknown. Only recorded timestamps can be inspected."
  } else {
    paste0(d[["Day length (h)"]], " h \u00b7 ",
      session_number(d[["Observed focus epochs"]]), " of ", session_number(d[["Expected epochs"]]),
      " slots observed",
      if (d[["Explicit missing focus epochs"]] > 0) paste0(" \u00b7 ", session_number(d[["Explicit missing focus epochs"]]), " without values"),
      if (d[["Implicit gap epochs"]] > 0) paste0(" \u00b7 ", session_number(d[["Implicit gap epochs"]]), " without timestamps"),
      if (d[["Irregular timestamps"]] > 0) paste0(" \u00b7 ", d[["Irregular timestamps"]], " irregular"),
      if (d[["Duplicate rows"]] > 0) paste0(" \u00b7 ", d[["Duplicate rows"]], " extra rows"))
  }
  tags$p(class = "cov-day-detail", tags$strong(format(d$Date, "%d %b %Y"), " \u00b7 ",
    if (track$known) {
      if (d[["Observed focus epochs"]] == 0) "No observations" else
        paste0(coverage_day_status(d, minimum), " ", minimum, "%")
    } else "Unchecked"), " \u00b7 ", details)
}

coverage_finder_ui <- function(ns, view, state, track, minimum, token) {
  people <- coverage_people(view$coverage, state$sort == "id")
  inventory <- view$variable_inventory
  candidates <- which(inventory$Variable %in% view$snapshot$focus_variables & inventory$Missing > 0)
  hint <- if (length(candidates)) {
    sorted <- candidates[order(-inventory$Missing[candidates], inventory$Variable[candidates])]
    top <- sorted[1]
    variable <- inventory$Variable[top]
    msg <- paste0(variable, " \u00b7 ", session_number(inventory$Missing[top]), " missing values")
    tags$div(class = "cov-hint", paste(length(candidates), if (length(candidates) == 1) "measurement has missing values." else "measurements have missing values."),
      if (variable == track$variable) tags$strong(msg) else
        coverage_control(ns, "suggest", paste("Check", msg), variable, class = "btn btn-link"))
  }
  choices <- tags$div(class = "cov-controls",
    coverage_menu(ns, "person", "Participant \u00b7 slot counts", people$label, people$id, track$id),
    coverage_menu(ns, "sort", "Order by", c("Issues first", "Participant ID"), c("risk", "id"), state$sort))
  header <- tags$div(class = "cov-head",
    tags$h2("Inspect a participant"),
    tags$span(paste(track$variable, "\u00b7", track$zone,
      if (is.finite(track$epoch)) paste0("\u00b7 ", track$epoch, " s"))))
  wrap <- function(...) tags$section(class = "cov-finder", `data-token` = token, header, hint, choices, ...)
  if (!is.null(track$problem)) return(wrap(tags$p(class = "cov-notice", track$problem)))
  index <- state$index
  dates <- track$days$Date
  page <- coverage_calendar(length(dates), index, state$first)
  paged <- length(dates) > 8L
  event <- coverage_event(track, index, state$event)
  spans <- coverage_day_events(track, index)
  # Page very long lists. The event identity remains the exact original run.
  position <- match(state$event, spans, nomatch = 1L)
  offset <- (position - 1L) %/% 100L * 100L
  subset <- utils::head(spans[seq_along(spans) > offset], 100L)
  e <- track$events[subset, , drop = FALSE]
  interval_labels <- vapply(seq_len(nrow(e)), function(i) {
    coverage_interval_label(e[i, , drop = FALSE], track$zone)
  }, character(1))
  whole_day <- paste("Whole local day", format(dates[index], "%d %b %Y"), sep = " \u00b7 ")
  jump <- if (paged) {
    d <- track$days
    counts <- d[["Implicit gap epochs"]] + d[["Explicit missing focus epochs"]]
    date_labels <- paste0(format(dates, "%d %b %Y"),
      ifelse(is.finite(counts) & counts > 0, paste0(" \u00b7 ", session_number(counts), " missing slots"), ""),
      ifelse(d[["Irregular timestamps"]] > 0 & track$known, " \u00b7 irregular", ""),
      ifelse(d[["Duplicate rows"]] > 0, " \u00b7 duplicates", ""))
    coverage_menu(ns, "date", "Go to date", date_labels, seq_along(dates), index)
  }
  files <- unique(track$files[track$readings$file[c(event$left, event$right)]])
  files <- files[!is.na(files)]
  key <- function(type, label) tags$span(tags$i(class = paste0("cov-", type)), label)
  wrap(
    tags$div(class = "cov-calendar-head",
      tags$div(tags$strong("Local days"), paste0(" \u00b7 ", format(dates[index], "%Y"),
        " \u00b7 midnight to midnight, tick at noon")),
      jump),
    tags$div(class = if (paged) "cov-calendar cov-week" else "cov-calendar",
      role = "group", `aria-label` = "Local dates",
      if (paged) coverage_week_arrow(ns, "earlier", page, dates),
      lapply(page$shown, function(i) coverage_day_button(ns, track, i, index, minimum)),
      if (paged) coverage_week_arrow(ns, "later", page, dates)),
    tags$div(class = "cov-key",
      key("present", "Observed"), key("gap", "Implicit gap \u00b7 no timestamp"), key("edge", "Outside span"),
      key("missing", "Missing value"), if (any(track$readings$generated)) key("masked", "Explicit gap \u00b7 added row"),
      tags$span("* Check details")),
    tags$div(role = "status", coverage_day_detail(track, index, minimum)),
    tags$div(class = "cov-focus",
      tags$div(class = "cov-actions",
        coverage_menu(ns, "interval", if (length(spans)) paste0("Inspect interval \u00b7 ", length(spans), " on this date") else "Inspect interval",
          c(whole_day, interval_labels), c(0L, subset), state$event),
        coverage_control(ns, "open", "Open in Visualize", class = "btn btn-primary")),
      if (length(spans) > 100L) tags$div(class = "cov-pages",
        if (offset > 0L) coverage_control(ns, "previous", "Previous 100", class = "btn btn-outline-secondary"),
        paste0(offset + 1L, "\u2013", offset + length(subset), " of ", length(spans)),
        if (offset + length(subset) < length(spans)) coverage_control(ns, "nextpage", "Next 100", class = "btn btn-outline-secondary")),
      tags$div(class = "cov-selected", `aria-live` = "polite",
        tags$strong(coverage_interval_text(event, track$zone)), " \u00b7 ", coverage_event_note(event),
        if (track$has_files) tags$div(class = "cov-file", paste(files, collapse = " \u2192 ")),
        if (any(track$events$kind %in% c("gap", "duplicate", "jitter")) ||
            track$days[["Day length (h)"]][index] != 24)
          tags$div(class = "cov-caution", "Metrics checks the spacing in each time series and the length of local days separately. Review sampling there before calculating."))))
}

coverage_rule_ui <- function(ns, record, key) {
  minimum <- summary_coverage_minimum(record)
  field <- ns(paste0("minimum_", key))
  tags$div(class = "cov-policy", `data-record` = key, `data-minimum` = minimum,
    tags$div(class = "cov-explanation",
      tags$h3("Daily coverage rule"),
      tags$p(tags$strong(role = "status", paste0(minimum, "% applied.")),
        " Summary and Metrics use this minimum with their own measurement and day checks.")),
    tags$div(class = "cov-rule-controls",
      tags$div(class = "cov-field", tags$label(`for` = field, "Minimum (%)"),
        tags$input(id = field, class = "form-control", type = "number", min = 0, max = 100,
          step = "any", required = NA, value = minimum)),
      tags$button(id = ns(paste0("apply_minimum_", key)), type = "button",
        class = "btn btn-outline-secondary", `data-apply` = "", disabled = "disabled", "Apply coverage rule")),
    tags$span(role = "status", class = "cov-rule-note"))
}
