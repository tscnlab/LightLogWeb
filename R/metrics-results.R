# Tables are rendered in the dataset's module. Timeline passes its parent
# namespace explicitly for links back to a card.
metrics_ns <- function(id) {
  domain <- shiny::getDefaultReactiveDomain()
  if (is.null(domain)) id else domain$ns(id)
}

metric_period_label <- function(rows) {
  ifelse(nzchar(rows$stratum), paste(rows$period, rows$stratum, sep = " \u00b7 "), rows$period)
}

metric_day_ok <- function(row, variables) {
  # A date can still be inspected when coverage is low. Incomplete inputs
  # have no reliable target, even if Dashboard has a compatible channel.
  choices <- names(variables)
  available <- ifelse(row$metric %in% c("mder", response_metrics),
    row$numerator %in% choices & row$denominator %in% choices,
    row$variable %in% choices)
  available & !is.na(row$date) & !is.na(row$file) & row$n_people == 1L & row$by_person
}

metric_day_variable <- function(row) {
  ifelse(row$metric == "mder", row$numerator, row$variable)
}

metric_day_id <- function(row) {
  paste0("visit_", row$instance, "_", grouping_hash(row$group_key))
}

short_person <- function(x) as.character(x)
number_label <- function(x) format(x, digits = 12, trim = TRUE, scientific = FALSE, big.mark = ",")

metric_setting <- function(row) {
  x <- number_label(row$setting)
  unit <- row$input_unit %||% ""
  if (unit == "unit not specified") unit <- ""
  condition <- switch(row$comparison, above = paste("\u2265", x, unit), below = paste("\u2264", x, unit),
    between = paste0("\u2265", x, " to <", number_label(row$upper), " ", unit), "")
  description <- switch(row$metric,
    nvrd = , nvrc = response_setting(row),
    pulse = , episode = paste(condition, "\u00b7", row$min_length, "min minimum \u00b7",
      if (row$max_break == 0) "no breaks" else paste("breaks \u2264", row$max_break, "min"),
      if (row$metric == "pulse") paste0("\u00b7 ", row$break_percent, "% limit") else ""),
    ema = paste(row$setting, "min half-life", if (isTRUE(row$continuous))
      "\u00b7 zero at recording start" else "\u00b7 reset at midnight"),
    minutes = condition,
    level = paste(if (row$comparison == "below") "Lowest ceiling for" else "Highest level for",
                  x, if (row$n_people > 1L) "person-hours total" else "h total"),
    first = paste("First", condition), mean = paste("Mean time", condition), last = paste("Last", condition),
    spell = paste("Longest run", condition),
    half = "Nearest half the daily dose",
    centroid = if (row$setting == 1) "Weighted by each reading" else
      paste("Weighted at start of", x, "min bins"),
    window = paste(if (row$period_type == "brightest") "Brightest" else "Darkest", x, "h \u00b7",
      tolower(field_name(window_fields, row$field)),
      if (row$light_scale == "log") "\u00b7 log" else "\u00b7 original",
      if (row$wrap) "\u00b7 wrap" else "\u00b7 same day"),
    barroso = paste("Barroso \u00b7", field_name(barroso_fields, row$field)),
    stability = "Daily pattern \u00b7 hourly means",
    variability = "Hourly changes \u00b7 hourly means",
    cross = paste("Crossings at", x, unit), dose = paste("Dose in", row$unit),
    disparity = "Consecutive readings", recorded = "After daily coverage",
    mder = "Median of paired ratios")
  if (!isTRUE(row$continuous)) return(trimws(description))
  paste(trimws(description), if (row$automatic && !row$pooled) "\u00b7 Across days" else "\u00b7 \u21e5 Across days")
}

result_label <- function(row, precise = FALSE, average = FALSE) {
  if (row$metric == "ema" && length(row$related[[1]]$series)) return("Series")
  if (is.na(row$value)) return(if (precise) "NA" else row$status)
  if (row$unit == "local time") {
    time <- as.POSIXct(row$value, origin = "1970-01-01", tz = row$zone[1])
    if (precise) return(format(time, if (isTRUE(metric_epoch(row) %% 1 != 0))
      "%Y-%m-%d %H:%M:%OS6 %z" else "%Y-%m-%d %H:%M:%S %z"))
    clock <- metric_clock_format(metric_epoch(row))
    if (row$metric %in% c("mean", "centroid", "pulse") && clock == "%H:%M") clock <- "%H:%M:%S"
    return(format(time, if (row$days > 1L) paste("%d %b", clock) else clock))
  }
  if (precise) return(format(row$value, digits = 12))
  # Keep the stored values and chart scale in minutes. A short hit should
  # be as easy to read as its timestamp, even in a mean across people.
  if (row$unit %in% c("min", "person-min") && row$value > 0 && row$value < 1)
    return(paste(number_label(signif(row$value * 60, 4)), if (row$unit == "min") "s" else "person-s"))
  value <- if (row$unit %in% c("min", "person-min", "crossings", "pulses", "episodes")) {
    if (row$unit %in% c("min", "person-min") && isTRUE(metric_epoch(row) < 60))
      signif(row$value, 6) else if (average) round(row$value, 1) else if (row$metric == "pulse") round(row$value, 2) else row$value
  } else signif(row$value, 3)
  if (row$unit %in% c("ratio", "index", "unit not specified")) return(number_label(value))
  if (row$metric == "cross" && value == 1) return("1 crossing")
  if (row$unit %in% c("pulses", "episodes") && value == 1) return(paste("1", sub("s$", "", row$unit)))
  paste(number_label(value), row$unit)
}

coverage_label <- function(row) {
  if (isTRUE(row$reason == channel_absence)) return("No channel in source")
  if (is.na(row$recorded)) return("Check inputs")
  if (row$within_day) return(paste(format_minutes(row$recorded), "recorded in group"))
  if (is.finite(row$epoch) && !whole_intervals(86400, row$epoch))
    return(paste(round(row$recorded * 60 / row$epoch), "of", row$expected, "scheduled readings"))
  if (row$n_people > 1L) return(paste(number_label(row$recorded / 60), "of", row$days * 24, "person-hours"))
  if (row$days == 1L && row$recorded < 1440) {
    minutes <- row$recorded
    duration <- if (minutes > 60 && minutes %% 60 != 0)
      paste(minutes %/% 60, "h", format_minutes(minutes %% 60)) else format_minutes(minutes)
    percent <- 100 * minutes / 1440
    digits <- if (percent > 99.9 || percent < .1) 3L else 1L
    return(paste0(duration, " of 24 h \u00b7 ", number_label(round(percent, digits)), "%"))
  }
  paste(format_minutes(row$recorded), "of", row$days * 24, "h")
}

# New cards are appended. Surviving calculated cards therefore occupy the
# first positions, even if a calculation finishes while the list is edited.
# P marks previous results without an active card. Keep their old positions
# distinct from M numbers so they never appear to belong to a replacement.
numbered_results <- function(run, linked) {
  if (is.null(run)) return(NULL)
  ids <- run$specs$instance
  numbers <- stats::setNames(paste0("P", seq_along(ids)), ids)
  numbers[linked] <- card_numbers(linked)
  run$specs$display_id <- unname(numbers[ids])
  run$results$display_id <- unname(numbers[run$results$instance])
  if (length(linked) < length(ids)) {
    # Duplicate automatic names include the card number. Refresh that
    # suffix from the saved settings without touching user-supplied names.
    run$specs <- name_cards(run$specs, day_grouped(run$main), run$specs$display_id)
    run$results$label <- run$specs$label[match(run$results$instance, ids)]
  }
  run
}

result_heading <- function(row, badge = TRUE, ns = metrics_ns, sortable = FALSE) {
  def <- card_identity(row$metric, row$field)
  tag <- if (isFALSE(row$linked)) tags$span else tags$a
  tags$span(class = "mv-name",
    if (badge) tag(class = paste("mc-id mc-result-id", def$colour),
      href = if (!isFALSE(row$linked)) paste0("#", ns(paste0("card_", row$instance))),
      visualization_icon(def$icon), tags$span(metric_number(row), "\u00b7", def$category)),
    tags$span(class = "mc-result-name", if (sortable) metric_order_button(row) else row$label),
    tags$span(class = "mv-sub", metric_setting(row)))
}

# Position a time or the actual included minutes on a local midnight-to-midnight axis.
clock_line <- function(minute, band = NULL) {
  tags$span(class = "mc-clock", `aria-hidden` = "true", band,
    tags$span(class = "mc-mark", style = sprintf("left:%.4f%%", minute / 14.4)))
}

# A looped window may occupy two distinct parts of the same date.
clock_strip <- function(row) {
  position <- function(x) as.numeric(format(x, "%H")) * 60 + as.numeric(format(x, "%M")) +
    as.numeric(format(x, "%S")) / 60
  segment <- function(from, until) tags$span(class = "mc-interval",
    style = sprintf("left:%.4f%%;width:%.4f%%", from / 14.4, (until - from) / 14.4))
  interval <- row$related[[1]]
  if (row$metric == "window") {
    start <- position(interval$onset)
    end <- position(interval$offset) + metric_epoch(row) / 60
    mark <- position(interval$midpoint)
    band <- if (start < end) segment(start, end) else shiny::tagList(segment(0, end), segment(start, 1440))
    clock <- metric_clock_format(metric_epoch(row))
    span <- paste0(format(interval$onset, clock), "\u2013", format(interval$offset, clock),
      if (start > end) " \u00b7 wraps" else "")
    info <- tags$span(class = "mv-sub", span,
      if (row$field != "mean") paste(" \u00b7", number_label(signif(interval$mean, 3)), row$input_unit))
  } else {
    mark <- position(as.POSIXct(row$value, origin = "1970-01-01", tz = row$zone[1]))
    band <- info <- NULL
  }
  shiny::tagList(clock_line(mark, band), info)
}

related_values <- function(row) {
  fields <- row$related[[1]]
  if (!length(fields)) return(NULL)
  if (row$metric == "pulse") return(pulse_summary(fields$pulse, row$days > 1L, row$input_unit))
  if (row$metric == "barroso") return(tags$details(class = "mc-related",
    tags$summary("All seven"), lapply(names(fields), function(key) {
      value <- fields[[key]]
      unit <- barroso_units[[key]]
      if (unit == "lx") unit <- row$input_unit
      tags$span(class = "mv-sub", field_name(barroso_fields, key), " \u00b7 ",
        if (is.finite(value)) paste(number_label(signif(value, 3)), if (unit != "index") unit else "")
        else "Undefined at zero mean")
    })))
  tags$span(class = "mv-sub", "Midpoint ", format(fields$midpoint, metric_clock_format(metric_epoch(row))))
}

result_body <- function(row, scale, label = result_label(row)) {
  measured <- is.finite(row$value)
  bar <- if (measured && row$unit %in% c("min", "person-min")) {
    maximum <- scale[[row$instance]]
    tags$span(class = "mv-track", `aria-hidden` = "true",
      tags$span(style = sprintf("width: %.3f%%", if (maximum > 0) row$value / maximum * 100 else 0)))
  }
  tags$div(class = if (measured) "mv-value" else "mv-note",
    tags$strong(label), bar,
    if (measured && (row$unit == "local time" || (row$metric == "window" && length(row$related[[1]]))))
      clock_strip(row),
    if (row$metric %in% c("barroso", "pulse") || (row$metric == "window" && row$field != "midpoint")) related_values(row),
    if (nzchar(row$reason)) tags$span(class = "mv-sub", row$reason),
    if (nzchar(row$diagnostic)) tags$details(class = "mc-related mv-warning",
      tags$summary("LightLogR warning or message"), tags$span(class = "mc-condition", row$diagnostic)))
}

result_cell <- function(row, scale, body = result_body(row, scale), header = FALSE, sortable = FALSE) {
  tags$td(tags$span(class = "mv-mobile", `aria-hidden` = if (!header) "true",
    result_heading(row, badge = header, sortable = sortable)), body)
}

partial_for_mean <- function(data) {
  data$daily & data$by_person & is.finite(data$value) &
    !is.na(data$recorded) & data$partial_input
}

mean_controls <- function(data, filter = "all") {
  daily <- data[data$daily & data$by_person, ]
  if (filter != "all") daily <- daily[daily$person == filter, ]
  partial <- any(partial_for_mean(daily))
  weight <- dplyr::n_distinct(daily$person) > 1L && any(is.finite(daily$value))
  if (weight && partial) "both" else if (weight) "weight" else if (partial) "complete" else "none"
}

# Describe the daily columns currently shown. The counts can differ by
# metric even when the Dashboard accepts the same dates for everyone.
weight_note <- function(data) {
  daily <- data[data$daily & data$by_person, ]
  if (dplyr::n_distinct(daily$person) < 2L || !any(is.finite(daily$value))) return(NULL)
  unit <- if (isTRUE(data$environment_sample[1])) "recording" else "person"
  note <- function(complete_only) {
    keep <- is.finite(daily$value)
    if (complete_only) keep <- keep & !partial_for_mean(daily)
    if (!any(keep)) return(tags$p(class = "mv-scale", "No complete daily results to average."))
    # Equal counts over the whole recording can conceal unequal numbers
    # of weekdays and weekends. Explain the active rule for each group.
    if (any(nzchar(daily$stratum))) return(shiny::tagList(
      metric_panel(ns = metrics_ns, "input.mean_weight !== 'days'",
        tags$p(class = "mv-scale", paste0("Each ", unit, "\u2019s mean counts once within each group."))),
      metric_panel(ns = metrics_ns, "input.mean_weight === 'days'",
        tags$p(class = "mv-scale", "Each eligible daily result counts once within its group."))))
    counts <- table(daily$person[keep], daily$instance[keep])
    clock <- daily$unit[keep] == "local time"
    balanced <- function(x) length(unique(x[x > 0])) == 1L
    if ("channel_days" %in% names(daily) && any(daily$reason == channel_absence)) {
      # A balanced table of eligible results can omit an entire source.
      available <- tapply(daily$reason != channel_absence, daily$instance, sum)
      if (ncol(counts) != length(available) || any(counts == 0L))
        return(tags$p(class = "mv-scale",
          "Contributors differ by metric. Only people and days with usable results enter each mean."))
      if (nrow(counts) == 1L && length(unique(available)) == 1L && length(unique(c(counts))) == 1L)
        return(tags$p(class = "mv-scale", paste0("One person contributes to each daily metric, with ",
          counts[1], " of ", available[1], if (available[1] == 1L) " applicable day." else " applicable days.",
          " Both weightings give the same means.")))
      unit <- "contributing person"
    }
    if (all(apply(counts, 2, balanced))) {
      n <- unique(as.integer(counts[counts > 0]))
      return(tags$p(class = "mv-scale",
        if (length(n) == 1L && all(counts > 0))
          paste(n, if (n == 1) "day" else "days", "per", unit, "for each daily metric.")
        else "Contributors have equal day counts within each metric.",
        if (all(n == 1) || nrow(counts) == 1 || !any(clock)) "Both weightings give the same means."
        else if (all(clock)) "Clock averages can still differ."
        else "Only clock averages can change."))
    }
    shiny::tagList(
      metric_panel(ns = metrics_ns, "input.mean_weight !== 'days'",
        tags$p(class = "mv-scale", paste0("Usable days vary. Each ", unit, "\u2019s daily mean counts once."))),
      metric_panel(ns = metrics_ns, "input.mean_weight === 'days'",
        tags$p(class = "mv-scale", "Usable days vary. Each daily result counts once.")))
  }
  if (!any(partial_for_mean(daily))) return(note(FALSE))
  shiny::tagList(metric_panel(ns = metrics_ns, "!input.complete_means", note(FALSE)),
                 metric_panel(ns = metrics_ns, "input.complete_means", note(TRUE)))
}

# Compute permutations in R from the unrounded values already shown in a
# sibling set. The browser only moves these rows, including their folds.
# Daily timestamps sort by local clock. Mean times already use local seconds.
metric_orders <- function(data, key, full = NULL, raw = FALSE) {
  ids <- unique(data[[key]])
  if (length(ids) < 2L) return(NULL)
  cards <- unique(data$instance)
  positions <- function(rows, by_day = FALSE) {
    stats::setNames(lapply(cards, function(card) {
      column <- rows[rows$instance == card, ]
      values <- if (raw) chart_number(column, column$zone[1]) else if (by_day) column$by_day else column$value
      values <- values[match(ids, column[[key]])]
      values[!is.finite(values)] <- NA_real_
      # Ties and unavailable entries retain their original relative order.
      list(high = order(-values, na.last = TRUE), low = order(values, na.last = TRUE))
    }), cards)
  }
  orders <- list(groups = positions(data))
  if (!is.null(data$by_day)) orders$days <- positions(data, TRUE)
  if (!is.null(full) && !identical(data, full)) {
    orders$complete <- positions(full)
    if (!is.null(full$by_day)) orders$completeDays <- positions(full, TRUE)
  }
  as.character(jsonlite::toJSON(orders))
}

metric_order_button <- function(row) {
  hint <- paste("Sort by", row$label, "\u00b7 Highest first")
  tags$button(type = "button", class = "mc-order", title = hint,
    `aria-label` = hint, `data-card` = row$instance, `data-number` = metric_number(row), `data-label` = row$label,
    row$label, tags$span(class = "mc-direction", `aria-hidden` = "true", "\u2195"))
}

# Original daily or participant results, including exclusions and diagnostics.
result_rows <- function(data, scale, caption, flat = FALSE) {
  columns <- data[!duplicated(data$instance), ]
  # In the flat view keep each result at its calculated grouping. Never
  # copy a recording-wide result into each of that recording's dates.
  data$row_key <- if (flat) paste(data$group_ref, data$group_key) else data$group_key
  groups <- split(seq_len(nrow(data)), factor(data$row_key, levels = unique(data$row_key)))
  daily <- !flat && data$daily[1] && data$by_person[1]
  multiple <- flat && length(unique(columns$measurement)) > 1L
  rows <- lapply(unname(groups), function(index) {
    values <- data[index, ]
    first <- values[1, ]
    tags$tr(
      tags$th(scope = "row", tags$strong(class = if (daily) "visually-hidden", short_person(first$person)),
        if (flat && nzchar(first$stratum)) tags$span(class = "mv-sub", first$stratum),
        if (isTRUE(first$can_visit))
          shiny::actionLink(metrics_ns(metric_day_id(first)),
            tags$span(`data-selected-group` = first$period, first$period), class = "mv-date",
            title = paste("Open", first$person, first$period, "in Visualize",
              if (first$metric == "mder") paste("using the numerator", first$numerator) else first$variable),
            icon = visualization_icon("graph-up"))
        else tags$span(class = "mv-date", first$period),
        if (nzchar(first$window)) tags$span(class = "mv-sub", first$window),
        if (!multiple) tags$span(class = "mv-sub", coverage_label(first),
          if (first$days > 1L && !is.na(first$recorded)) paste0(" \u00b7 ", first$included, "/", first$days, " person-days met the daily minimum"),
          if (any(values$status == "Observed only") ||
              (any(values$status == "Defined pairs") && first$recorded < first$days * 1440)) " \u00b7 Observed only"),
        if (!flat && any(partial_for_mean(values)))
          metric_panel(ns = metrics_ns, "input.complete_means", tags$span(class = "mv-sub", "Left out of means"))),
      lapply(match(columns$instance, values$instance), function(j) {
        if (is.na(j)) return(tags$td(tags$span(class = "mv-sub", "\u2014", title = "Different grouping")))
        if (!flat) return(result_cell(values[j, ], scale))
        tags$td(result_body(values[j, ], scale),
          if (multiple) tags$span(class = "mv-sub", coverage_label(values[j, ])))
      }))
  })
  if (flat) return(tags$div(class = "mc-flat-scroll", role = "region", tabindex = "0", `aria-label` = caption,
    tags$table(class = "mc-flat", style = sprintf("--mc-columns:%d", nrow(columns)),
      tags$caption(class = "visually-hidden", caption),
      tags$thead(tags$tr(tags$th(scope = "col", "Person and period",
        tags$span(class = "mc-order-state mv-sub", role = "status", "Original order")),
        lapply(seq_len(nrow(columns)), function(i) tags$th(scope = "col",
          result_heading(columns[i, ], sortable = length(groups) > 1L),
          if (multiple) tags$span(class = "mv-sub", columns$measurement[i]),
          if (length(unique(columns$group_ref)) > 1L) tags$span(class = "mv-sub", columns$grouping[i]))))),
      tags$tbody(`data-mc-orders` = metric_orders(data, "row_key", raw = TRUE), rows))))
  tags$table(class = if (daily) "mv-comparison mc-days" else "mv-comparison mc-records",
    tags$caption(class = "visually-hidden", caption),
    column_heads(columns, if (daily) "Local date" else "Person and period", hidden = TRUE),
    tags$tbody(`data-mc-orders` = metric_orders(data, "group_key", raw = TRUE), rows))
}

# Seconds since local midnight are used for display, never as linear data.
# For the second level the inputs are already local seconds on a 24 h clock.
mean_clock_seconds <- function(values, zone = "UTC", seconds = FALSE) {
  values <- values[is.finite(values)]
  if (!length(values)) return(NA_real_)
  if (!seconds) {
    time <- as.POSIXlt(values, origin = "1970-01-01", tz = zone)
    values <- time$hour * 3600 + time$min * 60 + time$sec
  }
  direction <- mean(exp(2i * pi * values / 86400))
  if (Mod(direction) < sqrt(.Machine$double.eps)) return(NA_real_)
  (Arg(direction) * 86400 / (2 * pi)) %% 86400
}

valid_mean <- function(values) {
  if (any(is.finite(values))) mean(values[is.finite(values)]) else NA_real_
}

# Surface a shared reason even before a table is opened. Mixed cases keep
# their individual explanations in the participant or date rows.
common_reason <- function(reason) {
  if (length(unique(reason)) == 1L) reason[1] else ""
}

# One vote per available result within a person. Keep dates in the denominator
# even when a metric needs more observations than the Dashboard does.
person_means <- function(data, complete_only = FALSE) {
  data$omitted <- complete_only & partial_for_mean(data)
  data$value[data$omitted] <- NA_real_
  data |>
    dplyr::summarise(
      clock = dplyr::first(.data$unit) == "local time",
      days = sum(.data$reason != channel_absence), available = sum(is.finite(.data$value)),
      partial = sum(is.finite(.data$value) & .data$partial_input, na.rm = TRUE),
      shorter = sum(.data$status == "Fewer complete days"),
      skipped = sum(.data$omitted), warnings = sum(nzchar(.data$diagnostic)), missing = common_reason(.data$reason),
      value = if (.data$clock) mean_clock_seconds(.data$value, dplyr::first(.data$zone)) else valid_mean(.data$value),
      .by = c("person", "instance"))
}

daily_means <- function(data, complete_only = FALSE) {
  people <- person_means(data, complete_only)
  # Equal per day uses the original clock directions, including their spread.
  # Weighting the participant angles by day count would give different results.
  eligible <- if (complete_only) data[!partial_for_mean(data), ] else data
  results <- split(eligible$value, eligible$instance)
  overall <- people |>
    dplyr::summarise(
      by_day = if (dplyr::first(.data$clock))
        mean_clock_seconds(results[[dplyr::first(.data$instance)]], data$zone[1]) else
        valid_mean(results[[dplyr::first(.data$instance)]]),
      contributors = sum(is.finite(.data$value)), people = sum(.data$days > 0L),
      cancelled = sum(.data$available > 0 & !is.finite(.data$value)),
      value = if (dplyr::first(.data$clock)) mean_clock_seconds(.data$value, seconds = TRUE) else valid_mean(.data$value),
      days = sum(.data$days), available = sum(.data$available), partial = sum(.data$partial), shorter = sum(.data$shorter),
      skipped = sum(.data$skipped), warnings = sum(.data$warnings), missing = common_reason(.data$missing), .by = "instance")
  list(people = people, overall = overall)
}

# Each recording already has one result. These means describe participants,
# never a joined timeline. Daily weighting cannot change them.
record_means <- function(data) {
  data |>
    dplyr::summarise(
      people = sum(.data$reason != channel_absence), contributors = sum(is.finite(.data$value)),
      available = .data$contributors, skipped = 0L,
      partial = sum(.data$partial_input & is.finite(.data$value), na.rm = TRUE),
      shorter = sum(.data$status == "Fewer complete days"), warnings = sum(nzchar(.data$diagnostic)),
      missing = common_reason(.data$reason),
      value = if (dplyr::first(.data$unit) == "local time")
        mean_clock_seconds(.data$value, dplyr::first(.data$zone)) else valid_mean(.data$value),
      .by = "instance")
}

mean_body <- function(column, summary, scale, single = FALSE, by_day = FALSE) {
  clock <- column$unit == "local time"
  record <- !column$daily && column$by_person
  column$value <- if (by_day) summary$by_day else summary$value
  column$related <- list(NULL)
  column$diagnostic <- ""
  contributors <- paste0(summary$contributors, "/", summary$people,
    if (isTRUE(column$environment_sample)) " recordings" else " people")
  count <- if (record) contributors else
    paste0(summary$available, "/", summary$days, " days")
  column$reason <- paste(c(
    if (!identical(summary$missing, channel_absence) && (record || single || clock || summary$available < summary$days)) count,
    if (!summary$available && !summary$skipped) {
      if (nzchar(summary$missing)) summary$missing else if (record) "See recordings" else "See dates"
    },
    if (!record && !by_day && length(summary$people) && summary$contributors < summary$people)
      contributors,
    if (summary$partial) paste(summary$partial, if (record) "with partial days" else "partial included"),
    if (summary$skipped) paste(summary$skipped, "partial omitted"),
    if (summary$shorter) paste(summary$shorter, "with fewer full days"),
    if (summary$warnings) if (record) "See participant warnings" else "See daily warnings"), collapse = " \u00b7 ")
  missing <- if (summary$skipped) "No complete results" else "No value"
  if (clock) {
    seconds <- column$metric %in% c("mean", "centroid") || isTRUE(metric_epoch(column) %% 60 != 0)
    step <- if (seconds) 1 else 60
    time <- (round(column$value / step) * step) %% 86400
    label <- if (is.finite(time)) substr(format(as.POSIXct(time, origin = "1970-01-01", tz = "UTC"), "%H:%M:%S"), 1, if (seconds) 8 else 5) else
      if (summary$available) "Times cancel out" else missing
    return(tags$div(class = if (is.finite(time)) "mv-value" else "mv-note",
      tags$strong(label), if (is.finite(time)) clock_line(time / 60),
      tags$span(class = "mv-sub", column$reason)))
  }
  label <- if (is.finite(column$value)) result_label(column, average = TRUE) else missing
  result_body(column, scale, label)
}
daily_coverage_note <- function(dates, minimum) {
  if ("reason" %in% names(dates)) dates <- dates[dates$reason != channel_absence, , drop = FALSE]
  if (anyNA(dates$recorded) || !any(dates$recorded > 0)) return(NULL)
  partial <- dates$partial_input
  if (!any(partial)) return(NULL)
  days <- function(n, kind) paste(n, kind, if (n == 1) "day" else "days")
  if (length(dates$metric) && all(dates$metric %in% response_metrics))
    return(tags$p(class = "mv-scale", tags$strong(days(sum(!partial), "complete")),
      " \u00b7 ", days(sum(partial), "incomplete"), " skipped. Both measurements are required at every scheduled time."))
  met <- sum(partial & dates$included > 0)
  below <- sum(partial & dates$status == "Excluded")
  unknown <- sum(partial) - met - below
  rule <- paste0("the ", minimum, "% minimum")
  detail <- c(
    if (met) paste(days(met, "partial"), "met", rule),
    if (below) paste(days(below, "partial"), "fell below", if (met) "it" else rule),
    if (unknown) paste(days(unknown, "partial"), "could not be assessed"))
  tags$p(class = "mv-scale", tags$strong(days(sum(!partial), "complete")), " \u00b7 ",
         paste(detail, collapse = " \u00b7 "))
}

# Toggle the cells in place so the current rows and keyboard focus survive.
mean_cells <- function(columns, rows, full, scale, single = FALSE, header = FALSE, sortable = FALSE) {
  lapply(seq_len(nrow(columns)), function(i) {
    column <- columns[i, ]
    render <- function(row) {
      body <- mean_body(column, row, scale, single)
      if (is.null(row$by_day)) return(body)
      shiny::tagList(
        metric_panel(ns = metrics_ns, "input.mean_weight !== 'days'", body),
        metric_panel(ns = metrics_ns, "input.mean_weight === 'days'",
          mean_body(column, row, scale, single, by_day = TRUE)))
    }
    row <- rows[rows$instance == column$instance, ]
    body <- render(row)
    if (row$partial && !is.null(full)) {
      kept <- full[full$instance == column$instance, ]
      body <- shiny::tagList(
        metric_panel(ns = metrics_ns, "!input.complete_means", body),
        metric_panel(ns = metrics_ns, "input.complete_means", render(kept)))
    }
    result_cell(column, scale, body, header, sortable)
  })
}

column_heads <- function(columns, label, hidden = FALSE, sortable = FALSE) {
  tags$thead(class = if (hidden) "visually-hidden",
    tags$tr(tags$th(scope = "col", label,
      if (sortable) tags$span(class = "mc-order-state mv-sub", role = "status", "Original order")),
      lapply(seq_len(nrow(columns)), function(i)
        tags$th(scope = "col", result_heading(columns[i, ], badge = !hidden, sortable = sortable)))))
}

# Bootstrap gives immediate keyboard and pointer feedback. A Shiny action
# button starts at 1 for open, 0 for closed. Its parity restores the fold.
fold_button <- function(key, open, label, hint, description) {
  tags$button(type = "button", class = "sum-fold action-button", id = metrics_ns(paste0("fold_", key)),
    `data-val` = as.integer(open), `data-bs-toggle` = "collapse", `data-bs-target` = paste0("#", metrics_ns(paste0("body_", key))),
    `aria-controls` = metrics_ns(paste0("body_", key)), `aria-expanded` = if (open) "true" else "false",
    tags$span(class = "sum-chevron", `aria-hidden` = "true"), label,
    tags$span(class = "mc-day-count", hint), tags$span(class = "visually-hidden", description))
}

fold_body <- function(key, open, contents) {
  tags$div(id = metrics_ns(paste0("body_", key)), class = if (open) "collapse show" else "collapse", contents)
}

participant_rows <- function(data, columns, means, complete, scale, key, fold) {
  people <- unique(data$person)
  branches <- lapply(people, function(id) {
    daily <- data[data$person == id, ]
    rows <- means[means$person == id, ]
    person <- short_person(id)
    target <- paste(key, grouping_hash(id), sep = "_")
    open <- fold(target, FALSE)
    # Keep a participant and the associated dates in a single row group.
    tags$tbody(
      tags$tr(class = "mc-person", tags$th(scope = "row",
        fold_button(target, open, tags$strong(person), paste(rows$days[1], "days"), "Show or hide dates")),
        mean_cells(columns, rows, complete[complete$person == id, ], scale)),
      tags$tr(class = "mc-nested", tags$td(colspan = nrow(columns) + 1L,
        fold_body(target, open, result_rows(daily, scale, paste("Daily results for", person))))))
  })
  tags$table(class = "mv-comparison mc-means mc-people",
    `data-mc-orders` = metric_orders(means, "person", complete),
    tags$caption(class = "visually-hidden", "Participant means with daily results"),
    column_heads(columns, "Participant", hidden = TRUE), branches)
}

mean_time_note <- "Within a group LightLogR averages qualifying timestamps, including their dates. The result can fall between readings."
coverage_rule <- function(minimum, metrics = character()) {
  responses <- metrics %in% response_metrics
  if (!any(responses)) return(paste0("Minimum daily coverage ", minimum, "%"))
  paste0("Responses require complete 24-hour days of paired readings",
    if (!all(responses)) paste0(" \u00b7 Other metrics start with the ", minimum, "% Dashboard minimum"))
}
default_fold <- function(key, initial) initial

# Both the summary cells and their display order use these same results.
metric_summary <- function(data) {
  single <- length(unique(data$person)) == 1L
  if (data$daily[1] && data$by_person[1]) {
    summarise <- function(full) {
      if (!single) return(daily_means(data, full))
      people <- person_means(data, full)
      list(people = people, overall = people)
    }
    all <- summarise(FALSE)
    full <- if (any(partial_for_mean(data))) summarise(TRUE) else all
    return(list(rows = all$overall, full = full$overall, people = all$people, kept = full$people))
  }
  if (data$by_person[1] && !single) return(list(rows = record_means(data)))
  # A single recording or pooled group has one original result per metric.
  list(rows = data[!duplicated(data$instance), ], raw = TRUE)
}

metric_group_orders <- function(summaries) {
  if (length(summaries) < 2L) return(NULL)
  collect <- function(full) {
    do.call(rbind, lapply(seq_along(summaries), function(i) {
      s <- summaries[[i]]
      row <- if (full && !is.null(s$full)) s$full else s$rows
      value <- row$value
      if (isTRUE(s$raw)) {
        clock <- row$unit == "local time"
        if (any(clock)) value[clock] <- chart_number(row[clock, ], row$zone[1])
      }
      data.frame(group = i, instance = row$instance, value = value, by_day = row$by_day %||% value)
    }))
  }
  metric_orders(collect(FALSE), "group", collect(TRUE))
}

# Do not label every selected person or date as part of the mean.
# Complete-day filters use the same summaries as their result cells.
metric_day_hint <- function(rows, ids) {
  days <- unique(rows$days)
  if (length(days) != 1L) return("Applicable dates vary by metric")
  if (!days) return(paste(if (length(ids) == 1L) short_person(ids) else "Selection", "\u00b7 No channel"))
  n <- unique(rows[["contributors"]] %||% as.integer(rows$available > 0L))
  who <- if (length(n) == 1L) paste(n, if (n == 1L) "contributor" else "contributors") else
    "Contributors vary by metric"
  used <- unique(rows$available)
  period <- paste(days, if (days == 1L) "applicable day" else "applicable days")
  if (length(used) == 1L) period <- paste(used, "of", period)
  if (length(ids) == 1L) who <- paste(short_person(ids), who, sep = " \u00b7 ")
  paste(who, period, sep = " \u00b7 ")
}

metric_comparison <- function(data, scale, heading, minimum, key = "table", fold = default_fold,
                              start_open = TRUE, mount = NULL, branches = NULL, label = "Overall",
                              summary = metric_summary(data), sortable = FALSE) {
  columns <- data[!duplicated(data$instance), ]
  daily <- data$daily[1] && data$by_person[1]
  pooled <- !data$by_person[1]
  ids <- unique(data$person)
  single <- length(ids) == 1L
  sample <- isTRUE(data$environment_sample[1])
  units <- if (sample) "recordings" else "people"
  dates <- data[data$instance == columns$instance[1], ]
  open <- fold(key, start_open)
  if (daily) {
    totals <- mean_cells(columns, summary$rows, summary$full, scale, single, header = TRUE, sortable = sortable)
    hint <- if (single) paste(short_person(ids), "\u00b7 Daily mean") else paste(length(ids), units, "\u00b7", nrow(dates), "days")
    if ("channel_days" %in% names(data)) {
      hint <- metric_day_hint(summary$rows, ids)
      kept <- metric_day_hint(summary$full, ids)
      if (!identical(kept, hint)) hint <- shiny::tagList(
        metric_panel(ns = metrics_ns, "!input.complete_means", hint),
        metric_panel(ns = metrics_ns, "input.complete_means", kept))
    }
  } else if (pooled || single) {
    # Already one result per card. Keep its values, units and period intact.
    totals <- lapply(seq_len(nrow(columns)), function(i)
      result_cell(columns[i, ], scale, header = TRUE, sortable = sortable))
    hint <- if (pooled) paste("Group result \u00b7", columns$period[1]) else paste(short_person(ids), "\u00b7 Recording")
  } else {
    totals <- mean_cells(columns, summary$rows, NULL, scale, header = TRUE, sortable = sortable)
    hint <- paste(length(ids), units, "\u00b7 Mean")
    if ("channel_days" %in% names(data)) {
      n <- unique(summary$rows$contributors)
      hint <- if (length(n) == 1L) paste(n, if (n == 1L) "contributor" else "contributors") else
        "Contributors vary by metric"
    }
  }
  detail <- function() {
    if (!is.null(branches)) return(branches)
    shiny::tagList(
      if (daily) daily_coverage_note(dates, minimum),
      if (any(data$metric == "mean")) tags$p(class = "mv-scale", mean_time_note),
      if (any(data$unit == "local time" | data$metric == "window"))
        tags$p(class = "mv-scale", if (any(data$metric == "window"))
          "Clock scale \u00b7 midnight to midnight. The dot marks the time or window midpoint. The band spans the first through last included reading."
          else "Clock scale \u00b7 midnight to midnight. The dot marks the time."),
      if (any(data$unit == "local time") && (daily || !single))
        tags$p(class = "mv-scale", "Clock times use a circular mean. For example, 23:55 and 00:05 average to midnight."),
      if (any(data$metric %in% c("stability", "variability")))
        tags$p(class = "mv-scale", "Rhythm indices use at least two consecutive complete days per series. Both are unitless."),
      if (daily && !single) shiny::tagList(
        tags$p(class = "mv-scale", if (sample) "Open a recording to see the dates behind its daily mean."
          else "Each person\u2019s row shows their daily mean. Open a person to see the dates."),
        participant_rows(data, columns, summary$people, summary$kept, scale, key, fold))
      else result_rows(data, scale, if (daily) "Daily results" else "Results by recording"),
      duration_note(data))
  }
  target <- paste("Show or hide", if (!is.null(branches)) "groups" else if (daily && single) "dates" else if (pooled || single) "recording details" else
    if (sample) "recordings" else "participants", "for", paste(metric_number(columns), collapse = ", "))
  tags$section(class = "mv-section",
    if (!is.null(heading)) tags$h3(heading, " \u00b7 ", data$grouping[1]),
    tags$table(class = paste("mv-comparison mc-means mc-top", if (is.null(heading)) "mc-group" else "mc-total"),
      tags$caption(class = "visually-hidden", paste(label, "results for", paste(columns$label, collapse = ", "))),
      column_heads(columns, if (daily) "Daily mean" else if (pooled || single) "Recording" else
        if (sample) "Mean per recording" else "Mean per person",
        hidden = is.null(heading), sortable = sortable),
      tags$tbody(tags$tr(class = "mc-overall", `aria-live` = "polite", `aria-atomic` = "true",
        tags$th(scope = "row", fold_button(key, open,
          tags$strong(class = "mc-overall-label", sub("^Weekday/weekend \u00b7 ", "", label)), hint, target)),
        totals))),
    fold_body(key, open, if (is.null(mount)) detail() else mount(key, detail)))
}
metric_example_note <- paste("Each example uses one saved group.",
  "Row numbers refer to the prepared data in its original order.",
  "Sampling intervals can differ between participant series.")

metric_example_sampling <- function(row) {
  epoch <- metric_epoch(row)
  if (is.finite(epoch)) paste("Sampling", metric_interval_label(epoch)) else "Mixed sampling intervals"
}

# These are single-group examples. Export must rebuild groups from the
# recipe and measure each recording's interval before selecting eligible rows.
metric_sample_code <- function(row) {
  index <- row$input_index[[1]]
  runs <- split(index, cumsum(c(TRUE, diff(index) != 1L)))
  pieces <- vapply(runs, function(x) paste(unique(c(x[1], utils::tail(x, 1))), collapse = ":"), "")
  quote_string <- function(x) encodeString(x, quote = '"')
  epochs <- row$epoch_by_person[[1]]
  paste0("library(dplyr)\nx <- ungroup(prepared)[c(", paste(pieces, collapse = ", "), "), , drop = FALSE]\n",
    "x$Datetime <- lubridate::with_tz(x$Datetime, ", quote_string(row$zone), ")\n",
    if (length(epochs)) paste0("intervals <- setNames(c(", paste(epochs, collapse = ", "), "), c(",
      paste(quote_string(names(epochs)), collapse = ", "), "))\nx$step_seconds <- intervals[as.character(x$Id)]\n"),
    if (!row$metric %in% c("mder", response_metrics)) paste0("x$reading <- x[[", quote_string(row$variable), "]]\n") else
      paste0("numerator <- x[[", quote_string(row$numerator), "]]\n",
        "denominator <- x[[", quote_string(row$denominator), "]]\n"))
}

# One real, eligible example per distinct measurement and grouping.
card_example <- function(run, data) {
  success <- data[is.finite(data$value), ]
  if (!nrow(success)) return(tags$p("No eligible values in this section. See the reasons above."))
  rows <- success[success$group_key == success$group_key[1], ]
  person <- rows$person[1]
  x <- "reading"
  expr <- vapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    epoch <- metric_epoch(row)
    value <- format(row$setting, digits = 12, scientific = FALSE, trim = TRUE)
    direction <- if (row$comparison == "below") "below" else "above"
    threshold <- if (row$comparison == "between")
      sprintf("c(%s, %s)", value, format(row$upper, digits = 12, scientific = FALSE)) else value
    seconds <- if (is.finite(epoch)) paste0("rep(", epoch, ", n())") else "step_seconds"
    fn <- switch(row$metric,
      minutes = if (!is.finite(epoch)) {
        hit <- switch(row$comparison, above = paste("reading >=", value), below = paste("reading <=", value),
          between = paste("reading >=", value, "& reading <", row$upper))
        sprintf("sum(step_seconds[%s]) / 60", hit)
      } else sprintf('as.numeric(LightLogR::duration_above_threshold(
    %s, Datetime, "%s", %s, epoch = "%s sec"), units = "minutes")', x, direction, threshold, epoch),
      level = if (!is.finite(epoch) || !whole_intervals(row$setting * 3600, epoch))
        sprintf("{\n    ranked <- order(reading, decreasing = %s)\n    reading[ranked][which(cumsum(%s[ranked]) >= %s * 3600)[1]]\n  }",
          direction == "above", seconds, value) else sprintf('LightLogR::threshold_for_duration(
    %s, Datetime, "%s hours", "%s", epoch = "%s sec")', x, value, direction, epoch),
      first = , mean = , last = sprintf('LightLogR::timing_above_threshold(
    %s, Datetime, "%s", %s)$%s', x, direction, threshold, row$metric),
      spell = sprintf('as.numeric(LightLogR::period_above_threshold(
    %s, Datetime, "%s", %s, epoch = "%s sec"), units = "minutes")', x, direction, threshold, epoch),
      half = sprintf("LightLogR::midpointCE(%s, Datetime)", x),
      centroid = sprintf('LightLogR::centroidLE(%s, Datetime, bin.size = %s)', x,
        if (row$setting == 1) "NULL" else sprintf('"%s minutes"', value)),
      window = {
        light <- if (row$light_scale == "log") sprintf("LightLogR::log_zero_inflated(%s)", x) else x
        expr <- sprintf('LightLogR::bright_dark_period(
    %s, Datetime, "%s", "%s hours", epoch = "%s sec", loop = %s)$%s',
          light, row$period_type, value, epoch, row$wrap, row$field)
        if (row$light_scale == "log" && row$field == "mean")
          sprintf("LightLogR::exp_zero_inflated(%s)", expr) else expr
      },
      barroso = {
        expr <- sprintf('LightLogR::barroso_lighting_metrics(%s, Datetime, epoch = "%s sec")$%s', x, epoch, row$field)
        if (row$unit == "min") sprintf('as.numeric(%s, units = "minutes")', expr) else expr
      },
      stability = sprintf("LightLogR::interdaily_stability(%s, Datetime)", x),
      variability = sprintf("LightLogR::intradaily_variability(%s, Datetime)", x),
      disparity = sprintf("LightLogR::disparity_index(%s)", x),
      recorded = if (is.finite(epoch)) sprintf("n() * %s / 60", epoch) else "sum(step_seconds) / 60",
      cross = sprintf("LightLogR::frequency_crossing_threshold(%s, %s)", x, value),
      dose = sprintf('LightLogR::dose(%s, Datetime, epoch = "%s sec")', x, epoch),
      mder = "median(.env$numerator[.env$denominator != 0] / .env$denominator[.env$denominator != 0])")
    paste0("  ", metric_number(row), " = ", fn)
  }, character(1))
  code <- paste0(metric_sample_code(rows[1, ]), "x |> summarise(\n", paste(expr, collapse = ",\n"), "\n)")
  tags$div(tags$p(paste0(person, " \u00b7 ", metric_period_label(rows)[1], " \u00b7 ", rows$grouping[1],
    " \u00b7 ", rows$measurement[1], " \u00b7 ", metric_example_sampling(rows[1, ]), ". These dates passed coverage. ",
    paste(paste(metric_number(rows), rows$label, sep = " = "), collapse = ", "), ".")),
    tags$pre(tabindex = "0", tags$code(code)))
}

card_detail <- function(run, data) {
  tags$div(
    tags$p("LightLogR ", run$version, " \u00b7 ", run$zone,
      " \u00b7 revision ", run$revision, " \u00b7 ", coverage_rule(run$minimum, data$metric), "."),
    tags$p("Registry ", run$registry, " \u00b7 Prepared data fingerprint ", tags$code(run$binding$prepared_checksum)),
    tags$div(class = "mv-detail-scroll", role = "region", tabindex = "0",
      `aria-label` = "One row per metric and group, scroll for details",
      tags$table(class = "mv-detail",
        tags$thead(tags$tr(lapply(c("Person", "Period", "ID", "Label", "Inputs", "Function or formula",
          "Setting", "Grouping choice", "Grouping", "Interval", "Readings used", "Value", "Unit", "Status", "Reason or condition"), tags$th))),
        tags$tbody(lapply(seq_len(nrow(data)), function(i) {
          row <- data[i, ]
          variables <- if (row$metric %in% response_metrics) response_measurement(row) else if (row$metric == "mder")
            paste(if (nzchar(row$numerator)) row$numerator else "Unassigned", "/",
                  if (nzchar(row$denominator)) row$denominator else "Unassigned") else row$variable
          tags$tr(lapply(c(row$person, metric_period_label(row), metric_number(row), row$label, variables, row$function_name,
            metric_setting(row), row$group_mode, row$grouping,
            if (is.na(row$epoch)) "Mixed" else metric_interval_label(row$epoch), row$used, result_label(row, TRUE),
            row$unit, row$status, paste(row$reason, row$diagnostic)), tags$td))
        })))))
}

# Independent date and hour selectors keep long recordings manageable.
pair_dates <- function(rows) paste(short_person(rows$Id), format(rows$date, "%d %b %Y"), sep = " \u00b7 ")
pair_hours <- function(rows) paste(pair_dates(rows), format(rows$Datetime, "%H:00"), sep = " \u00b7 ")

pair_detail <- function(run, data) {
  good <- data[data$metric == "mder" & is.finite(data$value), ]
  if (!nrow(good)) return(NULL)
  cards <- unique(good$instance)
  dates <- lapply(cards, function(id) {
    x <- run$pairs[[id]]
    rows <- good[good$instance == id, ]
    x <- x[x$pass & (!rows$by_person[1] | x$Id %in% rows$person), ]
    days <- pair_dates(unique(x[c("Id", "date")]))
    stats::setNames(paste(id, days, sep = " \u00b7 "), paste(metric_number(rows)[1], days, sep = " \u00b7 "))
  })
  picker <- {
    tags$div(class = "mc-pair-select",
      card_select(metrics_ns("pair_day"), "Card, person and date", unlist(dates)),
      card_select(metrics_ns("pair_hour"), "Local hour", sprintf("%02d:00", 0:23)))
  }
  tags$details(tags$summary("Ratios by reading"),
    tags$p("Each ratio divides the two selected readings at the same timestamp. The table above gives the median of defined ratios. Very small denominators can make the ratio sensitive to noise."),
    picker,
    if (any(good$epoch < 60, na.rm = TRUE)) card_select(metrics_ns("pair_minute"), "Minute within hour",
      sprintf("%02d", 0:59)),
    shiny::uiOutput(metrics_ns("minute_values")))
}

minute_table <- function(pairs, hour, day = NULL, minute = NULL, labels = c("Numerator", "Denominator")) {
  available <- pairs[pairs$pass, ]
  if (!is.null(day)) {
    available <- available[pair_dates(available) == day, ]
    if (!nrow(available)) return(NULL)
    hour <- paste(day, hour, sep = " \u00b7 ")
  }
  rows <- available[pair_hours(available) == hour, ]
  if (!is.null(day) && !nrow(rows)) return(tags$p(class = "mv-scale", role = "status",
    "No recording in this hour. On this date readings run from ",
    format(min(available$Datetime), "%H:%M"), " through ", format(max(available$Datetime), "%H:%M.")))
  if (!nrow(rows)) return(NULL)
  epoch <- metric_epoch(rows)
  clock <- metric_clock_format(epoch)
  if (epoch < 60 && isTRUE(minute %in% sprintf("%02d", 0:59))) {
    rows <- rows[format(rows$Datetime, "%M") == minute, ]
    if (!nrow(rows)) return(tags$p("No readings in the selected minute."))
  }
  tags$div(class = "mv-detail-scroll mc-ratio-scroll", role = "region", tabindex = "0",
    `aria-label` = "Observed ratios for this hour",
    tags$p(class = "mv-scale", nrow(rows), " timestamps \u00b7 ", metric_interval_label(epoch), " intervals"),
    tags$table(class = "mv-detail",
      tags$thead(tags$tr(lapply(c("Local time", "Ratio", labels), function(x) tags$th(scope = "col", x)))),
      tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
        r <- rows[i, ]
        ratio <- if (is.finite(r$ratio)) signif(r$ratio, 6) else
          if (!is.finite(r$reading)) "Missing pair" else "Undefined \u00b7 zero denominator"
        tags$tr(lapply(c(format(r$Datetime, clock), ratio, signif(r$reading, 6),
                         signif(r$photopic, 6)), tags$td))
      }))))
}

comparison_pages <- function(data) {
  cards <- data[!duplicated(data$instance), ]
  if (nrow(cards) <= 6L) return(list(all = cards$instance))
  # Keep comparable scopes together and leave room for window endpoints.
  group <- paste(cards$grouping, cards$variable, cards$numerator, cards$denominator,
                 cards$metric == "window", cards$metric == "ema")
  blocks <- split(cards, factor(group, levels = unique(group)))
  pages <- list()
  for (block in blocks) {
    width <- if (block$metric[1] == "window") 2L else 3L
    for (ids in split(block$instance, ceiling(seq_len(nrow(block)) / width)))
      pages[[ids[1]]] <- ids
  }
  pages
}

table_group <- function(data) {
  paste(data$variable, data$grouping,
    data$metric %in% response_metrics,
    ifelse(data$metric %in% c("mder",response_metrics), paste(data$numerator, data$denominator), ""))
}

# The shared left column describes the same observations for every metric.
# Use the completed calculation even when a different draft is being edited.
focus_options <- function(run, ids) {
  data <- run$results
  columns <- data[!duplicated(data$instance), ]
  anchor <- match(ids[1], columns$instance)
  reason <- rep("", nrow(columns))
  if (length(ids)) {
    selected <- columns$instance %in% ids
    traces <- columns$metric %in% trace_metrics
    reason[table_group(columns) != table_group(columns)[anchor]] <- "Different input"
    reason[columns$group_ref != columns$group_ref[anchor]] <- "Different groups"
    # A continuous trace can be viewed on a daily clock. A scalar
    # comparison still requires the same calculation groups throughout.
    if (all(traces[selected])) {
      common <- columns$timeline_ref == columns$timeline_ref[anchor] &
        columns$variable == columns$variable[anchor]
      reason[traces & common] <- ""
      if ("ema" %in% columns$metric[selected] || length(unique(columns$group_ref[selected])) > 1L)
        reason[!traces & reason == ""] <- "No timeline"
    } else reason[columns$metric == "ema" & reason == ""] <- "Series only"
    if (length(ids) == 3L) reason[reason == "" & !columns$instance %in% ids] <- "3 selected"
  }
  data.frame(instance = columns$instance, reason, enabled = !nzchar(reason))
}

keep_focus <- function(run, ids) {
  current <- intersect(ids, run$specs$instance)
  if (!length(current)) return(character())
  kept <- current[1]
  for (id in current[-1]) {
    choices <- focus_options(run, kept)
    if (id %in% choices$instance[choices$enabled]) kept <- c(kept, id)
  }
  kept
}

duration_note <- function(data) {
  if (any(data$unit %in% c("min", "person-min") & is.finite(data$value)))
    tags$p(class = "mv-scale", "Each duration bar runs from zero to that metric\u2019s highest result in this selection.",
      if (any(data$metric == "minutes")) " For time by level, 0 min means no observed reading met the condition.")
}

duration_scales <- function(data) {
  rows <- data[data$unit %in% c("min", "person-min"), ]
  vapply(split(rows$value, rows$instance), function(x) max(c(0, x[is.finite(x)])), numeric(1))
}

metric_channel_notes <- function(data) {
  if (is.null(data$channel_days) || !nrow(data)) return(NULL)
  notes <- vapply(split(data, data$instance), function(rows) {
    days <- dplyr::bind_rows(rows$channel_days) |>
      dplyr::summarise(applies = any(.data$applies), contributes = any(.data$contributes),
        .by = c("Id", "date"))
    paste(rows$measurement[1], "\u00b7", channel_counts(days$Id, days$applies, days$contributes),
      if (!any(days$applies)) "Change the measurement or participant filter.")
  }, "")
  lapply(unique(notes), function(note) tags$p(class = "mv-scale", note))
}

card_results <- function(run, filter, fold = default_fold,
                         linked = run$specs$instance, mount = NULL, can_visit = FALSE, flat = FALSE) {
  data <- run$results
  reused <- if (is.null(run$outcomes)) run$reused else
    run$outcomes$instance[run$outcomes$outcome == "reused"]
  data$can_visit <- can_visit & metric_day_ok(data, run$variables)
  if (nrow(data)) data$environment_sample <- isTRUE(run$environment_sample)
  data$linked <- data$instance %in% linked
  if (filter != "all") data <- data[data$person == filter | !data$by_person, ]
  max_duration <- duration_scales(data)
  # Keep different input definitions or grouping scopes in distinct tables.
  all_rows <- data
  series <- data[data$metric == "ema", ]
  data <- data[data$metric != "ema", ]
  partition <- table_group(data)
  sections <- split(data, factor(partition, levels = unique(partition)))
  blocks <- comparison_pages(data)
  if (length(blocks) == 1L) {
    blocks <- do.call(c, unname(lapply(sections, function(section) {
      ids <- unique(section$instance)
      split(ids, ceiling(seq_along(ids) / 3))
    })))
  }
  tags$div(class = "mv-computed",
    if (isTRUE(run$environment_sample) && filter == "all" && !flat &&
        all(c("Environment", "Participant") %in% data$person))
      tags$p(class = "mv-scale", "Overall combines the Environment and Participant recordings. Choose Participant to see personal exposure alone."),
    if (length(run$empty)) tags$p(class = "mv-warning", "No prepared observations in ", paste(run$empty, collapse = ", ")),
    if (nrow(data) && !flat) weight_note(data),
    metric_channel_notes(data),
    tags$p(class = "mv-basis", paste(run$zone, paste("revision", run$revision),
      paste(metric_interval_label(sort(unique(run$intervals))), collapse = ", "), coverage_rule(run$minimum, all_rows$metric), sep = " \u00b7 ")),
    if (length(run$excluded_files)) tags$p(class = "mv-scale", "Recordings excluded from this calculation \u00b7 ",
      paste(run$excluded_files, collapse = ", ")),
    if (filter != "all" && any(!all_rows$by_person)) tags$p(class = "mv-warning", "Groups without a participant key keep all their participants."),
    if (any(data$metric %in% trace_metrics)) tags$p(class = "mv-scale",
      "Open Timeline to inspect events and individual readings."),
    if (flat && nrow(data)) tags$div(class = "mc-order-scope", `data-mc-scope` = metrics_ns("flat"),
      if (length(unique(data$measurement)) == 1L) tags$h3(data$measurement[1]),
      if (length(unique(data$group_ref)) > 1L)
        tags$p(class = "mv-scale", "A dash marks a result calculated for a different grouping."),
      result_rows(data, max_duration, "All individual metric results", flat = TRUE), duration_note(data))
    else lapply(blocks, function(ids) {
      section <- data[data$instance %in% ids, ]
      title <- section$measurement[1]
      if (section$pooled[1] && section$n_people[1] > 1L) title <- paste(title, "\u00b7 All prepared participants")
      key <- if (length(blocks) > 1L) paste0(run$table_mode %||% "overview", "_", ids[1])
        else run$table_mode %||% paste0("overview_", ids[1])
      strata <- unique(section$stratum)
      # Only combine disjoint participant-days. An hour or time window
      # must never get the same weight as a full daily result.
      nested <- length(strata) > 1L && section$daily[1] && section$by_person[1] &&
        !anyDuplicated(section[c("person", "instance", "date")])
      separate_dates <- !section$by_person[1] && section$daily[1]
      by <- if (separate_dates) section$group_key else section$stratum
      keys <- if (separate_dates) unique(by[order(match(section$stratum, strata))]) else strata
      parts <- split(section, factor(by, levels = keys))
      summaries <- lapply(parts, metric_summary)
      sortable <- length(unique(section$group_key)) > 1L
      groups <- lapply(seq_along(parts), function(i) {
        part <- parts[[i]]
        stratum <- part$stratum[1]
        label <- if (nzchar(stratum)) paste(title, stratum, sep = " \u00b7 ") else title
        if (separate_dates) label <- paste(label, part$period[1], sep = " \u00b7 ")
        id <- if (nzchar(keys[i])) paste0(key, "_", grouping_hash(keys[i])) else key
        metric_comparison(part, max_duration, if (!nested) label, run$minimum, id, fold,
          start_open = !separate_dates && length(blocks) == 1L && length(parts) == 1L, mount = mount,
          label = if (nested) stratum else "Overall", summary = summaries[[i]], sortable = sortable && !nested)
      })
      siblings <- tags$div(class = "mc-groups", `data-mc-orders` = metric_group_orders(summaries), groups)
      tags$div(class = "mc-order-scope", `data-mc-scope` = metrics_ns(key),
        if (nested) metric_comparison(section, max_duration, title, run$minimum, key, fold,
          start_open = length(blocks) == 1L, branches = siblings, sortable = sortable) else siblings)
    }),
    if (nrow(series)) series_status(series),
    if (any(data$metric == "mder")) pair_detail(run, data),
    tags$details(tags$summary("R calculations for example groups"),
      tags$p(metric_example_note),
      lapply(sections, function(x) {
        keep <- !x$metric %in% c(trace_metrics, response_metrics)
        if (any(keep)) card_example(run, x[keep, ])
      }),
      response_example(all_rows),
      trace_examples(all_rows)),
    tags$details(tags$summary("Tidy results and calculation details"),
      if (length(reused)) tags$p("Reused from the previous calculation \u00b7 ",
        paste(metric_number(run$specs)[match(reused, run$specs$instance)], collapse = ", ")),
      if (is.null(mount)) card_detail(run, all_rows) else mount("tidy", function() card_detail(run, all_rows))))
}
