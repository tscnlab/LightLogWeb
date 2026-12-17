short_person <- function(x) sub("^IZTECH_", "", x)
number_label <- function(x) format(x, digits = 12, trim = TRUE, scientific = FALSE, big.mark = ",")
measurement_name <- function(key) {
  if (key == "MDER") "Melanopic DER · MEDI / LIGHT" else paste0(measurements[[key]], " (lx)")
}

metric_setting <- function(row) {
  x <- number_label(row$setting)
  condition <- switch(row$comparison, above = paste("≥", x, "lx"), below = paste("≤", x, "lx"),
    between = paste0("≥", x, " to <", number_label(row$upper), " lx"), "")
  description <- switch(row$metric,
    pulse = , episode = paste(condition, "·", row$min_length, "min minimum ·",
      if (row$max_break == 0) "no breaks" else paste("breaks ≤", row$max_break, "min"),
      if (row$metric == "pulse") paste0("· ", row$break_percent, "% limit") else ""),
    ema = paste(row$setting, "min half-life", if (isTRUE(row$continuous))
      "· zero at recording start" else "· reset at midnight"),
    minutes = condition,
    level = paste(if (row$comparison == "below") "Lowest ceiling for" else "Highest level for",
                  x, if (row$n_people > 1L) "person-hours total" else "h total"),
    first = paste("First", condition), mean = paste("Mean time", condition), last = paste("Last", condition),
    spell = paste("Longest run", condition),
    half = "Nearest half the daily dose",
    centroid = if (row$setting == 1) "Weighted by each minute’s level" else
      paste("Weighted at start of", x, "min bins"),
    window = paste(if (row$period_type == "brightest") "Brightest" else "Darkest", x, "h ·",
      tolower(field_name(window_fields, row$field)),
      if (row$light_scale == "log") "· log" else "· original",
      if (row$wrap) "· wrap" else "· same day"),
    barroso = paste("Barroso ·", field_name(barroso_fields, row$field)),
    stability = "Daily pattern · hourly means",
    variability = "Hourly changes · hourly means",
    cross = paste("Crossings at", x, "lx"), dose = "Dose · 1 min",
    disparity = "Consecutive minutes", recorded = "After daily coverage",
    mder = "Median of minute ratios")
  if (!isTRUE(row$continuous)) return(description)
  paste(trimws(description), if (row$automatic && !row$pooled) "· Across days" else "· ⇥ Across days")
}

result_label <- function(row, precise = FALSE, average = FALSE) {
  if (row$metric == "ema" && length(row$related[[1]]$series)) return("Series")
  if (is.na(row$value)) return(if (precise) "NA" else row$status)
  if (row$unit == "local time") {
    time <- as.POSIXct(row$value, origin = "1970-01-01", tz = "Europe/Istanbul")
    if (precise) return(format(time, "%Y-%m-%d %H:%M:%S %z"))
    clock <- if (row$metric %in% c("mean", "centroid", "pulse")) "%H:%M:%S" else "%H:%M"
    return(format(time, if (row$days > 1L) paste("%d %b", clock) else clock))
  }
  if (precise) return(format(row$value, digits = 12))
  value <- if (row$unit %in% c("min", "person-min", "crossings", "pulses", "episodes")) {
    if (average) round(row$value, 1) else if (row$metric == "pulse") round(row$value, 2) else row$value
  } else signif(row$value, 3)
  if (row$unit %in% c("ratio", "index")) return(number_label(value))
  if (row$metric == "cross" && value == 1) return("1 crossing")
  if (row$unit %in% c("pulses", "episodes") && value == 1) return(paste("1", sub("s$", "", row$unit)))
  paste(number_label(value), row$unit)
}

coverage_label <- function(row) {
  if (is.na(row$recorded)) return("Check inputs")
  if (row$n_people > 1L) return(paste(number_label(row$recorded / 60), "of", row$days * 24, "person-hours"))
  if (row$days == 1L && row$recorded < 1440) {
    minutes <- row$recorded
    duration <- if (minutes > 60 && minutes %% 60 != 0)
      paste(minutes %/% 60, "h", minutes %% 60, "min") else format_minutes(minutes)
    return(paste0(duration, " of 24 h · ", number_label(round(100 * minutes / 1440, 1)), "%"))
  }
  paste(format_minutes(row$recorded), "of", row$days * 24, "h")
}

result_heading <- function(row, badge = TRUE) {
  def <- card_identity(row$metric, row$field)
  tag <- if (isFALSE(row$linked)) tags$span else tags$a
  tags$span(class = "mv-name",
    if (badge) tag(class = paste("mc-id mc-result-id", def$colour),
      href = if (!isFALSE(row$linked)) paste0("#card_", row$instance),
      visualization_icon(def$icon), tags$span(row$instance, "·", def$category)),
    tags$span(class = "mc-result-name", row$label), tags$span(class = "mv-sub", metric_setting(row)))
}

# Position a time or the actual included minutes on a local 00:00–24:00 axis.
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
    end <- position(interval$offset) + 1
    mark <- position(interval$midpoint)
    band <- if (start < end) segment(start, end) else shiny::tagList(segment(0, end), segment(start, 1440))
    span <- paste0(format(interval$onset, "%H:%M"), "–", format(interval$offset, "%H:%M"),
      if (start > end) " · wraps" else "")
    info <- tags$span(class = "mv-sub", span,
      if (row$field != "mean") paste0(" · ", number_label(signif(interval$mean, 3)), " lx"))
  } else {
    mark <- position(as.POSIXct(row$value, origin = "1970-01-01", tz = "Europe/Istanbul"))
    band <- info <- NULL
  }
  shiny::tagList(clock_line(mark, band), info)
}

related_values <- function(row) {
  fields <- row$related[[1]]
  if (!length(fields)) return(NULL)
  if (row$metric == "pulse") return(pulse_summary(fields$pulse, row$days > 1L))
  if (row$metric == "barroso") return(tags$details(class = "mc-related",
    tags$summary("All seven"), lapply(names(fields), function(key) {
      value <- fields[[key]]
      unit <- barroso_units[[key]]
      tags$span(class = "mv-sub", field_name(barroso_fields, key), " · ",
        if (is.finite(value)) paste(number_label(signif(value, 3)), if (unit != "index") unit else "")
        else "Undefined at zero mean")
    })))
  tags$span(class = "mv-sub", "Midpoint ", format(fields$midpoint, "%H:%M"))
}

result_body <- function(row, scale, label = result_label(row)) {
  measured <- is.finite(row$value)
  bar <- if (measured && row$unit %in% c("min", "person-min")) {
    tags$span(class = "mv-track", `aria-hidden` = "true",
      tags$span(style = sprintf("width: %.3f%%", row$value / scale * 100)))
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

result_cell <- function(row, scale, body = result_body(row, scale), header = FALSE) {
  tags$td(tags$span(class = "mv-mobile", `aria-hidden` = if (!header) "true",
    result_heading(row, badge = header)), body)
}

partial_for_mean <- function(data) {
  data$grouping == "Participant + Local date" & is.finite(data$value) &
    !is.na(data$recorded) & data$recorded < 1440
}

mean_controls <- function(data, filter = "all") {
  daily <- data[data$grouping == "Participant + Local date", ]
  if (filter != "all") daily <- daily[daily$person == filter, ]
  partial <- any(partial_for_mean(daily))
  weight <- dplyr::n_distinct(daily$person) > 1L && any(is.finite(daily$value))
  if (weight && partial) "both" else if (weight) "weight" else if (partial) "complete" else "none"
}

# Describe the daily columns currently shown. The counts can differ by
# metric even when the Dashboard accepts the same dates for everyone.
weight_note <- function(data) {
  daily <- data[data$grouping == "Participant + Local date", ]
  if (dplyr::n_distinct(daily$person) < 2L || !any(is.finite(daily$value))) return(NULL)
  note <- function(complete_only) {
    keep <- is.finite(daily$value)
    if (complete_only) keep <- keep & !partial_for_mean(daily)
    if (!any(keep)) return(tags$p(class = "mv-scale", "No complete daily results to average."))
    counts <- table(daily$person[keep], daily$instance[keep])
    clock <- daily$unit[keep] == "local time"
    balanced <- function(x) length(unique(x[x > 0])) == 1L
    if (all(apply(counts, 2, balanced))) {
      n <- unique(as.integer(counts[counts > 0]))
      return(tags$p(class = "mv-scale",
        if (length(n) == 1L && all(counts > 0))
          paste(n, if (n == 1) "day" else "days", "per person for each daily metric.")
        else "Contributors have equal day counts within each metric.",
        if (all(n == 1) || nrow(counts) == 1 || !any(clock)) "Both weightings give the same means."
        else if (all(clock)) "Clock averages can still differ."
        else "Only clock averages can change."))
    }
    shiny::tagList(
      shiny::conditionalPanel("input.mean_weight !== 'days'",
        tags$p(class = "mv-scale", "Usable days vary. Each person’s daily mean counts once.")),
      shiny::conditionalPanel("input.mean_weight === 'days'",
        tags$p(class = "mv-scale", "Usable days vary. People with more daily results contribute more.")))
  }
  if (!any(partial_for_mean(daily))) return(note(FALSE))
  shiny::tagList(shiny::conditionalPanel("!input.complete_means", note(FALSE)),
                 shiny::conditionalPanel("input.complete_means", note(TRUE)))
}

# Original daily or participant results, including exclusions and diagnostics.
result_rows <- function(data, scale, caption) {
  columns <- data[!duplicated(data$instance), ]
  groups <- unique(data[c("person", "period")])
  rows <- lapply(seq_len(nrow(groups)), function(i) {
    values <- data[data$person == groups$person[i] & data$period == groups$period[i], ]
    first <- values[1, ]
    tags$tr(
      tags$th(scope = "row", tags$strong(short_person(first$person)),
        tags$span(class = "mv-date", first$period),
        if (nzchar(first$window)) tags$span(class = "mv-sub", first$window),
        tags$span(class = "mv-sub", coverage_label(first),
          if (first$days > 1L && !is.na(first$recorded)) paste0(" · ", first$included, "/", first$days, " person-days met the daily minimum"),
          if (any(values$status == "Observed only") ||
              (any(values$status == "Defined pairs") && first$recorded < first$days * 1440)) " · Observed only"),
        if (any(partial_for_mean(values)))
          shiny::conditionalPanel("input.complete_means", tags$span(class = "mv-sub", "Left out of means"))),
      lapply(seq_len(nrow(values)), function(j) result_cell(values[j, ], scale)))
  })
  tags$table(class = "mv-comparison",
    tags$caption(class = "visually-hidden", caption),
    column_heads(columns, "Person and period", hidden = TRUE),
    tags$tbody(rows))
}

# Seconds since local midnight are used for display, never as linear data.
# For the second level the inputs are already local seconds on a 24 h clock.
mean_clock_seconds <- function(values, zone = "Europe/Istanbul", seconds = FALSE) {
  values <- values[is.finite(values)]
  if (!length(values)) return(NA_real_)
  if (seconds) zone <- "UTC"
  times <- data.frame(time = as.POSIXct(values, origin = "1970-01-01", tz = zone)) |>
    LightLogR::Datetime2Time(circular = TRUE)
  if (circular::rho.circular(times$time) < sqrt(.Machine$double.eps)) return(NA_real_)
  clock <- times |> dplyr::summarise(time = mean(time)) |> LightLogR::Circular2Time()
  as.numeric(clock$time) %% 86400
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
      clock = dplyr::first(unit) == "local time",
      days = dplyr::n(), available = sum(is.finite(value)),
      partial = sum(is.finite(value) & recorded < 1440, na.rm = TRUE),
      shorter = sum(status == "Fewer complete days"),
      skipped = sum(omitted), warnings = sum(nzchar(diagnostic)), missing = common_reason(reason),
      value = if (clock) mean_clock_seconds(value) else valid_mean(value),
      .by = c(person, instance))
}

daily_means <- function(data, complete_only = FALSE) {
  people <- person_means(data, complete_only)
  # Equal per day uses the original clock directions, including their spread.
  # Weighting the participant angles by day count would give different results.
  eligible <- if (complete_only) data[!partial_for_mean(data), ] else data
  results <- split(eligible$value, eligible$instance)
  overall <- people |>
    dplyr::summarise(
      by_day = if (dplyr::first(clock)) mean_clock_seconds(results[[dplyr::first(instance)]]) else
        valid_mean(results[[dplyr::first(instance)]]),
      contributors = sum(is.finite(value)), people = dplyr::n(),
      cancelled = sum(available > 0 & !is.finite(value)),
      value = if (dplyr::first(clock)) mean_clock_seconds(value, seconds = TRUE) else valid_mean(value),
      days = sum(days), available = sum(available), partial = sum(partial), shorter = sum(shorter),
      skipped = sum(skipped), warnings = sum(warnings), missing = common_reason(missing), .by = instance)
  list(people = people, overall = overall)
}

# Each recording already has one result. These means describe participants,
# never a joined timeline. Daily weighting cannot change them.
record_means <- function(data) {
  data |>
    dplyr::summarise(
      people = dplyr::n(), contributors = sum(is.finite(value)),
      available = contributors, skipped = 0L,
      partial = sum(partial_input & is.finite(value), na.rm = TRUE),
      shorter = sum(status == "Fewer complete days"), warnings = sum(nzchar(diagnostic)), missing = common_reason(reason),
      value = if (dplyr::first(unit) == "local time") mean_clock_seconds(value) else valid_mean(value),
      .by = instance)
}

mean_body <- function(column, summary, scale, single = FALSE, by_day = FALSE) {
  clock <- column$unit == "local time"
  record <- column$grouping == "Participant"
  column$value <- if (by_day) summary$by_day else summary$value
  column$related <- list(NULL)
  column$diagnostic <- ""
  count <- if (record) paste0(summary$contributors, "/", summary$people, " people") else
    paste0(summary$available, "/", summary$days, " days")
  column$reason <- paste(c(
    if (record || single || clock || summary$available < summary$days) count,
    if (!summary$available && !summary$skipped) {
      if (nzchar(summary$missing)) summary$missing else if (record) "See participants" else "See dates"
    },
    if (!record && !by_day && length(summary$people) && summary$contributors < summary$people)
      paste0(summary$contributors, "/", summary$people, " people"),
    if (summary$partial) paste(summary$partial, if (record) "with partial days" else "partial included"),
    if (summary$skipped) paste(summary$skipped, "partial omitted"),
    if (summary$shorter) paste(summary$shorter, "with fewer full days"),
    if (summary$warnings) if (record) "See participant warnings" else "See daily warnings"), collapse = " · ")
  missing <- if (summary$skipped) "No complete results" else "No value"
  if (clock) {
    seconds <- column$metric %in% c("mean", "centroid")
    step <- if (seconds) 1 else 60
    time <- (round(column$value / step) * step) %% 86400
    label <- if (is.finite(time)) substr(format(hms::as_hms(time)), 1, if (seconds) 8 else 5) else
      if (summary$available) "Times cancel out" else missing
    return(tags$div(class = if (is.finite(time)) "mv-value" else "mv-note",
      tags$strong(label), if (is.finite(time)) clock_line(time / 60),
      tags$span(class = "mv-sub", column$reason)))
  }
  label <- if (is.finite(column$value)) result_label(column, average = TRUE) else missing
  result_body(column, scale, label)
}
daily_coverage_note <- function(dates, minimum) {
  if (anyNA(dates$recorded) || !any(dates$recorded > 0)) return(NULL)
  partial <- dates$recorded < 1440
  if (!any(partial)) return(NULL)
  days <- function(n, kind) paste(n, kind, if (n == 1) "day" else "days")
  met <- sum(partial & dates$included > 0)
  below <- sum(partial & dates$status == "Excluded")
  unknown <- sum(partial) - met - below
  rule <- paste0("the ", minimum, "% minimum")
  detail <- c(
    if (met) paste(days(met, "partial"), "met", rule),
    if (below) paste(days(below, "partial"), "fell below", if (met) "it" else rule),
    if (unknown) paste(days(unknown, "partial"), "could not be assessed"))
  tags$p(class = "mv-scale", tags$strong(days(sum(!partial), "complete")), " · ",
         paste(detail, collapse = " · "))
}

# Toggle the cells in place so the current rows and keyboard focus survive.
mean_cells <- function(columns, rows, full, scale, single = FALSE, header = FALSE) {
  lapply(seq_len(nrow(columns)), function(i) {
    column <- columns[i, ]
    render <- function(row) {
      body <- mean_body(column, row, scale, single)
      if (is.null(row$by_day)) return(body)
      shiny::tagList(
        shiny::conditionalPanel("input.mean_weight !== 'days'", body),
        shiny::conditionalPanel("input.mean_weight === 'days'",
          mean_body(column, row, scale, single, by_day = TRUE)))
    }
    row <- rows[rows$instance == column$instance, ]
    body <- render(row)
    if (row$partial && !is.null(full)) {
      kept <- full[full$instance == column$instance, ]
      body <- shiny::tagList(
        shiny::conditionalPanel("!input.complete_means", body),
        shiny::conditionalPanel("input.complete_means", render(kept)))
    }
    result_cell(column, scale, body, header)
  })
}

column_heads <- function(columns, label, hidden = FALSE) {
  tags$thead(class = if (hidden) "visually-hidden",
    tags$tr(tags$th(scope = "col", label),
      lapply(seq_len(nrow(columns)), function(i)
        tags$th(scope = "col", result_heading(columns[i, ], badge = !hidden)))))
}

# Bootstrap gives immediate keyboard and pointer feedback. A Shiny action
# button starts at 1 for open, 0 for closed. Its parity restores the fold.
fold_button <- function(key, open, label, hint, description) {
  tags$button(type = "button", class = "sum-fold action-button", id = paste0("fold_", key),
    `data-val` = as.integer(open), `data-bs-toggle` = "collapse", `data-bs-target` = paste0("#body_", key),
    `aria-controls` = paste0("body_", key), `aria-expanded` = if (open) "true" else "false",
    tags$span(class = "sum-chevron", `aria-hidden` = "true"), label,
    tags$span(class = "mc-day-count", hint), tags$span(class = "visually-hidden", description))
}

fold_body <- function(key, open, contents) {
  tags$div(id = paste0("body_", key), class = if (open) "collapse show" else "collapse", contents)
}

participant_rows <- function(data, columns, means, complete, scale, key, fold) {
  people <- unique(data$person)
  branches <- lapply(people, function(id) {
    daily <- data[data$person == id, ]
    rows <- means[means$person == id, ]
    person <- short_person(id)
    target <- paste(key, id, sep = "_")
    open <- fold(target, FALSE)
    shiny::tagList(
      tags$tr(tags$th(scope = "row",
        fold_button(target, open, person, paste(rows$days[1], "days"), "Show or hide dates")),
        mean_cells(columns, rows, complete[complete$person == id, ], scale)),
      tags$tr(class = "mc-nested", tags$td(colspan = nrow(columns) + 1L,
        fold_body(target, open, result_rows(daily, scale, paste("Daily results for", person))))))
  })
  tags$table(class = "mv-comparison mc-means",
    tags$caption(class = "visually-hidden", "Participant means with daily results"),
    column_heads(columns, "Participant", hidden = TRUE), tags$tbody(branches))
}

mean_time_note <- "Within a group LightLogR averages qualifying timestamps, including their dates. The result can fall between readings."
coverage_rule <- function(minimum) paste0("Minimum daily coverage ", minimum, "%")
default_fold <- function(key, initial) initial

metric_comparison <- function(data, scale, heading, minimum, key = "table", fold = default_fold,
                              start_open = TRUE, mount = NULL) {
  columns <- data[!duplicated(data$instance), ]
  daily <- identical(data$grouping[1], "Participant + Local date")
  pooled <- isTRUE(data$pooled[1])
  ids <- unique(data$person)
  single <- length(ids) == 1L
  dates <- data[data$instance == columns$instance[1], ]
  open <- fold(key, start_open)
  if (daily) {
    means <- if (single) list(people = person_means(data)) else daily_means(data)
    complete <- if (!any(partial_for_mean(data))) means else if (single)
      list(people = person_means(data, TRUE)) else daily_means(data, TRUE)
    all_rows <- if (single) means$people else means$overall
    full <- if (single) complete$people else complete$overall
    totals <- mean_cells(columns, all_rows, full, scale, single, header = TRUE)
    hint <- if (single) paste(short_person(ids), "· Daily mean") else paste(length(ids), "people ·", nrow(dates), "days")
  } else if (pooled || single) {
    # Already one result per card. Keep its values, units and period intact.
    totals <- lapply(seq_len(nrow(columns)), function(i) result_cell(columns[i, ], scale, header = TRUE))
    hint <- if (pooled) "Pooled result" else paste(short_person(ids), "· Recording")
  } else {
    totals <- mean_cells(columns, record_means(data), NULL, scale, header = TRUE)
    hint <- paste(length(ids), "people · Mean")
  }
  detail <- function() {
    shiny::tagList(
      if (daily) daily_coverage_note(dates, minimum),
      if (any(data$metric == "mean")) tags$p(class = "mv-scale", mean_time_note),
      if (any(data$unit == "local time" | data$metric == "window"))
        tags$p(class = "mv-scale", if (any(data$metric == "window"))
          "Clock scale · midnight to midnight. The dot marks the time or window midpoint. The band spans the first through last included minute."
          else "Clock scale · midnight to midnight. The dot marks the time."),
      if (any(data$unit == "local time") && (daily || !single))
        tags$p(class = "mv-scale", "Clock times use a circular mean. For example, 23:55 and 00:05 average to midnight."),
      if (any(data$metric %in% c("stability", "variability")))
        tags$p(class = "mv-scale", "Rhythm indices use at least two consecutive complete days per person. Both are unitless."),
      if (daily && !single) shiny::tagList(
        tags$p(class = "mv-scale", "Each person’s row shows their daily mean. Open a person to see the dates."),
        participant_rows(data, columns, means$people, complete$people, scale, key, fold))
      else result_rows(data, scale, if (daily) "Daily results" else "Results by recording"),
      if (any(data$unit %in% c("min", "person-min") & is.finite(data$value)))
        tags$p(class = "mv-scale", paste0("Bar scale · 0 to ", number_label(scale),
          if (data$n_people[1] > 1L) " person-min." else " min.",
          if (any(data$metric == "minutes")) " Zero means no observed minute met the condition." else "")))
  }
  target <- paste("Show or hide", if (daily && single) "dates" else if (pooled || single) "recording details" else
    "participants", "for", paste(columns$instance, collapse = ", "))
  tags$section(class = "mv-section",
    tags$h3(heading, " · ", data$grouping[1]),
    tags$table(class = "mv-comparison mc-means mc-top",
      tags$caption(class = "visually-hidden", paste("Overall results for", paste(columns$label, collapse = ", "))),
      column_heads(columns, if (daily) "Daily mean" else if (pooled || single) "Recording" else "Mean per person"),
      tags$tbody(tags$tr(class = "mc-overall", `aria-live` = "polite", `aria-atomic` = "true",
        tags$th(scope = "row", fold_button(key, open, tags$strong(class = "mc-overall-label", "Overall"), hint, target)),
        totals))),
    fold_body(key, open, if (is.null(mount)) detail() else mount(key, detail)))
}
# One real, eligible example per distinct measurement and grouping.
card_example <- function(run, data) {
  success <- data[is.finite(data$value), ]
  if (!nrow(success)) return(tags$p("No eligible values in this section. See the reasons above."))
  person <- if (people[2] %in% success$person) people[2] else success$person[1]
  rows <- success[success$person == person, ]
  x <- rows$variable[1]
  covered <- run$coverage[[x]]
  pooled <- rows$n_people[1] > 1L
  days <- covered[(pooled | covered$Id == person) & covered$pass, ]
  if (rows$grouping[1] == "Participant + Local date") {
    available <- days[format(days$date, "%d %b %Y") %in% rows$period, ]
    days <- available[which.max(available$measured), ]
    rows <- rows[rows$period == format(days$date, "%d %b %Y"), ]
  }
  ids <- paste(sprintf('"%s"', unique(days$Id)), collapse = ", ")
  keys <- paste(sprintf('"%s/%s"', days$Id, days$date), collapse = ",\n           ")
  expr <- vapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    value <- format(row$setting, digits = 12, scientific = FALSE, trim = TRUE)
    direction <- if (row$comparison == "below") "below" else "above"
    threshold <- if (row$comparison == "between")
      sprintf("c(%s, %s)", value, format(row$upper, digits = 12, scientific = FALSE)) else value
    fn <- switch(row$metric,
      minutes = sprintf('as.numeric(LightLogR::duration_above_threshold(
    %s, Datetime, "%s", %s, epoch = "1 min"), units = "minutes")', x, direction, threshold),
      level = sprintf('LightLogR::threshold_for_duration(
    %s, Datetime, "%s hours", "%s", epoch = "1 min")', x, value, direction),
      first = , mean = , last = sprintf('LightLogR::timing_above_threshold(
    %s, Datetime, "%s", %s)$%s', x, direction, threshold, row$metric),
      spell = sprintf('as.numeric(LightLogR::period_above_threshold(
    %s, Datetime, "%s", %s, epoch = "1 min"), units = "minutes")', x, direction, threshold),
      half = sprintf("LightLogR::midpointCE(%s, Datetime)", x),
      centroid = sprintf('LightLogR::centroidLE(%s, Datetime, bin.size = %s)', x,
        if (row$setting == 1) "NULL" else sprintf('"%s minutes"', value)),
      window = {
        light <- if (row$light_scale == "log") sprintf("LightLogR::log_zero_inflated(%s)", x) else x
        expr <- sprintf('LightLogR::bright_dark_period(
    %s, Datetime, "%s", "%s hours", epoch = "1 min", loop = %s)$%s',
          light, row$period_type, value, row$wrap, row$field)
        if (row$light_scale == "log" && row$field == "mean")
          sprintf("LightLogR::exp_zero_inflated(%s)", expr) else expr
      },
      barroso = {
        expr <- sprintf('LightLogR::barroso_lighting_metrics(%s, Datetime, epoch = "1 min")$%s', x, row$field)
        if (row$unit == "min") sprintf('as.numeric(%s, units = "minutes")', expr) else expr
      },
      stability = sprintf("LightLogR::interdaily_stability(%s, Datetime)", x),
      variability = sprintf("LightLogR::intradaily_variability(%s, Datetime)", x),
      disparity = sprintf("LightLogR::disparity_index(%s)", x),
      recorded = sprintf('sum(as.numeric(LightLogR::durations(group_by(x, Id), %s, Datetime)$duration, units = "minutes"))', x),
      cross = sprintf("LightLogR::frequency_crossing_threshold(%s, %s)", x, value),
      dose = sprintf('LightLogR::dose(%s, Datetime, epoch = "1 min")', x),
      mder = "median(MEDI[LIGHT > 0] / LIGHT[LIGHT > 0])")
    paste0("  ", row$instance, " = ", fn)
  }, character(1))
  valid <- if (x == "MDER") "is.finite(MEDI), MEDI >= 0, is.finite(LIGHT), LIGHT >= 0" else
    sprintf("is.finite(%s), %s >= 0", x, x)
  window <- if (isTRUE(run$six_days)) "" else '
  filter(Datetime >= min(Datetime) + 12 * 3600,
         Datetime < min(Datetime) + 60 * 3600, .by = Id) |>'
  if (!is.null(run$cuts)) {
    cuts <- run$cuts[run$cuts$Id %in% days$Id, ]
    window <- paste(sprintf('
  filter(Id != "%s" |
           (Datetime >= as.POSIXct("%s", tz = "Europe/Istanbul") &
            Datetime < as.POSIXct("%s", tz = "Europe/Istanbul"))) |>',
      cuts$Id, cuts$start, cuts$until), collapse = "")
  }
  code <- sprintf('library(dplyr)
x <- readRDS("%s") |>
  ungroup() |>
  filter(Id %%in%% c(%s)) |>%s
  filter(paste(Id, as.Date(Datetime, tz = "Europe/Istanbul"), sep = "/") %%in%%
           c(%s),
         !is.implicit, %s)
x |> summarise(
%s
)', iztech_file, ids, window, keys, valid, paste(expr, collapse = ",\n"))
  tags$div(tags$p(paste0(person, " · ", rows$period[1], " · ", rows$grouping[1],
    " · ", measurement_name(x), ". These dates passed coverage. ",
    paste(paste(rows$instance, rows$label, sep = " = "), collapse = ", "), ".")),
    tags$pre(tabindex = "0", tags$code(code)))
}

card_detail <- function(run, data) {
  tags$div(
    tags$p("LightLogR ", run$version, " · one-minute readings · ", run$zone,
      " · revision ", run$revision, " · ", run$minimum, "% daily minimum."),
    tags$p("Registry ", run$registry, " · Prepared data fingerprint ", tags$code(run$binding$prepared_checksum)),
    tags$div(class = "mv-detail-scroll", role = "region", tabindex = "0",
      `aria-label` = "One row per metric and group, scroll for details",
      tags$table(class = "mv-detail",
        tags$thead(tags$tr(lapply(c("Person", "Period", "ID", "Label", "Inputs", "Function or formula",
          "Setting", "Grouping choice", "Grouping", "Usable min", "Value", "Unit", "Status", "Reason or condition"), tags$th))),
        tags$tbody(lapply(seq_len(nrow(data)), function(i) {
          row <- data[i, ]
          variables <- if (row$variable == "MDER")
            paste(if (nzchar(row$numerator)) row$numerator else "Unassigned", "/",
                  if (nzchar(row$denominator)) row$denominator else "Unassigned") else row$variable
          tags$tr(lapply(c(row$person, row$period, row$instance, row$label, variables, row$function_name,
            metric_setting(row), row$group_mode, row$grouping, row$used, result_label(row, TRUE),
            row$unit, row$status, paste(row$reason, row$diagnostic)), tags$td))
        })))))
}

# Six-day samples use independent date and hour selectors. Keep the specific
# recorded date and hour together for the short, noon-to-noon excerpts.
pair_dates <- function(rows) paste(short_person(rows$Id), format(rows$date, "%d %b %Y"), sep = " · ")
pair_hours <- function(rows) paste(pair_dates(rows), format(rows$Datetime, "%H:00"), sep = " · ")

pair_detail <- function(run, data) {
  good <- data[data$metric == "mder" & is.finite(data$value), ]
  if (!nrow(good)) return(NULL)
  rows <- run$pairs[run$pairs$pass & (any(good$pooled) | run$pairs$Id %in% good$person), ]
  picker <- if (isTRUE(run$six_days)) {
    tags$div(class = "mc-pair-select",
      card_select("pair_day", "Person and date", pair_dates(unique(rows[c("Id", "date")]))),
      card_select("pair_hour", "Local hour", sprintf("%02d:00", 0:23)))
  } else card_select("pair_hour", "Recording and local hour", unique(pair_hours(rows)))
  tags$details(tags$summary("One-minute MDER values"),
    tags$p("Each ratio divides melanopic EDI by photopic illuminance in the same minute. The table above gives the median of defined ratios. Very low photopic readings can make the ratio sensitive to noise."),
    picker, shiny::uiOutput("minute_values"))
}

minute_table <- function(pairs, hour, day = NULL) {
  available <- pairs[pairs$pass, ]
  if (!is.null(day)) {
    available <- available[pair_dates(available) == day, ]
    if (!nrow(available)) return(NULL)
    hour <- paste(day, hour, sep = " · ")
  }
  rows <- available[pair_hours(available) == hour, ]
  if (!is.null(day) && !nrow(rows)) return(tags$p(class = "mv-scale", role = "status",
    "No recording in this hour. On this date readings run from ",
    format(min(available$Datetime), "%H:%M"), " through ", format(max(available$Datetime), "%H:%M.")))
  if (!nrow(rows)) return(NULL)
  tags$div(class = "mv-detail-scroll", role = "region", tabindex = "0",
    `aria-label` = "Observed MDER values for this hour",
    if (nrow(rows) < 60L) tags$p(class = "mv-scale", nrow(rows), " of 60 minutes recorded in this hour."),
    tags$table(class = "mv-detail",
      tags$thead(tags$tr(lapply(c("Local time", "Melanopic EDI (lx)", "Photopic (lx)", "MDER"), tags$th))),
      tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
        r <- rows[i, ]
        ratio <- if (is.finite(r$ratio)) signif(r$ratio, 6) else
          if (!is.finite(r$reading)) "Missing pair" else "Undefined · 0 photopic lx"
        tags$tr(lapply(c(format(r$Datetime, "%H:%M"), signif(r$reading, 6),
                         signif(r$photopic, 6), ratio), tags$td))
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
    ifelse(data$metric == "mder", paste(data$numerator, data$denominator), ""))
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

card_results <- function(run, filter, all_values = run$results, fold = default_fold,
                         linked = run$specs$instance, mount = NULL) {
  data <- run$results
  data$linked <- data$instance %in% linked
  scale <- function(unit) max(c(1, all_values$value[all_values$unit == unit]), na.rm = TRUE)
  if (filter != "all") data <- data[data$person == filter | data$pooled, ]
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
    if (nrow(data)) weight_note(data),
    tags$p(class = "mv-basis", paste(run$zone, paste("revision", run$revision), coverage_rule(run$minimum), sep = " · ")),
    if (filter != "all" && any(all_rows$pooled)) tags$p(class = "mv-warning", "Pooled results always use all prepared participants."),
    if (any(data$metric %in% trace_metrics)) tags$p(class = "mv-scale",
      "Open Timeline to inspect events and their measured minutes."),
    lapply(blocks, function(ids) {
      section <- data[data$instance %in% ids, ]
      title <- measurement_name(section$variable[1])
      if (section$variable[1] == "MDER" && anyNA(section$recorded)) title <- "Melanopic DER · inputs needed"
      if (section$n_people[1] > 1L) title <- paste(title, "· All prepared participants")
      max_duration <- scale(if (section$n_people[1] > 1L) "person-min" else "min")
      key <- if (length(blocks) > 1L) paste0(run$table_mode %||% "overview", "_", ids[1])
        else run$table_mode %||% paste0("overview_", ids[1])
      metric_comparison(section, max_duration, title, run$minimum, key, fold,
        start_open = length(blocks) == 1L, mount = mount)
    }),
    if (nrow(series)) series_status(series),
    if (any(data$metric == "mder")) pair_detail(run, data),
    tags$details(tags$summary("R calculations for example groups"),
      tags$p("Run from the project root."),
      lapply(sections, function(x) if (any(!x$metric %in% trace_metrics))
        card_example(run, x[!x$metric %in% trace_metrics, ])),
      trace_examples(all_rows)),
    tags$details(tags$summary("Tidy results and calculation details"),
      if (length(run$reused)) tags$p("Reused from the previous calculation · ", paste(run$reused, collapse = ", ")),
      if (is.null(mount)) card_detail(run, all_rows) else mount("tidy", function() card_detail(run, all_rows))))
}
