short_person <- function(x) sub("^IZTECH_", "", x)
number_label <- function(x) format(x, digits = 12, trim = TRUE, scientific = FALSE, big.mark = ",")

metric_setting <- function(row) {
  if (row$metric == "minutes") paste("≥", number_label(row$setting), "lx")
  else paste("Level for", row$setting, "h")
}

result_label <- function(row) {
  if (is.na(row$value)) return(row$status)
  value <- if (row$unit == "min") row$value else signif(row$value, 3)
  paste(number_label(value), row$unit)
}

coverage_label <- function(row) {
  paste(format_minutes(row$recorded), "of", row$days * 24, "h")
}

result_heading <- function(row) {
  tags$span(class = "mv-name", row$label, tags$span(class = "mv-sub", metric_setting(row)))
}

result_cell <- function(row, scale) {
  measured <- is.finite(row$value)
  bar <- if (measured && row$unit == "min") {
    tags$span(class = "mv-track", `aria-hidden` = "true",
      tags$span(style = sprintf("width: %.3f%%", row$value / scale * 100)))
  }
  tags$td(class = if (measured) "mv-value" else "mv-note",
    tags$span(class = "mv-mobile", `aria-hidden` = "true", result_heading(row)),
    tags$div(tags$strong(result_label(row)), bar,
      if (nzchar(row$reason)) tags$span(class = "mv-sub", row$reason),
      if (nzchar(row$diagnostic)) tags$span(class = "mv-warning", row$diagnostic)))
}

comparison_table <- function(data, scale, caption) {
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
          if (first$days > 1L) paste0(" · ", first$included, "/", first$days, " person-days pass coverage"),
          if (any(values$status == "Observed only")) " · Observed only")),
      lapply(seq_len(nrow(values)), function(j) result_cell(values[j, ], scale)))
  })
  tags$table(class = "mv-comparison",
    tags$caption(class = "visually-hidden", caption),
    tags$thead(tags$tr(tags$th(scope = "col", "Person and period", tags$span(class = "mv-sub", "Recorded time")),
      lapply(seq_len(nrow(columns)), function(i) tags$th(scope = "col", result_heading(columns[i, ]))))),
    tags$tbody(rows))
}

metric_comparison <- function(data, scale) {
  daily <- identical(data$grouping[1], "Participant + Local date")
  partial <- daily & data$recorded < 1440
  more <- data[partial, ]
  full <- data[!partial, ]
  tags$section(class = "mv-section",
    tags$h3(data$grouping[1], if (data$grouping[1] == "Pooled") " · all prepared recordings"),
    if (nrow(full)) comparison_table(full, scale, "Results for the selected analysis groups"),
    if (nrow(more)) {
      counts <- length(unique(paste(more$person, more$period)))
      hint <- if (all(more$status == "Excluded")) "Excluded by Dashboard coverage" else
        if (all(more$recorded == 0)) "No usable readings" else
        if (any(more$status == "Insufficient")) "Too little time for the requested level" else "Recorded minutes only"
      tags$details(class = "mv-partial", open = if (!nrow(full) || counts <= 2) "open",
        tags$summary(paste(counts, "partial dates"), tags$span(class = "mv-sub", hint)),
        tags$p("The excerpt starts at noon on the first date and ends at noon on the last. Each half-day covers a different part of the day."),
        comparison_table(more, scale, "Partial days with recorded time and reasons"))
    },
    if (any(data$unit == "min" & is.finite(data$value)))
      tags$p(class = "mv-scale", paste0("All bars use the same scale from 0 to ", number_label(scale),
        " min. A result of 0 min means no observed minute reached that level.")))
}

# The displayed example uses the contributing dates of an actual result.
# Only fixed column names, validated numbers and pinned source IDs enter it.
metric_example <- function(run, data) {
  successful <- data[is.finite(data$value), ]
  if (!nrow(successful)) return(tags$p("There are no eligible values in this view. Review the reasons above."))
  person <- if (people[2] %in% successful$person) people[2] else successful$person[1]
  rows <- successful[successful$person == person, ]
  days <- run$coverage[run$coverage$Id == person & run$coverage$pass, ]
  daily <- rows$grouping[1] == "Participant + Local date"
  rows <- rows[rows$grouping == rows$grouping[1], ]
  if (daily) {
    days <- days[which.max(days$measured), ]
    rows <- rows[rows$period == format(days$date, "%d %b %Y"), ]
  }
  x <- run$variable
  dates <- paste(sprintf('"%s"', as.character(days$date)), collapse = ", ")
  calls <- vapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    value <- format(row$setting, digits = 12, scientific = FALSE, trim = TRUE)
    if (row$metric == "minutes") {
      sprintf('  %s_min = as.numeric(LightLogR::duration_above_threshold(
    %s, Datetime, comparison = "above", threshold = %s, epoch = "1 min"
  ), units = "minutes")', row$instance, x, value)
    } else {
      sprintf('  %s_lx = LightLogR::threshold_for_duration(
    %s, Datetime, duration = "%s hours", comparison = "above", epoch = "1 min"
  )', row$instance, x, value)
    }
  }, character(1))
  code <- sprintf('library(dplyr)
x <- readRDS("%s") |>
  ungroup() |>
  filter(Id == "%s") |>
  filter(Datetime >= min(Datetime) + 12 * 3600,
         Datetime < min(Datetime) + 60 * 3600) |>
  filter(as.Date(Datetime, tz = "Europe/Istanbul") %%in%% as.Date(c(%s)),
         !is.implicit, is.finite(%s))
x |> summarise(
%s
)', iztech_file, person, dates, x, paste(calls, collapse = ",\n"))
  tags$div(tags$p(paste0("Run from the project root for ", person, ", ", rows$period[1], " · ",
    rows$grouping[1], ". These dates already passed coverage. ",
    paste(paste(rows$instance, rows$label, sep = " = "), collapse = ", "), ".")),
    tags$pre(tabindex = "0", tags$code(code)))
}

metric_detail <- function(run, data) {
  tags$div(
    tags$p("LightLogR ", run$version, " · ", run$variable, " (lx) · 1 min · ",
      run$zone, " · prepared revision ", run$revision, " · ", run$minimum, "% daily minimum."),
    tags$p("Prepared data fingerprint ", tags$code(run$binding$prepared_checksum)),
    tags$div(class = "mv-detail-scroll", role = "region", tabindex = "0",
      `aria-label` = "One row per metric and group, scroll for details",
      tags$table(class = "mv-detail",
        tags$thead(tags$tr(lapply(c("Person", "Period", "ID", "Label", "Function", "Setting",
          "Grouping", "Usable min", "Value", "Unit", "Status", "Reason or condition"), tags$th))),
        tags$tbody(lapply(seq_len(nrow(data)), function(i) {
          row <- data[i, ]
          tags$tr(lapply(c(row$person, row$period, row$instance, row$label, row$function_name,
            paste(row$parameter, row$setting, row$setting_unit), row$grouping, row$used,
            if (is.finite(row$value)) format(row$value, digits = 12) else "NA",
            row$unit, row$status, paste(row$reason, row$diagnostic)), tags$td))
        })))))
}

metric_results <- function(run, filter) {
  data <- run$results
  scale <- max(c(1, data$value[data$unit == "min"]), na.rm = TRUE)
  if (filter != "all") data <- data[data$person == filter | data$pooled, ]
  tags$div(class = "mv-computed",
    tags$p(class = "mv-basis", tags$strong(paste0(measurements[[run$variable]], " (lx)")),
      paste0(" · ", run$zone, " · revision ", run$revision, " · ", run$minimum, "% daily minimum")),
    lapply(unique(data$grouping), function(key) metric_comparison(data[data$grouping == key, ], scale)),
    tags$details(tags$summary("R calculation for one group"), metric_example(run, data)),
    tags$details(tags$summary("Tidy results and calculation details"), metric_detail(run, data)))
}
