# All timing is local to the applied Visualize rule. Empty slots, including
# explicit gaps, already have a missing value in visualization_observations().
# Check a whole recording day before selecting a group such as a work shift.
typical_dates <- function(obs, zone) {
  days <- dplyr::summarise(obs,
    observed = sum(is.finite(.data$value)),
    anchor = as.numeric(dplyr::first(.data$instant)),
    seconds = if (all(.data$regular)) dplyr::first(.data$epoch) else NA_real_,
    .by = c("file", "date"))
  bounds <- dashboard_day_boundaries(days$date, zone)
  position <- function(x) ceiling((as.numeric(x) - days$anchor) / days$seconds - 1e-8)
  days$expected <- position(bounds$end) - position(bounds$start)
  days$expected[!is.finite(days$expected) | days$expected <= 0] <- NA_real_
  days$anchor <- NULL
  days
}

# One median per recording, local date and clock interval. Both occurrences
# of a repeated hour contribute to the same date. An absent hour stays empty.
typical_intervals <- function(obs, dates, basis, cells, width, group, level = "display",
                              rows = typical_window(obs, cells)) {
  if (level == "display") {
    rows <- rows[rows$group %in% match(group, basis$group_names), ]
  } else if (nzchar(level)) {
    value <- typical_values(basis, level)[rows$row]
    rows <- rows[value %in% group, ]
  }
  rows <- rows[c("file", "date", "second", "value")]
  files <- unique(rows[c("file", "date")])
  days <- dplyr::semi_join(dates, files, by = c("file", "date"))
  days$person <- basis$people[days$file]
  days$recording <- basis$files[days$file]
  rows <- rows[is.finite(rows$value), , drop = FALSE]
  rows$bin <- floor(rows$second / width) * width
  medians <- dplyr::summarise(rows, value = stats::median(.data$value), readings = dplyr::n(),
    .by = c("file", "date", "bin"))
  list(dates = days, medians = medians)
}

# Reduce parallel recordings before comparing dates. A faster recording
# cannot give a participant extra weight. A participant-date counts once.
typical_daily <- function(intervals, coverage) {
  days <- intervals$dates
  days$include <- if (coverage == "available") days$observed > 0 else
    !is.na(days$expected) & days$observed >= .8 * days$expected
  values <- dplyr::inner_join(intervals$medians, days[days$include, ],
    by = c("file", "date"), relationship = "many-to-one")
  daily <- dplyr::summarise(values, value = stats::median(.data$value),
    .by = c("person", "date", "bin"))
  used <- dplyr::distinct(values, .data$file, .data$date)
  days$used <- dplyr::left_join(
    dplyr::select(days, "file", "date"), dplyr::mutate(used, present = TRUE),
    by = c("file", "date"))$present %in% TRUE
  list(dates = days, values = daily, files = values[c("file", "date", "bin")])
}

typical_profile <- function(daily, choice, width) {
  dates <- daily$dates
  values <- daily$values
  if (choice$by == "participant") {
    dates <- dates[dates$person == choice$person, , drop = FALSE]
    values <- values[values$person == choice$person, , drop = FALSE]
  }
  contributions <- values
  if (choice$by != "participant" && choice$weight == "person") {
    contributions <- dplyr::summarise(values, value = stats::median(.data$value),
      .by = c("person", "bin"))
  }
  # The same vector feeds the centre and both bands, before display scaling.
  # Calculate only the intervals that have a value, then restore the empty bins.
  edges <- seq(0, 86400 - width, by = width)
  index <- match(values$bin, edges)
  distinct <- !duplicated(values[c("person", "bin")])
  counts <- data.frame(bin = edges, people = tabulate(index[distinct], length(edges)),
    days = tabulate(index, length(edges)))
  parts <- split(contributions$value, factor(contributions$bin, levels = edges))
  line <- choice$line %||% "median"
  sd_bands <- identical(choice$bands, "sd")
  widths <- sort(typical_widths(choice))
  limits <- vapply(parts, function(x) {
    if (!length(x)) return(rep(NA_real_, 6L))
    middle <- stats::median(x)
    point <- switch(line, min = min(x), mean = mean(x), median = middle, max = max(x))
    # The band threshold counts the same contributions used
    # for the line. Missing bounds break both ribbons without losing it.
    if (length(x) < 3L) return(c(point, middle, rep(NA_real_, 4L)))
    if (sd_bands) {
      spread <- stats::sd(x)
      bounds <- mean(x) + c(-widths[2], -widths[1], widths) * spread
    } else {
      tail <- (100 - widths) / 200
      bounds <- stats::quantile(x, c(rev(tail), 1 - tail), type = 7, names = FALSE)
    }
    c(point, middle, bounds)
  }, numeric(6))
  curve <- cbind(counts, n = lengths(parts), estimate = limits[1, ], median = limits[2, ],
    outer_low = limits[3, ], inner_low = limits[4, ], inner_high = limits[5, ], outer_high = limits[6, ])
  rownames(curve) <- NULL
  list(curve = curve, days = dates, daily = values)
}

typical_line <- function(choice) {
  switch(choice$line %||% "median", min = "Min", mean = "Mean", median = "Median", max = "Max")
}

typical_widths <- function(choice) {
  if (identical(choice$bands, "sd")) c(choice$inner %||% 1, choice$outer %||% 2)
  else c(choice$inner %||% 50, choice$outer %||% 95)
}

# Inputs keep their identity when widths cross. The narrower interval
# always uses the inner bounds and darker ink. Equal widths coincide.
typical_inks <- function(choice) {
  sizes <- typical_widths(choice)
  ifelse(sizes == min(sizes), "inner", "outer")
}

typical_band_labels <- function(choice) {
  widths <- typical_widths(choice)
  if (identical(choice$bands, "sd")) paste("Mean \u00b1", widths, "SD")
  else paste0("Central ", widths, "%")
}

typical_band_issue <- function(choice) {
  sizes <- typical_widths(choice)
  valid <- length(sizes) == 2L && is.numeric(sizes) && all(is.finite(sizes)) && all(sizes > 0)
  if (identical(choice$bands, "sd")) {
    if (!valid) return("Enter a positive number of standard deviations for each band.")
  } else if (!valid || any(sizes > 100)) {
    return("Enter a percentage greater than 0 and up to 100 for each band.")
  }
  NULL
}

typical_unit <- function(choice) {
  if (choice$by == "participant") "dates" else
    if (choice$weight == "person") "people" else "participant-days"
}

typical_weight <- function(choice) {
  if (choice$by == "participant") "Equal per date" else
    if (choice$weight == "person") "Equal per person" else "Equal per participant-day"
}

typical_label <- function(choice) {
  if (choice$by == "everyone") return("Everyone")
  if (choice$by == "group") {
    if (is.null(choice$level) || choice$level == "display") return(choice$group)
    return(paste(typical_level_name(choice$level), choice$group, sep = " \u00b7 "))
  }
  if (choice$group %in% c("", "All observations", choice$person)) return(choice$person)
  paste(choice$person, choice$group, sep = " \u00b7 ")
}

typical_rule <- function(choice) {
  if (choice$coverage == "available") "All dates with values" else "At least 80% of a full day"
}

typical_spread <- function(choice) {
  bands <- unique(typical_band_labels(choice)[c(choice$half, choice$wide)])
  line <- typical_line(choice)
  if (!length(bands)) return(paste(line, "only"))
  paste(line, "with", paste(bands, collapse = " and "), "where at least 3", typical_unit(choice), "contribute")
}

# A NULL inspection refers to the whole local date. Its statistics use
# the selected observations directly, independent of the plot resolution.
typical_row <- function(x, start) {
  if (is.null(start)) x$whole$curve else x$curve[x$curve$bin == start, ]
}

typical_readout <- function(x, start, width, choice) {
  row <- typical_row(x, start)
  out <- data.frame(
    Interval = if (is.null(start)) "Whole day" else
      paste(visualization_clock(start), visualization_clock(start + width), sep = "\u2013"),
    People = row$people, Participant_days = row$days)
  out[[typical_line(choice)]] <- row$estimate
  widths <- typical_widths(choice)
  for (i in which(c(choice$half, choice$wide))) {
    names <- if (identical(choice$bands, "sd"))
      paste0("Mean", c("_minus_", "_plus_"), widths[i], "_SD") else
      paste0("P", 50 + c(-1, 1) * widths[i] / 2)
    columns <- paste0(typical_inks(choice)[i], c("_low", "_high"))
    out[names] <- row[columns]
  }
  out
}
