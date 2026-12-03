# Independent checks against the retained source, not a reconstruction from chart colours.
source("dev/workbench-vision/guided/app.R")
stopifnot(inherits(guided_vision_app(), "shiny.appobj"))
# Two app sessions share the read-only fixture. Their selections, masks and cached summaries are private.
for (use_mask in c(TRUE, FALSE)) {
  shiny::testServer(server, {
    session$setInputs(main_nav = "visualize", lens = "day", variable = "MEDI", people = ids,
      question = "peak", window = "all", scale = "symlog", style = "ribbon", comparison = "person",
      inspected_day = "IZTECH_S004/2025-01-24", clock = "600", width = "30")
    if (use_mask) session$setInputs(mask_high = TRUE)
    cell <- dplyr::filter(all_bins(), Id == "IZTECH_S004", date == as.Date("2025-01-24"), start == 600L)
    stopifnot(identical(masked(), use_mask), cell$observed == if (use_mask) 21L else 30L)
  })
}
full_source <- as.data.frame(readRDS(fixture))
stopifnot(identical(ids, sprintf("IZTECH_S%03d", 1:4)))
source_data <- full_source[full_source$Id %in% ids, ]
source_date <- as.Date(source_data$Datetime, tz = zone)
source_min <- as.integer(format(source_data$Datetime, "%H", tz = zone)) * 60L +
  as.integer(format(source_data$Datetime, "%M", tz = zone))
group <- paste(source_data$Id, source_date)
stopifnot(length(unique(group)) == 24L, all(table(group) == 1440L))
for (stamps in split(source_data$Datetime, source_data$Id)) {
  stopifnot(all(diff(as.numeric(sort(stamps))) == 60))
}
stopifnot(identical(sort(unname(width_choices)), c(5L, 15L, 30L, 60L)))
for (variable in names(measure_names)) {
  for (width in width_choices) {
    bins <- exposure_bins(raw, variable, width)
    key <- paste(bins$Id, bins$date, bins$start)
    groups <- paste(group, source_min - source_min %% width)
    explicit <- is.finite(source_data[[variable]]) & !source_data$is.implicit
    expected <- tapply(source_data[[variable]][explicit], groups[explicit], mean)
    stopifnot(length(expected) == nrow(bins), all(bins$observed == width),
              isTRUE(all.equal(bins$level, as.numeric(expected[key]), tolerance = 1e-12)))
    for (id in ids) {
      x <- filter(bins, Id == id)
      plot <- make_map(x, width, "symlog", map_domain(bins), id)
      # Prove the last date, local midnight, every cell value and its real footprint.
      built <- ggplot_build(plot)
      tiles <- built$data[[1]]
      stopifnot(identical(as.character(plot$data$date), as.character(x$date)),
                all(as.numeric(plot$data$Time) == x$start * 60),
                isTRUE(all.equal(plot$data$value, x$level, tolerance = 1e-12)),
                all(tiles$xmin == x$start * 60), all(tiles$xmax == (x$start + width) * 60),
                all(tiles$y == -as.numeric(x$date)), all(is.finite(tiles$y)))
    }
    for (window in c("all", "first", "last")) {
      days <- available_dates(all_days, ids, window)
      subset <- semi_join(bins, days, by = c("Id", "date"))
      for (question in c("peak", "spread")) {
        picks <- guided_intervals(subset, width, question)
        for (i in seq_len(nrow(picks))) {
          p <- picks[i, ]
          data <- subset[subset$Id == p$Id, ]
          value_by_clock <- split(data$level, factor(data$start, levels = sort(unique(data$start))))
          score <- if (question == "peak") vapply(value_by_clock, median, 0) else
            vapply(value_by_clock, function(v) diff(range(v)), 0)
          stopifnot(p$start == as.numeric(names(score)[which.max(score)]),
                    isTRUE(all.equal(p$score, max(score))))
          values <- data[data$start == p$start, ]
          if (question == "spread") stopifnot(p$level == max(values$level), p$low_level == min(values$level),
                                               p$low_level == values$level[values$date == p$low_date])
          else stopifnot(abs(p$level - p$score) == min(abs(values$level - p$score)))
        }
      }
    }
  }
}
for (id in ids) {
  x <- source_data[source_data$Id == id, ]
  for (variable in c(names(measure_names), "AMB.LIGHT")) {
    g <- recording_minutes(raw, id, variable)
    stopifnot(identical(range(g$Datetime), range(x$Datetime)), !any(g$state == "Outside file"), nrow(g) == nrow(x),
              sum(g$state == "Missing") == sum(!is.finite(x[[variable]]) | x$is.implicit))
    if (variable != "AMB.LIGHT") {
      stopifnot(sum(g$state == "Measured zero") == sum(x[[variable]] == 0),
                sum(g$state == "Above zero") == sum(x[[variable]] > 0),
                sum(g$state == "Below zero") == sum(x[[variable]] < 0))
    }
  }
}
# Retain real readings for a file starting at 13:00 and ending at 18:29 two days later.
# Remove the middle date and one interior minute to distinguish in-file gaps from exterior time.
start_date <- as.Date("2025-01-07")
first <- as.POSIXct("2025-01-07 13:00", tz = zone)
last <- as.POSIXct("2025-01-09 18:29", tz = zone)
partial <- filter(raw, Id == ids[3], between(Datetime, first, last), date != start_date + 1,
                  Datetime != first + 600)
g <- recording_minutes(partial, ids[3], "MEDI")
stopifnot(identical(unique(g$date), start_date + 0:2),
          identical(g$state == "Outside file", g$Datetime < first | g$Datetime > last),
          identical(g$state == "Missing", g$date == start_date + 1 | g$Datetime == first + 600),
          sum(g$state[g$date == start_date] == "Outside file") == 780L,
          sum(g$state[g$date == start_date + 2] == "Outside file") == 330L,
          interval_outside_file(start_date, 720, 60, first, last),
          !interval_outside_file(start_date, 775, 15, first, last),
          !interval_outside_file(start_date + 1, 720, 60, first, last),
          !interval_outside_file(start_date + 2, 1080, 30, first, last),
          interval_outside_file(start_date + 2, 1110, 30, first, last))
strips <- ggplot_build(make_coverage(g, list(date = start_date)))$data[[1]]
row <- round((strips$ymin + strips$ymax) / 2)
exterior <- strips$fill == coverage_colours[["Outside file"]]
middle <- row == 2 & strips$fill == coverage_colours[["Missing"]]
stopifnot(sum(exterior) == 2L,
          strips$xmin[exterior & row == 3] == 0, strips$xmax[exterior & row == 3] == 13,
          strips$xmin[exterior & row == 1] == 18.5, strips$xmax[exterior & row == 1] == 24,
          sum(middle) == 1L, strips$xmin[middle] == 0, strips$xmax[middle] == 24)
one <- recording_minutes(filter(partial, Datetime == first), ids[3], "MEDI")
stopifnot(nrow(one) == 1440L, sum(one$state == "Outside file") == 1439L,
          one$state[one$Datetime == first] == light_status(partial$MEDI[partial$Datetime == first]))
person <- tail(ids, 1)
for (scenario in list(c("last","2025-01-22","2025-01-24"), c("first","2025-01-26","2025-01-24"))) {
  days <- available_dates(all_days, ids, scenario[1])
  selected <- eligible_day(days, day_key(person, as.Date(scenario[2])))
  stopifnot(days$Id[selected] == person, as.character(days$date[selected]) == scenario[3])
  stopifnot(eligible_day(days, day_key(person, as.Date(scenario[3]))) == selected)
}
f <- list(Id = person, date = as.Date("2025-01-24"), start = 840L)
stopifnot(identical(light_status(c(-1, 0, .001, 1, NA_real_)),
                    c("Below zero", "Measured zero", "Above zero", "Above zero", "Missing")))
bins <- exposure_bins(raw, "MEDI", 30L)
ref <- comparison_bins(bins, f, 30L, "person")
all_ref <- comparison_bins(bins, f, 30L, "people")
reference_rows <- bins[!(bins$Id == f$Id & bins$date == f$date) & bins$start == f$start, ]
expected <- median(tapply(reference_rows$level, reference_rows$Id, median))
stopifnot(all_ref$typical[all_ref$start == f$start] == expected,
          all_ref$n_days[all_ref$start == f$start] == 23L)
other <- list(Id = ids[2], date = as.Date("2025-01-10"))
one_ref <- comparison_bins(bins, f, 30L, "date", other)
other_minutes <- profile_minutes(raw, other, "MEDI")
stopifnot(isTRUE(all.equal(one_ref$typical[one_ref$start == f$start],
  mean(other_minutes$reading[other_minutes$minute >= 840 & other_minutes$minute < 870]))))
# Reconstruct the owner's paired-day example directly from the explicit source minutes.
example <- list(Id = person, date = as.Date("2025-01-26"), start = 960L)
paired_day <- list(Id = person, date = as.Date("2025-01-25"))
block <- subset(raw, !is.implicit & is.finite(MEDI) & minute >= 960L & minute < 990L)
day_means <- aggregate(MEDI ~ Id + date, block, mean)
held <- day_means$Id == example$Id & day_means$date == example$date
other_dates <- day_means[!held, ]
expected <- c(person = median(other_dates$MEDI[other_dates$Id == person]),
              people = median(tapply(other_dates$MEDI, other_dates$Id, median)),
              date = other_dates$MEDI[other_dates$Id == person & other_dates$date == paired_day$date])
for (mode in names(expected)) {
  result <- comparison_bins(bins, example, 30L, mode, paired_day)
  stopifnot(isTRUE(all.equal(result$typical[result$start == example$start], expected[[mode]])))
}
stopifnot(all(table(block$Id, block$date) %in% c(0L, 30L)), nrow(day_means) == 24L,
          identical(pretty_lux(c(day_means$MEDI[held], expected)), c("29,036", "294", "102", "406")))
bands <- make_map(filter(bins, Id == person), 30L, "symlog", map_domain(bins), "bands", banded = TRUE)
day_means <- bins$level[bins$Id == person]
expected_band <- 1L + (day_means >= 1) + (day_means >= 10) + (day_means >= 100) +
  (day_means >= 1000) + (day_means >= 10000)
stopifnot(all(as.integer(bands$data$value) == expected_band),
  identical(unname(ggplot_build(bands)$data[[1]]$fill), unname(band_colours[expected_band])))
for (scale in c("symlog", "linear")) {
  profile <- make_profile(raw, f, "MEDI", 30L, scale, "point", ref)
  axes <- ggplot_build(profile)$layout$panel_params[[1]]
  stopifnot(identical(axes$x$get_labels(), clock_label(seq(0, 1440, by = 360))),
            "0" %in% axes$y$get_labels(), length(axes$y$get_labels()) > 1)
  narrow <- make_profile(raw, f, "MEDI", 30L, scale, "ribbon", one_ref, other_minutes, narrow = TRUE)
  stopifnot(identical(ggplot_build(narrow)$layout$panel_params[[1]]$x$get_labels(),
                      c("00:00", "12:00", "24:00")))
  for (width in width_choices) {
    day_reference <- comparison_bins(exposure_bins(raw, "MEDI", width), f, width, "date", other)
    for (style in profile_styles) {
      p <- make_profile(raw, f, "MEDI", width, scale, style, day_reference, other_minutes)
      built <- ggplot_build(p)
      geom_layer <- function(geom) which(vapply(p$layers, function(layer) inherits(layer$geom, geom), TRUE))
      stripe_layer <- which(vapply(p$layers, function(layer) class(layer$geom)[1] == "GeomRect", TRUE))
      stopifnot(length(stripe_layer) == 1L)
      stripe <- built$data[[stripe_layer]]
      stopifnot(stripe$xmin == f$start * 60, stripe$xmax == (f$start + width) * 60)
      if (style == "tile") {
        cells <- built$data[[geom_layer("GeomBin2d")]]
        stopifnot(sum(cells$count) == 1440L, all(is.finite(cells$x)), all(is.finite(cells$y)))
      }
      if (style == "box") {
        vals <- profile_minutes(raw, f, "MEDI")
        expected <- tapply(vals$reading, vals$minute %/% width, quantile, probs = .75)
        boxes <- built$data[[geom_layer("GeomBoxplot")]]
        stopifnot(nrow(boxes) == 1440L / width, isTRUE(all.equal(map_scale(scale)$inverse(boxes$upper),
          as.numeric(expected), tolerance = 1e-10)))
      }
      if (style == "ribbon") {
        ribbons <- built$data[geom_layer("GeomRibbon")]
        stopifnot(length(ribbons) == 1, nrow(ribbons[[1]]) == 1440, all(ribbons[[1]]$ymin == 0),
          any(vapply(built$data[geom_layer("GeomLine")],
            function(line) nrow(line) == 1440 && all(line$linetype == "dashed"), TRUE)))
      }
    }
  }
}
stopifnot(!"hex" %in% profile_styles)
# Reconcile the lookup with all 17 source participants, even for peers hidden from the map.
full_dates <- as.Date(full_source$Datetime, tz = zone)
stopifnot(setequal(day_key(inspection_dates$Id, inspection_dates$date), unique(day_key(source_data$Id, source_date))),
          nrow(recordings$calendar) == sum(full_dates %in% inspection_dates$date), nrow(recordings$calendar) == 41760L)
for (i in seq_len(nrow(inspection_dates))) {
  day <- inspection_dates[i, ]
  peers <- setdiff(unique(full_source$Id[full_dates == day$date]), day$Id)
  stopifnot(setequal(peers, filter(calendar_days, date == day$date, Id != day$Id)$Id))
}
gap_day <- list(Id = person, date = as.Date("2025-01-24"), start = 600L)
masked_data <- mask_high_readings(recordings$calendar, "MEDI", TRUE)
stopifnot(identical(masked_data$LIGHT, recordings$calendar$LIGHT),
          identical(mask_high_readings(recordings$calendar, "MEDI", FALSE), recordings$calendar),
          identical(mask_high_readings(data.frame(MEDI=c(4999,5000,5001,NA)), "MEDI", TRUE)$MEDI,
                    c(4999,5000,NA,NA)))
for (v in c("MEDI","LIGHT")) {
  for (mask in c(FALSE, TRUE)) {
    d <- mask_high_readings(recordings$calendar, v, mask)
    all_calendar_bins <- exposure_bins(d, v, 30L)
    cmp <- comparison_bins(all_calendar_bins, example, 30L, "calendar")
    peer <- full_source$Id == "IZTECH_S005" & full_dates == example$date &
      format(full_source$Datetime, "%H", tz = zone) == "16" &
      as.integer(format(full_source$Datetime, "%M", tz = zone)) < 30L
    expected <- full_source[[v]][peer & !full_source$is.implicit]
    if (mask) expected <- expected[expected <= 5000]
    local <- filter(cmp, start == 960)
    if (length(expected) == 30L) stopifnot(nrow(local) == 1L, local$n_people == 1L, isTRUE(all.equal(local$typical, mean(expected))))
    else stopifnot(!nrow(local))
    empty <- comparison_bins(all_calendar_bins, list(Id=ids[1],date=as.Date("2024-12-25")),30L,"calendar")
    stopifnot(!nrow(empty))
  }
}
original <- source_data$MEDI[source_data$Id == person & source_date == gap_day$date & source_min >= 600 & source_min < 630]
observed_values <- original[original <= 5000]
gap_date <- tibble(Id = gap_day$Id, date = gap_day$date)
stats <- interval_summary(masked_data, gap_date, "MEDI", 600, 30)
stopifnot(length(original) == 30L, stats$n == 21L, identical(stats[c("mean","min","median","max")],
  list(mean=mean(observed_values), min=min(observed_values), median=median(observed_values), max=max(observed_values))))
masked_bins <- exposure_bins(masked_data, "MEDI", 30L)
day_tiles <- filter(masked_bins, Id == person, date == gap_day$date)
mapped <- ggplot_build(make_map(day_tiles, 30L, "symlog", map_domain(masked_bins), "gap"))$data[[1]]
stopifnot(identical(mapped$fill == "#dddfe0", day_tiles$observed != 30L))
states <- setdiff(names(coverage_colours), "Channel present")
grid <- recording_minutes(masked_data, person, "MEDI")
day_counts <- coverage_counts(grid, gap_day$date, states)
stopifnot(sum(day_counts$selected) == 1440L, sum(day_counts$overview) == 7200L,
          day_counts$selected[day_counts$state == "Missing"] == sum(source_data$Id == person & source_date == gap_day$date & source_data$MEDI > 5000),
          all(grid$state[grid$date == gap_day$date & grid$minute >= 600 & grid$minute < 630] ==
            ifelse(original > 5000,"Missing", light_status(original))))
example_date <- tibble(Id = example$Id, date = example$date)
zero_day <- interval_summary(masked_data, example_date, "MEDI", 240, 30)
empty_interval <- interval_summary(masked_data, gap_date, "MEDI", 625, 5)
stopifnot(zero_day$n == 30L, zero_day$max == 0, empty_interval$n == 0L, is.na(empty_interval$median))

# Recompute compact group rows directly from the source, including incomplete comparison days.
full_clock <- as.integer(format(full_source$Datetime, "%H", tz = zone)) * 60L +
  as.integer(format(full_source$Datetime, "%M", tz = zone))
for (focus_date in c("2025-01-22", "2025-01-24")) {
  focus <- list(Id = person, date = as.Date(focus_date))
  held <- full_source$Id == focus$Id & full_dates == focus$date
  for (mode in c("person", "people", "calendar", "date", "none")) {
    population <- if (mode == "calendar") calendar_days else all_days
    members <- comparison_members(population, focus, mode, paired_day)
    eligible <- switch(mode, person = full_source$Id == person, people = full_source$Id %in% ids,
      calendar = full_dates == focus$date & full_source$Id != person,
      date = full_source$Id == paired_day$Id & full_dates == paired_day$date, none = FALSE)
    for (width in width_choices) {
      expected_minutes <- eligible & !held & !full_source$is.implicit & is.finite(full_source$MEDI) &
        full_source$MEDI <= 5000 & full_clock >= 600 & full_clock < 600 + width
      x <- full_source$MEDI[expected_minutes]
      summary <- interval_summary(masked_data, members, "MEDI", 600, width)
      stopifnot(summary$n == length(x))
      if (length(x)) {
        stopifnot(identical(unname(unlist(summary[c("min","median","max")])), c(min(x),median(x),max(x))))
      } else stopifnot(all(is.na(unlist(summary[c("min","median","max")]))))
      if (focus_date == "2025-01-22" && mode == "people" && width == 30L) {
        stopifnot(summary$n > width * sum(masked_bins$Id %in% ids & masked_bins$start == 600 &
          !(masked_bins$Id == person & masked_bins$date == focus$date) & masked_bins$observed == width))
      }
    }
  }
}
observed <- profile_minutes(masked_data, gap_day, "MEDI")
stopifnot(all(vapply(split(observed$minute, observed$run), function(x) all(diff(x) == 1L), TRUE)))
aggregate_plot <- make_profile(masked_data, gap_day, "MEDI", 30L, "symlog", "ribbon", ref)
stopifnot(sum(vapply(aggregate_plot$layers,function(l) inherits(l$geom,"GeomRect"),TRUE)) == 1L,
          sum(vapply(aggregate_plot$layers,function(l) inherits(l$geom,"GeomRibbon"),TRUE)) == 1L)
# Removing two real readings in a test copy creates a gap and an isolated minute.
gapped <- filter(raw, !(Id == f$Id & date == f$date & minute %in% c(600L, 602L)))
observed <- profile_minutes(gapped, f, "MEDI")
stopifnot(all(vapply(split(observed$minute, observed$run), function(x) all(diff(x) == 1), TRUE)),
          any(table(observed$run) == 1L))
coverage <- ggplot_build(make_coverage(recording_minutes(raw, person, "AMB.LIGHT"), f))
axis <- coverage$layout$panel_params[[1]]
labels <- coverage$data[[2]]
marked <- which(labels$fontface == "bold")
stopifnot(length(marked) == 1, identical(labels$label[marked], "24 Jan"),
          coverage$data[[3]]$y == labels$y[marked], coverage$data[[3]]$x < min(coverage$data[[1]]$xmin),
          labels$colour[marked] == coverage$data[[3]]$colour, !labels$colour[marked] %in% coverage_colours,
          all(coverage$data[[1]]$ymax - coverage$data[[1]]$ymin < .77),
          identical(axis$x$get_labels(), clock_label(seq(0, 1440, by = 360))))
stopifnot(identical(pretty_lux(c(0, .0001)), c("0", "<0.01")))
cat(build, "passed source, binning, tile placement, question, comparison and coverage checks.\n")
print(as.data.frame(guided_intervals(exposure_bins(raw, "MEDI", 60), 60)[c("Id","date","start","typical","level")]))
print(as.data.frame(guided_intervals(exposure_bins(raw, "MEDI", 60), 60, "spread")[c("Id","date","low_date","start","score")]))
print(vapply(c("LightLogR", "shiny", "bslib", "dplyr", "ggplot2", "lubridate", "scales", "digest"),
             function(pkg) as.character(packageVersion(pkg)), ""))
cat(R.version.string, "\n")
