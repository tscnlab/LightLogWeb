profile_note <- function(day) {
  runs <- visualization_profile_runs(day)
  if (!anyDuplicated(runs$run))
    return(
      "No consecutive readings at a known interval. Individual readings appear as points."
    )
  seconds <- format(runs$epoch[which(duplicated(runs$run))[1L]], trim = TRUE)
  paste0(
    "Only readings ",
    seconds,
    " seconds apart are joined. Gaps stay blank. Points mark isolated readings and short flat segments."
  )
}

summary_marks <- function(v, s) {
  if (!any(v$days$status == "Included")) return(NULL)
  if (s$plot == "dots") {
    dots <- summary_points(v, "Summary")
    return(dots[c("Id", "date", "value", "y")])
  }
  bins <- summary_bins(v, s$plot)
  if (!nrow(bins)) return(NULL)
  order <- unlist(s$histogram_stack_bottom_to_top, use.names = FALSE)
  if (length(order)) summary_stack_bins(bins, order) else bins
}

daily_rows <- function(prepared, s) {
  data <- ungroup(prepared)
  valid <- readings_scope(data)
  tree <- if (isTRUE(s$hierarchy))
    summary_hierarchy(
      list(
        data = data,
        timezone = lubridate::tz(data$Datetime),
        grouping_source_id = s$source_id
      ),
      s$grouping,
      valid
    )
  d <- data[valid, , drop = FALSE]
  recording <- group_by(d, across(all_of(preparation_identity_columns(d))))
  files <- group_keys(recording)
  file_names <- make.unique(do.call(
    paste,
    c(lapply(files, as.character), sep = " \u00b7 ")
  ))
  group <- if (length(s$category)) as.character(d[[s$category]]) else
    NA_character_
  members <- unique(data.frame(Id = as.character(d$Id), category = group))
  reading <- as.numeric(d[[s$measurement]])
  implicit <- d[["is.implicit"]]
  if (!is.null(implicit)) reading[is.na(implicit) | implicit] <- NA_real_
  reading[!is.finite(reading)] <- NA_real_
  times <- lubridate::with_tz(d$Datetime, s$timezone)
  rows <- data.frame(
    Id = as.character(d$Id),
    Datetime = times,
    date = as.Date(times, tz = s$timezone),
    reading = reading,
    file = group_indices(recording)
  )
  if (length(s$sources))
    rows$mapped <- channel_mask(
      list(provenance = list(append_merge = list(source_records = s$sources))),
      d,
      s$origin
    )
  if (length(tree)) rows$leaf <- tree$row_leaf
  list(
    rows = rows,
    files = file_names,
    members = members[order(members$Id), , drop = FALSE],
    variables = stats::setNames(s$label, s$measurement),
    category = s$category,
    hierarchy = tree,
    zone = s$timezone,
    excluded_rows = sum(!valid)
  )
}

summary_display <- function(v, dates = FALSE) {
  number <- function(x)
    if (length(x) && is.finite(x)) summary_number(x) else "Unknown"
  hours <- function(a, b)
    if (is.finite(a) && is.finite(b)) paste0(number(a), " / ", number(b)) else
      "Unknown"
  x <- if (dates) v$days else result_labels(v)
  if (!nrow(x)) return(data.frame(Selection = "No dates in this group"))
  bind_rows(lapply(seq_len(nrow(x)), function(i) {
    r <- x[i, ]
    value <- if (is.finite(r$value)) paste(number(r$value), v$unit) else if (
      dates
    )
      r$status else if (!r$days) "No observations" else if (
      r$days == r$unmapped
    )
      "No channel in source" else if (r$unavailable > 0) "Unavailable" else
      "Excluded"
    if (dates) {
      out <- tibble(
        Participant = r$Id,
        Date = as.character(r$date),
        Value = if (r$note == channel_absence) "No channel" else value
      )
      if (v$focus == "duration_above_250")
        out[["First reached"]] <- if (is.finite(r$first_s))
          visualization_clock(r$first_s) else if (isTRUE(r$value == 0))
          "Not reached" else "Unavailable"
      out[["Recorded h"]] <- hours(r$recorded_h, r$expected_h)
      out$Status <- paste(
        c(
          if (nzchar(r$note)) r$note else r$status,
          if (isTRUE(r[["group_h"]] < r$recorded_h))
            paste(number(r$group_h), "h in this group")
        ),
        collapse = " \u00b7 "
      )
      return(out)
    }
    details <- c(
      if (r$excluded) paste(r$excluded, "excluded"),
      if (r$unavailable) paste(r$unavailable, "unavailable"),
      if (r$unmapped) paste(r$unmapped, "without channel"),
      if (r$partial) paste(r$partial, "partial included"),
      if (isTRUE(r$used_h != r$recorded_h)) paste(number(r$used_h), "h used")
    )
    out <- tibble(Selection = r$label, Mean = value, People = r$people)
    out[["Days used"]] <- paste0(r$included, " / ", r$days - r$unmapped)
    out[["Recorded h"]] <- hours(r$recorded_h, r$expected_h)
    out$Notes <- paste(details, collapse = ", ")
    out
  }))
}

result_labels <- function(v) {
  overall <- v$overall
  path <- v$path$label
  overall$label <- if (length(path)) paste(path, collapse = " / ") else
    "Overall"
  if (!is.null(v$children)) return(bind_rows(overall, v$children))
  groups <- if (length(v$category)) mutate(v$groups, label = category)
  people <- mutate(
    v$people,
    label = if (length(v$category)) paste(category, Id, sep = " \u00b7 ") else
      Id
  )
  bind_rows(overall, groups, people)
}

summary_trace <- function(v, b) {
  x <- v$days
  if (!nrow(x)) return(data.frame(Selection = "No dates in this group"))
  i <- if (any(x$status == "Included")) which(x$status == "Included")[1L] else
    1L
  r <- x[i, ]
  d <- b$rows
  use <- d$Id == r$Id & d$date == r$date
  if ("mapped" %in% names(d)) use <- use & d$mapped
  if (NROW(v$path) > 0L)
    use <- use &
      b$hierarchy$ancestors[d$leaf, nrow(v$path)] == tail(v$path$node, 1L)
  d <- d[use, , drop = FALSE]
  d <- d[order(d$Datetime), , drop = FALSE]
  if (!nrow(d))
    return(data.frame(
      Participant = r$Id,
      Date = as.character(r$date),
      Status = r$note
    ))
  observed <- is.finite(d$reading)
  target <- switch(
    v$focus,
    duration_above_250 = d$reading >= 250,
    duration_above_1000 = d$reading >= 1000,
    duration_below_1 = d$reading <= 1
  )
  row <- tibble(
    Date = as.character(r$date),
    Recordings = paste(b$files[unique(d$file)], collapse = ", "),
    Observed = sum(observed)
  )
  step <- unique(diff(as.numeric(d$Datetime)))
  hits <- if (length(target)) sum(target, na.rm = TRUE)
  if (length(target)) {
    label <- switch(
      v$focus,
      duration_above_250 = "\u2265 250 lx",
      duration_above_1000 = "\u2265 1,000 lx",
      duration_below_1 = "\u2264 1 lx"
    )
    row[[label]] <- hits
  }
  if (length(step) == 1L && is.finite(step) && step > 0 && is.finite(r$value)) {
    amount <- if (length(target)) hits * step / 60 else
      sum(d$reading, na.rm = TRUE) * step / 3600
    if (isTRUE(all.equal(amount, r$value, tolerance = 1e-10))) {
      row$Calculation <- if (length(target))
        sprintf(
          "%s \u00d7 %g s \u00f7 60",
          format(hits, big.mark = ","),
          step
        ) else
        sprintf(
          "%s lx \u00d7 %g s \u00f7 3,600",
          format(sum(d$reading, na.rm = TRUE), digits = 10, big.mark = ","),
          step
        )
    }
  }
  row[["Recorded h"]] <- if (is.finite(r$recorded_h))
    summary_number(r$recorded_h) else "Unknown"
  row[["Daily value"]] <- if (is.finite(r$value))
    paste(summary_number(r$value), v$unit) else r$status
  row
}

view_cells <- function(obs, s, groups) {
  bins <- visualization_bins(obs, s$bin_seconds)
  selected <- visualization_group_window(bins, groups, s$date_window)
  list(
    cells = mutate(selected, day_row = -dense_rank(date), .by = group),
    observed = if (any(is.finite(bins$level)))
      range(bins$level[is.finite(bins$level)]) else numeric()
  )
}

map_details <- function(obs, window, s, lux) {
  marker <- s$mark
  mark <- NULL
  cells <- window$cells
  if (length(marker)) {
    bin <- floor(marker$second / s$bin_seconds) * s$bin_seconds
    members <- unique(obs$group[
      obs$file == marker$file &
        obs$date == marker$date &
        obs$second >= bin &
        obs$second < bin + s$bin_seconds
    ])
    mark <- cells[
      cells$group %in% members & cells$date == marker$date & cells$bin == bin,
      ,
      drop = FALSE
    ]
  }
  limits <- visualization_limits(
    if (s$extent == "dataset") obs$value else window$observed,
    include_zero = lux
  )
  bands <- if (s$bands && length(window$observed))
    visualization_bands(lux, window$observed, s$palette)
  list(cells = cells, mark = mark, limits = limits, bands = bands)
}

profile_readings <- function(obs, b, s, file, date, cells, groups) {
  day <- obs[obs$file == file & obs$date == date, , drop = FALSE]
  width <- s$bin_seconds
  x <- obs
  x$comparison_known <- x$regular
  dates <- distinct(cells, group, date)
  if (s$comparison == "recording") {
    scope <- semi_join(x[x$file == file, ], dates, by = c("group", "date"))
    x <- x[x$date %in% scope$date, , drop = FALSE]
  } else if (s$comparison == "all") {
    x$bin <- floor(x$second / width) * width
    x <- mutate(
      x,
      comparison_known = all(regular) && !anyNA(group),
      .by = c(file, date, bin)
    )
    x <- semi_join(x, dates, by = c("group", "date"))
  }
  use <- switch(
    s$comparison,
    recording = x$file == file & x$date != date,
    all = x$group %in% groups & !(x$file == file & x$date == date),
    calendar = x$group %in%
      groups &
      b$people[x$file] != b$people[file] &
      x$date == date,
    date = visualization_day_key(x$file, x$date) %in% s$peers,
    none = rep(FALSE, nrow(x))
  )
  other <- x[use, , drop = FALSE]
  start <- if (!isTRUE(s$whole_day)) s$start_seconds
  list(
    day = day,
    other = other,
    selected = inspect_interval(day, start, width),
    comparison = inspect_interval(other, start, width)
  )
}

interval_readout <- function(prepared, view) {
  basis <- plot_basis(prepared, view)
  slots <- visualization_slots(basis)
  obs <- visualization_observations(basis, slots, view$variable)
  groups <- match(unlist(view$display_groups), basis$group_names)
  file <- match(view$file, basis$files)
  cells <- view_cells(obs, view, groups)$cells
  selected <- profile_readings(
    obs,
    basis,
    view,
    file,
    as.Date(view$date),
    cells,
    groups
  )
  stats <- selected[c("selected", "comparison")]
  list(
    settings = view,
    groups = basis$group_names,
    data = stats,
    readout = view_table(stats, basis, view)
  )
}

profile_data <- function(obs, b, s, file, date, cells, groups) {
  selected <- profile_readings(obs, b, s, file, date, cells, groups)
  day <- selected$day
  other <- selected$other
  width <- s$bin_seconds
  direct <- if (
    s$comparison %in%
      c("calendar", "date") &&
      nrow(unique(other[c("file", "date")])) == 1L
  )
    other
  reference <- visualization_reference(other, width)
  panel <- day
  panel$panel <- rep("Day", nrow(day))
  panel$x <- panel$second
  layers <- visualization_plot_overlays(
    panel,
    b,
    s$overlays$solar,
    s$overlays$state,
    TRUE,
    s$state_value
  )
  list(
    day = day,
    reference = reference,
    direct = direct,
    layers = layers,
    selected = selected$selected,
    comparison = selected$comparison
  )
}

pattern_data <- function(obs, b, s, file, date, cells) {
  if (s$pattern == "distribution") {
    bounds <- unlist(s$distribution_clock)
    len <- bounds[["end"]] - bounds[["start"]]
    if (len < 0) len <- len + 86400
    return(visualization_distributions(obs, cells, bounds[["start"]], len))
  }
  double <- s$pattern == "double"
  rows <- visualization_temporal_window(
    obs,
    file,
    date,
    if (double) 4L else 7L,
    if (double) 2L else 1L
  )$data
  if (s$pattern == "gaps")
    return(list(gaps = visualization_gaps(rows, b$data), rows = rows))
  panels <- visualization_pattern_panels(rows, double, "Pattern")
  list(
    rows = panels,
    layers = visualization_plot_overlays(
      panels,
      b,
      s$overlays$solar,
      s$overlays$state,
      double,
      s$state_value
    )
  )
}

inspect_interval <- function(x, start, width) {
  if (is.null(start)) return(visualization_stats(x))
  visualization_stats(x[
    x$second >= start & x$second < start + width,
    ,
    drop = FALSE
  ])
}

render_view <- function(x, b, s) {
  date <- as.Date(s$date)
  width <- s$bin_seconds
  start <- if (!isTRUE(s$whole_day)) s$start_seconds
  label <- paste0(s$rendered_label, " (", s$unit, ")")
  dark <- s$dark
  pixels <- s$pixels
  graph <- switch(
    s$view,
    overview = overview_plot(
      x, x$rows$file[match(s$file, x$rows$label)], date, s$overview_axis, s$timezone,
      "Recording overview", dark, pixels
    ) + ggplot2::labs(subtitle = paste(
      overview_legend_text(), overview_page_label(x),
      sep = "\n"
    )),
    typical = typical_plot(x, s$typical, width, start, label, s$scale, dark, pixels,
      if (s$extent == "dataset") s$reading_limits),
    map = visualization_map_plot(
      x$cells,
      b,
      width,
      s$scale,
      x$bands,
      "Map",
      s$unit,
      x$limits,
      pixels,
      x$mark,
      dark,
      s$palette,
      s$layout
    ) +
      ggplot2::theme(legend.position = "bottom"),
    day = visualization_profile_plot(
      x$day,
      x$reference,
      start,
      width,
      s$geometry,
      s$scale,
      label,
      "Day",
      x$direct,
      dark,
      x$layers,
      s$day_resolution == "observed cell means",
      isTRUE(s$aligned_slots)
    ),
    coverage = visualization_coverage_plot(x, date, "Coverage", pixels, dark) +
      ggplot2::theme(legend.position = "bottom") +
      (if (!is.null(x$strips)) ggplot2::labs(subtitle = "Share of recording slots per 15-minute block")),
    patterns = switch(
      s$pattern,
      distribution = visualization_distribution_plot(
        x,
        b$group_names,
        s$scale,
        label,
        "Pattern",
        dark,
        pixels
      ),
      gaps = visualization_gap_plot(
        x$gaps,
        x$rows,
        "Pattern",
        b$zone,
        dark,
        pixels,
        date,
        start,
        width
      ),
      visualization_temporal_plot(
        x$rows,
        b,
        x$layers,
        date,
        start,
        width,
        s$scale,
        label,
        s$pattern == "double",
        dark,
        pixels,
        s$temporal_geometry
      )
    )
  )
  if (s$view == "map" && is.null(x$bands)) {
    key <- visualization_key_ticks(x$limits, s$scale, 360)
    scale <- graph$scales$get_scales("fill")
    scale$breaks <- key$value[key$lane == 1L]
    scale$labels <- key$label[key$lane == 1L]
    graph <- graph +
      ggplot2::guides(
        fill = ggplot2::guide_colourbar(
          theme = ggplot2::theme(
            legend.key.width = grid::unit(4.4, "in"),
            legend.key.height = grid::unit(0.15, "in")
          )
        )
      )
  }
  if (s$view == "map" && !is.null(x$bands))
    graph <- graph +
      ggplot2::guides(fill = ggplot2::guide_legend(ncol = 3, byrow = TRUE))
  if (s$view == "coverage") {
    aes <- if (x$regular) "fill" else "colour"
    scale <- graph$scales$get_scales(aes)
    scale$guide <- ggplot2::guide_legend(ncol = 3)
    scale$name <- NULL
  }
  if (
    s$extent == "dataset" &&
      (s$view == "day" || s$view == "patterns" && s$pattern != "gaps")
  )
    graph <- graph + ggplot2::expand_limits(y = s$reading_limits)
  graph
}

draw_summary <- function(p, s) {
  order <- unlist(s$histogram_stack_bottom_to_top, use.names = FALSE)
  if (is.null(summary_marks(p, s))) return(NULL)
  plot <- summary_plot(p, s$plot, "Summary", s$dark, order, s$pixels)
  if (s$plot == "hist_groups")
    plot <- plot +
      ggplot2::guides(fill = ggplot2::guide_legend(ncol = 3, byrow = TRUE))
  plot
}

view_table <- function(x, b, s) {
  if (s$view == "overview") return(overview_readout(x, s$timezone))
  if (s$view == "typical") {
    return(typical_readout(x, if (!isTRUE(s$whole_day)) s$start_seconds, s$bin_seconds, s$typical))
  }
  headers <- function(table) {
    if (isTRUE(s$aligned_slots)) {
      names(table)[names(table) %in% c("Observed", "Readings")] <- "Filled slots"
      names(table)[names(table) == "Expected"] <- "Recording slots"
    }
    table
  }
  if (s$view == "day") {
    f <- function(stat)
      if (is.finite(stat))
        format(signif(stat, 4), trim = TRUE, big.mark = ",") else "Unavailable"
    line <- function(r, label)
      tibble(
        Selection = label,
        Observed = r$n,
        Expected = if (is.finite(r$expected)) as.character(r$expected) else
          "Unknown",
        Min = f(r$min),
        Median = f(r$median),
        Max = f(r$max),
        Mean = f(r$mean)
      )
    return(headers(bind_rows(
      line(x$selected, "Selected day"),
      if (s$comparison != "none") line(x$comparison, "Comparison")
    )))
  }
  if (s$view == "map")
    return(headers(select(
      mutate(
        summarise(
          x$cells,
          Dates = n_distinct(date),
          Observed = sum(observed),
          Expected = if (anyNA(expected)) "Unknown" else
            format(sum(expected), big.mark = ","),
          .by = group
        ),
        Group = b$group_names[group],
        .before = 1
      ),
      -group
    )))
  if (s$view == "coverage")
    return(count(x$states, State = state, name = "Timestamps"))
  if (s$pattern == "distribution")
    return(headers(transmute(
      x,
      Group = b$group_names[group],
      Readings = n,
      Dates = dates,
      Min = signif(low, 4),
      Q1 = signif(q1, 4),
      Median = signif(midpoint, 4),
      Q3 = signif(q3, 4),
      Max = signif(high, 4)
    )))
  rows <- distinct(x$rows, row, instant, .keep_all = TRUE)
  headers(tibble(
    From = min(rows$date),
    Through = max(rows$date),
    Observed = sum(is.finite(rows$value)),
    Expected = if (all(rows$regular)) as.character(nrow(rows)) else "Unknown"
  ))
}

display_groups <- function(data, s) {
  labels <- s$spec$keys
  group <- grouping_partition(
    grouping_key_frame(
      list(
        data = data,
        timezone = lubridate::tz(data$Datetime),
        grouping_source_id = s$source_id
      ),
      spec = s$spec
    ),
    labels
  )
  names <- if (!length(labels)) "All observations" else
    do.call(
      paste,
      c(
        lapply(group$keys[labels], function(x) {
          x <- as.character(x)
          x[is.na(x)] <- "(unknown)"
          x
        }),
        sep = " \u00b7 "
      )
    )
  list(index = group$index, names = make.unique(names), keys = group$keys[labels])
}

readings_scope <- function(data) {
  !is.na(data$Id) &
    nzchar(trimws(as.character(data$Id))) &
    is.finite(as.numeric(data$Datetime))
}

recording_intervals <- function(data) {
  groups <- visualization_files(data)
  file <- character(nrow(data))
  for (i in seq_along(groups$rows)) file[groups$rows[[i]]] <- groups$files[i]
  list(file = file, grid = metric_grid(data, file))
}

metric_readings <- function(
  prepared,
  recordings,
  timezone,
  minimum,
  exclude_irregular
) {
  data <- dplyr::ungroup(prepared)
  grid <- recordings$grid
  eligible <- !nzchar(grid$issue)
  if (any(!eligible) && !exclude_irregular)
    stop(
      "Uneven sampling. Check the original files or exclude the affected recordings in Metrics."
    )
  times <- stats::setNames(grid$epoch[eligible], grid$file[eligible])
  source <- list(
    data = data,
    timezone = lubridate::tz(data$Datetime),
    grouping_source_id = metric_context$source_id
  )
  frame <- grouping_key_frame(source, spec = metric_context$groups)
  keep <- which(readings_scope(data) & recordings$file %in% names(times))
  if (!length(keep)) stop("No regular recordings remain for Metrics.")
  keep <- keep[order(frame$participant[keep], data$Datetime[keep])]
  parts <- attr(frame, "category_components")
  frame <- frame[keep, , drop = FALSE]
  if (length(parts))
    attr(frame, "category_components") <- parts[keep, , drop = FALSE]
  data <- data[keep, , drop = FALSE]
  variables <- metric_context$variables
  masks <- list()
  appended <- length(metric_context$sources) > 0L
  if (appended) {
    record <- list(
      provenance = list(
        append_merge = list(source_records = metric_context$sources)
      )
    )
    for (key in names(variables)) {
      masks[[key]] <- channel_mask(record, data, metric_context$origins[[key]])
    }
  }
  light <- data[intersect(names(variables), names(data))]
  light$Datetime <- lubridate::with_tz(data$Datetime, timezone)
  light$is.implicit <- data[["is.implicit"]] %||% FALSE
  list(
    frame = frame,
    source = list(data = light),
    variables = variables,
    units = metric_context$units,
    response_channels = metric_context$response_channels,
    main = metric_context$groups,
    appended = appended,
    masks = masks,
    index = keep,
    file = recordings$file[keep],
    intervals = times,
    zone = timezone,
    minimum = minimum,
    excluded_files = grid$file[!eligible]
  )
}

card_result <- function(basis, instance, label, variable, by, calculate, ..., curve = NULL) {
  spec <- as.data.frame(
    metric_context$cards[[instance]],
    stringsAsFactors = FALSE
  )
  if (!identical(spec$label, label)) spec$automatic <- FALSE
  spec$label <- label
  spec$variable <- variable
  changes <- list(...)
  for (name in names(changes)) spec[[name]] <- changes[[name]]
  spec <- metric_spec_units(basis, spec)
  paired <- spec$metric == "mder"
  spec$zone <- basis$zone
  spec$grouping <- if (length(by))
    paste(grouping_keys(legacy = TRUE)[by], collapse = " + ") else
    "Pool everything"
  spec$by_person <- "participant" %in% by
  spec$daily <- "local_date" %in% by
  spec$within_day <- any(
    !by %in% c("participant", "local_date", "weekday", "day_type", "iso_week")
  )
  spec$continuous <- spec$metric %in%
    trace_metrics &&
    !any(by %in% c("local_date", "recording_day"))
  spec$measurement <- if (spec$metric %in% response_metrics) response_measurement(spec) else if (paired) {
    pair <- basis$variables[c(spec$numerator, spec$denominator)]
    if (anyNA(pair)) "Ratio \u00b7 inputs needed" else
      paste(pair, collapse = " / ")
  } else if (spec$variable %in% names(basis$variables))
    unname(basis$variables[spec$variable]) else
    paste(spec$variable, "\u00b7 input unavailable")
  issue <- input_problem(basis, spec)
  rows <- if (spec$metric %in% response_metrics) response_rows(basis, spec) else if (paired) paired_minutes(basis, spec) else
    metric_coverage(basis, variable)
  p <- metric_partition(basis, list(keys = by))
  if (spec$metric %in% response_metrics && is.null(issue))
    rows <- response_series(rows, spec, p, curve)
  cells <- dplyr::bind_rows(lapply(seq_along(p$rows), function(j) {
    spec$stratum <- p$label[j]
    spec$scope_id <- p$scope[j]
    group <- rows[p$rows[[j]], , drop = FALSE]
    absent <- !is.null(group$mapped) && !any(group$mapped)
    use <- if (is.null(group$mapped) || absent || all(group$mapped)) group else
      group[group$mapped, , drop = FALSE]
    cell <- card_cell(
      use,
      spec,
      basis$minimum,
      if (absent) channel_absence else issue,
      calculate
    )
    if (!is.null(group$mapped)) {
      if (absent) cell$partial_input <- FALSE
      cell$channel_days <- list(dplyr::summarise(
        group,
        applies = any(.data$mapped),
        contributes = is.finite(cell$value) &&
          any(.data$pass & is.finite(.data$reading)),
        .by = c("Id", "date")
      ))
    }
    cell$input_index <- NULL
    cell
  }))
  cells[names(p$fields)] <- p$fields
  cells$.by <- rep(list(by), nrow(cells))
  cells$.first <- basis$index[vapply(p$rows, function(ix) ix[1L], integer(1))]
  cells$card <- metric_context$numbers[[instance]]
  cells$focus_order <- match(instance, metric_context$focus)
  cells$minimum_percent <- if (spec$metric %in% response_metrics) 100 else basis$minimum
  dplyr::relocate(
    cells,
    dplyr::all_of(c("card", "instance", "label", "focus_order")),
    dplyr::starts_with("group."),
    dplyr::all_of(c("value", "unit", "status", "reason", "diagnostic"))
  )
}

name_results <- function(results) {
  specs <- results[!duplicated(results$instance), , drop = FALSE]
  labels <- name_cards(specs, day_grouped(metric_context$groups), specs$card)
  results$label <- labels$label[match(results$instance, labels$instance)]
  results
}

metric_frame <- function(rows, prepared, readings) {
  first <- !duplicated(rows$instance)
  cards <- rows[first, , drop = FALSE]
  keys <- unique(unlist(cards$.by, use.names = FALSE))
  category <- metric_context$groups$other$category
  columns <- if ("category" %in% keys) category$columns %||% category$variable
  reserved <- c(
    "card",
    "label",
    "value",
    "unit",
    "status",
    "readings_used",
    "note",
    "related",
    "days_used",
    "days_assessed",
    "people",
    "Id",
    setdiff(keys, c("participant", "category"))
  )
  aliases <- ifelse(
    columns %in% reserved,
    paste0("category.", columns),
    columns
  )
  aliases <- tail(
    make.unique(c(reserved, as.character(aliases))),
    length(columns)
  )
  by <- function(group) {
    unlist(
      lapply(
        group,
        function(key) switch(key, category = aliases, participant = "Id", key)
      ),
      use.names = FALSE
    ) %||%
      character()
  }
  result <- rows[c("card", "label")]
  for (key in keys) {
    active <- vapply(rows$.by, function(k) key %in% k, TRUE)
    index <- rows$.first
    index[!active] <- NA_integer_
    if (key == "category") {
      for (j in seq_along(columns))
        result[[aliases[j]]] <- prepared[[columns[j]]][index]
    } else if (key == "participant") {
      result$Id <- prepared$Id[index]
    } else {
      value <- rows[[paste0("group.", key)]]
      value[!active] <- NA
      result[[key]] <- value
    }
  }
  result[c("value", "unit", "status")] <- rows[c("value", "unit", "status")]
  result$readings_used <- rows$used
  if (any(rows$n_people > 1L)) result$people <- rows$n_people
  if (any(rows$days > 1L)) {
    result$days_used <- rows$included
    result$days_assessed <- rows$days
  }
  note <- trimws(paste(
    rows$reason,
    ifelse(rows$diagnostic == rows$reason, "", rows$diagnostic)
  ))
  if (any(nzchar(note))) result$note <- note
  if (any(lengths(rows$related))) result$related <- rows$related
  settings <- cards[c(
    "card",
    "instance",
    "label",
    "metric",
    "variable",
    "measurement",
    "focus_order"
  )]
  settings$by <- lapply(cards$.by, by)
  paired_days <- cards$metric %in% response_metrics
  if (any(paired_days)) {
    settings$minimum_percent <- ifelse(paired_days, 100, readings$minimum)
    settings$complete_pairs_required <- paired_days
  }
  fields <- c(
    "parameter",
    "setting",
    "setting_unit",
    "comparison",
    "upper",
    "numerator",
    "denominator",
    "sleep_onset", "reference_day",
    "field",
    "period_type",
    "light_scale",
    if (any(cards$metric == "window")) "wrap",
    "min_length",
    "max_break",
    "break_percent",
    "input_unit",
    "group_mode",
    "across_days",
    "automatic"
  )
  for (name in fields) {
    values <- cards[[name]]
    if (any(!is.na(values) & !values %in% c("", "none")))
      settings[[name]] <- values
  }
  rownames(settings) <- NULL
  attr(result, "settings") <- list(
    cards = settings,
    grouping = metric_context$groups,
    zone = readings$zone,
    minimum_percent = if (!any(paired_days)) readings$minimum else if (all(paired_days)) 100 else NA_real_,
    dashboard_minimum_percent = readings$minimum,
    excluded_recordings = readings$excluded_files,
    registry = unique(cards$registry)
  )
  result
}

metric_group_label <- function(data, i, columns) {
  if (!length(columns)) return("Pooled")
  labels <- vapply(
    columns,
    function(key) {
      value <- as.character(data[[key]][i])
      value <- if (is.na(value)) "(missing)" else if (!nzchar(value))
        "(blank)" else if (value %in% c("(missing)", "(blank)"))
        encodeString(value, quote = "\"") else value
      if (key %in% c("Id", "local_date")) value else
        paste(key, value, sep = " \u00b7 ")
    },
    ""
  )
  paste(labels, collapse = " \u00b7 ")
}

card_table <- function(results) {
  details <- split(
    seq_len(nrow(results)),
    factor(results$instance, levels = unique(results$instance))
  )
  dplyr::bind_rows(lapply(details, function(indices) {
    r <- results[indices[1L], , drop = FALSE]
    id <- if (is.na(r$focus_order)) r$card else
      paste(r$card, "\u00b7 focus", r$focus_order)
    counts <- vapply(
      results$related[indices],
      function(z) length(z$series) > 0L,
      TRUE
    )
    data.frame(
      Card = id,
      Name = r$label,
      Measurement = r$measurement,
      Rule = metric_setting(r),
      Groups = if (
        "category" %in%
          r$.by[[1L]]
      ) {
        category <- metric_context$groups$other$category
        sub(
          "Categories",
          paste(category$columns %||% category$variable, collapse = " + "),
          r$grouping,
          fixed = TRUE
        )
      } else r$grouping,
      Available = paste(
        sum(is.finite(results$value[indices]) | counts),
        "of",
        length(indices)
      )
    )
  }))
}

card_details <- function(results, metrics) {
  settings <- attr(metrics, "settings")$cards
  index <- match(results$card, settings$card)
  dplyr::bind_rows(lapply(seq_len(nrow(results)), function(i) {
    r <- results[i, , drop = FALSE]
    data.frame(
      Card = r$card,
      Group = metric_group_label(metrics, i, settings$by[[index[i]]]),
      Days = paste(r$included, "of", r$days),
      `Readings used` = r$used,
      Result = if (is.finite(r$value) || length(r$related[[1L]]$series))
        result_label(r) else "\u2014",
      Status = r$status,
      Note = metrics[["note"]][i] %||% "",
      check.names = FALSE
    )
  }))
}

card_examples <- function(results, details) {
  ranking <- order(results$focus_order, seq_len(nrow(results)), na.last = TRUE)
  indices <- vapply(
    unique(results$instance[ranking]),
    function(id) {
      rows <- which(results$instance == id)
      good <- rows[
        is.finite(results$value[rows]) | details$Result[rows] == "Series"
      ]
      if (length(good)) good[1L] else rows[1L]
    },
    1L
  )
  table <- details[indices, , drop = FALSE]
  if (!any(nzchar(table$Note))) table$Note <- NULL
  table
}

recording_key <- function(data) {
  columns <- c(
    "Id",
    intersect("llw_source_dataset_id", names(data)),
    if ("file_group_id" %in% names(data)) "file_group_id" else
      intersect("file.name", names(data))
  )
  grouped <- group_by(data, across(all_of(columns)))
  keys <- group_keys(grouped)
  values <- vapply(
    seq_len(nrow(keys)),
    function(i)
      as.character(jsonlite::toJSON(
        unname(lapply(keys, function(x) as.character(x[i]))),
        auto_unbox = TRUE
      )),
    ""
  )
  values[group_indices(grouped)]
}

recording_label <- function(source, id, file) {
  value <- function(x) coalesce(category_key(x), "(unknown)")
  paste(value(source), value(id), value(file), sep = " / ")
}

recording_days <- function(days, id) {
  files <- recordings(days)
  i <- match(id, as.character(seq_along(files)))
  if (length(i) != 1L || is.na(i)) return(NULL)
  dates <- days$rows[days$rows$file == files[[i]], , drop = FALSE]
  repeated <- dates$date[duplicated(dates$date)]
  if (length(repeated))
    dates$status[dates$date %in% repeated] <- "Varies by group"
  dates <- dates[!duplicated(dates$date), , drop = FALSE]
  dates <- dates[order(dates$date), , drop = FALSE]
  dates$key <- paste(id, dates$date, sep = "/")
  dates
}
