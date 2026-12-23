# Group membership is evaluated on complete stage data in the worker, before
# the measurement line is sampled. The returned strip contains every observed
# timestamp on the selected participant-day, not inferred time intervals.
preparation_group_stage <- function(data, spec, context) {
  if (!is.null(spec)) {
    # The strip needs group assignments, not marginal counts or a second
    # inventory. Use the same canonical ordering as grouping_evaluate().
    migrated <- grouping_migrate_spec(spec)
    source <- preparation_group_input(data, context)
    frame <- grouping_partition_frame(source, migrated)
    canonical <- intersect(names(grouping_keys()), migrated$keys)
    partition <- grouping_partition(frame, canonical)
    index <- partition$index
    keys <- if (length(canonical)) partition$keys[migrated$keys] else partition$keys
    sizes <- lengths(partition$rows)
    path <- grouping_path(spec)
  } else {
    columns <- dplyr::group_vars(data)
    partition <- if (length(columns)) dplyr::group_data(data) else
      data.frame(.rows = I(if (nrow(data)) list(seq_len(nrow(data))) else list()))
    index <- if (length(columns)) dplyr::group_indices(data) else rep(1L, nrow(data))
    keys <- as.data.frame(partition[setdiff(names(partition), ".rows")])
    sizes <- lengths(partition$.rows)
    path <- if (length(columns)) paste(columns, collapse = " \u2192 ") else "All observations pooled"
  }
  identity <- series_keys(data, spec, context$timeline)
  recording <- if (length(identity)) dplyr::group_indices(dplyr::group_by(
    dplyr::ungroup(data)[identity], dplyr::across(dplyr::everything()))) else rep(1L, nrow(data))
  run <- integer(nrow(data))
  # Carry run identifiers through sampling, including brief intervening groups.
  for (r in unique(recording)) {
    at <- which(recording == r)
    at <- at[order(data$Datetime[at], at)]
    run[at] <- cumsum(c(TRUE, diff(index[at]) != 0L))
  }
  labels <- vapply(seq_along(sizes), function(i) {
    if (!ncol(keys)) return("All observations")
    paste(vapply(names(keys), function(key) {
      label <- unname(grouping_keys(legacy = TRUE)[key])
      if (is.na(label)) label <- key
      value <- as.character(keys[[key]][[i]])
      paste0(label, ": ", if (is.na(value)) "(missing)" else value)
    }, ""), collapse = " \u00b7 ")
  }, "")
  list(spec = spec, path = path, index = index, run = run,
    total = length(sizes), empty = sum(sizes == 0L), sizes = sizes, labels = labels,
    points = data.frame(Datetime = data$Datetime, Id = as.character(data$Id),
      Group = index, Recording = recording, Run = run, Row = seq_len(nrow(data))))
}

preparation_group_day <- function(stage, id, day, zone) {
  points <- stage$points
  points <- points[preparation_day_rows(points, id, day, zone), , drop = FALSE]
  groups <- sort(unique(points$Group))
  stage$points <- points
  stage$details <- data.frame(Group = groups, Label = stage$labels[groups],
    Day_rows = vapply(groups, function(g) sum(points$Group == g), integer(1)),
    All_rows = stage$sizes[groups])
  stage$index <- stage$run <- stage$labels <- stage$sizes <- NULL
  stage
}

preparation_group_view <- function(view, raw, prepared, before_spec, after_spec, context, stages = NULL) {
  before <- stages$before %||% preparation_group_stage(raw, before_spec, context)
  after <- stages$after %||% preparation_group_stage(prepared, after_spec, context)
  # The signature ignores measurement values but notices changed memberships,
  # timestamps, row identities, and grouping settings or nesting.
  signature <- stages$signature %||% grouping_hash(list(before$spec, after$spec, before$points, after$points))
  attach <- function(plot) {
    plot$Before_group <- before$index[plot$Source_row]
    plot$After_group <- after$index[plot$Preview_row]
    plot$Before_run <- before$run[plot$Source_row]
    plot$After_run <- after$run[plot$Preview_row]
    plot
  }
  view$plot <- attach(view$plot)
  if (!is.null(view$split_source)) view$split_source <- attach(view$split_source)
  zone <- view$timezone %||% context$timezone
  view$groups <- list(
    before = preparation_group_day(before, view$id, view$day, zone),
    after = preparation_group_day(after, view$id, view$day, zone),
    signature = signature, timezone = zone)
  view
}

# Resolve labels on the data actually compared, including source filters. A
# transformed measurement retains its explicit transformed-value description.
preparation_stage_plot_label <- function(data, variable, context, fallback) {
  if (is.null(variable)) return(fallback)
  info <- grouping_stage_units(data, context$grouping_units)[[variable]]
  if (is.null(info$unit)) return(fallback)
  paste0(variable, " (", info$unit, ")")
}

preparation_group_palette <- function() c("#087D99", "#B15C18", "#7460A7", "#358448",
  "#B44978", "#53748B", "#8B7519", "#76554B")

preparation_group_colours <- function(groups, runs, visible, focus = "all", before = FALSE) {
  if (before) return(ifelse(runs %% 2L == 0L, "#9AAAB1", "#566D77"))
  if (!identical(focus, "all")) return(ifelse(groups == as.integer(focus), "#087D99", "#C2CDCF"))
  if (length(visible) <= 8L) preparation_group_palette()[match(groups, visible)] else
    c("#087D99", "#B15C18")[(runs %% 2L) + 1L]
}

# Keep the measurement plot's axes and source/preview convention. Colour the
# preview by its exact group while preserving run breaks computed before sampling.
preparation_group_plot_view <- function(view, show = FALSE, focus = "all") {
  if (!show || is.null(view$groups)) return(view)
  visible <- view$groups$after$details$Group
  if (!focus %in% c("all", as.character(visible))) focus <- "all"
  view$plot$Group_colour <- preparation_group_colours(view$plot$After_group,
    view$plot$After_run, visible, focus)
  view$plot$Preview_segment <- interaction(view$plot$Preview_segment, view$plot$After_run, drop = TRUE)
  view$show_groups <- TRUE
  for (field in c("caption", "transformation_note")) {
    if (is.null(view[[field]])) next
    text <- sub("Grey: source. Teal: preview.", "Grey: source. Colors: preview groups.", view[[field]], fixed = TRUE)
    text <- sub("Grey: before this step. Teal: after this step.",
      "Grey: before this step. Colors: groups after this step.",
      text, fixed = TRUE)
    text <- sub("Split view shows the selected date in each stage's own time zone; the date menu includes dates from both zones.",
      "With Show groups on, both split panels and membership strips use the preview time zone and the same date window.",
      text, fixed = TRUE)
    text <- gsub("Teal shows aggregates", "Group colors show aggregates", text, fixed = TRUE)
    view[[field]] <- gsub("Teal:", "Group colors:", text, fixed = TRUE)
  }
  view
}

preparation_group_strip <- function(view, focus = "all") {
  stages <- view$groups
  if (!focus %in% c("all", as.character(stages$after$details$Group))) focus <- "all"
  frames <- lapply(c("before", "after"), function(name) {
    stage <- stages[[name]]
    points <- stage$points
    points$Stage <- rep(name, nrow(points))
    points$Colour <- preparation_group_colours(points$Group, points$Run,
      stage$details$Group, focus, before = name == "before")
    points
  })
  data <- dplyr::bind_rows(frames)
  if (!nrow(data)) return(list(plot = NULL, note = "No timed observations on this participant-day."))
  # One Before and one After row use the same selected comparison as the plot.
  # At a shared timestamp, stack distinct groups inside that row. Duplicate
  # readings in the same group need one mark; the exact inspector keeps counts.
  run_count <- nrow(unique(data[c("Stage", "Recording", "Run")]))
  .data <- NULL
  marks <- data[!duplicated(data[c("Stage", "Datetime", "Group")]), , drop = FALSE] |>
    dplyr::arrange(.data$Stage, .data$Datetime, .data$Group) |>
    dplyr::group_by(.data$Stage, .data$Datetime) |>
    dplyr::mutate(Lane = ifelse(.data$Stage == "before", 2, 1),
      Overlap = dplyr::n(),
      Lower = .data$Lane - .28 + .56 * (dplyr::row_number() - 1) / .data$Overlap,
      Upper = .data$Lane - .28 + .56 * dplyr::row_number() / .data$Overlap) |>
    dplyr::ungroup()
  dense <- run_count > 80L || max(marks$Overlap) > 8L
  y <- c(1, 2); labels <- c("After", "Before")
  scope <- "Uses Comparison and day, including the selected participant."
  if (dense) {
    data$Bin <- floor(as.numeric(data$Datetime) / 300) * 300
    bins <- data |>
      dplyr::group_by(.data$Stage, .data$Bin) |>
      dplyr::summarise(Groups = dplyr::n_distinct(.data$Group), .groups = "drop")
    bins$Datetime <- as.POSIXct(bins$Bin + 150, origin = "1970-01-01", tz = stages$timezone)
    bins$Lane <- ifelse(bins$Stage == "before", 2, 1)
    plot <- ggplot2::ggplot(bins, ggplot2::aes(x = .data$Datetime, y = .data$Lane)) +
      ggplot2::geom_tile(ggplot2::aes(alpha = .data$Groups), width = 300, height = .55,
        fill = "#536F78", show.legend = FALSE) +
      ggplot2::scale_alpha_continuous(range = c(.25, .95))
    if (!identical(focus, "all")) {
      selected <- data[data$Stage == "after" & data$Group == as.integer(focus), , drop = FALSE]
      plot <- plot + ggplot2::geom_point(data = selected,
        ggplot2::aes(x = .data$Datetime, y = 1), inherit.aes = FALSE,
        shape = "|", colour = "#087D99", size = 5)
    }
    note <- paste0(scope, " Dense view: shading counts groups in each 5-minute bin (maximum ",
      max(bins$Groups), "). Select a group to mark all its observed timestamps.")
  } else {
    plot <- ggplot2::ggplot(marks, ggplot2::aes(x = .data$Datetime, xend = .data$Datetime,
      y = .data$Lower, yend = .data$Upper, colour = I(.data$Colour))) +
      ggplot2::geom_segment(linewidth = .8, show.legend = FALSE)
    note <- paste(scope, "Marks show observed timestamps; gaps stay blank.",
      if (any(marks$Overlap > 1L)) "Stacked colors show groups at the same timestamp." else
        "Inspect a group to identify and highlight its occurrences.")
    if (nrow(stages$after$details) > 8L) note <- paste(note,
      "Colors alternate at changes; select a group for its exact identity.")
  }
  # Both strips use the same elapsed-time axis and selected participant-day.
  wall <- as.POSIXct(paste(c(view$day, as.character(as.Date(view$day) + 1)), "00:00:00"), tz = "UTC")
  limits <- lubridate::force_tz(wall, stages$timezone, roll_dst = "NA")
  if (anyNA(limits)) limits <- NULL
  plot <- plot + ggplot2::scale_y_continuous(breaks = y, labels = labels,
    limits = c(.45, max(y) + .75)) +
    ggplot2::scale_x_datetime(date_labels = "%H:%M", timezone = stages$timezone, limits = limits) +
    ggplot2::labs(x = paste(view$day, stages$timezone), y = NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(size = 9),
      plot.margin = ggplot2::margin(8, 8, 5, 8), legend.position = "none")
  list(plot = plot, note = note, dense = dense)
}

preparation_group_controls_ui <- function(ns) shiny::tagList(
  shiny::conditionalPanel("input.show_groups", ns = ns,
    shiny::div(class = "llw-group-preview-controls",
      shiny::tags$strong("Groups on this participant-day"),
      shiny::plotOutput(ns("group_strip"), height = "175px"),
      shiny::uiOutput(ns("group_comparison")),
      shiny::textOutput(ns("group_strip_note")),
      shiny::tags$details(shiny::tags$summary("Inspect a group"),
        shiny::selectizeInput(ns("group_before_focus"), "Identify a before group on this day",
          choices = "", selected = "", width = "100%",
          options = list(maxOptions = 50, placeholder = "Search a before group")),
        shiny::uiOutput(ns("group_before_detail")),
        shiny::selectizeInput(ns("group_focus"), "Highlight a preview group on this day",
          choices = "", selected = "", width = "100%",
          options = list(maxOptions = 50, placeholder = "All groups; type to find one")),
        shiny::uiOutput(ns("group_focus_detail"))))))

preparation_group_hierarchy_ui <- function(result) {
  levels <- result$hierarchy
  if (!nrow(levels)) return(shiny::tags$p(if (result$groups == 0L)
    "No observations remain. There are no groups." else "All observations share one group."))
  shiny::tags$figure(class = "llw-group-hierarchy",
    shiny::tags$figcaption("How the keys divide the observations"),
    shiny::tags$ol(lapply(seq_len(nrow(levels)), function(i) shiny::tags$li(
      shiny::tags$strong(grouping_number(levels$observed[[i]])),
      shiny::tags$span(unname(grouping_keys()[levels$key[[i]]]))))),
    shiny::tags$small("Observed combinations after each key. Counts include the preceding keys."))
}

preparation_group_summary_ui <- function(result, expanded = FALSE) {
  original <- grouping_summary_ui(result, "Grouping after this recipe")
  title <- original$children[[1L]]
  # The native disclosure is keyboard accessible and needs no custom script.
  shiny::tags$details(class = "llw-group-summary llw-group-preview-summary",
    open = if (expanded) TRUE else NULL,
    shiny::tags$summary(title),
    preparation_group_hierarchy_ui(result),
    original$children[-1L])
}
