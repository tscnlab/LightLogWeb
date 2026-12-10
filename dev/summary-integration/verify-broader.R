# The recorded source hashes are checked by summary_extra_records().
source("dev/summary-integration/app.R")
records <- summary_extra_records()
equal <- function(x,y) stopifnot(isTRUE(all.equal(unname(x),unname(y),tolerance=1e-8,check.attributes=FALSE)))
cat(R.version.string, "· LightLogR", as.character(packageVersion("LightLogR")), "\n")
for (r in records) {
  b <- summary_basis(r)
  raw <- dataset_raw_data(r) |> dplyr::ungroup()
  if (b$id == "dataset_m11cohort") {
    extracts <- raw |> dplyr::filter(study_site %in% c("TUM", "UCR")) |>
      dplyr::mutate(date = as.Date(Datetime, tz = b$zone)) |>
      dplyr::summarise(timestamps = dplyr::n(), implicit = sum(is.implicit %in% TRUE),
        usable = sum(is.finite(MEDI) & is.implicit %in% FALSE), .by = c(study_site, Id, date))
    stopifnot(all(table(extracts$study_site) == 5L), nrow(extracts) == 10L,
      all(extracts$timestamps == 32L), all(extracts$usable == 0L),
      all(extracts$implicit[extracts$study_site == "UCR"] == 32L))
  }
  raw <- raw |> dplyr::mutate(Id = as.character(Id), date = as.Date(Datetime,tz=b$zone),
    MEDI = replace(MEDI, is.na(is.implicit) | is.implicit, NA_real_))
  elapsed <- system.time(d <- summary_worker(summary_payload(b,"MEDI")))[["elapsed"]]
  groups <- if ("clock_period" %in% names(raw)) as.character(raw$clock_period) else raw$study_site
  # Independent daily references use the locked public metric calls, separately
  # for complete days and the clock-period observations inside qualifying days.
  raw$group <- groups
  data <- dplyr::mutate(raw, seconds = lightlogr_dominant_epoch_seconds(Datetime),
    hours = sum(is.finite(MEDI))*seconds[1]/3600, .by = c(Id,date))
  eligible <- data |> dplyr::filter(hours >= 24*b$minimum/100)
  reference <- function(rows, keys) {
    rows |> dplyr::summarise(
      duration_above_250 = as.numeric(LightLogR::duration_above_threshold(MEDI, Datetime,"above",250, epoch=lubridate::dseconds(seconds[1]),na.rm=TRUE))/60,
      duration_above_1000 = as.numeric(LightLogR::duration_above_threshold(MEDI, Datetime,"above",1000, epoch=lubridate::dseconds(seconds[1]),na.rm=TRUE))/60,
      duration_below_1 = as.numeric(LightLogR::duration_above_threshold(MEDI, Datetime,"below",1, epoch=lubridate::dseconds(seconds[1]),na.rm=TRUE))/60,
      dose = LightLogR::dose(MEDI,Datetime,epoch=lubridate::dseconds(seconds[1]),na.rm=TRUE), .by = dplyr::all_of(keys))
  }
  totals <- reference(eligible,c("Id","date"))
  pieces <- reference(eligible,c("Id","date","group"))
  observed <- d |> dplyr::filter(status == "Included")
  stopifnot(nrow(totals)==nrow(observed), nrow(observed) == if (b$id=="dataset_m11cohort") 34L else 13L)
  for (metric in names(summary_focus_labels)) {
    tr <- summary_hierarchy_data(d,b,metric,b$members$Id,"groups")
    root <- summary_browse_view(tr,b,"MEDI",metric,"groups")
    common <- dplyr::inner_join(observed[c("Id","date",metric)],totals[c("Id","date",metric)], by=c("Id","date"))
    equal(common[[3]],common[[4]])
    actual <- root$hist_days |> dplyr::filter(status=="Included") |> dplyr::select(Id,date, group=category,value)
    comparison <- dplyr::inner_join(actual,pieces,by=c("Id","date","group"))
    stopifnot(nrow(comparison)==nrow(pieces), nrow(comparison)==nrow(actual))
    equal(comparison$value,comparison[[metric]])
    by_day <- dplyr::summarise(actual, total=sum(value),.by=c(Id,date)) |> dplyr::inner_join(totals, by=c("Id","date"))
    equal(by_day$total,by_day[[metric]])
    grouped <- summary_bins(root, "hist_groups")
    equal(sum(grouped$days), nrow(pieces))
    # The grouped stack counts contributions. A pooled bar counts whole days.
    order <- rev(unique(grouped$panel))
    stack <- summary_stack_bins(grouped, order)
    equal(sum(stack$ymax - stack$ymin), nrow(pieces))
    equal(sum(tapply(stack$ymax, stack$bin, max)), nrow(pieces))
    stopifnot(all(stack$ymin[stack$panel == order[1L]] == 0))
    equal(sum(summary_bins(root,"hist")$days),nrow(totals))
    if (b$id=="dataset_m11period") {
      per_person <- dplyr::summarise(totals, estimate=mean(.data[[metric]]), .by="Id")
      equal(root$overall$value,mean(per_person$estimate))
      stopifnot(root$overlapping,root$children$days[root$children$label=="Unassigned (empty example)"]==0L)
      stopifnot(setequal(levels(summary_histogram_days(root, "hist_groups")$panel), c("Morning", "Afternoon and evening")))
    } else {
      site <- dplyr::mutate(totals, weekend=lubridate::wday(date,week_start=1)>=6) |>
        dplyr::summarise(day=mean(.data[[metric]]),.by=c("weekend","Id")) |>
        dplyr::summarise(day=mean(day),.by="weekend")
      equal(root$overall$value,mean(site$day))
      stopifnot(!root$overlapping,root$overall$excluded==10L)
    }
    flat <- summary_hierarchy_data(d,b,metric,b$members$Id,"days")
    equal(flat$stats$value[flat$stats$node==0],mean(totals[[metric]]))
    if (metric=="duration_above_250") cat(b$name, "·",nrow(b$members),"people ·", root$overall$included,
      "of",root$overall$days,"participant-days ·",nrow(pieces),"group contributions ·",round(root$overall$value,1),
      "min ·",elapsed,"s first calculation\n")
  }
  if (b$id == "dataset_m11cohort") {
    excluded <- dplyr::semi_join(d, extracts, by = c("Id", "date"))
    stopifnot(nrow(excluded) == 10L, all(excluded$status == "Excluded"),
      all(excluded$recorded_h == 0), all(excluded$expected_h == 24))
    cat("Five TUM dates with no usable melanopic readings and five UCR dates with gap-filled timestamps each have 0 of 24 recorded hours.\n")
    metric <- "duration_above_250"
    ids <- c("IZTECH_S002", "IZTECH_S007")
    selected <- dplyr::filter(totals, Id %in% ids)
    tr <- summary_hierarchy_data(d, b, metric, ids, "groups")
    pair <- summary_browse_view(tr, b, "MEDI", metric, "groups")
    single <- summary_browse_view(summary_hierarchy_data(d, b, metric, ids[1L], "groups"),
      b, "MEDI", metric, "groups")
    full <- summary_hierarchy_data(d, b, metric, b$members$Id, "groups")
    site <- full$hierarchy$nodes$node[full$hierarchy$nodes$label == "IZTECH"]
    weekday <- with(full$hierarchy$nodes, node[label == "Weekday" & parent == site])
    branch <- summary_browse_view(full, b, "MEDI", metric, "groups", node = weekday)
    stopifnot(identical(full$bin_edges, pair$bin_edges), identical(branch$bin_edges, single$bin_edges),
      all(diff(branch$bin_edges) == 50), nrow(selected) == pair$overall$included,
      pair$overall$included == 4L, single$overall$included == 2L)
    # Each selected person contributes one weekday and one weekend.
    equal(pair$overall$value, mean(selected[[metric]]))
    equal(single$overall$value, mean(selected[[metric]][selected$Id == ids[1L]]))
    # Table ranges affect the plot only when explicitly requested. Check all
    # three distributions against the same public LightLogR weekday values.
    weekdays <- dplyr::filter(totals, lubridate::wday(date, week_start = 1) <= 5)
    for (page in list(NULL, 1L, 2L)) {
      chart <- summary_plot_view(branch, page)
      wanted <- if (is.null(page)) 1:17 else if (page == 1L) 1:12 else 13:17
      ids <- sprintf("IZTECH_S%03d", wanted)
      source_days <- weekdays[weekdays$Id %in% ids, ]
      points <- summary_points(chart, "weekday")
      stopifnot(setequal(chart$people$Id, ids), identical(chart$overall, branch$overall),
        identical(chart$bin_edges, branch$bin_edges), nrow(source_days) == length(ids),
        nrow(points) == length(ids), setequal(points$Id, ids))
      equal(points$value, source_days[[metric]][match(points$Id, source_days$Id)])
      for (mode in c("hist", "hist_groups")) {
        bins <- summary_bins(chart, mode)
        equal(sum(bins$days), length(ids))
        equal(sum(bins$days[bins$left == 100]), if (is.null(page)) 5L else if (page == 1L) 4L else 1L)
      }
    }
    branch <- summary_plot_view(branch, 1L)
    built <- ggplot2::ggplot_build(summary_plot(branch, "hist_groups", "test"))
    bars <- built$data[[1]]
    bars <- bars[is.finite(bars$y), ]
    target <- bars[bars$x >= 100 & bars$x < 150, ]
    stopifnot(nrow(target) == 4L, all(target$y == 1L))
    shown <- levels(summary_histogram_days(branch, "hist_groups")$panel)
    stopifnot(length(shown) == 12L)
    order <- summary_stack_order(shown, "IZTECH_S010")
    stack <- summary_stack_bins(summary_bins(branch, "hist_groups"), order)
    four <- stack[stack$left == 100, ]
    stopifnot(identical(four$panel, paste0("IZTECH_S0", c("10", "05", "07", "08"))),
      all(four$ymin == 0:3), all(four$ymax == 1:4),
      summary_stack_hit(stack, 125, .5) == "IZTECH_S010",
      summary_stack_hit(stack, 125, 3.5) == "IZTECH_S008")
    ranks <- match(bars$fill, summary_group_colours(branch$group_levels)[shown])
    equal((bars$x %% 50) / 50, (ranks - .5) / length(shown))
    equal(bars$xmax - bars$xmin, rep(.94 * 50 / length(shown), nrow(bars)))
    equal(built$layout$panel_params[[1]]$x$breaks, branch$bin_edges)
    cat("S002 + S007:", nrow(selected), "days,", round(pair$overall$value, 1),
      "min. S002:", single$overall$included, "days,", round(single$overall$value, 1),
      "min. All 17 weekday groups and ranges of 12 and 5 match for all plots. The first range keeps fixed positions, widths and ticks.\n")
  }
}
cat("Whole days, subgroup contributions, both weights, common bins, empty groups and genuine exclusions passed.\n")
