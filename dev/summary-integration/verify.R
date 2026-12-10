# Run from the repository root with its locked R library.
source("dev/summary-integration/app.R")
records <- summary_integration_records()
equal <- function(actual, expected) stopifnot(isTRUE(all.equal(
  unname(actual), unname(expected), tolerance = 1e-8, check.attributes = FALSE)))
metrics <- names(summary_focus_labels)
cat(R.version.string, "· LightLogR", as.character(packageVersion("LightLogR")), "\n")
cat(fixture_path, fixture_sha, "\n", sex_path, sex_sha, "\n")

direct_table <- function(x, minimum) {
  table <- suppressMessages(suppressWarnings(LightLogR::summary_table(x, Variable.colname = reading,
    threshold.missing = (100 - minimum)/100, histograms = FALSE)))
  raw <- gt::extract_body(gt::cols_add(table, metric = name, number = as.character(as.double(mean))),
    build_stage = "unfmt_included")
  values <- setNames(as.numeric(raw$number), raw$metric)[metrics]
  values[metrics != "dose"] <- values[metrics != "dose"] / 60
  values
}

for (r in records) {
  b <- summary_basis(r)
  raw <- dataset_raw_data(r) |> dplyr::ungroup()
  print(raw |> dplyr::summarise(rows = dplyr::n(), .by = c(Id, sex)))
  for (variable in names(b$variables)) {
    x <- raw |> dplyr::transmute(Id, sex, Datetime = lubridate::with_tz(Datetime, b$zone),
      date = as.Date(Datetime, tz = b$zone), reading = .data[[variable]])
    direct <- x |> dplyr::summarise(
      duration_above_250 = as.numeric(LightLogR::duration_above_threshold(reading, Datetime, "above", 250, na.rm = TRUE))/60,
      duration_above_1000 = as.numeric(LightLogR::duration_above_threshold(reading, Datetime, "above", 1000, na.rm = TRUE))/60,
      duration_below_1 = as.numeric(LightLogR::duration_above_threshold(reading, Datetime, "below", 1, na.rm = TRUE))/60,
      dose = as.numeric(LightLogR::dose(reading, Datetime, na.rm = TRUE)),
      first_s = if (any(reading >= 250)) min((lubridate::hour(Datetime)*3600 + lubridate::minute(Datetime)*60)[reading >= 250]) else NA_real_,
      hours = sum(is.finite(reading))/60, .by = c(Id, sex, date)) |> dplyr::arrange(Id, date)
    public <- vapply(split(x, x$Id), direct_table, numeric(length(metrics)), minimum = b$minimum)
    calculated <- summary_worker(summary_payload(b, variable))
    ok <- direct$hours >= 24*b$minimum/100
    stopifnot(identical(calculated$Id, direct$Id), identical(calculated$date, direct$date),
      identical(calculated$status == "Included", ok))
    equal(calculated$recorded_h, direct$hours)
    equal(calculated$first_s[ok], direct$first_s[ok])
    for (metric in metrics) {
      v <- summary_view(calculated, b, variable, metric, b$members$Id)
      equal(v$days$value[ok], direct[[metric]][ok])
      stopifnot(all(is.na(v$days$value[!ok])))
      people <- public[metric,v$people$Id]
      equal(v$people$value, people)
      groups <- if (is.null(b$category)) people else tapply(people, v$people$category, mean)
      equal(v$overall$value, mean(groups))
      pooled <- summary_view(calculated, b, variable, metric, b$members$Id, "days")
      equal(pooled$overall$value, mean(direct[[metric]][ok]))
      for (mode in c("hist", "hist_groups")) equal(sum(summary_bins(v,mode)$days), sum(ok))
      if (identical(b$category, "sex") && variable == "MEDI" && metric == "duration_above_250") {
        bins <- summary_bins(v, "hist_groups")
        for (group in unique(bins$panel)) {
          readings <- direct[[metric]][ok & direct$sex == group]
          references <- tabulate(cut(readings, v$bin_edges, right = FALSE, include.lowest = TRUE),
            nbins = length(v$bin_edges) - 1L)
          equal(bins$days[bins$panel == group], references)
        }
        built <- ggplot2::ggplot_build(summary_plot(v, "hist_groups", "test"))
        bars <- built$data[[1]]
        bars <- bars[is.finite(bars$y), ]
        colours <- summary_group_colours(v$group_levels)
        equal((bars$x[bars$fill == colours[["Female"]]] %% 50) / 50, rep(.25, sum(bars$fill == colours[["Female"]])))
        equal((bars$x[bars$fill == colours[["Male"]]] %% 50) / 50, rep(.75, sum(bars$fill == colours[["Male"]])))
        equal(bars$xmax - bars$xmin, rep(.94 * 50 / 2, nrow(bars)))
        equal(built$layout$panel_params[[1]]$x$breaks, seq(0, 400, by = 50))
        for (bottom in c("Female", "Male")) {
          order <- summary_stack_order(unique(bins$panel), bottom)
          stacked <- summary_stack_bins(bins, order)
          first <- stacked[stacked$bin == 1, ]
          stopifnot(first$panel[1] == bottom, first$ymin[1] == 0, first$ymax[2] == 16,
            first$days[first$panel == "Female"] == 14, first$days[first$panel == "Male"] == 2,
            summary_stack_hit(stacked, 25, .5) == bottom,
            summary_stack_hit(stacked, 25, 15.5) == order[2])
          drawn <- ggplot2::ggplot_build(summary_plot(v, "hist_groups", "test", stack_order = order))
          equal(drawn$data[[1]]$ymax, stacked$ymax)
          equal(drawn$layout$panel_params[[1]]$x$breaks, v$bin_edges)
        }
        cat("Six-person histogram: either group can sit below the other, the first bin stays 14 + 2, and side-by-side positions and 50 min ticks hold.\n")
      }
      if (metric == metrics[1]) cat(b$name, variable, sum(ok), "of", length(ok), "days ·",
        round(v$overall$value, 1), "min group-weighted ·", round(pooled$overall$value, 1), "min day-weighted\n")
    }
  }
}
r <- records[[2]]
r$analysis_settings$daily_coverage_percent <- 95
b <- summary_basis(r)
strict <- summary_worker(summary_payload(b, "LIGHT"))
stopifnot(sum(strict$status == "Included") == 9L, sum(strict$status == "Excluded") == 4L)
cat("Direct public table, daily values, first crossings, means, bins and Dashboard coverage checks passed.\n")

# Apply a third key to the same six recordings through the preparation recipe.
original <- records[[1L]]
context <- preparation_context(original, dataset_raw_data(original))
parameters <- original$recipe$steps[[1L]]$parameters$arguments
parameters$keys <- c("category", "participant", "local_date")
step <- new_preparation_step("grouping", parameters, context)
draft <- stage_dataset_draft(original, list(recipe = new_recipe(list(step))))
changed <- apply_dataset_draft(preview_dataset_draft(draft, function(raw_data, recipe, ...)
  evaluate_preparation(raw_data, recipe, context)))
three <- summary_basis(changed)
flat <- summary_basis(original)
stopifnot(is.null(flat$hierarchy), identical(three$hierarchy$keys, parameters$keys))
metric <- "duration_above_250"
days <- summary_worker(summary_payload(three, "MEDI"))
for (weight in c("groups", "days")) {
  reference <- summary_view(days, flat, "MEDI", metric, flat$members$Id, weight)
  tree <- summary_hierarchy_data(days, three, metric, three$members$Id, weight)
  root <- summary_browse_view(tree, three, "MEDI", metric, weight)
  child <- function(view, label)
    summary_browse_view(tree, three, "MEDI", metric, weight, view$children$node[match(label, view$children$label)])
  male <- child(root, "Male")
  person <- child(male, "IZTECH_S007")
  date <- child(person, "02 Mar 2025")
  equal(c(root$overall$included, male$overall$included, person$overall$included, date$overall$included), c(36, 12, 6, 1))
  equal(root$overall$value, reference$overall$value)
  equal(male$overall$value, reference$groups$value[reference$groups$category == "Male"])
  equal(person$overall$value, reference$people$value[reference$people$Id == "IZTECH_S007"])
  equal(date$overall$value, reference$days$value[reference$days$Id == "IZTECH_S007" & reference$days$date == as.Date("2025-03-02")])
}
cat("The six-person prepared revision kept both weighting results across three applied levels and down to 2 March.\n")
