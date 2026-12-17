# From the project root, Rscript --vanilla dev/metrics-integration/verify-profiles.R
source("dev/summary-vision/runtime.R")
source("dev/metrics-integration/intervals.R")
cat(R.version.string, "· simulated data from dev/metrics-integration/intervals.R\n")
for (pkg in c("LightLogR", "shiny", "ggplot2", "dplyr"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")

check_day_visit <- function(record, seconds, person = "A", limited = FALSE) {
  b <- metrics_basis(record)
  card <- card_spec("M1", "minutes", "Temperature", -1, "TEMP", "shared", "MEDI", "default")
  run <- calculate_cards(b, card)
  row <- run$results[which(run$results$person == person)[2], ]
  stopifnot(metric_day_ok(row))
  route <- list(origin = "metrics", dataset_id = b$id, revision = b$revision,
    prepared = b$source$binding$prepared_checksum, participant = row$person, file = row$file,
    date = as.character(row$date), zone = b$zone, variable = metric_day_variable(row),
    visit = metric_day_id(row))
  original <- b$source$data$TEMP[row$input_index[[1]]]
  returned <- FALSE
  shiny::testServer(visualize_server, args = list(dataset = shiny::reactive(record),
    active = shiny::reactive(TRUE), on_prepare = function() NULL, on_group = function() NULL,
    day_request = shiny::reactive(route), on_summary = function() returned <<- TRUE), {
      session$setInputs(view = "day", variable = route$variable)
      stopifnot(identical(basis()$day_only, limited))
      if (limited) {
        session$setInputs(compare = "date", extent = "dataset")
        stopifnot(nrow(day_choices()) == 1L, !full_extent(), compare() == "none",
          grepl("500,000", output$context$html, fixed = TRUE))
      }
      stopifnot(identical(focus()$date, row$date), identical(basis()$files[focus()$file], row$file),
        variable() == "TEMP", measure()$unit == "°C", scale() == "linear",
        identical(day()$value, original), all(day()$epoch == seconds),
        grepl("Back to Metrics", output$metrics_return$html, fixed = TRUE))
      # For dense days the profile plots cell means. Statistics and linked
      # day observations use all of the original samples.
      p <- visualization_profile_plot(day(), ref(), start(), width(), "area",
        scale(), measure()$label, "temperature", compact = compact_day())
      layers <- ggplot2::ggplot_build(p)$data
      values <- unlist(lapply(layers, function(layer) layer$y))
      plotted <- if (compact_day()) colMeans(matrix(original, nrow = width() / seconds)) else original
      stopifnot(min(plotted) < 0, any(abs(values - min(plotted)) < 1e-8, na.rm = TRUE))
      if (seconds == 1 && !limited) {
        stopifnot(compact_day())
        session$setInputs(resolution = "full", style = "line")
        stopifnot(!compact_day(), identical(day()$value, original))
        p <- visualization_profile_plot(day(), ref(), start(), width(), "line",
          scale(), measure()$label, "temperature", compact = compact_day())
        layers <- ggplot2::ggplot_build(p)$data
        line <- Filter(function(x) length(x$y) == 86400L, layers)
        stopifnot(length(line) == 1L, isTRUE(all.equal(line[[1]]$y, original)))
        session$setInputs(resolution = "means")
        stopifnot(compact_day(), identical(day()$value, original))
      }
      session$setInputs(back_metrics = 1L)
    })
  stopifnot(returned)
  cat("PASS ·", seconds, "s · Metrics to Visualize and back, negative temperatures shown\n")
}
for (seconds in c(3600, 900, 300, 60, 10, 1))
  check_day_visit(metrics_interval_record(seconds), seconds)

# Three recordings exceed the 500,000-row Visualize limit together.
# The direct Metrics visit must open the requested person's date only.
one <- grouping_source(metrics_interval_record(1))$data[c("Id", "Datetime", "TEMP")]
large <- new_dataset_record(rbind(one, transform(one, Id = "B"), transform(one, Id = "C")),
  "Large simulated dataset", new_source_manifest("test", source_timezone = "UTC"),
  factual_metadata = list(variables = list(TEMP = list(label = "Temperature", unit = "°C"))),
  analysis_settings = list(primary_variable = "TEMP", daily_coverage_percent = 80,
    initial_grouping = new_grouping_spec("participant")))
stopifnot(grepl("500,000", try(visualization_basis(large), silent = TRUE), fixed = TRUE))
check_day_visit(large, 1, person = "B", limited = TRUE)
