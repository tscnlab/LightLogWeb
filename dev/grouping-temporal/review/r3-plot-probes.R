options(width = 130)
pkgload::load_all('/private/tmp/llw-m9-s4-r3-c00rbfly/source', quiet = TRUE)
cat(R.version.string, '\n')
for (p in c('LightLogR','lubridate','dplyr','ggplot2','pkgload')) cat(p, as.character(packageVersion(p)), '\n')
cat('Synthetic instants declared in this file. Exact frozen R3.\n')
cases <- list(
  list(label = 'Before skipped midnight', zone = 'America/Sao_Paulo', utc = c('2018-11-03 15:00:00','2018-11-04 02:59:00'), fallback = TRUE),
  list(label = 'After skipped midnight', zone = 'America/Sao_Paulo', utc = c('2018-11-04 03:00:00','2018-11-04 13:59:00'), fallback = TRUE),
  list(label = 'Repeated midnight', zone = 'America/Havana', utc = c('2025-11-02 04:30:00','2025-11-02 05:30:00','2025-11-02 17:00:00'), fallback = TRUE),
  list(label = 'Ordinary spring transition', zone = 'Europe/Berlin', utc = c('2026-03-28 23:00:00','2026-03-29 21:59:00'), fallback = FALSE),
  list(label = 'Ordinary autumn transition', zone = 'Europe/Berlin', utc = c('2026-10-24 22:00:00','2026-10-25 22:59:00'), fallback = FALSE))
results <- list()
for (case in cases) {
  times <- lubridate::with_tz(as.POSIXct(case$utc, tz = 'UTC'), case$zone)
  raw <- data.frame(Id = 'A', Datetime = times, MEDI = seq_along(times) * 100)
  record <- new_dataset_record(raw, 'Independent plot audit', new_source_manifest('synthetic'),
    analysis_settings = list(primary_variable = 'MEDI'))
  context <- preparation_context(record, raw)
  before <- serialize(raw, NULL)
  view <- preparation_day_view(raw, integer(nrow(raw)), context, prepared = raw, source_rows = seq_len(nrow(raw)))
  plot <- preparation_preview_plot(view, context)
  built <- ggplot2::ggplot_build(plot)
  x <- built$data[[1L]]$x
  passed <- all(is.finite(x)) && identical(range(x), range(as.numeric(times))) &&
    identical(is.null(plot$scales$get_scales('x')$limits), case$fallback) && identical(before, serialize(raw, NULL))
  results[[case$label]] <- passed
  cat(if (passed) 'PASS' else 'FAIL', case$label, '\n')
  print(data.frame(instant = format(times, '%Y-%m-%d %H:%M:%S %z', tz = case$zone)))
  cat('Source point range preserved:', identical(range(x), range(as.numeric(times))),
    'observed-range fallback:', is.null(plot$scales$get_scales('x')$limits), '\n')
  print(built$layout$panel_params[[1L]]$x$get_labels())
}
stopifnot(all(unlist(results)))
