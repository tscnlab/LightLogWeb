# Local review only. The production app opens its normal session library.
source("dev/summary-vision/runtime.R", local = TRUE)
source("dev/metrics-vision/fixture.R", local = TRUE)

source("dev/metrics-integration/intervals.R", local = TRUE)

metrics_integration_records <- function(include_simulated = FALSE) {
  make <- function(record, title, keys, zone = "prepared", primary = "MEDI", minimum = 80) {
    data <- dataset_raw_data(record)
    raw <- new_dataset_record(data, title, record$source_manifest, id = record$id,
      factual_metadata = record$factual_metadata, analysis_settings = list(primary_variable = primary,
        initial_grouping = new_grouping_spec(), daily_coverage_percent = minimum))
    context <- preparation_context(raw, data)
    spec <- new_grouping_spec(keys, zone)
    step <- new_preparation_step("grouping", list(action = "set", keys = keys, timezone = zone,
        temporal = spec$temporal, other = spec$other),
      context, id = sub("^dataset_", "step_", record$id))
    draft <- stage_dataset_draft(raw, list(recipe = new_recipe(list(step))))
    apply_dataset_draft(preview_dataset_draft(draft, function(raw_data, recipe, ...)
      evaluate_preparation(raw_data, recipe, context)))
  }

  records <- list(make(metric_record(TRUE), "IZTECH · 10 people × 6 days", "participant"),
       make(metric_record(TRUE, TRUE), "IZTECH · Shortened days", c("day_type", "participant")),
       make(metric_record(), "IZTECH · 4 people × 48 h (UTC)", c("participant", "local_date"),
         "UTC", "LIGHT", 50))
  if (!include_simulated) return(records)
  c(records, lapply(metric_intervals, metrics_interval_record),
    list(metrics_mixed_record(), metrics_interval_record(300, gaps = TRUE), metrics_spacing_record()))
}

metrics_integration_files <- function() {
  sort(c(list.files("R", pattern = "[.]R$", full.names = TRUE), list.files("inst/app", recursive = TRUE, full.names = TRUE),
    "DESCRIPTION", "NAMESPACE", "LICENSE", "_brand.yml", "renv.lock", iztech_file,
    "dev/summary-vision/runtime.R", "dev/metrics-vision/fixture.R", "dev/metrics-integration/app.R",
    "dev/metrics-integration/intervals.R"))
}

metrics_integration_id <- function() {
  files <- metrics_integration_files()
  hashes <- vapply(files, function(f) digest::digest(file = f, algo = "sha256"), character(1))
  paste0("m12-integrated-",substr(digest::digest(paste(files,hashes,collapse="\n"),algo="sha256",serialize=FALSE),1,12))
}

metrics_integration_app <- function() {
  main <- lightlogweb_app(profile = "local", workers = 1L, initial_records = metrics_integration_records(TRUE),
    initial_panel = "metrics", registry_loader = function(...) stop("This local showcase uses the offline session library."))
  server <- main$serverFuncSource()
  ui <- htmltools::tagList(environment(server)$ui,
    shiny::tags$footer(class = "container small py-3", paste("Metrics · Slice 6 ·", metrics_integration_id(), "· LightLogR 0.10.3 · "),
      shiny::tags$a(href = "https://doi.org/10.5281/zenodo.16568109", "Didikoglu et al. (2025), IZTECH v1.0.1"),
      " · CC BY 4.0 · The shortened sample trims the first and last dates of S002, S003 and S005."))
  shiny::shinyApp(ui,server,onStart = main$onStart)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  shiny::runApp(metrics_integration_app(),host = "127.0.0.1",
    port = if (length(args)) as.integer(args[1]) else 7672L,launch.browser = FALSE)
}
