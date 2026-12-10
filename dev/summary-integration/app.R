source("dev/summary-vision/runtime.R", local = TRUE)
source("dev/summary-vision/fixture.R", local = TRUE)
source("dev/summary-integration/cohort.R", local = TRUE)

summary_integration_records <- function() {
  original <- vision_record()
  subset <- dplyr::filter(dataset_raw_data(original), Id %in% c("IZTECH_S002", "IZTECH_S004"))
  manifest <- original$source_manifest
  manifest$details$participants <- sort(unique(subset$Id))
  second <- new_dataset_record(subset, "IZTECH · S002 and S004 (UTC)", manifest, id = "dataset_m11utc",
    factual_metadata = original$factual_metadata, analysis_settings = list(primary_variable = "LIGHT", initial_grouping = new_grouping_spec()))
  list(original, apply_vision_group(second, "person", "UTC"))
}

summary_integration_files <- function() {
  sort(c(list.files("R", pattern = "[.]R$", full.names = TRUE), list.files("inst/app", recursive = TRUE, full.names = TRUE),
    "DESCRIPTION", "NAMESPACE", "LICENSE", "_brand.yml", "renv.lock", fixture_path, sex_path,
    "dev/summary-vision/runtime.R", "dev/summary-vision/fixture.R", "dev/summary-integration/app.R",
    "dev/summary-integration/cohort.R", extra_fixtures))
}

summary_integration_id <- function() {
  files <- summary_integration_files()
  hashes <- vapply(files, function(f) digest::digest(file = f, algo = "sha256"), character(1))
  paste0("m11-integrated-",substr(digest::digest(paste(files,hashes,collapse="\n"),algo="sha256",serialize=FALSE),1,12))
}

summary_integration_app <- function() {
  main <- lightlogweb_app(profile = "local", workers = 1L, initial_records = c(summary_integration_records(), summary_extra_records()),
    initial_panel = "summary", registry_loader = function(...) stop("This local showcase uses the offline session library."))
  server <- main$serverFuncSource()
  ui <- htmltools::tagList(environment(server)$ui,
    shiny::tags$footer(class = "container small py-3", paste("Local integration showcase ·",summary_integration_id())))
  shiny::shinyApp(ui,server,onStart = main$onStart)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  shiny::runApp(summary_integration_app(),host = "127.0.0.1",
    port = if (length(args)) as.integer(args[1]) else 7595L,launch.browser = FALSE)
}
