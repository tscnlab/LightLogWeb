options(sass.cache = file.path(tempdir(), "m10-patterns-sass"))
pkgload::load_all(".", quiet = TRUE)
source("dev/workbench-prepared/fixtures.R", local = TRUE)

m10_patterns_fixtures <- function() {
  records <- m10_prepared_fixtures()
  raw <- readRDS("dev/fixtures/melidos-iztech-light-glasses-1minute.rds")
  x <- raw[raw$Id == "IZTECH_S004", c("Id","Datetime","MEDI","LIGHT","TEMPERATURE","STATE","is.implicit")]
  source <- records[[1]]$source_manifest
  source$details$solar_location <- "Izmir study reference at 38.3 N, 26.6 E from https://ore.eu/article/view/1528"
  with_photoperiod <- function(data, name, id, manifest) {
    record <- new_dataset_record(data, name, manifest, id = id,
      factual_metadata = records[[1]]$factual_metadata, analysis_settings = list(primary_variable = "MEDI"))
    step <- new_preparation_step("add_photoperiod", list(method = "manual", latitude = 38.3, longitude = 26.6,
      solar_depression = 0, prefix = ""), preparation_context(record, data), id = "step_izmirsun")
    preview <- preparation_task_worker(list(action = "preview", record = record, recipe = new_recipe(list(step)), budget = 1024^3))
    preview$candidate
  }
  source$details$selection <- "All five retained dates for S004, including the recorded STATE channel."
  device <- with_photoperiod(x, "IZTECH · daylight and device state", "dataset_m10daylight", source)

  bands <- x[setdiff(names(x), "STATE")]
  bands$light.state <- cut(bands$LIGHT, breaks = c(0, 10, 100, Inf), right = FALSE,
    labels = c("0 to <10 lx", "10 to <100 lx", "100 lx or more"))
  bands$temperature.state <- cut(bands$TEMPERATURE, breaks = c(-Inf, 25, Inf), right = FALSE,
    labels = c("Below 25 °C", "25 °C or more"))
  source$details$selection <- "All five retained dates for S004 with two example categories derived from the recorded measurements."
  source$details$state_rules <- c(light.state = "Photopic illuminance (LIGHT), in lx. Bands start at 0, 10 and 100 lx.",
    temperature.state = "Sensor temperature (TEMPERATURE), in °C. The upper band starts at 25 °C.")
  derived <- with_photoperiod(bands, "IZTECH · two derived states", "dataset_m10twostates", source)
  c(records, list(device, derived))
}

m10_patterns_build <- function() {
  files <- sort(c(list.files("R", pattern = "\\.R$", full.names = TRUE), list.files("inst/app", full.names = TRUE, recursive = TRUE),
    "DESCRIPTION","NAMESPACE","_brand.yml","renv.lock","dev/fixtures/melidos-iztech-light-glasses-1minute.rds",
    "dev/workbench-prepared/fixtures.R","dev/workbench-patterns/app.R"))
  hashes <- vapply(files, digest::digest, character(1), algo = "sha256", serialize = FALSE, file = TRUE)
  paste0("m10-patterns-", substr(digest::digest(paste(files, hashes, collapse = "\n"), algo = "sha256", serialize = FALSE),1,12))
}

m10_patterns_app <- function() {
  app <- lightlogweb_app(profile = "local", workers = 1L, initial_records = m10_patterns_fixtures(), initial_panel = "visualize",
    registry_loader = function(...) stop("Live discovery is disabled in this offline showcase."))
  server <- app$serverFuncSource()
  ui <- htmltools::tagList(environment(server)$ui,
    shiny::tags$footer(class = "container small py-3", paste("Local integration showcase ·", m10_patterns_build())))
  shiny::shinyApp(ui, server, onStart = app$onStart)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  port <- if (length(args)) as.integer(args[1L]) else 7577L
  shiny::runApp(m10_patterns_app(), host = "127.0.0.1", port = port, launch.browser = FALSE)
}
