source("dev/workbench-patterns/app.R", local = TRUE)

m10_final_fixtures <- function() {
  records <- m10_patterns_fixtures()
  raw <- readRDS("dev/fixtures/melidos-iztech-light-glasses-1minute.rds")
  x <- raw[c("Id", "Datetime", "MEDI", "LIGHT", "AMB.LIGHT", "TEMPERATURE", "is.implicit")]
  source <- records[[1L]]$source_manifest
  source$details$selection <- "All 17 recordings and every retained one-minute timestamp from the pinned IZTECH snapshot."
  full <- new_dataset_record(x, "IZTECH · all 17 recordings", source, id = "dataset_m10full",
    factual_metadata = records[[1L]]$factual_metadata, analysis_settings = list(primary_variable = "MEDI"))
  c(records, list(full))
}

m10_final_build <- function() {
  files <- sort(c(list.files("R", pattern = "\\.R$", full.names = TRUE),
    list.files("inst/app", full.names = TRUE, recursive = TRUE),
    "DESCRIPTION", "NAMESPACE", "_brand.yml", "renv.lock", "dev/fixtures/melidos-iztech-light-glasses-1minute.rds",
    "dev/workbench-prepared/fixtures.R", "dev/workbench-patterns/app.R", "dev/workbench-final/app.R"))
  hashes <- vapply(files, digest::digest, character(1), algo = "sha256", serialize = FALSE, file = TRUE)
  paste0("m10-final-", substr(digest::digest(paste(files, hashes, collapse = "\n"),
    algo = "sha256", serialize = FALSE), 1, 12))
}

m10_final_app <- function() {
  app <- lightlogweb_app(profile = "local", workers = 1L, initial_records = m10_final_fixtures(), initial_panel = "visualize",
    registry_loader = function(...) stop("This local showcase opens the datasets in the session library."))
  server <- app$serverFuncSource()
  ui <- htmltools::tagList(environment(server)$ui,
    shiny::tags$footer(class = "container small py-3", paste("Local integration showcase ·", m10_final_build())))
  shiny::shinyApp(ui, server, onStart = app$onStart)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  port <- if (length(args)) as.integer(args[1L]) else 7587L
  shiny::runApp(m10_final_app(), host = "127.0.0.1", port = port, launch.browser = FALSE)
}
