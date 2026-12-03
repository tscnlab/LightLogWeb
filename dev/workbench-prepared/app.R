# Start from the checkout or a frozen copy using the existing project R library.
options(sass.cache = file.path(tempdir(), "m10-prepared-sass"))
pkgload::load_all(".", quiet = TRUE)
source("dev/workbench-prepared/fixtures.R", local = TRUE)
m10_prepared_build <- function() {
  files <- sort(c(list.files("R", pattern = "\\.R$", full.names = TRUE),
    list.files("inst/app", full.names = TRUE, recursive = TRUE), "DESCRIPTION","NAMESPACE","_brand.yml",
    "renv.lock","dev/fixtures/melidos-iztech-light-glasses-1minute.rds",
    "dev/workbench-prepared/app.R","dev/workbench-prepared/fixtures.R"))
  hashes <- vapply(files, digest::digest, character(1), algo = "sha256", serialize = FALSE, file = TRUE)
  paste0("m10-prepared-", substr(digest::digest(paste(files, hashes, collapse = "\n"), algo = "sha256", serialize = FALSE),1,12))
}
m10_prepared_app <- function() {
  app <- lightlogweb_app(profile = "local", workers = 1L, initial_records = m10_prepared_fixtures(), initial_panel = "visualize",
    registry_loader = function(...) stop("Live discovery is disabled in this offline showcase."))
  server <- app$serverFuncSource()
  build <- m10_prepared_build()
  ui <- htmltools::tagList(environment(server)$ui,
    shiny::tags$footer(class = "container small py-3", paste("Local integration showcase ·",build)))
  shiny::shinyApp(ui, server, onStart = app$onStart)
}
if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  port <- if (length(args)) as.integer(args[1L]) else 7570L
  shiny::runApp(m10_prepared_app(), host = "127.0.0.1", port = port, launch.browser = FALSE)
}
