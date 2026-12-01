# Offline integration harness using the production UI, store and local workers.
options(sass.cache = file.path(tempdir(), "m9-integration-sass"))
pkgload::load_all(".", quiet = TRUE)
source("dev/grouping-ux/fixtures.R")
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[[1L]]) else 7536L
build <- if (length(args) >= 2L) args[[2L]] else "m9-integration-working"
fixtures <- m9_editor_fixtures()
# The production journey starts with fresh real data and no demonstration draft.
for (i in seq_along(fixtures)) {
  fixtures[[i]]["draft"] <- list(NULL)
}
legacy_source <- fixtures[[3L]]
legacy_raw <- dplyr::group_by(dataset_raw_data(legacy_source), Id)
legacy <- new_dataset_record(legacy_raw, "Legacy recipe with source groups",
  legacy_source$source_manifest, metadata_bundle = legacy_source$metadata_bundle,
  analysis_settings = list(primary_variable = "MEDI"), id = "dataset_m9legacy")
legacy_context <- preparation_context(legacy, legacy_raw)
legacy_step <- new_preparation_step("calibrate", list(variable = "MEDI",
  multiplier = 1, offset = 0, reference = ""), legacy_context)
legacy <- preparation_task_worker(list(action = "preview", record = legacy,
  recipe = new_recipe(list(legacy_step)), budget = 1024^3))$candidate
fixtures <- c(fixtures, list(legacy))
app <- lightlogweb_app(profile = "local", workers = 1L,
  initial_records = fixtures, initial_panel = "dashboard",
  registry_loader = function(...) stop("Live discovery is disabled in this offline integration showcase."))
server <- app$serverFuncSource()
ui <- environment(server)$ui
review_server <- function(input, output, session) {
  server(input, output, session)
  shiny::showNotification(paste("Offline production integration", build),
    id = "m9-integration-build", duration = NULL, closeButton = FALSE)
}
shiny::runApp(shiny::shinyApp(ui, review_server, onStart = app$onStart),
  host = "127.0.0.1", port = port, launch.browser = FALSE)
