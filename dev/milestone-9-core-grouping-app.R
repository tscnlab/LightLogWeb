# RENV_CONFIG_SANDBOX_ENABLED=FALSE Rscript dev/milestone-9-core-grouping-app.R [port] [build-id]
options(sass.cache = file.path(tempdir(), "m9-core-sass"))
pkgload::load_all(".", quiet = TRUE)
source("dev/grouping-core/fixtures.R")
records <- m9_core_fixtures()
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[[1L]]) else 7492L
build <- if (length(args) >= 2L) args[[2L]] else "m9-s2-working"
shiny::runApp(grouping_app(records, build), host = "127.0.0.1", port = port, launch.browser = FALSE)
