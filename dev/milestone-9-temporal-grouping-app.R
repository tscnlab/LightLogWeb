options(sass.cache = file.path(tempdir(), "m9-temporal-sass"))
pkgload::load_all(".", quiet = TRUE)
source("dev/grouping-temporal/fixtures.R")
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[[1L]]) else 7503L
build <- if (length(args) >= 2L) args[[2L]] else "m9-s4-working"
shiny::runApp(temporal_grouping_app(m9_temporal_fixtures(), build),
  host = "127.0.0.1", port = port, launch.browser = FALSE)
