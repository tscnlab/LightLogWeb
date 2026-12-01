options(sass.cache = file.path(tempdir(), "m9-prepare-sass"))
pkgload::load_all(".", quiet = TRUE)
source("dev/grouping-prepare/fixtures.R")
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[[1L]]) else 7498L
build <- if (length(args) >= 2L) args[[2L]] else "m9-s3-working"
shiny::runApp(preparation_grouping_app(m9_prepare_fixtures(), build),
  host = "127.0.0.1", port = port, launch.browser = FALSE)
