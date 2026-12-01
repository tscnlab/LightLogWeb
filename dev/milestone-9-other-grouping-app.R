options(sass.cache = file.path(tempdir(), "m9-other-sass"))
pkgload::load_all(".", quiet = TRUE)
source("dev/grouping-other/fixtures.R")
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[[1L]]) else 7508L
build <- if (length(args) >= 2L) args[[2L]] else "m9-s5-working"
shiny::runApp(other_grouping_app(m9_other_fixtures(), build),
  host = "127.0.0.1", port = port, launch.browser = FALSE)
