options(sass.cache = file.path(tempdir(), "m9-editor-sass"))
pkgload::load_all(".", quiet = TRUE)
source("dev/grouping-ux/fixtures.R")
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[[1L]]) else 7519L
build <- if (length(args) >= 2L) args[[2L]] else "m9-s6-preview-working"
shiny::runApp(grouping_editor_app(m9_editor_fixtures(), build),
  host = "127.0.0.1", port = port, launch.browser = FALSE)
