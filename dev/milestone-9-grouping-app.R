# RENV_CONFIG_SANDBOX_ENABLED=FALSE Rscript dev/milestone-9-grouping-app.R [port] [build-id]
# Offline development shell; no main-app integration or dependency installation.
options(sass.cache = file.path(tempdir(), "m9-sass"))
source("dev/grouping-vision/prototype.R", local = TRUE)
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[[1L]]) else 7480L
build_id <- if (length(args) >= 2L) args[[2L]] else "m9-s1-vision-r6"
shiny::runApp(grouping_vision_app(build_id = build_id),
  host = "127.0.0.1", port = port, launch.browser = FALSE)
