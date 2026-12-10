# Run from the LightLogWeb project root. Use its existing library without
# asking renv to restore or change the checkout during a local demonstration.
if (requireNamespace("renv", quietly = TRUE)) {
  project_library <- renv::paths$library(project = getwd())
  if (dir.exists(project_library)) .libPaths(c(project_library, .libPaths()))
}
stopifnot(as.character(utils::packageVersion("LightLogR")) == "0.10.3")
pkgload::load_all(".", quiet = TRUE)
