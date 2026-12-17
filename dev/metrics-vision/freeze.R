# Run from the project root. Never overwrite an existing review copy.
source("dev/metrics-vision/app.R")
id <- metric_build()
destination <- file.path("/private/tmp", id)
files <- metric_files()
if (!dir.exists(destination)) {
  for (dir in unique(dirname(files))) {
    dir.create(file.path(destination, dir), recursive = TRUE, showWarnings = FALSE)
  }
  stopifnot(all(file.copy(files, file.path(destination, files), overwrite = FALSE)))
}
file_hashes <- function(paths) {
  vapply(paths, function(path) digest::digest(file = path, algo = "sha256"),
         character(1), USE.NAMES = FALSE)
}
stopifnot(identical(file_hashes(files), file_hashes(file.path(destination, files))))
cat(id, "·", length(files), "matching inputs\n", destination, "\n", .libPaths()[1], "\n")
