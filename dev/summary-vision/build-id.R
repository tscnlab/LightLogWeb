vision_files <- function() {
  sort(c(list.files("R", pattern = "[.]R$", full.names = TRUE),
    list.files("inst/app", full.names = TRUE, recursive = TRUE),
    "DESCRIPTION", "NAMESPACE", "_brand.yml", "renv.lock", fixture_path, sex_path,
    file.path(vision_dir, c("runtime.R", "fixture.R", "summary.R", "views.R", "display.R",
      "app.R", "build-id.R", "summary.css", "build-previews.R", "previews.rds"))))
}

vision_build <- function() {
  files <- vision_files()
  hashes <- vapply(files, function(path) digest::digest(file = path, algo = "sha256"), character(1))
  index <- paste(files, hashes, sep = " ", collapse = "\n")
  paste0("m11-vision-", substr(digest::digest(index, algo = "sha256", serialize = FALSE), 1, 12))
}
