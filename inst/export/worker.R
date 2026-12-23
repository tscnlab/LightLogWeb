# Execute a single job in a clean process with the same package and library paths as Shiny.
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
stopifnot(length(script) == 1L)
folder <- dirname(normalizePath(gsub("~+~", " ", script, fixed = TRUE), mustWork = TRUE))
root <- dirname(folder)
if (basename(root) == "inst" && file.exists(file.path(dirname(root), "DESCRIPTION"))) {
  pkgload::load_all(dirname(root), export_all = FALSE, helpers = FALSE, quiet = TRUE)
} else {
  loadNamespace("LightLogWeb", lib.loc = dirname(root))
}
job <- switch(Sys.getenv("LLW_JOB"), project = "project.R", export = "editable.R",
    file = "file.R", report = "report.R", stop("Unknown export job."))
context <- new.env(parent = asNamespace("LightLogWeb"))
context$code <- folder
sys.source(file.path(folder, job), envir = context)
