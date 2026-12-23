args <- commandArgs(TRUE)
stopifnot(length(args) == 2L, args[1] %in% c("save", "open"))
path <- function(name) file.path(args[2], name)
progress <- function(note) writeLines(note, path("stage"))
tryCatch(
  {
    archive <- path("file.llwproj")
    if (args[1] == "save") {
      payload <- readRDS(path("trusted.rds"))
      project_write(
        payload$record,
        payload$analysis,
        archive,
        progress,
        isTRUE(payload$subset)
      )
      rm(payload)
      gc()
    }
    # Check every download with exactly the same loader as a future upload.
    checked <- project_candidate(project_read(archive, progress))
    if (args[1] == "open") {
      progress("Preparing the preview")
      saveRDS(checked, path("checked.rds"), compress = FALSE)
    }
    writeLines("ok", path("done"))
  },
  project_error = function(e) {
    writeLines(conditionMessage(e), path("error"))
  },
  error = function(e) {
    message("Project worker stopped in ", class(e)[1])
    writeLines(
      if (args[1] == "save")
        "These readings or settings could not be saved and reopened safely. Check the applied settings or try a smaller dataset." else
        "The project could not be rebuilt safely. Check its source and software versions, or choose another copy.",
      path("error")
    )
  }
)
