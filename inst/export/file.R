# This directory is created by the server, never taken from an upload.
local({
  folder <- commandArgs(TRUE)[1]
  out <- function(name) file.path(folder, name)
  stage <- function(label) writeLines(label, out("stage"))
  tryCatch(
    {
      stage("Opening the applied selection")
      req_file <- readRDS(out("request.rds"))
      if (isTRUE(req_file$unchanged))
        req_file$x$prepared_payload <- req_file$x$raw_payload
      opt <- req_file$opt
      stopifnot(
        opt$kind %in% names(file_types),
        opt$format %in% file_types[[opt$kind]]
      )
      stage(switch(
        opt$kind,
        prepared = "Reading the prepared rows",
        metrics = "Matching cards to groups",
        summary = "Collecting the selected results",
        metadata = "Separating sources and edits",
        plot = "Drawing the selected chart"
      ))
      path <- out(paste0("output.", opt$format))
      if (length(req_file$day))
        req_file$plot <- day_figure(req_file$x, req_file$day)
      info <- switch(
        opt$kind,
        prepared = prepared_file(req_file$x, opt$format, path),
        metadata = if (opt$format == "zip")
          source_zip(req_file$x, isTRUE(opt$subset), path, stage) else
          metadata_file(req_file$x, opt$format, path),
        metrics = metrics_file(
          req_file$x,
          req_file$rows,
          req_file$settings,
          opt,
          path
        ),
        summary = summary_file(req_file$summary, req_file$settings, opt, path),
        plot = plot_file(req_file$plot, opt, path, req_file$revision)
      )
      stage("Checking the file")
      bytes <- file.size(path)
      if (bytes > 512 * 1024^2)
        file_problem(
          "This file exceeds 512 MiB. Choose a smaller selection or a compressed format."
        )
      stopifnot(is.finite(bytes), bytes > 0L)
      if (opt$format == "xlsx")
        stopifnot("xl/workbook.xml" %in% zip::zip_list(path)$filename)
      if (opt$format == "json")
        stopifnot(jsonlite::validate(paste(readLines(path), collapse = "\n")))
      saveRDS(c(info, list(bytes = bytes)), out("result.rds"))
      writeLines("ok", out("done"))
    },
    selection_error = function(e) writeLines(conditionMessage(e), out("error")),
    file_problem = function(e) writeLines(conditionMessage(e), out("error")),
    error = function(e) {
      message("File creation failed: ", conditionMessage(e))
      writeLines(
        "This file could not be completed. Try another format or a smaller selection. The analysis is unchanged.",
        out("error")
      )
    }
  )
})
