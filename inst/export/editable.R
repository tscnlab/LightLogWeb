root <- commandArgs(TRUE)[1]
out <- function(n) file.path(root, n)
progress <- function(text) writeLines(text, out("stage"))
tryCatch(
  {
    # This payload is created by the Shiny session. It is never a user upload.
    p <- readRDS(out("request.rds"))
    if (isTRUE(p$unchanged)) {
      stopifnot(is.null(p$x$prepared_payload), is.raw(p$x$raw_payload))
      p$x$prepared_payload <- p$x$raw_payload
    }
    book <- write_replay(
      p$x,
      out("sources"),
      p$formats,
      p$inputs,
      progress,
      p$ancestors,
      p$views
    )
    progress("Checking the ZIP")
    pack_replay(out("sources"), out("analysis.zip"))
    missing <- Filter(function(f) !f$included && !f$download, book$files)
    preview <- lapply(
      setNames(nm = p$formats),
      function(n) readLines(file.path(out("sources"), n))
    )
    saveRDS(
      list(
        preview = preview,
        missing = vapply(missing, function(f) f$path, ""),
        size = file.size(out("analysis.zip"))
      ),
      out("result.rds")
    )
    writeLines("ok", out("done"))
  },
  unsupported_export = function(e)
    writeLines(conditionMessage(e), out("error")),
  error = function(e) {
    message("Stopped while preparing sources in ", class(e)[1])
    writeLines(
      "The sources could not be prepared. Your data are unchanged. Check the applied settings or try a smaller input.",
      out("error")
    )
  }
)
