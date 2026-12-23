# A server-created request scoped to this process. No uploaded script,
# custom project configuration or source data is run as Quarto input.
local({
  folder <- commandArgs(TRUE)[1]
  stopifnot(dir.exists(folder), startsWith(basename(folder), "llw-report-"))
  out <- function(name) file.path(folder, name)
  stage <- function(text) writeLines(text, out("stage"))
  problem <- "Could not read the selected results. Reopen the view and try again."
  tryCatch(
    {
      stage("Reading applied results")
      q <- readRDS(out("request.rds"))
      fmt <- q$options$format
      keys <- q$options$sections
      stopifnot(
        length(keys) > 0,
        all(keys %in% names(report_parts)),
        fmt %in% names(report_formats),
        all(
          q$options$figures %in%
            c("coverage", "summary", "visualize", "metrics")
        )
      )
      work <- out("render")
      stopifnot(dir.create(work, mode = "0700"))
      problem <- "A selected result or plot could not be formatted. Try fewer sections."
      stage(
        if (length(q$options$figures)) "Preparing tables and plots" else
          "Formatting selected results"
      )
      display <- report_data(q, work)
      saveRDS(display, file.path(work, "display.rds"))
      rm(q)
      stopifnot(all(file.copy(
        file.path(code, c("report.qmd", "present.R", "report.css")),
        work
      )))
      jsonlite::write_json(
        list(sections = keys),
        file.path(work, "params.json"),
        auto_unbox = FALSE
      )
      stage(paste("Rendering", report_formats[[fmt]], "with Quarto"))
      problem <- switch(
        fmt,
        pdf = "PDF rendering failed. Retry or switch to HTML. Your analysis is safe.",
        docx = "Word rendering failed. Retry or switch to HTML. Your analysis is safe.",
        html = "HTML rendering failed. Retry with fewer sections. Your analysis is safe."
      )
      target <- if (fmt == "pdf") "typst" else fmt
      result <- processx::run(
        unname(Sys.which("quarto")),
        c(
          "render",
          "report.qmd",
          "--to",
          target,
          "--execute-params",
          "params.json",
          "--no-clean"
        ),
        wd = work,
        env = report_env(folder),
        timeout = 150000,
        error_on_status = FALSE
      )
      if (result$status != 0L) stop(paste(result$stderr, result$stdout))
      stage("Checking the finished report")
      file <- paste0("report.", fmt)
      artifact <- file.path(work, file)
      stopifnot(file.exists(artifact), file.size(artifact) > 500)
      if (fmt == "pdf")
        stopifnot(identical(
          readBin(artifact, "raw", n = 5),
          charToRaw("%PDF-")
        ))
      if (fmt == "docx")
        stopifnot(
          "word/document.xml" %in% utils::unzip(artifact, list = TRUE)$Name
        )
      if (fmt == "html")
        stopifnot(any(grepl(
          "</html>",
          readLines(artifact, warn = FALSE),
          fixed = TRUE
        )))
      stopifnot(file.rename(artifact, out(file)))
    },
    error = function(e) {
      message(conditionMessage(e))
      writeLines(problem, out("problem"))
      quit(status = 1L)
    }
  )
})
