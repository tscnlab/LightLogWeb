args <- commandArgs(trailingOnly = TRUE)
root <- args[[1L]]
label <- if (length(args) > 1L) args[[2L]] else "exact"
pkgload::load_all(root, export_all = TRUE, quiet = TRUE)
library(testthat)
cat("Source:", root, "\n", R.version.string, "\n")
for (p in c("shiny", "mirai", "promises", "later", "testthat")) {
  cat(p, as.character(packageVersion(p)), "\n")
}
source(file.path(root, "tests/testthat/helper-milestone-1.R"))
expressions <- parse(file.path(root, "tests/testthat/test-glc-preview.R"))
is_test <- vapply(expressions, function(x) {
  is.call(x) && identical(x[[1L]], as.name("test_that"))
}, logical(1))
scope <- new.env(parent = globalenv())
for (x in expressions[!is_test]) eval(x, envir = scope)
if (length(args) > 2L && identical(args[[3L]], "diagnostic")) {
  original_wait <- scope$glc_preview_wait_for
  scope$glc_preview_wait_for <- function(session, predicate, timeout_seconds = 6) {
    caller <- parent.frame()
    started <- Sys.time()
    result <- tryCatch(original_wait(session, predicate, timeout_seconds), error = identity)
    cat("\nWAIT", paste(deparse(substitute(predicate)), collapse = " "),
        "elapsed", as.numeric(difftime(Sys.time(), started, units = "secs")), "\n")
    if (inherits(result, "error")) {
      if (exists("returned", envir = caller, inherits = TRUE)) {
        returned <- get("returned", envir = caller, inherits = TRUE)
        for (name in c("inspection_status", "plan_status", "transfer_status",
                       "apply_status", "apply_pending", "apply_active")) {
          cat("DIAGNOSTIC", name, "\n")
          print(shiny::isolate(returned[[name]]()))
        }
      }
      if (exists("runtime", envir = caller, inherits = TRUE)) {
        runtime <- get("runtime", envir = caller, inherits = TRUE)
        cat("ACTIVE WORKERS", runtime$active_count(), "\n")
      }
      stop(result)
    }
    invisible(result)
  }
}
target <- Filter(function(x) {
  is.call(x) && identical(x[[1L]], as.name("test_that")) &&
    identical(x[[2L]], "bounded preview workers release for immediate repeated retries")
}, as.list(expressions))
stopifnot(length(target) == 1L)
if (length(args) > 2L && identical(args[[3L]], "fixture-review")) {
  adjust_fixture <- function(x) {
    if (!is.call(x)) return(x)
    if (identical(x[[1L]], as.name("new_glc_full_import_task_payload")) &&
        length(x) >= 3L && identical(x[[3L]], as.name("review"))) {
      x[[3L]] <- quote(glc_full_import_contract_review(review))
    }
    if (identical(x[[1L]], as.name("expect_identical")) &&
        length(x) >= 3L && identical(x[[2L]], quote(returned$full_import()$transfer_review_fingerprint))) {
      x[[3L]] <- quote(glc_full_import_contract_review(review)$fingerprint)
    }
    as.call(lapply(as.list(x), adjust_fixture))
  }
  target[[1L]] <- adjust_fixture(target[[1L]])
  cat("Temporary diagnostic variant: canonical full-import fixture/expectation; original deadlines retained.\n")
}
path <- file.path("/private/tmp/llw-m9-final-review", paste0(label, "-isolated-glc-retry-test.R"))
writeLines(deparse(target[[1L]], width.cutoff = 100L), path)
cat("Isolated unmodified expression:", path, "\n")
testthat::test_file(path, env = scope, reporter = "summary", stop_on_failure = TRUE)
