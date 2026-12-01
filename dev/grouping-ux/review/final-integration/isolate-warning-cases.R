root <- "/private/tmp/llw-m9-final-r7-b8suufxy/source"
pkgload::load_all(root, export_all = TRUE, quiet = TRUE)
library(testthat)
cat("Source:", root, "\n", R.version.string, "\n")
cases <- list(
  c("test-long-task.R", "a failed ExtendedTask can be retried in the same session"),
  c("test-module-contracts.R", "a malformed import can be corrected and retried in one module session"),
  c("test-prepare-module.R", "real Prepare workers cancel drain retry and reject changed-input completions")
)
results <- list()
for (i in seq_along(cases)) {
  spec <- cases[[i]]
  expressions <- parse(file.path(root, "tests/testthat", spec[[1L]]))
  is_test <- vapply(expressions, function(x) {
    is.call(x) && identical(x[[1L]], as.name("test_that"))
  }, logical(1))
  scope <- new.env(parent = globalenv())
  for (x in expressions[!is_test]) eval(x, envir = scope)
  selected <- Filter(function(x) {
    is.call(x) && identical(x[[1L]], as.name("test_that")) && identical(x[[2L]], spec[[2L]])
  }, as.list(expressions))
  stopifnot(length(selected) == 1L)
  path <- file.path("/private/tmp/llw-m9-final-review", paste0("r7-warning-case-", i, ".R"))
  writeLines(deparse(selected[[1L]], width.cutoff = 100L), path)
  cat("\nCASE", spec[[2L]], "\n")
  result <- testthat::test_file(path, env = scope, reporter = "summary", stop_on_failure = TRUE)
  results[[i]] <- as.data.frame(result)
}
summary <- do.call(rbind, results)
print(summary[, intersect(c("file", "test", "passed", "failed", "warning", "error", "skipped"), names(summary))])
saveRDS(summary, "/private/tmp/llw-m9-final-review/r7-warning-case-results.rds")
