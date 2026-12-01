args <- commandArgs(trailingOnly = TRUE)
root <- args[[1L]]
pkgload::load_all(root, export_all = TRUE, quiet = TRUE)
source(file.path(root, "tests/testthat/helper-milestone-1.R"))
cat(R.version.string, "\n")
result <- testthat::test_file(file.path(root, "tests/testthat/test-dashboard-data.R"), reporter = "summary", stop_on_failure = TRUE)
print(as.data.frame(result)[, c("test", "passed", "failed", "warning", "skipped")])
