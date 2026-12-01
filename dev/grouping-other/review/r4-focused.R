pkgload::load_all('.', quiet = TRUE)
cat(R.version.string, '\n')
for (package in c('LightLogR', 'dplyr', 'lubridate', 'shiny', 'bslib', 'sortable', 'testthat', 'jsonlite'))
  cat(package, as.character(packageVersion(package)), '\n')
cat('INPUT SHA256', sha256_file('dev/fixtures/melidos-iztech-light-glasses-1minute.rds'), '\n')
invisible(lapply(list.files('tests/testthat', pattern = '^helper.*[.]R$', full.names = TRUE), source))
x <- testthat::test_file('tests/testthat/test-grouping-other.R', reporter = 'summary')
s <- as.data.frame(x)
cat('RESULT assertions', sum(s$nb), 'failed', sum(s$failed), 'errors', sum(s$error), 'skipped', sum(s$skipped), '\n')
stopifnot(sum(s$failed) == 0L, !any(s$error), sum(s$skipped) == 0L)
source('dev/grouping-other/fixtures.R')
records <- m9_other_fixtures()
stopifnot(inherits(other_grouping_app(records, workers = 0), 'shiny.appobj'))
for (record in records) {
  value <- preparation_task_worker(list(action = 'preview', record = record,
    recipe = preparation_saved_recipe(record), budget = 1024^3))
  stopifnot(identical(record$raw_payload, value$candidate$raw_payload))
  result <- grouping_evaluate(grouping_source(value$candidate), value$comparison$grouping)
  cat('FIXTURE', record$display_name, 'source rows', nrow(unserialize(record$raw_payload)),
    'preview rows', result$rows, 'groups', result$groups, '\n')
}
cat('PASS', length(records), 'fixtures and app constructor\n')
