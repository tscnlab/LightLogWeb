pkgload::load_all('.', quiet = TRUE)
cat(R.version.string, '\n')
for (package in c('LightLogR','dplyr','lubridate','shiny','bslib','sortable','testthat'))
  cat(package, as.character(packageVersion(package)), '\n')
cat('Input dev/fixtures/melidos-iztech-light-glasses-1minute.rds SHA256',
  sha256_file('dev/fixtures/melidos-iztech-light-glasses-1minute.rds'), '\n')
invisible(lapply(list.files('tests/testthat', pattern='^helper.*[.]R$', full.names=TRUE), source))
files <- list.files('tests/testthat',pattern='^test-(preparation.*|prepare.*|grouping|session-model)[.]R$',full.names=TRUE)
failed <- FALSE; total <- 0L; skipped <- 0L
for (file in files) {
  x <- testthat::test_file(file, reporter='summary')
  s <- as.data.frame(x); total <- total + sum(s$nb); skipped <- skipped + sum(s$skipped)
  failed <- failed || any(s$failed > 0L) || any(s$error)
  cat('RESULT', basename(file), 'assertions', sum(s$nb), 'failed', sum(s$failed), 'errors',sum(s$error),'skipped',sum(s$skipped),'\n')
}
source('dev/grouping-prepare/fixtures.R')
records <- m9_prepare_fixtures()
stopifnot(inherits(preparation_grouping_app(records, workers=0), 'shiny.appobj'))
for (record in records) {
  original <- record$raw_payload
  value <- preparation_task_worker(list(action='preview',record=record,
    recipe=preparation_saved_recipe(record),budget=1024^3))
  stopifnot(identical(original,value$candidate$raw_payload))
  cat('FIXTURE',record$display_name,'source rows',nrow(unserialize(original)),
    'preview rows',value$comparison$after$rows,'groups',
    grouping_evaluate(grouping_source(value$candidate),value$comparison$grouping)$groups,'\n')
}
cat('TOTAL assertions',total,'skipped',skipped,'failed',failed,'\n')
stopifnot(!failed)
