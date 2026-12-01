pkgload::load_all('.', quiet = TRUE)
cat(R.version.string, '\n')
for (package in c('LightLogR','dplyr','lubridate','shiny','bslib','sortable','testthat'))
  cat(package, as.character(packageVersion(package)), '\n')
cat('Input dev/fixtures/melidos-iztech-light-glasses-1minute.rds SHA256',
  sha256_file('dev/fixtures/melidos-iztech-light-glasses-1minute.rds'), '\n')
invisible(lapply(list.files('tests/testthat', pattern='^helper.*[.]R$', full.names=TRUE), source))
files <- list.files('tests/testthat',pattern='^test-(preparation.*|prepare.*|grouping.*|session-model)[.]R$',full.names=TRUE)
failed <- FALSE; total <- 0L; skipped <- 0L
for (file in files) {
  x <- testthat::test_file(file, reporter='summary')
  s <- as.data.frame(x); total <- total + sum(s$nb); skipped <- skipped + sum(s$skipped)
  failed <- failed || any(s$failed > 0L) || any(s$error)
  cat('RESULT', basename(file), 'assertions', sum(s$nb), 'failed', sum(s$failed), 'errors',sum(s$error),'skipped',sum(s$skipped),'\n')
}
source('dev/grouping-other/fixtures.R')
records <- m9_other_fixtures()
stopifnot(inherits(other_grouping_app(records, workers=0), 'shiny.appobj'))
for (record in records) {
  value <- preparation_task_worker(list(action='preview',record=record,
    recipe=preparation_saved_recipe(record),budget=1024^3))
  stopifnot(identical(record$raw_payload,value$candidate$raw_payload))
  result <- grouping_evaluate(grouping_source(value$candidate),value$comparison$grouping)
  cat('FIXTURE',record$display_name,'source rows',nrow(unserialize(record$raw_payload)),
    'preview rows',result$rows,'groups',result$groups,'unknown solar rows', result$unknown_solar_rows,'\n')
}
cat('TOTAL assertions',total,'skipped',skipped,'failed',failed,'\n')
stopifnot(!failed, skipped == 0L)
