pkgload::load_all('.', quiet=TRUE)
cat(R.version.string, '\n')
invisible(lapply(list.files('tests/testthat', pattern='^helper.*[.]R$',full.names=TRUE),source))
failed <- FALSE
for (file in c('test-prepare-flow.R','test-prepare-module.R')) {
 x <- testthat::test_file(file.path('tests/testthat',file),reporter='summary')
 s <- as.data.frame(x)
 cat('RESULT',file,'assertions',sum(s$nb),'failed',sum(s$failed),'errors',sum(s$error),'skipped',sum(s$skipped),'\n')
 failed <- failed || any(s$failed > 0L) || any(s$error)
}
stopifnot(!failed)
