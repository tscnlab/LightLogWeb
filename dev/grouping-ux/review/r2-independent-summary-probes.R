pkgload::load_all('/private/tmp/llw-m9-s6-editor-r2-0jih0t2d/source',quiet=TRUE)
cat(R.version.string,'\n')
for(p in c('shiny','dplyr','jsonlite'))cat(p,as.character(packageVersion(p)),'\n')
form <- c(list(grouping_action='set',grouping_keys=c('clock_window','numeric_bin')),
  preparation_grouping_form_defaults())
context <- list(variables=list(MEDI=list(grouping_unit=list(unit='lx'))))
form$grouping_window_start <- '22:00:30'
form$grouping_window_end <- '06:00:45'
cat('Window fields:22:00:30 and06:00:45\n')
print(grouping_editor_summary('clock_window',form,context))
form$grouping_bin_variable <- 'MEDI'
form$grouping_bin_cuts <- '1,1.0000000000000002'
cuts <- grouping_parse_cuts(form$grouping_bin_cuts)
stopifnot(cuts[2]>cuts[1])
cat('Distinct valid cuts:',paste(grouping_numeric_text(cuts),collapse=', '),'\n')
print(grouping_editor_summary('numeric_bin',form,context))

window <- grouping_editor_summary('clock_window',form,context)
stopifnot(!window$invalid,grepl('22:00:30–06:00:45',window$text,fixed=TRUE))
precise <- grouping_editor_summary('numeric_bin',form,context)
stopifnot(!precise$invalid,grepl('1, 1.0000000000000002',precise$text,fixed=TRUE))
form$grouping_window_start <- '22:00:00'; form$grouping_window_end <- '06:00:00'
stopifnot(identical(grouping_editor_summary('clock_window',form,context)$text,'22:00–06:00 · Inside + Outside'))
form$grouping_bin_cuts <- '1,1.0000000000000002,2,3,4,5'
long <- grouping_editor_summary('numeric_bin',form,context)
print(long)
stopifnot(!long$invalid,grepl('1, 1.0000000000000002, 2, 3 (+2 more)',long$text,fixed=TRUE))
cat('PASS: consequential seconds, adjacent cuts, whole-minute compact form and explicitly abbreviated long cut list.\n')
