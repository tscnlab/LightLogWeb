pkgload::load_all('/private/tmp/llw-m9-s6-preview-r3-3o8ng9m8/source', quiet = TRUE)
cat(R.version.string, '\n')
for (p in c('shiny','ggplot2','dplyr','lubridate','LightLogR')) cat(p, as.character(packageVersion(p)), '\n')
source('/private/tmp/llw-m9-s6-preview-r3-3o8ng9m8/source/dev/grouping-temporal/fixtures.R')
r <- m9_temporal_stage(m9_temporal_record('2018-11-03 12:00:00', '2018-11-04 12:00:00',
  'America/Sao_Paulo', 'dataset_reviewmidnight', 'Review midnight'), c('participant','local_hour'))
raw <- unserialize(r$raw_payload)
ctx <- preparation_context(r, raw)
for (day in c('2018-11-03','2018-11-04')) {
  v <- preparation_recipe_view(raw, preparation_saved_recipe(r), ctx,
    list(id=as.character(raw$Id[[1L]]), day=day))
  cat('\nMIDNIGHT', day, 'strip rows', nrow(v$groups$after$points), '\n')
  main <- tryCatch({ ggplot2::ggplot_build(preparation_preview_plot(preparation_group_plot_view(v, TRUE),ctx)); 'PASS' }, error=function(e)conditionMessage(e))
  strip <- tryCatch({ ggplot2::ggplotGrob(preparation_group_strip(v)$plot); 'PASS' }, error=function(e)conditionMessage(e))
  cat('Main:', main, '\nStrip:', strip, '\n'); stopifnot(main == 'PASS', strip == 'PASS')
}

raw <- data.frame(Id='A',Datetime=as.POSIXct('2026-01-05',tz='UTC')+0:5*60,
  MEDI=c(1,2,3,4,5,6),file_group_id='one',State=c('A','B','A','B','A','B'))
r <- new_dataset_record(raw,'Only step audit',new_source_manifest('synthetic',source_timezone='UTC'),
  analysis_settings=list(primary_variable='MEDI',initial_grouping=new_grouping_spec()))
ctx <- preparation_context(r,raw)
step <- function(keys,action='set') new_preparation_step('grouping',list(action=action,keys=keys,timezone='prepared',temporal=list(),
  other=if('category'%in%keys)list(category=list(columns='State',include_unused=FALSE))else list()),ctx)
recipe <- new_recipe(list(step('category'),step(character()),step('local_date','add')))
for (i in seq_along(recipe$steps)) {
  whole <- preparation_recipe_view(raw,new_recipe(recipe$steps[seq_len(i)]),ctx)
  only <- preparation_recipe_view(raw,recipe,ctx,list(step=paste0('only:',i)))
  cat('\nSTAGE',i,'whole keys',paste(whole$groups$after$spec$keys,collapse=','),
    'only keys',paste(only$groups$after$spec$keys,collapse=','),
    'whole/only groups',whole$groups$after$total,only$groups$after$total,'\n')
  stopifnot(identical(whole$groups$after$spec,only$groups$after$spec),
    identical(whole$groups$after$points$Group,only$groups$after$points$Group))
}
cat('\nOnly-step explicit pooling and relative Add match full-prefix evaluation.\n')

empty <- grouping_evaluate(preparation_grouping_source(raw[FALSE,],ctx),new_grouping_spec(character()))
cat('\nEMPTY groups:',empty$groups,' hierarchy:',as.character(preparation_group_hierarchy_ui(empty)),'\n')
cat('\nENABLED TOOLBAR:\n',as.character(preparation_step_tools_ui(identity,recipe$steps[[1L]],1L,3L)),'\n')

source('/private/tmp/llw-m9-s6-preview-r3-3o8ng9m8/source/dev/grouping-other/fixtures.R')
mixed <- m9_other_fixtures()[[8L]]
mixed_raw <- unserialize(mixed$raw_payload)
mixed_ctx <- preparation_context(mixed,mixed_raw)
mixed_view <- preparation_recipe_view(mixed_raw,preparation_saved_recipe(mixed),mixed_ctx)
cat('\nUNITS source:',mixed_view$source_variable_label,' preview:',mixed_view$preview_variable_label,'\n')
