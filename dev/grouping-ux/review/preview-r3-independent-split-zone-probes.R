pkgload::load_all('/private/tmp/llw-m9-s6-preview-r3-3o8ng9m8/source',quiet=TRUE)
cat(R.version.string,'\n')
for(p in c('ggplot2','dplyr','lubridate'))cat(p,as.character(packageVersion(p)),'\n')
raw <- data.frame(Id='A',Datetime=as.POSIXct('2026-01-05',tz='UTC')+0:23*3600,
  MEDI=1:24,file_group_id='one')
r <- new_dataset_record(raw,'Timezone alignment audit',new_source_manifest('synthetic',source_timezone='UTC'),
  analysis_settings=list(primary_variable='MEDI',initial_grouping=new_grouping_spec()))
ctx <- preparation_context(r,raw)
step <- new_preparation_step('timezone',list(timezone='America/New_York',method='with',ambiguous='error'),ctx)
view <- preparation_recipe_view(raw,new_recipe(list(step)),ctx,list(id='A',day='2026-01-05'))
view <- preparation_group_plot_view(view,TRUE)
split <- preparation_split_view(view,'source')
strip_rows <- view$groups$before$points$Row
chart_rows <- split$plot$Source_row
cat('Strip timezone:',view$groups$timezone,'; source chart timezone:',split$timezone,'\n')
cat('Before-strip rows:',length(strip_rows),'; source chart rows:',length(chart_rows),'\n')
cat('Source row IDs missing from Before strip:',paste(setdiff(chart_rows,strip_rows),collapse=', '),'\n')
cat('Before strip UTC extent:',paste(format(range(view$groups$before$points$Datetime),tz='UTC'),collapse=' to '),'\n')
cat('Source chart UTC extent:',paste(format(range(split$plot$Datetime),tz='UTC'),collapse=' to '),'\n')
cat('Row sets equal:',setequal(strip_rows,chart_rows),'\n')
