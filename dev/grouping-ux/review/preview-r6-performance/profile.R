args <- commandArgs(TRUE)
root <- args[[1L]]; label <- args[[2L]]; out <- '/private/tmp/llw-m9-s6-r6-performance-review'
setwd(root)
pkgload::load_all(root, quiet=TRUE)
cat('BUILD', label, '\nSOURCE',root,'\n',R.version.string,'\n')
for (p in c('shiny','ggplot2','dplyr','lubridate','LightLogR','jsonlite')) cat(p,as.character(packageVersion(p)),'\n')
input <- file.path(out,'input.rds')
if (!file.exists(input)) {
 source('dev/grouping-temporal/fixtures.R')
 record <- m9_temporal_fixtures()[[1L]]
 saveRDS(record,input)
} else record <- readRDS(input)
raw <- unserialize(record$raw_payload)
recipe <- preparation_saved_recipe(record)
ctx <- preparation_context(record,raw)
ids <- unique(as.character(raw$Id))
selections <- lapply(ids,function(id) {
 ds <- unique(format(raw$Datetime[as.character(raw$Id)==id],'%Y-%m-%d',tz=ctx$timezone))
 list(id=id,day=ds[[min(2L,length(ds))]],step='all')
})
cat('ROWS',nrow(raw),'IDS',length(ids),'RECIPE_STEPS',length(recipe$steps),'\n')
print(selections)
payload <- list(action='view',record=record,budget=1024^3,recipe=recipe,view=selections[[1L]],focus_variable='MEDI')
bench <- function(name,fun,n=5L) {
 invisible(fun())
 elapsed <- replicate(n,{gc();unname(system.time(invisible(fun()))[['elapsed']])})
 ans <- data.frame(build=label,case=name,median=median(elapsed),minimum=min(elapsed),maximum=max(elapsed),runs=n)
 cat('\nTIMING',name, '\n');print(ans,row.names=FALSE); print(elapsed)
 result[[length(result)+1L]] <<- ans
 invisible(elapsed)
}
result <- list()
bench('worker_view_full',function() preparation_task_worker(payload))
bench('record_validate',function() validate_dataset_record(record))
bench('context_construct',function() preparation_context(record,raw))
bench('recipe_evaluate',function() evaluate_preparation(raw,recipe,ctx,details=TRUE))
evaluated <- evaluate_preparation(raw,recipe,ctx,details=TRUE)
bench('recipe_view_recompute',function() preparation_recipe_view(raw,recipe,ctx,selections[[1L]]))
bench('recipe_view_evaluated_argument',function() preparation_recipe_view(raw,recipe,ctx,selections[[1L]],evaluated=evaluated))
view <- preparation_recipe_view(raw,recipe,ctx,selections[[1L]],evaluated=evaluated)
bench('base_day_slice',function() preparation_day_view(raw,evaluated$removed_at,ctx,selections[[1L]],prepared=evaluated$data,source_rows=evaluated$source_rows))
if (exists('preparation_group_stage')) {
 before <- preparation_group_stage(raw,ctx$initial_grouping,ctx)
 after <- preparation_group_stage(evaluated$data,evaluated$grouping,ctx)
 cat('GROUPS before/after',before$total,after$total,'\n')
 bench('group_stage_before_full',function() preparation_group_stage(raw,ctx$initial_grouping,ctx))
 bench('group_stage_after_full',function() preparation_group_stage(evaluated$data,evaluated$grouping,ctx))
 bench('group_signature_full',function() grouping_hash(list(before$spec,after$spec,before$points,after$points)))
 bench('cached_stage_day_slice_pair',function() list(preparation_group_day(before,selections[[1L]]$id,selections[[1L]]$day,ctx$timezone),preparation_group_day(after,selections[[1L]]$id,selections[[1L]]$day,ctx$timezone)))
 for (s in selections) {
  actual <- preparation_recipe_view(raw,recipe,ctx,s,evaluated=evaluated)
  b <- preparation_group_day(before,s$id,s$day,ctx$timezone)
  a <- preparation_group_day(after,s$id,s$day,ctx$timezone)
  stopifnot(identical(actual$groups$before,b),identical(actual$groups$after,a))
 }
 cat('PASS cached full-stage membership slices equal existing path on each participant selection\n')
 plot <- preparation_preview_plot(preparation_group_plot_view(view,TRUE),ctx)
 strip <- preparation_group_strip(view)$plot
 bench('measurement_plot_build_groups_on',function() ggplot2::ggplotGrob(plot))
 bench('membership_strip_build',function() ggplot2::ggplotGrob(strip))
 if (capabilities('cairo')) {
  draw <- function(p,suffix,h) {
   grDevices::png(file.path(out,paste0(label,'-',suffix,'.png')),width=900,height=h,res=96,type='cairo')
   on.exit(grDevices::dev.off()); print(p)
  }
  bench('measurement_plot_png_groups_on',function() draw(plot,'measurement',400))
  bench('membership_strip_png',function() draw(strip,'strip',175))
 }
} else {
 plot <- preparation_preview_plot(view,ctx)
 bench('measurement_plot_build_legacy',function() ggplot2::ggplotGrob(plot))
}
Rprof(file.path(out,paste0(label,'-Rprof.out')),interval=.005)
for (i in seq_len(5L)) {p <- payload;p$view <- selections[[(i-1L)%%length(selections)+1L]];invisible(preparation_task_worker(p))}
Rprof(NULL)
prof <- summaryRprof(file.path(out,paste0(label,'-Rprof.out')))
cat('\nPROFILE by total\n');print(head(prof$by.total,30));cat('\nPROFILE by self\n');print(head(prof$by.self,30))
utils::write.csv(do.call(rbind,result),file.path(out,paste0(label,'-timings.csv')),row.names=FALSE)
saveRDS(list(timings=do.call(rbind,result),profile=prof,selections=selections),file.path(out,paste0(label,'-results.rds')))
