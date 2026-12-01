root <- '/private/tmp/llw-m9-s6-combined-r7-vbiif82a/source'
out <- '/private/tmp/llw-m9-s6-combined-r7-review'
setwd(root);pkgload::load_all('.',quiet=TRUE)
cat('BUILD m9-s6-combined-r7-7650abe0e367\nSOURCE',root,'\n',R.version.string,'\n')
for(p in c('shiny','ggplot2','dplyr','lubridate','LightLogR','jsonlite'))cat(p,as.character(packageVersion(p)),'\n')
r<-readRDS('/private/tmp/llw-m9-s6-r6-performance-review/input.rds')
raw<-unserialize(r$raw_payload);ctx<-preparation_context(r,raw);recipe<-preparation_saved_recipe(r)
ids<-unique(as.character(raw$Id))
selections<-lapply(ids,function(id){ds<-unique(format(raw$Datetime[as.character(raw$Id)==id],'%Y-%m-%d',tz=ctx$timezone));list(id=id,day=ds[[min(2L,length(ds))]],step='all')})
p<-list(action='view',record=r,recipe=recipe,budget=1024^3,focus_variable='MEDI',view=selections[[1L]])
cat('Input rows',nrow(raw),'participants',length(ids),'saved steps',length(recipe$steps),'\n')
first<-preparation_task_worker(p)
stopifnot(!is.null(first$view_cache))
q<-p;q$view_cache<-first$view_cache
times<-list()
bench<-function(label,payload){
 invisible(preparation_task_worker(payload))
 elapsed<-replicate(5L,{gc();unname(system.time(invisible(preparation_task_worker(payload)))[['elapsed']])})
 cat(label,':',paste(elapsed,collapse=', '),'seconds\n')
 times[[label]]<<-data.frame(case=label,median=median(elapsed),minimum=min(elapsed),maximum=max(elapsed),runs=5L)
}
bench('fresh_worker',p);bench('cached_worker',q)
for(s in selections){p$view<-q$view<-s;a<-preparation_task_worker(p);b<-preparation_task_worker(q);stopifnot(identical(a$view,b$view));cat('PASS exact cached/fresh view equality',s$id,s$day,'\n')}
days<-unique(format(raw$Datetime[as.character(raw$Id)==ids[[1L]]],'%Y-%m-%d',tz=ctx$timezone))
p$view<-q$view<-list(id=ids[[1L]],day=tail(days,1L),step='all')
stopifnot(identical(preparation_task_worker(p)$view,preparation_task_worker(q)$view));cat('PASS last-day cached/fresh equality\n')
bytes<-as.numeric(object.size(first$view_cache));cat('Cache bytes',bytes,'MiB',bytes/1024^2,'\n')
summary<-do.call(rbind,times);rownames(summary)<-NULL;print(summary)
cat('Median fresh/cached ratio',summary$median[[1L]]/summary$median[[2L]],'\n')
write.csv(summary,file.path(out,'performance.csv'),row.names=FALSE)
saveRDS(list(timings=summary,cache_bytes=bytes,selections=selections),file.path(out,'performance-results.rds'))
