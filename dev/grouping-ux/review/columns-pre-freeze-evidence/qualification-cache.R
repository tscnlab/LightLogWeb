setwd('/Users/zauner/Documents/Arbeit/12-TUM/LightLogR/LightLogWeb');pkgload::load_all('.',quiet=TRUE)
source('dev/grouping-ux/column-fixtures.R')
cat(R.version.string,'\n');for(f in c('R/preparation-columns.R','R/preparation-columns-ui.R','R/preparation.R','R/preparation-values.R','R/m_prepare.R'))cat(f,digest::digest(file=f,algo='sha256'),'\n')
r<-m9_column_fixture();raw<-unserialize(r$raw_payload);ctx<-preparation_context(r,raw)
trycase<-function(name,expr){cat('\nCASE',name,'\n');tryCatch(force(expr),error=function(e)cat('ERROR:',conditionMessage(e),'\n'))}
trycase('nested sources with ambiguous retained inner identity',{
 records<-r$metadata_bundle$sources$study$records
 s1<-new_metadata_source_namespace('inner1','Inner one','synthetic',records=records)
 records$core_metadata$participants$cohort<-c('Other morning','Other evening')
 s2<-new_metadata_source_namespace('inner2','Inner two','synthetic',records=records)
 outer<-new_metadata_source_namespace('outer','Outer combined','synthetic',records=list(metadata_bundle=new_metadata_bundle(list(inner1=s1,inner2=s2))))
 nestedraw<-raw[c(1,2),];nestedraw$llw_source_dataset_id<-'outer'
 nr<-new_dataset_record(nestedraw,'Nested sources',new_source_manifest('synthetic',source_timezone='Europe/Berlin'),metadata_bundle=new_metadata_bundle(list(outer=outer)),analysis_settings=list(primary_variable='MEDI'))
 nc<-preparation_context(nr,nestedraw)
 fs<-Filter(function(x)x$field=='cohort',nc$metadata_columns$fields)
 for(f in fs)cat(f$source,'scope',f$scope,'value',paste(f$value,collapse=','),'ambiguous',paste(f$ambiguous,collapse=','),'\n')
 field<-names(fs)[[1L]]
 st<-new_preparation_step('add_metadata',list(field=field,layer='effective',output='cohort'),nc)
 out<-evaluate_preparation(nestedraw,new_recipe(list(st)),nc)
 cat('Attached:',paste(out$cohort,collapse=','),'\n')
})
trycase('explicit missing source does not match',{
 rr<-raw;rr$llw_source_dataset_id<-rep(c('study',NA_character_),each=48)
 nr<-new_dataset_record(rr,'Unknown source',new_source_manifest('synthetic',source_timezone='Europe/Berlin'),metadata_bundle=r$metadata_bundle,analysis_settings=list(primary_variable='MEDI'))
 nc<-preparation_context(nr,rr)
 fs<-Filter(function(x)x$field=='cohort',nc$metadata_columns$fields)
 print(fs[[1L]]$value)
 stopifnot(is.na(fs[[1L]]$value[[2L]]))
})
trycase('cache invalidation and Only-step reuse',{
 st<-new_preparation_step('grouping',list(action='set',keys='category',timezone='prepared',temporal=list(),other=list(category=list(columns='state',include_unused=FALSE))),ctx)
 recipe<-new_recipe(list(st))
 p<-list(action='view',record=r,recipe=recipe,view=list(step='all',id='P1'),budget=1024^3,focus_variable='MEDI')
 first<-preparation_task_worker(p)
 for(mode in c('participant','focus','comparison','recipe','metadata')){
  q<-p;q$view_cache<-first$view_cache
  if(mode=='participant')q$view$id<-'P2'
  if(mode=='focus')q$focus_variable<-'temperature'
  if(mode=='comparison')q$view$step<-'only:1'
  if(mode=='recipe')q$recipe$steps[[1L]]$parameters$arguments$keys<-character()
  if(mode=='metadata')q$record$factual_metadata$site<-'Changed'
  hit<-identical(preparation_view_cache_key(q$record,q$recipe,q$focus_variable,q$view$step),first$view_cache$key)
  cached<-preparation_task_worker(q);q$view_cache<-NULL;fresh<-preparation_task_worker(q)
  stopifnot(identical(cached$view,fresh$view));cat(mode,'cache hit=',hit,'equal=TRUE\n')
 }
})
