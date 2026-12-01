pkgload::load_all('/private/tmp/llw-m9-s5-r4-ph173q2b/source', quiet = TRUE)
cat(R.version.string, '\n')
for (p in c('LightLogR','dplyr','jsonlite','lubridate')) cat(p, as.character(packageVersion(p)), '\n')
cat('Declared synthetic rows and metadata only.\n')
failures <- 0L
check <- function(name, expr) { cat('\nCASE:', name, '\n'); tryCatch({force(expr);cat('PASS\n')}, error=function(e) {failures <<- failures+1L;cat('FAIL:', conditionMessage(e), '\n')}) }
expect_conflict <- function(expr) { err <- tryCatch({force(expr);NULL},error=identity); stopifnot(inherits(err,'error'),grepl('conflicting or incomplete units',conditionMessage(err),fixed=TRUE));cat(conditionMessage(err),'\n') }
raw <- data.frame(Id='P', Datetime=as.POSIXct('2026-01-01',tz='UTC')+seq_len(4)*60,
 MEDI=c(2,4,8,16), llw_source_dataset_id=c('a','a','b','b'), file_group_id=c('D1:1','D1:1','D2:1','D2:1'))
source_metadata <- function(namespace,dataset,group,unit) new_metadata_source_namespace(namespace,namespace,'synthetic',records=list(dataset_inventory=data.frame(dataset_id=dataset,timezone='UTC'),variable_inventory=data.frame(dataset_id=dataset,file_group_id=group,name='MEDI',unit=unit)))
bundle <- new_metadata_bundle(list(a=source_metadata('a','D1','D1:1','lx'),b=source_metadata('b','D2','D2:1','W/m2')))
rec <- new_dataset_record(raw,'Independent unit probes',new_source_manifest('synthetic',source_timezone='UTC'),metadata_bundle=bundle,analysis_settings=list(primary_variable='MEDI',initial_grouping=new_grouping_spec()))
original <- serialize(rec,NULL);ctx <- preparation_context(rec,raw)
spec <- new_grouping_spec('numeric_bin',other=list(numeric_bin=list(variable='MEDI',cuts=3)))
bins <- new_preparation_step('grouping',list(action='set',keys=spec$keys,timezone=spec$timezone,temporal=spec$temporal,other=spec$other),ctx)
keep_source <- function(id) new_preparation_step('participants',list(identity_columns=ctx$identity_columns,identities=ctx$identities[ctx$identities$llw_source_dataset_id==id,,drop=FALSE]),ctx)
for (id in c('a','b')) check(paste('known source filter resolves',id), {
 rows <- raw[raw$llw_source_dataset_id==id,,drop=FALSE]
 src <- preparation_grouping_source(rows,ctx)
 print(src$grouping_units$MEDI[c('unit','conflict')])
 stopifnot(identical(src$grouping_units$MEDI$unit,if(id=='a') 'lx' else 'W/m2'),!src$grouping_units$MEDI$conflict)
 out <- evaluate_preparation(raw,new_recipe(list(keep_source(id),bins)),ctx,details=TRUE)
 stopifnot(nrow(out$data)==2L)
})
check('moving grouping before the resolving filter rejects conflict',expect_conflict(evaluate_preparation(raw,new_recipe(list(bins,keep_source('a'))),ctx)))
check('unknown source and file preserve conflict',{
 rows<-raw[1,,drop=FALSE];rows$llw_source_dataset_id<-NA_character_;rows$file_group_id<-NA_character_
 expect_conflict(grouping_evaluate(preparation_grouping_source(rows,ctx),spec))
})
check('unmatched source remains a conflict despite a familiar file',{
 rows<-raw[1,,drop=FALSE];rows$llw_source_dataset_id<-'unmatched'
 expect_conflict(grouping_evaluate(preparation_grouping_source(rows,ctx),spec))
})
check('unknown source does not use an unqualified file to exclude other sources',{
 rows<-raw[1,,drop=FALSE];rows$llw_source_dataset_id<-NA_character_
 src<-preparation_grouping_source(rows,ctx); print(src$grouping_units$MEDI[c('unit','conflict')])
 expect_conflict(grouping_evaluate(src,spec))
})
check('known source with two file units resolves at file position',{
 file_data<-raw;file_data$llw_source_dataset_id<-'a';file_data$file_group_id<-c('f1','f1','f2','f2')
 file_bundle<-new_metadata_bundle(list(a=source_metadata('a','D1',c('f1','f2'),c('lx','W/m2'))))
 file_rec<-new_dataset_record(file_data,'File units',new_source_manifest('synthetic'),metadata_bundle=file_bundle)
 file_ctx<-preparation_context(file_rec,file_data)
 expect_conflict(grouping_evaluate(preparation_grouping_source(file_data,file_ctx),spec))
 src<-preparation_grouping_source(file_data[1:2,],file_ctx)
 print(src$grouping_units$MEDI[c('unit','conflict')]);stopifnot(identical(src$grouping_units$MEDI$unit,'lx'),!src$grouping_units$MEDI$conflict)
 stopifnot(nrow(grouping_evaluate(src,spec)$assignments)==2L)
})
check('derived unit resolves at the filtered prefix and final prepared state',{
 transform<-new_preparation_step('transform',list(variable='MEDI',operation='log',parameter=10,invalid='error',reference='',output='log_MEDI'),ctx)
 logspec<-new_grouping_spec('numeric_bin',other=list(numeric_bin=list(variable='log_MEDI',cuts=.5)))
 logbins<-new_preparation_step('grouping',list(action='set',keys=logspec$keys,timezone=logspec$timezone,temporal=logspec$temporal,other=logspec$other),preparation_recipe_context(ctx,new_recipe(list(transform))))
 recipe<-new_recipe(list(keep_source('a'),transform,logbins))
 out<-evaluate_preparation(raw,recipe,ctx,details=TRUE)
 print(out$variables_after[[2]]$log_MEDI$grouping_unit)
 stopifnot(identical(out$variables_after[[2]]$log_MEDI$grouping_unit,list(unit='transformed values; source: lx',conflict=FALSE)))
 result<-preparation_task_worker(list(action='preview',record=rec,recipe=recipe,budget=1024^3))
 units<-grouping_source(result$candidate)$grouping_units$log_MEDI
 print(units[c('unit','conflict')]);stopifnot(identical(units$unit,'transformed values; source: lx'),!units$conflict)
})
check('record and original rows unchanged',stopifnot(identical(serialize(rec,NULL),original)))
check('absent row source permits file qualification only within one proven metadata source',{
 file_data<-raw;file_data$llw_source_dataset_id<-NULL;file_data$file_group_id<-c('f1','f1','f2','f2')
 file_bundle<-new_metadata_bundle(list(a=source_metadata('a','D1',c('f1','f2'),c('lx','W/m2'))))
 file_rec<-new_dataset_record(file_data,'One-source files',new_source_manifest('synthetic'),metadata_bundle=file_bundle)
 file_ctx<-preparation_context(file_rec,file_data)
 src<-preparation_grouping_source(file_data[1:2,],file_ctx)
 print(src$grouping_units$MEDI[c('unit','conflict')]);stopifnot(identical(src$grouping_units$MEDI$unit,'lx'),!src$grouping_units$MEDI$conflict)
 # The same file label cannot establish a source when several sources remain possible.
 unknown_data<-raw[1,,drop=FALSE];unknown_data$llw_source_dataset_id<-NULL
 expect_conflict(grouping_evaluate(preparation_grouping_source(unknown_data,ctx),spec))
})
for (dataset_id in c(NA_character_, '', ' ')) check(paste('missing or blank metadata identity cannot qualify a file:', deparse(dataset_id)), {
 missing_data<-raw[1:2,,drop=FALSE];missing_data$llw_source_dataset_id<-NULL;missing_data$file_group_id<-c('f1','f2')
 missing_bundle<-new_metadata_bundle(list(a=source_metadata('a',dataset_id,c('f1','f2'),c('lx','W/m2'))))
 missing_rec<-new_dataset_record(missing_data,'Unknown metadata source',new_source_manifest('synthetic'),metadata_bundle=missing_bundle)
 missing_ctx<-preparation_context(missing_rec,missing_data)
 stopifnot(is.null(grouping_single_source_id(missing_rec)))
 src<-preparation_grouping_source(missing_data[1,,drop=FALSE],missing_ctx)
 print(src$grouping_units$MEDI[c('unit','conflict')])
 expect_conflict(grouping_evaluate(src,spec))
})
cat('\nFAILED CASES:',failures,'\n')
