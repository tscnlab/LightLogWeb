setwd('/Users/zauner/Documents/Arbeit/12-TUM/LightLogR/LightLogWeb')
pkgload::load_all('.',quiet=TRUE)
source('dev/grouping-ux/column-fixtures.R')
cat(R.version.string,'\n')
for(f in c('R/preparation-columns.R','R/preparation-columns-ui.R','R/preparation.R','R/preparation-values.R','R/m_prepare.R'))cat(f,digest::digest(file=f,algo='sha256'),'\n')
run <- function(name,code) {cat('\nCASE',name,'\n'); tryCatch(force(code),error=function(e)cat('ERROR:',conditionMessage(e),'\n'))}
r <- m9_column_fixture(); raw <- unserialize(r$raw_payload); ctx <- preparation_context(r,raw)
field <- names(Filter(function(x)x$field=='cohort',ctx$metadata_columns$fields))[[1L]]
run('metadata dot-identity output', {
 st <- new_preparation_step('add_metadata',list(field=field,layer='effective',output='.identity'),ctx)
 out <- evaluate_preparation(raw,new_recipe(list(st)),ctx)
 print(head(out$.identity))
})
run('legacy grouped variable becomes droppable after Set participant',{
 raw2 <- dplyr::group_by(raw,state)
 r2 <- new_dataset_record(raw2,'Legacy state groups',new_source_manifest('synthetic',source_timezone='Europe/Berlin'),analysis_settings=list(primary_variable='MEDI'))
 c2 <- preparation_context(r2,raw2)
 group <- new_preparation_step('grouping',list(action='set',keys='participant',timezone='prepared',temporal=list(),other=list()),c2)
 drop <- new_preparation_step('select_variables',list(mode='drop',columns='state'),c2)
 entering <- preparation_recipe_context(c2,new_recipe(list(group)))
 cat('required after Set participant:');print(preparation_required_variables(entering))
 out <- evaluate_preparation(raw2,new_recipe(list(group,drop)),c2)
 cat('state still present:', 'state'%in%names(out),'group variables:',paste(dplyr::group_vars(out),collapse=','),'\n')
})
run('search includes third observed value',{
 m <- ctx$metadata_columns
 m$fields[[field]]$value <- c('Morning','Evening','ThirdDistinctValue')
 choices <- preparation_metadata_choices(m); label <- names(choices)[choices == field]; print(label)
 cat('contains third:',grepl('ThirdDistinctValue',label,fixed=TRUE),'\n')
})
run('no rows photoperiod only',{
 empty <- raw[FALSE,]
 for(type in c('add_photoperiod')) {
  args <- if(type=='add_metadata')list(field=field,layer='effective',output='cohort')else list(method='metadata',latitude=NA_real_,longitude=NA_real_,solar_depression=6,prefix='')
  st<-new_preparation_step(type,args,ctx)
  out<-evaluate_preparation(empty,new_recipe(list(st)),ctx)
  cat(type,nrow(out),paste(setdiff(names(out),names(raw)),collapse=','),'\n')
 }
})
