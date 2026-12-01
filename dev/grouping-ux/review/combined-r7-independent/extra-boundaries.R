setwd('/private/tmp/llw-m9-s6-combined-r7-vbiif82a/source')
pkgload::load_all('.',quiet=TRUE)
source('dev/grouping-ux/column-fixtures.R')
cat('BUILD m9-s6-combined-r7-7650abe0e367\n',R.version.string,'\n')
run <- function(name,expr) {cat('\nCASE',name,'\n');tryCatch(force(expr),error=function(e)cat('ERROR:',conditionMessage(e),'\n'))}
r <- m9_column_fixture(); raw <- unserialize(r$raw_payload);ctx <- preparation_context(r,raw)
run('Source versus effective metadata',{
 mc <- metadata_overlay_context(r)
 target <- which(mc$catalog$field == 'sex' & grepl('participants\\[1\\]',mc$catalog$source_path))
 stopifnot(length(target)==1L)
 id <- mc$catalog$target_id[[target]]
 changed <- apply_metadata_overlay(r,mc,metadata_overlay_preview(r,mc,id,'intersex',scope='single'))
 cc <- preparation_context(changed,raw)
 field <- names(Filter(function(x)x$field=='participant_sex',cc$metadata_columns$fields))[[1L]]
 effective <- new_preparation_step('add_metadata',list(field=field,layer='effective',output='sex'),cc)
 original <- effective;original$parameters$arguments$layer<-'source'
 a <- evaluate_preparation(raw,new_recipe(list(effective)),cc)
 b <- evaluate_preparation(raw,new_recipe(list(original)),cc)
 print(unique(a[c('Id','sex')]));print(unique(b[c('Id','sex')]))
 stopifnot(all(a$sex[a$Id=='P1']=='intersex'),all(b$sex[b$Id=='P1']=='female'),identical(changed$metadata_bundle$sources,r$metadata_bundle$sources))
 cat('PASS effective/source divergence and immutable source metadata\n')
})
run('Metadata empty unmatched and internal-looking name',{
 field<-names(Filter(function(x)x$field=='cohort',ctx$metadata_columns$fields))[[1L]]
 args<-list(field=field,layer='effective',output='.identity')
 out<-preparation_add_metadata(raw,args,ctx)$data
 empty<-preparation_add_metadata(raw[FALSE,],args,ctx)$data
 unmatched<-raw;unmatched$Id<-'unknown';unmatched$file_group_id<-'unknown'
 no<-preparation_add_metadata(unmatched,args,ctx)$data
 stopifnot(identical(out$.identity,rep(c('Morning','Evening'),each=48)),nrow(empty)==0L,is.character(empty$.identity),all(is.na(no$.identity)),nrow(no)==nrow(raw))
 cat('PASS typed empty, wholly unmatched and collision-safe output\n')
})
run('Raw grouping protection released after semantic Set',{
 graw<-dplyr::group_by(raw,state)
 gr<-new_dataset_record(graw,'Legacy',new_source_manifest('synthetic'),analysis_settings=list(primary_variable='MEDI'))
 gc<-preparation_context(gr,graw)
 set<-new_preparation_step('grouping',list(action='set',keys='participant'),gc)
 drop<-new_preparation_step('select_variables',list(mode='drop',columns='state'),gc)
 out<-evaluate_preparation(graw,new_recipe(list(set,drop)),gc)
 stopifnot(!'state'%in%names(out));cat('PASS prior state grouping column can be removed\n')
})
run('Midnight transition strip draws valid Local hour observations',{
 source('dev/grouping-temporal/fixtures.R')
 mr<-m9_temporal_fixtures()[[5L]]
 mraw<-unserialize(mr$raw_payload);mc<-preparation_context(mr,mraw);recipe<-preparation_saved_recipe(mr)
 for(day in c('2018-11-03','2018-11-04')) {
  view<-preparation_recipe_view(mraw,recipe,mc,list(id=as.character(mraw$Id[[1L]]),day=day))
  strip<-preparation_group_strip(view)
  ggplot2::ggplotGrob(strip$plot)
  cat('PASS strip drawn on',day,'with',nrow(view$groups$after$points),'observations\n')
 }
})
