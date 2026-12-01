pkgload::load_all('/private/tmp/llw-m9-s5-r6-3iqball1/source',quiet=TRUE)
cat(R.version.string,'\n');for(p in c('LightLogR','dplyr','jsonlite','lubridate'))cat(p,as.character(packageVersion(p)),'\n')
cat('All inputs are declared synthetic.\n');failures<-0L
check<-function(name,expr){cat('\nCASE:',name,'\n');tryCatch({force(expr);cat('PASS\n')},error=function(e){failures<<-failures+1L;cat('FAIL:',conditionMessage(e),'\n')})}
record_for<-function(d){n<-nrow(d);if(!'Id'%in%names(d))d$Id<-rep('P',n);if(!'Datetime'%in%names(d))d$Datetime<-as.POSIXct('2026-01-01',tz='UTC')+seq_len(n)*60;d$MEDI<-seq_len(n);new_dataset_record(d,'Independent categorical probe',new_source_manifest('synthetic',source_timezone='UTC'),analysis_settings=list(primary_variable='MEDI',initial_grouping=new_grouping_spec()))}
spec_for<-function(columns,unused=FALSE,keys='category')new_grouping_spec(keys,other=list(category=list(columns=columns,include_unused=unused)))
same_partition<-function(a,b)identical(outer(a$group_index,a$group_index,`==`),outer(b$group_index,b$group_index,`==`))

check('shared materialization preserves row indices after ordinary-missing trim in both component positions',{
 for (missing_name in c('a','z')) {
  for (selected in list(c('a','z'),c('z','a'))) {
   d<-data.frame(a=factor(c('x','x'),levels=c('x','y')),z=factor(c('u','u'),levels=c('u','v')))
   d[[missing_name]][2]<-NA
   src<-grouping_source(record_for(d));sp<-spec_for(selected,TRUE)
   ev<-grouping_evaluate(src,sp);mat<-grouping_materialize(src,sp);groups<-dplyr::group_data(mat$data)
   stopifnot(ev$groups==5L,ev$observed_groups==2L,ev$empty_groups==3L,
     identical(as.integer(lengths(groups$.rows)),as.integer(ev$sizes)),
     identical(as.integer(unlist(ev$group_rows)),as.integer(unlist(groups$.rows))),
     identical(as.integer(dplyr::group_indices(mat$data)),as.integer(ev$group_index)),
     identical(as.data.frame(dplyr::ungroup(mat$data)[names(src$data)]),src$data))
   cat(missing_name,paste(selected,collapse=','),'groups',ev$groups,'rows',ev$rows,'\n')
  }
 }
})
check('observed double-missing tuple is retained without empty ordinary-missing tuples',{
 d<-data.frame(a=factor(c('x',NA,NA),levels=c('x','y')),b=factor(c('u',NA,'u'),levels=c('u','v')))
 src<-grouping_source(record_for(d));sp<-spec_for(c('a','b'),TRUE);ev<-grouping_evaluate(src,sp)
 print(data.frame(ev$group_keys,rows=ev$sizes))
 stopifnot(ev$groups==6L,ev$rows==3L,ev$observed_groups==3L,
   !any(ev$sizes==0L&grepl('(missing)',ev$group_keys$category,fixed=TRUE)))
 mat<-grouping_materialize(src,sp)
 stopifnot(identical(as.integer(dplyr::group_indices(mat$data)),as.integer(ev$group_index)),
   identical(as.integer(dplyr::group_size(mat$data)),as.integer(ev$sizes)))
})
cat('\nFAILED CASES:',failures,'\n')
if(failures)quit(status=1L)
