pkgload::load_all('/private/tmp/llw-m9-s5-r6-3iqball1/source',quiet=TRUE)
cat(R.version.string,'\n');for(p in c('LightLogR','dplyr','jsonlite','lubridate'))cat(p,as.character(packageVersion(p)),'\n')
cat('All inputs are declared synthetic.\n');failures<-0L
check<-function(name,expr){cat('\nCASE:',name,'\n');tryCatch({force(expr);cat('PASS\n')},error=function(e){failures<<-failures+1L;cat('FAIL:',conditionMessage(e),'\n')})}
record_for<-function(d){n<-nrow(d);if(!'Id'%in%names(d))d$Id<-rep('P',n);if(!'Datetime'%in%names(d))d$Datetime<-as.POSIXct('2026-01-01',tz='UTC')+seq_len(n)*60;d$MEDI<-seq_len(n);new_dataset_record(d,'Independent categorical probe',new_source_manifest('synthetic',source_timezone='UTC'),analysis_settings=list(primary_variable='MEDI',initial_grouping=new_grouping_spec()))}
spec_for<-function(columns,unused=FALSE,keys='category')new_grouping_spec(keys,other=list(category=list(columns=columns,include_unused=unused)))
same_partition<-function(a,b)identical(outer(a$group_index,a$group_index,`==`),outer(b$group_index,b$group_index,`==`))
check('nonfactor joint contexts and other dates remain observed only',{
 d<-data.frame(Id=c('P','P','Q','Q'),Datetime=as.POSIXct(c('2026-01-01 00:00:00','2026-01-01 00:01:00','2026-01-02 00:00:00','2026-01-02 00:01:00'),tz='UTC'),where=c('home','home','work','work'),flag=c(TRUE,TRUE,FALSE,FALSE),a=factor(c('x','x','y','y'),levels=c('x','y','z')),b=factor(c('u','u','v','v'),levels=c('u','v')))
 src<-grouping_source(record_for(d));sp<-spec_for(c('where','flag','a','b'),TRUE,c('participant','local_date','category'));r<-grouping_evaluate(src,sp)
 print(r$group_keys);print(c(total=r$groups,observed=r$observed_groups,empty=r$empty_groups,rows=r$rows))
 stopifnot(r$groups==12L,r$observed_groups==2L,r$rows==4L,sum(r$sizes)==4L)
 stopifnot(!any(r$group_keys$participant=='P'&r$group_keys$local_date!=as.Date('2026-01-01')),!any(r$group_keys$participant=='Q'&grepl('home',r$group_keys$category,fixed=TRUE)))
 mat<-grouping_materialize(src,sp);stopifnot(identical(as.data.frame(dplyr::ungroup(mat$data)[names(src$data)]),src$data),all(lengths(r$group_rows[r$sizes==0])==0))
})
check('ordinary missing factor values do not gain unobserved combinations with other factors',{
 d<-data.frame(a=factor(c('x',NA),levels=c('x','y')),b=factor(c('u','u'),levels=c('u','v')))
 src<-grouping_source(record_for(d));r<-grouping_evaluate(src,spec_for(c('a','b'),TRUE));print(data.frame(r$group_keys,rows=r$sizes))
 stopifnot(!any(r$sizes==0L&grepl('=(missing)',r$group_keys$category,fixed=TRUE)))
 stopifnot(r$groups==5L,r$rows==2L)
})
check('stored NA factor level does expand while original row count is fixed',{
 d<-data.frame(a=factor(c('x','x'),levels=c('x','y',NA),exclude=NULL),b=factor(c('u','u'),levels=c('u','v')))
 src<-grouping_source(record_for(d));r<-grouping_evaluate(src,spec_for(c('a','b'),TRUE));print(data.frame(r$group_keys,rows=r$sizes))
 stopifnot(r$groups==6L,r$observed_groups==1L,r$empty_groups==5L,sum(r$sizes)==2L,any(r$sizes==0L&grepl('=(missing)',r$group_keys$category,fixed=TRUE)))
})
check('missing-only ordinary factor retains its observed group',{
 d<-data.frame(a=factor(c(NA,NA),levels=character()),flag=c(TRUE,TRUE));src<-grouping_source(record_for(d));r<-grouping_evaluate(src,spec_for(c('a','flag'),TRUE));print(data.frame(r$group_keys,rows=r$sizes));stopifnot(r$groups==1L,r$rows==2L,r$empty_groups==0L)
 src$data<-src$data[FALSE,];r<-grouping_evaluate(src,spec_for(c('a','flag'),TRUE));stopifnot(r$groups==0L,r$rows==0L,r$empty_groups==0L)
})
check('legacy reverse relative removals and mixed v3/v4 operations preserve intended membership',{
 rec<-record_for(data.frame(a=c('x','x','y','y'),b=c(TRUE,FALSE,TRUE,FALSE),c=c('u','v','w','w')));raw<-dataset_prepared_data(rec);ctx<-preparation_context(rec,raw)
 step<-function(action,keys,other=NULL)new_preparation_step('grouping',if(is.null(other))list(action=action,keys=keys)else list(action=action,keys=keys,timezone='prepared',temporal=list(),other=other),ctx)
 a<-step('set','category',list(category=list(variable='a')));b<-step('add','attached_state',list(attached_state=list(columns='b')));new<-step('add','category',list(category=list(columns='c',include_unused=FALSE)))
 for(remove in c('category','attached_state')){
  recipe<-new_recipe(list(a,b,step('remove',remove)));out<-evaluate_preparation(raw,recipe,ctx,details=TRUE);final<-preparation_recipe_grouping(recipe)
  actual<-grouping_evaluate(preparation_grouping_source(out$data,ctx),final);expected<-grouping_evaluate(grouping_source(rec),spec_for(if(remove=='category')'b'else'a'));stopifnot(same_partition(actual,expected))
 }
 recipe<-new_recipe(list(a,b,new,step('remove','category')));out<-evaluate_preparation(raw,recipe,ctx,details=TRUE);actual<-grouping_evaluate(preparation_grouping_source(out$data,ctx),preparation_recipe_grouping(recipe));stopifnot(same_partition(actual,grouping_evaluate(grouping_source(rec),spec_for('b'))))
})
check('plot policy and legacy copy migrate their own settings and serialize',{
 src<-grouping_source(record_for(data.frame(a=factor(c('x','x'),levels=c('x','y')),b=c(TRUE,FALSE))))
 legacy<-new_plot_grouping('custom',c('attached_state','participant','category'),other=list(category=list(variable='a'),attached_state=list(columns=c('b'))))
 main<-spec_for('a',TRUE);state<-new_grouping_state(src,main,legacy)
 stopifnot(identical(state$plot_applied$spec$keys,c('category','participant')),identical(state$plot_applied$spec$other$category$columns,c('a','b')),!state$plot_applied$spec$other$category$include_unused)
 decoded<-grouping_settings_from_json(grouping_settings_json(main,state$plot_applied));stopifnot(identical(decoded$main,main),!decoded$plot$spec$other$category$include_unused)
})
check('preallocation cap rejects large factor product and recovers in observed-only mode',{
 src<-grouping_source(record_for(data.frame(a=factor('x',levels=c('x',paste0('a',1:249))),b=factor('u',levels=c('u',paste0('b',1:200))))))
 err<-tryCatch(grouping_evaluate(src,spec_for(c('a','b'),TRUE)),error=identity);stopifnot(inherits(err,'error'),grepl('50,000',conditionMessage(err),fixed=TRUE));cat(conditionMessage(err),'\n')
 r<-grouping_evaluate(src,spec_for(c('a','b'),FALSE));stopifnot(r$groups==1L,r$rows==1L)
})
check('empty-group metadata survives Coverage without adding missing samples',{
 rec<-record_for(data.frame(a=factor(c('x','x','y','y'),levels=c('x','y','z')),b=factor(c('u','u','v','v'),levels=c('u','v'))));raw<-dataset_prepared_data(rec);original<-rec$raw_payload;ctx<-preparation_context(rec,raw);sp<-spec_for(c('a','b'),TRUE)
 group<-new_preparation_step('grouping',list(action='set',keys=sp$keys,timezone=sp$timezone,temporal=sp$temporal,other=sp$other),ctx)
 cov<-new_preparation_step('coverage',list(variable='MEDI',minimum=50,basis='observed_group'),ctx)
 result<-preparation_task_worker(list(action='preview',record=rec,recipe=new_recipe(list(group,cov)),budget=1024^3));data<-dataset_prepared_data(result$candidate)
 r<-grouping_evaluate(grouping_source(result$candidate),result$comparison$grouping)
 print(c(rows=nrow(data),observed=r$observed_groups,empty=r$empty_groups));stopifnot(nrow(data)==4L,identical(data$MEDI,raw$MEDI),identical(result$candidate$raw_payload,original),r$empty_groups==4L)
})
cat('\nFAILED CASES:',failures,'\n')
