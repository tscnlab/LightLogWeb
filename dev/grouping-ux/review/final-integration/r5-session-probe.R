root <- '/private/tmp/llw-m9-final-r5-9m8e6olf/source'
pkgload::load_all(root,export_all=TRUE,quiet=TRUE)
source(file.path(root,'tests/testthat/helper-milestone-8.R'))
cat('Source:',root,'\n',R.version.string,'\n')
r1 <- grouping_example_record(); r2 <- grouping_example_record();r2$display_name<-'Second independent record'
app <- lightlogweb_app(profile='local',workers=0L,initial_records=list(r1,r2),registry_loader=function(...)stop('Offline'))
n <- 0L;check<-function(x,label){stopifnot(isTRUE(x));n<<-n+1L;cat('PASS',label,'\n')}
shiny::testServer(app,{
 session$setInputs(main_nav='group');session$flushReact()
 before<-store$selected_committed_dataset()
 check(grouping$main_result()$groups==8L,'actual production Group default')
 store$commit_plot_grouping(new_plot_grouping('pooled'),grouping_source(before)$binding);session$flushReact()
 check(grouping$plot_result()$groups==1L,'production module sees committed plot')
 check(grouping$main_result()$groups==8L,'main remains unchanged after plot commit')
 store$select_dataset(r2$id);session$flushReact()
 check(identical(grouping$plot()$mode,'participant'),'second dataset has independent plot preference')
 store$select_dataset(r1$id);session$flushReact()
 check(identical(grouping$plot()$mode,'pooled'),'first dataset plot returns')
 check(identical(store$selected_dataset()$raw_payload,r1$raw_payload),'session operations leave source')
})
shiny::testServer(app,{
 session$setInputs(main_nav='group');session$flushReact()
 check(identical(grouping$plot()$mode,'participant'),'fresh actual application session has no plot leak')
 check(is.null(store$selected_dataset()$analysis_settings$plot_grouping),'fresh store has no prior session write')
})
empty <- lightlogweb_app(profile='local',workers=0L,initial_records=list(),registry_loader=function(...)stop('Offline'))
shiny::testServer(empty,{
 session$setInputs(main_nav='group');session$flushReact()
 check(identical(output[['grouping-available']],'no'),'no-dataset route reports unavailable')
 check(is.null(grouping$state()),'no-dataset Group does not manufacture state')
})
cat('Session checks passed:',n,'\n')
