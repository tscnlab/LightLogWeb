source_root <- '/private/tmp/llw-m9-s5-r7-vt9yljmh/source'
pkgload::load_all(source_root, quiet = TRUE)
source(file.path(source_root, 'tests/testthat/helper-milestone-8.R'))
cat(R.version.string, '\n')
for (p in c('LightLogR', 'dplyr', 'shiny', 'jsonlite')) cat(p, as.character(packageVersion(p)), '\n')
cat('Inputs: declared synthetic records in this script. Frozen source:', source_root, '\n')
failures <- 0L
check <- function(name, expr) {
  cat('\nCASE:', name, '\n')
  tryCatch({ force(expr); cat('PASS\n') }, error = function(e) {
    failures <<- failures + 1L; cat('FAIL:', conditionMessage(e), '\n')
  })
}
raw <- data.frame(Id = c('p','p','p','p','p','q','p','p'),
  Datetime = as.POSIXct('2026-01-01', tz='UTC') + seq_len(8) * 60,
  MEDI = seq_len(8), llw_source_dataset_id = c('a','b','a','a',NA,'a','a','b'),
  file_group_id = c('one','one','two',NA,'one','one','two','two'),
  file.name = 'fallback.csv')
rec <- new_dataset_record(raw, 'Independent legacy Recording',
  new_source_manifest('synthetic', source_timezone='UTC'),
  analysis_settings=list(primary_variable='MEDI', initial_grouping=new_grouping_spec()),
  id='dataset_independentrecording')
src <- grouping_source(rec)
old <- new_grouping_spec(c('source','recording'))
check('fresh choices omit Recording, saved registry and named removal remain', {
  stopifnot(!'recording' %in% names(grouping_key_choices()), 'recording' %in% names(grouping_keys()))
  html <- as.character(preparation_grouping_ui(identity))
  stopifnot(!grepl('value="recording"', html, fixed=TRUE), grepl('value="recording_day"',html,fixed=TRUE))
  saved <- as.character(grouping_chain_ui(identity, old$keys, c(source=2L,recording=7L)))
  stopifnot(grepl('Recording (saved)',saved,fixed=TRUE),grepl('Remove Recording (saved) grouping key',saved,fixed=TRUE))
})
check('saved Recording still qualifies reused identifiers and retains missing components', {
  out <- grouping_evaluate(src, old)
  expected <- c(1L,2L,3L,4L,5L,6L,3L,7L)
  stopifnot(out$groups==7L, out$rows==8L,
    identical(outer(out$group_index,out$group_index,`==`),outer(expected,expected,`==`)),
    grepl('(unknown)',out$group_keys$recording[out$group_index[4]],fixed=TRUE),
    !grepl('fallback.csv',out$group_keys$recording[out$group_index[4]],fixed=TRUE))
  print(data.frame(out$group_keys, rows=out$sizes))
  # Use a constructor so raw/prepared checksums remain valid for the fallback case.
  no_file <- new_dataset_record(raw[setdiff(names(raw),'file_group_id')], 'Absent file-group column',
    new_source_manifest('synthetic',source_timezone='UTC'),id='dataset_independentnofile')
  fallback <- grouping_evaluate(grouping_source(no_file),old)
  stopifnot(all(grepl('fallback.csv',fallback$group_keys$recording,fixed=TRUE)))
})
check('legacy relative replay and JSON preserve the original key rather than converting columns', {
  ctx <- preparation_context(rec,raw)
  step <- function(action,keys) new_preparation_step('grouping',list(action=action,keys=keys),ctx)
  recipe <- new_recipe(list(step('set',c('source','recording')),step('add','local_date'),step('remove','local_date')))
  out <- m8_preview(rec,recipe)
  stopifnot(identical(out$comparison$grouping$keys,old$keys),
    identical(out$candidate$raw_payload,rec$raw_payload),nrow(dataset_prepared_data(out$candidate))==8L)
  decoded <- grouping_settings_from_json(grouping_settings_json(old,new_plot_grouping('custom',old$keys)))
  stopifnot(identical(decoded$main,old),identical(decoded$plot$spec,old),
    identical(preparation_change_grouping(old,list(action='remove',keys='recording'))$keys,'source'))
})
check('legacy custom copy survives main edit, deselection and source rebind', {
  state <- new_grouping_state(src,old)
  state <- grouping_edit_plot(state,src,'custom')
  state <- grouping_apply_plot(state,src)
  state <- grouping_edit_main(state,src,'participant')
  state <- grouping_save_main(state,src)
  state <- grouping_apply_main(state,src)
  state <- grouping_edit_plot(state,src,'custom','source')
  state <- grouping_edit_plot(state,src,'custom',old$keys)
  stopifnot(identical(state$plot_applied$spec,old),identical(state$plot_draft$spec,old),
    identical(state$main_applied$keys,'participant'))
  modified <- rec; modified$id <- 'dataset_returnedrecording'
  changed_source <- grouping_source(modified)
  stopifnot(!identical(changed_source$reference,src$reference))
  state <- grouping_rebind_state(state,changed_source)
  state <- grouping_rebind_state(state,src)
  stopifnot(identical(state$plot_applied$spec,old),identical(state$source_ref,src$reference))
})
check('Prepare loads and saves unchanged legacy step, applies it, and still permits removal', {
  ctx <- m8_context(rec)
  step <- new_preparation_step('grouping',list(action='set',keys=old$keys),ctx)
  initial <- preparation_stage_recipe(rec,new_recipe(list(step)),preparation_binding(rec,rec$recipe))
  record <- shiny::reactiveVal(initial)
  runtime <- new_session_runtime(resolve_runtime_profile('local',workers=0),start_workers=FALSE)
  on.exit(runtime$cleanup(),add=TRUE)
  shiny::testServer(prepare_server,args=list(dataset=shiny::reactive(record()),runtime=runtime,
    on_commit=m8_commit(record),flow=TRUE),{
    result <- session$getReturned()
    m8_wait(session,function() !is.null(result$context()))
    m8_set_form(session,result$context())
    edit_step(step$id)
    values <- loading_form() %||% form_base()
    do.call(session$setInputs,c(values,list(preparation_category='grouping')))
    m8_wait(session,function() is.null(loading_form()))
    stopifnot('recording' %in% group_keys())
    session$setInputs(save_step=1L)
    m8_wait(session,function() !is.null(result$preview()))
    stopifnot(identical(result$recipe()$steps[[1]]$parameters,step$parameters),
      identical(result$preview()$comparison$grouping$keys,old$keys))
    session$setInputs(apply=1L)
    m8_wait(session,function() record()$revision==1L)
    stopifnot(identical(record()$raw_payload,initial$raw_payload))
    session$setInputs(`group_keys-remove_recording`=1L)
    stopifnot(!'recording' %in% group_keys(),'source' %in% group_keys())
    session$setInputs(save_step=2L)
    m8_wait(session,function() !is.null(result$preview()) && identical(result$preview()$comparison$grouping$keys,'source'))
    stopifnot(identical(preparation_recipe_grouping(record()$recipe)$keys,old$keys))
  })
  runtime$cleanup()
})
check('Group module offers saved Recording only when present in the loaded template', {
  record <- shiny::reactiveVal(rec)
  shiny::testServer(grouping_server,args=list(dataset=record,main_grouping=shiny::reactive(old)),{
    session$flushReact()
    session$setInputs(`g1_-plot_mode`='custom')
    controls <- output$display_keys$html
    stopifnot(grepl('value="recording"',controls,fixed=TRUE),grepl('Recording (saved)',controls,fixed=TRUE))
    session$setInputs(`g1_-apply_plot`=1L)
    stopifnot(identical(applied_plot()$spec,old),plot_result()$groups==7L)
  })
  shiny::testServer(grouping_server,args=list(dataset=record),{
    session$flushReact()
    session$setInputs(`g1_-plot_mode`='custom')
    stopifnot(!grepl('value="recording"',output$display_keys$html,fixed=TRUE))
  })
})
cat('\nFAILED CASES:',failures,'\n')
if(failures)quit(status=1L)
