options(width=130)
root <- '/private/tmp/llw-m9-s6-feedback-r10-cjdbm050/source'
pkgload::load_all(root, export_all=TRUE, quiet=TRUE)
source(file.path(root, 'tests/testthat/helper-milestone-8.R'))
source(file.path(root, 'dev/grouping-ux/column-fixtures.R'))
cat('Runtime:', R.version.string, '\n')
for (p in c('shiny','dplyr','LightLogR','jsonlite')) cat(p, as.character(packageVersion(p)), '\n')

r <- m9_column_fixture(); raw <- unserialize(r$raw_payload); ctx <- m8_context(r)
field <- Filter(function(x) x$field == 'cohort', ctx$metadata_columns$fields)[[1L]]
steps <- list(new_preparation_step('select_variables', list(mode='necessary', columns=character()),ctx),
 new_preparation_step('add_photoperiod',list(method='metadata',latitude=NA_real_,longitude=NA_real_,solar_depression=6,prefix=''),ctx),
 new_preparation_step('add_metadata',list(field=field$id,layer='effective',output='cohort'),ctx))
p <- m8_preview(r,new_recipe(steps))
cat('\nVisible whole-recipe columns:\n'); print(p$comparison$column_changes)
print(p$comparison$steps[c('variables_before','variables_after','variables_added','variables_removed','before','after')])
stopifnot(identical(p$candidate$raw_payload,r$raw_payload), identical(p$candidate$metadata_bundle,r$metadata_bundle),
 all(p$comparison$steps$before == p$comparison$steps$after),
 all(c('Datetime','dawn','dusk') %in% c(p$comparison$column_changes$retained,p$comparison$column_changes$added)))

raw$.llw_group_user_note <- 'user data'
r2 <- new_dataset_record(raw, 'explicit user column', new_source_manifest('synthetic',source_timezone='Europe/Berlin'),
 metadata_bundle=r$metadata_bundle, analysis_settings=list(primary_variable='MEDI',initial_grouping=new_grouping_spec(c('participant','local_date'))))
p2 <- m8_preview(r2,new_recipe())
cat('\nNo-op grouping retains explicit user prefix column:', '.llw_group_user_note' %in% p2$comparison$column_changes$retained, '\n')
stopifnot('.llw_group_user_note' %in% p2$comparison$column_changes$retained,
 setequal(p2$comparison$column_changes$retained,names(raw)), length(p2$comparison$column_changes$added)==0L)

m7 <- metadata_explorer_fixture_records(file.path(root,'tests/testthat/fixtures/milestone-7'),FALSE)[[2L]]
m7raw <- unserialize(m7$raw_payload); m7ctx <- m8_context(m7)
sex <- Filter(function(x)x$field=='participant_sex',m7ctx$metadata_columns$fields)[[1L]]
m7out <- evaluate_preparation(m7raw,new_recipe(list(new_preparation_step('add_metadata',list(field=sex$id,layer='effective',output=sex$field),m7ctx))),m7ctx)
cat('\nStored IZTECH rows:',nrow(m7raw),'finite MEDI:',sum(is.finite(m7raw$MEDI)),'metadata fields:',length(m7ctx$metadata_columns$fields),'\n')
stopifnot(identical(m7out$Datetime,m7raw$Datetime),nrow(m7out)==nrow(m7raw), identical(m7out$participant_sex,sex$value[preparation_metadata_positions(m7raw,m7ctx$metadata_columns)]))

record <- shiny::reactiveVal(m9_column_fixture())
runtime <- new_session_runtime(resolve_runtime_profile('local',workers=0),start_workers=FALSE)
mock <- shiny::MockShinySession$new(); mock$userData$name_updates <- character()
mock$sendInputMessage <- function(inputId,message) { if(endsWith(inputId,'metadata_output')&&!is.null(message$value)) mock$userData$name_updates <- c(mock$userData$name_updates,message$value) }
shiny::testServer(prepare_server,args=list(dataset=shiny::reactive(record()),runtime=runtime,on_commit=m8_commit(record)),session=mock,{
 result <- session$getReturned(); m8_wait(session,function()!is.null(result$context()));m8_set_form(session,result$context())
 fields <- result$context()$metadata_columns$fields
 a <- Filter(function(x)x$field=='participant_sex',fields)[[1L]]
 b <- Filter(function(x)x$field=='cohort',fields)[[1L]]
 session$setInputs(preparation_category='values',value_type='add_metadata',metadata_field=a$id)
 session$setInputs(metadata_output=a$field)
 session$setInputs(metadata_output='cohort')
 n <- length(mock$userData$name_updates)
 session$setInputs(metadata_field=b$id)
 cat('\nCustom name equal to next field remains at first switch:',length(mock$userData$name_updates)==n,'\n')
 session$setInputs(metadata_field=a$id)
 cat('Updates after switching back with custom cohort:',paste(mock$userData$name_updates[(n+1L):length(mock$userData$name_updates)],collapse=' | '),'\n')
 cat('Custom name was overwritten:',length(mock$userData$name_updates)>n,'\n')
 # Saved raw-name edit is a separate ownership boundary.
 values <- form(); values$metadata_field <- a$id; values$metadata_output <- a$field
 set_form(values,'saved-step'); do.call(session$setInputs,values)
 m8_wait(session,function()is.null(loading_form()))
 n <- length(mock$userData$name_updates)
 session$setInputs(metadata_field=b$id)
 cat('Saved raw name overwritten after deliberate field change:',length(mock$userData$name_updates)>n,'\n')
})
runtime$cleanup()
cat('\nCompleted independent read-only probes.\n')
