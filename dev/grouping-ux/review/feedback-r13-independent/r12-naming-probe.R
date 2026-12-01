options(width=130)
root <- '/private/tmp/llw-m9-s6-feedback-r12-i8obfyiy/source'
pkgload::load_all(root, export_all=TRUE, quiet=TRUE)
source(file.path(root, 'tests/testthat/helper-milestone-8.R'))
source(file.path(root, 'dev/grouping-ux/column-fixtures.R'))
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
 cat('Updates after switching back with custom cohort:',if (length(mock$userData$name_updates) > n) paste(mock$userData$name_updates[seq.int(n+1L,length(mock$userData$name_updates))],collapse=' | ') else '(none)','\n')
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
