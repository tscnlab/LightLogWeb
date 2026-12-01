options(width=130)
root <- '/private/tmp/llw-m9-s6-feedback-r13-pwep7gm1/source'
pkgload::load_all(root,export_all=TRUE,quiet=TRUE)
source(file.path(root,'tests/testthat/helper-milestone-8.R'))
record <- shiny::reactiveVal(m8_record())
runtime <- new_session_runtime(resolve_runtime_profile('local',workers=0),start_workers=FALSE)
mock <- shiny::MockShinySession$new(); mock$userData$updates <- list()
mock$sendInputMessage <- function(inputId,message) {mock$userData$updates <- c(mock$userData$updates,list(list(id=inputId,message=message)))}
shiny::testServer(prepare_server,args=list(dataset=shiny::reactive(record()),runtime=runtime,on_commit=m8_commit(record)),session=mock,{
 result <- session$getReturned();m8_wait(session,function()!is.null(result$context()));m8_set_form(session,result$context())
 session$setInputs(preview=1L);m8_wait(session,function()!is.null(result$preview())&&!result$active())
 initial <- result$preview()$comparison$view
 session$setInputs(plot_id=as.character(initial$id),plot_day=as.character(initial$day),plot_step='all')
 m8_wait(session,function()is.null(view_loading()))
 mock$userData$updates <- list(); publish_view(initial)
 control_ids <- vapply(mock$userData$updates,`[[`,'','id')
 cat('Republishing unchanged view sent plot-control messages:',paste(control_ids[control_ids %in% c('plot_id','plot_day','plot_step')],collapse=', '),'\n')
 stopifnot(!any(control_ids %in% c('plot_id','plot_day','plot_step')))
 normalized <- initial
 normalized$day <- setdiff(initial$days$Day[initial$days$Id==initial$id],as.character(initial$day))[[1L]]
 mock$userData$updates <- list();publish_view(normalized)
 control_ids <- vapply(mock$userData$updates,`[[`,'','id')
 cat('Normalization sends only:',paste(control_ids,collapse=', '),'\n')
 stopifnot(!is.null(view_loading()),'plot_day' %in% control_ids,!('plot_id' %in% control_ids))
 target <- setdiff(unique(initial$days$Id),initial$id)[[1L]]
 session$setInputs(plot_id=target)
 m8_wait(session,function()!result$active()&&!result$pending()&&identical(result$preview()$comparison$view$id,target))
 cat('New participant during pending day acknowledgement settled:',result$preview()$comparison$view$id,'\n')
 stopifnot(identical(result$preview()$comparison$view$id,target),identical(record()$prepared_payload,record()$raw_payload))
})
runtime$cleanup()
cat('Independent R13 acknowledgement checks passed.\n')
