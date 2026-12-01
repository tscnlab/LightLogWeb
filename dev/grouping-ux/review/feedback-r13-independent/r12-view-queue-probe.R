options(width=130)
root <- '/private/tmp/llw-m9-s6-feedback-r12-i8obfyiy/source'
pkgload::load_all(root, export_all=TRUE, quiet=TRUE)
source(file.path(root,'tests/testthat/helper-milestone-8.R'))
record <- shiny::reactiveVal(m8_record())
runtime <- new_session_runtime(resolve_runtime_profile('hosted',workers=1L))
if(inherits(runtime$startup_error,'llw_error')) stop(runtime$startup_error)
on.exit <- NULL
worker <- function(payload,spec) {
 if(identical(payload$action,'view')) Sys.sleep(0.5)
 LightLogWeb:::preparation_task_worker(payload,spec)
}
environment(worker) <- baseenv()
shiny::testServer(prepare_server,args=list(dataset=shiny::reactive(record()),runtime=runtime,on_commit=m8_commit(record),worker=worker),{
 result <- session$getReturned(); m8_wait(session,function()!is.null(result$context()));m8_set_form(session,result$context())
 session$setInputs(preview=1L)
 m8_wait(session,function()!is.null(result$preview())&&!result$active()&&!result$pending())
 initial <- result$preview()$comparison$view
 original <- list(plot_step=preparation_view_step(initial),plot_id=as.character(initial$id),plot_day=as.character(initial$day))
 do.call(session$setInputs,original)
 m8_wait(session,function()is.null(view_loading()))
 snapshot <- impact_snapshot(); applied <- record()$prepared_payload
 available <- initial$days
 other <- available[available$Day!=original$plot_day,,drop=FALSE][1L,]
 target <- list(plot_step='all',plot_id=as.character(other$Id),plot_day=as.character(other$Day))
 do.call(session$setInputs,target)
 m8_wait(session,function()result$status()$state=='running')
 cat('During first view: visible=',output$preview_visible,' ready=',output$preview_ready,'\n',sep='')
 stopifnot(identical(output$preview_visible,'yes'),identical(output$preview_ready,'no'),identical(snapshot,impact_snapshot()))
 do.call(session$setInputs,original)
 m8_wait(session,function()!result$active()&&!result$pending())
 actual <- result$preview()$comparison$view
 cat('A-B-A settled:',as.character(actual$id),as.character(actual$day),'\n')
 stopifnot(identical(as.character(actual$id),original$plot_id),identical(as.character(actual$day),original$plot_day))
 third <- utils::tail(available[available$Id=='P02',,drop=FALSE],1L)
 final <- list(plot_step='all',plot_id=as.character(third$Id),plot_day=as.character(third$Day))
 do.call(session$setInputs,target);m8_wait(session,function()result$status()$state=='running')
 do.call(session$setInputs,final)
 m8_wait(session,function()!result$active()&&!result$pending())
 actual <- result$preview()$comparison$view
 cat('A-B-C settled:',as.character(actual$id),as.character(actual$day),'\n')
 stopifnot(identical(as.character(actual$id),final$plot_id),identical(as.character(actual$day),final$plot_day),identical(snapshot,impact_snapshot()),identical(record()$prepared_payload,applied))
 do.call(session$setInputs,target);m8_wait(session,function()result$status()$state=='running')
 session$setInputs(step_type='clock',clock_start='21:00:00')
 m8_wait(session,function()!result$active()&&!result$pending())
 cat('Dirty edit after view request: visible=',output$preview_visible,' ready=',output$preview_ready,' preview_null=',is.null(result$preview()),'\n',sep='')
 stopifnot(is.null(result$preview()),identical(output$preview_visible,'no'),identical(output$preview_ready,'no'),identical(record()$prepared_payload,applied))
})
runtime$cleanup()
cat('Independent exact-R12 queued-view state probes passed.\n')
