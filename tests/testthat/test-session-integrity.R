# Repeated people, file identities and disabled steps exercise binding rules.
session_recipe_record <- function() {
  r <- m8_record()
  r$factual_metadata$variables <- list(MEDI = list(label="Melanopic EDI", unit="lx"))
  ctx <- m8_context(r)
  a <- new_preparation_step("calibrate", list(variable="MEDI", multiplier=.8,
    output="MEDI_scaled", offset=0, reference=""), ctx)
  b <- new_preparation_step("grouping", list(action="set", keys="participant"), ctx)
  c <- new_preparation_step("calibrate", list(variable="MEDI", multiplier=2,
    output="unused", offset=0, reference=""), ctx, enabled=FALSE)
  m8_preview(r, new_recipe(list(a,b,c)))$candidate
}

test_that("a saved recipe never labels a pending inspection as empty", {
  record <- shiny::reactiveVal(duplicate_dataset_record(session_recipe_record(), "Opening copy"))
  tab_active <- shiny::reactiveVal(FALSE)
  runtime <- new_session_runtime(resolve_runtime_profile("local", workers = 0L), start_workers = FALSE)
  on.exit(runtime$cleanup(), add = TRUE)
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(record()),
    runtime = runtime, on_commit = m8_commit(record), active = shiny::reactive(tab_active()), flow = TRUE), {
    session$flushReact()
    expect_null(context())
    expect_identical(output$flow_has_observations, "unknown")
    expect_match(output$recipe_list$html, "saved step")
    expect_false(grepl("containing observations", output$recipe_list$html, fixed = TRUE))
    tab_active(TRUE)
    m8_wait(session, function() !is.null(context()))
    expect_identical(output$flow_has_observations, "yes")
  })
})

test_that("a duplicate rebinds its owned recipe and overlay without inheriting history", {
  original <- session_recipe_record()
  ctx <- metadata_overlay_context(original)
  patch <- metadata_overlay_focus_preview(original,ctx,"MEDI_scaled","Checked channel","lx")
  original <- apply_metadata_overlay(original,ctx,patch)
  guard <- serialize(original,NULL)
  copy <- duplicate_dataset_record(original,"Independent")
  expect_false(identical(copy$id,original$id))
  expect_identical(copy$raw_payload,original$raw_payload)
  expect_identical(copy$prepared_payload,original$prepared_payload)
  expect_identical(copy$metadata_bundle$sources,original$metadata_bundle$sources)
  expect_identical(metadata_resolve_variable(copy,"MEDI_scaled")$label,"Checked channel")
  expect_identical(grouping_applied_spec(copy),grouping_applied_spec(original))
  expect_identical(copy$analysis_settings$preparation_schema$recipe,recipe_fingerprint(copy$recipe))
  expect_length(copy$history,0L)
  expect_null(copy$draft)
  expect_true(all(vapply(copy$recipe$steps,function(x) identical(x$parameters$dataset_id,copy$id),logical(1))))
  expect_identical(preparation_task_worker(list(action="inspect",record=copy,budget=1024^3))$action,"inspect")
  recipe <- copy$recipe
  recipe$steps[[1]]$parameters$arguments$multiplier <- .9
  preview <- m8_preview(copy,recipe)
  expect_error(preparation_commit_record(original,preview$candidate,preview$binding))
  applied <- preparation_commit_record(copy,preview$candidate,preview$binding)
  expect_identical(dataset_prepared_data(applied)$MEDI_scaled,dataset_raw_data(copy)$MEDI*.9)
  expect_identical(undo_dataset_record(applied)$prepared_payload,copy$prepared_payload)
  expect_identical(serialize(original,NULL),guard)
  bad <- original
  bad$recipe$steps[[3]]$parameters$dataset_id <- "dataset_foreign"
  expect_error(duplicate_dataset_record(bad,"Broken"))
  expect_error(validate_preparation_recipe(original$recipe,m8_context(copy)))
})

test_that("reset restoration has its own bounds and protects newer settings", {
  original <- session_recipe_record()
  reset <- reset_dataset_record(original)
  expect_true(can_restore_reset(reset))
  expect_false(can_restore_reset(original))
  reset$analysis_settings$daily_coverage_percent <- 91
  restored <- restore_reset(reset)
  expect_equal(restored$analysis_settings$daily_coverage_percent,91)
  expect_identical(restored$recipe,original$recipe)
  expect_identical(restored$prepared_payload,original$prepared_payload)
  expect_gt(restored$revision,reset$revision)
  expect_false(can_restore_reset(restored))
  expect_false(can_restore_reset(rename_dataset_record(reset,"Changed")))
  expect_false(can_restore_reset(preparation_stage_recipe(reset,original$recipe,preparation_binding(reset))))
})

test_that("transformation identity survives label collisions, branching and a copy", {
  r <- session_recipe_record()
  keys <- c("MEDI","MEDI_scaled")
  info <- lapply(keys,function(x) dashboard_variable_metadata(r,x))
  labels <- measurement_labels(r,keys,info)
  expect_equal(length(unique(labels)),2L)
  expect_match(labels[[1]],"MEDI",fixed=TRUE)
  expect_match(labels[[2]],"MEDI_scaled \u00d70.8",fixed=TRUE)
  expect_identical(summary_basis(r)$variables[keys],labels)
  expect_identical(unname(metrics_basis(r)$variables[keys]),paste0(labels," (lx)"))
  expect_identical(measurement_labels(duplicate_dataset_record(r,"Second"),keys,info),labels)
})

test_that("coverage includes internal gaps on eligible days and never certifies unknowns", {
  r <- session_recipe_record()
  days <- data.frame("Focus variable"=rep("MEDI",3),"Focus coverage (%)"=c(96,80,NA),
    "Implicit gap epochs"=c(60L,0L,0L),"Explicit missing focus epochs"=0L,
    "Irregular timestamps"=0L,check.names=FALSE)
  q <- session_coverage(r,"MEDI",days)
  expect_true(q$review)
  expect_match(q$label,"2/3")
  expect_match(q$detail,"1 could not be assessed")
  r$analysis_settings$daily_coverage_percent <- 81
  expect_match(session_coverage(r,"MEDI",days)$label,"1/3")
  expect_match(session_coverage(r,"LIGHT",days)$label,"Not checked")
  days[["Focus coverage (%)"]] <- NA_real_
  expect_match(session_coverage(r,"MEDI",days)$label,"Not checked")
  r$provenance$append_merge <- list(source_records=list("a","b"))
  expect_match(session_coverage(r,"MEDI",days)$label,"Check sources")
})

test_that("concurrent activities use their own immutable source names and bounded recent entries", {
  record <- session_recipe_record()
  records <- shiny::reactiveVal(stats::setNames(list(record),record$id))
  activity <- new_session_activity(records)
  spec <- new_task_spec("metrics",list(),record$id,record$revision)
  push <- function(key,state) {
    spec$id <- key
    activity$report("Summary",new_task_status("metrics",state,task_id=key),spec)
  }
  push("first","running")
  push("second","queued")
  records(list())
  push("first","finalizing")
  entries <- function() shiny::isolate(activity$entries())
  expect_match(entries()[[1]]$source, record$display_name, fixed=TRUE)
  expect_identical(entries()[[2]]$state,"queued")
  push("first","stale")
  push("second","error")
  expect_false(any(vapply(entries(),function(x)x$active,logical(1))))
  for (i in 1:6) push(paste0("another",i),"cancelled")
  expect_length(entries(),4L)
  expect_false(any(c("payload","result","record") %in% names(entries()[[1]])))
})
