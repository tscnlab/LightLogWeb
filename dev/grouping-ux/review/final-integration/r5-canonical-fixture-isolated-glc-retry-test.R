test_that("bounded preview workers release for immediate repeated retries", {
    skip_if_not_installed("mirai")
    runtime <- glc_preview_async_test_runtime()
    on.exit(runtime$cleanup(), add = TRUE)
    if (inherits(runtime$startup_error, "llw_error")) {
        skip("mirai daemons are unavailable in this test runtime")
    }
    selection <- glc_preview_test_selection()
    inspection <- glc_preview_test_projection_inspection(selection, cache_dir = runtime$paths$cache)
    request <- new_glc_planning_request(term = "melanopic_edi", variable_scope = "all")
    plan <- glc_preview_test_projection_plan(inspection, request)
    source <- shiny::reactiveVal(selection)
    preview_box <- new.env(parent = emptyenv())
    preview_box$value <- NULL
    apply_box <- new.env(parent = emptyenv())
    apply_box$value <- NULL
    inspection_worker <- local({
        value <- inspection
        function(payload, spec) value
    })
    planning_worker <- local({
        value <- plan
        function(payload, spec) value
    })
    preview_worker <- local({
        box <- preview_box
        function(payload, spec) {
            saveRDS(data.frame(phase = "read", label = "Reading the bounded fixture subset", status = "running", 
                elapsed_seconds = NA_real_, detail = "The injected preview worker started successfully.", 
                stringsAsFactors = FALSE), payload$progress_path, version = 2)
            Sys.sleep(0.25)
            box$value
        }
    })
    apply_worker <- local({
        box <- apply_box
        function(payload, spec) {
            saveRDS(data.frame(phase = "read", label = "Reading every selected fixture input", status = "running", 
                elapsed_seconds = NA_real_, detail = "The injected full-import worker started successfully.", 
                stringsAsFactors = FALSE), payload$progress_path, version = 2)
            Sys.sleep(0.25)
            box$value
        }
    })
    shiny::testServer(glcPreviewServer, args = list(source_selection = source, runtime = runtime, cache_dir = runtime$paths$cache, 
        inspection_worker = inspection_worker, planning_worker = planning_worker, refine_collection = glc_preview_test_refinement, 
        preview_worker = preview_worker, apply_worker = apply_worker, task_start_timeout_seconds = 2), 
        {
            returned <- session$getReturned()
            set_scope_input <- function(id, value) {
                input_id <- glc_scope_input_id(id, returned$scope_input_revision())
                do.call(session$setInputs, stats::setNames(list(value), input_id))
                session$flushReact()
                invisible(input_id)
            }
            session$flushReact()
            session$setInputs(inspect = 1L)
            glc_preview_wait_for(session, function() {
                identical(returned$inspection_status()$state, "complete")
            })
            session$setInputs(term_id = "melanopic_edi")
            session$setInputs(plan = 1L)
            glc_preview_wait_for(session, function() {
                identical(returned$plan_status()$state, "complete")
            })
            session$setInputs(refine = 1L)
            session$flushReact()
            set_scope_input("scope_mode", "custom")
            set_scope_input("scope_custom_variables", "MEDI")
            session$setInputs(scope_apply = 1L)
            session$setInputs(transfer_row_budget = 4L, transfer_problems = "error", continue_preview = 1L)
            session$flushReact()
            review <- returned$transfer_review()
            expect_s3_class(review, "llw_glc_transfer_review")
            source_spec <- glc_inspection_source_spec(returned$inspection(), runtime$paths$cache)
            payload <- new_glc_transfer_task_payload(source_spec, review)
            preview_box$value <- glc_preview_test_preview_worker()(payload, list())
            apply_payload <- new_glc_full_import_task_payload(source_spec, glc_full_import_contract_review(review))
            apply_box$value <- glc_preview_test_full_import_worker()(apply_payload, list())
            htmltools::renderTags(output$transfer_preview_button)
            for (attempt in seq_len(2L)) {
                session$setInputs(transfer_preview = attempt * 10L + 1L, .priority = "event")
                glc_preview_wait_for(session, returned$transfer_active)
                session$setInputs(cancel_transfer = attempt)
                expect_identical(returned$transfer_status()$state, "cancelled")
                expect_false(returned$transfer_active())
                expect_null(returned$transfer_preview())
                session$setInputs(transfer_preview = attempt * 10L + 2L, .priority = "event")
                expect_true(returned$transfer_pending() || returned$transfer_active())
                glc_preview_wait_for(session, function() {
                  identical(returned$transfer_status()$state, "complete")
                })
                expect_s3_class(returned$transfer_preview(), "llw_glc_transfer_preview_result")
                expect_identical(returned$transfer_preview()$transfer_review_fingerprint, review$fingerprint)
            }
            expect_equal(runtime$active_count(), 0L)
            expect_false(returned$transfer_pending())
            expect_false(returned$transfer_active())
            htmltools::renderTags(output$apply_full_import_button)
            for (attempt in seq_len(2L)) {
                session$setInputs(apply_full_import = attempt * 10L + 1L, .priority = "event")
                glc_preview_wait_for(session, returned$apply_active)
                session$setInputs(cancel_apply = attempt)
                expect_identical(returned$apply_status()$state, "cancelled")
                expect_false(returned$apply_active())
                if (attempt == 1L) {
                  expect_null(returned$full_import())
                }
                else {
                  expect_s3_class(returned$full_import(), "llw_glc_full_import_result")
                  retained_html <- htmltools::renderTags(output$full_import_result)$html
                  expect_match(retained_html, "Last successful full import retained", fixed = TRUE)
                }
                session$setInputs(apply_full_import = attempt * 10L + 2L, .priority = "event")
                expect_true(returned$apply_pending() || returned$apply_active())
                glc_preview_wait_for(session, function() {
                  identical(returned$apply_status()$state, "complete")
                })
                expect_s3_class(returned$full_import(), "llw_glc_full_import_result")
                expect_identical(returned$full_import()$transfer_review_fingerprint, glc_full_import_contract_review(review)$fingerprint)
                expect_false(returned$full_import()$assurance$preview_result_used)
            }
            expect_equal(runtime$active_count(), 0L)
            expect_false(returned$apply_pending())
            expect_false(returned$apply_active())
        })
})
