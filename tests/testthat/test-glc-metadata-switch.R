test_that("a metadata-only revision replaces a complete GLC import safely", {
  mixed <- llw_glc_fixture()
  empty <- llw_glc_fixture(case = "empty")
  select_revision <- function(fixture) {
    glc_registry_select_repository(
      glcdp_registry_load(fixture$registry), fixture$repository, fixture$registry
    )
  }
  chosen <- shiny::reactiveVal(select_revision(mixed))
  runtime <- new_session_runtime(
    resolve_runtime_profile(
      "hosted", workers = 0L, is_interactive = FALSE, available_cores = 2L
    ),
    session = NULL
  )
  on.exit(runtime$cleanup(), add = TRUE)
  calls <- new.env(parent = emptyenv())
  calls$actions <- character()
  calls$projections <- 0L
  counted_worker <- function(name, run) {
    force(name)
    force(run)
    function(payload, spec) {
      calls$actions <- c(calls$actions, name)
      run(payload, api = mixed$api)
    }
  }
  shiny::testServer(
    glcPreviewServer,
    args = list(
      source_selection = chosen,
      runtime = runtime,
      cache_dir = runtime$paths$cache,
      auto_inspect = shiny::reactive(TRUE),
      inspection_worker = function(payload, spec) {
        request <- payload$request
        api <- if (request$resolved_revision == empty$revision) {
          empty$api
        } else mixed$api
        value <- glcdp_inspect_source(request, payload$progress_path, api)
        progress <- read_glc_task_progress(payload$progress_path)
        expect_identical(progress$phase, names(glc_inspection_phases()))
        value
      },
      planning_worker = counted_worker("plan", glcdp_plan_source),
      collection_read_columns = function(plan, variables, file_group = NULL) {
        calls$projections <- calls$projections + 1L
        glcdp::glc_collection_read_columns(plan, variables, file_group)
      },
      preview_worker = counted_worker("preview", glcdp_transfer_preview_execute),
      apply_worker = counted_worker("apply", glcdp_full_import_execute),
      enable_library_integration = TRUE
    ),
    {
      result <- session$getReturned()
      check_ready <- function() {
        ready <- htmltools::renderTags(output$inspection_progress)$html
        expect_match(ready, "All 8 phases completed successfully", fixed = TRUE)
        expect_false(grepl("progressbar|list-group-numbered", ready))
      }
      flush_m1_promises(session)
      check_ready()
      expect_identical(
        result$inspection()$source$resolved_revision, mixed$revision
      )
      inventory <- htmltools::renderTags(output$inventory_view)$html
      expect_match(inventory, "Datasets without recordings", fixed = TRUE)
      expect_match(inventory, "Search package metadata", fixed = TRUE)
      expect_match(inventory, "package_metadata", fixed = TRUE)
      index <- result$inspection()$metadata_snapshot$bundle$index
      expect_gt(metadata_index_query_groups(index, "DS2")$total, 0L)
      expect_false(is.null(output$continue_discovery_button))
      session$setInputs(continue_discovery = 1L)
      session$setInputs(modality_id = "light", term_id = "photopic illuminance")
      session$setInputs(continue_structure = 1L)
      flush_m1_promises(session)
      expect_identical(result$filtered_file_group_ids(), "DS1:1")
      expect_identical(result$selected_term(), "photopic illuminance")
      expect_identical(result$selected_modality(), "light")
      session$setInputs(continue_variables = 1L)
      expect_identical(calls$projections, 0L)
      session$setInputs(scope_apply = 1L)
      reviewed <- result$scope_review()
      expect_identical(calls$projections, 1L)
      session$setInputs(continue_preview = 1L)
      expect_identical(result$scope_review(), reviewed)
      expect_identical(calls$projections, 1L)
      session$setInputs(transfer_row_budget = 1L, transfer_problems = "error")
      session$setInputs(transfer_preview = 1L)
      flush_m1_promises(session)
      expect_identical(result$transfer_preview()$actual$row_count, 1L)
      session$setInputs(apply_full_import = 1L)
      flush_m1_promises(session)
      expect_identical(result$full_import()$actual$row_count, 3L)
      session$setInputs(add_to_library = 1L)
      expect_false(is.null(result$library_add_request()))
      expect_identical(calls$actions, c("plan", "preview", "apply"))

      chosen(select_revision(empty))
      session$setInputs(transfer_preview = 2L, apply_full_import = 2L)
      flush_m1_promises(session)
      inspection <- result$inspection()
      check_ready()
      expect_identical(inspection$source$resolved_revision, empty$revision)
      expect_equal(nrow(inspection$files), 0L)
      expect_identical(result$wizard_step(), "inspect")
      inventory <- htmltools::renderTags(output$inventory_view)$html
      expect_match(inventory, "Metadata only", fixed = TRUE)
      expect_match(inventory, "Search package metadata", fixed = TRUE)
      expect_match(inventory, "package_metadata", fixed = TRUE)
      expect_match(inventory, empty$revision, fixed = TRUE)
      expect_false(grepl("later download|Explore package with glcdp", inventory))
      index <- inspection$metadata_snapshot$bundle$index
      expect_gt(metadata_index_query_groups(index, "65-inf")$total, 0L)
      table <- jsonlite::fromJSON(output$package_metadata)$x
      expect_true(table$options$serverSide)
      expect_true(table$options$scrollX)
      expect_match(inventory, "llw-glc-package-metadata", fixed = TRUE)
      expect_match(table$container, "Field", fixed = TRUE)
      expect_match(table$container, "Value", fixed = TRUE)
      expect_false(identical(table$options$searching, FALSE))
      stepper <- htmltools::renderTags(output$wizard_stepper)$html
      buttons <- stringr::str_extract_all(stepper, "<button[^>]+>")[[1L]]
      locked <- buttons[grepl('disabled="disabled"', buttons, fixed = TRUE)]
      expect_length(locked, 5L)
      expect_match(locked[[1L]], "wizard_step_discovery", fixed = TRUE)
      expect_null(output$continue_discovery_button)
      expect_null(output$transfer_preview_button)
      expect_null(output$apply_full_import_button)
      expect_null(output$library_add_action)
      expect_null(output$library_add_footer_action)
      expect_null(result$library_add_request())
      expect_null(result$library_add_status())

      # Late browser events from the previous revision must be harmless.
      session$setInputs(
        continue_discovery = 2L, wizard_step_discovery = 1L,
        modality_id = "light", term_id = "photopic illuminance",
        plan = 1L, continue_structure = 2L, transfer_preview = 3L,
        apply_full_import = 3L, add_to_library = 2L, add_to_library_footer = 1L
      )
      flush_m1_promises(session)
      expect_identical(result$wizard_step(), "inspect")
      expect_null(result$selected_term())
      expect_null(result$selected_modality())
      expect_null(result$planning_request())
      expect_null(result$plan())
      expect_null(result$selected_compatibility_id())
      expect_null(result$refinement())
      expect_null(result$scope_review())
      expect_null(result$transfer_review())
      expect_null(result$transfer_preview())
      expect_null(result$full_import())
      expect_null(result$library_add_request())
      expect_identical(result$plan_status()$state, "idle")
      expect_identical(result$transfer_status()$state, "idle")
      expect_identical(result$apply_status()$state, "idle")
      expect_identical(calls$projections, 1L)
      expect_identical(calls$actions, c("plan", "preview", "apply"))
    }
  )
})
