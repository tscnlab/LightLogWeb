glc_age_selection <- function(case = "ages", ids = NULL) {
  fixture <- llw_glc_fixture(case = case)
  inspection <- glcdp_inspect_source(fixture$request, api = fixture$api)
  source <- glc_inspection_source_spec(inspection, fixture$request$cache_dir)
  request <- new_glc_planning_request(
    file_group_ids = ids %||% inspection$files$file_group_id
  )
  plan <- glcdp_plan_source(
    new_glcdp_planning_payload(source, request),
    api = fixture$api
  )
  list(
    api = fixture$api,
    source = source,
    snapshot = inspection$metadata_snapshot,
    request = request,
    plan = plan,
    id = glc_plan_compatibility_default(plan)
  )
}

test_that("age filters use exact labels for bands and mixed cohorts", {
  bands <- c("56- 60", "65-inf")
  selection <- glc_age_selection()
  plan <- selection$plan
  id <- selection$id
  catalogue <- glc_metadata_filter_catalogue(plan, id)
  expect_identical(catalogue$age_values, c(NA_real_, NA_real_, 35))
  expect_setequal(catalogue$ages, c(bands, "35"))
  html <- htmltools::renderTags(glc_metadata_filter_inputs(
    identity, catalogue, revision = 2L
  ))$html
  expect_match(html, "filter_ages_r2", fixed = TRUE)
  expect_match(html, "56- 60", fixed = TRUE)
  expect_false(grepl("filter_age_range", html, fixed = TRUE))
  filters <- glc_metadata_filters_from_input(
    list(filter_ages_r2 = c("65-inf", "35"), filter_age_range_r2 = c(55, 60)),
    catalogue, revision = 2L
  )
  expect_length(filters$age_range, 0L)
  expect_equal(glc_active_metadata_filter_count(filters), 1L)
  expect_identical(
    glc_filter_compatibility_groups(plan, id, filters),
    c("DS2:1", "DS3:1")
  )
  expect_identical(
    glc_filter_compatibility_groups(plan, id, list(age_range = c(0, 100))),
    "DS3:1"
  )
  bands_only <- glc_age_selection(ids = c("DS1:1", "DS2:1"))
  catalogue <- glc_metadata_filter_catalogue(bands_only$plan, bands_only$id)
  expect_setequal(catalogue$ages, bands)
  expect_true(all(is.na(catalogue$age_values)))
  exact <- glc_metadata_filters_from_input(
    list(filter_ages = "56- 60"), catalogue
  )
  expect_identical(
    glc_filter_compatibility_groups(bands_only$plan, bands_only$id, exact),
    "DS1:1"
  )
})

test_that("selected age bands and calibration text reach the Metadata explorer", {
  selection <- glc_age_selection()
  bands <- c("56- 60", "65-inf")
  calibration <- c("uncalibrated", "2025-02-14")
  filters <- list(ages = bands)
  ids <- glc_filter_compatibility_groups(selection$plan, selection$id, filters)
  refinement <- glcdp_refine_collection(selection$plan, selection$id, ids)
  review <- new_glc_projection_review(
    selection$source, "lux", selection$request, selection$plan, selection$id,
    refinement, filters, selection$snapshot
  )
  restored <- unserialize(serialize(review, NULL))
  expect_no_error(validate_glc_projection_review(restored))
  expect_identical(restored$metadata_filters$ages, bands)
  transfer <- new_glc_transfer_review(restored, total_preview_rows = 2L)
  preview <- glcdp_transfer_preview_execute(
    new_glc_transfer_task_payload(selection$source, transfer),
    api = selection$api
  )
  applied <- glcdp_full_import_execute(
    new_glc_full_import_task_payload(selection$source, transfer),
    api = selection$api
  )
  expect_identical(preview$actual$row_count, 2L)
  expect_identical(applied$actual$row_count, 6L)
  record <- unserialize(serialize(new_glc_dataset_record(applied), NULL))
  metadata <- record$factual_metadata$glc_metadata
  expect_identical(metadata, restored$metadata)
  tables <- metadata$tables
  expect_identical(tables$participants$age, c(NA_real_, NA_real_))
  ext <- tables$extensions
  expect_identical(
    vapply(
      ext$metadata[ext$resource == "participants"],
      `[[`, character(1), "participant_age"
    ),
    bands
  )
  expect_identical(tables$devices$calibration_date, calibration)
  bundle <- metadata_bundle_for_record(record)
  links <- metadata_relationships_for_record(record)[[1L]]
  expect_identical(links$file_groups$participant_age, bands)
  expect_identical(links$datasets$participant_age, bands)
  expect_identical(links$file_groups$device_calibration_date, calibration)
  check_explorer <- function(field, expected) {
    found <- metadata_index_query_groups(bundle$index, field)
    group <- metadata_index_group(bundle$index, found$rows$group_id)
    expect_identical(group$entries$value, expected)
    expect_true(all(group$entries$value_type == "text"))
    html <- htmltools::renderTags(metadata_group_detail_ui(group, bundle))$html
    for (value in expected) expect_match(html, value, fixed = TRUE)
  }
  check_explorer("participant_age", bands)
  check_explorer("device_calibration_date", calibration)
})

test_that("a matching device ID cannot pull in another participant's band", {
  selection <- glc_age_selection(case = "age_collision")
  plan <- selection$plan
  expect_identical(plan$groups$device_id, "P2")
  expect_identical(plan$groups$participant_id, "P1")
  selected <- new_glc_selected_metadata(plan, plan$groups)
  ext <- selected$tables$extensions
  expect_identical(ext$entity_id[ext$resource == "participants"], "P1")
  expect_identical(
    glc_metadata_filter_catalogue(plan, selection$id)$ages,
    "56- 60"
  )
})
