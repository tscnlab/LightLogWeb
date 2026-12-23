schema_plan <- function(fixture, ids = "DS1:1") {
  inspection <- glcdp_inspect_source(fixture$request, api = fixture$api)
  source <- glc_inspection_source_spec(inspection, fixture$request$cache_dir)
  request <- new_glc_planning_request(file_group_ids = ids)
  plan <- glcdp_plan_source(
    new_glcdp_planning_payload(source, request), api = fixture$api
  )
  id <- plan$groups$compatibility_id[[1L]]
  refinement <- glcdp_refine_collection(plan, id, ids)
  list(
    fixture = fixture, source = source, inspection = inspection,
    request = request, plan = plan, id = id, refinement = refinement
  )
}

schema_project <- function(x, variables) {
  new_glc_projection_review(
    x$source, variables, x$request, x$plan, x$id, x$refinement,
    source_metadata_snapshot = x$inspection$metadata_snapshot
  )
}

schema_transfer <- function(x, variables) {
  projected <- schema_project(x, variables)
  review <- new_glc_transfer_review(projected, total_preview_rows = 1L)
  preview <- glcdp_transfer_preview_execute(
    new_glc_transfer_task_payload(x$source, review), api = x$fixture$api
  )
  full <- glcdp_full_import_execute(
    new_glc_full_import_task_payload(x$source, review), api = x$fixture$api
  )
  full <- unserialize(serialize(full, NULL))
  validate_glc_full_import_result(full, review)
  handle <- glcdp::glc_open(x$fixture$root)
  direct <- function(n) {
    glcdp::glc_collect(glcdp::glc_read(
      handle, "DS1", file_group = "DS1:1", variables = variables,
      n_max = n, progress = FALSE
    ), standardize = "lightlogr")
  }
  expect_identical(preview$data, direct(1L))
  expect_identical(full$data, direct(Inf))
  full
}

test_that("projection reports the public selected inputs without replanning", {
  for (case in c("default", "pair", "fixed", "date")) {
    x <- schema_plan(llw_glc_fixture(case = case))
    handle <- glcdp::glc_open(x$fixture$root)
    original <- serialize(x$plan, NULL)
    for (variables in list("wake", "lux", c("day", "bed"), c("bed", "wake"))) {
      reference <- glcdp::glc_collection_plan(
        handle, variable_scope = "selected", variables = variables,
        file_group = "DS1:1"
      )
      review <- schema_project(x, variables)
      fields <- c("position", "name", "origin", "automatic", "selected_for_output")
      expect_identical(review$read_columns[fields], reference$read_columns[fields])
      expect_identical(review$output_columns$name, reference$output_columns$name)
      expect_identical(review$selected_compatibility_id, x$id)
      expect_identical(review$selected_unit_ids, x$refinement$units$unit_id)
    }
    expect_identical(serialize(x$plan, NULL), original)
    full <- schema_transfer(x, "wake")
    expect_false(any(c("day", "timestamp") %in% names(full$data)))
    if (case == "pair") expect_identical(full$data$Datetime, full$data$wake)
    if (case == "fixed") expect_identical(attr(full$data$Datetime, "tzone"), "Asia/Tokyo")
    if (case == "default") {
      expect_identical(full$read_columns$name, c("wake", "timestamp", "day"))
    }
  }
})

test_that("a refined subset uses one public lookup with stable group IDs", {
  f <- llw_glc_fixture(case = "ages")
  x <- schema_plan(f, c("DS1:1", "DS2:1", "DS3:1"))
  retained <- c("DS3:1", "DS1:1")
  refined <- glcdp_refine_collection(x$plan, x$id, retained)
  before <- serialize(list(x$plan, refined), NULL)
  calls <- 0L
  read_columns <- function(plan, variables, file_group = NULL) {
    calls <<- calls + 1L
    expect_identical(plan, x$plan)
    expect_identical(variables, "wake")
    expect_setequal(file_group, retained)
    glcdp::glc_collection_read_columns(plan, variables, file_group)
  }
  review <- new_glc_projection_review(
    x$source, "wake", x$request, x$plan, x$id, refined,
    source_metadata_snapshot = x$inspection$metadata_snapshot,
    collection_read_columns = read_columns
  )
  expect_identical(calls, 1L)
  expect_identical(serialize(list(x$plan, refined), NULL), before)
  reference <- glcdp::glc_collection_plan(
    glcdp::glc_open(f$root), variable_scope = "selected",
    variables = "wake", file_group = retained
  )$read_columns
  reference$unit_id <- refined$groups$unit_id[
    match(reference$file_group_id, refined$groups$file_group_id)
  ]
  expect_identical(review$read_columns, reference)
  expect_identical(review$selected_unit_ids, refined$units$unit_id)
  inventory <- review$source_metadata_snapshot$bundle$sources[[1L]]$records$variable_inventory
  expect_setequal(inventory$file_group_id, retained)
  expect_true(all(inventory$date_column[inventory$name == "wake"] == "day"))
})

test_that("zones, paired times and diary strings survive the complete handoff", {
  x <- schema_plan(llw_glc_fixture())
  full <- schema_transfer(x, x$inspection$variables$name)
  record <- new_glc_dataset_record(full)
  data <- dataset_raw_data(unserialize(serialize(record, NULL)))
  expect_identical(data, full$data)
  expect_identical(data$Datetime, data$timestamp)
  expect_identical(attr(data$Datetime, "tzone"), "UTC")
  expect_identical(attr(data$wake, "tzone"), "America/New_York")
  expect_identical(attr(data$bed, "tzone"), "Europe/Berlin")
  expect_identical(format(data$bed[2L], "%F %R"), "2026-12-01 01:00")
  expect_true(is.na(data$wake[3L]) && is.na(data$bed[3L]))
  expect_s3_class(data$day, "Date")
  expect_s3_class(data$usual, "hms")
  expect_identical(data$offset[1:2], c("14:05+07:00", "14:05+0700"))
  expect_identical(data$custom[1:2], c("2026-07-13 22:30", "01:00"))
  snapshot <- full$source_metadata_snapshot$bundle$sources[[1L]]$records
  expect_identical(snapshot$variable_inventory, x$inspection$variables)
  expect_identical(
    full$metadata$tables$file_group_variables,
    x$plan$metadata$file_group_variables
  )
  html <- htmltools::renderTags(glc_transfer_preview_table(data))$html
  for (text in c("America/New_York", "Europe/Berlin", "14:05+07:00", "00:00:00")) {
    expect_match(html, text, fixed = TRUE)
  }
  expect_identical(dashboard_dataset_snapshot(record)$display_timezone, "UTC")
})

test_that("a date-only primary reference remains available for inspection", {
  x <- schema_plan(llw_glc_fixture(case = "date"))
  full <- schema_transfer(x, c("lux", "usual", "wake"))
  expect_s3_class(full$data$Datetime, "Date")
  expect_true(is.na(x$inspection$files$timezone))
  expect_true(is.na(full$data$Datetime[3L]))
  expect_error(new_glc_dataset_record(full), "Time-series analysis")
  expect_error(new_glc_library_add_request(full), "Time-series analysis")
  html <- htmltools::renderTags(glc_library_add_action_ui(identity, full))$html
  expect_match(html, "date, clock time and time zone", fixed = TRUE)
  expect_false(grepl("add_to_library", html, fixed = TRUE))
})

test_that("a missing schema 4 dataset zone preserves location and membership", {
  x <- schema_plan(llw_glc_fixture())
  x$plan$groups$dataset_timezone <- NULL
  x$plan$metadata$datasets$timezone <- NULL
  expect_no_error(validate_glc_collection_plan(x$plan, x$source, x$request))
  review <- schema_project(x, "lux")
  location <- glc_dataset_location_metadata(review)
  expect_identical(location$dataset_id, "DS1")
  expect_equal(location$latitude, 48.1)
  expect_equal(location$longitude, 11.5)
  expect_false("timezone" %in% names(location))
  expect_false("dataset_timezone" %in% names(review$metadata$file_group_context))
})

test_that("the exact revision has to pass both the app and runtime checks", {
  x <- schema_plan(llw_glc_fixture())
  f <- x$fixture
  f$api$glc_read <- f$api$glc_download <- function(...) fail("Transfer started")
  f$api$glc_datasets <- function(...) fail("Inventory started")
  for (version in c("3.2.0", "4", "4.1.0", NA_character_)) {
    f$api$glc_summary <- function(x) {
      summary <- glc_fixture_summary(x)
      summary$schema_version <- version
      summary
    }
    message <- if (identical(version, "4.1.0")) "not uniquely supported" else "4.0.0 or later"
    expect_error(glcdp_inspect_source(f$request, api = f$api), message)
    for (op in c("discovery", "read", "download")) {
      dest <- tempfile(tmpdir = x$source$cache_dir)
      expect_error(glcdp_worker_execute(
        op, x$source, new_glc_selection(files = "data/DS1.csv"), dest, f$api
      ), message)
      expect_false(dir.exists(dest))
    }
    expect_error(glcdp_plan_source(
      new_glcdp_planning_payload(x$source, x$request), api = f$api
    ), message)
  }
  f$api$glc_schema_versions <- function() {
    data.frame(version = "4.1.0", status = "stable", notes = "")
  }
  version <- "4.1.0"
  expect_error(glcdp_reopen_source(x$source, f$api), "different GLC package schema")
  x$source$schema_version <- "3.2.0"
  f$api$glc_open <- function(...) fail("Opened stored pre-4 source")
  expect_error(glcdp_reopen_source(x$source, f$api), "4.0.0 or later")
  x$inspection$source$schema_version <- "3.2.0"
  expect_error(validate_glc_inspection_source(x$inspection$source), "4.0.0 or later")
})

test_that("invalid declarations, incompatible zones and stale sources stay blocked", {
  for (case in c("wrong_pair", "missing_zone", "contradictory")) {
    fixture <- llw_glc_fixture(case = case)
    expect_error(
      glcdp_inspect_source(fixture$request, api = fixture$api),
      class = "llw_glcdp_import_error"
    )
  }
  x <- schema_plan(llw_glc_fixture(case = "bad_offset"))
  expect_error(schema_transfer(x, "wake"), class = "llw_glcdp_import_error")
  f <- llw_glc_fixture(case = "incompatible")
  p <- glcdp::glc_collection_plan(glcdp::glc_open(f$root), variable_scope = "all")
  expect_length(unique(p$groups$compatibility_id), 2L)
  expect_error(glcdp_refine_collection(
    p, p$groups$compatibility_id[[1L]], p$groups$file_group_id
  ), class = "llw_error")
  x$inspection <- glcdp_inspect_source(f$request, api = f$api)
  expect_error(schema_project(x, "wake"), "Reinspect")
})

test_that("metadata-only packages and datasets support search but no data transfer", {
  f <- llw_glc_fixture(case = "empty")
  packages <- glcdp_registry_search(glcdp_registry_load(f$registry), "lightlogweb")
  expect_identical(packages$repository, f$repository)
  inspection <- glcdp_inspect_source(f$request, api = f$api)
  expect_equal(nrow(inspection$files), 0L)
  records <- inspection$metadata_snapshot$bundle$sources[[1L]]$records
  expect_identical(records$relationship_context$datasets$Id, inspection$datasets$dataset_id)
  expect_equal(nrow(records$relationship_context$file_groups), 0L)
  expect_gt(metadata_index_query(inspection$metadata_snapshot$bundle$index, "participant_age")$total, 0)
  source <- glc_inspection_source_spec(inspection, f$request$cache_dir)
  f$api$glc_read <- f$api$glc_download <- function(...) fail("Transfer started")
  for (operation in c("read", "download")) {
    dest <- tempfile(tmpdir = source$cache_dir)
    expect_error(glcdp_worker_execute(
      operation, source, new_glc_selection(files = "invented.csv"), dest, f$api
    ), "no recordings")
    expect_false(dir.exists(dest))
  }
  x <- schema_plan(llw_glc_fixture())
  expect_identical(x$inspection$datasets$dataset_id, c("DS1", "DS2"))
  expect_identical(x$inspection$files$dataset_id, "DS1")
  expect_error(glcdp_worker_execute(
    "download", x$source, new_glc_selection(dataset_ids = "DS2"),
    tempfile(tmpdir = x$source$cache_dir), x$fixture$api
  ), "no recordings")
})

test_that("a field supplied only by standardization loses the parent collision", {
  fixture <- llw_glc_fixture()
  # Make the primary timestamp name coincide with a standard output.
  for (rel in c("data/datasets.json", "data/DS1.csv")) {
    path <- file.path(fixture$root, rel)
    writeLines(gsub("timestamp", "Datetime", readLines(path), fixed = TRUE), path)
  }
  x <- schema_plan(fixture)
  original <- serialize(x$plan, NULL)
  h <- glcdp::glc_open(fixture$root)
  for (v in list("lux", c("Datetime", "lux"), "wake")) {
    p <- schema_project(x, v)
    selected <- glcdp::glc_collection_plan(
      h, file_group = "DS1:1", variable_scope = "selected", variables = v
    )
    fields <- setdiff(names(selected$output_columns), "unit_id")
    expect_identical(p$output_columns[fields], selected$output_columns[fields])
    expect_identical(serialize(x$plan, NULL), original)
    expect_identical(p$selected_unit_ids, x$refinement$units$unit_id)
  }
})
