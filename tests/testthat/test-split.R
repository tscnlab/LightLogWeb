split_example <- function() {
  raw <- data.frame(Id = rep(c("P1", "P2"), each = 3),
    Datetime = as.POSIXct("2023-10-28 21:00:00", tz = "UTC") + c(0, 3, 4, 0, 3, 4) * 3600,
    MEDI = c(0, 1, NA, 3:5), site = factor(rep(c("South", "North"), each = 3)))
  attr(raw$Datetime, "tzone") <- "Europe/Berlin"
  new_dataset_record(raw, "Example", new_source_manifest("synthetic"),
    factual_metadata = list(site = "Both sites"), analysis_settings = list(primary_variable = "MEDI"))
}

test_that("source splits preserve missing values, the repeated hour and local dates", {
  x <- split_example()
  p <- list(record = x, budget = 1024^3)
  index <- split_worker(p)$index
  expect_identical(index$fields$date$text, c("2023-10-28", "2023-10-29"))
  expect_error(split_plan(index, "date", "id_1", "both", "A", "B"), "current field")
  expect_error(split_plan(index, "id", NULL, "both", "A", "B"), "at least one")
  p$plan <- split_plan(index, "date", "date_2", "both", "A", "B")
  expect_equal(p$plan$overlap, 2)
  parts <- split_worker(p)$records
  a <- dataset_raw_data(parts[[1]])
  expect_identical(a, dataset_raw_data(x)[c(2, 3, 5, 6), ])
  expect_equal(diff(as.numeric(a$Datetime[1:2])), 3600)
  expect_identical(parts[[1]]$factual_metadata, x$factual_metadata)
  expect_identical(parts[[2]]$metadata_bundle, x$metadata_bundle)
  expect_identical(parts[[1]]$provenance$split$source$raw_checksum, x$raw_checksum)
  expect_true(all(vapply(parts, function(v) identical(v$raw_payload, v$prepared_payload), logical(1))))
  p$plan <- split_plan(index, "id", "id_1", "remove", "B", "")
  expect_identical(unique(dataset_raw_data(split_worker(p)$records[[1]])$Id), "P2")
  p$plan <- split_plan(index, "column4", "column4_1", "keep", "North", "")
  expect_identical(unique(dataset_raw_data(split_worker(p)$records[[1]])$Id), "P2")
  p$budget <- 1024
  expect_error(split_worker(p), "budget")
})

test_that("two copies enter the same library together or neither enters it", {
  shiny::isolate({
    x <- split_example()
    store <- new_session_store("local")
    store$dispatch(new_session_event("add", value = x))
    p <- list(record = x, budget = 1024^3)
    p$plan <- split_plan(split_worker(p)$index, "id", "id_1", "both", "First", "Example")
    parts <- split_worker(p)$records
    expect_error(store$add_split(x, parts))
    expect_length(store$datasets(), 1L)
    parts[[2]]$display_name <- "Second"
    store$add_split(x, parts)
    expect_identical(store$datasets()[[x$id]], x)
    expect_identical(store$selected_dataset_id(), parts[[1]]$id)
    expect_error(store$add_split(x, parts), "changed")
    expect_length(store$datasets(), 3L)
  })
})

test_that("append checks the exact preview against independent limits", {
  p <- list(can_apply = TRUE, diagnostics = list(result_rows = visualization_row_limit()),
    merged_payload = as.raw(1:10))
  expect_null(append_limit_warning(p, 1024^3))
  expect_match(append_limit_warning(p, 64 * 1024^2), "Prepare")
  expect_false(grepl("Visualize", append_limit_warning(p, 64 * 1024^2)))
  p$diagnostics$result_rows <- p$diagnostics$result_rows + 1
  expect_match(append_limit_warning(p, 1024^3), "Visualize")
  expect_match(append_limit_warning(p, 64 * 1024^2), "Visualize.*Prepare")
  p$can_apply <- FALSE
  expect_null(append_limit_warning(p, 64 * 1024^2))
})
