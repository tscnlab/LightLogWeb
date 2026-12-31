test_that("a second group is read only from the inspected revision in this session", {
  f <- llw_glc_fixture()
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  path <- file.path(f$root, "data", "datasets.json")
  datasets <- jsonlite::read_json(path)
  extra <- datasets[[1]]$dataset_file[[1]]
  extra$dataset_file_names <- list("data/other.csv")
  datasets[[1]]$dataset_file[[2]] <- extra
  jsonlite::write_json(datasets, path, auto_unbox = TRUE)
  file.copy(file.path(f$root, "data", "DS1.csv"), file.path(f$root, "data", "other.csv"))

  cache <- new_session_cache(tempfile(), 1024^2)
  on.exit(unlink(cache$path, recursive = TRUE), add = TRUE)
  inspection <- glcdp_inspect_source(f$request, api = f$api)
  match_glc_cache_inspection(inspection, cache)
  pin <- list(
    repo = f$repository, revision = f$revision, schema = "4.0.0",
    version = "1.3.0", groups = "DS1:1", ids = "DS1", people = "P1",
    inputs = data.frame(
      input_id = "data/DS1.csv", dataset_id = "DS1", file_group_id = "DS1:1"
    )
  )
  index <- match_glc_inventory(pin, cache)
  expect_identical(match_glc_groups(pin, index)$id, "DS1:2")
  payload <- list(
    pin = pin, group = "DS1:2", fields = "lux", date = "timestamp",
    cache = cache[c("path", "max_bytes")]
  )
  called <- 0L
  f$api$glc_download <- function(x, dest_dir, include, dataset_id, file_group, files) {
    called <<- called + 1L
    expect_identical(dataset_id, "DS1")
    expect_identical(file_group, "DS1:2")
    expect_identical(files, "data/other.csv")
    glcdp::glc_download(x, dest_dir, include, dataset_id, file_group, files = files)
  }
  read <- function(p) match_glc_worker(p, api = f$api)
  expect_error(read(utils::modifyList(payload, list(group = "DS1:1"))), "available group")
  expect_error(read(utils::modifyList(payload, list(fields = "absent"))), "variables")
  wrong <- utils::modifyList(payload, list(pin = list(people = "P2")))
  expect_error(read(wrong), "same package")
  wrong$pin$revision <- strrep("a", 40L)
  expect_error(read(wrong), "same package")
  expect_identical(called, 0L)
  result <- read(payload)
  expect_identical(called, 1L)
  expect_named(result$data, c("Id", "local_day", "lux"))
  expect_identical(result$data$local_day, c("2026-07-14", "2026-12-01", "2026-12-01"))
  expect_equal(result$data$lux, c(10, 11, 12))
  expect_identical(result$glc$hashes, match_glc_sha(file.path(f$root, "data", "other.csv")))
  expect_false(glc_value_contains_path(result, cache$path))
  expect_false(any(startsWith(list.files(cache$path), "matching-group-")))
  cache$clear()
  expect_error(read(payload), "same package")
  expect_identical(called, 1L)
  expect_no_error(match_glc_validate(result, NULL))
})
