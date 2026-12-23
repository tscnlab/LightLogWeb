test_that("a project restores a separate copy with the same readings and grouping", {
  x <- grouping_initialize_record(sample_dataset_record())
  file <- tempfile(fileext = ".llwproj")
  on.exit(unlink(file))
  manifest <- project_write(x, project_analysis(), file)
  expect_identical(names(read_project_zip(file)), project_files)
  opened <- project_candidate(project_read(file))
  y <- opened$record
  expect_false(identical(x$id, y$id))
  expect_identical(y$provenance$project$format, manifest$schema)
  expect_identical(y$raw_payload, x$raw_payload)
  expect_identical(y$prepared_payload, x$prepared_payload)
  expect_identical(grouping_applied_spec(y), grouping_applied_spec(x))
  expect_identical(opened$analysis, project_analysis())
  expect_null(y$draft)
  expect_length(y$history, 0L)

  bytes <- readBin(file, "raw", file.size(file))
  bytes[80L] <- as.raw(bitwXor(as.integer(bytes[80L]), 1L))
  writeBin(bytes, file)
  expect_error(project_read(file), class = "project_error")
  writeBin(bytes[1:100], file)
  expect_error(project_read(file), class = "project_error")
})

test_that("registry projects account for selection, metadata, edits and optional files", {
  base <- c(project_files, source_names)
  selected <- c(base, "glc/glcdp-manifest.json", "glc/data/one.csv")
  for (entries in list(base, selected)) {
    layout <- registry_layout(entries)
    expect_identical(layout$schema, "1.2.0")
    expect_length(layout$member_limits, length(entries))
    members <- setNames(lapply(entries, charToRaw), entries)
    path <- tempfile()
    write_project_zip(path, members, layout)
    expect_equal(project_count(path), length(entries))
    expect_identical(read_project_zip(path, layout), members)
    unlink(path)
  }
  expect_error(registry_layout(rev(base)), class = "project_error")
  expect_error(registry_layout(c(selected, "glc/../two.csv")), class = "project_error")
  expect_error(registry_layout(c(selected, "glc/data/ONE.csv")), class = "project_error")
})

test_that("exports keep explicit groups, metadata and dataset-specific names", {
  x <- grouping_initialize_record(sample_dataset_record())
  x$display_name <- "Study 1"
  root <- tempfile()
  on.exit(unlink(root, recursive = TRUE))
  formats <- c("analysis.R", "analysis.qmd")
  write_replay(x, root, formats)
  expect_true(all(file.exists(file.path(root, c(formats, "variables.json", "README.txt")))))
  script <- readLines(file.path(root, "analysis.R"), warn = FALSE)
  expect_silent(parse(text = script))
  expect_true(any(grepl("Study_1_timeseries", script, fixed = TRUE)))
  expect_true(any(grepl("Study_1_metadata", script, fixed = TRUE)))
  expect_false(any(grepl("interval_readout(", script, fixed = TRUE)))
  path <- file.path(root, "prepared.rds")
  prepared_file(x, "rds", path)
  d <- readRDS(path)
  expect_identical(dplyr::group_vars(d), "Id")
  expect_identical(d$Datetime, dataset_prepared_data(x)$Datetime)
  expect_identical(d$MEDI, dataset_prepared_data(x)$MEDI)
  expect_true("variables" %in% names(attr(d, "llw")))
})

test_that("ranked coverage identifies the right participant and day at ties", {
  cv <- data.frame(
    Id = c("b", "a", "a", "b", "c", "a"),
    Date = as.Date("2026-01-01") + c(0, 1, 0, 1, 0, 2),
    "Focus coverage (%)" = c(80, 80, 80, 79, 0, NA),
    Status = c(rep("Mapped", 4), channel_absence, "Unchecked"),
    check.names = FALSE
  )
  d <- ranked_coverage(cv, 80)
  expect_identical(d$day, 1:4)
  expect_identical(d$Id, c("b", "a", "a", "b"))
  expect_identical(d$Date, cv$Date[c(4, 3, 2, 1)])
  expect_identical(d$met, c("Below minimum", rep("Meets minimum", 3)))
})

test_that("the normal launcher ships the dialog and all four worker routes", {
  button <- as.character(vision_trigger("m13"))
  expect_match(button, 'id="m13-show"', fixed = TRUE)
  expect_match(button, 'aria-haspopup="dialog"', fixed = TRUE)
  for (file in c("worker.R", "project.R", "editable.R", "file.R", "report.R",
                 "report.qmd", "present.R", "report.css")) {
    expect_true(nzchar(system.file("export", file, package = "LightLogWeb")), info = file)
  }
})
