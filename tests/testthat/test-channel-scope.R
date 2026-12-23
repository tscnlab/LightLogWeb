test_that("source mapping survives a filter, a nested append and measured gaps", {
  sources <- m4_records()
  join <- new_appended_dataset_record(preview_append_merge(sources, m4_separate_spec(sources)))
  x <- dataset_raw_data(join)
  expect_equal(join$provenance$raw_import_quality$summary$explicit_missing_values, 0)
  expect_false(any(grepl("Explicit missing", dataset_record_warning_messages(join))))
  m <- channel_mask(join, x, "first_MEDI")
  expect_identical(m, startsWith(x$Id, "A_"))
  expect_identical(channel_mask(join, x, "Temperature"), !m)
  expect_null(channel_mask(join, x, "calculated"))
  expect_false("llw_source_row" %in% dashboard_numeric_focus_variables(x))
  x$first_MEDI[m] <- c(0, NA, NA)
  inv <- dashboard_variable_inventory(x, join, "first_MEDI")
  first <- inv[inv$Variable == "first_MEDI", ]
  expect_equal(first$Missing, 2)
  expect_equal(first[["Without channel"]], 3)
  expect_equal(first[["Exact zeros"]], 1)
  quality <- summarize_raw_import_quality(x, "UTC", join)
  expect_equal(quality$summary$explicit_missing_values, 2)
  expect_equal(quality$signal_profile$missing[quality$signal_profile$variable == "first_MEDI"], 2)
  coverage <- dashboard_daily_coverage(x, quality, "UTC", "first_MEDI", m)
  expect_identical(coverage$Status == channel_absence, startsWith(coverage$Id, "B_"))
  expect_true(all(is.na(coverage[["Focus coverage (%)"]][coverage$Status == channel_absence])))
  miss <- dashboard_focus_missingness(x, quality, "UTC", "first_MEDI", coverage, m)
  expect_equal(miss$missing_count[miss$scope == "recorded"], 2)
  absent <- coverage[coverage$Status == channel_absence, ]
  expect_match(session_coverage(join, "first_MEDI", absent)$label, "No source")
  outer <- new_append_source_mapping(join$id, "Id", "Datetime", "first_MEDI", "nested", "C")
  lookup <- append_unmapped_rows(join, outer, "prefix_source")
  expect_identical(lookup$nested$index, which(!m))
  expect_true(all(startsWith(lookup$nested$ids, "C_B_")))
})

test_that("a missing channel never becomes a covered day or zero exposure", {
  d <- data.frame(Id = "A", date = as.Date("2024-01-01"), file = 1L,
    Datetime = as.POSIXct("2024-01-01", tz = "UTC"), reading = NA_real_, mapped = FALSE)
  result <- summary_one_day(d, 0, "Test")
  expect_identical(result$note, channel_absence)
  expect_true(is.na(result$dose))
  expect_true(is.na(result$recorded_h))
  expect_match(channel_counts("A", FALSE, FALSE), "0 contributing")
  expect_match(channel_counts(c("A", "B"), c(TRUE, FALSE), c(TRUE, FALSE)), "1 of 1")
  basis <- list(source = list(data = data.frame(Datetime = d$Datetime, is.implicit = FALSE,
    a = 0, b = NA_real_)), masks = list(a = TRUE, b = FALSE), appended = TRUE,
    file = "one", index = 1L, intervals = c(one = 60), zone = "UTC", minimum = 0,
    frame = data.frame(participant = "A", local_date = d$date))
  pair <- metric_coverage(basis, "a", partner = "b")
  expect_false(pair$mapped)
  expect_false(pair$pass)
  expect_true(is.na(pair$reading))
})

test_that("file, zone and prefix preconditions are conservative", {
  expect_false(import_files_available(NULL))
  path <- tempfile()
  expect_false(import_files_available(data.frame(datapath = path)))
  expect_true(file.create(path))
  expect_true(import_files_available(data.frame(datapath = path)))
  expect_false(import_files_available(data.frame(datapath = c(path, paste0(path, "missing")))))
  expect_identical(invalid_append_prefixes(c("X", " X ", "OK", "X_Y", "  ")), c(2L, 4L, 5L))
  expect_length(invalid_append_prefixes(c("X", "Y-2")), 0L)
  records <- m4_records()
  expect_error(append_time_selection(list(output_timezone = ""), records, names(records)), "valid output")
  expect_error(append_time_selection(list(time_alignment = "keep_source"), records, names(records)), "shared")
})

test_that("the Metrics mean describes eligible people, dates and empty filters", {
  m <- expand.grid(person = c("A", "B"), day = 1:8, stringsAsFactors = FALSE)
  m$instance <- "M1"
  m$daily <- m$by_person <- TRUE
  m$recorded <- 1200
  m$partial_input <- FALSE
  m$unit <- "min"
  m$stratum <- m$status <- m$diagnostic <- ""
  m$channel_days <- I(rep(list(NULL), nrow(m)))
  m$reason <- ifelse(m$person == "B", channel_absence, "")
  m$value <- ifelse(m$person == "A" & m$day <= 6, 10, NA_real_)
  expect_match(as.character(weight_note(m)), "One person contributes to each daily metric, with 6 of 8 applicable days")
  s <- metric_summary(m)
  expect_match(metric_day_hint(s$rows, c("A","B")), "1 contributor .* 6 of 8 applicable days")
  expect_match(metric_day_hint(metric_summary(m[m$person=="B", ])$rows, "B"), "No channel")
  m$partial_input[1] <- TRUE
  s <- metric_summary(m)
  expect_match(metric_day_hint(s$full, c("A","B")), "5 of 8 applicable days")
  m$reason <- ""
  m$value <- ifelse(m$day <= 6, 10, NA_real_)
  expect_match(metric_day_hint(metric_summary(m)$rows, c("A","B")), "2 contributors .* 12 of 16 applicable days")
})
