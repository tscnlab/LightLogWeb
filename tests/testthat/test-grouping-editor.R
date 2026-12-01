test_that("closed key summaries validate independently and describe shared settings", {
  form <- c(list(grouping_action = "set", grouping_keys = c("interval", "category")),
    preparation_grouping_form_defaults())
  context <- list(variables = list(activity = list(), MEDI = list(grouping_unit = list(unit = "lx"))))
  expect_false(grouping_editor_summary("interval", form, context)$invalid)
  expect_match(grouping_editor_summary("interval", form, context)$text, "60 minutes")
  expect_true(grouping_editor_summary("category", form, context)$invalid)
  form$grouping_category_columns <- "activity"
  expect_false(grouping_editor_summary("category", form, context)$invalid)
  form$grouping_category_unused <- TRUE
  expect_match(grouping_editor_summary("category", form, context)$text, "keep unused")
  form$grouping_window_start <- "22:00:30"; form$grouping_window_end <- "06:00:45"
  expect_match(grouping_editor_summary("clock_window", form, context)$text, "22:00:30–06:00:45", fixed = TRUE)
  form$grouping_interval <- -1
  expect_true(grouping_editor_summary("interval", form, context)$invalid)
  expect_false(grouping_editor_summary("category", form, context)$invalid)
  expect_true(grouping_editor_summary("photoperiod", form, context)$invalid)
  form$grouping_latitude <- 48.1; form$grouping_longitude <- 11.5
  expect_identical(grouping_editor_summary("photoperiod", form, context),
    grouping_editor_summary("photoperiod_counter", form, context))
  expect_match(grouping_editor_summary("photoperiod", form, context)$text, "Shared solar")
  form$grouping_bin_variable <- "MEDI"
  expect_match(grouping_editor_summary("numeric_bin", form, context)$text, "lx")
  form$grouping_bin_cuts <- "1, 1.0000000000000002"
  expect_match(grouping_editor_summary("numeric_bin", form, context)$text, "1, 1.0000000000000002", fixed = TRUE)
  context$variables$MEDI$grouping_unit$conflict <- TRUE
  expect_true(grouping_editor_summary("numeric_bin", form, context)$invalid)
  form$grouping_action <- "remove"
  expect_false(grouping_editor_summary("interval", form, context)$invalid)
})
