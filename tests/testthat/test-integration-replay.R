test_that("minute summaries preserve stable labels without hiding gaps and mixed sources", {
  d <- data.frame(
    Id = rep(c("B", "A"), each = 6),
    Datetime = as.POSIXct("2025-01-03", tz = "UTC") + rep(0:5 * 20, 2),
    MEDI = 1:12,
    place = ordered(
      rep(c("West", "East"), each = 6),
      levels = c("East", "West", "Unused")
    ),
    tag = rep(c("red", "green"), each = 6),
    status = rep(c("b", "b", "a", "c", NA, "c"), 2),
    file.name = rep(c("1", "1", "1", "1", "2", "2"), 2)
  )
  d <- d[c(5:12, 4:1), ]
  run <- function(rule, missing = "available") {
    args <- list(
      length = 1,
      unit = "minutes",
      numeric = "mean",
      categorical = rule,
      missing = missing
    )
    ref <- preparation_variability_reference(d, "Id")
    preparation_aggregate(d, args, ref, "MEDI", shared_timeline = TRUE)$data
  }
  for (rule in c("mode", "first", "last")) {
    y <- run(rule)
    expect_identical(y$tag, rep(c("green", "red"), each = 2))
    expect_identical(y$place, d$place[match(y$Id, d$Id)])
    expect_identical(y$file.name, rep(c("1", NA_character_), 2))
    expect_identical(y$status, rep(c(if (rule == "last") "a" else "b", "c"), 2))
    expect_identical(run(rule, "propagate")$status[2], NA_character_)
  }
})

test_that("the project preview discloses retained fields without printing table rows", {
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  writeLines(c("participant,extra,unused", "001,blue,private_marker"), file)
  args <- list(
    source = match_read(file, "site.csv"),
    spec = new_grouping_spec("participant", "UTC"),
    mapping = c("participant", ""),
    fields = "extra",
    targets = "colour",
    types = "text",
    zone = "UTC"
  )
  step <- new_recipe_step("match_table", list(arguments = args))
  step$enabled <- FALSE
  record <- list(recipe = new_recipe(list(step)))
  out <- as.character(project_matches(record, TRUE))
  expect_match(out, "Disabled")
  expect_match(out, "participant, extra, unused")
  expect_match(out, "colour")
  expect_false(grepl("private_marker", out))
  expect_null(project_matches(list(recipe = new_recipe(list()))))
})

test_that("the recipe total explains gaps and filters since the latest aggregation", {
  x <- list(before = list(rows = 1789464L), aggregations = list())
  expect_identical(preparation_row_detail(x), "from 1,789,464 source rows")
  x$aggregation <- list(step = 1L, after = 298248L)
  x$steps <- data.frame(added = c(0L, 120L, 0L), removed = 0L)
  expect_identical(preparation_row_detail(x), "298,248 bins + 120 gap rows")
  x$steps$removed[3L] <- 1L
  expect_identical(
    preparation_row_detail(x),
    "298,248 bins + 120 gap rows \u2212 1 filtered row"
  )
  x$aggregation <- list(step = 4L, after = 1L)
  x$steps <- rbind(x$steps, data.frame(added = 0L, removed = 0L))
  expect_identical(preparation_row_detail(x), "1 bin")
  x$steps <- rbind(x$steps, data.frame(added = c(1L, 0L), removed = c(0L, 2L)))
  expect_identical(preparation_row_detail(x), "1 bin + 1 gap row \u2212 2 filtered rows")
})
