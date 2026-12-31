# Named edge cases for clock boundaries, missing coverage and exact grouping.
state_case <- function(rows, change = FALSE, zone = "UTC") {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(
    c(if (change) "person,at,label" else "person,from,until,label", rows),
    path
  )
  list(
    source = match_read(path, "example.csv"),
    spec = new_grouping_spec("participant", "prepared"),
    zone = "UTC",
    mapping = c("person", ""),
    fields = "label",
    targets = "status",
    types = "text",
    state = list(
      kind = if (change) "changes" else "interval",
      start = if (change) "at" else "from",
      end = if (change) "" else "until",
      zone = zone,
      fixed = "",
      bounds = "[)",
      record_zone = "UTC"
    )
  )
}

state_apply <- function(data, a) {
  match_join(data, match_arguments(a), a$spec, c(participant = "Id"))
}

state_readings <- function() {
  data.frame(
    Id = rep(c("001", "1"), each = 5L),
    Datetime = as.POSIXct("2026-03-15 23:59:59", tz = "UTC") + rep(0:4, 2),
    light = c(1, NA, 3:10),
    is.implicit = (1:10) == 2
  )
}

test_that("start included, end excluded across midnight for text keys and explicit gaps", {
  x <- state_readings()
  a <- state_case(c(
    "001,2026-03-16 00:00:02,2026-03-16 00:00:03,off",
    "1,2026-03-15 23:59:59,2026-03-16 00:00:00,break",
    "001,2026-03-15 23:59:59,2026-03-16 00:00:02,on"
  ))
  result <- state_apply(x, a)
  expect_identical(
    result$data$status,
    c("on", "on", "on", "off", NA, "break", rep(NA, 4L))
  )
  expect_identical(result$data[names(x)], x)
  expect_equal(result$match$labelled_gaps, 1)
  expect_equal(result$match$people$Labelled, c(4, 1))
  expect_equal(result$match$people$Before, result$match$people$After)
  a$state$zone <- "Europe/Berlin"
  expect_error(state_apply(x, a), "0 of")
  a$state$record_zone <- "Europe/Berlin"
  expect_error(state_apply(x, a), "Grouping or local time changed")
  expect_error(state_times("2026-03-16 24:00:00", "UTC", "end"), "Invalid")
  expect_error(state_times("2026-03-16", "UTC", "start"), "complete date")
  expect_error(state_times("2026-02-29 05:00:00", "UTC", "end"), "Invalid")
})

test_that("changes close independently, preserve gaps and use instants across zones", {
  a <- state_case(
    c(
      "001,2026-03-16 01:00:03,",
      "1,2026-03-16 01:00:01,",
      "001,2026-03-16 01:00:00,",
      "1,2026-03-16 01:00:00,other",
      "001,2026-03-16 01:00:02,off",
      "001,2026-03-16 00:59:59,on"
    ),
    TRUE,
    "Europe/Berlin"
  )
  z <- state_apply(state_readings(), a)$data
  expect_identical(
    z$status,
    c("on", NA, NA, "off", NA, NA, "other", NA, NA, NA)
  )
  a$source$data$label[2] <- "open"
  expect_error(match_arguments(a), "closing marker")
  a$source$data$at[2] <- a$source$data$at[4]
  expect_error(match_arguments(a), "duplicate change")
  a$source$data$person[1] <- NA_character_
  expect_error(match_arguments(a), "missing key")
  a$state$zone <- ""
  expect_error(match_arguments(a), "time zone")
})

test_that("ambiguous times and overlaps block before any join", {
  for (clock in c("2026-03-29 02:30:00", "2026-10-25 02:30:00"))
    expect_error(state_times(clock, "Europe/Berlin", "start"), "ambiguous")
  a <- state_case(c(
    "001,2026-03-15 12:00,2026-03-15 23:59,a",
    "001,2026-03-15 13:00,2026-03-15 13:30,b",
    "001,2026-03-15 14:00,2026-03-15 14:30,c"
  ))
  expect_error(match_arguments(a), "2 overlapping")
  a$source$data[3, ] <- a$source$data[2, ]
  expect_error(match_arguments(a), "1 duplicate")
  a$source$data$until[1] <- "2026-03-15 12:00"
  expect_error(match_arguments(a), "end after")
  a$source$data$until[1] <- "2026-03-15 01:00"
  expect_error(match_arguments(a), "next date")
  a$source$data$until[1] <- NA_character_
  expect_error(match_arguments(a), "complete date")
})

test_that("one shared category can label people independently of participant ID", {
  a <- state_case(c(
    "local,2026-03-16 00:00:00,2026-03-16 00:00:03,lab"
  ))
  a$spec <- new_grouping_spec(
    c("category", "participant"),
    "prepared",
    other = list(category = list(columns = "site", include_unused = FALSE))
  )
  a$mapping <- c("person", "", "")
  x <- state_readings()
  x$site <- "local"
  z <- state_apply(x, a)
  expect_identical(z$data$status, rep(c(NA, "lab", "lab", "lab", NA), 2))
  a$mapping[1] <- ""
  expect_error(match_arguments(a), "at least one active")
})


test_that("a labelled change replaces a state and the last bound can be over a day later", {
  a <- state_case(
    c(
      "001,2026-03-16 00:00:01,second",
      "001,2026-03-17 01:00:00,",
      "001,2026-03-15 23:59:59,first"
    ),
    TRUE
  )
  x <- state_readings()
  result <- state_apply(x, a)
  expect_identical(
    result$data$status,
    c("first", "first", "second", "second", "second", rep(NA_character_, 5))
  )
  expect_identical(result$match$bounds$Row, c(3L, 1L))
  expect_identical(result$match$bounds$Rows, c(2L, 3L))
})

test_that("a mapped date further restricts each reading in an overnight window", {
  a <- state_case(c(
    "001,2026-03-15 23:59:59,2026-03-16 00:00:03,break",
    "1,2026-03-15 23:59:59,2026-03-16 00:00:03,off"
  ))
  a$source$data$day <- c("2026-03-15", "2026-03-16")
  a$mapping[2] <- "day"
  x <- state_readings()
  expect_identical(
    state_apply(x, a)$data$status,
    c("break", rep(NA_character_, 5), rep("off", 3), NA)
  )
  a$mapping[2] <- ""
  expect_identical(
    state_apply(x, a)$data$status,
    c(rep("break", 4), NA, rep("off", 4), NA)
  )
})
