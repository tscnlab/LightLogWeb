stored_annotation <- function(raw, ctx, at = 1:3) {
  files <- ctx$identities[1L, , drop = FALSE]
  time <- as.numeric(raw$Datetime[at])
  list(column = "wear_status", create = TRUE, label = "off wrist", policy = "fill",
    channel = "MEDI", unit = metadata_display_unit(ctx$grouping_units$MEDI$unit),
    operator = "all", threshold = NULL, zone = ctx$timezone, bounds = range(time),
    files = files, targets = list(time))
}

test_that("a hand selection follows a source, file, participant and exact instants", {
  r <- m8_record()
  raw <- dataset_raw_data(r)
  ctx <- m8_context(r)
  a <- stored_annotation(raw, ctx)
  step <- new_preparation_step("annotate", a, ctx)
  rec <- new_recipe(list(step))
  expect_true(annotation_only_change(new_recipe(), rec))
  expect_false(annotation_only_change(new_recipe(list(m8_clock(ctx))), rec))
  result <- evaluate_preparation(raw, rec, ctx, details = TRUE)
  expect_identical(which(!is.na(result$data$wear_status)), 1:3)
  expect_identical(result$data[names(raw)], raw)
  expect_equal(result$steps$written_labels, 3)
  reversed <- raw[rev(seq_len(nrow(raw))), ]
  expect_identical(rev(evaluate_preparation(reversed, rec, ctx)$wear_status), result$data$wear_status)
  expect_error(evaluate_preparation(raw[-1, ], rec, ctx), "missing or ambiguous")
  expect_error(evaluate_preparation(rbind(raw, raw[1, ]), rec, ctx), "ambiguous")
  implicit <- raw
  implicit$is.implicit <- FALSE
  implicit$is.implicit[1] <- TRUE
  expect_error(evaluate_preparation(implicit, rec, ctx), "missing or ambiguous")
  for (name in c("MEDI", "State")) {
    a$column <- name
    expect_error(validate_preparation_recipe(new_recipe(list(new_preparation_step("annotate", a, ctx))), ctx), "already exists")
    a$create <- FALSE
    expect_error(validate_preparation_recipe(new_recipe(list(new_preparation_step("annotate", a, ctx))), ctx), "creates this annotation")
    a$create <- TRUE
  }
  a$column <- ".llw_secret"
  expect_error(new_preparation_step("annotate", a, ctx), "reserved")
})

test_that("the recipe preview, edits, conflict policy, undo and downstream filters stay explicit", {
  r <- m8_record()
  raw <- dataset_raw_data(r)
  ctx <- m8_context(r)
  first <- new_preparation_step("annotate", stored_annotation(raw, ctx), ctx)
  a <- stored_annotation(raw, ctx, 2:5)
  a$create <- FALSE
  a$label <- "check"
  a$policy <- ""
  expect_error(new_preparation_step("annotate", a, ctx), "existing labels")
  a$policy <- "fill"
  second <- new_preparation_step("annotate", a, ctx)
  expect_error(validate_preparation_recipe(new_recipe(list(second, first)), ctx), "before this label")
  recipe <- new_recipe(list(first, second))
  filled <- m8_preview(r, recipe)
  expect_identical(dataset_prepared_data(filled$candidate)$wear_status[1:5], rep(c("off wrist","check"), c(3,2)))
  expect_identical(filled$comparison$steps$conflicting_labels, c(0L,2L))
  expect_identical(dataset_prepared_data(undo_dataset_record(filled$candidate)), raw)
  a$policy <- "replace"
  next_step <- new_preparation_step("annotate", a, ctx, id = second$id)
  recipe <- edit_preparation_recipe(recipe, "save", next_step)
  filter <- annotation_filter(a$column, a$label, ctx)
  recipe <- edit_preparation_recipe(recipe, "save", filter)
  result <- m8_preview(r, unserialize(serialize(recipe, NULL)))$candidate
  observed <- dataset_prepared_data(result)
  expect_identical(observed$Datetime, raw$Datetime[-(2:5)])
  expect_identical(observed$wear_status[1], "off wrist")
  expect_true(all(is.na(observed$wear_status[-1])))
  expect_identical(result$raw_payload, r$raw_payload)
})

test_that("thresholds use current values and preserve measured zeros, units and exact scope", {
  r <- m8_record()
  raw <- dataset_raw_data(r)
  ctx <- m8_context(r)
  a <- stored_annotation(raw, ctx, 1:6)
  a["targets"] <- list(NULL)
  a$operator <- "<"
  a$threshold <- 4
  raw$MEDI[1:5] <- c(0, NA, 3, 4, Inf)
  raw$is.implicit <- FALSE
  raw$is.implicit[3] <- TRUE
  for (op in c("<", "<=", "=", ">=", ">")) {
    a$operator <- op
    expected <- switch(op, "<"=1L, "<="=c(1L,4L), "="=4L, ">="=c(4L,6L), ">"=6L)
    expect_identical(annotation_resolve(raw, a)$rows, expected)
  }
  a$operator <- ">="
  raw$MEDI[6] <- 1
  expect_identical(annotation_resolve(raw, a)$rows, 4L)
  a$threshold <- Inf
  expect_error(annotation_arguments(a), "finite threshold")
  a$threshold <- 4
  a$unit <- "different unit"
  expect_error(annotation_context(ctx, a), "unit changed")
  ctx$annotation_time_changed <- TRUE
  expect_error(annotation_context(ctx, a), "clock correction")
})

test_that("a list groups by column, preserves section order and counts distinct readings", {
  r <- m8_record()
  raw <- dataset_raw_data(r)
  ctx <- m8_context(r)
  a <- stored_annotation(raw, ctx)
  later <- stored_annotation(raw, ctx, 2:5)
  later$label <- "inspect"
  note <- a
  note$column <- "note"
  parts <- c(rep(list(a), 40), list(note, later))
  groups <- annotation_pack(parts, character())
  expect_identical(annotation_columns_of(groups), c("wear_status","note"))
  expect_length(groups[[1]]$sections, 41L)
  expect_identical(groups[[2]], note)
  recipe <- annotation_edit_recipe(new_recipe(), groups, ctx)
  x <- evaluate_preparation(raw, recipe, ctx, details = TRUE)
  expect_identical(x$data$wear_status[1:5], rep(c("off wrist","inspect"), c(3,2)))
  expect_identical(which(!is.na(x$data$note)), 1:3)
  expect_equal(x$steps$written_labels, c(5,3))
  expect_equal(x$steps$conflicting_labels, c(2,0))
  backwards <- raw[rev(seq_len(nrow(raw))), ]
  expect_identical(rev(evaluate_preparation(backwards, recipe, ctx)$wear_status), x$data$wear_status)
  later$policy <- "replace"
  mixed <- annotation_pack(list(a, later), character())[[1]]
  expect_identical(annotation_apply(raw, mixed, raw)$data$wear_status[1:5],
    c("off wrist", rep("inspect", 4L)))
  bad <- mixed
  bad$sections[[2]]$column <- "other"
  expect_error(annotation_arguments(bad), "column, measurement")
  bad <- mixed
  bad$sections[[2]]$zone <- if (a$zone == "UTC") "Europe/Berlin" else "UTC"
  expect_error(annotation_arguments(bad), "time zone")
  expect_error(annotation_edit_recipe(recipe, list(), ctx), "Keep a section")
})
