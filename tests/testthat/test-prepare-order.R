# Edge case: a generated name is also present in the lookup itself. Only
# references to the prepared recording count as dependencies.
test_that("a lookup must stay before every saved consumer", {
  original <- grouping_initialize_record(m8_record())
  ctx <- m8_context(original)
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  writeLines(c("subject,site,number", "P01,East,1", "P02,West,2"), file)
  a <- list(
    source = match_read(file, "lookup.csv"),
    spec = ctx$initial_grouping,
    zone = ctx$timezone,
    mapping = c("subject", ""),
    fields = c("site", "number"),
    targets = c("site", "new_value"),
    types = c("text", "number")
  )
  join <- new_preparation_step("match_table", a, ctx)
  filter <- new_preparation_step(
    "variable",
    list(
      variable = "site",
      mode = "categories",
      values = "East",
      lower = 0,
      upper = 2,
      outside = FALSE,
      missing = "drop"
    ),
    ctx
  )
  mask <- new_preparation_step(
    "invalidate",
    list(
      variable = "MEDI",
      source = "site",
      mode = "categories",
      values = "East",
      lower = 0,
      upper = 2,
      outside = FALSE,
      missing = "keep"
    ),
    ctx
  )
  group <- new_preparation_step(
    "grouping",
    list(
      action = "set",
      keys = "category",
      timezone = "prepared",
      temporal = list(),
      other = list(category = list(columns = "site", include_unused = FALSE))
    ),
    ctx
  )
  select <- new_preparation_step(
    "select_variables",
    list(mode = "keep", columns = "site"),
    ctx
  )
  clock <- m8_clock(ctx)
  for (use in list(filter, mask, group, select)) {
    saved <- new_recipe(list(join, clock, use))
    direct <- new_recipe(list(use, join, clock))
    check <- preparation_order_review(saved, direct, ctx)
    expect_null(check$alternative)
    expect_match(check$reason, "Step 3 .*site.*step 1 .*lookup.csv")
    expect_null(preparation_order_review(
      saved,
      new_recipe(list(clock, join, use)),
      ctx
    ))
    expect_null(preparation_order_review(
      saved,
      new_recipe(list(join, use, clock)),
      ctx
    ))
  }
  filter$enabled <- FALSE
  expect_null(
    preparation_order_review(
      new_recipe(list(join, filter)),
      new_recipe(list(filter, join)),
      ctx
    )$alternative
  )
  # A value derived from a matched measurement can only fall back to that
  # measurement while the match is still earlier in the proposed order.
  scale <- new_preparation_step(
    "calibrate",
    list(
      variable = "new_value",
      output = "scaled",
      multiplier = 2,
      offset = 0,
      reference = ""
    ),
    ctx
  )
  check <- new_preparation_step(
    "coverage",
    list(variable = "scaled", minimum = 0, basis = "observed_group"),
    ctx
  )
  saved <- new_recipe(list(join, scale, check))
  choice <- preparation_order_review(
    saved,
    new_recipe(list(join, check, scale)),
    ctx
  )
  expect_identical(
    choice$alternative$steps[[2]]$parameters$arguments$variable,
    "new_value"
  )
  expect_null(
    preparation_order_review(
      saved,
      new_recipe(list(check, join, scale)),
      ctx
    )$alternative
  )
  expect_identical(check$parameters$arguments$variable, "scaled")
})

test_that("mask check inputs need separate consent and never change their targets", {
  ctx <- m8_context()
  creator <- new_preparation_step(
    "calibrate",
    list(
      variable = "MEDI",
      output = "adjusted",
      multiplier = 2,
      offset = 0,
      reference = ""
    ),
    ctx
  )
  mask <- new_preparation_step(
    "invalidate",
    list(
      variable = "MEDI",
      source = "adjusted",
      mode = "range",
      values = character(),
      lower = 0,
      upper = 2,
      outside = FALSE,
      missing = "keep"
    ),
    ctx
  )
  saved <- new_recipe(list(creator, mask))
  review <- preparation_order_review(
    saved,
    new_recipe(list(mask, creator)),
    ctx
  )
  expect_match(review$reason, "adjusted")
  expect_identical(
    review$alternative$steps[[1]]$parameters$arguments$source,
    "MEDI"
  )
  expect_identical(
    review$alternative$steps[[1]]$parameters$arguments$variable,
    "MEDI"
  )
  expect_identical(saved$steps[[2]]$parameters$arguments$source, "adjusted")
  html <- as.character(preparation_order_dialog(identity, saved, review))
  expect_match(html, "Keep current order")
  expect_match(html, "Move with these changes")
  expect_match(gsub("[[:space:]]+", " ", html), "Check .*adjusted.*MEDI")
})
