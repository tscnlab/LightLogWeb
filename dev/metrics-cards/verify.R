# Run at the project root with Rscript --vanilla dev/metrics-cards/verify.R.
# None of the in-memory test variants change the pinned recording.
source("dev/metrics-cards/app.R")
stopifnot(renv::lockfile_read("renv.lock")$Packages$LightLogR$Version == "0.10.3")
cat(metric_build(), R.version.string, "\n")
for (pkg in c("LightLogR", "shiny", "bslib", "dplyr", "lubridate"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")
record <- metric_record()
base <- metric_basis(record)
stopifnot(all(base$valid_lux))

# Independently select by local dates, without the showcase's grouping or
# time-window function. The device has both lux channels on each real row.
zone <- "Europe/Istanbul"
first_noon <- as.POSIXct(paste(c("2024-12-24", "2025-01-07", "2025-01-07", "2025-01-22"),
                              "12:00"), tz = zone)
original <- readRDS(iztech_file) |>
  dplyr::ungroup() |>
  dplyr::filter(Id %in% people) |>
  dplyr::mutate(start = first_noon[match(Id, people)], date = as.Date(Datetime, tz = zone)) |>
  dplyr::filter(Datetime >= start, Datetime < start + 48 * 3600)
stopifnot(nrow(original) == 11520L, all(table(original$Id) == 2880L),
  !any(original$is.implicit), all(is.na(original$AMB.LIGHT)),
  all(is.finite(original$MEDI) & original$MEDI >= 0),
  all(is.finite(original$LIGHT) & original$LIGHT >= 0),
  all(vapply(split(original$Datetime, original$Id), function(t) all(diff(as.numeric(t)) == 60), logical(1))),
  identical(original$Datetime, base$source$data$Datetime),
  identical(original$LIGHT, base$source$data$LIGHT), identical(original$MEDI, base$source$data$MEDI))
keys <- c("minutes", "minutes", "level", "first", "last", "cross", "dose", "mder")
settings <- c(250, 1000, 13, 250, 250, 250, 1, 0)
specs <- dplyr::bind_rows(lapply(seq_along(keys), function(i) {
  pair <- keys[i] == "mder"
  card_spec(paste0("M", i), keys[i], paste("Result", i), settings[i], "shared", "shared",
    "MEDI", "main", if (pair) "MEDI" else "", if (pair) "LIGHT" else "")
}))
timed <- function(x) {
  start <- proc.time()[["elapsed"]]
  y <- calculate_cards(base, x)
  cat("Server calculation for", nrow(x), "cards", proc.time()[["elapsed"]] - start, "s\n")
  y
}
baseline <- timed(specs[1:3, ])
revised <- specs[1:3, ]
revised$setting[3] <- 6
second <- timed(revised)
all_cards <- timed(specs)

# Capture conditions in the separate reference path. Any unexpected package
# warning or message, even with a matching numeric value, fails this test.
same <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-12))
check <- function(run) {
  cells <- run$results
  stopifnot(all(cells$diagnostic == ""))
  for (i in seq_len(nrow(cells))) {
    s <- cells[i, ]
    x <- original[original$Id == s$person, ]
    if (s$grouping == "Participant + Local date")
      x <- x[format(x$date, "%d %b %Y") == s$period, ]
    if (run$minimum > 50) x <- x[x$date == as.Date(x$start, tz = zone) + 1, ]
    if (!nrow(x)) {
      stopifnot(s$status == "Excluded", is.na(s$value))
      next
    }
    light <- x[[s$variable]]
    direction <- if (s$comparison == "below") "below" else "above"
    t <- if (s$comparison == "between") c(s$setting, s$upper) else s$setting
    value <- withCallingHandlers(switch(s$metric,
      minutes = as.numeric(LightLogR::duration_above_threshold(light, x$Datetime,
        direction, t, epoch = "1 min"), units = "minutes"),
      level = LightLogR::threshold_for_duration(light, x$Datetime,
        paste(s$setting, "hours"), direction, epoch = "1 min"),
      first = , mean = , last = as.numeric(LightLogR::timing_above_threshold(light,
        x$Datetime, direction, t)[[s$metric]]),
      disparity = LightLogR::disparity_index(light),
      recorded = as.numeric(LightLogR::durations(data.frame(Datetime = x$Datetime, v = light), v)$duration, units = "minutes"),
      cross = LightLogR::frequency_crossing_threshold(light, s$setting),
      dose = LightLogR::dose(light, x$Datetime, epoch = "1 min"),
      mder = with(x, median(MEDI[LIGHT > 0] / LIGHT[LIGHT > 0]))),
      warning = function(w) stop(conditionMessage(w)), message = function(m) stop(conditionMessage(m)))
    if (is.na(value)) {
      stopifnot(is.na(s$value))
      if (s$metric == "level") stopifnot(s$status == "Insufficient", nrow(x) < s$setting * 60)
      else stopifnot(s$metric %in% c("first", "mean", "last"), s$status == "No match", !any(switch(s$comparison,
        above = light >= s$setting, below = light <= s$setting, between = light >= s$setting & light < s$upper)))
    } else {
      stopifnot(same(s$value, value), s$used == if (s$metric == "mder") sum(x$LIGHT > 0) else nrow(x))
    }
  }
}
check(baseline)
check(second)
check(all_cards)
stopifnot(sum(baseline$results$status == "Insufficient") == 8,
          all(is.finite(second$results$value)), sum(all_cards$results$status == "No match") == 4)
stopifnot(grepl("Highest level for 13 h total", as.character(card_results(baseline, people[2]))),
          grepl("Highest level for 6 h total", as.character(card_results(second, people[2]))))
day_target <- specs[3, ]
day_target$label <- "Whole day"
day_target$setting <- 24
day_run <- calculate_cards(base, day_target)
check(day_run)
stopifnot(all(subset(day_run$results, recorded == 1440)$value == 0),
          grepl("Highest level for 24 h total", as.character(card_results(day_run, people[2]))),
          grepl("No positive level", as.character(card_results(day_run, people[2]))))
expected <- with(original, ifelse(LIGHT > 0, MEDI / LIGHT, NA_real_))
stopifnot(same(all_cards$pairs$ratio, expected), sum(is.na(expected)) == 4415)
jan8 <- original$Id == people[2] & original$date == as.Date("2025-01-08")
stopifnot(sum(is.na(expected[jan8])) == 509, sum(expected[jan8] == 0, na.rm = TRUE) == 3)
full <- subset(all_cards$results, person == people[2] & recorded == 1440)
print(data.frame(name = full$metric, value = vapply(seq_len(nrow(full)), function(i)
  result_label(full[i, ]), character(1)), used = full$used, reason = full$reason))
stopifnot(full$used[8] == 931, round(full$value[8], 3) == .651, full$value[1] == 44, full$value[2] == 32)

# Execute the actual snippets from the app using this fixed set of test inputs.
# The example strings contain no user labels. Each is one successful group.
for (section in split(all_cards$results, all_cards$results$variable)) {
  snippet <- card_example(all_cards, section)$children[[2]]$children[[1]]$children[[1]]
  result <- suppressPackageStartupMessages(eval(parse(text = snippet), envir = new.env()))
  stopifnot(same(vapply(result, as.numeric, numeric(1)), full$value[match(names(result), full$instance)]))
}
photo <- specs
photo$variable[photo$metric != "mder"] <- "LIGHT"
by_person <- metric_basis(apply_metric_example(record, "all", "person"))
for (basis in list(base, by_person)) {
  for (pct in c(50, 80)) {
    basis$minimum <- pct
    for (request in list(specs, photo)) {
      run <- calculate_cards(basis, request)
      check(run)
      if (nrow(run$results) == 96 && pct == 80) stopifnot(sum(run$results$status == "Excluded") == 64)
    }
  }
}
cat("Daily and participant results agree with direct calls at 50% and 80%.\n")

# One unassigned role, a missing channel, and an unsafe pool affect only
# the cards using them. Compare with a safely pooled individual recording.
selected <- specs[c(1, 2, 8), ]
selected$pooled[2] <- TRUE
selected$group_mode[2] <- "pool"
selected$denominator[3] <- ""
mixed <- calculate_cards(base, selected)
stopifnot(is.null(mixed$pairs),
  identical(subset(mixed$results, instance == "M1")$value, baseline$results$value[1:12]),
  subset(mixed$results, instance == "M2")$unit == "person-min",
  all(subset(mixed$results, instance == "M8")$status == "Unavailable"))
selected$denominator[3] <- "LIGHT"
single <- metric_basis(apply_metric_example(record, people[2], "daily"))
pooled <- calculate_cards(single, selected)
check(pooled)
stopifnot(subset(pooled$results, instance == "M2")$value == 48)
selected$variable[1] <- "AMB.LIGHT"
unmeasured <- calculate_cards(single, selected)
stopifnot(all(subset(unmeasured$results, instance == "M1")$status == "Unavailable"),
          all(is.finite(subset(unmeasured$results, instance != "M1")$value)))
roles <- specs[c(1, 8), ]
for (role in c("numerator", "denominator")) {
  unassigned <- roles
  unassigned[[role]][2] <- ""
  test <- calculate_cards(single, unassigned)
  stopifnot(is.null(test$pairs), all(is.finite(test$results$value[1:3])),
            all(test$results$status[4:6] == "Unavailable"))
}
negative <- single
negative$valid_lux["LIGHT"] <- FALSE
bad_units <- calculate_cards(negative, roles)
stopifnot(is.null(bad_units$pairs), all(grepl("lux", bad_units$results$reason[4:6])))
dark <- single
dark$source$data$LIGHT[] <- 0
no_ratio <- calculate_cards(dark, roles)
stopifnot(all(no_ratio$coverage$MDER$pass), all(no_ratio$results$status[4:6] == "Unavailable"),
          all(no_ratio$results$used[4:6] == 0), all(is.finite(no_ratio$results$value[1:3])))
stopifnot(identical(minute_mder(c(0, 2, 2, 2, NA, -1), c(3, 0, 1, -1, 2, 1)),
                    c(0, NA, 2, NA, NA, NA)))

damaged <- single
damaged$source$data$is.implicit[1] <- TRUE
damaged$source$data$MEDI[1000] <- NA_real_
damaged$source$data$Datetime[2500] <- damaged$source$data$Datetime[2499]
limited <- calculate_cards(damaged, specs)$results
stopifnot(identical(limited$status[1:3], c("Excluded", "Observed only", "Unavailable")),
          limited$recorded[1] == 719, limited$used[2] == 1439,
          all(grepl("consecutive", subset(limited, metric %in% c("dose", "cross") & recorded == 1439)$reason)),
          subset(limited, metric == "mder" & recorded == 1439)$used < 1440)
# Adversarial warning/failure fixture. Actual calculations above use the
# installed LightLogR and the original unmodified IZTECH rows.
local({
  inject <- function(data, s) {
    if (s$metric == "dose") return(scalar_value(data, s))
    if (s$setting == 250) {
      warning("test condition")
      return(scalar_value(data, s))
    }
    stop("test failure")
  }
  cell <- function(group, spec, minimum) card_cell(group, spec, minimum, NULL, calculate = inject)
  group <- metric_coverage(single, "MEDI")
  group <- group[group$measured == 1440, ]
  ok <- cell(group, specs[1, ], 50)
  failed <- cell(group, specs[2, ], 50)
  other <- cell(group, specs[7, ], 50)
  stopifnot(ok$value == 44, grepl("test condition", ok$diagnostic),
            failed$status == "Failed", grepl("test failure", failed$reason),
            other$status == "Complete", !nzchar(other$diagnostic))
})

shiny::testServer(metrics_cards_server(record, workers = 0L), {
  complete <- function() {
    for (i in 1:100) {
      later::run_now(.015)
      session$flushReact()
      if (!task$busy()) break
    }
    if (!is.null(error())) stop(error())
  }
  session$setInputs(variable = "MEDI", shared_group = "main", view = "all",
    M1_comparison = "above", M2_comparison = "above", M3_comparison = "above",
    M1_label = "Time A", M1_value = 250, M1_variable = "shared", M1_group = "shared",
    M2_label = "Time B", M2_value = 1000, M2_variable = "shared", M2_group = "shared",
    M3_label = "Target", M3_value = 13, M3_variable = "shared", M3_group = "shared",
    selection = "all", grouping = "daily", minimum = 50)
  stopifnot(is.null(last()), is.null(problem()))
  session$setInputs(calculate = 1L)
  complete()
  saved <- last()
  stopifnot(grepl("View results", output$quick_results$html), grepl("Calculation 1", output$quick_results$html))
  session$setInputs(M1_value = 500, M2_label = "Time A", view = people[2])
  stopifnot(identical(last(), saved), grepl("different name", output$status$html))
  stopifnot(grepl("View previous results", output$quick_results$html))
  session$setInputs(calculate = 2L)
  complete()
  stopifnot(identical(last(), saved))
  session$setInputs(M1_value = 250, M2_label = "Time B", M3_value = 0)
  stopifnot(grepl("whole number", problem()))
  session$setInputs(M3_value = 13)
  stopifnot(grepl("Calculation 1", output$status$html))
  session$setInputs(add_mder = 1L)
  session$setInputs(M4_numerator = "MEDI", M4_denominator = "", M4_group = "shared", M4_label = "MDER 4")
  stopifnot(grepl("Choose melanopic", output$problem$html), identical(last(), saved),
            identical(draft()$instance, paste0("M", 1:4)),
            grepl("#new-card-5", output$shelf_options$html), grepl("#new-card-5", output$picker_options$html))
  session$setInputs(calculate = 3L)
  complete()
  stopifnot(last()$number == 2, is.null(last()$pairs), grepl("44 min", output$comparison$html))
  session$setInputs(M4_denominator = "LIGHT", M1_variable = "MEDI", variable = "LIGHT")
  stopifnot(identical(draft()$variable, c("MEDI", "LIGHT", "LIGHT", "MDER")))
  session$setInputs(calculate = 4L)
  complete()
  stopifnot(grepl("0.651", output$comparison$html, fixed = TRUE), nrow(last()$pairs) == 11520)
  before_removal <- last()
  stopifnot(identical(combine_cards(draft()[4:1, ], before_removal)$pairs, before_removal$pairs),
    is.null(combine_cards(draft()[1:3, ], before_removal)$pairs),
    identical(focus_options(before_removal, "M2")$reason, c("Different input", "", "", "Different input")))
  session$setInputs(M4_remove = 1L)
  session$setInputs(add_minutes = 1L)
  session$setInputs(M5_comparison = "above", M5_value = 250, M5_variable = "shared", M5_label = "Time 5", M5_group = "main")
  stopifnot(identical(draft()$instance, c("M1", "M2", "M3", "M5")),
            "M4" %in% last()$specs$instance, grepl("Settings changed", output$status$html))
  session$setInputs(shared_group = "pool", selection = people[2], minimum = 80)
  stopifnot(nrow(basis()$frame) == 11520, basis()$minimum == 50, identical(draft()$pooled, c(TRUE, TRUE, TRUE, FALSE)))
  session$setInputs(apply = 1L)
  session$setInputs(apply_minimum = 1L)
  session$setInputs(calculate = 5L)
  complete()
  stopifnot(grepl("158 min", output$comparison$html), last()$minimum == 80,
            sum(last()$results$status == "Excluded") == 2)
  session$setInputs(selection = "empty", apply = 2L)
  stopifnot(grepl("No rows", problem()), last()$number == 4)
  session$setInputs(selection = "all", apply = 3L)
  session$setInputs(M1_remove = 1L, M2_remove = 1L, M3_remove = 1L, M5_remove = 1L)
  stopifnot(grepl("Add a metric", problem()))
  session$setInputs(add_first = 1L)
  session$setInputs(M6_comparison = "above", M6_label = "Latest", M6_value = 250, M6_when = "last",
                    M6_variable = "MEDI", M6_group = "main")
  session$setInputs(calculate = 6L)
  complete()
  session$setInputs(calculate = 7L)
  complete()
  stopifnot(last()$number == 5L, task$repeated(), grepl("No changes", output$status$html),
    nrow(last()$results) == 12, grepl("17:39", output$comparison$html))
})
cat("Passed eligibility, warning isolation, edits, grouping, repeated cards and recovery.\n")
