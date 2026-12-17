# Rscript --vanilla dev/metrics-vision/verify.R, from the LightLogWeb root.
# All data perturbations and injected conditions below are in memory only.
source("dev/metrics-vision/app.R")
source("dev/workbench-prepared/fixtures.R")
stopifnot(renv::lockfile_read("renv.lock")$Packages$LightLogR$Version == "0.10.3")
cat(metric_build(), R.version.string, "\n")
for (pkg in c("LightLogR", "shiny", "bslib", "dplyr", "lubridate")) {
  cat(pkg, as.character(packageVersion(pkg)), "\n")
}
record0 <- metric_record()
base0 <- metric_basis(record0)
vars <- names(measurements)
facts <- m10_prepared_fixtures()[[1]]$factual_metadata$variables
stopifnot(all(base0$valid_lux), all(vapply(facts[vars], function(x) x$unit == "lx", logical(1))))

# Select independently from the pinned RDS by actual local clock boundaries.
raw <- dplyr::ungroup(readRDS(iztech_file))
zone <- "Europe/Istanbul"
starts <- as.POSIXct(paste(c("2024-12-24", "2025-01-07", "2025-01-07", "2025-01-22"),
                           "12:00:00"), tz = zone)
original <- raw |>
  dplyr::filter(Id %in% people) |>
  dplyr::mutate(start = starts[match(Id, people)], date = as.Date(Datetime, tz = zone)) |>
  dplyr::filter(Datetime >= start, Datetime < start + 48 * 3600)
stopifnot(nrow(original) == 11520L, all(table(original$Id) == 2880L),
          all(vapply(split(original$Datetime, original$Id), function(t) {
            all(diff(as.numeric(t)) == 60)
          }, logical(1))),
          identical(original$Datetime, base0$source$data$Datetime),
          all(vapply(vars, function(x) identical(original[[x]], base0$source$data[[x]]), logical(1))))
print(dplyr::summarise(original, from = min(Datetime), last = max(Datetime),
  MEDI = sum(is.finite(MEDI)), LIGHT = sum(is.finite(LIGHT)),
  ambient = sum(is.finite(AMB.LIGHT)), .by = c(Id, file.name)))

settings <- rbind(metric_instance("A", "Level A", 250),
                  metric_instance("B", "Level B", 1000),
                  metric_instance("C", "Target", 13))
timed <- function(specs) {
  started <- proc.time()[["elapsed"]]
  value <- run_metrics(base0, "MEDI", specs)
  cat("Server calculation", proc.time()[["elapsed"]] - started, "seconds\n")
  value
}
first <- timed(settings)
revised <- settings
revised$setting[3] <- 6
again <- timed(revised)
stopifnot(sum(is.finite(first$results$value)) == 28, sum(is.finite(again$results$value)) == 36,
          sum(first$results$status == "Insufficient") == 8, all(first$coverage$pass),
          sum(first$coverage$measured == 1440) == 4, sum(first$coverage$measured == 720) == 8)
print(first$results[first$results$person == people[2], c("period", "instance", "used", "value", "status")])

# This reference path knows the source windows. It does not use the app's
# grouping, coverage adapter, registry, warning handler, or calculation code.
compare_calls <- function(run) {
  variable <- run$variable
  cells <- run$results
  stopifnot(all(cells$diagnostic == ""))
  for (i in seq_len(nrow(cells))) {
    row <- cells[i, ]
    part <- original[original$Id == row$person, ]
    if (row$grouping == "Participant + Local date")
      part <- part[format(part$date, "%d %b %Y") == row$period, ]
    if (run$minimum > 50) part <- part[part$date == as.Date(part$start, tz = zone) + 1, ]
    if (!nrow(part)) {
      stopifnot(row$status == "Excluded", is.na(row$value))
      next
    }
    direct <- withCallingHandlers({
      if (row$instance == "C") {
        LightLogR::threshold_for_duration(part[[variable]], part$Datetime,
          duration = paste(row$setting, "hours"), comparison = "above", epoch = "1 min")
      } else {
        as.numeric(LightLogR::duration_above_threshold(part[[variable]], part$Datetime,
          comparison = "above", threshold = row$setting, epoch = "1 min"), units = "minutes")
      }
    }, warning = function(w) stop(conditionMessage(w)), message = function(m) stop(conditionMessage(m)))
    if (is.na(direct)) {
      stopifnot(row$status == "Insufficient", is.na(row$value), nrow(part) < row$setting * 60)
    } else {
      stopifnot(isTRUE(all.equal(direct, row$value, tolerance = 1e-12)), row$used == nrow(part))
    }
  }
  invisible(TRUE)
}
compare_calls(first)
compare_calls(again)
for (target in c(12, 24)) {
  edge_specs <- settings
  edge_specs$setting[3] <- target
  edge <- run_metrics(base0, "MEDI", edge_specs)
  compare_calls(edge)
  if (target == 12) stopifnot(all(is.finite(edge$results$value)))
  if (target == 24) {
    complete <- subset(edge$results, instance == "C" & status == "Complete")
    stopifnot(nrow(complete) == 4, all(complete$value == 0),
              all(grepl("No positive level", complete$reason)),
              !grepl("A zero means", as.character(metric_results(edge, "all"))))
  }
}
for (pct in c(0, 49, 50, 51, 80, 100)) {
  at_boundary <- base0
  at_boundary$minimum <- pct
  tested <- run_metrics(at_boundary, "MEDI", settings)
  stopifnot(sum(tested$coverage$pass) == if (pct <= 50) 12 else 4)
}
normal <- base0
normal$minimum <- 80
by_person <- metric_basis(apply_metric_example(record0, "all", "person"))
for (name in c("MEDI", "LIGHT")) {
  compare_calls(run_metrics(base0, name, settings))
  compare_calls(run_metrics(base0, name, revised))
  stricter <- run_metrics(normal, name, settings)
  stopifnot(sum(stricter$results$status == "Excluded") == 24)
  compare_calls(stricter)
  compare_calls(run_metrics(by_person, name, settings))
  by_person$minimum <- 80
  compare_calls(run_metrics(by_person, name, settings))
  by_person$minimum <- 50
}
blocked <- run_metrics(base0, "AMB.LIGHT", settings)
stopifnot(all(blocked$results$status == "Unavailable"), all(is.na(blocked$results$value)))
mixed <- settings
mixed$pooled[2] <- TRUE
unsafe <- run_metrics(base0, "MEDI", mixed)
stopifnot(sum(unsafe$results$status == "Unavailable") == 1,
          all(unsafe$results$status[unsafe$results$instance == "A"] %in% c("Complete", "Observed only")))
single <- metric_basis(apply_metric_example(record0, people[2], "daily"))
compare_calls(run_metrics(single, "MEDI", mixed))
one_person <- metric_basis(apply_metric_example(record0, people[2], "person"))
for (pct in c(50, 80)) {
  one_person$minimum <- pct
  combined <- run_metrics(one_person, "MEDI", mixed)
  compare_calls(combined)
  durations <- if (pct == 50) c(70, 48) else c(44, 32)
  stopifnot(all(combined$results$value[1:2] == durations),
            identical(combined$results$grouping[1:2], c("Participant", "Pooled")))
  rendered <- as.character(metric_results(combined, "all"))
  caption <- paste("All bars use the same scale from 0 to", durations[1], "min")
  stopifnot(lengths(regmatches(rendered, gregexpr(caption, rendered, fixed = TRUE))) == 2L)
}
zeros <- settings
zeros$setting[c(1, 3)] <- c(0, 24)
zero_run <- run_metrics(single, "MEDI", zeros)
compare_calls(zero_run)
stopifnot(identical(subset(zero_run$results, recorded == 1440)$value, c(1440, 32, 0)))
target_only <- run_metrics(single, "MEDI", zeros[3, ])
compare_calls(target_only)
stopifnot(grepl("No positive level", as.character(metric_results(target_only, "all"))),
          !grepl("0 min means", as.character(metric_results(target_only, "all"))))
stopifnot(as.numeric(LightLogR::duration_above_threshold(c(249, 250, 251),
  original$Datetime[1:3], "above", 250, epoch = "1 min"), units = "minutes") == 2)

# Gaps, masked observations, a duplicate minute, and a unit conflict.
damaged <- base0
damaged$source$data$is.implicit[1] <- TRUE
damaged$source$data$MEDI[1000] <- NA_real_
damaged$source$data$Datetime[2500] <- damaged$source$data$Datetime[2499]
limited <- run_metrics(damaged, "MEDI", settings)$results
stopifnot(identical(limited$status[1:4], c("Excluded", "Observed only", "Unavailable", "Observed only")),
          limited$recorded[1] == 719, limited$used[2] == 1439, limited$value[4] == 22)
damaged <- base0
damaged$source$data <- damaged$source$data[-1200, ]
damaged$frame <- damaged$frame[-1200, ]
gap <- run_metrics(damaged, "MEDI", settings)$results
stopifnot(gap$used[2] == 1439, gap$status[2] == "Observed only")
damaged$valid_lux["MEDI"] <- FALSE
stopifnot(grepl("lux", metric_validation(damaged, "MEDI", settings)))

# An isolated test double checks condition routing without changing the app.
local({
  metric_catalogue <- metric_catalogue
  metric_catalogue$minutes$calculate <- function(data, setting) {
    if (setting == 250) {
      warning("test warning")
      message("test message")
      return(minutes_at_level(data, setting))
    }
    stop("test failure")
  }
  cell <- metric_cell
  environment(cell) <- environment()
  group <- metric_coverage(single, "MEDI")
  group <- group[group$measured == 1440, ]
  ok <- cell(group, settings[1, ], 50)
  failed <- cell(group, settings[2, ], 50)
  other <- cell(group, settings[3, ], 50)
  stopifnot(ok$value == 44, grepl("test warning", ok$diagnostic), grepl("test message", ok$diagnostic),
            failed$status == "Failed", grepl("test failure", failed$reason), is.na(failed$value),
            other$status == "Complete", !nzchar(other$diagnostic))
})

shiny::testServer(metrics_vision_server(record0), {
  session$setInputs(variable = "MEDI", view = "all", a = 250, b = 1000, hours = 13,
    times = TRUE, level = TRUE, name_A = "Level A", name_B = "Level B", name_C = "Target",
    group_A = "main", group_B = "main", group_C = "main", minimum = 50,
    selection = "all", grouping = "daily")
  stopifnot(is.null(last()), is.null(problem()))
  session$setInputs(calculate = 1L)
  saved <- last()
  session$setInputs(name_B = "Level A", b = 500, view = people[2])
  stopifnot(!is.null(problem()), identical(last(), saved), grepl("original settings", output$status$html),
            grepl("different name", output$status$html), !grepl("Calculate again", output$status$html))
  session$setInputs(calculate = 2L)
  stopifnot(identical(last(), saved))
  session$setInputs(name_B = "Level B", b = 1000)
  stopifnot(grepl("Calculation 1", output$status$html))
  session$setInputs(variable = "LIGHT", minimum = 80, selection = "empty")
  stopifnot(basis()$minimum == 50, nrow(basis()$frame) == 11520L, identical(last(), saved))
  session$setInputs(apply = 1L)
  stopifnot(grepl("No rows", problem()), grepl("No rows", output$status$html), identical(last(), saved))
  session$setInputs(selection = "all", apply = 2L, apply_minimum = 1L)
  session$setInputs(calculate = 3L)
  stopifnot(last()$number == 2L, last()$minimum == 80, last()$variable == "LIGHT",
            sum(last()$results$status == "Excluded") == 24, grepl("158 min", output$comparison$html))
  session$setInputs(times = FALSE, hours = 0)
  stopifnot(grepl("hours", problem()))
  session$setInputs(level = FALSE)
  stopifnot(grepl("question", problem()))
  session$setInputs(level = TRUE, hours = 6, calculate = 4L)
  session$setInputs(calculate = 5L)
  stopifnot(last()$number == 4L, nrow(last()$results) == 12, all(last()$results$instance == "C"))
})
cat("Passed direct values and conditions, eligibility, grouping, edits and recovery.\n")
