# Run at the repository root with Rscript --vanilla dev/metrics-cards/verify-partial.R.
source("dev/metrics-cards/app.R")
suppressPackageStartupMessages(library(dplyr))
cat(metric_build(), R.version.string, iztech_file, iztech_hash, "\n")
for (pkg in c("LightLogR", "shiny", "bslib", "dplyr"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")
options(warn = 2)
record <- metric_record(six_days = TRUE, partial = TRUE)
basis <- metric_basis(record)
ids <- sprintf("IZTECH_S%03d", c(2:3, 5:8, 10:13))
zone <- "Europe/Istanbul"
# Independently select the same minutes by index in the original recordings.
original <- readRDS(iztech_file) |>
  ungroup() |>
  filter(Id %in% ids) |>
  mutate(index = row_number(), day = as.Date(Datetime, tz = zone), .by = Id)
observed <- original |>
  filter(Id != ids[1] | between(index, 361, 8640 - 240),
         Id != ids[2] | between(index, 121, 8640 - 480),
         Id != ids[3] | between(index, 289, 8640 - 289))
days <- observed |>
  summarise(minutes = n(), coverage = 100 * minutes / 1440, .by = c(Id, day))
stopifnot(basis$minimum == 80, all(basis$valid_lux), nrow(original) == 86400,
  nrow(days) == 60, sum(days$minutes == 1440) == 54, sum(days$coverage < 80) == 3,
  sum(days$coverage == 80) == 1, sum(days$coverage > 80 & days$coverage < 100) == 2,
  !any(observed$is.implicit), all(is.finite(observed$MEDI)), all(is.finite(observed$LIGHT)),
  all(vapply(split(observed$Datetime, observed$Id), function(t) all(diff(as.numeric(t)) == 60), logical(1))),
  identical(observed$Id, basis$source$data$Id), identical(observed$Datetime, basis$source$data$Datetime),
  identical(observed$MEDI, basis$source$data$MEDI), identical(observed$LIGHT, basis$source$data$LIGHT))
cat(nrow(observed), "remaining minutes\n")
specs <- name_cards(bind_rows(lapply(initial_cards, function(card)
  card_spec(card$id, card$type, "", card$setting, "shared", "shared", "MEDI", "default"))))
print(system.time(run <- calculate_cards(basis, specs)))
print(system.time(again <- calculate_cards(basis, specs)))
stopifnot(identical(run, again), all(run$results$diagnostic == ""))
checked <- run$coverage$MEDI
stopifnot(!any(checked$invalid), identical(checked$pass, days$minutes >= 1152))
direct <- observed |>
  semi_join(filter(days, coverage >= 80), by = c("Id", "day")) |>
  summarise(
    M1 = as.numeric(LightLogR::duration_above_threshold(MEDI, Datetime, "above", 250, epoch = "1 min"), units = "minutes"),
    M2 = as.numeric(LightLogR::duration_above_threshold(MEDI, Datetime, "above", 1000, epoch = "1 min"), units = "minutes"),
    M3 = LightLogR::threshold_for_duration(MEDI, Datetime, "13 hours", "above", epoch = "1 min"),
    .by = c(Id, day))
reference <- direct |> summarise(across(M1:M3, mean), .by = Id)
full_direct <- direct |> semi_join(filter(days, minutes == 1440L), by = c("Id", "day"))
full_reference <- full_direct |> summarise(across(M1:M3, mean), .by = Id)
print(left_join(days, direct, by = c("Id", "day")) |> filter(minutes < 1440))
means <- daily_means(run$results)
full <- daily_means(run$results, complete_only = TRUE)
print(means$overall)
print(head(reference, 3))
print(full$overall)
print(head(full_reference, 3))
same <- function(x, y) isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = 1e-12))
for (id in specs$instance) {
  result <- subset(run$results, instance == id)
  people_rows <- subset(means$people, instance == id)
  complete_rows <- subset(full$people, instance == id)
  idx <- match(paste(direct$Id, format(direct$day, "%d %b %Y")), paste(result$person, result$period))
  stopifnot(!anyNA(idx), sum(result$status == "Observed only") == 3,
    sum(result$status == "Excluded") == 3, all(is.na(result$value[result$status == "Excluded"])),
    same(direct[[id]], result$value[idx]),
    same(reference[[id]], people_rows$value[match(reference$Id, people_rows$person)]),
    same(mean(reference[[id]]), subset(means$overall, instance == id)$value),
    same(mean(direct[[id]]), subset(means$overall, instance == id)$by_day),
    same(full_reference[[id]], complete_rows$value[match(full_reference$Id, complete_rows$person)]),
    same(mean(full_direct[[id]]), subset(full$overall, instance == id)$by_day),
    same(mean(full_reference[[id]]), subset(full$overall, instance == id)$value))
}
print(direct |> filter(Id == ids[1]) |> select(day, M2))
print(direct |> slice_max(M1, n = 1))
stopifnot(all(means$overall$available == 57), all(means$overall$partial == 3),
  identical(run, again), mean_controls(run$results) == "both",
  mean_controls(subset(run$results, person == ids[1])) == "complete",
  mean_controls(run$results, ids[1]) == "complete", mean_controls(run$results, ids[4]) == "none",
  same(max(direct$M1, direct$M2), max(run$results$value[run$results$unit == "min"], na.rm = TRUE)),
  all(full$overall$available == 54), all(full$overall$days == 60),
  all(full$overall$partial == 0), all(full$overall$skipped == 3), all(full$overall$contributors == 10),
  all(full$people$available[full$people$person == ids[1]] == 4),
  nrow(chart_model(run, "all", "M1", "M2")$points) == 57,
  nrow(chart_model(run, "all", "M1", "M2", full = TRUE)$points) == 54)
# Someone with only partial values drops out of the mean. A measured zero still counts.
trial <- subset(run$results, instance == "M1")
trial$value <- NA_real_
trial$value[trial$person == ids[1] & trial$recorded == 1200] <- 18
trial$value[trial$person == ids[2] & trial$recorded == 1440] <- 0
kept <- daily_means(trial, complete_only = TRUE)
stopifnot(daily_means(trial)$overall$value == 9, daily_means(trial)$overall$by_day == 18 / 5,
  kept$overall$value == 0, kept$overall$by_day == 0,
  kept$overall$contributors == 1, kept$overall$available == 4, kept$overall$skipped == 1,
  is.na(kept$people$value[kept$people$person == ids[1]]),
  grepl("No complete results", as.character(metric_comparison(trial, 18, "Minutes", run$minimum))))
# A stricter metric can be missing on dates that contribute to another card.
unequal <- run$results
unequal$value[unequal$instance == "M3" & unequal$person == ids[1]] <- NA_real_
separate <- daily_means(unequal)$overall
stopifnot(same(separate$by_day, c(mean(direct$M1), mean(direct$M2), mean(direct$M3[direct$Id != ids[1]]))),
  same(separate$available, c(57, 57, 52)), same(separate$contributors, c(10, 10, 9)))
clock <- calculate_cards(basis, name_cards(card_spec("M4", "first", "", 250, "shared", "shared", "MEDI", "default")))
stopifnot(mean_controls(clock$results) == "both", is.finite(daily_means(clock$results)$overall$by_day),
  daily_means(clock$results)$overall$available > daily_means(clock$results, TRUE)$overall$available)
# Reference from observed matching minutes. The coverage rule is applied
# independently before the optional display filter. No match contributes no time.
first_match <- observed |>
  inner_join(days, by = c("Id", "day")) |>
  filter(minutes >= 1152, MEDI >= 250) |>
  summarise(seconds = as.numeric(hms::as_hms(min(Datetime))), .by = c(Id, day, minutes))
direction <- function(seconds) {
  a <- 2 * pi * seconds / 86400
  (atan2(mean(sin(a)), mean(cos(a))) %% (2 * pi)) * 86400 / (2 * pi)
}
for (complete_only in c(FALSE, TRUE)) {
  matches <- filter(first_match, !complete_only | minutes == 1440)
  reference_times <- summarise(matches, time = direction(seconds), .by = Id)
  checked_times <- daily_means(clock$results, complete_only)$overall
  stopifnot(checked_times$available == nrow(matches),
    checked_times$contributors == nrow(reference_times),
    same(checked_times$value, direction(reference_times$time)),
    same(checked_times$by_day, direction(matches$seconds)))
  print(checked_times)
}
# The single-person view also averages clock results, so an eligible
# partial with a match can be left out even on a clock-only page.
person <- subset(run$results, person == ids[1])
clock_person <- subset(clock$results, person == ids[1])
person_page <- as.character(card_results(run, ids[1]))
stopifnot(mean_controls(clock$results, ids[1]) == "complete",
  person_means(clock_person)$available == 5,
  person_means(clock_person, complete_only = TRUE)$available == 4,
  same(person_means(person)$value, unlist(reference[1, specs$instance])),
  same(person_means(person, complete_only = TRUE)$value, unlist(full_reference[1, specs$instance])),
  grepl("S002 · Daily mean", person_page), grepl("5/6 days · 1 partial included", person_page),
  grepl("4/6 days · 1 partial omitted", person_page), grepl("Left out of means", person_page),
  !grepl("input.mean_weight", person_page, fixed = TRUE))
edges <- subset(clock_person, recorded < 1440)
edge_page <- as.character(metric_comparison(edges, 1, "Clock times", 80))
stopifnot(grepl("No complete results", edge_page), grepl("0/2 days", edge_page),
  regexpr("mc-overall", edge_page) < regexpr("Daily results", edge_page))
for (other in list("M2", NULL)) {
  shown <- chart_model(run, "all", "M1", other)
  hidden <- chart_model(run, "all", "M1", other, full = TRUE)
  one <- chart_model(run, ids[1], "M1", other, full = TRUE)
  stopifnot(!grepl("hidden", chart_caption(shown)),
    grepl("3 partial days hidden. 3 unavailable", chart_caption(hidden), fixed = TRUE),
    grepl("1 partial day hidden. 1 unavailable", chart_caption(one), fixed = TRUE))
}
page <- as.character(card_results(run, "all"))
stopifnot(!grepl("were shortened|pass coverage", page))
stopifnot(all(vapply(c("19 h 12 min of 24 h · 80%", "19 h 11 min of 24 h · 79.9%",
  "3 partial days met the 80% minimum", "3 partial days fell below it", "Bar scale · 0 to 485 min",
  "18 h of 24 h · 75%", "20 h of 24 h · 83.3%", "57/60 days", "Below the 80% daily minimum.",
  "54/60 days", "3 partial omitted", "4/6 days", "1 partial omitted", "Left out of means"),
  function(label) grepl(label, page, fixed = TRUE), logical(1))))
example <- function(run, results) {
  code <- card_example(run, results)$children[[2]]$children[[1]]$children[[1]]
  unlist(eval(parse(text = code), new.env()))
}
stopifnot(same(example(run, run$results), unlist(direct[1, specs$instance])),
  same(example(run, subset(run$results, person == ids[10])), unlist(filter(direct, Id == ids[10])[1, specs$instance])))
pooled <- calculate_cards(basis, name_cards(card_spec("M1", "minutes", "", 250, "shared", "pool", "MEDI", "default")))
stopifnot(mean_controls(pooled$results) == "none",
  grepl("Pooled result", as.character(card_results(pooled, ids[1]))),
  same(example(pooled, pooled$results), sum(direct$M1)), same(pooled$results$value, sum(direct$M1)))
mder <- calculate_cards(basis, name_cards(card_spec("M4", "mder", "", 0, "shared", "shared", "MEDI", "default", "MEDI", "LIGHT")))
ratios <- observed |>
  semi_join(filter(days, minutes == 1440L), by = c("Id", "day")) |>
  summarise(daily = median(MEDI[LIGHT > 0] / LIGHT[LIGHT > 0]), .by = c(Id, day))
ratio_by_person <- summarise(ratios, average = mean(daily), .by = Id)
stopifnot(mean_controls(mder$results) == "both",
  same(daily_means(mder$results, TRUE)$overall$value, mean(ratio_by_person$average)),
  same(daily_means(mder$results, TRUE)$overall$by_day, mean(ratios$daily)))
missing <- as.character(minute_table(mder$pairs, "00:00", "S005 · 21 Jan 2025"))
part <- as.character(minute_table(mder$pairs, "04:00", "S005 · 21 Jan 2025"))
stopifnot(grepl("No recording", missing), grepl("04:48", missing), grepl("04:48", part), !grepl("04:47", part))
for (threshold in c(50, 100)) {
  record$analysis_settings$daily_coverage_percent <- threshold
  other <- calculate_cards(metric_basis(record), specs[1, ])
  stopifnot(sum(is.finite(other$results$value)) == if (threshold == 50) 60 else 54,
    mean_controls(other$results) == if (threshold == 50) "both" else "weight",
    grepl(if (threshold == 50) "6 partial days met the 50% minimum" else
      "6 partial days fell below the 100% minimum", as.character(card_results(other, "all")), fixed = TRUE),
    same(daily_means(other$results, TRUE)$overall$value, mean(full_reference$M1)))
}
cat("Partial dates, boundary, both weighting methods, examples, charts, MDER and changing the minimum passed.\n")
