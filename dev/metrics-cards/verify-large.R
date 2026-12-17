# Run at the repository root with Rscript --vanilla dev/metrics-cards/verify-large.R.
source("dev/metrics-cards/app.R")
cat(metric_build(), R.version.string, iztech_file, iztech_hash, "\n")
for (pkg in c("LightLogR", "shiny", "bslib", "dplyr", "ggplot2"))
  cat(pkg, as.character(packageVersion(pkg)), "\n")
record <- metric_record(six_days = TRUE)
basis <- metric_basis(record)
zone <- "Europe/Istanbul"
raw <- dplyr::ungroup(readRDS(iztech_file)) |>
  dplyr::mutate(day = as.Date(Datetime, tz = zone))
eligible <- raw |>
  dplyr::summarise(
    days = dplyr::n_distinct(day), minutes = dplyr::n(),
    valid = all(is.finite(MEDI), MEDI >= 0, is.finite(LIGHT), LIGHT >= 0, !is.implicit),
    regular = all(diff(as.numeric(Datetime)) == 60),
    files = dplyr::n_distinct(file.name), .by = Id) |>
  dplyr::filter(days == 6L, minutes == 8640L, valid, regular, files == 1L) |>
  dplyr::arrange(Id)
ids <- head(eligible$Id, 10)
sample <- dplyr::filter(raw, Id %in% ids)
days <- sample |> dplyr::count(Id, day)
stopifnot(length(ids) == 10, identical(ids, record$source_manifest$details$participants),
  nrow(days) == 60L, all(days$n == 1440L), all(is.na(sample$AMB.LIGHT)),
  all(basis$valid_lux), basis$six_days, identical(basis$source$data$Id, sample$Id),
  identical(basis$source$data$Datetime, sample$Datetime),
  identical(basis$source$data$MEDI, sample$MEDI), identical(basis$source$data$LIGHT, sample$LIGHT))
print(days |> dplyr::summarise(start = min(day), end = max(day), minutes = sum(n), .by = Id))
specs <- name_cards(dplyr::bind_rows(lapply(initial_cards, function(card) {
  card_spec(card$id, card$type, "", card$setting, "shared", "shared", "MEDI", "default")
})))
print(system.time(run <- calculate_cards(basis, specs)))
print(system.time(again <- calculate_cards(basis, specs)))
results <- run$results
stopifnot(identical(run, again), nrow(results) == 180L, all(results$status == "Complete"),
  all(is.finite(results$value)), all(results$diagnostic == ""), all(results$recorded == 1440))
# Independently calculate daily values first, then aggregate by participant.
direct <- withCallingHandlers(
  sample |> dplyr::summarise(
    M1 = as.numeric(LightLogR::duration_above_threshold(MEDI, Datetime, "above", 250, epoch = "1 min"), units = "minutes"),
    M2 = as.numeric(LightLogR::duration_above_threshold(MEDI, Datetime, "above", 1000, epoch = "1 min"), units = "minutes"),
    M3 = LightLogR::threshold_for_duration(MEDI, Datetime, "13 hours", "above", epoch = "1 min"),
    .by = c(Id, day)),
  warning = function(w) stop(conditionMessage(w)))
reference <- direct |> dplyr::summarise(dplyr::across(M1:M3, mean), .by = Id)
print(reference)
same <- function(x, y) isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = 1e-12))
summary_rows <- daily_means(results)
stopifnot(mean_controls(results) == "weight", same(summary_rows$overall$value, summary_rows$overall$by_day))
for (id in specs$instance) {
  values <- results[results$instance == id, ]
  person <- summary_rows$people[summary_rows$people$instance == id, ]
  idx <- match(paste(direct$Id, format(direct$day, "%d %b %Y")), paste(values$person, values$period))
  stopifnot(!anyNA(idx), same(direct[[id]], values$value[idx]), all(person$available == 6),
    same(reference[[id]], person$value[match(reference$Id, person$person)]),
    same(mean(reference[[id]]), summary_rows$overall$value[summary_rows$overall$instance == id]))
}
print(summary_rows$overall)
snippet <- card_example(run, results)$children[[2]]$children[[1]]$children[[1]]
example <- eval(parse(text = snippet), new.env())
stopifnot(same(unlist(example), unlist(direct[1L, specs$instance])))
print(system.time(html <- as.character(card_results(run, "all"))))
stopifnot(length(gregexpr('class="sum-fold action-button"', html, fixed = TRUE)[[1]]) == 11,
  grepl("10 people · 60 days", html, fixed = TRUE),
  grepl("S002 · Daily mean", as.character(card_results(run, ids[1])), fixed = TRUE))
for (y in c("M2", "M3")) {
  view <- chart_model(run, "all", "M1", y)
  fit <- scatter_fit(view)
  model <- stats::lm(direct[[y]] ~ direct$M1)
  stopifnot(nrow(view$points) == 60L, same(stats::cor(direct$M1, direct[[y]]), fit$r),
    same(summary(model)$r.squared, fit$r_squared),
    grepl(fit_label(fit), as.character(scatter_legend(view, fit, FALSE)), fixed = TRUE),
    nrow(chart_model(run, ids[1], "M1", y)$points) == 6L)
  cat("M1 vs", y, fit_label(fit), "\n")
}
stopifnot(is.null(scatter_legend(chart_model(run, "all", "M1"), NULL, FALSE)))
# Unequal valid-day counts, a true zero, a missing participant, and a
# warning. Test copies only. No imputation or calendar-time averaging.
trial <- results[results$instance == "M1", ]
trial$value <- NA_real_
trial$value[trial$person == ids[1]] <- 0
trial$value[which(trial$person == ids[2])[1]] <- 10
trial$diagnostic[1] <- "Test warning"
trial$recorded[1] <- 720L
overall <- daily_means(trial)$overall
stopifnot(overall$value == 5, overall$available == 7, overall$contributors == 2,
  overall$warnings == 1, overall$partial == 1,
  same(overall$by_day, 10 / 7),
  grepl("2/10 people", as.character(metric_comparison(trial, 10, "Minutes", run$minimum)), fixed = TRUE))
timing <- calculate_cards(basis, name_cards(card_spec("M4", "first", "", 250, "shared", "shared", "MEDI", "default")))
clocks <- daily_means(timing$results)
stopifnot(all(is.finite(clocks$people$value) == (clocks$people$available > 0)), is.finite(clocks$overall$value),
  clocks$overall$available == sum(direct$M1 > 0),
  grepl("circular mean", as.character(metric_comparison(timing$results, 1, "First time", run$minimum))))
# Mixed groups and measurement roles keep separate denominators. An empty
# channel must never provide an apparent zero, or affect the other cards.
mix <- name_cards(rbind(
  card_spec("M1", "minutes", "", 250, "shared", "shared", "MEDI", "default"),
  card_spec("M2", "minutes", "", 1000, "shared", "main", "MEDI", "default"),
  card_spec("M3", "minutes", "", 250, "shared", "pool", "MEDI", "default"),
  card_spec("M4", "minutes", "", 250, "AMB.LIGHT", "shared", "MEDI", "default"),
  card_spec("M5", "mder", "", 0, "shared", "shared", "MEDI", "default", "MEDI", "LIGHT")))
mixed <- calculate_cards(metric_basis(apply_metric_example(record, "all", "person")), mix)
mixed_html <- withCallingHandlers(as.character(card_results(mixed, "all")),
  warning = function(w) stop(conditionMessage(w)))
defined <- sample |>
  dplyr::summarise(ratio = median(MEDI[LIGHT > 0] / LIGHT[LIGHT > 0]), .by = c(Id, day)) |>
  dplyr::summarise(average = mean(ratio), .by = Id)
ratio <- daily_means(subset(mixed$results, instance == "M5"))
missing <- daily_means(subset(mixed$results, instance == "M4"))
stopifnot(identical(as.integer(table(mixed$results$instance)), c(60L, 10L, 1L, 60L, 60L)),
  same(ratio$overall$value, mean(defined$average)), missing$overall$available == 0L,
  is.na(missing$overall$value), grepl("No usable readings", mixed_html, fixed = TRUE),
  length(gregexpr('class="sum-fold action-button"', mixed_html, fixed = TRUE)[[1]]) == 35L,
  same(subset(mixed$results, instance == "M3")$value, sum(direct$M1)),
  same(daily_means(subset(mixed$results, instance == "M1"))$overall$value, mean(direct$M1)))
cat("Mixed groups, pooled duration, absent channel and daily MDER medians passed.\n")
available <- pair_dates(unique(mixed$pairs[c("Id", "date")]))
stopifnot(length(available) == 60L, all(table(pair_hours(mixed$pairs)) == 60L),
          length(unique(pair_hours(mixed$pairs))) == 1440L,
          grepl("23:59", as.character(minute_table(mixed$pairs, "23:00", tail(available, 1))), fixed = TRUE))
short <- calculate_cards(metric_basis(metric_record()), mix[mix$instance == "M5", ])
dates <- pair_dates(unique(short$pairs[c("Id", "date")]))
short_hours <- function(day) unique(pair_hours(short$pairs[pair_dates(short$pairs) == day, ]))
stopifnot(length(dates) == 12L,
          identical(short_hours(dates[1]), paste(dates[1], "·", sprintf("%02d:00", 12:23))),
          identical(short_hours(dates[3]), paste(dates[3], "·", sprintf("%02d:00", 0:11))))
one <- metric_basis(apply_metric_example(record, ids[10], "daily"))
empty <- metric_basis(apply_metric_example(record, "empty", "daily"))
stopifnot(nrow(one$frame) == 8640L, one$six_days, nrow(empty$frame) == 0L)
cat("Six-day fixture, daily calls, participant and overall means, labels, filters, clocks and fits passed.\n")
