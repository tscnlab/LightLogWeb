# Run after verify.R or by itself. Assertions use public R interfaces and
# independent clock limits from the pinned IZTECH file.
source("dev/metrics-cards/verify.R")
make <- function(i, metric, value = 0, mode = "above", upper = NA_real_,
                 group = "default", name = "", variable = "MEDI") {
  card_spec(paste0("M", i), metric, name, value, "shared", "shared", variable, group,
            if (metric == "mder") "MEDI" else "", if (metric == "mder") "LIGHT" else "",
            mode, upper)
}
additional <- name_cards(rbind(
  make(1, "minutes", 250), make(2, "minutes", 1, "below"), make(3, "minutes", 1, "between", 10),
  make(4, "level", 6, "below"), make(5, "disparity"), make(6, "recorded"),
  make(7, "first", 1, "below"), make(8, "last", 1, "between", 10),
  make(9, "minutes", 250), make(10, "first", 1, "between", 10),
  make(11, "last", 1, "below"), make(12, "minutes", 250, "between", 1000)))
stopifnot(identical(additional$label[c(1, 2, 9)], c("TAT250", "TBT1", "TAT250 (M9)")),
          is.null(card_problem(base, additional)))
invalid <- additional
invalid$upper[3] <- invalid$setting[3]
stopifnot(grepl("upper level", card_problem(base, invalid)))
at_limit <- data.frame(Datetime = original$Datetime[1:6], reading = c(0, 1, 1, 9, 10, 11))
stopifnot(scalar_value(at_limit, make(1, "minutes", 1)) == 5,
          scalar_value(at_limit, make(2, "minutes", 1, "below")) == 3,
          scalar_value(at_limit, make(3, "minutes", 1, "between", 10)) == 3)
extra <- timed(additional)
check(extra)
print(subset(extra$results, person == people[2] & recorded == 1440)[, c("label", "value", "status")], digits = 9)
for (variable in c("MEDI", "LIGHT")) {
  s <- additional
  s$variable <- variable
  for (pct in c(50, 80)) {
    basis <- by_person
    basis$minimum <- pct
    s$group_mode <- "default"
    daily <- calculate_cards(basis, s)
    stopifnot(nrow(daily$results) == 144L)
    check(daily)
    s$group_mode <- "main"
    strict <- calculate_cards(basis, s)
    stopifnot(nrow(strict$results) == 48L)
    check(strict)
  }
}
direct_example <- function(run) {
  for (section in split(run$results, run$results$variable)) {
    section <- section[is.finite(section$value), ]
    if (!nrow(section)) next
    snippet <- card_example(run, section)$children[[2]]$children[[1]]$children[[1]]
    result <- eval(parse(text = snippet), envir = new.env())
    group <- if (all(section$pooled)) section else subset(section, person == people[2] & recorded == 1440)
    stopifnot(same(vapply(result, as.numeric, numeric(1)), group$value[match(names(result), group$instance)]))
  }
}
direct_example(extra)

# MLiT averages dated timestamps. A mean can lie between the one-minute
# measurements. Preserve the returned seconds in both tables and charts.
timing <- name_cards(rbind(
  make(1, "mean", 250), make(2, "mean", 1, "below"),
  make(3, "mean", 250, "between", 1000), make(4, "mean", 1e6)))
stopifnot(identical(timing$label[1:2], c("MLiT250", "MLiT≤1")))
midnight <- data.frame(Datetime = as.POSIXct(c("2025-01-01 23:59", "2025-01-02 00:00"), tz = zone),
                       reading = c(251, 255))
stopifnot(scalar_value(midnight, timing[1, ]) == as.numeric(as.POSIXct("2025-01-01 23:59:30", tz = zone)))
for (channel in c("MEDI", "LIGHT")) for (pct in c(50, 80)) {
  s <- timing
  s$variable <- channel
  for (group in c("default", "main")) {
    s$group_mode <- group
    basis <- by_person
    basis$minimum <- pct
    run <- calculate_cards(basis, s)
    check(run)
    none <- subset(run$results, instance == "M4")
    stopifnot(all(none$status %in% c("No match", "Excluded")), all(is.na(none$value)))
  }
}
mean_run <- calculate_cards(base, timing)
direct_example(mean_run)
one_day <- subset(mean_run$results, person == people[2] & recorded == 1440)
stopifnot(identical(vapply(1:3, function(i) result_label(one_day[i, ]), character(1)),
                    c("12:47:27", "04:51:24", "13:57:55")))
clock_view <- chart_model(mean_run, people[2], "M1", "M3")
stopifnot(identical(clock_view$points$x[!clock_view$points$partial], 12*3600 + 47*60 + 27),
          "12:47:27" %in% clock_view$points$x_label)
timing$group_mode <- "pool"
timing$pooled <- TRUE
stopifnot(all(calculate_cards(base, timing)$results$status == "Unavailable"))
one_record <- calculate_cards(single, timing)
check(one_record)
stopifnot(result_label(one_record$results[1, ]) == "08 Jan 06:31:12")
cat("First/mean/last, midnight, no match, chart labels and pooled dates passed.\n")

pooled_specs <- name_cards(rbind(additional, make(13, "mder"), make(14, "dose"), make(15, "cross")))
pooled_specs$pooled <- TRUE
pooled_specs$group_mode <- "pool"
for (pct in c(50, 80)) {
  basis <- base
  basis$minimum <- pct
  pooled <- calculate_cards(basis, pooled_specs)
  all <- pooled$results
  safe <- all$metric %in% c("minutes", "recorded", "mder", "level")
  stopifnot(all(is.finite(all$value[safe])), all(all$status[!safe] == "Unavailable"),
    all(grepl("single recording", all$reason[!safe])),
    all(all$unit[all$metric == "minutes"] == "person-min"))
  kept <- if (pct == 50) original else original[original$date == as.Date(original$start, tz = zone) + 1, ]
  stopifnot(all$value[1] == as.numeric(LightLogR::duration_above_threshold(kept$MEDI, kept$Datetime,
    "above", 250, epoch = "1 min"), units = "minutes"),
    all$value[6] == nrow(kept), all$value[13] == with(kept, median(MEDI[LIGHT > 0] / LIGHT[LIGHT > 0])))
  direct_example(pooled)
  expected_totals <- if (pct == 50) c(757, 505, 11520) else c(340, 223, 5760)
  stopifnot(same(all$value[c(1, 12, 6)], expected_totals))
  one <- chart_model(pooled, "all", "M1")
  bars <- ggplot2::ggplot_build(metric_chart(one, "histogram"))$data[[1]]
  stopifnot(sum(bars$count) == 1, grepl("one observation", chart_caption(one)))
}

# A one-count histogram must display a readable 1. Denser stacks must
# also include their actual maximum, independent of the automatic breaks.
for (person in c("all", people[2])) for (key in c("M1", "M3")) {
  view <- chart_model(baseline, person, key)
  graph <- ggplot2::ggplot_build(metric_chart(view, "histogram", pixels = 285))
  top <- max(graph$data[[1]]$y)
  ticks <- graph$layout$panel_params[[1]]$y$breaks
  stopifnot(0 %in% ticks, top %in% ticks, all(ticks == floor(ticks)),
            !grepl("..", chart_caption(view), fixed = TRUE))
}

# Join by group membership even if a card arrives in a different row order.
pairs <- chart_model(baseline, "all", "M1", "M2")
stopifnot(grepl("same card", chart_model(baseline, "all", "M1", "M1")$problem),
  nrow(pairs$points) == 12L, sum(pairs$points$partial) == 8,
  nrow(chart_model(baseline, "all", "M1", "M2", TRUE)$points) == 4,
  nrow(chart_model(baseline, people[2], "M1", "M2")$points) == 3,
  nrow(chart_model(baseline, "all", "M1", "M3")$points) == 4)
# The day label and the Dashboard cutoff answer different questions.
local({
  partial <- function(run) chart_model(run, "all", "M1")$rows$partial
  stricter <- base
  stricter$minimum <- 80
  excluded <- calculate_cards(stricter, specs[1:3, ])
  stopifnot(identical(partial(baseline), partial(excluded)),
            all(subset(baseline$results, recorded == 720 & metric == "minutes")$status == "Observed only"),
            all(subset(baseline$results, recorded == 720 & metric == "level")$status == "Insufficient"),
            all(subset(excluded$results, recorded == 720)$status == "Excluded"),
            grepl("8 partial days met the 50% minimum", as.character(card_results(baseline, "all"))))
  one <- single
  one$source$data$MEDI[1000] <- 0
  zeros <- calculate_cards(one, specs[1:2, ])
  one$source$data$is.implicit[1000] <- TRUE
  masked <- calculate_cards(one, specs[1:2, ])
  stopifnot(identical(partial(zeros), c(TRUE, FALSE, TRUE)), all(partial(masked)),
            all(masked$coverage$MEDI$pass), masked$coverage$MEDI$measured[2] == 1439L,
            !nrow(chart_model(masked, "all", "M1", "M2", TRUE)$points))
  off_grid <- single
  off_grid$source$data$Datetime[1000] <- off_grid$source$data$Datetime[1000] + 30
  invalid <- calculate_cards(off_grid, specs[1:2, ])
  stopifnot(all(subset(invalid$results, recorded == 1440)$status == "Unavailable"),
            nrow(chart_model(invalid, "all", "M1", "M2")$points) == 2L)
})
shuffled <- baseline
idx <- which(shuffled$results$instance == "M2")
shuffled$results[idx, ] <- shuffled$results[rev(idx), ]
stopifnot(identical(pairs$points, chart_model(shuffled, "all", "M1", "M2")$points))
shuffled$results$eligible_dates[idx[1]] <- "unrelated"
stopifnot(nrow(chart_model(shuffled, "all", "M1", "M2")$points) == 11)
modes <- calculate_cards(by_person, name_cards(rbind(make(1, "minutes", 250),
  make(2, "minutes", 250, group = "main"), make(3, "minutes", 250, group = "pool"))))
stopifnot(identical(as.integer(table(modes$results$instance)), c(12L, 4L, 1L)),
  grepl("different groups", chart_model(modes, "all", "M1", "M2")$problem),
  grepl("different groups", chart_model(modes, "all", "M1", "M3")$problem))
for (key in extra$specs$instance) {
  v <- chart_model(extra, "all", key)
  for (style in c("dots", "histogram")) {
    graph <- ggplot2::ggplot_build(metric_chart(v, style, dark = TRUE, pixels = 285))
    layer <- graph$data[[1]]
    if (style == "histogram") stopifnot(sum(layer$count) == nrow(v$points))
    else stopifnot(all(is.finite(layer$x)), all(is.finite(layer$y)))
  }
}
scatter <- ggplot2::ggplot_build(metric_chart(pairs, "scatter"))$data[[1]]
stopifnot(any(scatter$x == 44 & scatter$y == 32))
# Compare with the paired, unrounded result rows. Repeated coordinates
# contribute once per observation even though the plot draws a single symbol.
compare_fit <- function(v) {
  f <- scatter_fit(v)
  reference <- stats::lm(y ~ x, data = v$points)
  stopifnot(same(f$r, with(v$points, cor(x, y))),
            same(f$r_squared, summary(reference)$r.squared),
            same(f$line$x, range(v$points$x)),
            same(f$line$y, stats::predict(reference, data.frame(x = range(v$points$x)))))
  layer <- ggplot2::ggplot_build(metric_chart(v, "scatter", line = f$line))$data[[1]]
  stopifnot(same(layer$x, f$line$x), same(layer$y, f$line$y))
  cat(nrow(v$points), "pairs", fit_label(f), "\n")
}
complete_pairs <- chart_model(baseline, "all", "M1", "M2", TRUE)
compare_fit(pairs)
compare_fit(complete_pairs)
compare_fit(chart_model(baseline, "all", "M2", "M1"))
compare_fit(chart_model(shuffled, "all", "M1", "M2"))
compare_fit(chart_model(baseline, "all", "M1", "M3"))
stopifnot(is.null(scatter_fit(chart_model(baseline, "all", "M1"))),
          is.null(scatter_fit(chart_model(modes, "all", "M1", "M2"))),
          grepl("midnight", scatter_fit(clock_view)$reason))
local({
  v <- pairs
  v$points <- data.frame(x = c(1, 1, 2, 4), y = c(7, 7, 5, 6), window = "Complete")
  compare_fit(v)
  stopifnot(scatter_fit(v)$r < 0, !same(scatter_fit(v)$r, with(unique(v$points), cor(x, y))))
  v$points$y <- -v$points$x
  stopifnot(same(scatter_fit(v)$r, -1), same(scatter_fit(v)$r_squared, 1))
  for (n in 0:2) {
    small <- v
    small$points <- head(v$points, n)
    stopifnot(is.null(scatter_fit(small)$line))
  }
  for (axis in c("x", "y")) {
    fixed <- v
    fixed$points[[axis]] <- 0
    stopifnot(grepl("variation", scatter_fit(fixed)$reason), is.null(scatter_fit(fixed)$line))
  }
})
# A missing channel, no qualifying minute, an incomplete pair and a
# numeric zero must stay distinguishable on either axis, even after a swap.
limited_specs <- name_cards(rbind(
  make(1, "minutes", 250, variable = "AMB.LIGHT"), make(2, "minutes", 250),
  make(3, "first", 1e6), make(4, "mder"), make(5, "mder"), make(6, "recorded"),
  make(7, "level", 24), make(8, "level", 6, "below"), make(9, "dose"), make(10, "disparity")))
limited_specs$denominator[4] <- ""
limited <- calculate_cards(base, limited_specs)
for (x in limited_specs$instance) {
  single_view <- chart_model(limited, "all", x)
  if (x %in% c("M1", "M3", "M4"))
    stopifnot(!nrow(single_view$points), grepl("No eligible", chart_caption(single_view)))
  if (x == "M7") stopifnot(nrow(single_view$points) == 4, all(single_view$points$x == 0))
  for (y in setdiff(limited_specs$instance, x)) {
    v <- chart_model(limited, "all", x, y)
    stopifnot(nrow(v$rows) == 12, !anyNA(v$rows$why),
              !grepl("NA ", chart_caption(v)), all(is.finite(v$points$x)), all(is.finite(v$points$y)))
  }
}
# Use the real Shiny bindings and observe the messages sent to the Y input.
# A response to an X edit must never send a delayed replacement for Y.
local({
  sent <- new.env()
  sent$y <- list()
  probe <- shiny::MockShinySession$new()
  probe$sendInputMessage <- function(inputId, message) {
    if (identical(inputId, "y")) sent$y <- c(sent$y, list(message))
  }
  shiny::testServer(function(input, output, session) {
    run <- shiny::reactiveVal(baseline)
    plot <- metric_chart_server("plot", run, function() "all", function() FALSE)
  }, {
    session$setInputs("plot-mode" = "scatter", "plot-x" = "M1", "plot-y" = "M2")
    stopifnot(length(sent$y) == 1L, sent$y[[1]]$value == "M2",
              is.null(plot$line()), identical(plot$fit(), scatter_fit(pairs)))
    session$setInputs("plot-regression" = TRUE, "plot-full" = TRUE)
    stopifnot(identical(plot$line(), scatter_fit(complete_pairs)$line))
    session$setInputs("plot-mode" = "distribution")
    stopifnot(is.null(plot$line()), is.null(plot$fit()))
    session$setInputs("plot-mode" = "scatter", "plot-full" = FALSE)
    stopifnot(identical(plot$line(), scatter_fit(pairs)$line))
    session$setInputs("plot-x" = "M2")
    stopifnot(grepl("same card", plot$model()$problem), is.null(plot$line()))
    session$setInputs("plot-y" = "M3")
    stopifnot(length(sent$y) == 1L, plot$model()$a$instance == "M2",
              plot$model()$b$instance == "M3", nrow(plot$model()$points) == 4L)
    run(second)
    session$flushReact()
    stopifnot(length(sent$y) == 2L, sent$y[[2]]$value == "M3", nrow(plot$model()$points) == 12L)
    run(list(specs = baseline$specs[1, ], results = baseline$results[baseline$results$instance == "M1", ]))
    session$flushReact()
    stopifnot(grepl("second metric", plot$model()$problem))
  }, session = probe)
})
print(table(pairs$points$window))
cat("Scalar options, pool safeguards, generated examples, stable joins and chart counts passed.\n")
