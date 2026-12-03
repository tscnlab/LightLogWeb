source("dev/workbench-final/app.R")
records <- m10_final_fixtures()
model <- function(i) {
  basis <- visualization_basis(grouping_initialize_record(records[[i]]))
  list(basis = basis, x = visualization_observations(basis, visualization_slots(basis), "MEDI"))
}
initial <- model(1)
selected <- subset(initial$x, file <= 4L)
stopifnot(nrow(selected) == 34560L, length(unique(selected$file)) == 4L,
  nrow(unique(selected[c("file", "date")])) == 24L, all(is.finite(selected$value)))
four_days <- unique(selected[c("group", "date")])
whole <- visualization_distributions(selected, four_days, 0, 86400)
morning <- visualization_distributions(selected, four_days, 6 * 3600, 4 * 3600)
first_three <- visualization_group_window(four_days, unique(selected$group), "first")
first_mornings <- visualization_distributions(selected, first_three, 6 * 3600, 4 * 3600)
stopifnot(identical(whole$n, c(10080L, 8640L, 8640L, 7200L)),
  identical(morning$n, c(1680L, 1440L, 1440L, 1200L)), all(first_mornings$n == 720L))
timing <- system.time(full <- model(7))
stopifnot(length(full$basis$files) == 17L, nrow(full$x) == 151200L,
  identical(full$basis$zone, "Europe/Istanbul"), all(full$x$epoch == 60))
cells <- visualization_bins(full$x, 3600)
dates <- dplyr::summarise(selected, first = min(.data$date), last = max(.data$date),
  observations = sum(is.finite(.data$value)), .by = "file")
dates$recording <- initial$basis$files[dates$file]
print(dates, row.names = FALSE)
cat("Full snapshot basis and native slots:", timing[["elapsed"]], "seconds;", nrow(cells), "hourly group cells.\n")
dar <- model(3)
gap <- visualization_gaps(dar$x, dar$basis$data)
stopifnot(nrow(gap$missing) == 1L, gap$missing$date == as.Date("2025-01-08"), gap$missing$second == 43500)
mixed <- model(2)
stopifnot(identical(sort(unique(mixed$x$epoch)), c(10,30)))
cat("R", as.character(getRversion()), "\n")
print(vapply(c("shiny", "LightLogR", "ggplot2", "dplyr", "scales"), function(p) as.character(packageVersion(p)), ""))
cat(m10_final_build(), "\n")
