# R-only, explicitly synthetic example. No connection to the real prepared data.
gv_recipe_source <- function() {
  time <- seq(as.POSIXct("2026-01-05 00:00:00", tz = "UTC"), by = "min", length.out = 2880L)
  data.frame(Id = "Example participant", Datetime = time,
    day = as.Date(time, tz = "UTC"), hour = format(time, "%Y-%m-%d %H:00", tz = "UTC"),
    present = ifelse(as.Date(time, tz = "UTC") == as.Date("2026-01-06"),
      as.integer(format(time, "%M")) < 30L,
      format(time, "%H") != "02" | as.integer(format(time, "%M")) < 29L))
}
gv_recipe_names <- c(hourly = "Group by participant + date + hour",
  coverage = "Keep groups meeting coverage", daily = "Remove hour; keep participant + date")
gv_recipe_orders <- list(c("hourly", "coverage", "daily"), c("hourly", "daily", "coverage"),
  c("coverage", "hourly", "daily"), c("coverage", "daily", "hourly"),
  c("daily", "hourly", "coverage"), c("daily", "coverage", "hourly"))
gv_recipe_id <- function(order, threshold) paste(c(order, threshold), collapse = "|")
gv_recipe_record <- function(order, threshold) {
  stopifnot(setequal(order, names(gv_recipe_names)), length(order) == 3L,
    threshold %in% c(50, 80, 100))
  data <- gv_recipe_source()
  original <- data
  scope <- "daily"
  stages <- list()
  for (i in seq_along(order)) {
    step <- order[i]; before <- nrow(data); failed <- 0L
    if (step == "hourly") scope <- "hourly"
    if (step == "daily") scope <- "daily"
    keys <- if (scope == "hourly") c("Id", "day", "hour") else c("Id", "day")
    if (step == "coverage") {
      counts <- data |> dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
        dplyr::summarise(recorded_minutes = sum(present), .groups = "drop")
      expected <- if (scope == "hourly") 60 else 1440
      failed <- sum(counts$recorded_minutes / expected * 100 < threshold)
      pass <- counts[counts$recorded_minutes / expected * 100 >= threshold, keys, drop = FALSE]
      data <- dplyr::semi_join(data, pass, by = keys)
    }
    stages[[i]] <- data.frame(Step = i, Action = unname(gv_recipe_names[step]),
      Scope = if (scope == "hourly") "Participant + date + hour" else "Participant + date",
      Groups = nrow(unique(data[keys])), Rows = nrow(data),
      `Rows removed` = before - nrow(data), `Groups failed` = failed, check.names = FALSE)
  }
  # Final daily coverage keeps the original intended full-day denominator.
  days <- original |> dplyr::distinct(Id, day)
  observed <- data |> dplyr::group_by(Id, day) |>
    dplyr::summarise(rows = dplyr::n(), recorded_minutes = sum(present), .groups = "drop")
  daily <- dplyr::left_join(days, observed, by = c("Id", "day"))
  daily$rows[is.na(daily$rows)] <- 0L
  daily$recorded_minutes[is.na(daily$recorded_minutes)] <- 0L
  daily$coverage <- daily$recorded_minutes / 1440
  list(order = order, threshold = threshold, stages = do.call(rbind, stages),
    rows = nrow(data), removed = nrow(original) - nrow(data), scope = scope,
    recorded_minutes = sum(data$present), daily = daily)
}
