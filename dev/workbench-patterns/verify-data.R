source("dev/workbench-patterns/app.R")
records <- m10_patterns_fixtures()
model <- function(i) {
  b <- visualization_basis(grouping_initialize_record(records[[i]]))
  list(b = b, o = visualization_observations(b, visualization_slots(b), "MEDI"))
}
initial <- model(1)
selected <- initial$o[initial$o$file <= 4L,]
stopifnot(nrow(selected) == 34560, nrow(unique(selected[c("file","date")])) == 24)
cells <- visualization_bins(selected,3600)
dist <- visualization_distributions(selected,cells,43200,3600)
noon <- selected[selected$second >= 43200 & selected$second < 46800,]
groups <- split(noon$value,noon$group)
stopifnot(all(dist$n == lengths(groups)), all(dist$midpoint == vapply(groups,median,0.0)))
print(dist[c("group","dates","n","midpoint")], row.names = FALSE)
whole <- visualization_distributions(selected,cells,0,86400)
morning <- visualization_distributions(selected,cells,6*3600,4*3600)
stopifnot(identical(whole$n, c(10080L,8640L,8640L,7200L)),
  identical(morning$n, c(1680L,1440L,1440L,1200L)))
print(data.frame(group = whole$group, whole_day = whole$n, six_to_ten = morning$n))
five <- model(3)
g <- visualization_gaps(five$o, five$b$data)
stopifnot(g$epoch == 300, max(g$timing$spacing,na.rm=TRUE) == 600, nrow(g$missing) == 1,
  g$missing$second == 43500, g$missing$date == as.Date("2025-01-08"),
  !visualization_gaps(model(4)$o,model(4)$b$data)$regular)
solar <- model(5)
timestamp <- as.POSIXct("2025-01-24 00:00", tz = solar$b$zone)
pair <- visualization_pattern_panels(solar$o, TRUE, "check")
stopifnot(identical(sort(pair$x[pair$instant == timestamp]), c(0,86400)),
  all(solar$b$data$STATE == 0), nrow(solar$b$data) == 7200, records[[5]]$revision == 1L)
expected <- LightLogR::add_photoperiod(solar$b$data["Datetime"],c(38.3,26.6),solarDep = 0)
stopifnot(identical(solar$b$data$photoperiod.state,expected$photoperiod.state))
timeline <- visualization_pattern_panels(solar$o,FALSE,"source")
layers <- visualization_plot_overlays(timeline,solar$b,"photoperiod.state","STATE",FALSE)
public_plot <- LightLogR::gg_photoperiod(LightLogR::gg_days(solar$b$data))
rects <- ggplot2::ggplot_build(public_plot)@data[1:2]
night <- function(left,right) {
  Reduce(`|`, Map(function(a,b) timeline$x >= a & timeline$x < b, left, right))
}
from_package <- dplyr::bind_rows(rects)
stopifnot(identical(night(layers$night$left,layers$night$right),night(from_package$xmin,from_package$xmax)),
  identical(night(layers$night$left,layers$night$right),tolower(as.character(expected$photoperiod.state)) == "night"),
  all(from_package$ymin == -Inf),all(from_package$ymax == Inf),all(from_package$alpha == .2),
  identical(layers$states$level,"0"))
print(table(solar$b$data$photoperiod.state))
two <- model(6)
d <- two$b$data
sources <- visualization_overlay_choices(d)
preserved <- c("Id", "Datetime", "MEDI", "LIGHT", "TEMPERATURE", "is.implicit", "photoperiod.state", "dawn", "dusk")
stopifnot(identical(sources$state, c("light.state", "temperature.state")),
  identical(sources$solar, "photoperiod.state"),
  identical(d[preserved], solar$b$data[preserved]))
dates <- as.Date(d$Datetime, tz = two$b$zone)
light_band <- as.character(d$light.state)
temperature_band <- as.character(d$temperature.state)
stopifnot(identical(light_band, ifelse(d$LIGHT < 10, "0 to <10 lx", ifelse(d$LIGHT < 100, "10 to <100 lx", "100 lx or more"))),
  identical(temperature_band, ifelse(d$TEMPERATURE < 25, "Below 25 °C", "25 °C or more")),
  all(table(dates, light_band) > 0), all(table(dates, temperature_band) > 0))
friday <- two$o[two$o$date == as.Date("2025-01-24"), ]
example <- friday$row[friday$second >= 16.5 * 3600 & friday$second < 17 * 3600]
stopifnot(length(example) == 30L, all(light_band[example] == "100 lx or more"),
  all(temperature_band[example] == "Below 25 °C"))
friday$panel <- "Friday"
friday$x <- friday$second
by_light <- visualization_plot_overlays(friday, two$b, sources$solar, "light.state", TRUE)
by_temperature <- visualization_plot_overlays(friday, two$b, sources$solar, "temperature.state", TRUE)
stopifnot(nrow(by_light$night) > 0L, identical(by_light$night, by_temperature$night),
  setequal(by_light$states$level, unique(light_band)), setequal(by_temperature$states$level, unique(temperature_band)))
cat("Two-state example on all five local dates:\n")
print(table(dates, light_band))
print(table(dates, temperature_band))
mixed <- model(2)
stopifnot(identical(sort(unique(mixed$o$epoch)),c(10,30)))
cat(R.version.string, "\n")
print(vapply(c("LightLogR","shiny","ggplot2","dplyr"),function(p) as.character(packageVersion(p)),""))
cat(m10_patterns_build(), "\n")
