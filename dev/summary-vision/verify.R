source("dev/summary-vision/app.R")
record <- vision_record()
raw <- dataset_raw_data(record)
book <- read_vision_previews(record)
basis0 <- vision_basis(record)
cat(R.version.string, "\nProject library:", .libPaths()[1], "\n")
for (p in c("LightLogR", "lubridate", "dplyr", "gt", "shiny", "bslib", "ggplot2"))
  cat(p, as.character(packageVersion(p)), "\n")
equal <- function(x, y) stopifnot(isTRUE(all.equal(unname(x), unname(y), tolerance = 1e-8)))
cat("Measurement input:", fixture_path, fixture_sha, "\nSex input:", sex_path, sex_sha, "\n")

metadata_path <- "tests/testthat/fixtures/milestone-7/iztech-light-subset.rds"
m7 <- readRDS(metadata_path)$metadata_snapshot$bundle$sources[[1]]$records$relationship_context$datasets
members <- dplyr::distinct(raw, Id, sex)
both <- dplyr::inner_join(members, m7, by = c("Id" = "participant_internal_id"))
stopifnot(nrow(both) == 4L, all(both$sex == both$participant_sex),
  identical(members$Id, vision_ids), identical(unname(as.integer(table(members$sex))), c(4L,2L)))
source_rows <- raw |> dplyr::summarise(file = dplyr::first(file.name), rows = dplyr::n(),
  days = dplyr::n_distinct(lubridate::as_date(Datetime)),
  one_minute = all(diff(as.numeric(Datetime)) == 60), .by = Id)
stopifnot(all(source_rows$one_minute), all(raw$position == "glasses"), !any(raw$is.implicit),
  all(is.finite(raw$MEDI)), all(is.finite(raw$LIGHT)), identical(source_rows$days, c(7L,6L,6L,5L,6L,6L)))
print(source_rows)

# Independent scalar calls on the source readings. Use public summary_table()
# again on each complete person recording, then compare the direct person
# means with both hierarchy levels. These calls do not use the preview adapter.
direct_person <- function(data) {
  tab <- suppressMessages(suppressWarnings(LightLogR::summary_table(data, Variable.colname = value,
    threshold.missing = .2, histograms = FALSE)))
  plain <- tab |> gt::cols_add(metric_key = name, numeric_mean = as.character(as.double(mean))) |>
    gt::extract_body(build_stage = "unfmt_included")
  numbers <- stats::setNames(as.numeric(plain$numeric_mean), plain$metric_key)
  values <- numbers[names(focus_labels)]
  values[names(values) != "dose"] <- values[names(values) != "dose"] / 60
  values
}

for (zone in c(source_zone, "UTC")) {
  revision <- apply_vision_group(record, "sex", zone)
  chosen_basis <- vision_basis(revision)
  for (variable in names(measure_labels)) {
    x <- raw |> dplyr::transmute(Id, sex, Datetime = lubridate::with_tz(Datetime, zone),
      date = as.Date(Datetime, tz = zone), value = .data[[variable]])
    daily <- x |> dplyr::summarise(
      duration_above_250 = as.numeric(LightLogR::duration_above_threshold(value, Datetime, "above", 250, na.rm = TRUE)) / 60,
      duration_above_1000 = as.numeric(LightLogR::duration_above_threshold(value, Datetime, "above", 1000, na.rm = TRUE)) / 60,
      duration_below_1 = as.numeric(LightLogR::duration_above_threshold(value, Datetime, "below", 1, na.rm = TRUE)) / 60,
      dose = as.numeric(LightLogR::dose(value, Datetime, na.rm = TRUE)),
      first_s = if (any(value >= 250)) min((lubridate::hour(Datetime) * 3600 + lubridate::minute(Datetime) * 60)[value >= 250]) else NA_real_,
      hours = dplyr::n() / 60, .by = c(Id, sex, date)) |> dplyr::arrange(Id, date)
    public_people <- vapply(split(x, x$Id), direct_person, numeric(length(focus_labels)))
    for (metric in names(focus_labels)) {
      v <- vision_view(book, chosen_basis, variable, metric, vision_ids)
      d <- v$days
      ok <- d$status == "Included"
      stopifnot(identical(d$date, daily$date), identical(d$Id, daily$Id),
        all(d$expected_h == 24), identical(ok, daily$hours >= 24 * .8))
      equal(d$recorded_h, daily$hours)
      equal(d$value[ok], daily[[metric]][ok])
      equal(d$first_s[ok], daily$first_s[ok])
      stopifnot(all(is.na(d$value[!ok])), all(is.na(d$first_s[!ok])))
      p <- public_people[metric, v$persons$Id]
      equal(v$persons$value, p)
      groups <- tapply(p, v$persons$sex, mean)
      equal(v$groups$value, as.numeric(groups[v$groups$sex]))
      equal(v$overall$value, mean(groups))
      days_weighted <- vision_view(book, chosen_basis, variable, metric, vision_ids, "days")
      pooled_groups <- tapply(daily[[metric]][ok], daily$sex[ok], mean)
      equal(days_weighted$groups$value, as.numeric(pooled_groups[days_weighted$groups$sex]))
      equal(days_weighted$overall$value, mean(daily[[metric]][ok]))
      stopifnot(identical(v$days, days_weighted$days))
      for (split in c(TRUE,FALSE)) {
        bins <- histogram_counts(v, split)
        stopifnot(sum(bins$days) == sum(ok), all(bins$left >= 0),
          if (split) all(tapply(bins$days, bins$panel, sum) == table(d$sex[ok])) else TRUE)
      }
    }
    cat("Matched all four daily metrics, direct person tables, both weights and histogram counts:", zone, variable, "\n")
  }
}

# Labelled boundary and failure cases. The running showcase uses only study data.
edge <- data.frame(Id = rep(c("Exact","Sparse","Missing"), each = 1440),
  Datetime = rep(as.POSIXct("2025-01-01", tz = "UTC") + 0:1439 * 60, 3),
  reading = rep(c(1000,250,1,rep(0,1149),rep(NA_real_,288)), 3))
edge$reading[edge$Id == "Sparse" & format(edge$Datetime,"%H:%M",tz="UTC") == "00:01"] <- NA_real_
edge$reading[edge$Id == "Missing"] <- NA_real_
edge <- dplyr::bind_rows(edge, dplyr::mutate(edge[1, ], Id = "Singular"))
bounds <- summary_adapter(edge, "reading", new_grouping_spec("participant","UTC"), .2, "Test", "lx")
exact <- bounds[bounds$Id == "Exact",]
stopifnot(exact$duration_above_250 == 2, exact$duration_above_1000 == 1, exact$duration_below_1 == 1150,
  bounds$status[bounds$Id == "Missing"] == "Excluded", bounds$recorded_h[bounds$Id == "Missing"] == 0,
  bounds$status[bounds$Id == "Sparse"] == "Excluded", bounds$status[bounds$Id == "Singular"] == "Unavailable")
missing <- book
affected <- missing$days$Id == vision_ids[1]
missing$days$duration_above_250[affected] <- NA_real_
with_missing <- vision_view(missing,basis0,"MEDI","duration_above_250",vision_ids)
stopifnot(with_missing$persons$unavailable[1] == 7L, is.na(with_missing$persons$value[1]),
  with_missing$overall$used_people == 5L, is.finite(with_missing$overall$value))
empty <- vision_view(missing,basis0,"MEDI","duration_above_250",vision_ids[1])
stopifnot(is.na(empty$overall$value), empty$overall$unavailable == 7L)
cat("Matched measured zero, exact threshold and 80% boundary, exclusions, unavailable metric and healthy neighbours.\n")

v <- vision_view(book,basis0,"MEDI","duration_above_250",vision_ids)
per_person <- vision_view(book,vision_basis(apply_vision_group(record,"person",source_zone)),
  "MEDI","duration_above_250",vision_ids)
equal(per_person$overall$value, mean(v$persons$value))
stopifnot(abs(v$overall$value - per_person$overall$value) > 1)
example <- jsonlite::read_json(file.path(vision_dir,"example-spec.json"))
stopifnot(example$prepared_sha256 == basis0$prepared_sha256, example$table$weighting == "groups",
  length(example$participant_ids) == 6L, length(unique(v$days$date[v$days$Id == vision_ids[1]])) == 7L)
# Test the large-cohort disclosure on IDs only. No fictional exposure values.
layout_ids <- data.frame(Id=sprintf("S%03d",1:42), sex=rep(c("Female","Male"),each=21))
layout <- as.character(hierarchy_table(layout_ids, TRUE))
stopifnot(grepl("S001 to S010",layout,fixed=TRUE), grepl("S041 to S042",layout,fixed=TRUE) ||
    grepl("S042 to S042",layout,fixed=TRUE), !grepl("collapse show sv-branch",layout,fixed=TRUE))
cat("42-ID layout probe passed; batch disclosure is independent of averaging.\n")

app <- summary_vision_app(record,book)
shiny::testServer(app$serverFuncSource(), {
  session$setInputs(measure="MEDI",person="all",focus="duration_above_250",weight="groups",chart="dots",
    group="sex",zone=source_zone)
  original <- view()
  session$setInputs(weight="days",chart="hist_groups")
  equal(view()$overall$value, mean(original$days$value))
  stopifnot(identical(original$days,view()$days))
  session$setInputs(person=vision_ids[2],focus="dose",measure="LIGHT")
  stopifnot(view()$unit == "lx·h", view()$label == "Photopic illuminance", nrow(view()$persons) == 1L)
  session$setInputs(zone="UTC")
  stopifnot(basis()$revision == 1L)
  session$setInputs(apply=1L)
  stopifnot(basis()$revision == 2L, view()$overall$excluded == 1L)
  session$setInputs(person="all", group="person", apply=2L)
  stopifnot(!view()$by_sex, basis()$revision == 3L, view()$overall$excluded == 6L)
  session$setInputs(group="sex",zone=source_zone,apply=3L)
  session$setInputs(measure="MEDI",focus="duration_above_250",weight="groups",chart="dots")
  stopifnot(identical(view()$days,original$days), identical(view()$overall,original$overall),
    dataset_raw_is_unchanged(applied(),record$raw_payload))
})
cat("Equal group mean",v$overall$value,"; daily-observation mean",mean(v$days$value),"\n")
cat("PASS",vision_build(),"\n")
