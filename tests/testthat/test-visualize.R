visual_test_record <- function(offsets, values, names = rep("P", length(offsets)), zone = "Europe/Berlin",
    start = "2026-01-03 13:00:00", id = "dataset_visuala") {
  data <- data.frame(Id = names, Datetime = as.POSIXct(start, tz = zone) + offsets, MEDI = values)
  grouping_initialize_record(new_dataset_record(data, id, new_source_manifest("test", source_timezone = zone),
    factual_metadata = list(variables = list(MEDI = list(unit = "lx"))),
    analysis_settings = list(primary_variable = "MEDI"), id = id))
}

test_that("native denominators, phases and missing slots are per recording", {
  data <- visual_test_record(c(4,14,34,44,54,0,300,900), c(0,1,-1,NA,4,0,20,30),
    c(rep("A",5),rep("B",3)))
  b <- visualization_basis(data)
  o <- visualization_observations(b, visualization_slots(b), "MEDI")
  expect_equal(unique(o$epoch[o$file == 1]), 10)
  expect_equal(unique(o$epoch[o$file == 2]), 300)
  expect_equal(o$second[o$file == 1] %% 10, rep(4,6))
  expect_equal(visualization_stats(o[o$file == 1,])$expected, 6)
  expect_equal(visualization_stats(o[o$file == 1,])$n, 4)
  gap <- which(o$file == 2 & o$second == 13*3600+600)
  expect_true(is.na(o$row[gap]) && is.na(o$value[gap]))
  cells <- visualization_bins(o, 1800)
  expect_equal(cells$expected, c(6,4))
  expect_equal(cells$observed, c(4,3))
  cells$day_row <- -1L
  for (bands in list(NULL,visualization_bands(TRUE,range(cells$level)))) {
    map <- visualization_map_plot(cells,b,1800,"symlog",bands,"test","lx",visualization_limits(cells$level))
    expect_true(nrow(ggplot2::ggplot_build(map)$data[[1L]]) > 0L)
  }
  for (style in visualization_styles) {
    p <- visualization_profile_plot(o[o$file == 1,],data.frame(),46800,300,style,"symlog","MEDI (lx)","test",o[o$file == 2,])
    expect_true(length(ggplot2::ggplot_build(p)$data) >= 3L)
  }
  cov <- visualization_coverage(o,2,b$zone)
  layers <- ggplot2::ggplot_build(visualization_coverage_plot(cov,cov$days$date[1],"test",214))$data
  date_labels <- unlist(lapply(layers,function(x) x$label))
  expect_true(any(date_labels == "03 Jan 26"))
  expect_false(any(grepl("<", date_labels, fixed = TRUE)))
  expect_equal(cov$days$inside_start, 13)
  expect_equal(cov$days$inside_end, 13+1/3)
  expect_equal(cov$states$state, c("Measured zero","Above zero","Missing","Above zero"))
  o$value[o$file == 2] <- NA
  expect_true(all(is.na(visualization_bins(o[o$file == 2,],300)$level)))
})

test_that("heatmap labels preserve landmarks and the outline marks the inspected cell", {
  for (pixels in c(195, 270)) {
    ticks <- visualization_key_ticks(c(0,1250), "symlog", pixels)
    expect_equal(ticks$value, c(0, 1, 10, 100, 1000))
  }
  ticks <- visualization_key_ticks(c(0,14560), "symlog", 270)
  expect_equal(ticks$label, c("0", "1", "10", "100", "1,000", "14,560"))
  ticks <- visualization_key_ticks(c(-1000,1000), "symlog", 270)
  expect_true(any(ticks$value < 0) && all(diff(ticks$position) > 0))
  marks <- visualization_symlog_marks(c(-25,30))
  expect_true(all(c(-20,-2,-.1,0,.1,.2,.9,1:10,20,30) %in% marks$value))
  pos <- function(x) marks$position[match(x,marks$value)]
  expect_equal(pos(.2)-pos(.1), pos(.1)-pos(0))
  expect_gt(pos(2)-pos(1),pos(3)-pos(2))
  expect_equal(pos(2)-pos(1),pos(20)-pos(10))
  times <- rep(seq(0, 900, 60), 2)
  b <- visualization_basis(visual_test_record(times, seq_along(times), rep(c("A","B"), each = 16)))
  obs <- visualization_observations(b, visualization_slots(b), "MEDI")
  cells <- visualization_bins(obs,300)
  cells$day_row <- -1L
  selected <- cells[cells$group == cells$group[1] & cells$bin == 13*3600+300, , drop = FALSE]
  map <- visualization_map_plot(cells, b, 300, "symlog", NULL, "test", "lx", visualization_limits(cells$level), mark = selected)
  built <- ggplot2::ggplot_build(map)$data
  outlines <- built[vapply(map$layers, function(layer) inherits(layer$geom, "GeomRect") && !inherits(layer$geom, "GeomTile"),logical(1))]
  expect_length(outlines, 2)
  for (stroke in outlines) {
    expect_equal(nrow(stroke), 1)
    expect_equal(c(stroke$xmin,stroke$xmax), c(47100,47400))
  }
  record <- visual_test_record(times, seq_along(times), rep(c("A","B"), each = 16))
  shiny::testServer(visualize_server, args = list(dataset = shiny::reactive(record), active = shiny::reactive(TRUE),
    on_prepare = function() NULL, on_group = function() NULL), {
    session$setInputs(width = "300", view = "day", clock = 47100)
    session$setInputs(view = "map")
    expect_equal(map_mark()$bin, 47100)
    session$setInputs(view = "day", clock = 47400)
    session$setInputs(view = "map")
    expect_equal(map_mark()$bin, 47400)
  })
})

test_that("bands and default scales follow the measurement and its observed range", {
  light <- visualization_bands(TRUE, c(-2,40))
  expect_equal(light$breaks, c(-Inf,1,10,100,1000,10000,Inf))
  temperature <- visualization_bands(FALSE, c(-3,4))
  expect_equal(as.character(cut(c(-1,0,1), temperature$breaks, labels = names(temperature$colours), right = FALSE)),
    c("-1 to <0","0 to <1","1 to <2"))
  expect_equal(names(visualization_bands(FALSE, c(22,22))$colours), "22")
  expect_equal(visualization_limits(c(20,22), include_zero = FALSE), c(20,22))
  expect_equal(visualization_limits(c(-4,-2), include_zero = FALSE), c(-4,-2))

  data <- data.frame(Id = "A", Datetime = as.POSIXct("2025-01-08", tz = "UTC") + 0:11*60,
    MEDI = 0:11, temp = 19 + 0:11, empty = NA_real_)
  metadata <- list(variables = list(MEDI = list(unit = "lx"), temp = list(label = "Temperature",unit = "\u00b0C")))
  record <- grouping_initialize_record(new_dataset_record(data, "Measures", new_source_manifest("test", source_timezone = "UTC"),
    factual_metadata = metadata, analysis_settings = list(primary_variable = "MEDI")))
  shiny::testServer(visualize_server, args = list(dataset = shiny::reactive(record), active = shiny::reactive(TRUE),
    on_prepare = function() NULL, on_group = function() NULL), {
    session$setInputs(width = "300", scale = "auto", banded = TRUE, variable = "MEDI")
    expect_equal(scale(), "symlog")
    expect_equal(bands()$breaks, light$breaks)
    session$setInputs(variable = "temp")
    expect_equal(scale(), "linear")
    expect_equal(limits(), c(21,29.5))
    expect_false(any(grepl("1,000", settings()$band_labels)))
    session$setInputs(scale = "symlog")
    expect_equal(settings()$scale, "symlog")
    session$setInputs(variable = "empty")
    expect_null(bands())
    expect_null(settings()$fill_limits)
  })
})

test_that("irregular records, repeated clock hours and full missing dates keep honest denominators", {
  r <- visual_test_record(c(0,10,20,27,40,50), 1:6)
  b <- visualization_basis(r)
  o <- visualization_observations(b, visualization_slots(b),"MEDI")
  expect_false(any(o$regular))
  expect_equal(nrow(o),6L)
  expect_true(all(is.na(visualization_bins(o,300)$expected)))
  # A break in cadence makes the denominator unknown, but adjacent readings
  # at the dominant interval can still form a line on either side of it.
  runs <- visualization_profile_runs(o)
  expect_equal(runs$value, 1:6)
  expect_equal(runs$run, c(1L, 1L, 1L, 2L, 3L, 3L))
  for (style in c("area", "line")) {
    plot <- visualization_profile_plot(o, data.frame(), 46800, 300, style, "symlog", "MEDI", "test")
    layers <- function(geom) Filter(function(layer) inherits(layer$geom, geom), plot$layers)
    expect_equal(layers("GeomLine")[[1L]]$data$value, c(1, 2, 3, 5, 6))
    expect_equal(layers("GeomPoint")[[1L]]$data$value, 4)
    expect_length(layers("GeomRibbon"), as.integer(style == "area"))
  }
  expect_equal(visualization_profile_runs(transform(o, epoch = NA_real_))$run, 1:6)
  expect_equal(nrow(visualization_profile_runs(o[FALSE,])),0L)
  changed <- visual_test_record(c(seq(0,100,10),130,160,190,220),1:15)
  changing_slots <- visualization_slots(visualization_basis(changed))
  expect_false(any(changing_slots$regular))
  expect_equal(nrow(changing_slots),15L)
  r <- visual_test_record(c(0,3600,7200,75*3600), 1:4, start = "2026-10-24 00:00:00")
  b <- visualization_basis(r)
  o <- visualization_observations(b,visualization_slots(b),"MEDI")
  cov <- visualization_coverage(o,1,b$zone)
  expect_equal(cov$days$hours,c(24,25,24,24))
  expect_equal(sum(cov$states$date == as.Date("2026-10-25") & cov$states$state == "Missing"),25L)
  twice <- visualization_bins(o,3600)
  expect_equal(twice$expected[twice$date == as.Date("2026-10-25") & twice$bin == 7200], 2L)
})

test_that("applied grouping, immutable raw data, and legacy grouping feed the map", {
  r <- visual_test_record(c(0,60,120,0,60,120),1:6,rep(c("a","b"),each=3))
  initial <- visualization_basis(r)
  pooled <- grouping_store_plot(r,new_plot_grouping("pooled"),grouping_source(r)$binding)
  b <- visualization_basis(pooled)
  expect_equal(length(unique(b$groups)),1L)
  expect_false(identical(initial$display_reference,b$display_reference))
  expect_identical(r$raw_payload,pooled$raw_payload)
  legacy <- new_dataset_record(dplyr::group_by(dataset_raw_data(r), Id), "legacy", r$source_manifest,
    analysis_settings = list(plot_grouping = new_plot_grouping("inherit")))
  expect_equal(visualization_basis(legacy)$keys,"Id")
  expect_error(visualization_basis(NULL),"Select a dataset")
  expect_error(visualization_slots(initial,2),"timestamp budget")
})

test_that("Visualize preserves session choices across navigation, applies only committed data and rejects stale replay", {
  r <- visual_test_record(c(0,60,120,0,60,120), 1:6,rep(c("A","B"),each=3))
  store <- new_session_store("local", initialize_record = grouping_initialize_record)
  store$dispatch(new_session_event("add",value=r))
  enabled <- shiny::reactiveVal(TRUE)
  shiny::testServer(visualize_server, args = list(dataset = store$selected_committed_dataset,
    active = enabled, on_prepare = function() NULL, on_group = function() NULL), {
    session$setInputs(width="300", view="day", compare="all")
    session$flushReact()
    expect_equal(settings()$bin_seconds,300)
    session$setInputs(day_pick=day_choices()$key[2],clock=46800,save=1L)
    expect_equal(focus()$file,2L)
    expect_equal(ref()$level[ref()$bin == 46800],2)
    expect_equal(ref()$recordings[ref()$bin == 46800],1L)
    expect_equal(saved()$file,"B")
    enabled(FALSE); session$flushReact(); enabled(TRUE); session$flushReact()
    expect_equal(focus()$file,2L)
    expect_equal(start(),46800)
    before <- store$selected_dataset()
    step <- new_preparation_step("calibrate",list(variable="MEDI",multiplier=2,offset=0,reference="",output="Twice"),
      preparation_context(before,dataset_raw_data(before)))
    recipe <- new_recipe(list(step))
    store$stage_preparation(recipe,preparation_binding(before))
    session$flushReact()
    expect_false("Twice" %in% basis()$variables)
    p <- preparation_task_worker(list(action="preview",record=store$selected_dataset(),recipe=recipe,budget=1024^3))
    store$commit_preparation(p$candidate,p$binding); session$flushReact()
    expect_equal(basis()$data$Twice,2*(1:6))
    session$setInputs(replay=1L)
    expect_match(notice(),"earlier prepared data")
    expect_identical(store$selected_dataset()$raw_payload,r$raw_payload)
  })
  expect_s3_class(visualize_app(r),"shiny.appobj")
})

test_that("the app's Prepare and Group hand off only their applied state", {
  r <- visual_test_record(c(0,60,120,0,60,120),1:6,rep(c("A","B"),each=3))
  app <- lightlogweb_app(profile="local",workers=0L,initial_records=list(r),initial_panel="visualize",
    registry_loader=function(...) stop("Offline"))
  shiny::testServer(app,{
    session$setInputs(main_nav="visualize")
    expect_equal(visualized$basis()$group_names,c("A","B"))
    session$setInputs(`visualize-save`=1L)
    session$setInputs(main_nav="group")
    session$setInputs(`grouping-g1_-plot_mode`="pooled")
    expect_equal(grouping$state()$plot_draft$mode,"pooled")
    session$setInputs(main_nav="visualize")
    expect_equal(visualized$basis()$rule,"participant")
    session$setInputs(main_nav="group")
    session$setInputs(`grouping-g2_-apply_plot`=1L)
    session$setInputs(main_nav="visualize")
    expect_equal(visualized$basis()$rule,"pooled")
    expect_equal(visualized$basis()$group_names,"All observations")
    session$setInputs(`visualize-replay`=1L)
    expect_match(output[["visualize-save_note"]],"earlier prepared data")
    expect_identical(store$selected_dataset()$raw_payload,r$raw_payload)
  })
})
