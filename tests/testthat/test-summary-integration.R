summary_test_record <- function() {
  local <- as.POSIXct("2025-01-02", tz = "Europe/Istanbul")
  frame <- data.frame(Id = rep(c("A","B","C"), c(1440L,2880L,1440L)),
    Datetime = local + 60 * c(0:1439, 0:2879, 0:1439),
    MEDI = c(rep(0,1440L), rep(250,1440L), rep(0,1440L), rep(1000,1440L)),
    sex = rep(c("one","one","two"), c(1440L,2880L,1440L)))
  new_dataset_record(frame,"Coverage and groups",new_source_manifest("test",source_timezone="Europe/Istanbul"),
    factual_metadata=list(variables=list(MEDI=list(label="Melanopic EDI", unit="lx"))),
    analysis_settings=list(primary_variable="MEDI", initial_grouping=new_grouping_spec(c("category","participant"),
      "Europe/Istanbul", other=list(category=list(columns="sex",include_unused=FALSE)))))
}

test_that("live daily results and both hierarchy weights use public LightLogR values", {
  r <- summary_test_record()
  b <- summary_basis(r)
  p <- summary_payload(b, "MEDI")
  d <- summary_worker(p)
  expect_equal(d$recorded_h, rep(24,4))
  direct <- dplyr::group_by(p$rows, Id, date) |> dplyr::summarise(
    minutes=as.numeric(LightLogR::duration_above_threshold(reading,Datetime,"above",250,na.rm=TRUE))/60,
    dose=as.numeric(LightLogR::dose(reading,Datetime,na.rm=TRUE)), .groups="drop")
  expect_equal(d$duration_above_250, direct$minutes)
  expect_equal(d$dose,direct$dose)
  groups <- summary_view(d,b,"MEDI","duration_above_250",b$members$Id,"groups")
  pooled <- summary_view(d,b,"MEDI","duration_above_250",b$members$Id,"days")
  expect_equal(groups$overall$value,mean(c(mean(c(0,720)),1440)))
  expect_equal(pooled$overall$value,mean(direct$minutes))
  expect_identical(groups$days,pooled$days)
  for(mode in c("hist","hist_groups")) expect_equal(sum(summary_bins(groups,mode)$days),nrow(d))
  single <- summary_view(d,b,"MEDI","duration_above_250","B")
  expect_match(summary_chart_alt(single,"hist_groups"),"1 of 3 participants.*B")
  expect_match(summary_chart_caption(single,"hist"),"1 of 3 participants.*B")
  pair <- summary_view(d, b, "MEDI", "duration_above_250", c("B","C"))
  expect_match(summary_scope_label(pair), "2 of 3 participants.*B, C")
  expect_equal(pair$overall$included, 3)
  expect_equal(pair$overall$value, mean(c(720, 1440)))
  expect_identical(single$bin_edges, pair$bin_edges)
  expect_identical(pair$bin_edges, groups$bin_edges)
  expect_equal(sort(unique(unlist(d$files))),seq_len(3))
})

test_that("coverage is applied per dataset and survives a concurrently staged preparation",{
  r <- summary_test_record()
  s <- new_session_store("local",initialize_record=grouping_initialize_record)
  s$dispatch(new_session_event("add",value=r))
  record <- function() shiny::isolate(s$selected_dataset())
  expect_equal(summary_coverage_minimum(record()),80)
  draft <- stage_dataset_draft(record(), list(recipe=new_recipe()))
  s$dispatch(new_session_event("replace",value=draft))
  candidate <- apply_dataset_draft(preview_dataset_draft(draft, function(raw_data,...) raw_data))
  expected <- list(dataset_id=r$id,revision=r$revision,raw_checksum=r$raw_checksum)
  s$set_daily_coverage(95,r$id,r$revision)
  expect_equal(record()$revision,r$revision)
  expect_equal(record()$draft$values$analysis_settings$daily_coverage_percent,95)
  s$commit_preparation(candidate,expected)
  expect_equal(summary_coverage_minimum(record()),95)
  expect_error(s$set_daily_coverage(20,r$id,r$revision),"changed")
  expect_error(s$set_daily_coverage(NULL,record()$id,record()$revision),"between")
  two <- duplicate_dataset_record(r,"Second dataset")
  s$dispatch(new_session_event("add",value=two))
  expect_equal(summary_coverage_minimum(record()),80)
  expect_error(s$set_daily_coverage(25,r$id,r$revision),"changed")
  expect_identical(record()$prepared_payload,r$prepared_payload)
})

test_that("zero, policy exclusions, unavailable periods and real calendar time are distinct",{
  r <- summary_test_record()
  r$analysis_settings$initial_grouping <- new_grouping_spec("participant","UTC")
  b <- summary_basis(r); d <- summary_worker(summary_payload(b,"MEDI"))
  expect_equal(sum(d$status=="Excluded"),3L)
  expect_true(any(d$status=="Included" & d$duration_above_250==0,na.rm=TRUE))
  expect_true(all(is.na(d$duration_above_250[d$status=="Excluded"])))
  expect_true(any(d$recorded_h==21 & d$status=="Included"))
  r$analysis_settings$daily_coverage_percent<-95
  b <- summary_basis(r); strict <- summary_worker(summary_payload(b,"MEDI"))
  expect_equal(sum(strict$status=="Included"),1L)
  p <- summary_payload(b,"MEDI")
  p$rows <- dplyr::bind_rows(p$rows,p$rows[1L,])
  overlapping <- summary_worker(p)
  expect_true(any(overlapping$status=="Unavailable" & grepl("Overlapping",overlapping$note)))
  expect_true(any(overlapping$status=="Included"))
  nonlight <- r
  nonlight$factual_metadata$variables$MEDI$unit <- "°C"
  expect_error(summary_basis(nonlight),"lux unit")
})

test_that("a day exactly at the Dashboard minimum qualifies", {
  b <- summary_basis(summary_test_record())
  d <- summary_payload(b, "MEDI")$rows[seq_len(1440L), ]
  d$reading[seq_len(288L)] <- NA_real_
  boundary <- summary_one_day(d, 80, "Melanopic EDI")
  expect_equal(boundary$recorded_h, 19.2)
  expect_identical(boundary$status, "Included")
  expect_identical(summary_one_day(d, 80.1, "Melanopic EDI")$status, "Excluded")
})

test_that("coverage follows the length of the local calendar day at clock changes", {
  zone <- "Europe/Berlin"
  hours <- c("2025-03-30" = 23, "2025-10-26" = 25)
  for (day in names(hours)) {
    start <- as.POSIXct(day, tz = zone)
    end <- as.POSIXct(as.character(as.Date(day) + 1), tz = zone)
    time <- seq(start, end - 60, by = "min")
    readings <- data.frame(Id = "Clock change", Datetime = time, date = as.Date(time, tz = zone),
      reading = 500, file = 1L)
    result <- summary_one_day(readings, 100, "Melanopic EDI")
    expect_equal(result$expected_h, hours[[day]])
    expect_equal(result$recorded_h, hours[[day]])
    expect_equal(result$duration_above_250, 60 * hours[[day]])
  }
})

test_that("date-first grouping keeps the applied order and every finite dose is plotted", {
  r <- summary_test_record()
  r$analysis_settings$initial_grouping <- new_grouping_spec(c("local_date", "participant"))
  expect_identical(summary_basis(r)$hierarchy$keys, c("local_date", "participant"))
  days <- data.frame(Id = "A", category = "Group", value = c(-8, 0, 20), status = "Included")
  v <- list(days = days, people = data.frame(Id = "A"), category = "group")
  expect_equal(sum(summary_bins(v, "hist_groups")$days), 3L)
  expect_equal(min(summary_points(v, "key")$value), -8)
})

test_that("a third applied level opens branches without changing static group or participant means", {
  record <- summary_test_record()
  two <- summary_basis(record)
  expect_null(two$hierarchy)
  spec <- new_grouping_spec(c("category", "participant", "local_date"), two$zone, other = two$spec$other)
  record$analysis_settings$initial_grouping <- spec
  three <- summary_basis(record)
  expect_identical(three$hierarchy$keys, spec$keys)
  daily <- summary_worker(summary_payload(three, "MEDI"))
  for (weight in c("groups", "days")) {
    flat <- summary_view(daily, two, "MEDI", "duration_above_250", two$members$Id, weight)
    tree <- summary_hierarchy_data(daily, three, "duration_above_250", three$members$Id, weight)
    open <- function(node = 0L) summary_browse_view(tree, three, "MEDI", "duration_above_250", weight, node)
    root <- open()
    expect_equal(root$overall$value, flat$overall$value)
    expect_equal(root$overall$included, flat$overall$included)
    expect_equal(root$children$value, flat$groups$value[match(root$children$label, flat$groups$category)])
    group <- open(root$children$node[root$children$label == "one"])
    expect_setequal(group$people$Id, c("A", "B"))
    person <- open(group$children$node[group$children$label == "B"])
    expect_equal(person$overall$value, flat$people$value[flat$people$Id == "B"])
    expect_identical(person$category, "Local date")
    expect_equal(nrow(person$children), 2)
    day <- open(person$children$node[1])
    expect_equal(nrow(day$days), 1)
    expect_equal(day$days$Id, "B")
  }
  record$analysis_settings$initial_grouping <- new_grouping_spec(c("participant", "local_date"), two$zone)
  expect_null(summary_basis(record)$hierarchy)
})

test_that("phone labels keep the histogram endpoints and leave the bins intact", {
  edges <- seq(0, 400, 50)
  expect_identical(summary_edge_labels(edges, 245), c("0", "", "100", "", "200", "", "300", "", "400"))
  expect_identical(summary_edge_labels(edges, 550), as.character(edges))
})

test_that("group navigation has a stable focus target and unambiguous page ranges", {
  ns <- shiny::NS("summary")
  link <- as.character(summary_branch_link(ns, "ancestor", "All groups"))
  expect_match(link, 'href="#summary-table_start"', fixed = TRUE)
  expect_match(as.character(summary_ui("summary")), 'id="summary-table_start"', fixed = TRUE)
  expect_null(summary_page_picker(ns, 12L, 1L))
  pages <- function(n, page) as.character(summary_page_picker(ns, n, page))
  expect_match(pages(17L, 2L), 'type="radio"', fixed = TRUE)
  expect_match(pages(17L, 2L), "13\u201317", fixed = TRUE)
  expect_false(grepl("13\u201313", pages(13L, 2L), fixed = TRUE))
  expect_match(pages(49L, 5L), '<select', fixed = TRUE)
  expect_match(pages(49L, 5L), '>49</option>', fixed = TRUE)
})

test_that("a table range filters contributions without double-counting days or changing totals", {
  record <- summary_test_record()
  record$analysis_settings$initial_grouping <- new_grouping_spec(c("local_hour", "participant"), "Europe/Istanbul")
  basis <- summary_basis(record)
  daily <- summary_worker(summary_payload(basis, "MEDI"))
  tree <- summary_hierarchy_data(daily, basis, "duration_above_250", basis$members$Id, "groups")
  branch <- summary_browse_view(tree, basis, "MEDI", "duration_above_250", "groups")
  all <- summary_plot_view(branch)
  # Local hours keep their date. Three people have the first date, only B the second.
  expect_equal(nrow(all$children), 48L)
  expect_equal(nrow(all$days), 4L)
  expect_equal(sum(summary_bins(all, "hist_groups")$days), 96L)
  expect_equal(sort(all$days$value), c(0, 0, 1440, 1440))
  for (page in 1:4) {
    plot <- summary_plot_view(branch, page)
    expect_identical(plot$overall, branch$overall)
    expect_identical(plot$bin_edges, branch$bin_edges)
    expected <- if (page <= 2L) c(0, 720, 720) else 0
    expect_equal(sum(summary_bins(plot, "hist_groups")$days), 12L * length(expected))
    expect_equal(sum(summary_bins(plot, "hist")$days), length(expected))
    points <- summary_points(plot, "clock")
    expect_equal(sort(points$value), expected)
    expect_equal(points$files, all$days$files[match(points$day_index, all$days$day_index)])
    expect_match(summary_chart_alt(plot, "dots"), "sums the contributions")
  }
  # An empty range must not silently fall back to the full branch.
  branch$hist_days <- branch$hist_days[branch$hist_days$node %in% branch$children$node[1:12], ]
  empty <- summary_plot_view(branch, 2L)
  expect_equal(nrow(empty$days), 0L)
  expect_match(summary_chart_caption(empty, "dots"), "0 included participant-days")
  expect_equal(nrow(summary_histogram_days(empty, "hist_groups")), 0L)
})

test_that("the plot scope is independent of table paging until the user opts in", {
  record <- summary_test_record()
  record$analysis_settings$initial_grouping <- new_grouping_spec(c("local_hour", "participant"), "Europe/Istanbul")
  app <- lightlogweb_app(profile = "local", workers = 0L, initial_records = list(record),
    initial_panel = "summary", registry_loader = function(...) stop("Offline"))
  shiny::testServer(app, {
    session$setInputs(main_nav = "summary", `summary-chart` = "hist_groups")
    flush_m1_promises(session)
    original <- summarized$settings()
    expect_equal(original$plot_scope, "all_groups")
    expect_length(original$histogram_groups, 48L)
    session$setInputs(`summary-page` = "2")
    expect_identical(summarized$settings(), original)
    session$setInputs(`summary-page_only` = TRUE)
    limited <- summarized$settings()
    expect_equal(limited$plot_scope, "table_range")
    expect_equal(unlist(limited$plot_range), c(13, 24))
    expect_identical(limited$plot_groups, original$histogram_groups[13:24])
    expect_length(limited$histogram_groups, 12L)
    expect_match(output[["summary-chart_caption"]], "36 contributions")
    session$setInputs(`summary-chart` = "dots")
    expect_identical(summarized$settings()$plot_groups, limited$plot_groups)
    session$setInputs(`summary-chart` = "hist_groups", `summary-page_only` = FALSE)
    expect_identical(summarized$settings(), original)
  })
})

test_that("the main app keeps drafts out of Summary and recalculates on Apply", {
  r <- summary_test_record()
  app <- lightlogweb_app(profile = "local", workers = 0L,
    initial_records = list(r), initial_panel = "summary", registry_loader = function(...) stop("Offline"))
  shiny::testServer(app, {
    session$setInputs(main_nav = "summary")
    flush_m1_promises(session)
    original <- summarized$settings()
    expect_equal(original$timezone, "Europe/Istanbul")
    expect_match(output[["summary-counts"]], "4 of 4")
    session$setInputs(main_nav = "prepare")
    record <- store$selected_dataset()
    step <- new_preparation_step("grouping", list(action = "set", keys = "participant", timezone = "UTC", temporal = list()),
      preparation_context(record, dataset_raw_data(record)))
    recipe <- new_recipe(list(step))
    store$stage_preparation(recipe, preparation_binding(record))
    preview <- preparation_task_worker(list(action = "preview", record = store$selected_dataset(),
      recipe = recipe, budget = 1024^3))
    session$setInputs(main_nav = "summary")
    expect_identical(summarized$settings(), original)
    session$setInputs(main_nav = "prepare")
    store$commit_preparation(preview$candidate, preview$binding)
    session$setInputs(main_nav = "summary")
    flush_m1_promises(session)
    updated <- summarized$settings()
    expect_equal(updated$prepared_revision, original$prepared_revision + 1L)
    expect_equal(updated$timezone, "UTC")
    expect_equal(updated$grouping$keys, "participant")
    expect_match(output[["summary-counts"]], "4 of 7.*3 excluded")
    expect_identical(store$selected_dataset()$raw_payload, r$raw_payload)
  })
})

test_that("stacked histogram clicks select only visible segments and preserve the other groups", {
  v <- list(days = data.frame(Id = letters[1:6], category = c("A","B","C","A","C","C"),
    value = c(3, 5, 7, 9, 12, 20), status = "Included"),
    category = "Sex", group_levels = c("A","B","C","D"), bin_edges = c(0,10,20), metric = "Exposure", unit = "min")
  bins <- summary_bins(v, "hist_groups")
  labels <- unique(bins$panel)
  expect_identical(summary_stack_order(labels, "D"), c("A","B","C"))
  order <- summary_stack_order(labels, "C")
  expect_identical(order, c("C","A","B"))
  bars <- summary_stack_bins(bins, order)
  expect_equal(bars$ymin, c(0,1,3,0))
  expect_equal(bars$ymax, c(1,3,4,2))
  expect_identical(summary_stack_hit(bars, 5, .5), "C")
  expect_identical(summary_stack_hit(bars, 5, 1.5), "A")
  expect_identical(summary_stack_hit(bars, 5, 3.5), "B")
  expect_length(summary_stack_hit(bars, 10, 1), 0)
  expect_length(summary_stack_hit(bars, 15, 3), 0)
  for (dark in c(FALSE, TRUE)) {
    plot <- summary_plot(v, "hist_groups", "test", dark, order)
    drawn <- ggplot2::ggplot_build(plot)$data[[1]]
    expect_equal(drawn$ymax - drawn$ymin, bars$days)
    expect_equal(drawn$fill, unname(summary_group_colours(v$group_levels, dark)[bars$panel]))
    expect_equal(drawn$xmin, bars$xmin)
    expect_equal(drawn$xmax, bars$xmax)
  }
})

test_that("a grouped histogram places common bins beside one another and keeps each group's colour", {
  b <- summary_basis(summary_test_record())
  d <- summary_worker(summary_payload(b, "MEDI"))
  for (dark in c(FALSE, TRUE)) {
    series <- function(ids) {
      v <- summary_view(d, b, "MEDI", "duration_above_250", ids, "groups")
      bars <- ggplot2::ggplot_build(summary_plot(v, "hist_groups", "test", dark))$data[[1]]
      bars[is.finite(bars$y), ]
    }
    all <- series(b$members$Id)
    one <- series("C")
    expect_length(unique(all$PANEL), 1)
    expect_length(unique(all$fill), 2)
    expect_equal(sum(all$y), 4)
    expect_equal(sum(one$y), 1)
    expect_equal(one$fill[one$y > 0], all$fill[all$y > 0 & all$fill == unique(one$fill)])
    observed <- all[order(all$xmin), ]
    expect_true(all(utils::head(observed$xmax, -1) <= utils::tail(observed$xmin, -1) + 1e-8))
  }
})

test_that("group histograms reserve a fixed position for each visible group at every bin edge", {
  v <- list(days = data.frame(Id = letters[1:13], category = letters[1:13],
    value = c(0, 6, 8, 9, 21:24, 32, 34, 51, 75, NA), status = c(rep("Included", 12), "Excluded")),
    people = data.frame(Id = letters[1:13]), category = "Participant", group_levels = letters[1:14],
    bin_edges = seq(0, 100, by = 10), metric = "Exposure", unit = "min")
  v$days <- rbind(v$days, transform(v$days[v$days$Id == "k", ], value = 62))
  expect_identical(levels(summary_histogram_days(v, "hist_groups")$panel), letters[1:12])
  built <- ggplot2::ggplot_build(summary_plot(v, "hist_groups", "test"))
  bars <- built$data[[1]]
  bars <- bars[is.finite(bars$y), ]
  expect_equal(nrow(bars), 13)
  expect_equal(sum(bars$y), 13)
  expect_equal(bars$xmax - bars$xmin, rep(.94 * 10 / 12, nrow(bars)))
  ranks <- match(bars$fill, summary_group_colours(v$group_levels)[letters[1:12]])
  expect_equal((bars$x %% 10) / 10, (ranks - .5) / 12)
  first <- bars[bars$x < 10, ]
  expect_equal(nrow(first), 4)
  expect_true(all(first$xmin >= 0 & first$xmax <= 10))
  expect_equal(built$layout$panel_params[[1]]$x$breaks, v$bin_edges)
  pooled <- ggplot2::ggplot_build(summary_plot(v, "hist", "test"))
  expect_equal(pooled$layout$panel_params[[1]]$x$breaks, v$bin_edges)
  v$days <- v$days[v$days$Id == "k", ]
  one <- ggplot2::ggplot_build(summary_plot(v, "hist_groups", "test"))$data[[1]]
  one <- one[is.finite(one$y), ]
  expect_equal(one$x, c(55, 65))
  expect_equal(one$xmax - one$xmin, rep(.94 * 10, 2))
  expect_identical(unique(one$fill), unique(bars$fill[ranks == 11]))
})

test_that("signed dose contributions fit the dataset histogram edges", {
  d <- data.frame(status = c("Included", "Excluded"), dose = c(5, 2000))
  d$parts <- list(data.frame(dose = c(-20,25)), data.frame(dose = 2000))
  expect_equal(range(summary_bin_edges(d, "dose")), c(-20,25))
})

test_that("empty, missing, unavailable and covered zero stay distinct inside a local day", {
  base <- summary_test_record()
  raw <- dataset_raw_data(base) |> dplyr::filter(Id == "A")
  raw$group <- factor(rep(c("Measured", "No reading", NA_character_, "Missing group"), c(700,20,20,700)),
    levels = c("Measured", "No reading", "Missing group", "Empty"))
  raw$MEDI[as.character(raw$group) %in% "No reading"] <- NA_real_
  spec <- new_grouping_spec(c("category","participant"), "Europe/Istanbul",
    other = list(category = list(columns = "group", include_unused = TRUE)))
  r <- new_dataset_record(raw, "Group contributions", base$source_manifest,
    factual_metadata = base$factual_metadata, analysis_settings = list(initial_grouping = spec))
  b <- summary_basis(r)
  d <- summary_worker(summary_payload(b, "MEDI"))
  tree <- summary_hierarchy_data(d, b, "duration_above_250", "A", "groups")
  v <- summary_browse_view(tree, b, "MEDI", "duration_above_250", "groups")
  at <- function(label) v$children[v$children$label == label, ]
  expect_equal(v$overall$included, 1)
  expect_equal(v$overall$value, 0)
  expect_equal(at("Measured")$value, 0)
  expect_equal(at("No reading")$unavailable, 1)
  expect_true(is.na(at("No reading")$value))
  expect_equal(at("Empty")$days, 0)
  expect_false(any(c("No reading", "Empty") %in% levels(summary_histogram_days(v, "hist_groups")$panel)))
  expect_false(grepl("No reading|Empty", summary_chart_alt(v, "hist_groups")))
  empty <- summary_browse_view(tree, b, "MEDI", "duration_above_250", "groups", at("Empty")$node)
  expect_type(summary_bins(empty, "hist_groups")$panel, "character")
  expect_match(summary_chart_alt(empty, "hist_groups"), "0 included participant-days")
  expect_equal(at("Missing group")$included, 1)
  expect_equal(at("Missing group (recorded value)")$included, 1)
  expect_equal(sum(summary_bins(v, "hist_groups")$days), 3)
})

test_that("a switch from Summary uses the new record's own primary measurement", {
  first <- summary_test_record()
  raw <- dataset_raw_data(first) |> dplyr::mutate(LIGHT = 2 * MEDI)
  second <- new_dataset_record(raw, "Photopic primary", first$source_manifest,
    factual_metadata = list(variables = list(MEDI = list(label = "Melanopic EDI", unit = "lx"),
      LIGHT = list(label = "Photopic illuminance", unit = "lx"))),
    analysis_settings = list(primary_variable = "LIGHT", initial_grouping = new_grouping_spec("participant")))
  app <- lightlogweb_app(profile = "local", workers = 0L,
    initial_records = list(first,second), initial_panel = "summary", registry_loader = function(...) stop("Offline"))
  shiny::testServer(app, {
    session$setInputs(main_nav = "summary", `dashboard-focus_variable` = "MEDI")
    flush_m1_promises(session)
    expect_equal(summarized$settings()$measurement, "MEDI")
    first_branch <- function() {
      tree <- as.character(output[["summary-tree"]]$html)
      regmatches(tree, regexpr("summary-branch_p1_[[:xdigit:]]+", tree))
    }
    original_branch <- first_branch()
    expect_length(original_branch, 1)
    store$select_dataset(second$id)
    flush_m1_promises(session)
    expect_equal(summarized$settings()$dataset, second$id)
    expect_equal(summarized$settings()$measurement, "LIGHT")
    expect_false(identical(first_branch(), original_branch))
  })
})

test_that("a Visualize day request survives late options from another visit", {
  r <- summary_test_record()
  b <- visualization_basis(r)
  request <- shiny::reactiveVal(NULL)
  route <- function(id, date, visit) list(dataset_id = r$id, revision = r$revision,
    prepared = sha256_raw(r$prepared_payload), participant = id, file = b$files[match(id,b$people)],
    date = date, zone = "Europe/Istanbul", variable = "MEDI", visit = visit)
  shiny::testServer(visualize_server, args = list(dataset = shiny::reactive(r), active = shiny::reactive(TRUE),
    on_prepare = function() NULL, on_group = function() NULL, day_request = request), {
    request(route("B","2025-01-03","visit_one")); session$flushReact()
    expect_equal(focus()$date, as.Date("2025-01-03"))
    profile_range <- function() {
      p <- visualization_profile_plot(day(), ref(), start(), width(), "area", scale(), "Exposure", "range")
      if (full_extent()) p <- p + ggplot2::expand_limits(y = reading_limits())
      ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y.range
    }
    fitted <- profile_range()
    session$setInputs(extent = "dataset")
    fixed <- profile_range()
    expect_equal(reading_limits(), c(0,1000))
    expect_equal(day_range(), "Y-axis uses the full dataset")
    expect_gt(fixed[2], fitted[2])
    controls <- group_id()
    first <- day_choices()$key[1]
    request(route("A","2025-01-02","visit_two")); session$flushReact()
    request(route("B","2025-01-03","visit_three")); session$flushReact()
    session$setInputs(day_pick = paste0("visit_one/", first), recording_pick = paste0("visit_two/", b$files[1]))
    do.call(session$setInputs, stats::setNames(list(character()), controls))
    expect_equal(basis()$people[focus()$file], "B")
    expect_equal(focus()$date, as.Date("2025-01-03"))
    session$setInputs(day_pick = paste0("visit_three/", first))
    expect_equal(focus()$date, as.Date("2025-01-02"))
    expect_equal(reading_limits(), c(0,1000))
    expect_equal(profile_range(), fixed)
  })
})

test_that("a first day after the plot limit waits for the measurement selector", {
  r <- summary_test_record()
  b <- visualization_basis(r)
  testthat::local_mocked_bindings(visualization_row_limit = function() 2000L)
  request <- shiny::reactiveVal(NULL)
  shown <- shiny::reactiveVal(TRUE)
  route <- list(dataset_id = r$id, revision = r$revision,
    prepared = sha256_raw(r$prepared_payload), participant = "B",
    file = b$files[match("B", b$people)], date = "2025-01-03",
    zone = "Europe/Istanbul", variable = "MEDI", visit = "first")
  shiny::testServer(visualize_server, args = list(
    dataset = shiny::reactive(r), active = shown, day_request = request,
    on_prepare = function() NULL, on_group = function() NULL
  ), {
    session$flushReact()
    expect_true(result()$row_limit)
    shown(FALSE)
    session$flushReact()
    request(route)
    session$flushReact()
    expect_true(result()$row_limit)
    shown(TRUE)
    session$flushReact()
    expect_true(basis()$day_only)
    expect_identical(variable(), "MEDI")
    expect_identical(basis()$people[focus()$file], "B")
    expect_equal(focus()$date, as.Date("2025-01-03"))
    shown(FALSE)
    request(NULL)
    session$flushReact()
    shown(TRUE)
    session$flushReact()
    expect_true(result()$row_limit)
  })
})
