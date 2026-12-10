# Capture what the live Summary module returns for a grouped histogram.
source("dev/summary-integration/app.R")
source("tests/testthat/helper-milestone-1.R")
period <- summary_extra_records()[[2L]]
app <- lightlogweb_app(profile = "local", workers = 0L, initial_records = list(period),
  initial_panel = "summary", registry_loader = function(...) stop("Offline"))
shiny::testServer(app, {
  session$setInputs(main_nav = "summary", `summary-chart` = "hist_groups")
  flush_m1_promises(session)
  spec <- summarized$settings()
  stopifnot(spec$dataset == period$id, spec$prepared_revision == 1L,
    spec$plot_scope == "all_groups", is.null(spec$plot_range), is.null(spec$plot_groups),
    spec$histogram_layout == "stacked", spec$histogram_bar_width == "equal_within_plot",
    identical(spec$histogram_stack_bottom_to_top, spec$histogram_groups), spec$histogram_ticks == "bin_edges",
    identical(unlist(spec$histogram_groups), c("Morning", "Afternoon and evening")))
  path <- "dev/summary-integration/example-spec.json"
  jsonlite::write_json(spec, path, pretty = TRUE, auto_unbox = TRUE, null = "null", digits = NA)
  restored <- jsonlite::read_json(path, simplifyVector = TRUE)
  stopifnot(identical(restored$prepared_checksum, spec$prepared_checksum),
    isTRUE(all.equal(restored$bin_edges, spec$bin_edges)))
  session$setInputs(`summary-bottom` = "Afternoon and evening")
  reordered <- summarized$settings()
  stopifnot(identical(reordered$histogram_stack_bottom_to_top, rev(spec$histogram_groups)))
  session$setInputs(`summary-stacked` = FALSE)
  adjacent <- summarized$settings()
  stopifnot(adjacent$histogram_layout == "side_by_side",
    adjacent$histogram_group_position == "fixed_in_legend_order",
    is.null(adjacent$histogram_stack_bottom_to_top), identical(adjacent$bin_edges, spec$bin_edges))
})
