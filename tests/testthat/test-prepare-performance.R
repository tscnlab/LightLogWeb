test_that("local calendar keys and offsets survive clock changes, fractional seconds and gaps", {
  for (zone in c("UTC", "Europe/Berlin", "Australia/Lord_Howe", "Asia/Kathmandu", "America/St_Johns")) {
    origin <- as.POSIXct(c("1969-12-31 23:59:59", "2023-10-29 00:59:59",
      "2023-12-31 23:59:59", "2024-04-06 14:59:59", "2024-11-03 04:29:59"), tz = "UTC")
    time <- c(origin + .999, origin + 1.001, origin - 1800)
    attr(time, "tzone") <- zone
    wall <- as.POSIXct(format(time, "%Y-%m-%d %H:%M:%OS6", tz = zone),
      format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
    expect_identical(preparation_utc_offset(time), round(as.numeric(wall) - as.numeric(time)))
    time <- c(time, time[1], NA)
    src <- list(data = data.frame(Id = "one", Datetime = time), timezone = zone)
    f <- grouping_key_frame(src)
    expect_identical(f$local_date, as.Date(format(time, tz = zone, format = "%Y-%m-%d")))
    expect_identical(as.integer(f$weekday), as.integer(format(time, tz = zone, format = "%u")))
    expect_identical(f$iso_week, format(time, tz = zone, format = "%G-W%V"))
    expect_identical(f$local_hour, format(time, tz = zone, format = "%Y-%m-%d %H:00 %z"))
  }
})

test_that("the Dashboard shortcut accepts a pure display preference only", {
  x <- m8_record()
  y <- x
  y$analysis_settings$plot_grouping <- new_plot_grouping("pooled")
  expect_true(dashboard_plot_only_change(x, y))
  z <- y
  z$analysis_settings$daily_coverage_percent <- 79
  expect_false(dashboard_plot_only_change(x, z))
  z <- y
  z$revision <- z$revision + 1L
  expect_false(dashboard_plot_only_change(x, z))
  z <- y
  z$prepared_payload <- raw()
  expect_false(dashboard_plot_only_change(x, z))
})

test_that("a repeated Dashboard focus keeps the in-flight inspection", {
  record <- shiny::reactiveVal(m8_record())
  runtime <- new_session_runtime(resolve_runtime_profile("hosted", workers = 1L))
  on.exit(runtime$cleanup(), add = TRUE)
  if (inherits(runtime$startup_error, "llw_error")) skip("mirai worker sockets are unavailable")
  worker <- function(payload, spec) {
    if (payload$action == "inspect") Sys.sleep(0.7)
    LightLogWeb:::preparation_task_worker(payload, spec)
  }
  environment(worker) <- baseenv()
  signal <- shiny::reactiveVal(0L)
  focus <- shiny::reactive({
    signal()
    "MEDI"
  })
  shiny::testServer(prepare_server, args = list(dataset = shiny::reactive(record()),
    runtime = runtime, on_commit = m8_commit(record), focus_variable = focus, worker = worker), {
    result <- session$getReturned()
    m8_wait(session, function() result$status()$state == "running")
    signal(1L)
    session$flushReact()
    expect_false(result$pending())
    expect_false(identical(result$status()$state, "cancelled"))
    m8_wait(session, function() !is.null(result$context()))
    expect_identical(result$context()$dataset_id, record()$id)
  })
})
