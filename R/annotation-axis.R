# Transform a display copy only. Selection and replay always use source units.
annotation_axis <- function(v, settings = NULL) {
  if (!is.null(settings$variable) && !identical(v$variable, settings$variable))
    settings <- list(scale = settings$scale, symlog_threshold = settings$symlog_threshold, y_scope = "page")
  invalid <- is.list(settings$y_limits) && !is.null(settings$y_limits$message)
  if (invalid) settings$y_limits <- NULL
  s <- preparation_axis_settings(settings = settings)
  x <- v$shown$value
  visible <- is.finite(x) & v$shown$observed
  log <- s$scale == "log"
  if (log) visible <- visible & x > 0
  shared <- if (s$y_scope == "shared") {
    if (log) v$source$positive else v$source$domain
  }
  domain <- preparation_plot_domain(x[visible], shared)
  domain <- domain %||% if (log) c(1,10) else c(0,1)
  if (s$scale == "symlog") {
    axis <- dashboard_symlog_axis(c(domain, s$y_limits), s$symlog_threshold, max_breaks = 7L)
    transform <- LightLogR::symlog_trans(base = axis$base, thr = axis$threshold, scale = axis$threshold)$transform
    domain <- axis$limits
    breaks <- axis$breaks
  } else {
    transform <- if (log) log10 else identity
  }
  fixed <- is.finite(s$y_limits)
  if (any(fixed)) {
    domain[fixed] <- s$y_limits[fixed]
    if (diff(domain) <= 0) {
      at <- domain[fixed]
      domain <- if (log) at * if (fixed[1]) c(1,10) else c(.1,1) else
        at + if (fixed[1]) c(0,1) else c(-1,0)
    }
  }
  if (!isTRUE(diff(domain) > 0)) {
    domain <- if (log) domain[1] * c(.8,1.2) else if (domain[1] == 0) c(0,1) else
      domain + c(-1,1) * abs(domain[1]) * .05
  }
  if (log) {
    powers <- pretty(log10(domain), 5)
    breaks <- if (diff(log10(domain)) >= 1) 10^powers else pretty(domain, 4)
  } else if (s$scale == "linear") breaks <- pretty(domain, 4)
  breaks <- breaks[breaks >= domain[1] & breaks <= domain[2]]
  if (length(breaks) < 2L) breaks <- domain
  y <- rep(NA_real_, length(x))
  y[visible] <- transform(x[visible])
  clipped <- sum(v$shown$observed & (!visible | x < domain[1] | x > domain[2]), na.rm = TRUE)
  list(limits = transform(domain), at = transform(breaks), labels = dashboard_axis_number(breaks),
    y = y, visible = visible, label = preparation_axis_label(s),
    note = if (invalid) "Check the Dashboard range. Automatic limits shown." else if (clipped > 0)
      paste(session_number(clipped), "values outside the displayed scale. Time selections still include these readings."))
}
