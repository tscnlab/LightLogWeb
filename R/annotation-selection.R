# Carry only the rows drawn for this interval. Read the cached Dashboard data
# once, without re-opening the original dataset on pointer or field changes.
annotation_visit <- function(v, view, record) {
  if (v$limited) return(v)
  data <- dplyr::ungroup(view$data)
  labels <- intersect(annotation_columns(record$recipe), names(data))
  columns <- unique(c(preparation_identity_columns(data), "Datetime", v$variable, labels,
    intersect("is.implicit", names(data))))
  part <- as.data.frame(lapply(data[columns], function(x) x[v$shown$row]),
    check.names = FALSE, stringsAsFactors = FALSE)
  stopifnot(identical(as.numeric(part$Datetime), v$shown$time))
  steps <- Filter(function(s) s$enabled && s$type == "annotate", record$recipe$steps)
  v$annotation <- list(data = part, labels = labels,
    applied = unlist(lapply(steps, function(s) annotation_sections(s$parameters$arguments)), recursive = FALSE),
    protected = unique(c(names(data), names(view$snapshot$raw_data), preparation_output_names(record$recipe))),
    retimed = any(vapply(record$recipe$steps, annotation_time_change, logical(1))),
    conflict = isTRUE(dashboard_variable_metadata(record, v$variable)$conflict))
  v
}

annotation_stamp <- function(v, x) {
  single <- all(coverage_clock(x, v$zone, "%Y-%m-%d") == as.character(v$date))
  pattern <- if (single) "%H:%M:%S" else "%Y-%m-%d %H:%M:%S"
  if (v$zone != "UTC") pattern <- paste(pattern, "%z")
  coverage_clock(x, v$zone, pattern)
}

annotation_parse <- function(v, text) {
  text <- trimws(text)
  date <- format(v$date, "%Y-%m-%d")
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} ", text)) {
    date <- substr(text, 1, 10)
    text <- substr(text, 12, nchar(text))
  }
  fraction <- regmatches(text, regexpr("\\.[0-9]+", text))
  text <- sub("\\.[0-9]+", "", text)
  stamp <- preparation_local_instant(date, text, v$zone)
  as.numeric(preparation_instant(stamp)) + if (length(fraction)) as.numeric(fraction) else 0
}

annotation_pick <- function(v, bounds, width = 800) {
  time <- v$shown$time
  stamp <- time[!v$shown$generated]
  if (!length(stamp) || !all(is.finite(bounds))) return(NULL)
  if (length(bounds) == 1L) {
    closest <- which.min(abs(stamp - bounds))
    tolerance <- 6 * diff(v$xlim) / max(1, width - 95)
    if (abs(stamp[closest] - bounds) > tolerance) return(NULL)
    return(rep(stamp[closest], 2L))
  }
  bounds <- sort(bounds)
  stamp <- stamp[stamp >= bounds[1] & stamp <= bounds[2]]
  if (length(stamp)) range(stamp) else NULL
}

annotation_preview <- function(v, form, picked = NULL, original = NULL) {
  data <- v$annotation$data
  if (!nrow(data)) annotation_abort("No readings in this window. Use the arrows or choose a wider time span.")
  if (v$annotation$retimed)
    annotation_abort("Annotate the original readings before a clock correction or aggregation.")
  manual <- nzchar(form$start) || nzchar(form$end)
  if (!manual && form$operator == "all")
    annotation_abort("Click a reading, drag across the plot, enter times or choose a threshold.")
  if (manual) {
    if (!nzchar(form$start)) annotation_abort("Enter the start time.")
    text <- c(form$start, if (nzchar(form$end)) form$end else form$start)
    bounds <- if (!is.null(picked) && identical(text, annotation_stamp(v, picked))) picked else
      unname(vapply(text, function(x) annotation_parse(v, x), numeric(1)))
    if (diff(bounds) < 0 || bounds[1] < v$xlim[1] || bounds[2] > v$xlim[2] ||
        (v$event$kind == "day" && v$inside > 0L && bounds[2] >= v$event$to))
      annotation_abort("Keep both times inside this plot, with the start first.")
  } else bounds <- range(v$shown$time)
  fixed <- manual && (is.null(original) || !is.null(original$targets) || form$operator == "all")
  rows <- which(!v$shown$generated & v$shown$time >= bounds[1] & v$shown$time <= bounds[2])
  if (nzchar(form$file)) rows <- rows[as.character(v$shown$file[rows]) == form$file]
  if (!length(rows)) annotation_abort("No recorded readings here. Gaps and generated rows stay empty.")
  keys <- preparation_identity_columns(data)
  files <- unique(as.data.frame(lapply(data[keys], function(x) as.character(x[rows])),
    stringsAsFactors = FALSE))
  rownames(files) <- NULL
  same <- manual && !is.null(original) && identical(bounds, original$bounds) &&
    identical(form$file, annotation_restore(v, original)$file)
  if (same) files <- original$files
  groups <- annotation_scope(data, files, bounds)
  if (fixed && bounds[1] == bounds[2] && nrow(files) > 1L)
    annotation_abort("Several recordings share this time. Choose one recording.")
  if (fixed && any(vapply(groups, function(i) anyDuplicated(v$shown$time[i]) > 0L, logical(1))))
    annotation_abort("Duplicate times within a recording make this hand selection ambiguous.")
  create <- !nzchar(form$use)
  column <- trimws(if (create) form$column else form$use)
  label <- trimws(form$label)
  if (!create && !column %in% v$annotation$labels)
    annotation_abort("Choose an existing annotation column.")
  if (create && column %in% v$source$later_annotations)
    annotation_abort(paste("A later Annotate step creates", paste0(column, "."),
      "Choose another name here. To edit that column, use its step's gear in Prepare."))
  if (create && column %in% v$annotation$protected)
    annotation_abort("That name is already in use. Choose another or select an existing annotation.")
  if (form$operator != "all" && (v$annotation$conflict || v$unit == "unit not specified"))
    annotation_abort("Confirm a consistent measurement unit before setting a threshold.")
  if (form$operator != "all" && !nzchar(trimws(form$threshold)))
    annotation_abort(paste("Enter a threshold in", v$unit))
  policy <- if (create || !nzchar(form$policy)) "fill" else form$policy
  # Empty text fields may preview a scope, but never become a saved step.
  ready <- nzchar(column) && nzchar(label) && (create || nzchar(form$policy))
  a <- annotation_arguments(list(column = if (nzchar(column)) column else "unnamed_annotation",
    create = create, label = if (nzchar(label)) label else "(enter a label)", policy = policy,
    channel = v$variable, unit = v$unit, operator = form$operator,
    threshold = if (form$operator != "all") suppressWarnings(as.numeric(form$threshold)),
    zone = v$zone, bounds = bounds, files = files,
    targets = if (same && !is.null(original$targets)) original$targets else if (fixed)
        lapply(groups, function(i) v$shown$time[i])))
  hit <- annotation_resolve(data, a)
  disjoint <- !create && column %in% v$annotation$draft && !any(!is.na(hit$old))
  list(args = a, hit = hit, ready = (ready || (disjoint && nzchar(label))) && any(hit$write),
    choose = !create && !disjoint && !nzchar(form$policy), labelled = nzchar(label), named = nzchar(column))
}
