options(width = 140)
source_root <- '/private/tmp/llw-m9-s4-r2-ywi_xv2e/source'
pkgload::load_all(source_root, quiet = TRUE)
cat('Frozen source:', source_root, '\n', R.version.string, '\n')
for (p in c('LightLogR','dplyr','lubridate','pkgload')) cat(p, as.character(packageVersion(p)), '\n')
cat('Inputs: synthetic instants and declared coordinate pairs in this script; no imported research observations.\n')
checks <- list()
check <- function(label, ok, detail = NULL) {
  checks[[label]] <<- isTRUE(ok)
  cat(if (isTRUE(ok)) 'PASS' else 'FAIL', label, '\n')
  if (!is.null(detail)) print(detail)
}
err <- function(expr) tryCatch({ force(expr); NULL }, error = conditionMessage)
src <- function(times, zone = 'Europe/Berlin', id = 'A', file = 'recording1') {
  data <- data.frame(Id = rep(id, length.out = length(times)),
    Datetime = lubridate::with_tz(as.POSIXct(times, tz = 'UTC'), zone),
    MEDI = rep(100, length(times)), file_group_id = rep(file, length.out = length(times)))
  grouping_source(new_dataset_record(data, 'Independent temporal probe', new_source_manifest('synthetic')))
}
spec <- function(keys, ..., zone = 'prepared') new_grouping_spec(keys, zone, temporal = list(...))

# R01: the next midnight is a necessary interval boundary; old Local hour remains usable.
s <- src(as.POSIXct('2018-11-03 12:00:00', tz = 'America/Sao_Paulo'), 'America/Sao_Paulo')
e <- err(grouping_evaluate(s, spec('interval')))
check('R01 next-midnight rejection', !is.null(e) && grepl('2018-11-04', e), e)
check('legacy Local hour preserved on same data', grouping_evaluate(s, new_grouping_spec('local_hour'))$groups == 1)

# An Outside segment ends at the next start, which is nonexistent in this case.
s <- src(as.POSIXct('2026-03-28 23:00:00', tz = 'Europe/Berlin'))
w <- spec('clock_window', clock_window = list(start = '02:30', end = '03:30'))
e <- err(grouping_evaluate(s, w))
check('outside segment validates its next start boundary', !is.null(e), e)
if (is.null(e)) print(grouping_key_frame(s, spec = w)[, 'clock_window', drop = FALSE])
e <- err(grouping_evaluate(s, spec('recording_day', recording_day = list(start = '02:30'))))
check('recording day rejects same missing next boundary', !is.null(e), e)

# Independent day labels are membership in the union of public physical Day intervals,
# not membership in only the interval carrying the row's local calendar date.
loc <- list(latitude = 48.1, longitude = 11.5, depression = 6)
for (zone in c('Europe/Berlin', 'Pacific/Honolulu', 'Pacific/Kiritimati', 'America/New_York')) {
  times <- seq(as.POSIXct('2026-01-05', tz = zone), as.POSIXct('2026-01-07', tz = zone) - 1800, by = 1800)
  s <- src(times, zone)
  public <- LightLogR::photoperiod(c(loc$latitude, loc$longitude), seq(as.Date('2026-01-02'), as.Date('2026-01-10'), by = 'day'), zone, 6)
  valid <- is.finite(as.numeric(public$dawn)) & is.finite(as.numeric(public$dusk)) & public$dawn < public$dusk
  expected <- vapply(times, function(t) any(t >= public$dawn[valid] & t < public$dusk[valid]), logical(1))
  before <- serialize(s$data, NULL)
  got <- grouping_key_frame(s, spec = spec(c('photoperiod', 'photoperiod_counter'), solar = loc))
  mismatch <- which((got$photoperiod == 'Day') != expected)
  check(paste('solar physical interval membership', zone), !length(mismatch))
  if (length(mismatch)) {
    cat('Mismatch rows:', length(mismatch), 'of', length(times), '\n')
    print(head(data.frame(time = format(times[mismatch], tz = zone, usetz = TRUE), expected = ifelse(expected[mismatch], 'Day', 'Night'),
      observed = got$photoperiod[mismatch], counter = got$photoperiod_counter[mismatch]), 8))
    print(public[public$date %in% as.Date(c('2026-01-05', '2026-01-06')), c('date','dawn','dusk')])
  }
  check(paste('rows immutable', zone), identical(before, serialize(s$data, NULL)))
}

# R02: public solar calendar identifies a complete intervening Unknown span.
cal <- seq(as.Date('2026-01-01'), as.Date('2026-12-31'), by = 'day')
polar <- suppressWarnings(LightLogR::photoperiod(c(69.65, 18.96), cal, 'Europe/Oslo', 6))
ok <- is.finite(as.numeric(polar$dawn)) & is.finite(as.numeric(polar$dusk)) & polar$dawn < polar$dusk
unknown <- which(!ok)
runs <- rle(!ok)
ends <- cumsum(runs$lengths)
starts <- ends - runs$lengths + 1L
internal <- which(runs$values & starts > 1L & ends < length(ok))
stopifnot(length(internal) > 0L)
chosen <- internal[[1L]]
left <- starts[[chosen]] - 1L
right <- ends[[chosen]] + 1L
cat('R02 selected Unknown span:', as.character(cal[starts[[chosen]]]), 'to', as.character(cal[ends[[chosen]]]), '\n')
if (is.finite(left) && is.finite(right)) {
  s <- src(c(polar$dawn[left] + 1, polar$dawn[right] + 1), 'Europe/Oslo')
  p <- spec('photoperiod_counter', solar = list(latitude = 69.65, longitude = 18.96, depression = 6))
  got <- grouping_key_frame(s, spec = p)$photoperiod_counter
  check('R02 unobserved Unknown span restarts numbering', all(grepl('period 1', got)), got)
  times <- as.POSIXct(paste(cal[starts[[chosen]] + 0:1], '12:00:00'), tz = 'Europe/Oslo')
  s <- src(rep(times, 2), 'Europe/Oslo', file = c('one', 'one', 'two', 'two'))
  got <- grouping_key_frame(s, spec = p)$photoperiod_counter
  check('R02 Unknown keys dated and recording-qualified with no ordinal', length(unique(got)) == 4 && all(grepl('Unknown solar period', got)) && !any(grepl('period [0-9]', got)), got)
}

# Pure state adjunct to later visible acceptance: applied custom snapshots versus Follow main.
s <- src(as.POSIXct('2026-01-05', tz = 'UTC') + 0:95 * 900)
m30 <- spec(c('participant','interval'), interval = list(minutes = 30))
m120 <- spec(c('participant','interval'), interval = list(minutes = 120))
st <- new_grouping_state(s, m30)
st <- grouping_apply_plot(grouping_edit_plot(st, s, 'custom'), s)
st$main_applied <- m120
check('applied custom settings survive main update', resolve_plot_grouping(st$plot_applied, st$main_applied)$temporal$interval$minutes == 30)
check('Follow main resolves current settings', resolve_plot_grouping(new_plot_grouping('inherit'), st$main_applied)$temporal$interval$minutes == 120)
st <- grouping_edit_plot(st, s, 'custom', 'participant')
st <- grouping_edit_plot(st, s, 'custom', c('participant','interval'))
check('R05 custom reselect retains original copied interval', st$plot_draft$spec$temporal$interval$minutes == 30, st$plot_draft$spec$temporal$interval$minutes)

cat('\nIndependent probe summary\n')
print(data.frame(check = names(checks), passed = unlist(checks), row.names = NULL))
