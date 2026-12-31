# Emit only the joins required by the selected rule. Table fields stay in
# lookup, so even a user column named 'position' cannot affect the join.
point_replay <- function(a, keys) {
  p <- a$point
  rule <- p$direction
  lines <- c(
    "# Compare instants in seconds. Fail on missing or ambiguous clock times.",
    sprintf(
      "clock_text <- sub('T', ' ', lookup[[%s]], fixed = TRUE)",
      literal(p$time)
    ),
    "minute <- nchar(clock_text) == 16L",
    "clock_text[minute] <- paste0(clock_text[minute], ':00')",
    "fmt <- '%Y-%m-%d %H:%M:%S'",
    sprintf("source_zone <- %s", literal(p$zone)),
    "at <- lubridate::force_tz(as.POSIXct(clock_text, format = fmt, tz = 'UTC'),",
    "  tzone = source_zone, roll_dst = c('NA', 'NA'))",
    "stopifnot(!anyNA(at), all(format(at, fmt, tz = source_zone) == clock_text))",
    sprintf("points <- lookup[%s]", literal(keys)),
    "stopifnot(all(complete.cases(points)))",
    "keys <- paste0('key', seq_along(points))",
    "names(recording_keys) <- names(points) <- keys",
    "recording_keys$recorded <- as.numeric(prepared$Datetime)",
    "points$at <- as.numeric(at)",
    "stopifnot(!anyDuplicated(points))",
    "points$position <- seq_len(nrow(points))",
    "gap <- if ('is.implicit' %in% names(prepared)) prepared$is.implicit %in% TRUE else rep(FALSE, nrow(prepared))",
    sprintf(
      "tolerance <- %s  # seconds, including the boundary",
      literal(p$seconds)
    )
  )
  join <- function(name, condition)
    c(
      sprintf("%s <- left_join(recording_keys, points,", name),
      sprintf("  by = join_by(!!!keys, %s),", condition),
      "  na_matches = 'never', relationship = 'many-to-one')$position"
    )
  lines <- c(
    lines,
    switch(
      rule,
      exact = join("position", "recorded == at"),
      previous = join("position", "closest(recorded >= at)"),
      "next" = join("position", "closest(recorded <= at)"),
      nearest = c(
        join("earlier", "closest(recorded >= at)"),
        join("later", "closest(recorded <= at)"),
        "before <- recording_keys$recorded - points$at[earlier]",
        "after <- points$at[later] - recording_keys$recorded",
        "before[is.na(before)] <- Inf",
        "after[is.na(after)] <- Inf",
        if (p$ties == "block")
          "stopifnot(!any(!gap & before == after & before > 0 & before <= tolerance))",
        sprintf(
          "position <- ifelse(before %s after, earlier, later)",
          if (p$ties == "later") "<" else "<="
        )
      )
    ),
    "# A negative difference means the source was earlier. Never fill a recording gap.",
    "difference <- points$at[position] - recording_keys$recorded",
    "position[gap | is.na(difference) | abs(difference) > tolerance] <- NA_integer_",
    "matched <- !is.na(position)",
    "stopifnot(length(position) == nrow(prepared), !nrow(prepared) || any(matched))",
    if (!p$reuse) "stopifnot(!anyDuplicated(position[matched]))",
    "print(table(matched))",
    "print(summary(difference[matched]))",
    "print(c(reused = sum(tabulate(position, nbins = nrow(points)) > 1L)))"
  )
  c(
    lines,
    vapply(
      seq_along(a$fields),
      function(i) {
        sprintf(
          "prepared[[%s]] <- lookup[[%s]][position]",
          literal(a$targets[i]),
          literal(a$fields[i])
        )
      },
      ""
    )
  )
}
