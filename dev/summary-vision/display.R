number_label <- function(x) {
  format(round(x, if (abs(x) >= 1000) 0 else 1), big.mark = ",", trim = TRUE, scientific = FALSE)
}
short_id <- function(x) sub("^IZTECH_", "", x)
date_range_label <- function(first, last) {
  if (first == last) return(format(first, "%d %b %Y"))
  if (format(first, "%Y-%m") == format(last, "%Y-%m"))
    return(paste0(format(first, "%d"), "–", format(last, "%d %b %Y")))
  paste(format(first, "%d %b %Y"), "to", format(last, "%d %b %Y"))
}
daily_clock <- function(seconds, minutes) {
  if (is.finite(seconds)) return(sprintf("%02d:%02d", as.integer(seconds %/% 3600), as.integer(seconds %% 3600 %/% 60)))
  if (isTRUE(minutes == 0)) "Not reached" else "Unavailable"
}
count_label <- function(n, singular, plural = paste0(singular, "s")) paste(n, if (n == 1) singular else plural)
coverage_caption <- function(view) {
  x <- view$overall
  paste0(x$used, " of ", x$days, " participant-days included",
    if (x$excluded) paste0(" · ", x$excluded, " excluded"),
    if (x$unavailable) paste0(" · ", x$unavailable, " unavailable"))
}
table_tag <- function(headings, rows, caption, hidden_head = FALSE, hierarchy = FALSE) {
  tags$table(class = "sv-table", tags$caption(class = "visually-hidden", caption),
    if (hierarchy) tags$colgroup(tags$col(class = "sv-col-name"),
      tags$col(class = "sv-col-value"), tags$col(class = "sv-col-coverage")),
    tags$thead(class = if (hidden_head) "visually-hidden",
      tags$tr(lapply(headings, function(x) tags$th(scope = "col", x)))), tags$tbody(rows))
}
metric_cell <- function(x, view) {
  enough <- is.finite(x$value)
  label <- if (enough) paste(number_label(x$value), view$unit) else
    if (x$unavailable) "Unavailable" else "Excluded"
  tags$strong(class = if (enough) "sv-value" else "sv-warning", label)
}
coverage_cell <- function(x) {
  tags$span(paste0(x$used, "/", x$days, " days"),
    if (is.finite(x$recorded_h) && is.finite(x$expected_h))
      tags$small(paste0(number_label(x$recorded_h), "/", number_label(x$expected_h), " h recorded")),
    if (x$excluded) tags$small(class = "sv-warning", paste(x$excluded, "excluded")),
    if (x$unavailable) tags$small(class = "sv-warning", paste(x$unavailable, "unavailable")),
    if (x$partial) tags$small(class = "sv-warning", paste(x$partial, "partial included")),
    if (isTRUE(x$contributing_h != x$recorded_h))
      tags$small(paste(number_label(x$contributing_h), "h used")))
}

# Native buttons drive Bootstrap's existing disclosure, with the full table
# remaining usable by keyboard. Only the leaf that opens needs a daily table.
disclose_button <- function(id, label, open = FALSE) {
  tags$button(type = "button", class = "sv-disclose", `data-bs-toggle` = "collapse",
    `data-bs-target` = paste0("#", id), `aria-controls` = id,
    `aria-expanded` = if (open) "true" else "false",
    tags$span(class = "sv-chevron", `aria-hidden` = "true"), label)
}
detail_row <- function(id, content, open = FALSE) {
  tags$tr(class = "sv-nested-row", tags$td(colspan = 3,
    tags$div(id = id, class = if (open) "collapse show sv-branch" else "collapse sv-branch", content)))
}
overview_row <- function(key, label, open_id = NULL, open = FALSE) {
  tags$tr(class = if (key == "overall") "sv-overall" else "sv-overview-row",
    tags$th(scope = "row", if (is.null(open_id)) label else disclose_button(open_id, label, open),
      shiny::uiOutput(paste0("label_", key), inline = TRUE)),
    tags$td(shiny::uiOutput(paste0("value_", key), inline = TRUE)),
    tags$td(shiny::uiOutput(paste0("cover_", key), inline = TRUE)))
}

hierarchy_table <- function(members, by_sex) {
  headings <- c(if (by_sex) "Group or participant" else "Participant", "Mean per day", "Coverage")
  people_rows <- function(ids) {
    lapply(ids, function(id) {
      key <- short_id(id)
      target <- paste0("days_", key)
      htmltools::tagList(overview_row(key, key, target), detail_row(target,
        shiny::uiOutput(paste0("daily_", key))))
    })
  }
  person_table <- function(ids, label) {
    # Sized batches keep dozens of names out of the first view. All people
    # continue to contribute, including those in folded branches.
    if (length(ids) <= 12L)
      return(table_tag(c("Participant", "Mean per day", "Coverage"), people_rows(ids), label, TRUE, TRUE))
    batches <- split(ids, ceiling(seq_along(ids) / 10L))
    tags$div(class = "sv-batches", lapply(batches, function(batch) {
      tags$details(tags$summary(paste(short_id(batch[1L]), "to", short_id(tail(batch, 1L)))),
        table_tag(c("Participant", "Mean per day", "Coverage"), people_rows(batch), label, hierarchy = TRUE))
    }))
  }
  if (by_sex) {
    branches <- lapply(unique(members$sex), function(sex) {
      ids <- members$Id[members$sex == sex]
      key <- paste0("sex_", tolower(sex))
      target <- paste0("members_", key)
      open <- nrow(members) <= 12L
      htmltools::tagList(overview_row(key, sex, target, open), detail_row(target,
        person_table(ids, paste(sex, "participants")), open))
    })
  } else if (nrow(members) > 12L) {
    branches <- tags$tr(class = "sv-nested-row", tags$td(colspan = 3,
      person_table(members$Id, "Participant means")))
  } else {
    branches <- people_rows(members$Id)
  }
  table_tag(headings, htmltools::tagList(overview_row("overall", "Overall"), branches),
    "Mean daily exposure and recording coverage at each level", hierarchy = TRUE)
}

daily_table <- function(view, id) {
  days <- view$days[view$days$Id == id, ]
  if (!nrow(days)) return(NULL)
  crossing <- view$focus == "duration_above_250"
  entries <- lapply(seq_len(nrow(days)), function(i) {
    x <- days[i, ]
    value <- if (x$status == "Included") paste(number_label(x$value), view$unit) else x$status
    fields <- list("Daily value" = value)
    if (crossing) fields[["First reached"]] <- if (x$status == "Included") daily_clock(x$first_s, x$value) else "Unavailable"
    recorded <- if (is.finite(x$recorded_h)) paste0(number_label(x$recorded_h), " of ", number_label(x$expected_h), " h") else "Unknown"
    fields[["Recorded"]] <- htmltools::tagList(tags$span(recorded), tags$small(
      if (nzchar(x$note)) x$note else x$status))
    list(date = format(x$date, "%d %b %Y"), fields = fields)
  })
  rows <- lapply(entries, function(entry) {
    tags$tr(tags$th(scope = "row", entry$date), lapply(unname(entry$fields), tags$td))
  })
  cards <- lapply(entries, function(entry) {
    tags$li(tags$strong(entry$date), tags$dl(lapply(names(entry$fields), function(label) {
      tags$div(tags$dt(label), tags$dd(entry$fields[[label]]))
    })))
  })
  caption <- paste(short_id(id), view$metric, "by date in", view$zone)
  warnings <- days[nzchar(days$diagnostic), c("date", "diagnostic")]
  notes <- if (nrow(warnings)) tags$details(class = "sv-diagnostics",
    tags$summary("LightLogR calculation notes"),
    lapply(unique(warnings$diagnostic), function(message) {
      dates <- warnings$date[warnings$diagnostic == message]
      tags$div(tags$strong(paste(format(dates, "%d %b"), collapse = ", ")),
        tags$p(if (grepl("first_timing_above_250", message, fixed = TRUE))
          "The 250 lx threshold was never reached on these dates. The duration is a measured zero."
          else if (grepl("24 h", message, fixed = TRUE)) "LightLogR flagged a partial calendar day for its stability calculation."
          else message))
    }))
  htmltools::tagList(tags$p(class = "sv-day-heading", caption),
    tags$div(class = "sv-day-table", table_tag(c("Date", names(entries[[1L]]$fields)), rows, caption)),
    tags$ul(class = "sv-day-list", `aria-label` = caption, cards), notes)
}

plot_caption <- function(view, mode) {
  n <- sum(view$days$status == "Included")
  scope <- participant_scope(view)
  if (mode == "dots") return(paste0(scope, " · ", count_label(n, "dot"), ". Each dot is one included participant-day."))
  panels <- if (mode == "hist_groups") paste0(" Panels separate ", if (view$by_sex) "sex groups" else "participants",
    " using the same intervals and scales.") else ""
  paste0(scope, " · ", count_label(n, "included participant-day"), ". Bar height counts days in each interval.", panels)
}
daily_plot <- function(view, mode) {
  days <- view$days
  x_label <- if (view$focus == "dose") "Daily light dose (lx·h)" else paste0(view$metric, " (min)")
  if (mode != "dots") {
    counts <- histogram_counts(view, mode == "hist_groups")
    y_max <- max(c(1, counts$days))
    ticks <- unique(round(pretty(c(0, y_max), n = 3)))
    p <- ggplot2::ggplot(counts, ggplot2::aes(xmin = left, xmax = right, ymin = 0, ymax = days)) +
      ggplot2::geom_rect(fill = "#27858B", colour = "white", linewidth = .45) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(.01, .025))) +
      ggplot2::scale_y_continuous(breaks = ticks[ticks >= 0 & ticks <= y_max],
        limits = c(0, y_max), expand = ggplot2::expansion(mult = c(0, .08))) +
      ggplot2::labs(y = "Participant-days")
    if (mode == "hist_groups") p <- p + ggplot2::facet_wrap(~panel, ncol = 1, scales = "fixed")
  } else {
    ids <- rev(unique(days$Id))
    points <- dplyr::filter(days, status == "Included") |>
      dplyr::mutate(y = match(Id, ids) + if (dplyr::n() == 1L) 0 else
        seq(-.22, .22, length.out = dplyr::n()), .by = Id)
    upper <- max(c(4, points$value))
    ticks <- pretty(c(0, upper), n = 4)
    p <- ggplot2::ggplot(points, ggplot2::aes(x = value, y = y)) +
      ggplot2::geom_hline(yintercept = seq_along(ids), colour = "#d5e0dc", linewidth = .45) +
      ggplot2::geom_point(shape = 21, size = 3, stroke = .7, colour = "#0B5360", fill = "#24818A") +
      ggplot2::scale_x_continuous(limits = c(0, upper), breaks = ticks[ticks >= 0 & ticks <= upper],
        expand = ggplot2::expansion(mult = c(.04, .055), add = c(.15, .15))) +
      ggplot2::scale_y_continuous(breaks = seq_along(ids), labels = short_id(ids),
        limits = c(.48, length(ids) + .52), expand = c(0, 0)) + ggplot2::labs(y = NULL)
    missing <- setdiff(ids, points$Id)
    if (length(missing)) p <- p + ggplot2::annotate("text", x = 0, y = match(missing, ids),
      label = "No eligible day", hjust = 0, size = 3.5, colour = "#80501e")
  }
  p + ggplot2::labs(x = x_label) + ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = "#e3eae7", linewidth = .4),
      axis.text = ggplot2::element_text(colour = "#263f47"),
      strip.text = ggplot2::element_text(hjust = 0, face = "bold"),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 7)),
      plot.margin = ggplot2::margin(4, 10, 4, 4))
}

plot_description <- function(view, mode) {
  days <- dplyr::filter(view$days, status == "Included")
  description <- if (mode == "dots") {
    ranges <- vapply(split(days$value, days$Id), function(x) {
      paste(number_label(min(x)), "to", number_label(max(x)), view$unit)
    }, character(1))
    paste(short_id(names(ranges)), ranges, collapse = ". ")
  } else {
    counts <- histogram_counts(view, mode == "hist_groups")
    paste(vapply(split(counts, counts$panel), function(x) {
      nz <- x[x$days > 0, ]
      bins <- paste0(nz$left, " to ", nz$right, " ", view$unit, " (", nz$days, ")")
      paste0(x$panel[1], ": ", if (nrow(nz)) paste(bins, collapse = ", ") else "no eligible days")
    }, character(1)), collapse = ". ")
  }
  paste(view$label, view$metric, view$zone, paste(plot_caption(view, mode), description), sep = ". ")
}
