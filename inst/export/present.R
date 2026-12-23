# All variable text is literal data. Heading IDs, image paths and the
# parameter keys are fixed by the application.
clean_text <- function(v) {
  v <- enc2utf8(as.character(v))
  v[is.na(v)] <- "Unspecified"
  gsub("[[:cntrl:]]", " ", v)
}
literal <- function(v) {
  # Numeric references cannot start Markdown, a shortcode or a raw block.
  chars <- utf8ToInt(clean_text(v))
  paste0(sprintf("&#%d;", chars), collapse = "")
}
raw_block <- function(kind, x) {
  cat("\n\n```{=", kind, "}\n", x, "\n```\n\n", sep = "")
}
draw_table <- function(t, fmt, id) {
  t[] <- lapply(t, clean_text)
  right <- intersect(
    names(t),
    c(
      "Mean",
      "People",
      "Series",
      "Days used",
      "Met",
      "Below",
      "Unknown",
      "Days",
      "Value",
      "Result",
      "Used"
    )
  )
  if (fmt == "pdf") {
    # gt does not provide a Typst writer. Preserve the same labels,
    # values and numeric alignment with a native paginated table.
    cell <- function(x) {
      # Keep Quarto shortcodes and Typst syntax inside uploaded labels inert.
      codes <- paste(sprintf("\\u{%x}", utf8ToInt(x)), collapse = "")
      paste0('text("', codes, '")')
    }
    header <- paste0(
      "strong(",
      vapply(names(t), cell, ""),
      ")",
      collapse = ", "
    )
    cells <- paste(
      vapply(as.vector(t(as.matrix(t))), cell, ""),
      collapse = ",\n"
    )
    widths <- switch(
      names(t)[1],
      Card = c(2.4, 1.05, 1.35),
      Participant = c(2.4, 1, 1, 1.2, 1),
      Selection = if (ncol(t) == 5) c(2, 1.1, .9, 1, 1.4) else
        c(2.2, 1.25, 1, 1.1),
      Variable = c(1.45, 1.6, 1, 1.7),
      Measure = c(2.4, 1),
      rep(1, ncol(t))
    )
    col <- paste0(widths, "fr", collapse = ",")
    align <- paste(ifelse(names(t) %in% right, "right", "left"), collapse = ",")
    raw_block(
      "typst",
      paste0(
        "#block(width: 100%)[\n#set text(size: 9pt)\n#table(columns: (",
        col,
        "),
 align: (",
        align,
        "), inset: 5pt, stroke: none,
 fill: (_,y) => if y == 0 { rgb(\"d9eceb\") } else if calc.even(y) {rgb(\"f2f6f5\")} else {white},
 table.header(",
        header,
        "),\n",
        cells,
        ")\n]"
      )
    )
  } else {
    g <- gt::gt(t, id = id) |>
      gt::tab_options(
        table.width = gt::pct(100),
        table.layout = "auto",
        table.font.size = gt::px(15),
        table.font.names = c("Arial", "sans-serif"),
        column_labels.font.weight = "bold",
        column_labels.background.color = "#DCEDEC",
        table.font.color = "#152F39",
        table.border.top.color = "#096b76",
        table.border.bottom.color = "#bad1d1",
        row.striping.background_color = "#F3F7F6",
        data_row.padding = gt::px(7)
      ) |>
      gt::opt_row_striping()
    if (length(right))
      g <- gt::cols_align(g, "right", columns = tidyselect::all_of(right))
    if (fmt == "html")
      raw_block(
        "html",
        paste0('<div class="s8-data">', gt::as_raw_html(g), "</div>")
      ) else
      raw_block(
        "openxml",
        gt::as_word(g, split = FALSE, keep_with_next = FALSE)
      )
  }
}
emit_report <- function(report, keys) {
  stopifnot(identical(keys, names(report$sections)))
  fmt <- report$format
  cat(
    "\n\n**",
    literal(report$name),
    "**\n\n",
    literal(report$extent),
    "\n\n",
    sep = ""
  )
  # Start each pair of charts on a new sheet. This keeps the note about
  # the selected interval on the same page as its day profile.
  page <- function() {
    if (fmt == "pdf") raw_block("typst", "#pagebreak(weak: true)")
    if (fmt == "docx")
      raw_block("openxml", '<w:p><w:r><w:br w:type="page"/></w:r></w:p>')
  }
  after_pair <- FALSE
  for (key in keys) {
    if ((key == "plots" && key != keys[1]) || after_pair) page()
    cat("\n\n## ", report$labels[[key]], " {#section-", key, "}\n\n", sep = "")
    blocks <- report$sections[[key]]
    after_pair <- key == "plots" &&
      length(blocks) > 0 &&
      length(blocks) %% 2L == 0L
    for (i in seq_along(blocks)) {
      if (key == "plots" && i > 1L && i %% 2L == 1L) page()
      b <- blocks[[i]]
      cat(
        "\n\n### ",
        literal(b$title),
        " {#item-",
        key,
        "-",
        i,
        "}\n\n",
        sep = ""
      )
      for (t in b$text) if (nzchar(t)) cat(literal(t), "\n\n", sep = "")
      if (NROW(b$table)) draw_table(b$table, fmt, paste0("report", key, i))
      for (t in b$notes) cat(literal(t), "\n\n", sep = "")
      if (length(b$figure)) {
        stopifnot(
          b$figure %in%
            paste0(c("coverage", "summary", "visualize", "metrics"), ".png")
        )
        if (fmt == "html") {
          id <- paste0("chart-", i)
          raw_block(
            "html",
            paste0(
              '<div class="s8-chart">',
              '<input type="checkbox" class="s8-zoom" id="zoom-',
              i,
              '" aria-controls="',
              id,
              '">',
              '<label for="zoom-',
              i,
              '">Enlarge plot</label>',
              '<div class="s8-image" id="',
              id,
              '" tabindex="0" role="region" aria-labelledby="item-plots-',
              i,
              '">',
              '<img alt="',
              literal(if (length(b$alt)) b$alt else b$title),
              '" src="',
              knitr::image_uri(b$figure),
              '">',
              '</div></div>'
            )
          )
          next
        }
        cat(
          "\n\n![](",
          b$figure,
          "){width=100% fig-alt=\"",
          literal(if (length(b$alt)) b$alt else b$title),
          "\"}\n\n",
          sep = ""
        )
      }
    }
  }
}
