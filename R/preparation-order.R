# Column references in the recording, never field names from lookup tables.
preparation_step_inputs <- function(step) {
  a <- step$parameters$arguments
  if (step$type == "annotate") {
    parts <- annotation_sections(a)
    return(c(
      if (!a$create) a$column,
      if (any(vapply(parts, function(p) p$operator != "all", logical(1))))
        parts[[1]]$channel
    ))
  }
  if (step$type == "match_table") {
    levels <- match_levels(a$spec)
    used <- levels$key[nzchar(a$mapping)]
    return(c(
      levels$column[levels$key == "category" & nzchar(a$mapping)],
      if ("numeric_bin" %in% used) a$spec$other$numeric_bin$variable
    ))
  }
  if (step$type == "grouping" && a$action != "remove")
    return(c(
      if ("category" %in% a$keys)
        c(a$other$category$columns, a$other$category$variable),
      if ("numeric_bin" %in% a$keys) a$other$numeric_bin$variable,
      if ("attached_state" %in% a$keys) a$other$attached_state$columns
    ))
  if (step$type == "photoperiod" && a$method == "existing")
    return("photoperiod.state")
  if (step$type == "select_variables" && a$mode != "necessary")
    return(a$columns)
  c(a$variable, if (step$type %in% c("invalidate", "variability")) a$source)
}

preparation_order_label <- function(step) {
  if (step$type == "match_table")
    return(paste("Match", step$parameters$arguments$source$name))
  map <- preparation_call_map()
  map$label[match(step$type, map$type)]
}

# Check only newly crossed dependencies. Refer to positions in the unchanged
# recipe. Step IDs survive dragging a block or moving its creator down.
preparation_order_conflict <- function(previous, proposed) {
  ids <- function(x) vapply(x$steps, function(s) s$id, "")
  original <- match(ids(proposed), ids(previous))
  outputs <- lapply(previous$steps, preparation_step_outputs)
  added <- unlist(outputs, use.names = FALSE)
  creator <- rep(seq_along(outputs), lengths(outputs))
  for (j in seq_along(original)) {
    uses <- preparation_step_inputs(proposed$steps[[j]])
    from <- creator[match(uses, added)]
    i <- original[j]
    hits <- which(from < i & match(from, original) > j)
    if (!length(hits)) next
    k <- from[hits[1]]
    return(paste0(
      "Step ",
      i,
      " (",
      preparation_order_label(previous$steps[[i]]),
      ") needs \u201c",
      uses[hits[1]],
      "\u201d from step ",
      k,
      " (",
      preparation_order_label(previous$steps[[k]]),
      ")."
    ))
  }
  NULL
}

# A proposed alternative must satisfy every dependency and the normal recipe
# checks. No change happens until the user accepts exactly this proposal.
preparation_order_review <- function(previous, proposed, context) {
  issue <- preparation_order_conflict(previous, proposed)
  if (is.null(issue)) return(NULL)
  alternative <- tryCatch(
    {
      candidate <- preparation_reconnect_order(previous, proposed, context)
      remaining <- preparation_order_conflict(previous, candidate)
      if (is.null(remaining)) validate_preparation_recipe(candidate, context)
    },
    llw_error = function(e) NULL
  )
  list(reason = issue, alternative = alternative)
}

preparation_order_changes <- function(previous, proposed) {
  ids <- vapply(previous$steps, function(s) s$id, "")
  t <- shiny::tags
  t$ul(
    class = "text-break",
    lapply(seq_along(proposed$steps), function(i) {
      step <- proposed$steps[[i]]
      j <- match(step$id, ids)
      before <- previous$steps[[j]]$parameters$arguments
      after <- step$parameters$arguments
      if (identical(before, after)) return(NULL)
      changed <- function(label, from, to) {
        if (!identical(from, to))
          t$div(label, " \u00b7 ", t$strong(from), " \u2192 ", t$strong(to))
      }
      t$li(
        t$strong(paste("Step", j, "\u2192", i, "\u00b7", preparation_order_label(step))),
        changed("Input", before$variable, after$variable),
        if (step$type %in% c("invalidate", "variability"))
          changed("Check", before$source, after$source),
        if (preparation_value_step(step))
          changed(
            "Write to",
            before$output %||% before$variable,
            after$output %||% after$variable
          )
      )
    })
  )
}

preparation_order_dialog <- function(ns, previous, review) {
  offer <- !is.null(review$alternative)
  t <- shiny::tags
  shiny::modalDialog(
    title = if (offer) "Change the input to move this step?" else
      "Order unchanged",
    t$p(class = "text-break", review$reason),
    if (offer)
      shiny::tagList(
        t$p(
          "The proposed order would change which measurement this step uses."
        ),
        preparation_order_changes(previous, review$alternative),
        t$p(
          "Thresholds and conditions stay the same. Check the new preview before applying."
        )
      ) else
      t$p(
        "Keep the step that adds the column before the one that uses it. You can also edit the later step to use another column."
      ),
    easyClose = TRUE,
    footer = if (offer)
      shiny::tagList(
        shiny::actionButton(
          ns("order_keep"),
          "Keep current order",
          class = "btn-primary"
        ),
        shiny::actionButton(
          ns("order_accept"),
          "Move with these changes",
          class = "btn-outline-primary"
        )
      ) else shiny::modalButton("Close")
  )
}
