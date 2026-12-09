scans_app_transcript_ui <- function(data, index, triage = NULL) {
  if (is.null(index)) {
    return(scans_app_empty_ui("Select a trajectory to inspect its path."))
  }
  id <- data$info$trajectory_id[[index]]
  spans <- scans_app_trajectory_spans(data, id, triage = triage)
  turn_rows <- which(data$turns$trajectory_id == id)
  turn_rows <- turn_rows[
    order(
      data$turns$turn_index[turn_rows],
      data$turns$turn_id[turn_rows],
      method = "radix"
    )
  ]
  event_rows <- which(data$events$trajectory_id == id)
  event_rows <- event_rows[
    order(
      data$events$event_index[event_rows],
      data$events$event_id[event_rows],
      method = "radix"
    )
  ]

  if (length(turn_rows) == 0L && length(event_rows) == 0L) {
    return(scans_app_empty_ui("This trajectory has no turns or events."))
  }

  all_event_rows <- event_rows
  pairs <- scans_app_tool_pairs(data$events, event_rows)
  event_rows <- setdiff(event_rows, unname(pairs))

  blocks <- list()
  chips <- scans_app_exchange_chips(data, id)
  known_turn_ids <- data$turns$turn_id[turn_rows]
  event_turn_ids <- data$events$turn_id[event_rows]
  known_event_turns <- !is.na(event_turn_ids) &
    event_turn_ids %in% known_turn_ids
  if (length(event_rows) > 0L) {
    owners <- ifelse(
      known_event_turns,
      paste0("turn:", event_turn_ids),
      "run"
    )
    segments <- cumsum(c(TRUE, owners[-1L] != owners[-length(owners)]))
    event_groups <- split(event_rows, segments)
    blocks <- lapply(event_groups, function(rows) {
      turn_id <- data$events$turn_id[[rows[[1L]]]]
      if (!is.na(turn_id) && turn_id %in% known_turn_ids) {
        turn_row <- turn_rows[
          match(turn_id, data$turns$turn_id[turn_rows])
        ]
        return(list(
          event_index = data$events$event_index[[rows[[1L]]]],
          turn_index = data$turns$turn_index[[turn_row]],
          ui = scans_app_turn_ui(
            data$turns[turn_row, , drop = FALSE],
            data$events,
            rows,
            pairs,
            data$turns,
            chip = chips[[turn_id]],
            spans = spans
          )
        ))
      }
      list(
        event_index = data$events$event_index[[rows[[1L]]]],
        turn_index = NA_integer_,
        ui = scans_app_event_group_ui(
          if (length(turn_rows) == 0L) "Event stream" else "Run events",
          data$events,
          rows,
          pairs,
          data$turns,
          spans = spans
        )
      )
    })
  }
  turns_with_events <- unique(data$events$turn_id[all_event_rows])
  eventless_turn_rows <- turn_rows[
    !data$turns$turn_id[turn_rows] %in% turns_with_events
  ]
  for (turn_row in eventless_turn_rows) {
    blocks <- append(
      blocks,
      list(list(
        event_index = Inf,
        turn_index = data$turns$turn_index[[turn_row]],
        ui = scans_app_turn_ui(
          data$turns[turn_row, , drop = FALSE],
          data$events,
          integer(),
          chip = chips[[data$turns$turn_id[[turn_row]]]]
        )
      ))
    )
  }

  event_indices <- vapply(blocks, `[[`, numeric(1), "event_index")
  event_blocks <- blocks[is.finite(event_indices)]
  block_order <- order(
    vapply(event_blocks, `[[`, numeric(1), "event_index"),
    method = "radix"
  )
  ordered_blocks <- event_blocks[block_order]
  eventless_blocks <- blocks[!is.finite(event_indices)]
  eventless_blocks <- eventless_blocks[
    order(
      vapply(eventless_blocks, `[[`, integer(1), "turn_index"),
      method = "radix"
    )
  ]
  for (block in eventless_blocks) {
    ordered_blocks <- scans_app_insert_eventless_turn(ordered_blocks, block)
  }
  blocks <- lapply(ordered_blocks, `[[`, "ui")

  htmltools::tagList(
    scans_app_timeline_ui(cohort_timeline(data, id)),
    htmltools::div(
      class = "scans-app-path scans-app-chat",
      htmltools::tagList(blocks)
    )
  )
}

scans_app_insert_eventless_turn <- function(blocks, block) {
  if (length(blocks) == 0L) {
    return(list(block))
  }
  turn_indices <- vapply(blocks, `[[`, integer(1), "turn_index")
  later <- which(!is.na(turn_indices) & turn_indices > block$turn_index)
  if (length(later) > 0L) {
    return(append(blocks, list(block), after = min(later) - 1L))
  }
  earlier <- which(!is.na(turn_indices) & turn_indices < block$turn_index)
  if (length(earlier) > 0L) {
    return(append(blocks, list(block), after = max(earlier)))
  }
  append(blocks, list(block), after = 0L)
}

scans_app_tool_pairs <- function(events, rows) {
  pairs <- integer()
  if (length(rows) < 2L) {
    return(pairs)
  }
  calls <- events$call_id[rows]
  for (i in seq_len(length(rows) - 1L)) {
    first <- rows[[i]]
    second <- rows[[i + 1L]]
    call <- events$call_id[[first]]
    if (
      !scans_app_has_string(call) ||
        !identical(events$event_type[[first]], "tool_call") ||
        !identical(events$event_type[[second]], "tool_result") ||
        !identical(call, events$call_id[[second]]) ||
        sum(calls %in% call) != 2L
    ) {
      next
    }
    first_name <- events$name[[first]]
    second_name <- events$name[[second]]
    if (
      scans_app_has_string(first_name) &&
        scans_app_has_string(second_name) &&
        first_name != second_name
    ) {
      next
    }
    pairs[as.character(first)] <- second
  }
  pairs
}

scans_app_event_rows_ui <- function(
  events,
  rows,
  pairs = integer(),
  turns = NULL,
  spans = NULL
) {
  htmltools::tagList(lapply(rows, function(row) {
    result <- unname(pairs[as.character(row)])
    ev_id <- events$event_id[[row]]
    ev_spans <- if (!is.null(spans) && scans_app_has_string(ev_id)) {
      spans[[ev_id]]
    }
    ui <- scans_app_event_ui(events[row, , drop = FALSE], row, spans = ev_spans)
    if (!length(result) || is.na(result)) {
      return(ui)
    }
    result_event <- events[result, , drop = FALSE]
    turn <- if (!is.null(turns)) match(result_event$turn_id, turns$turn_id)
    recorded_result <- htmltools::tags$details(
      id = scans_app_event_dom_id(result_event$event_id[[1L]]),
      tabindex = "-1",
      class = "scans-app-event scans-app-recorded-result",
      htmltools::tags$summary("Recorded result"),
      scans_app_event_meta_ui(result_event),
      if (scans_app_has_string(result_event$text[[1L]])) {
        htmltools::tags$pre(scans_app_bounded_text(result_event$text[[1L]]))
      },
      scans_app_event_value_ui(result_event),
      scans_app_event_error_ui(result_event),
      if (length(turn) && !is.na(turn)) {
        scans_app_turn_meta(turns[turn, , drop = FALSE])
      }
    )
    htmltools::tagAppendChild(ui, recorded_result)
  }))
}

scans_app_event_group_ui <- function(
  title,
  events,
  rows,
  pairs = integer(),
  turns = NULL,
  spans = NULL
) {
  htmltools::tags$section(
    class = "scans-app-event-group",
    htmltools::tags$h2(title),
    scans_app_event_rows_ui(events, rows, pairs, turns, spans = spans)
  )
}

# Collapse the system prompt; show turn metadata below the content.
scans_app_turn_ui <- function(
  turn,
  events,
  rows,
  pairs = integer(),
  turns = NULL,
  chip = NULL,
  spans = NULL
) {
  role <- scans_app_first_string(turn$role[[1L]], "unknown")
  internal <- isTRUE(turn$metadata[[1L]]$commons_internal)
  token <- scans_app_css_token(role)
  # A turn whose events are all tool traffic is machinery, not speech. commons
  # hands back tool results as user-role turns (ellmer carries a
  # ContentToolResult on a UserTurn), and rendering those as a person's
  # message puts "Returned add_citation" in a chat bubble on the user's side.
  activity <- length(rows) > 0L &&
    all(events$event_type[rows] %in% c("tool_call", "tool_result"))
  body <- htmltools::tagList(
    if (scans_app_has_string(turn$error[[1L]])) {
      htmltools::div(class = "scans-app-turn-error", turn$error[[1L]])
    },
    if (length(rows) == 0L) {
      scans_app_empty_ui(
        "No events were recorded for this turn.",
        compact = TRUE
      )
    } else {
      scans_app_event_rows_ui(events, rows, pairs, turns, spans = spans)
    }
  )
  meta <- scans_app_turn_meta(turn)

  content <- if (internal) {
    # commons inserts these turns itself; they are not something the user
    # or the model said, so they stay folded and visually quiet.
    htmltools::tags$details(
      class = "scans-app-msg-disclosure",
      htmltools::tags$summary(
        htmltools::tags$span(class = "scans-app-msg-role", "Internal reminder"),
        scans_app_turn_position(turn)
      ),
      htmltools::div(class = "scans-app-msg-body", body, meta)
    )
  } else if (activity) {
    htmltools::div(class = "scans-app-msg-body", body, meta)
  } else if (identical(role, "system")) {
    htmltools::tags$details(
      class = "scans-app-msg-disclosure",
      htmltools::tags$summary(
        htmltools::tags$span(class = "scans-app-msg-role", "System prompt"),
        scans_app_turn_position(turn)
      ),
      htmltools::div(class = "scans-app-msg-body", body, meta)
    )
  } else if (identical(role, "user")) {
    htmltools::div(class = "scans-app-msg-bubble", body, meta)
  } else {
    htmltools::tagList(
      htmltools::div(
        class = "scans-app-msg-avatar",
        `aria-hidden` = "true",
        substr(toupper(role), 1L, 1L)
      ),
      htmltools::div(class = "scans-app-msg-body", body, meta)
    )
  }

  htmltools::tagList(
    chip,
    htmltools::tags$section(
      class = paste(
        "scans-app-msg",
        paste0("scans-app-msg-", token),
        if (activity) "scans-app-msg-activity" else "",
        if (internal) "scans-app-msg-internal"
      ),
      `data-role` = role,
      content
    )
  )
}

scans_app_turn_position <- function(turn) {
  text <- paste0("Turn ", turn$turn_index[[1L]])
  if (!is.na(turn$round_index[[1L]])) {
    text <- paste0(text, " \u00b7 Round ", turn$round_index[[1L]])
  }
  htmltools::tags$span(class = "scans-app-msg-position", text)
}

scans_app_turn_meta <- function(turn) {
  parts <- list(scans_app_turn_position(turn))
  tokens <- c(turn$input_tokens[[1L]], turn$output_tokens[[1L]])
  if (!all(is.na(tokens))) {
    parts <- c(
      parts,
      list(htmltools::tags$span(sprintf(
        "%s in / %s out",
        scans_app_count(tokens[[1L]]),
        scans_app_count(tokens[[2L]])
      )))
    )
  }
  if (!is.na(turn$duration[[1L]])) {
    parts <- c(
      parts,
      list(htmltools::tags$span(sprintf("%.2f s", turn$duration[[1L]])))
    )
  }
  if (scans_app_has_string(turn$finish_reason[[1L]])) {
    parts <- c(parts, list(htmltools::tags$span(turn$finish_reason[[1L]])))
  }
  badge <- scans_app_notable_status_badge(turn$status[[1L]])
  htmltools::div(
    class = "scans-app-msg-meta",
    htmltools::tagList(parts),
    badge
  )
}

scans_app_count <- function(x) {
  if (is.na(x)) "\u2013" else format(x, big.mark = ",", trim = TRUE)
}

# Successful statuses have no badge.
scans_app_notable_status_badge <- function(status) {
  if (!scans_app_has_string(status)) {
    return(NULL)
  }
  if (status %in% c("completed", "succeeded", "success", "passed")) {
    return(NULL)
  }
  scans_app_status_badge(status)
}

scans_app_event_ui <- function(event, row, spans = NULL) {
  type <- scans_app_first_string(event$event_type[[1L]], "event")
  if (type %in% c("tool_call", "tool_result")) {
    return(scans_app_tool_event_ui(event, row, type))
  }
  if (identical(type, "content")) {
    return(scans_app_content_event_ui(event, row, spans = spans))
  }
  scans_app_aside_event_ui(event, row, type)
}

scans_app_content_event_ui <- function(event, row, spans = NULL) {
  content <- htmltools::tagList(
    scans_app_markdown(event$text[[1L]], spans = spans),
    scans_app_event_value_ui(event),
    scans_app_event_error_ui(event)
  )
  content_type <- scans_app_first_string(event$content_type[[1L]], "text")
  if (identical(content_type, "thinking")) {
    return(htmltools::tags$details(
      id = scans_app_event_dom_id(event$event_id[[1L]]),
      tabindex = "-1",
      class = "scans-app-event scans-app-event-thinking",
      htmltools::tags$summary("Thinking"),
      htmltools::div(class = "scans-app-event-thinking-body", content)
    ))
  }
  htmltools::tags$article(
    id = scans_app_event_dom_id(event$event_id[[1L]]),
    tabindex = "-1",
    class = "scans-app-event scans-app-event-content",
    content
  )
}

scans_app_tool_event_ui <- function(event, row, type) {
  name <- scans_app_first_string(event$name[[1L]], "tool")
  label <- if (identical(type, "tool_call")) "Called" else "Returned"
  failed <- scans_app_has_string(event$error[[1L]])
  htmltools::tags$details(
    id = scans_app_event_dom_id(event$event_id[[1L]]),
    tabindex = "-1",
    class = paste(
      "scans-app-event scans-app-tool",
      paste0("scans-app-tool-", scans_app_css_token(type)),
      if (failed) "scans-app-tool-failed" else ""
    ),
    htmltools::tags$summary(
      shiny::icon("chevron-right", class = "scans-app-tool-chevron"),
      htmltools::tags$span(class = "scans-app-tool-label", label),
      htmltools::tags$code(class = "scans-app-tool-name", name),
      scans_app_notable_status_badge(event$status[[1L]])
    ),
    htmltools::div(
      class = "scans-app-tool-body",
      scans_app_event_meta_ui(event),
      if (scans_app_has_string(event$text[[1L]])) {
        htmltools::tags$pre(
          class = "scans-app-event-value",
          htmltools::tags$code(scans_app_bounded_text(event$text[[1L]]))
        )
      },
      scans_app_event_value_ui(event),
      scans_app_event_error_ui(event)
    )
  )
}

scans_app_aside_event_ui <- function(event, row, type) {
  heading <- scans_app_title_case(gsub("[:_]", " ", type))
  if (scans_app_has_string(event$name[[1L]])) {
    heading <- paste(heading, event$name[[1L]], sep = " \u00b7 ")
  }
  htmltools::tags$article(
    id = scans_app_event_dom_id(event$event_id[[1L]]),
    tabindex = "-1",
    class = paste(
      "scans-app-event scans-app-aside",
      paste0("scans-app-event-", scans_app_css_token(type)),
      if (scans_app_has_string(event$error[[1L]])) {
        "scans-app-event-failed"
      } else {
        ""
      }
    ),
    htmltools::div(
      class = "scans-app-aside-header",
      htmltools::tags$strong(heading),
      scans_app_notable_status_badge(event$status[[1L]])
    ),
    scans_app_event_meta_ui(event),
    if (scans_app_has_string(event$text[[1L]])) {
      htmltools::div(
        class = "scans-app-event-text",
        scans_app_bounded_text(event$text[[1L]])
      )
    },
    scans_app_event_value_ui(event),
    scans_app_event_error_ui(event)
  )
}

# A value that is just the text again (a string tool result) is not repeated.
scans_app_event_value_ui <- function(event) {
  value <- scans_app_value_text(event$value[[1L]])
  if (is.null(value) || identical(value, event$text[[1L]])) {
    return(NULL)
  }
  htmltools::tags$pre(
    class = "scans-app-event-value",
    htmltools::tags$code(value)
  )
}

scans_app_event_error_ui <- function(event) {
  if (!scans_app_has_string(event$error[[1L]])) {
    return(NULL)
  }
  htmltools::div(class = "scans-app-event-error", event$error[[1L]])
}

scans_app_event_meta_ui <- function(event) {
  meta <- scans_app_event_meta(event)
  if (length(meta) == 0L) {
    return(NULL)
  }
  htmltools::div(class = "scans-app-event-meta", meta)
}

scans_app_event_meta <- function(event) {
  values <- event$event_id[[1L]]
  if (scans_app_has_string(event$call_id[[1L]])) {
    values <- c(values, paste("Call", event$call_id[[1L]]))
  }
  if (!is.na(event$timestamp[[1L]])) {
    values <- c(
      values,
      format(event$timestamp[[1L]], "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
    )
  }
  if (!is.na(event$duration[[1L]])) {
    values <- c(values, sprintf("%.3f s", event$duration[[1L]]))
  }
  if (length(values) == 0L) {
    return(NULL)
  }
  htmltools::tagList(Map(
    function(value, index) {
      htmltools::tagList(
        if (index > 1L) htmltools::tags$span("\u00b7"),
        htmltools::tags$span(value)
      )
    },
    values,
    seq_along(values)
  ))
}

scans_app_trajectory_spans <- function(data, id, triage = NULL) {
  out <- list()
  events <- data$events
  build_span <- function(ev_id, span, finding_id, severity, label, score = NA) {
    if (
      !scans_app_has_string(ev_id) ||
        !is.numeric(span) ||
        length(span) != 2L ||
        !all(is.finite(span)) ||
        !all(span == floor(span))
    ) {
      return(NULL)
    }
    ev_row <- match(ev_id, events$event_id)
    if (is.na(ev_row)) {
      return(NULL)
    }
    txt <- events$text[[ev_row]]
    if (
      !scans_app_has_string(txt) ||
        span[[1L]] < 1 ||
        span[[1L]] > span[[2L]] ||
        span[[2L]] > nchar(txt)
    ) {
      return(NULL)
    }
    score_txt <- if (
      is.numeric(score) && length(score) == 1L && is.finite(score)
    ) {
      sprintf(" (Score %.2f)", score)
    } else {
      ""
    }
    list(
      start = as.integer(span[[1L]]),
      end = as.integer(span[[2L]]),
      finding_id = finding_id,
      severity = severity,
      tooltip = paste0(label, score_txt, " \u2014 jump to finding")
    )
  }

  findings <- data$findings[data$findings$trajectory_id == id, , drop = FALSE]
  for (i in seq_len(nrow(findings))) {
    val <- findings$value[[i]]
    if (is.list(val) && !is.null(val$char_span)) {
      ev_id <- findings$event_id[[i]]
      item <- build_span(
        ev_id = ev_id,
        span = val$char_span,
        finding_id = findings$finding_id[[i]],
        severity = findings$severity[[i]],
        label = scans_app_first_string(
          findings$label[[i]],
          findings$scan[[i]]
        ),
        score = val$score
      )
      if (!is.null(item)) {
        out[[ev_id]] <- c(out[[ev_id]], list(item))
      }
    }
  }

  if (
    !is.null(triage) &&
      is.data.frame(triage$all_scores) &&
      "char_span" %in% names(triage$all_scores)
  ) {
    t_rows <- triage$all_scores[
      triage$all_scores$trajectory_id == id,
      ,
      drop = FALSE
    ]
    for (i in seq_len(nrow(t_rows))) {
      ev_id <- t_rows$event_id[[i]]
      item <- build_span(
        ev_id = ev_id,
        span = t_rows$char_span[[i]],
        finding_id = paste0("triage:", ev_id),
        severity = "triage",
        label = "Triage criterion",
        score = t_rows$score[[i]]
      )
      if (!is.null(item)) {
        out[[ev_id]] <- c(out[[ev_id]], list(item))
      }
    }
  }

  out
}
