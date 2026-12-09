scans_app_evidence_ui <- function(data, index, chat = FALSE, triage = NULL) {
  if (is.null(index)) {
    return(scans_app_empty_ui("Select a trajectory to inspect its evidence."))
  }
  id <- data$info$trajectory_id[[index]]
  finding_rows <- which(data$findings$trajectory_id == id)
  evaluation_rows <- which(data$evaluations$trajectory_id == id)
  loss_rows <- which(data$loss_trajectory_ids %in% id)
  tool_errors <- data$records$n_tool_errors[[index]]
  htmltools::tagList(
    if (!is.null(triage)) {
      scans_app_triage_trajectory_ui(triage, id, data$events)
    },
    htmltools::div(
      class = "scans-app-findings-summary",
      htmltools::tags$h2("Recorded findings"),
      htmltools::tags$p(
        if (length(finding_rows)) {
          paste0(
            if (tool_errors > 0L) {
              sprintf(
                "%s recorded %s. ",
                scans_app_plural(tool_errors, "tool call"),
                if (tool_errors == 1L) "an error" else "errors"
              )
            },
            scans_app_plural(length(finding_rows), "finding"),
            if (length(finding_rows) == 1L) {
              " describes this "
            } else {
              " describe this "
            },
            data$noun$one %||% "trajectory",
            "."
          )
        } else if (!cohort_assessed(data, id)) {
          paste0(
            "No selected scan could assess this ",
            data$noun$one %||% "trajectory",
            ". See Evidence coverage for what each scan needs."
          )
        } else {
          "No findings from the selected scans. Check coverage before drawing a conclusion."
        }
      )
    ),
    scans_app_findings_ui(data, finding_rows, chat = chat),
    bslib::accordion(
      open = FALSE,
      multiple = TRUE,
      class = "scans-app-evidence-accordion",
      bslib::accordion_panel(
        "Evidence coverage",
        value = "assessments",
        scans_app_assessments_ui(data, id)
      ),
      bslib::accordion_panel(
        paste0("Evaluations (", length(evaluation_rows), ")"),
        value = "evaluations",
        scans_app_evaluations_ui(data$evaluations, evaluation_rows)
      ),
      bslib::accordion_panel(
        paste0("Losses (", length(loss_rows), ")"),
        value = "losses",
        scans_app_losses_ui(data, loss_rows)
      ),
      bslib::accordion_panel(
        "Context",
        value = "context",
        scans_app_context_ui(data$info[index, , drop = FALSE])
      )
    )
  )
}

scans_app_findings_ui <- function(data, rows, chat = FALSE) {
  if (length(rows) == 0L) {
    return(scans_app_empty_ui(
      "No findings to display. Check Scanner assessments for evidence coverage and execution status.",
      compact = TRUE
    ))
  }
  htmltools::tagList(lapply(rows, function(row) {
    finding <- data$findings[row, , drop = FALSE]
    label <- scans_app_first_string(finding$label[[1L]], finding$scan[[1L]])
    val <- finding$value[[1L]]
    score_badge <- if (
      is.list(val) &&
        is.numeric(val$score) &&
        length(val$score) == 1L &&
        is.finite(val$score)
    ) {
      scans_app_badge(sprintf("Score %.2f", val$score), "score")
    }
    span_excerpt <- scans_app_finding_span_ui(finding, val, data$events)
    evidence <- finding$event_ids[[1L]]
    if (
      length(evidence) == 0L && scans_app_has_string(finding$event_id[[1L]])
    ) {
      evidence <- finding$event_id[[1L]]
    }
    finding_id <- finding$finding_id[[1L]]
    links <- scans_app_event_links(
      evidence,
      data$events,
      finding_id = if (scans_app_has_string(finding_id)) finding_id
    )
    severity_badge <- scans_app_badge(
      scans_app_title_case(finding$severity[[1L]]),
      finding$severity[[1L]]
    )
    badges <- if (is.null(score_badge)) {
      severity_badge
    } else {
      htmltools::tags$span(
        class = "scans-app-finding-badges",
        severity_badge,
        score_badge
      )
    }
    htmltools::tags$article(
      id = paste0("scans-app-finding-", row),
      `data-scans-finding-card` = if (scans_app_has_string(finding_id)) {
        finding_id
      },
      class = paste0(
        "scans-app-finding scans-app-finding-",
        scans_app_css_token(finding$severity[[1L]])
      ),
      htmltools::div(
        class = "scans-app-finding-header",
        badges,
        htmltools::tags$strong(label)
      ),
      if (scans_app_has_string(finding$explanation[[1L]])) {
        htmltools::tags$p(finding$explanation[[1L]])
      },
      span_excerpt,
      if (length(links) > 0L) {
        htmltools::div(
          class = "scans-app-evidence-links",
          htmltools::tags$span("Evidence"),
          links
        )
      },
      if (isTRUE(chat) && scans_app_has_string(finding$finding_id[[1L]])) {
        htmltools::div(
          class = "scans-app-finding-actions",
          htmltools::tags$button(
            type = "button",
            class = "btn btn-sm btn-outline-secondary scans-app-explain-btn",
            `data-scans-explain-finding` = finding$finding_id[[1L]],
            `data-scans-explain-label` = label,
            "Explain in Ask"
          )
        )
      }
    )
  }))
}

scans_app_finding_span_ui <- function(finding, value, events) {
  if (!is.list(value) || is.null(value$char_span)) {
    return(NULL)
  }
  span <- value$char_span
  ev_id <- finding$event_id[[1L]]
  if (
    !scans_app_has_string(ev_id) ||
      !is.numeric(span) ||
      length(span) != 2L ||
      !all(is.finite(span)) ||
      !all(span == floor(span))
  ) {
    return(NULL)
  }
  row <- match(ev_id, events$event_id)
  if (is.na(row)) {
    return(NULL)
  }
  txt <- events$text[[row]]
  if (
    !scans_app_has_string(txt) ||
      span[[1L]] < 1 ||
      span[[1L]] > span[[2L]] ||
      span[[2L]] > nchar(txt)
  ) {
    return(NULL)
  }
  finding_id <- finding$finding_id[[1L]]
  htmltools::tags$blockquote(
    class = "scans-app-evidence-span",
    tabindex = "0",
    role = "button",
    `data-scans-event` = ev_id,
    `data-scans-event-href` = paste0("#", scans_app_event_dom_id(ev_id)),
    `data-scans-finding` = if (scans_app_has_string(finding_id)) finding_id,
    title = "Jump to highlighted span in transcript",
    substr(txt, as.integer(span[[1L]]), as.integer(span[[2L]]))
  )
}

scans_app_event_links <- function(ids, events, finding_id = NULL) {
  ids <- ids[!is.na(ids) & nzchar(ids)]
  rows <- match(ids, events$event_id)
  keep <- !is.na(rows)
  if (!any(keep)) {
    return(NULL)
  }
  htmltools::tagList(Map(
    function(id, row) {
      htmltools::tags$a(
        href = paste0("#", scans_app_event_dom_id(id)),
        `data-scans-event` = id,
        `data-scans-finding` = if (scans_app_has_string(finding_id)) finding_id,
        title = id,
        paste0(
          scans_app_first_string(events$name[[row]], events$event_type[[row]]),
          " \u00b7 Event ",
          events$event_index[[row]],
          if (scans_app_has_string(events$error[[row]])) " \u00b7 error" else ""
        )
      )
    },
    ids[keep],
    rows[keep]
  ))
}

scans_app_evaluations_ui <- function(evaluations, rows) {
  if (length(rows) == 0L) {
    return(scans_app_empty_ui("No evaluations are joined.", compact = TRUE))
  }
  htmltools::tagList(lapply(rows, function(row) {
    evaluation <- evaluations[row, , drop = FALSE]
    title <- evaluation$evaluation_id[[1L]]
    if (scans_app_has_string(evaluation$scorer[[1L]])) {
      title <- paste0(evaluation$scorer[[1L]], " \u00b7 ", title)
    }
    htmltools::tags$article(
      class = "scans-app-evaluation",
      htmltools::div(
        class = "scans-app-evidence-item-header",
        htmltools::tags$strong(title)
      ),
      scans_app_labeled_value("Value", evaluation$value[[1L]]),
      scans_app_labeled_value("Target", evaluation$target[[1L]]),
      if (scans_app_has_string(evaluation$explanation[[1L]])) {
        htmltools::tags$p(evaluation$explanation[[1L]])
      }
    )
  }))
}

scans_app_losses_ui <- function(data, rows) {
  if (length(rows) == 0L) {
    return(scans_app_empty_ui(
      "No adapter losses are recorded.",
      compact = TRUE
    ))
  }
  htmltools::tagList(lapply(rows, function(row) {
    loss <- data$losses[row, , drop = FALSE]
    links <- scans_app_event_links(loss$event_id[[1L]], data$events)
    htmltools::tags$article(
      class = "scans-app-loss",
      htmltools::div(
        class = "scans-app-evidence-item-header",
        scans_app_badge(scans_app_title_case(loss$reason[[1L]]), "quiet"),
        htmltools::tags$strong(loss$field[[1L]])
      ),
      htmltools::tags$p(loss$detail[[1L]]),
      if (length(links) > 0L) {
        htmltools::div(class = "scans-app-evidence-links", links)
      }
    )
  }))
}
