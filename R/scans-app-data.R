# Recompute findings from the cached bundle when these settings change.
scans_app_scan_config <- function(
  scans = NULL,
  repeat_threshold = 2L,
  loop_threshold = 3L
) {
  list(
    scans = scans,
    repeat_threshold = repeat_threshold,
    loop_threshold = loop_threshold
  )
}

scans_app_data <- function(
  x,
  scan_config = scans_app_scan_config(),
  analysis = NULL,
  scanners = NULL,
  saved_origins = NULL
) {
  info <- trajectory_info(x)
  turns <- trajectory_turns(x)
  events <- trajectory_events(x)
  evaluations <- trajectory_evaluations(x)
  losses <- trajectory_losses(x)
  if (is.null(analysis)) {
    assessment <- assess_trajectory_scans(
      x,
      scans = scan_config$scans,
      repeat_threshold = scan_config$repeat_threshold,
      loop_threshold = scan_config$loop_threshold,
      scanners = scanners
    )
    analysis <- c(
      assessment,
      list(
        summaries = summarize_trajectories(x),
        measures = measure_trajectories(x)
      )
    )
  }
  findings <- analysis$findings
  summaries <- analysis$summaries
  loss_trajectory_ids <- scans_app_loss_trajectory_ids(losses, turns, events)

  records <- scans_app_records(info, turns, events, findings, summaries)
  records$elapsed <- analysis$measures$value[match(
    paste(info$trajectory_id, "elapsed"),
    paste(analysis$measures$trajectory_id, analysis$measures$measure)
  )]
  tool_calls <- cohort_tool_calls(list(events = events), info$trajectory_id)
  records$n_tool_errors <- tabulate(
    match(tool_calls$trajectory_id[tool_calls$failed], info$trajectory_id),
    nbins = nrow(info)
  )

  list(
    info = info,
    turns = turns,
    events = events,
    evaluations = evaluations,
    losses = losses,
    loss_trajectory_ids = loss_trajectory_ids,
    findings = findings,
    assessments = analysis$assessments,
    summaries = summaries,
    measures = analysis$measures,
    tool_calls = tool_calls,
    interventions = cohort_intervention_kinds(findings),
    deputy = cohort_has_deputy_evidence(info, events),
    # Route analysis reads the bundle, so the exchange table is built here,
    # and only for sources that record provenance.
    exchanges = if (
      any(events$event_type %in% "commons:provenance") ||
        any(info$source_type %in% "commons")
    ) {
      route_exchanges(x)
    },
    noun = scans_app_noun(info$source_type),
    scan_origins = scans_app_scan_origins(
      analysis$assessments,
      findings,
      scanners = scanners,
      saved_origins = saved_origins
    ),
    records = records
  )
}

# Conversation totals can include model calls omitted from reconstructed
# turns. Both app views use them when valid, with per-component fallbacks.
scans_app_token_usage <- function(data, ids) {
  tibble::tibble(
    input_tokens = scans_app_measure_rows(data, ids, "input_tokens")$value,
    output_tokens = scans_app_measure_rows(data, ids, "output_tokens")$value
  )
}

scans_app_measure_rows <- function(data, ids, measure) {
  rows <- data$measures[data$measures$measure == measure, ]
  rows[match(ids, rows$trajectory_id), ]
}

scans_app_loss_trajectory_ids <- function(losses, turns, events) {
  scan_loss_trajectory_ids(losses, turns, events)
}

scans_app_records <- function(info, turns, events, findings, summaries) {
  if (nrow(info) == 0L) {
    return(tibble::tibble(
      index = integer(),
      trajectory_id = character(),
      source_type = character(),
      status = character(),
      title = character(),
      search = character(),
      n_turns = integer(),
      n_events = integer(),
      n_findings = integer(),
      n_errors = integer(),
      max_score = numeric(),
      started_at = as.POSIXct(character(), tz = "UTC"),
      active_at = as.POSIXct(character(), tz = "UTC"),
      parent_trajectory_id = character(),
      user = character(),
      model = character()
    ))
  }

  ids <- info$trajectory_id
  event_text_groups <- scans_app_event_text_groups(ids, events)
  snippets <- scans_app_trajectory_snippets(event_text_groups, turns, events)
  transcripts <- scans_app_trajectory_text(event_text_groups, events)
  titles <- vapply(
    seq_along(ids),
    function(index) {
      scans_app_first_string(
        snippets[[index]],
        info$agent[[index]],
        info$model[[index]],
        info$source_id[[index]],
        info$run_id[[index]],
        ids[[index]]
      )
    },
    character(1)
  )
  finding_groups <- match(findings$trajectory_id, ids)
  n_findings <- tabulate(finding_groups, nbins = length(ids))
  n_errors <- tabulate(
    finding_groups[findings$severity %in% "error"],
    nbins = length(ids)
  )
  finding_scores <- scans_app_finding_scores(findings)
  max_score <- rep(NA_real_, length(ids))
  scored_rows <- which(is.finite(finding_scores) & !is.na(finding_groups))
  if (length(scored_rows) > 0L) {
    by_traj <- split(finding_scores[scored_rows], finding_groups[scored_rows])
    max_score[as.integer(names(by_traj))] <- vapply(by_traj, max, numeric(1))
  }
  users <- vapply(info$metadata, scans_app_metadata_user, character(1))
  search <- vapply(
    seq_along(ids),
    function(index) {
      scans_app_search_string(
        ids[[index]],
        info$run_id[[index]],
        info$source_type[[index]],
        info$source_id[[index]],
        info$agent[[index]],
        info$model[[index]],
        users[[index]],
        titles[[index]],
        transcripts[[index]]
      )
    },
    character(1)
  )

  tibble::tibble(
    index = seq_along(ids),
    trajectory_id = ids,
    source_type = info$source_type,
    status = info$status,
    title = titles,
    search = tolower(search),
    n_turns = summaries$n_turns,
    n_events = summaries$n_events,
    n_findings = n_findings,
    n_errors = n_errors,
    max_score = max_score,
    started_at = info$started_at,
    # Sources that keep no start still record when they were last active.
    active_at = as.POSIXct(
      ifelse(
        is.na(info$started_at),
        as.numeric(info$completed_at),
        as.numeric(info$started_at)
      ),
      origin = "1970-01-01",
      tz = "UTC"
    ),
    parent_trajectory_id = info$parent_trajectory_id,
    user = users,
    model = info$model
  )
}

# The user a trajectory belongs to, when the OTel source recorded one. Source
# identifiers remain namespaced until adapters share an explicit contract.
scans_app_metadata_user <- function(metadata) {
  if (!is.list(metadata)) {
    return(NA_character_)
  }
  if (!is.list(metadata$otel)) {
    return(NA_character_)
  }
  value <- metadata$otel$user
  if (
    is.character(value) && length(value) == 1L && !is.na(value) && nzchar(value)
  ) {
    return(value)
  }
  NA_character_
}

scans_app_sort_choices <- c(
  "Newest first" = "newest",
  "Oldest first" = "oldest",
  "Most findings" = "findings",
  "Highest score" = "score",
  "Most events" = "longest"
)

# The browser adds the review queue order, which needs annotation state and
# so is not offered to the Ask tools or saved with an investigation.
scans_app_browser_sort_choices <- c(
  "Needs review" = "review",
  scans_app_sort_choices
)

# Ordering is applied to the visible indices, never to the records: the
# index is the trajectory's identity in the browser and in the selection.
scans_app_order_records <- function(records, indices, sort = "newest") {
  if (length(indices) < 2L) {
    return(indices)
  }
  subset <- records[indices, , drop = FALSE]
  started <- as.numeric(subset$started_at)
  ordering <- switch(
    sort %||% "newest",
    oldest = order(started, subset$index, na.last = TRUE, method = "radix"),
    findings = order(
      -subset$n_errors,
      -subset$n_findings,
      -ifelse(is.na(started), -Inf, started),
      subset$index,
      method = "radix"
    ),
    score = {
      scores <- if ("max_score" %in% names(subset)) {
        subset$max_score
      } else {
        rep(NA_real_, nrow(subset))
      }
      order(
        !is.finite(scores),
        -ifelse(is.finite(scores), scores, -Inf),
        -subset$n_errors,
        -subset$n_findings,
        -ifelse(is.na(started), -Inf, started),
        subset$index,
        method = "radix"
      )
    },
    longest = order(
      -subset$n_events,
      -subset$n_turns,
      subset$index,
      method = "radix"
    ),
    order(
      -ifelse(is.na(started), -Inf, started),
      subset$index,
      method = "radix"
    )
  )
  indices[ordering]
}

scans_app_finding_scores <- function(findings) {
  if (!is.data.frame(findings) || nrow(findings) == 0L) {
    return(numeric())
  }
  vapply(
    findings$value,
    function(val) {
      if (
        is.list(val) &&
          is.numeric(val$score) &&
          length(val$score) == 1L &&
          is.finite(val$score)
      ) {
        as.numeric(val$score)
      } else {
        NA_real_
      }
    },
    numeric(1)
  )
}

scans_app_scan_origins <- function(
  assessments,
  findings,
  scanners = NULL,
  saved_origins = NULL
) {
  if (inherits(scanners, "scans_scanner")) {
    scanners <- stats::setNames(list(scanners), scanners$name)
  } else if (
    is.list(scanners) && length(scanners) > 0L && is.null(names(scanners))
  ) {
    scanners <- stats::setNames(
      scanners,
      vapply(scanners, function(x) x$name, character(1))
    )
  }
  scans <- unique(c(
    if (is.data.frame(assessments)) assessments$scan,
    if (is.data.frame(findings)) findings$scan,
    names(scanners %||% list()),
    names(saved_origins %||% character())
  ))
  scans <- scans[!is.na(scans) & nzchar(scans)]
  if (!length(scans)) {
    return(character())
  }
  builtin <- scan_registry()$scan
  model_declared <- scanner_model_names(scanners)
  model_in_settings <- character()
  if (is.data.frame(assessments) && nrow(assessments) > 0L) {
    has_model <- vapply(
      assessments$settings,
      function(s) is.list(s) && scans_app_has_string(s$model),
      logical(1)
    )
    model_in_settings <- unique(assessments$scan[has_model])
  }
  model_scans <- unique(c(model_declared, model_in_settings))
  origins <- ifelse(
    scans %in% builtin,
    "builtin",
    ifelse(scans %in% model_scans, "model", "custom")
  )
  if (length(saved_origins)) {
    saved_val <- unname(as.character(saved_origins[scans]))
    valid_saved <- !is.na(saved_val) &
      saved_val %in% c("builtin", "model", "custom")
    origins[valid_saved] <- saved_val[valid_saved]
  }
  stats::setNames(origins, scans)
}

scans_app_search_string <- function(...) {
  values <- vapply(
    list(...),
    function(value) {
      if (is.character(value) && length(value) == 1L && !is.na(value)) {
        value
      } else {
        ""
      }
    },
    character(1)
  )
  paste(values, collapse = " ")
}

scans_app_event_text_groups <- function(ids, events) {
  groups <- rep(list(integer()), length(ids))
  if (length(ids) == 0L || nrow(events) == 0L) {
    return(groups)
  }
  rows <- which(
    events$trajectory_id %in%
      ids &
      !is.na(events$text) &
      nzchar(trimws(events$text))
  )
  if (length(rows) == 0L) {
    return(groups)
  }
  group_index <- match(events$trajectory_id[rows], ids)
  order_index <- order(
    group_index,
    events$event_index[rows],
    events$event_id[rows],
    method = "radix"
  )
  rows <- rows[order_index]
  group_index <- group_index[order_index]
  grouped <- split(rows, group_index)
  groups[as.integer(names(grouped))] <- unname(grouped)
  groups
}

scans_app_trajectory_text <- function(event_text_groups, events) {
  vapply(
    event_text_groups,
    function(rows) {
      text <- trimws(events$text[rows])
      paste(gsub("\\s+", " ", text), collapse = " ")
    },
    character(1)
  )
}

scans_app_trajectory_snippets <- function(event_text_groups, turns, events) {
  roles <- turns$role[match(events$turn_id, turns$turn_id)]
  vapply(
    event_text_groups,
    function(rows) {
      if (length(rows) == 0L) {
        return(NA_character_)
      }
      user_rows <- rows[roles[rows] %in% "user"]
      if (length(user_rows) > 0L) {
        rows <- user_rows
      }
      text <- scans_app_strip_markdown(
        scans_app_delegation_task(events$text[[rows[[1L]]]])
      )
      text <- gsub("\\s+", " ", trimws(text))
      question <- regexpr("?", text, fixed = TRUE)[[1L]]
      if (question > 0L) {
        text <- substr(text, 1L, question)
      }
      scans_app_truncate(text, 90L)
    },
    character(1)
  )
}

# A delegated Deputy run opens with a JSON brief rather than a question; its
# recorded task is the readable title.
scans_app_delegation_task <- function(text) {
  if (
    !grepl("^\\s*\\{\"format\":\"deputy_delegation", text) ||
      !requireNamespace("jsonlite", quietly = TRUE)
  ) {
    return(text)
  }
  task <- tryCatch(
    jsonlite::fromJSON(text, simplifyVector = FALSE)$brief$task,
    error = function(cnd) NULL
  )
  if (scans_app_has_string(task)) task else text
}

scans_app_first_string <- function(...) {
  values <- list(...)
  for (value in values) {
    if (
      is.character(value) &&
        length(value) == 1L &&
        !is.na(value) &&
        nzchar(trimws(value))
    ) {
      return(value)
    }
  }
  "Untitled trajectory"
}

scans_app_filter_records <- function(
  records,
  source = NULL,
  status = NULL,
  query = "",
  findings_only = FALSE,
  annotated = NULL,
  annotated_only = FALSE
) {
  keep <- rep(TRUE, nrow(records))
  source_all <- scans_app_filter_sentinel(records$source_type, "source-all")
  if (!is.null(source) && !identical(source, source_all)) {
    keep <- keep & records$source_type %in% source
  }
  status_all <- scans_app_filter_sentinel(records$status, "status-all")
  missing_status <- scans_app_filter_sentinel(records$status, "status-unknown")
  if (identical(status, missing_status)) {
    keep <- keep & scans_app_unknown_status(records$status)
  } else if (!is.null(status) && !identical(status, status_all)) {
    keep <- keep & records$status %in% status
  }
  query <- trimws(tolower(query))
  if (nzchar(query)) {
    keep <- keep & scans_query_text(records$search, query)
  }
  if (isTRUE(findings_only)) {
    keep <- keep & records$n_findings > 0L
  }
  if (isTRUE(annotated_only)) {
    keep <- keep & (annotated %||% rep(FALSE, nrow(records)))
  }
  records$index[keep]
}

scans_app_filter_sentinel <- function(values, type) {
  value <- paste0(".scans-app-", type)
  while (value %in% values) {
    value <- paste0(value, "-")
  }
  value
}

scans_app_unknown_status <- function(status) {
  is.na(status) | (!is.na(status) & !nzchar(trimws(status)))
}

scans_app_filter_choices <- function(data = NULL) {
  if (is.null(data)) {
    source_values <- character()
    status_values <- character()
  } else {
    source_values <- data$records$source_type
    status_values <- data$records$status
  }
  scans_app_filter_choices_from_values(source_values, status_values)
}

scans_app_filter_choices_from_values <- function(source_values, status_values) {
  sources <- sort(unique(source_values))
  sources <- sources[!is.na(sources) & nzchar(sources)]
  statuses <- sort(unique(status_values))
  statuses <- statuses[!scans_app_unknown_status(statuses)]
  source_all <- scans_app_filter_sentinel(source_values, "source-all")
  status_all <- scans_app_filter_sentinel(status_values, "status-all")
  status_choices <- c("All statuses" = status_all)
  if (any(scans_app_unknown_status(status_values))) {
    status_choices <- c(
      status_choices,
      "Unknown" = scans_app_filter_sentinel(status_values, "status-unknown")
    )
  }
  status_choices <- c(status_choices, stats::setNames(statuses, statuses))

  list(
    source = c("All sources" = source_all, sources),
    status = status_choices,
    source_all = source_all,
    status_all = status_all
  )
}
