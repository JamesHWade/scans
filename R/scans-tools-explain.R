# Detailed deterministic finding-explanation tool for scans_tools() and
# ScansChat. Returns the finding, its cited and surrounding events, scanner
# assessment/settings, cohort prevalence, and trajectory context in one call.
scans_tools_explain <- function(
  context,
  reply,
  ids,
  definition,
  paging,
  max_rows,
  max_chars,
  endings = NULL,
  on_evidence = NULL
) {
  explain_finding <- function(
    finding_id = NULL,
    scan = NULL,
    trajectory_id = NULL,
    context_events = 2L,
    event_offset = 0L,
    max_events = min(20L, max_rows),
    offset = 0L,
    limit = min(10L, max_rows),
    content_offset = 0L
  ) {
    finding_id <- scans_tools_blank_to_null(finding_id)
    scan <- scans_tools_blank_to_null(scan)
    trajectory_id <- scans_tools_blank_to_null(trajectory_id)
    context_events <- context_events %||% 2L
    event_offset <- event_offset %||% 0L
    max_events <- max_events %||% min(20L, max_rows)
    offset <- offset %||% 0L
    limit <- limit %||% min(10L, max_rows)
    content_offset <- content_offset %||% 0L
    scans_tools_string(finding_id, "finding_id", TRUE)
    scans_tools_string(scan, "scan", TRUE)
    scans_tools_string(trajectory_id, "trajectory_id", TRUE)
    scans_tools_integer(context_events, "context_events", 0L, 10L)
    scans_tools_integer(event_offset, "event_offset")
    scans_tools_integer(max_events, "max_events", 1L, max_rows)
    scans_tools_integer(offset, "offset")
    scans_tools_integer(limit, "limit", 1L, max_rows)
    scans_tools_integer(content_offset, "content_offset")

    scope_ids <- ids(trajectory_id)
    all_findings <- context$data$findings[
      context$data$findings$trajectory_id %in% context$ids,
      ,
      drop = FALSE
    ]
    all_assessments <- context$data$assessments[
      context$data$assessments$trajectory_id %in% context$ids,
      ,
      drop = FALSE
    ]

    matches <- all_findings[
      all_findings$trajectory_id %in% scope_ids,
      ,
      drop = FALSE
    ]
    if (!is.null(finding_id)) {
      if (!finding_id %in% matches$finding_id) {
        if (finding_id %in% context$data$findings$finding_id) {
          scans_abort(
            "This finding is outside the permitted trajectory scope.",
            class = "scans_error_tools_scope"
          )
        }
        scans_abort(
          "Finding {.val {finding_id}} is not recorded in the permitted scope.",
          class = "scans_error_tools_input"
        )
      }
      matches <- matches[matches$finding_id == finding_id, , drop = FALSE]
    }
    if (!is.null(scan)) {
      scan <- scan_check_selection(
        scan,
        rlang::current_env(),
        unique(context$data$assessments$scan)
      )
      matches <- matches[matches$scan %in% scan, , drop = FALSE]
    }

    total <- nrow(matches)
    offset_dbl <- as.double(offset)
    page <- matches[
      seq_len(total) > offset_dbl & seq_len(total) <= offset_dbl + limit,
      ,
      drop = FALSE
    ]

    ref_state <- new.env(parent = emptyenv())
    ref_state$refs <- list()
    ref_state$seen_keys <- character()
    add_ref <- function(ref) {
      if (!ref$key %in% ref_state$seen_keys) {
        ref_state$seen_keys <- c(ref_state$seen_keys, ref$key)
        ref_state$refs <- c(ref_state$refs, list(ref))
      }
      ref
    }

    packets <- lapply(seq_len(nrow(page)), function(i) {
      row <- page[i, , drop = FALSE]
      tid <- row$trajectory_id[[1L]]
      scan_name <- row$scan[[1L]]

      finding_row <- scans_tools_rows(row, max_chars, content_offset)[[1L]]
      add_ref(scans_tools_reference(
        context,
        list(
          trajectory_id = tid,
          event_id = row$event_id[[1L]],
          turn_id = row$turn_id[[1L]],
          finding_id = row$finding_id[[1L]]
        )
      ))

      cited_ids <- scans_explain_cited_event_ids(row)
      traj_events <- context$data$events[
        context$data$events$trajectory_id == tid,
        ,
        drop = FALSE
      ]
      if (nrow(traj_events) > 0L) {
        traj_events <- traj_events[
          order(traj_events$event_index, traj_events$event_id),
          ,
          drop = FALSE
        ]
      }
      event_window <- scans_explain_event_window(
        traj_events,
        cited_ids,
        row$turn_id[[1L]],
        as.integer(context_events)
      )
      window_total <- nrow(event_window)
      cited_total <- sum(event_window$cited)
      ev_offset_dbl <- as.double(event_offset)
      ev_limit <- as.integer(max_events)
      window_page <- event_window[
        seq_len(window_total) > ev_offset_dbl &
          seq_len(window_total) <= ev_offset_dbl + ev_limit,
        ,
        drop = FALSE
      ]
      if (nrow(window_page) > 0L) {
        for (j in seq_len(nrow(window_page))) {
          add_ref(scans_tools_reference(
            context,
            list(
              trajectory_id = tid,
              event_id = window_page$event_id[[j]],
              turn_id = window_page$turn_id[[j]],
              finding_id = row$finding_id[[1L]]
            )
          ))
        }
      }
      cited_rows <- window_page[window_page$cited, , drop = FALSE]
      context_rows <- window_page[!window_page$cited, , drop = FALSE]
      event_paging <- list(
        offset = ev_offset_dbl,
        returned = nrow(window_page),
        total = window_total,
        cited_total = as.integer(cited_total),
        omitted = as.integer(max(
          0L,
          window_total - ev_offset_dbl - nrow(window_page)
        )),
        next_offset = if (ev_offset_dbl + nrow(window_page) < window_total) {
          ev_offset_dbl + nrow(window_page)
        } else {
          NULL
        }
      )

      record_idx <- match(tid, context$data$records$trajectory_id)
      record_cols <- setdiff(names(context$data$records), c("search", "index"))
      traj_row <- context$data$records[record_idx, record_cols, drop = FALSE]
      traj_row$assessed <- cohort_assessed(context$data, tid)
      if (!is.null(endings)) {
        info_idx <- match(tid, context$data$info$trajectory_id)
        traj_row[names(endings)] <- endings[info_idx, , drop = FALSE]
      }
      traj_summary <- scans_tools_rows(traj_row, max_chars, content_offset)[[
        1L
      ]]

      assess_rows <- all_assessments[
        all_assessments$trajectory_id == tid &
          all_assessments$scan == scan_name,
        ,
        drop = FALSE
      ]
      assessment_entry <- if (nrow(assess_rows) > 0L) {
        scans_tools_rows(assess_rows[1L, , drop = FALSE], max_chars)[[1L]]
      } else {
        NULL
      }

      scan_assess <- all_assessments[
        all_assessments$scan == scan_name,
        ,
        drop = FALSE
      ]
      scan_findings <- all_findings[
        all_findings$scan == scan_name,
        ,
        drop = FALSE
      ]
      prevalence <- list(
        scan = scan_name,
        trajectories_affected = length(unique(scan_findings$trajectory_id)),
        trajectories_assessed = length(unique(scan_assess$trajectory_id[
          scan_assess$status %in%
            c("assessed_no_findings", "assessed_with_findings")
        ])),
        total_in_scope = length(context$ids),
        total_findings = nrow(scan_findings)
      )

      meta_limit <- min(10L, as.integer(max_rows))
      eval_all <- context$data$evaluations[
        context$data$evaluations$trajectory_id == tid,
        ,
        drop = FALSE
      ]
      eval_rows <- utils::head(eval_all, meta_limit)
      loss_idx <- which(context$data$loss_trajectory_ids %in% tid)
      loss_all <- context$data$losses[loss_idx, , drop = FALSE]
      loss_rows <- utils::head(loss_all, meta_limit)

      list(
        finding = finding_row,
        trajectory = traj_summary,
        assessment = assessment_entry,
        pattern_prevalence = prevalence,
        cited_events = scans_tools_rows(
          cited_rows[setdiff(names(cited_rows), "cited")],
          max_chars,
          content_offset
        ),
        context_events = scans_tools_rows(
          context_rows[setdiff(names(context_rows), "cited")],
          max_chars,
          content_offset
        ),
        event_paging = event_paging,
        evaluations = scans_tools_rows(eval_rows, max_chars, content_offset),
        evaluations_paging = list(
          returned = nrow(eval_rows),
          total = nrow(eval_all),
          omitted = as.integer(nrow(eval_all) - nrow(eval_rows))
        ),
        losses = scans_tools_rows(loss_rows, max_chars, content_offset),
        losses_paging = list(
          returned = nrow(loss_rows),
          total = nrow(loss_all),
          omitted = as.integer(nrow(loss_all) - nrow(loss_rows))
        )
      )
    })

    refs <- ref_state$refs
    if (is.function(on_evidence) && length(refs)) {
      refs <- on_evidence(refs)
    }

    result <- list(
      data = packets,
      scope = list(
        snapshot_id = context$snapshot_id,
        revision_id = context$revision_id,
        trajectories = length(context$ids),
        analysis_source = context$analysis_source
      ),
      settings = context$settings,
      evidence = refs,
      paging = list(
        offset = offset_dbl,
        returned = nrow(page),
        total = total,
        next_offset = if (offset_dbl + nrow(page) < total) {
          offset_dbl + nrow(page)
        } else {
          NULL
        }
      ),
      limitations = c(
        "Retained evidence only; complete capture and answer quality are not established.",
        "Missing values are unknown. Elapsed time is not model response latency.",
        "Text and nested fields may be sliced; content_slices records omissions.",
        "Nested events, evaluations, and losses are bounded per finding; use event_offset or scans_read_trajectory to continue.",
        "Findings describe recorded execution behavior, not root cause or task correctness."
      )
    )
    as.character(jsonlite::toJSON(
      result,
      auto_unbox = TRUE,
      null = "null",
      na = "null",
      dataframe = "rows",
      POSIXt = "ISO8601",
      force = TRUE
    ))
  }

  list(
    scans_explain_finding = definition(
      explain_finding,
      "scans_explain_finding",
      "Retrieve the full evidence packet for one finding or a named scan pattern: finding details, cited events, surrounding context events, scanner assessment and settings, cohort prevalence, evaluations, and capture losses.",
      c(
        list(
          finding_id = ellmer::type_string(
            "Exact finding ID to explain in detail.",
            required = FALSE
          ),
          scan = ellmer::type_string(
            "Optional exact scan name to explain (e.g. repeated_tool_call, tool_error, cut_off_answer).",
            required = FALSE
          ),
          trajectory_id = ellmer::type_string(
            "Optional permitted trajectory ID to narrow the explanation.",
            required = FALSE
          ),
          context_events = ellmer::type_integer(
            "Number of surrounding events before and after each cited event (0 to 10; default 2).",
            required = FALSE
          ),
          event_offset = ellmer::type_integer(
            "Zero-based offset into the nested event window for a finding; defaults to 0.",
            required = FALSE
          ),
          max_events = ellmer::type_integer(
            paste(
              "Maximum nested events returned per finding; no more than",
              max_rows
            ),
            required = FALSE
          )
        ),
        paging
      )
    )
  )
}

scans_explain_cited_event_ids <- function(row) {
  ids <- character()
  if ("event_ids" %in% names(row) && length(row$event_ids) > 0L) {
    ids <- c(ids, unlist(row$event_ids[[1L]]))
  }
  if ("event_id" %in% names(row) && scans_app_has_string(row$event_id[[1L]])) {
    ids <- c(ids, row$event_id[[1L]])
  }
  unique(ids[!is.na(ids) & nzchar(ids)])
}

scans_explain_event_window <- function(
  events,
  cited_ids,
  turn_id = NULL,
  context_events = 2L
) {
  if (nrow(events) == 0L) {
    events$cited <- logical()
    return(events)
  }
  cited_pos <- which(events$event_id %in% cited_ids)
  if (
    length(cited_pos) == 0L &&
      scans_app_has_string(turn_id) &&
      "turn_id" %in% names(events)
  ) {
    cited_pos <- which(events$turn_id %in% turn_id)
  }
  if (length(cited_pos) == 0L) {
    # Trajectory-level findings without event IDs still benefit from the tail
    # events when context_events > 0.
    if (context_events == 0L) {
      events <- events[FALSE, , drop = FALSE]
      events$cited <- logical()
      return(events)
    }
    keep <- utils::tail(
      seq_len(nrow(events)),
      min(nrow(events), context_events * 2L)
    )
    out <- events[keep, , drop = FALSE]
    out$cited <- rep(FALSE, nrow(out))
    return(out)
  }
  n <- nrow(events)
  window <- unique(unlist(lapply(cited_pos, function(pos) {
    seq.int(
      max(1L, pos - context_events),
      min(n, pos + context_events)
    )
  })))
  window <- sort(window)
  out <- events[window, , drop = FALSE]
  out$cited <- window %in% cited_pos
  out
}
