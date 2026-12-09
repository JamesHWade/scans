#' Project canonical exchange and transcript views
#'
#' These functions project a [TrajectoryBundle] into flat, scalar tibbles with
#' no list columns so they can be filtered with base R or dplyr, exported to
#' Arrow/Parquet, or queried with AI-SQL engines such as [quail_query()].
#'
#' `trajectory_exchanges()` returns one row per conversation exchange using the
#' same boundary rule as `scans`'s internal route analysis (`round_index` when
#' recorded; otherwise user turns that carry no tool result and are not marked
#' `commons_internal`).
#'
#' `trajectory_transcripts()` returns one row per trajectory in bundle order
#' with an XML-delimited rendering of its turns and optional tool traffic.
#'
#' @param x A [TrajectoryBundle].
#' @param max_chars Positive integer character limit applied to rendered
#'   `exchange_text` or `transcript`. Longer text is truncated and marked with
#'   `truncated = TRUE`.
#' @param include_system Logical; whether `trajectory_transcripts()` includes
#'   turns with `role == "system"`. Defaults to `FALSE`.
#' @param include_tool_io Logical; whether `trajectory_transcripts()` includes
#'   `tool_call` and `tool_result` events. Defaults to `TRUE`.
#'
#' @returns A flat [tibble::tibble()] with no list columns.
#' @name trajectory_views
NULL

#' @rdname trajectory_views
#' @export
trajectory_exchanges <- function(x, max_chars = 8000L) {
  check_trajectory_bundle(x)
  call <- rlang::caller_env()
  max_chars <- views_check_max_chars(max_chars, call)

  exchanges <- route_exchanges(x)
  if (nrow(exchanges) == 0L) {
    return(views_empty_exchanges())
  }

  info <- trajectory_info(x)
  tables <- route_call_table(x)
  turns <- tables$turns
  events <- trajectory_events(x)
  calls <- tables$calls
  losses <- trajectory_losses(x)
  loss_owners <- scan_loss_trajectory_ids(losses, turns, events)
  traj_capture_loss <- views_trajectory_capture_loss(
    info$trajectory_id,
    losses,
    loss_owners
  )

  info_idx <- match(exchanges$trajectory_id, info$trajectory_id)
  turn_groups <- split(seq_len(nrow(turns)), turns$trajectory_id)
  event_groups <- split(seq_len(nrow(events)), events$trajectory_id)
  call_groups <- split(seq_len(nrow(calls)), calls$trajectory_id)

  n <- nrow(exchanges)
  user_text <- rep(NA_character_, n)
  assistant_text <- rep(NA_character_, n)
  tool_names <- rep(NA_character_, n)
  n_tool_errors <- integer(n)
  first_event_id <- rep(NA_character_, n)
  last_assistant_event_id <- rep(NA_character_, n)
  last_assistant_turn_id <- rep(NA_character_, n)
  exchange_text <- character(n)
  truncated <- logical(n)

  for (i in seq_len(n)) {
    tid <- exchanges$trajectory_id[[i]]
    ex_idx <- exchanges$exchange_index[[i]]

    t_rows <- turn_groups[[tid]] %||% integer()
    ex_turns <- turns[t_rows, , drop = FALSE]
    ex_turns <- ex_turns[ex_turns$exchange_index %in% ex_idx, , drop = FALSE]
    ex_turns <- ex_turns[
      order(ex_turns$turn_index, method = "radix"),
      ,
      drop = FALSE
    ]

    e_rows <- event_groups[[tid]] %||% integer()
    ex_events <- events[e_rows, , drop = FALSE]
    ex_events <- ex_events[
      ex_events$turn_id %in% ex_turns$turn_id,
      ,
      drop = FALSE
    ]
    ex_events <- ex_events[
      order(ex_events$event_index, ex_events$event_id, method = "radix"),
      ,
      drop = FALSE
    ]

    c_rows <- call_groups[[tid]] %||% integer()
    ex_calls <- calls[c_rows, , drop = FALSE]
    ex_calls <- ex_calls[ex_calls$exchange_index %in% ex_idx, , drop = FALSE]

    if (nrow(ex_events) > 0L) {
      first_event_id[[i]] <- ex_events$event_id[[1L]]
    }

    if (nrow(ex_calls) > 0L) {
      used_tools <- unique(ex_calls$tool[
        !is.na(ex_calls$tool) & nzchar(ex_calls$tool)
      ])
      if (length(used_tools) > 0L) {
        tool_names[[i]] <- paste(used_tools, collapse = ", ")
      }
      failed_calls <- (ex_calls$result_status %in% c("failed", "cancelled")) |
        (!is.na(ex_calls$result_error) & nzchar(trimws(ex_calls$result_error)))
      n_tool_errors[[i]] <- sum(failed_calls, na.rm = TRUE)
    }

    internal_turn <- vapply(
      ex_turns$metadata,
      function(m) is.list(m) && isTRUE(m$commons_internal),
      logical(1)
    )
    user_turn_ids <- ex_turns$turn_id[
      ex_turns$role %in% "user" & !internal_turn
    ]
    asst_turn_ids <- ex_turns$turn_id[ex_turns$role %in% "assistant"]

    content_mask <- ex_events$event_type %in%
      "content" &
      !(ex_events$content_type %in% "thinking") &
      !is.na(ex_events$text) &
      nzchar(trimws(ex_events$text))

    u_text <- ex_events$text[
      content_mask & ex_events$turn_id %in% user_turn_ids
    ]
    if (length(u_text) > 0L) {
      user_text[[i]] <- paste(u_text, collapse = "\n\n")
    }

    a_rows <- which(content_mask & ex_events$turn_id %in% asst_turn_ids)
    if (length(a_rows) > 0L) {
      assistant_text[[i]] <- paste(ex_events$text[a_rows], collapse = "\n\n")
      last_row <- a_rows[[length(a_rows)]]
      last_assistant_event_id[[i]] <- ex_events$event_id[[last_row]]
      last_assistant_turn_id[[i]] <- ex_events$turn_id[[last_row]]
    }

    rendered <- views_render_turns_xml(
      ex_turns,
      ex_events,
      include_system = FALSE,
      include_tool_io = TRUE
    )
    bounded <- views_truncate_text(rendered, max_chars)
    exchange_text[[i]] <- bounded$text
    truncated[[i]] <- bounded$truncated
  }

  has_cap_loss <- (exchanges$n_capture_losses > 0L) |
    traj_capture_loss[info_idx]

  tibble::tibble(
    trajectory_id = exchanges$trajectory_id,
    exchange_index = exchanges$exchange_index,
    exchange_id = exchanges$exchange_id,
    exchange_basis = exchanges$exchange_basis,
    source_type = exchanges$source_type,
    model = info$model[info_idx],
    status = info$status[info_idx],
    user_text = user_text,
    assistant_text = assistant_text,
    tool_names = tool_names,
    n_turns = exchanges$n_turns,
    n_tool_calls = exchanges$n_tool_calls,
    n_tool_errors = n_tool_errors,
    has_tool_error = n_tool_errors > 0L,
    provenance_class = exchanges$provenance_class,
    n_capture_losses = exchanges$n_capture_losses,
    has_capture_loss = has_cap_loss,
    first_event_id = first_event_id,
    last_assistant_event_id = last_assistant_event_id,
    last_assistant_turn_id = last_assistant_turn_id,
    exchange_text = exchange_text,
    truncated = truncated
  )
}

#' @rdname trajectory_views
#' @export
trajectory_transcripts <- function(
  x,
  max_chars = 32000L,
  include_system = FALSE,
  include_tool_io = TRUE
) {
  check_trajectory_bundle(x)
  call <- rlang::caller_env()
  max_chars <- views_check_max_chars(max_chars, call)
  if (!rlang::is_bool(include_system)) {
    scans_abort(
      "{.arg include_system} must be {.code TRUE} or {.code FALSE}.",
      class = "scans_error_view_input",
      call = call
    )
  }
  if (!rlang::is_bool(include_tool_io)) {
    scans_abort(
      "{.arg include_tool_io} must be {.code TRUE} or {.code FALSE}.",
      class = "scans_error_view_input",
      call = call
    )
  }

  info <- trajectory_info(x)
  if (nrow(info) == 0L) {
    return(views_empty_transcripts())
  }

  turns <- trajectory_turns(x)
  events <- trajectory_events(x)
  losses <- trajectory_losses(x)
  loss_owners <- scan_loss_trajectory_ids(losses, turns, events)
  traj_capture_loss <- views_trajectory_capture_loss(
    info$trajectory_id,
    losses,
    loss_owners
  )

  turn_groups <- split(seq_len(nrow(turns)), turns$trajectory_id)
  event_groups <- split(seq_len(nrow(events)), events$trajectory_id)
  n <- nrow(info)

  n_turns <- integer(n)
  n_events <- integer(n)
  n_tool_calls <- integer(n)
  n_tool_errors <- integer(n)
  n_losses <- integer(n)
  has_content <- logical(n)
  transcript <- character(n)
  char_count <- integer(n)
  truncated <- logical(n)

  for (i in seq_len(n)) {
    tid <- info$trajectory_id[[i]]
    t_rows <- turn_groups[[tid]] %||% integer()
    e_rows <- event_groups[[tid]] %||% integer()
    t_df <- turns[t_rows, , drop = FALSE]
    if (nrow(t_df) > 0L) {
      t_df <- t_df[order(t_df$turn_index, method = "radix"), , drop = FALSE]
    }
    e_df <- events[e_rows, , drop = FALSE]
    if (nrow(e_df) > 0L) {
      e_df <- e_df[
        order(e_df$event_index, e_df$event_id, method = "radix"),
        ,
        drop = FALSE
      ]
    }

    n_turns[[i]] <- nrow(t_df)
    n_events[[i]] <- nrow(e_df)
    call_mask <- e_df$event_type %in% "tool_call"
    res_mask <- e_df$event_type %in% "tool_result"
    n_tool_calls[[i]] <- sum(call_mask)
    n_tool_errors[[i]] <- sum(
      res_mask &
        ((e_df$status %in% c("failed", "cancelled")) |
          (!is.na(e_df$error) & nzchar(trimws(e_df$error))))
    )
    n_losses[[i]] <- sum(is.na(loss_owners) | loss_owners == tid)
    has_content[[i]] <- views_has_visible_content(
      t_df,
      e_df,
      include_system = include_system
    )

    rendered <- views_render_turns_xml(
      t_df,
      e_df,
      include_system = include_system,
      include_tool_io = include_tool_io
    )
    bounded <- views_truncate_text(rendered, max_chars)
    transcript[[i]] <- bounded$text
    char_count[[i]] <- bounded$char_count
    truncated[[i]] <- bounded$truncated
  }

  tibble::tibble(
    trajectory_id = info$trajectory_id,
    source_type = info$source_type,
    agent = info$agent,
    model = info$model,
    status = info$status,
    n_turns = n_turns,
    n_events = n_events,
    n_tool_calls = n_tool_calls,
    n_tool_errors = n_tool_errors,
    n_losses = n_losses,
    has_capture_loss = traj_capture_loss,
    has_content = has_content,
    transcript = transcript,
    char_count = char_count,
    truncated = truncated
  )
}

views_check_max_chars <- function(x, call) {
  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      is.na(x) ||
      !is.finite(x) ||
      x < 1 ||
      x != floor(x)
  ) {
    scans_abort(
      "{.arg max_chars} must be a positive whole number.",
      class = "scans_error_view_input",
      call = call
    )
  }
  as.integer(x)
}

views_empty_exchanges <- function() {
  tibble::tibble(
    trajectory_id = character(),
    exchange_index = integer(),
    exchange_id = character(),
    exchange_basis = character(),
    source_type = character(),
    model = character(),
    status = character(),
    user_text = character(),
    assistant_text = character(),
    tool_names = character(),
    n_turns = integer(),
    n_tool_calls = integer(),
    n_tool_errors = integer(),
    has_tool_error = logical(),
    provenance_class = character(),
    n_capture_losses = integer(),
    has_capture_loss = logical(),
    first_event_id = character(),
    last_assistant_event_id = character(),
    last_assistant_turn_id = character(),
    exchange_text = character(),
    truncated = logical()
  )
}

views_empty_transcripts <- function() {
  tibble::tibble(
    trajectory_id = character(),
    source_type = character(),
    agent = character(),
    model = character(),
    status = character(),
    n_turns = integer(),
    n_events = integer(),
    n_tool_calls = integer(),
    n_tool_errors = integer(),
    n_losses = integer(),
    has_capture_loss = logical(),
    has_content = logical(),
    transcript = character(),
    char_count = integer(),
    truncated = logical()
  )
}

views_trajectory_capture_loss <- function(ids, losses, loss_owners) {
  if (nrow(losses) == 0L) {
    return(rep(FALSE, length(ids)))
  }
  is_cap <- grepl("^(read_info|capture)($|[.$])", losses$field) |
    losses$field %in% c("turns", "events", "messages", "parts")
  if (!any(is_cap)) {
    return(rep(FALSE, length(ids)))
  }
  if (any(is.na(loss_owners) & is_cap)) {
    return(rep(TRUE, length(ids)))
  }
  flagged_ids <- unique(loss_owners[is_cap])
  ids %in% flagged_ids
}

views_has_visible_content <- function(turns, events, include_system = FALSE) {
  if (nrow(events) == 0L) {
    return(FALSE)
  }
  in_scope <- if (isTRUE(include_system)) {
    rep(TRUE, nrow(events))
  } else {
    valid_turn_ids <- if (nrow(turns) > 0L) {
      turns$turn_id[!(turns$role %in% "system")]
    } else {
      character()
    }
    (events$turn_id %in% valid_turn_ids) | is.na(events$turn_id)
  }
  is_thinking <- events$content_type %in% "thinking"
  any(
    in_scope &
      !is_thinking &
      events$event_type %in% "content" &
      !is.na(events$text) &
      nzchar(trimws(events$text))
  )
}

views_truncate_text <- function(text, max_chars) {
  total <- nchar(text)
  if (total <= max_chars) {
    return(list(text = text, char_count = as.integer(total), truncated = FALSE))
  }
  list(
    text = substr(text, 1L, max_chars),
    char_count = as.integer(total),
    truncated = TRUE
  )
}

views_render_turns_xml <- function(
  turns,
  events,
  include_system = FALSE,
  include_tool_io = TRUE
) {
  if (nrow(turns) == 0L && nrow(events) == 0L) {
    return("")
  }
  if (!include_system && nrow(turns) > 0L) {
    keep_turns <- !(turns$role %in% "system")
    turns <- turns[keep_turns, , drop = FALSE]
  }
  valid_turn_ids <- turns$turn_id
  blocks <- character()

  for (i in seq_len(nrow(turns))) {
    tid <- turns$turn_id[[i]]
    role <- turns$role[[i]] %||% "unknown"
    t_idx <- turns$turn_index[[i]]
    t_events <- events[events$turn_id %in% tid, , drop = FALSE]
    lines <- views_render_events_xml(
      t_events,
      include_tool_io = include_tool_io
    )
    if (!length(lines)) {
      next
    }
    blocks <- c(
      blocks,
      paste0(
        "<turn index=\"",
        t_idx,
        "\" role=\"",
        views_xml_attr(role),
        "\">\n",
        paste(lines, collapse = "\n"),
        "\n</turn>"
      )
    )
  }

  orphan_events <- events[
    is.na(events$turn_id) | !(events$turn_id %in% valid_turn_ids),
    ,
    drop = FALSE
  ]
  if (!include_system && nrow(orphan_events) > 0L) {
    # Leave truly unassigned events (turn_id is NA), drop events belonging to excluded system turns.
    orphan_events <- orphan_events[is.na(orphan_events$turn_id), , drop = FALSE]
  }
  if (nrow(orphan_events) > 0L) {
    orphan_lines <- views_render_events_xml(
      orphan_events,
      include_tool_io = include_tool_io
    )
    if (length(orphan_lines)) {
      blocks <- c(
        blocks,
        paste0(
          "<run_events>\n",
          paste(orphan_lines, collapse = "\n"),
          "\n</run_events>"
        )
      )
    }
  }

  paste(blocks, collapse = "\n\n")
}

views_render_events_xml <- function(events, include_tool_io = TRUE) {
  out <- character()
  for (j in seq_len(nrow(events))) {
    etype <- events$event_type[[j]]
    txt <- events$text[[j]]
    name <- events$name[[j]]
    call_id <- events$call_id[[j]]
    status <- events$status[[j]]
    err <- events$error[[j]]

    if (identical(etype, "content")) {
      if (identical(events$content_type[[j]], "thinking")) {
        next
      }
      if (!is.na(txt) && nzchar(trimws(txt))) {
        out <- c(out, txt)
      }
    } else if (etype %in% c("tool_call", "tool_result") && include_tool_io) {
      val <- if ("value" %in% names(events)) events$value[[j]] else NULL
      val_txt <- route_render(NA_character_, val)
      payload <- if (!is.na(txt) && nzchar(trimws(txt))) {
        txt
      } else if (!is.na(err) && nzchar(trimws(err))) {
        err
      } else if (!is.na(val_txt) && nzchar(trimws(val_txt))) {
        val_txt
      } else {
        ""
      }
      attrs <- paste0("name=\"", views_xml_attr(name %||% ""), "\"")
      if (!is.na(call_id) && nzchar(call_id)) {
        attrs <- paste0(attrs, " call_id=\"", views_xml_attr(call_id), "\"")
      }
      if (identical(etype, "tool_result") && !is.na(status) && nzchar(status)) {
        attrs <- paste0(attrs, " status=\"", views_xml_attr(status), "\"")
      }
      tag <- if (identical(etype, "tool_call")) "tool_call" else "tool_result"
      out <- c(out, paste0("<", tag, " ", attrs, ">", payload, "</", tag, ">"))
    }
  }
  out
}

views_xml_attr <- function(x) {
  x <- as.character(x)
  if (length(x) == 0L || is.na(x)) {
    return("")
  }
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}
