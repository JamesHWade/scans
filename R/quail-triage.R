#' Rank trajectories for review using calibrated Quail `AI.SCORE`
#'
#' `triage_trajectories()` evaluates a single explicit semantic criterion across
#' eligible trajectories using Quail's calibrated single-pass `AI.SCORE` and
#' returns the highest-scoring `top_k` candidates for human review. Trajectories
#' that fail local capture or content checks are excluded before GPU execution
#' and listed in `unassessed`.
#'
#' Scores reflect the single criterion only and are never combined into a
#' composite health score.
#'
#' @param x A [TrajectoryBundle].
#' @param criterion One non-empty question or criterion evaluated by `AI.SCORE`
#'   (for example `"Did the assistant fabricate an action or ignore a tool error?"`).
#' @param backend A [quail_backend()]. Required unless `dry_run = TRUE`.
#' @param target Granularity to score: `"transcript"`, `"exchange"`, or
#'   `"assistant_content"`.
#' @param where Optional SQL predicate over `src` (and `t` when `target =
#'   "assistant_content"`).
#' @param top_k Maximum ranked rows to return. Defaults to `50L`.
#' @param min_score Optional minimum score threshold in `[0, 1]` applied before
#'   `top_k`.
#' @param extract_span Logical; if `TRUE` and `target = "assistant_content"`,
#'   also request `AI.EXTRACT_SPAN()` and include verified `char_span` offsets
#'   and verbatim `excerpt` text.
#' @param span_question Optional extraction instruction for `AI.EXTRACT_SPAN()`.
#'   Defaults to `criterion`.
#' @param require_complete Character vector of loss domains that exclude a
#'   trajectory locally before inference.
#' @param require_content Logical; if `TRUE` (default), trajectories without
#'   recorded content text are excluded locally.
#' @param max_chars Optional positive integer character limit passed to
#'   [quail_tables()] when rendering `transcript` (`32000L` by default) or
#'   `exchange_text` (`8000L` by default). Trajectories whose rendered record is
#'   truncated are excluded locally in `unassessed` with `insufficient_evidence`.
#' @param budget Optional [scans_budget()], overriding `backend$budget`.
#' @param dry_run Logical; if `TRUE`, return a `scans_quail_plan` summary
#'   (including `n_eligible` and `n_unassessed`) without calling `backend`.
#'
#' @returns A `scans_triage` list with `ranked`, `all_scores`, `unassessed`,
#'   and `meta` (or a `scans_quail_plan` when `dry_run = TRUE`).
#' @export
#' @examples
#' bundle <- TrajectoryBundle(
#'   data.frame(trajectory_id = "run-1", source_type = "manual"),
#'   data.frame(trajectory_id = "run-1", turn_id = "t-1", turn_index = 1L,
#'              role = "assistant"),
#'   data.frame(trajectory_id = "run-1", event_id = "e-1", event_index = 1L,
#'              turn_id = "t-1", event_type = "content",
#'              text = "Sorry, I cannot help with that.")
#' )
#' triage_trajectories(
#'   bundle,
#'   criterion = "Did the assistant refuse the user's request?",
#'   dry_run = TRUE
#' )
triage_trajectories <- function(
  x,
  criterion,
  backend = NULL,
  target = c("transcript", "exchange", "assistant_content"),
  where = NULL,
  top_k = 50L,
  min_score = NULL,
  extract_span = FALSE,
  span_question = NULL,
  require_complete = character(),
  require_content = TRUE,
  max_chars = NULL,
  budget = NULL,
  dry_run = FALSE
) {
  check_trajectory_bundle(x)
  call <- rlang::caller_env()
  if (
    !rlang::is_string(criterion) ||
      is.na(criterion) ||
      !nzchar(trimws(criterion))
  ) {
    scans_abort(
      "{.arg criterion} must be one non-empty string.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  target <- rlang::arg_match(
    target,
    c("transcript", "exchange", "assistant_content"),
    error_call = call
  )
  if (!is.null(where) && (!rlang::is_string(where) || !nzchar(trimws(where)))) {
    scans_abort(
      "{.arg where} must be one non-empty SQL string or {.code NULL}.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  top_k <- quail_check_pos_int(top_k, "top_k", call)
  if (!is.null(min_score)) {
    min_score <- quail_check_unit_score(min_score, "min_score", call)
  }
  if (!rlang::is_bool(extract_span)) {
    scans_abort(
      "{.arg extract_span} must be {.code TRUE} or {.code FALSE}.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  if (extract_span && !identical(target, "assistant_content")) {
    scans_abort(
      "{.arg extract_span} is supported when {.arg target} is {.val assistant_content}.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  if (
    !is.null(span_question) &&
      (!rlang::is_string(span_question) || !nzchar(trimws(span_question)))
  ) {
    scans_abort(
      "{.arg span_question} must be one non-empty string or {.code NULL}.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  if (!rlang::is_bool(require_content)) {
    scans_abort(
      "{.arg require_content} must be {.code TRUE} or {.code FALSE}.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  if (!is.character(require_complete) || anyNA(require_complete)) {
    scans_abort(
      "{.arg require_complete} must be a character vector without missing values.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  if (!rlang::is_bool(dry_run)) {
    scans_abort(
      "{.arg dry_run} must be {.code TRUE} or {.code FALSE}.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  if (!is.null(max_chars)) {
    max_chars <- quail_check_pos_int(max_chars, "max_chars", call)
  }
  max_transcript_chars <- max_chars %||% 32000L
  max_exchange_chars <- max_chars %||% 8000L
  if (!dry_run) {
    quail_check_backend(backend, call = call)
  } else if (!is.null(backend)) {
    quail_check_backend(backend, call = call)
  }

  active_budget <- budget %||%
    if (!is.null(backend)) backend$budget else scans_budget()
  if (!inherits(active_budget, "scans_budget")) {
    scans_abort(
      "{.arg budget} must be created with {.fn scans_budget}.",
      class = "scans_error_budget",
      call = call
    )
  }

  info <- trajectory_info(x)
  turns <- trajectory_turns(x)
  events <- trajectory_events(x)
  losses <- trajectory_losses(x)
  evaluations <- trajectory_evaluations(x)
  ids <- info$trajectory_id
  owners <- scan_loss_trajectory_ids(losses, turns, events)
  turn_groups <- scan_split_trajectory_rows(turns, ids)
  event_groups <- scan_split_trajectory_rows(events, ids)
  eval_groups <- scan_split_trajectory_rows(evaluations, ids)

  gate <- quail_build_eligibility_fn(
    require_complete = require_complete,
    require_content = require_content
  )
  eligible <- logical(length(ids))
  unassessed_rows <- list()
  for (i in seq_along(ids)) {
    loss_rows <- which(is.na(owners) | owners == ids[[i]])
    traj <- scanner_make_trajectory(
      ids[[i]],
      info[i, , drop = FALSE],
      turn_groups[[i]],
      event_groups[[i]],
      eval_groups[[i]],
      losses[loss_rows, , drop = FALSE]
    )
    res <- gate(traj, list())
    if (inherits(res, "scans_scanner_unassessed")) {
      unassessed_rows[[length(unassessed_rows) + 1L]] <- tibble::tibble(
        trajectory_id = ids[[i]],
        status = res$status,
        reason = res$reason
      )
    } else {
      eligible[[i]] <- TRUE
    }
  }
  unassessed <- if (length(unassessed_rows)) {
    trajectory_bind_rows(unassessed_rows)
  } else {
    tibble::tibble(
      trajectory_id = character(),
      status = character(),
      reason = character()
    )
  }
  eligible_ids <- ids[eligible]

  tgt <- quail_target_sql_spec(target, where)
  score_expr <- paste0(
    "AI.SCORE(",
    quail_prompt_expr(criterion, tgt$text_expr),
    ") AS score"
  )
  span_expr <- if (isTRUE(extract_span)) {
    q <- gsub("'", "''", span_question %||% criterion, fixed = TRUE)
    paste0(", AI.EXTRACT_SPAN(", tgt$text_expr, ", '", q, "') AS char_span")
  } else {
    ""
  }
  sql <- paste0(
    "SELECT ",
    tgt$id_select,
    ", ",
    score_expr,
    span_expr,
    "\n",
    tgt$from,
    "\nWHERE ",
    tgt$where,
    "\nORDER BY score DESC"
  )

  sub_bundle <- if (length(eligible_ids)) {
    scanner_subset_bundle(x, eligible_ids)
  } else {
    scanner_subset_bundle(x, character())
  }
  exported <- quail_tables(
    sub_bundle,
    tables = tgt$tables,
    max_exchange_chars = max_exchange_chars,
    max_transcript_chars = max_transcript_chars
  )
  truncated_ids <- quail_truncated_trajectory_ids(exported)
  if (length(truncated_ids) > 0L) {
    trunc_reason <- quail_truncation_reason(
      tgt$tables,
      max_transcript_chars,
      max_exchange_chars
    )
    trunc_rows <- tibble::tibble(
      trajectory_id = truncated_ids,
      status = rep("insufficient_evidence", length(truncated_ids)),
      reason = rep(trunc_reason, length(truncated_ids))
    )
    unassessed <- trajectory_bind_rows(list(unassessed, trunc_rows))
    unassessed <- unassessed[
      order(match(unassessed$trajectory_id, ids), method = "radix"),
      ,
      drop = FALSE
    ]
    eligible_ids <- setdiff(eligible_ids, truncated_ids)
    exported <- quail_subset_exported_tables(exported, eligible_ids)
  }
  n_traj <- length(eligible_ids)
  n_rows <- sum(vapply(exported, nrow, integer(1)))
  est_tokens <- quail_estimate_tokens(exported)
  scans_budget_check(active_budget, n_traj, n_rows, est_tokens, call = call)

  if (dry_run) {
    return(structure(
      list(
        sql = sql,
        tables = names(exported),
        table_rows = vapply(exported, nrow, integer(1)),
        n_trajectories = n_traj,
        n_eligible = n_traj,
        n_unassessed = nrow(unassessed),
        n_rows = n_rows,
        estimated_input_tokens = est_tokens,
        model = if (!is.null(backend)) backend$model else NA_character_,
        budget = active_budget
      ),
      class = "scans_quail_plan"
    ))
  }

  empty_scores <- function() {
    out <- tibble::tibble(
      rank = integer(),
      trajectory_id = character(),
      turn_id = character(),
      event_id = character(),
      score = numeric()
    )
    if (isTRUE(extract_span)) {
      out$char_span <- list()
      out$excerpt <- character()
    }
    out
  }

  if (!length(eligible_ids)) {
    return(structure(
      list(
        ranked = empty_scores(),
        all_scores = empty_scores(),
        unassessed = unassessed,
        meta = list(
          criterion = criterion,
          target = target,
          model = backend$model,
          top_k = top_k,
          min_score = min_score,
          n_total = length(ids),
          n_eligible = 0L,
          n_unassessed = nrow(unassessed),
          estimated_input_tokens = est_tokens
        )
      ),
      class = "scans_triage"
    ))
  }

  raw <- quail_execute(
    backend,
    exported,
    sql,
    budget = active_budget,
    call = call
  )
  if (!is.data.frame(raw) || nrow(raw) == 0L) {
    all_scores <- empty_scores()
  } else {
    if (!all(c("trajectory_id", "score") %in% names(raw))) {
      scans_abort(
        "Quail triage result must contain {.field trajectory_id} and {.field score}.",
        class = "scans_error_quail_execution",
        call = call
      )
    }
    if (!is.numeric(raw$score) && !all(is.na(raw$score))) {
      scans_abort(
        "Quail triage {.field score} column must be numeric.",
        class = "scans_error_quail_execution",
        call = call
      )
    }
    scores <- as.numeric(raw$score)
    if (any(!is.na(scores) & (!is.finite(scores) | scores < 0 | scores > 1))) {
      scans_abort(
        "Quail triage scores must fall in [0, 1].",
        class = "scans_error_quail_execution",
        call = call
      )
    }
    tids <- as.character(raw$trajectory_id)
    if (!all(tids %in% eligible_ids)) {
      scans_abort(
        "Quail triage returned a {.field trajectory_id} outside the eligible scope.",
        class = "scans_error_quail_execution",
        call = call
      )
    }
    n <- nrow(raw)
    turn_col <- if ("turn_id" %in% names(raw)) {
      as.character(raw$turn_id)
    } else {
      rep(NA_character_, n)
    }
    event_col <- if ("event_id" %in% names(raw)) {
      as.character(raw$event_id)
    } else {
      rep(NA_character_, n)
    }
    has_turn <- !is.na(turn_col) & nzchar(turn_col)
    if (any(has_turn)) {
      t_match <- match(turn_col[has_turn], turns$turn_id)
      if (
        anyNA(t_match) || any(turns$trajectory_id[t_match] != tids[has_turn])
      ) {
        scans_abort(
          "Quail triage returned a {.field turn_id} outside the matching {.field trajectory_id}.",
          class = "scans_error_quail_execution",
          call = call
        )
      }
    }
    has_event <- !is.na(event_col) & nzchar(event_col)
    if (any(has_event)) {
      e_match <- match(event_col[has_event], events$event_id)
      if (
        anyNA(e_match) || any(events$trajectory_id[e_match] != tids[has_event])
      ) {
        scans_abort(
          "Quail triage returned an {.field event_id} outside the matching {.field trajectory_id}.",
          class = "scans_error_quail_execution",
          call = call
        )
      }
      has_both <- has_turn & has_event
      if (any(has_both)) {
        e_both <- match(event_col[has_both], events$event_id)
        if (
          any(
            is.na(events$turn_id[e_both]) |
              events$turn_id[e_both] != turn_col[has_both]
          )
        ) {
          scans_abort(
            "Quail triage returned an {.field event_id} that does not belong to its {.field turn_id}.",
            class = "scans_error_quail_execution",
            call = call
          )
        }
      }
    }
    traj_pos <- match(tids, ids)
    ev_pos <- match(event_col, events$event_id)
    ev_pos[is.na(ev_pos)] <- 0L
    ord <- order(-scores, traj_pos, ev_pos, method = "radix", na.last = TRUE)

    all_scores <- tibble::tibble(
      rank = seq_len(n),
      trajectory_id = tids[ord],
      turn_id = turn_col[ord],
      event_id = event_col[ord],
      score = scores[ord]
    )
    if (isTRUE(extract_span)) {
      spans <- vector("list", n)
      excerpts <- rep(NA_character_, n)
      for (idx in seq_len(n)) {
        orig_row <- ord[[idx]]
        sp <- quail_extract_row_span(raw, orig_row)
        ev_id <- event_col[[orig_row]]
        if (!is.null(sp) && !is.na(ev_id)) {
          ev_row <- match(ev_id, events$event_id)
          txt <- if (!is.na(ev_row)) events$text[[ev_row]] else NA_character_
          if (
            !is.na(txt) &&
              sp[[1L]] >= 1L &&
              sp[[1L]] <= sp[[2L]] &&
              sp[[2L]] <= nchar(txt)
          ) {
            spans[[idx]] <- sp
            excerpts[[idx]] <- substr(txt, sp[[1L]], sp[[2L]])
          }
        }
      }
      all_scores$char_span <- spans
      all_scores$excerpt <- excerpts
    }
  }

  ranked <- all_scores
  if (!is.null(min_score) && nrow(ranked) > 0L) {
    ranked <- ranked[
      !is.na(ranked$score) & ranked$score >= min_score,
      ,
      drop = FALSE
    ]
  }
  if (nrow(ranked) > top_k) {
    ranked <- ranked[seq_len(top_k), , drop = FALSE]
  }
  if (nrow(ranked) > 0L) {
    ranked$rank <- seq_len(nrow(ranked))
  }

  structure(
    list(
      ranked = ranked,
      all_scores = all_scores,
      unassessed = unassessed,
      meta = list(
        criterion = criterion,
        target = target,
        model = backend$model,
        top_k = top_k,
        min_score = min_score,
        n_total = length(ids),
        n_eligible = length(eligible_ids),
        n_unassessed = nrow(unassessed),
        estimated_input_tokens = est_tokens
      )
    ),
    class = "scans_triage"
  )
}

#' @export
print.scans_triage <- function(x, ...) {
  cli::cli_text(
    "{.cls scans_triage} ({x$meta$model}, target: {x$meta$target})"
  )
  cli::cli_text(
    "Ranked: {nrow(x$ranked)} of {nrow(x$all_scores)} scored rows | Eligible: {x$meta$n_eligible}/{x$meta$n_total} trajectories | Unassessed: {x$meta$n_unassessed}"
  )
  invisible(x)
}
