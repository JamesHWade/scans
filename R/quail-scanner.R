#' Define a model-backed batch scanner using Quail AI-SQL
#'
#' `quail_scanner()` creates a `scans_quail_scanner` (inheriting from
#' [batch_scanner()]) that evaluates semantic conditions over retained
#' trajectory records using a [quail_backend()].
#'
#' Before contacting Quail, `quail_scanner()` runs deterministic local gating in
#' R (`require_complete`, `require_content`, and optional `eligibility_fn`) so
#' trajectories with capture losses or missing content are marked
#' `insufficient_evidence` locally and never sent to the model. Only
#' serializable provenance (`backend`, `model`, `op`, `target`, `threshold`,
#' `labels`, `prompt_hash`, `sql_hash`) is recorded in `settings`; endpoints,
#' API keys, and transport closures are never saved in investigations.
#'
#' When multiple compatible `quail_scanner()` objects (sharing the same
#' backend, `target`, `where`, and `extract_span = FALSE`) are passed together
#' to [assess_trajectory_scans()] or [scan_trajectories()], `scans` fuses them
#' into a single AI-SQL query so shared transcripts are prefilled once.
#'
#' @param name One scanner name: lower-case letters, digits, and underscores,
#'   starting with a letter, not matching a built-in name in [scan_registry()].
#' @param description One sentence describing what a finding means.
#' @param required_evidence One sentence naming the recorded evidence the
#'   scanner needs before it can assess a trajectory.
#' @param backend A [quail_backend()].
#' @param op Quail operator when `sql` is `NULL`: `"if"` (`AI.IF`), `"score"`
#'   (`AI.SCORE`), or `"classify"` (`AI.CLASSIFY`).
#' @param prompt Prompt instruction evaluated against the target record when
#'   `sql` is `NULL`. Interpolated record text is wrapped in XML `<record>` tags.
#' @param target Granularity queried when `sql` is `NULL`: `"transcript"`,
#'   `"exchange"`, `"assistant_content"`, or `"event"`.
#' @param where Optional extra SQL predicate over `src` (and `t` when `target =
#'   "assistant_content"`), for example `"src.has_tool_error"`.
#' @param threshold Numeric score cutoff in `[0, 1]` used when `op = "score"`.
#'   Defaults to `0.5`.
#' @param labels Character vector of at least two class labels used when
#'   `op = "classify"`.
#' @param flag_labels Non-empty subset of `labels` that produces findings when
#'   `op = "classify"`.
#' @param extract_span Logical; if `TRUE` (for `"assistant_content"` or
#'   `"event"` targets), also run `AI.EXTRACT_SPAN()` and attach validated
#'   1-based `char_span` offsets to each finding's `value`.
#' @param span_question Optional extraction instruction for `AI.EXTRACT_SPAN()`.
#'   Defaults to `description`.
#' @param sql Optional custom AI-SQL query string overriding generated SQL. Must
#'   return `trajectory_id` (plus optional `turn_id`, `event_id`, `score`,
#'   `class`, `span_start`, `span_end`, `label`, `explanation`).
#' @param require_complete Character vector of loss domains that mark a
#'   trajectory `insufficient_evidence` locally before inference (such as
#'   `"capture"`, `"turns"`, `"events"`, `"tool_capture"`, `"provenance"`).
#' @param require_content Logical; if `TRUE` (default), trajectories without
#'   recorded non-blank content text are marked `insufficient_evidence` locally.
#' @param eligibility_fn Optional additional per-trajectory gating function
#'   `function(trajectory, settings)` run after `require_complete` and
#'   `require_content`.
#' @param label Optional short finding label; defaults to `name`.
#' @param explanation Optional one-sentence finding explanation; defaults to
#'   `description`.
#' @param version Non-empty scanner version string.
#' @param severity `"warning"` or `"error"`.
#' @param settings Optional named list of serializable user settings merged
#'   with provenance metadata.
#' @param max_chars Optional positive integer character limit passed to
#'   [quail_tables()] when rendering `transcript` (`32000L` by default) or
#'   `exchange_text` (`8000L` by default). Trajectories whose rendered record is
#'   truncated are marked `insufficient_evidence` locally instead of being
#'   scored on a prefix.
#' @param budget Optional [scans_budget()], overriding `backend$budget`.
#'
#' @returns A `scans_quail_scanner` (inheriting from `scans_batch_scanner` and
#'   `scans_scanner`).
#' @export
#' @examples
#' if (rlang::is_installed("digest")) {
#'   backend <- quail_backend(
#'     endpoint = "https://quail.example.com",
#'     model = "qwen3-4b-fp8",
#'     api_key = ""
#'   )
#'   s <- quail_scanner(
#'     name = "support_frustrated_user",
#'     description = "The user expressed frustration or dissatisfaction.",
#'     required_evidence = "Recorded conversation transcript without capture loss.",
#'     backend = backend,
#'     op = "score",
#'     prompt = "Did the user express frustration, anger, or dissatisfaction?",
#'     threshold = 0.75,
#'     require_complete = c("turns", "events")
#'   )
#'   s
#' }
quail_scanner <- function(
  name,
  description,
  required_evidence,
  backend,
  op = c("if", "score", "classify"),
  prompt = NULL,
  target = c("transcript", "exchange", "assistant_content", "event"),
  where = NULL,
  threshold = 0.5,
  labels = NULL,
  flag_labels = NULL,
  extract_span = FALSE,
  span_question = NULL,
  sql = NULL,
  require_complete = character(),
  require_content = TRUE,
  eligibility_fn = NULL,
  label = NULL,
  explanation = NULL,
  version = "1",
  severity = "warning",
  settings = list(),
  max_chars = NULL,
  budget = NULL
) {
  call <- rlang::caller_env()
  rlang::check_installed(
    "digest",
    reason = "to record Quail prompt and SQL hashes."
  )
  quail_check_backend(backend, call = call)
  op <- rlang::arg_match(op, c("if", "score", "classify"), error_call = call)
  target <- rlang::arg_match(
    target,
    c("transcript", "exchange", "assistant_content", "event"),
    error_call = call
  )
  if (!rlang::is_bool(extract_span)) {
    scanner_abort(
      "{.arg extract_span} must be {.code TRUE} or {.code FALSE}.",
      call
    )
  }
  if (!rlang::is_bool(require_content)) {
    scanner_abort(
      "{.arg require_content} must be {.code TRUE} or {.code FALSE}.",
      call
    )
  }
  if (!is.character(require_complete) || anyNA(require_complete)) {
    scanner_abort(
      "{.arg require_complete} must be a character vector without missing values.",
      call
    )
  }
  if (!is.null(where) && (!rlang::is_string(where) || !nzchar(trimws(where)))) {
    scanner_abort(
      "{.arg where} must be one non-empty SQL string or {.code NULL}.",
      call
    )
  }
  if (!is.null(eligibility_fn) && !is.function(eligibility_fn)) {
    scanner_abort(
      "{.arg eligibility_fn} must be a function or {.code NULL}.",
      call
    )
  }
  if (!is.null(max_chars)) {
    max_chars <- quail_check_pos_int(max_chars, "max_chars", call)
  }
  max_transcript_chars <- max_chars %||% 32000L
  max_exchange_chars <- max_chars %||% 8000L

  active_budget <- budget %||% backend$budget
  if (!inherits(active_budget, "scans_budget")) {
    scanner_abort(
      "{.arg budget} must be created with {.fn scans_budget}.",
      call
    )
  }

  if (is.null(sql)) {
    if (!rlang::is_string(prompt) || is.na(prompt) || !nzchar(trimws(prompt))) {
      scanner_abort(
        "{.arg prompt} must be one non-empty string when {.arg sql} is {.code NULL}.",
        call
      )
    }
    if (identical(op, "score")) {
      quail_check_unit_score(threshold, "threshold", call)
    }
    if (identical(op, "classify")) {
      if (
        !is.character(labels) ||
          length(labels) < 2L ||
          anyNA(labels) ||
          !all(nzchar(trimws(labels))) ||
          anyDuplicated(labels)
      ) {
        scanner_abort(
          "{.arg labels} must be at least two unique non-empty strings when {.arg op} is {.val classify}.",
          call
        )
      }
      if (
        !is.character(flag_labels) ||
          length(flag_labels) < 1L ||
          anyNA(flag_labels) ||
          !all(flag_labels %in% labels)
      ) {
        scanner_abort(
          "{.arg flag_labels} must be a non-empty subset of {.arg labels}.",
          call
        )
      }
    }
    if (extract_span && !target %in% c("assistant_content", "event")) {
      scanner_abort(
        c(
          "{.arg extract_span} requires {.arg target} to be {.val assistant_content} or {.val event}.",
          i = "Character span offsets are validated against {.field events$text}."
        ),
        call
      )
    }
  } else {
    if (!rlang::is_string(sql) || is.na(sql) || !nzchar(trimws(sql))) {
      scanner_abort("{.arg sql} must be one non-empty SQL string.", call)
    }
  }

  if (!trajectory_is_named_list(settings) || !investigation_is_data(settings)) {
    scanner_abort(
      "{.arg settings} must be a named list of serializable data.",
      call
    )
  }

  finding_label <- label %||% name
  finding_explanation <- explanation %||% description
  scanner_check_string(finding_label, "label", call)
  scanner_check_string(finding_explanation, "explanation", call)
  if (
    !is.null(span_question) &&
      (!rlang::is_string(span_question) || !nzchar(trimws(span_question)))
  ) {
    scanner_abort(
      "{.arg span_question} must be one non-empty string or {.code NULL}.",
      call
    )
  }

  spec <- list(
    name = name,
    op = op,
    prompt = prompt,
    target = target,
    where = where,
    threshold = if (identical(op, "score")) as.numeric(threshold) else NULL,
    labels = labels,
    flag_labels = flag_labels,
    extract_span = extract_span,
    span_question = span_question %||% description,
    sql = sql,
    max_transcript_chars = max_transcript_chars,
    max_exchange_chars = max_exchange_chars,
    finding_label = finding_label,
    finding_explanation = finding_explanation
  )
  compiled <- if (is.null(sql)) {
    quail_compile_scanner_sql(spec)
  } else {
    interp_params <- settings
    if (identical(op, "score") && !"threshold" %in% names(interp_params)) {
      interp_params$threshold <- as.numeric(threshold)
    }
    compiled_sql <- quail_sql_interpolate(sql, interp_params, call = call)
    list(
      sql = compiled_sql,
      tables = quail_sql_referenced_tables(compiled_sql)
    )
  }
  spec$compiled_sql <- compiled$sql
  spec$tables <- compiled$tables

  provenance <- list(
    backend = "quail",
    model = backend$model,
    op = op,
    target = target,
    extract_span = extract_span,
    require_complete = require_complete,
    require_content = require_content,
    sql_hash = digest::digest(compiled$sql, algo = "sha256")
  )
  if (!is.null(prompt)) {
    provenance$prompt_hash <- digest::digest(prompt, algo = "sha256")
  }
  if (identical(op, "score")) {
    provenance$threshold <- as.numeric(threshold)
  }
  if (identical(op, "classify")) {
    provenance$labels <- labels
    provenance$flag_labels <- flag_labels
  }
  if (!is.null(max_chars)) {
    provenance$max_chars <- max_chars
  }
  merged_settings <- utils::modifyList(settings, provenance)

  gate <- quail_build_eligibility_fn(
    require_complete = require_complete,
    require_content = require_content,
    user_fn = eligibility_fn
  )

  fn <- function(bundle, settings_arg) {
    exported <- quail_tables(
      bundle,
      tables = spec$tables,
      max_exchange_chars = spec$max_exchange_chars,
      max_transcript_chars = spec$max_transcript_chars
    )
    runnable_ids <- trajectory_info(bundle)$trajectory_id
    truncated_ids <- quail_truncated_trajectory_ids(exported)
    unassessed_map <- list()
    if (length(truncated_ids) > 0L) {
      trunc_reason <- quail_truncation_reason(
        spec$tables,
        spec$max_transcript_chars,
        spec$max_exchange_chars
      )
      unassessed_map <- stats::setNames(
        lapply(truncated_ids, function(...) {
          scanner_unassessed("insufficient_evidence", trunc_reason)
        }),
        truncated_ids
      )
      runnable_ids <- setdiff(runnable_ids, truncated_ids)
      if (!length(runnable_ids)) {
        return(scanner_batch_results(
          findings = scanner_findings(),
          unassessed = unassessed_map
        ))
      }
      exported <- quail_subset_exported_tables(exported, runnable_ids)
    }

    n_traj <- length(runnable_ids)
    n_rows <- sum(vapply(exported, nrow, integer(1)))
    est_tokens <- quail_estimate_tokens(exported)
    scans_budget_check(active_budget, n_traj, n_rows, est_tokens)
    raw <- quail_execute(
      backend,
      exported,
      spec$compiled_sql,
      budget = active_budget
    )
    res <- quail_rows_to_batch_results(raw, spec)
    if (length(unassessed_map) > 0L) {
      return(scanner_batch_results(
        findings = res$findings,
        unassessed = unassessed_map,
        failures = res$failures
      ))
    }
    res
  }

  out <- batch_scanner(
    name = name,
    fn = fn,
    description = description,
    required_evidence = required_evidence,
    eligibility_fn = gate,
    origin = "model",
    version = version,
    severity = severity,
    settings = merged_settings
  )
  out$quail_spec <- spec
  out$quail_backend <- backend
  out$quail_budget <- active_budget
  class(out) <- c("scans_quail_scanner", class(out))
  out
}

quail_check_unit_score <- function(x, arg, call) {
  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      is.na(x) ||
      !is.finite(x) ||
      x < 0 ||
      x > 1
  ) {
    scanner_abort(
      "{.arg {arg}} must be a single number between 0 and 1.",
      call
    )
  }
  as.numeric(x)
}

quail_build_eligibility_fn <- function(
  require_complete = character(),
  require_content = TRUE,
  user_fn = NULL
) {
  force(require_complete)
  force(require_content)
  force(user_fn)
  function(trajectory, settings) {
    if (length(require_complete) > 0L && nrow(trajectory$losses) > 0L) {
      losses <- trajectory$losses
      events <- trajectory$events
      fields <- losses$field
      event_fields <- scan_event_loss_fields(fields)
      has_cap <- any(
        grepl("^(read_info|capture)($|[.$])", fields) |
          fields %in% c("turns", "events", "messages", "parts")
      )
      tool_events <- events[
        events$event_type %in% c("tool_call", "tool_result"),
        ,
        drop = FALSE
      ]
      content_events <- events[
        events$event_type %in% "content",
        ,
        drop = FALSE
      ]
      is_payload_field <- grepl(
        "^(contents\\$)?(text|value|arguments|error)($|\\$|\\.|\\[|@)",
        event_fields
      )
      is_tool_meta_field <- event_fields %in%
        c(
          "call_id",
          "tool_call_id",
          "name",
          "status",
          "error",
          "event_type",
          "contents$id",
          "contents$request$id",
          "contents$name",
          "contents$request$name",
          "contents$error"
        )
      tool_scope <- if (nrow(tool_events) > 0L) {
        scan_event_loss_scope(losses, tool_events)
      } else {
        is.na(losses$event_id)
      }
      content_scope <- if (nrow(content_events) > 0L) {
        scan_event_loss_scope(losses, content_events)
      } else {
        is.na(losses$event_id)
      }
      has_tool_loss <- has_cap ||
        any(tool_scope & (is_tool_meta_field | is_payload_field)) ||
        any(grepl(
          "^(tool_|call_id|arguments)",
          event_fields,
          ignore.case = TRUE
        ))
      has_content_payload_loss <- has_cap ||
        any(
          content_scope &
            grepl(
              "^(contents\\$)?(text|value|data)($|\\$|\\.|\\[|@)",
              event_fields
            )
        )
      has_event_payload_loss <- has_cap ||
        has_content_payload_loss ||
        any(is_payload_field)

      for (req in require_complete) {
        hit <- if (identical(req, "tool_capture")) {
          has_tool_loss
        } else if (identical(req, "content")) {
          has_content_payload_loss
        } else if (req %in% c("capture", "events", "messages", "parts")) {
          has_event_payload_loss || any(fields == req)
        } else if (identical(req, "turns")) {
          has_cap || has_content_payload_loss || any(fields == "turns")
        } else if (identical(req, "provenance")) {
          any(fields %in% "provenance")
        } else {
          any(fields == req)
        }
        if (hit) {
          return(scanner_unassessed(
            "insufficient_evidence",
            sprintf("Capture loss recorded on required evidence (%s).", req)
          ))
        }
      }
    }
    if (isTRUE(require_content)) {
      has_text <- views_has_visible_content(
        trajectory$turns,
        trajectory$events,
        include_system = FALSE
      )
      if (!has_text) {
        return(scanner_unassessed(
          "insufficient_evidence",
          "No recorded content text is available for semantic assessment."
        ))
      }
    }
    if (!is.null(user_fn)) {
      return(user_fn(trajectory, settings))
    }
    TRUE
  }
}

quail_target_sql_spec <- function(target, where = NULL) {
  spec <- switch(
    target,
    transcript = list(
      tables = "transcripts",
      from = "FROM transcripts src",
      id_select = "src.trajectory_id",
      text_expr = "src.transcript",
      where = "src.has_content AND TRIM(COALESCE(src.transcript, '')) <> ''"
    ),
    exchange = list(
      tables = "exchanges",
      from = "FROM exchanges src",
      id_select = "src.trajectory_id, src.last_assistant_turn_id AS turn_id, src.last_assistant_event_id AS event_id",
      text_expr = "src.exchange_text",
      where = "TRIM(COALESCE(src.exchange_text, '')) <> ''"
    ),
    assistant_content = list(
      tables = c("events", "turns"),
      from = paste(
        "FROM events src",
        "JOIN turns t ON src.trajectory_id = t.trajectory_id AND src.turn_id = t.turn_id"
      ),
      id_select = "src.trajectory_id, src.turn_id, src.event_id",
      text_expr = "src.text",
      where = paste(
        "t.role = 'assistant'",
        "AND src.event_type = 'content'",
        "AND (src.content_type IS NULL OR src.content_type <> 'thinking')",
        "AND src.text IS NOT NULL",
        "AND TRIM(src.text) <> ''"
      )
    ),
    event = list(
      tables = "events",
      from = "FROM events src",
      id_select = "src.trajectory_id, src.turn_id, src.event_id",
      text_expr = "src.text",
      where = "src.text IS NOT NULL AND TRIM(src.text) <> ''"
    )
  )
  if (!is.null(where)) {
    spec$where <- paste0("(", spec$where, ") AND (", where, ")")
  }
  spec
}

quail_prompt_expr <- function(prompt, text_expr) {
  escaped <- gsub("'", "''", prompt, fixed = TRUE)
  paste0(
    "PROMPT('",
    escaped,
    "\n<record>\n{0}\n</record>', ",
    text_expr,
    ")"
  )
}

quail_ai_expr <- function(spec, text_expr) {
  p <- quail_prompt_expr(spec$prompt, text_expr)
  switch(
    spec$op,
    `if` = paste0("AI.IF(", p, ")"),
    score = paste0("AI.SCORE(", p, ")"),
    classify = {
      lbls <- vapply(
        spec$labels,
        quail_sql_literal,
        character(1),
        name = "label"
      )
      paste0("AI.CLASSIFY(", p, ", [", paste(lbls, collapse = ", "), "])")
    }
  )
}

quail_compile_scanner_sql <- function(spec) {
  tgt <- quail_target_sql_spec(spec$target, spec$where)
  ai_expr <- quail_ai_expr(spec, tgt$text_expr)
  filter_cond <- switch(
    spec$op,
    `if` = "ai_value = TRUE",
    score = paste0("ai_value >= ", format(spec$threshold, scientific = FALSE)),
    classify = {
      flags <- vapply(
        spec$flag_labels,
        quail_sql_literal,
        character(1),
        name = "flag_label"
      )
      paste0("ai_value IN (", paste(flags, collapse = ", "), ")")
    }
  )
  span_select <- if (isTRUE(spec$extract_span)) {
    q <- gsub("'", "''", spec$span_question, fixed = TRUE)
    paste0(", AI.EXTRACT_SPAN(_target_text, '", q, "') AS char_span")
  } else {
    ""
  }
  span_cte_col <- if (isTRUE(spec$extract_span)) {
    paste0(", ", tgt$text_expr, " AS _target_text")
  } else {
    ""
  }
  out_cols <- if (identical(spec$target, "transcript")) {
    "trajectory_id"
  } else {
    "trajectory_id, turn_id, event_id"
  }

  sql <- paste0(
    "WITH evaluated AS (\n",
    "  SELECT ",
    tgt$id_select,
    span_cte_col,
    ", ",
    ai_expr,
    " AS ai_value\n",
    "  ",
    tgt$from,
    "\n",
    "  WHERE ",
    tgt$where,
    "\n",
    ")\n",
    "SELECT ",
    out_cols,
    ", ai_value",
    span_select,
    "\n",
    "FROM evaluated\n",
    "WHERE ",
    filter_cond
  )
  list(sql = sql, tables = tgt$tables)
}

quail_compile_fused_sql <- function(specs) {
  first <- specs[[1L]]
  tgt <- quail_target_sql_spec(first$target, first$where)
  ai_cols <- vapply(
    seq_along(specs),
    function(k) {
      paste0(quail_ai_expr(specs[[k]], tgt$text_expr), " AS scan_", k, "_val")
    },
    character(1)
  )
  sql <- paste0(
    "SELECT ",
    tgt$id_select,
    ",\n  ",
    paste(ai_cols, collapse = ",\n  "),
    "\n",
    tgt$from,
    "\nWHERE ",
    tgt$where
  )
  list(sql = sql, tables = tgt$tables)
}

quail_rows_to_batch_results <- function(raw, spec, ai_col = NULL) {
  if (!is.data.frame(raw) || nrow(raw) == 0L) {
    return(scanner_batch_results())
  }
  if (!"trajectory_id" %in% names(raw)) {
    scans_abort(
      "Quail result for scanner {.val {spec$name}} is missing {.field trajectory_id}.",
      class = "scans_error_quail_execution"
    )
  }

  keep <- rep(TRUE, nrow(raw))
  scores <- rep(NA_real_, nrow(raw))
  classes <- rep(NA_character_, nrow(raw))

  if (!is.null(ai_col) || is.null(spec$sql)) {
    val_col <- if (!is.null(ai_col)) {
      if (!ai_col %in% names(raw)) {
        scans_abort(
          "Quail result for scanner {.val {spec$name}} is missing expected column {.field {ai_col}}.",
          class = "scans_error_quail_execution"
        )
      }
      ai_col
    } else {
      expected_cols <- switch(
        spec$op,
        `if` = "ai_value",
        score = c("ai_value", "score"),
        classify = c("ai_value", "class")
      )
      hits <- intersect(expected_cols, names(raw))
      if (length(hits) == 0L) {
        scans_abort(
          "Quail result for scanner {.val {spec$name}} is missing expected AI output column.",
          class = "scans_error_quail_execution"
        )
      }
      hits[[1L]]
    }

    vals <- raw[[val_col]]
    if (identical(spec$op, "if")) {
      keep <- !is.na(vals) & as.logical(vals)
    } else if (identical(spec$op, "score")) {
      if (!is.numeric(vals)) {
        scans_abort(
          "Quail {.code AI.SCORE} column for {.val {spec$name}} must be numeric.",
          class = "scans_error_quail_execution"
        )
      }
      scores <- as.numeric(vals)
      bad <- !is.na(scores) & (!is.finite(scores) | scores < 0 | scores > 1)
      if (any(bad)) {
        scans_abort(
          "Quail {.code AI.SCORE} values must fall in [0, 1].",
          class = "scans_error_quail_execution"
        )
      }
      keep <- !is.na(scores) & scores >= spec$threshold
    } else if (identical(spec$op, "classify")) {
      classes <- as.character(vals)
      keep <- !is.na(classes) & classes %in% spec$flag_labels
    }
  } else {
    if ("score" %in% names(raw) && is.numeric(raw$score)) {
      scores <- as.numeric(raw$score)
      bad <- !is.na(scores) & (!is.finite(scores) | scores < 0 | scores > 1)
      if (any(bad)) {
        scans_abort(
          "Quail {.code AI.SCORE} values must fall in [0, 1].",
          class = "scans_error_quail_execution"
        )
      }
      if (identical(spec$op, "score")) {
        keep <- !is.na(scores) & scores >= spec$threshold
      }
    }
    if ("class" %in% names(raw)) {
      classes <- as.character(raw$class)
      if (identical(spec$op, "classify") && !is.null(spec$flag_labels)) {
        keep <- keep & !is.na(classes) & classes %in% spec$flag_labels
      }
    }
  }

  raw <- raw[keep, , drop = FALSE]
  scores <- scores[keep]
  classes <- classes[keep]
  if (nrow(raw) == 0L) {
    return(scanner_batch_results())
  }

  n <- nrow(raw)
  turn_ids <- if ("turn_id" %in% names(raw)) {
    as.character(raw$turn_id)
  } else {
    rep(NA_character_, n)
  }
  event_ids <- if ("event_id" %in% names(raw)) {
    as.character(raw$event_id)
  } else {
    rep(NA_character_, n)
  }
  labels <- if ("label" %in% names(raw)) {
    cand <- as.character(raw$label)
    ifelse(is.na(cand) | !nzchar(trimws(cand)), spec$finding_label, cand)
  } else {
    rep(spec$finding_label, n)
  }
  explanations <- if ("explanation" %in% names(raw)) {
    cand <- as.character(raw$explanation)
    ifelse(is.na(cand) | !nzchar(trimws(cand)), spec$finding_explanation, cand)
  } else if (identical(spec$op, "score") && !all(is.na(scores))) {
    ifelse(
      is.na(scores),
      spec$finding_explanation,
      sprintf("%s (score: %.2f)", spec$finding_explanation, scores)
    )
  } else if (identical(spec$op, "classify") && !all(is.na(classes))) {
    ifelse(
      is.na(classes),
      spec$finding_explanation,
      sprintf("%s (class: %s)", spec$finding_explanation, classes)
    )
  } else {
    rep(spec$finding_explanation, n)
  }

  values <- lapply(seq_len(n), function(i) {
    v <- list()
    if (!is.na(scores[[i]])) {
      v$score <- scores[[i]]
    }
    if (!is.na(classes[[i]])) {
      v$class <- classes[[i]]
    }
    span <- quail_extract_row_span(raw, i)
    if (!is.null(span)) {
      v$char_span <- span
    }
    v
  })

  scanner_batch_results(
    findings = scanner_findings(
      trajectory_id = as.character(raw$trajectory_id),
      turn_id = turn_ids,
      event_id = event_ids,
      label = labels,
      explanation = explanations,
      value = values
    )
  )
}

quail_extract_row_span <- function(raw, i) {
  if (all(c("span_start", "span_end") %in% names(raw))) {
    s <- raw$span_start[[i]]
    e <- raw$span_end[[i]]
    if (is.numeric(s) && is.numeric(e) && !is.na(s) && !is.na(e)) {
      return(c(as.integer(s), as.integer(e)))
    }
  }
  if ("char_span" %in% names(raw)) {
    val <- raw$char_span[[i]]
    if (is.numeric(val) && length(val) == 2L && !anyNA(val)) {
      return(as.integer(val))
    }
  }
  NULL
}

quail_backend_signature <- function(backend) {
  paste(
    backend$endpoint,
    backend$model,
    backend$mode,
    sep = "\r"
  )
}

# Co-executes groups of >= 2 fusable Quail scanners that share backend, target,
# and WHERE filter into a single AI-SQL SELECT so shared prefixes are prefilled once.
quail_run_fused_scanners <- function(
  x,
  scanners,
  ids,
  trajectories,
  eligibilities
) {
  is_fusable <- vapply(
    scanners,
    function(item) {
      inherits(item, "scans_quail_scanner") &&
        is.null(item$quail_spec$sql) &&
        isFALSE(item$quail_spec$extract_span)
    },
    logical(1)
  )
  candidates <- scanners[is_fusable]
  if (length(candidates) < 2L) {
    return(list())
  }

  keys <- vapply(
    candidates,
    function(item) {
      paste(
        quail_backend_signature(item$quail_backend),
        item$quail_spec$target,
        item$quail_spec$where %||% "",
        item$quail_spec$max_transcript_chars %||% 32000L,
        item$quail_spec$max_exchange_chars %||% 8000L,
        sep = "\r"
      )
    },
    character(1)
  )

  groups <- split(candidates, keys)
  out <- list()
  for (grp in groups) {
    if (length(grp) < 2L) {
      next
    }
    # Check transport and api_key identity (neither belongs in cache keys).
    ref_transport <- grp[[1L]]$quail_backend$transport
    ref_api_key <- grp[[1L]]$quail_backend$api_key
    same_transport <- all(vapply(
      grp,
      function(item) {
        identical(item$quail_backend$transport, ref_transport) &&
          identical(item$quail_backend$api_key, ref_api_key)
      },
      logical(1)
    ))
    if (!same_transport) {
      next
    }

    eligible_sets <- lapply(grp, function(item) {
      elig <- eligibilities[[item$name]]
      ids[vapply(elig, `[[`, logical(1), "eligible")]
    })
    union_ids <- ids[ids %in% unique(unlist(eligible_sets, use.names = FALSE))]
    if (!length(union_ids)) {
      next
    }

    specs <- lapply(grp, `[[`, "quail_spec")
    compiled <- quail_compile_fused_sql(specs)
    ref_max_exchange <- specs[[1L]]$max_exchange_chars %||% 8000L
    ref_max_transcript <- specs[[1L]]$max_transcript_chars %||% 32000L
    sub_bundle <- scanner_subset_bundle(x, union_ids)

    tightest_budget <- scans_budget(
      max_trajectories = min(vapply(
        grp,
        function(s) s$quail_budget$max_trajectories,
        integer(1)
      )),
      max_rows = min(vapply(
        grp,
        function(s) s$quail_budget$max_rows,
        integer(1)
      )),
      max_input_tokens = min(vapply(
        grp,
        function(s) s$quail_budget$max_input_tokens,
        numeric(1)
      )),
      timeout = min(vapply(grp, function(s) s$quail_budget$timeout, numeric(1)))
    )

    exported <- quail_tables(
      sub_bundle,
      tables = compiled$tables,
      max_exchange_chars = ref_max_exchange,
      max_transcript_chars = ref_max_transcript
    )
    truncated_ids <- quail_truncated_trajectory_ids(exported)
    runnable_ids <- setdiff(union_ids, truncated_ids)
    trunc_reason <- if (length(truncated_ids) > 0L) {
      quail_truncation_reason(
        compiled$tables,
        ref_max_transcript,
        ref_max_exchange
      )
    } else {
      NULL
    }

    raw_res <- NULL
    if (length(runnable_ids) > 0L) {
      runnable_exported <- if (length(truncated_ids) > 0L) {
        quail_subset_exported_tables(exported, runnable_ids)
      } else {
        exported
      }
      n_traj <- length(runnable_ids)
      n_rows <- sum(vapply(runnable_exported, nrow, integer(1)))
      est_tokens <- quail_estimate_tokens(runnable_exported)
      within_budget <- tryCatch(
        {
          scans_budget_check(tightest_budget, n_traj, n_rows, est_tokens)
          TRUE
        },
        scans_error_budget = function(cnd) FALSE
      )
      if (!within_budget) {
        next
      }

      raw_res <- tryCatch(
        quail_execute(
          grp[[1L]]$quail_backend,
          runnable_exported,
          compiled$sql,
          budget = tightest_budget
        ),
        error = function(cnd) cnd
      )
      if (
        !inherits(raw_res, "error") &&
          is.data.frame(raw_res) &&
          nrow(raw_res) > 0L
      ) {
        if (!"trajectory_id" %in% names(raw_res)) {
          raw_res <- tryCatch(
            scans_abort(
              "Fused Quail result is missing {.field trajectory_id}.",
              class = "scans_error_quail_execution"
            ),
            error = function(cnd) cnd
          )
        } else {
          ret_ids <- as.character(raw_res$trajectory_id)
          if (any(is.na(ret_ids) | !(ret_ids %in% runnable_ids))) {
            raw_res <- tryCatch(
              scans_abort(
                "Fused Quail result returned a {.field trajectory_id} outside the runnable scope.",
                class = "scans_error_quail_execution"
              ),
              error = function(cnd) cnd
            )
          }
        }
      }
    }

    for (k in seq_along(grp)) {
      item <- grp[[k]]
      own_ids <- eligible_sets[[k]]
      if (!length(own_ids)) {
        out[[item$name]] <- scanner_batch_results()
        next
      }
      own_truncated <- intersect(own_ids, truncated_ids)
      own_runnable <- setdiff(own_ids, truncated_ids)
      own_unassessed <- if (length(own_truncated) > 0L) {
        stats::setNames(
          lapply(own_truncated, function(...) {
            scanner_unassessed("insufficient_evidence", trunc_reason)
          }),
          own_truncated
        )
      } else {
        list()
      }
      if (!length(own_runnable)) {
        out[[item$name]] <- scanner_batch_results(
          findings = scanner_findings(),
          unassessed = own_unassessed
        )
        next
      }
      if (inherits(raw_res, "error")) {
        out[[item$name]] <- raw_res
        next
      }
      col_name <- paste0("scan_", k, "_val")
      own_rows <- if (
        is.data.frame(raw_res) && "trajectory_id" %in% names(raw_res)
      ) {
        raw_res[raw_res$trajectory_id %in% own_runnable, , drop = FALSE]
      } else {
        raw_res
      }
      parsed <- tryCatch(
        quail_rows_to_batch_results(
          own_rows,
          item$quail_spec,
          ai_col = col_name
        ),
        error = function(cnd) cnd
      )
      if (inherits(parsed, "error") || !length(own_unassessed)) {
        out[[item$name]] <- parsed
      } else {
        out[[item$name]] <- scanner_batch_results(
          findings = parsed$findings,
          unassessed = own_unassessed,
          failures = parsed$failures
        )
      }
    }
  }
  out
}

quail_truncated_trajectory_ids <- function(exported) {
  ids <- character()
  for (tbl_name in intersect(c("transcripts", "exchanges"), names(exported))) {
    tbl <- exported[[tbl_name]]
    if (
      is.data.frame(tbl) && all(c("trajectory_id", "truncated") %in% names(tbl))
    ) {
      mask <- !is.na(tbl$truncated) & as.logical(tbl$truncated)
      if (any(mask)) {
        tids <- as.character(tbl$trajectory_id[mask])
        ids <- c(ids, tids[!is.na(tids) & nzchar(tids)])
      }
    }
  }
  unique(ids)
}

quail_subset_exported_tables <- function(exported, keep_ids) {
  lapply(names(exported), function(nm) {
    tbl <- exported[[nm]]
    if (!is.data.frame(tbl) || !"trajectory_id" %in% names(tbl)) {
      return(tbl)
    }
    keep <- if (identical(nm, "losses")) {
      is.na(tbl$trajectory_id) | tbl$trajectory_id %in% keep_ids
    } else {
      tbl$trajectory_id %in% keep_ids
    }
    tbl[keep, , drop = FALSE]
  }) |>
    stats::setNames(names(exported))
}

quail_truncation_reason <- function(
  tables,
  max_transcript_chars = 32000L,
  max_exchange_chars = 8000L
) {
  parts <- character()
  if ("transcripts" %in% tables) {
    parts <- c(parts, sprintf("transcript (%d chars)", max_transcript_chars))
  }
  if ("exchanges" %in% tables) {
    parts <- c(parts, sprintf("exchange (%d chars)", max_exchange_chars))
  }
  limit_label <- if (length(parts)) {
    paste(parts, collapse = " / ")
  } else {
    "character limit"
  }
  sprintf(
    "Rendered model input exceeded the %s limit and was truncated; raise `max_chars` or target `assistant_content`.",
    limit_label
  )
}
