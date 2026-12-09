quail_table_names <- c(
  "trajectories",
  "turns",
  "events",
  "evaluations",
  "losses",
  "exchanges",
  "transcripts"
)

#' Export flat relational tables for Quail AI-SQL
#'
#' `quail_tables()` projects canonical tables and derived views from a
#' [TrajectoryBundle] into flat, scalar tibbles with UTC ISO-8601 timestamps
#' and no list columns. By default list columns (`value`, `metadata`, `target`)
#' are omitted to minimize upload size and input tokenization; set
#' `include_json = TRUE` to retain them as JSON strings (`*_json`).
#'
#' @param x A [TrajectoryBundle].
#' @param tables Character vector of table names to export: any subset of
#'   `c("trajectories", "turns", "events", "evaluations", "losses", "exchanges",
#'   "transcripts")`.
#' @param include_json Logical; if `TRUE`, serialize list columns to `*_json`
#'   strings using `jsonlite`. Defaults to `FALSE`.
#' @param max_exchange_chars,max_transcript_chars Character limits forwarded to
#'   [trajectory_exchanges()] and [trajectory_transcripts()].
#'
#' @returns A named list of flat [tibble::tibble()] objects.
#' @export
#' @examples
#' bundle <- TrajectoryBundle(
#'   data.frame(trajectory_id = "run-1", source_type = "manual"),
#'   data.frame(trajectory_id = "run-1", turn_id = "t-1", turn_index = 1L,
#'              role = "assistant"),
#'   data.frame(trajectory_id = "run-1", event_id = "e-1", event_index = 1L,
#'              turn_id = "t-1", event_type = "content", text = "Hello")
#' )
#' tbls <- quail_tables(bundle, tables = c("trajectories", "transcripts"))
#' tbls$transcripts
quail_tables <- function(
  x,
  tables = quail_table_names,
  include_json = FALSE,
  max_exchange_chars = 8000L,
  max_transcript_chars = 32000L
) {
  check_trajectory_bundle(x)
  call <- rlang::caller_env()
  tables <- rlang::arg_match(
    tables,
    quail_table_names,
    multiple = TRUE,
    error_call = call
  )
  if (!rlang::is_bool(include_json)) {
    scans_abort(
      "{.arg include_json} must be {.code TRUE} or {.code FALSE}.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  if (include_json) {
    rlang::check_installed(
      "jsonlite",
      reason = "to serialize list columns with `include_json = TRUE`."
    )
  }

  out <- vector("list", length(tables))
  names(out) <- tables
  for (name in tables) {
    raw <- switch(
      name,
      trajectories = trajectory_info(x),
      turns = trajectory_turns(x),
      events = trajectory_events(x),
      evaluations = trajectory_evaluations(x),
      losses = trajectory_losses(x),
      exchanges = trajectory_exchanges(x, max_chars = max_exchange_chars),
      transcripts = trajectory_transcripts(x, max_chars = max_transcript_chars)
    )
    out[[name]] <- quail_flatten_table(raw, include_json = include_json)
  }
  out
}

quail_flatten_table <- function(tbl, include_json = FALSE) {
  cols <- list()
  for (nm in names(tbl)) {
    col <- tbl[[nm]]
    if (inherits(col, "POSIXct")) {
      formatted <- rep(NA_character_, length(col))
      known <- !is.na(col)
      if (any(known)) {
        formatted[known] <- format(
          col[known],
          "%Y-%m-%dT%H:%M:%OS3Z",
          tz = "UTC"
        )
      }
      cols[[nm]] <- formatted
    } else if (is.list(col)) {
      if (include_json) {
        cols[[paste0(nm, "_json")]] <- vapply(
          col,
          function(item) {
            if (is.null(item)) {
              return(NA_character_)
            }
            as.character(jsonlite::toJSON(
              item,
              auto_unbox = TRUE,
              null = "null"
            ))
          },
          character(1)
        )
      }
    } else if (is.factor(col)) {
      cols[[nm]] <- as.character(col)
    } else {
      cols[[nm]] <- col
    }
  }
  tibble::as_tibble(cols)
}

#' Execute a hybrid SQL and AI query with Quail
#'
#' `quail_query()` projects the tables referenced by `sql` from a
#' [TrajectoryBundle], checks [scans_budget()], and executes the AI-SQL query
#' against a [quail_backend()]. Use `dry_run = TRUE` to inspect the compiled
#' SQL, table row counts, and estimated input tokens before contacting a GPU
#' endpoint.
#'
#' Named `{param}` placeholders in `sql` are interpolated safely from `params`
#' using typed SQL literals (numeric, logical, and single-quote-escaped
#' strings).
#'
#' @param x A [TrajectoryBundle].
#' @param sql A SQL query string (which may use Quail functions such as `AI.IF`,
#'   `AI.SCORE`, `AI.CLASSIFY`, `AI.EXTRACT`, or `AI.EXTRACT_SPAN`).
#' @param backend A [quail_backend()]. Required unless `dry_run = TRUE`.
#' @param tables Optional character vector of table names from
#'   [quail_tables()] to upload. When `NULL` (default), referenced canonical
#'   tables are detected from `sql` (defaulting to `"transcripts"`).
#' @param params Optional named list of scalar atomic values interpolated into
#'   `{name}` placeholders in `sql`.
#' @param budget Optional [scans_budget()], overriding `backend$budget`.
#' @param include_json Logical; forwarded to [quail_tables()].
#' @param dry_run Logical; if `TRUE`, return a `scans_quail_plan` summary
#'   without calling `backend`.
#'
#' @returns A [tibble::tibble()] of query results (or a `scans_quail_plan` when
#'   `dry_run = TRUE`).
#' @export
#' @examples
#' bundle <- TrajectoryBundle(
#'   data.frame(trajectory_id = "run-1", source_type = "manual"),
#'   data.frame(trajectory_id = "run-1", turn_id = "t-1", turn_index = 1L,
#'              role = "assistant"),
#'   data.frame(trajectory_id = "run-1", event_id = "e-1", event_index = 1L,
#'              turn_id = "t-1", event_type = "content",
#'              text = "Your refund has been issued.")
#' )
#' plan <- quail_query(
#'   bundle,
#'   paste(
#'     "SELECT trajectory_id,",
#'     "AI.SCORE(PROMPT('Refund issued? {0}', transcript)) AS score",
#'     "FROM transcripts WHERE has_content"
#'   ),
#'   dry_run = TRUE
#' )
#' plan
quail_query <- function(
  x,
  sql,
  backend = NULL,
  tables = NULL,
  params = list(),
  budget = NULL,
  include_json = FALSE,
  dry_run = FALSE
) {
  check_trajectory_bundle(x)
  call <- rlang::caller_env()
  if (!rlang::is_string(sql) || is.na(sql) || !nzchar(trimws(sql))) {
    scans_abort(
      "{.arg sql} must be one non-empty SQL string.",
      class = "scans_error_quail_sql",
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

  compiled_sql <- quail_sql_interpolate(sql, params, call = call)
  if (is.null(tables)) {
    tables <- quail_sql_referenced_tables(compiled_sql)
  }
  exported <- quail_tables(x, tables = tables, include_json = include_json)
  n_traj <- nrow(trajectory_info(x))
  n_rows <- sum(vapply(exported, nrow, integer(1)))
  est_tokens <- quail_estimate_tokens(exported)
  scans_budget_check(active_budget, n_traj, n_rows, est_tokens, call = call)

  if (dry_run) {
    return(structure(
      list(
        sql = compiled_sql,
        tables = names(exported),
        table_rows = vapply(exported, nrow, integer(1)),
        n_trajectories = n_traj,
        n_rows = n_rows,
        estimated_input_tokens = est_tokens,
        model = if (!is.null(backend)) backend$model else NA_character_,
        budget = active_budget
      ),
      class = "scans_quail_plan"
    ))
  }

  res <- quail_execute(
    backend,
    exported,
    compiled_sql,
    budget = active_budget,
    call = call
  )
  sql_hash <- if (rlang::is_installed("digest")) {
    digest::digest(compiled_sql, algo = "sha256")
  } else {
    NA_character_
  }
  attr(res, "quail_meta") <- list(
    model = backend$model,
    sql_hash = sql_hash,
    estimated_input_tokens = est_tokens
  )
  res
}

#' @export
print.scans_quail_plan <- function(x, ...) {
  model_label <- if (
    rlang::is_string(x$model) && !is.na(x$model) && nzchar(x$model)
  ) {
    x$model
  } else {
    "<unset>"
  }
  cli::cli_text("{.cls scans_quail_plan} (dry run)")
  cli::cli_text(
    "Model: {model_label} | Trajectories: {x$n_trajectories} | Rows: {x$n_rows} | Est. input tokens: {format(x$estimated_input_tokens, scientific = FALSE, big.mark = ',')}"
  )
  cli::cli_text("Tables: {paste(x$tables, collapse = ', ')}")
  invisible(x)
}

quail_sql_interpolate <- function(sql, params, call = rlang::caller_env()) {
  if (length(params) > 0L && !trajectory_is_named_list(params)) {
    scans_abort(
      "{.arg params} must be a named list of scalar atomic values.",
      class = "scans_error_quail_sql",
      call = call
    )
  }
  matches <- gregexpr("\\{[a-zA-Z][a-zA-Z0-9_]*\\}", sql, perl = TRUE)
  starts <- matches[[1L]]
  if (length(starts) == 1L && starts[[1L]] == -1L) {
    return(sql)
  }
  lengths <- attr(starts, "match.length")
  tokens <- vapply(
    seq_along(starts),
    function(i) {
      substr(sql, starts[[i]] + 1L, starts[[i]] + lengths[[i]] - 2L)
    },
    character(1)
  )
  param_names <- names(params) %||% character()
  missing_params <- setdiff(unique(tokens), param_names)
  if (length(missing_params) > 0L) {
    scans_abort(
      "Missing SQL parameter{?s} for placeholder{?s}: {.field {missing_params}}.",
      class = "scans_error_quail_sql",
      call = call
    )
  }
  used_names <- unique(tokens)
  literals <- stats::setNames(
    vapply(
      used_names,
      function(nm) quail_sql_literal(params[[nm]], nm, call = call),
      character(1)
    ),
    used_names
  )
  parts <- character(length(starts) * 2L + 1L)
  cursor <- 1L
  pos <- 1L
  n_chars <- nchar(sql)
  for (i in seq_along(starts)) {
    s <- starts[[i]]
    e <- s + lengths[[i]] - 1L
    parts[[pos]] <- if (s > cursor) substr(sql, cursor, s - 1L) else ""
    parts[[pos + 1L]] <- literals[[tokens[[i]]]]
    pos <- pos + 2L
    cursor <- e + 1L
  }
  parts[[pos]] <- if (cursor <= n_chars) substr(sql, cursor, n_chars) else ""
  paste0(parts, collapse = "")
}

quail_sql_literal <- function(value, name, call = rlang::caller_env()) {
  if (!is.atomic(value) || length(value) != 1L || is.na(value)) {
    scans_abort(
      "SQL parameter {.field {name}} must be a non-missing scalar value.",
      class = "scans_error_quail_sql",
      call = call
    )
  }
  if (is.logical(value)) {
    return(if (isTRUE(value)) "TRUE" else "FALSE")
  }
  if (is.numeric(value)) {
    if (!is.finite(value)) {
      scans_abort(
        "SQL parameter {.field {name}} must be finite.",
        class = "scans_error_quail_sql",
        call = call
      )
    }
    return(format(value, scientific = FALSE, trim = TRUE))
  }
  escaped <- gsub("'", "''", as.character(value), fixed = TRUE)
  paste0("'", escaped, "'")
}

quail_sql_referenced_tables <- function(sql) {
  # Tokenize single-quoted literals and SQL comments together in one pass so
  # comment markers inside string literals cannot strip trailing FROM clauses.
  cleaned <- gsub(
    "'(?:[^']|'')*'|--[^\n]*|/\\*[\\s\\S]*?\\*/",
    " ",
    sql,
    perl = TRUE
  )
  found <- character()
  for (tbl in quail_table_names) {
    pat <- paste0("\\b", tbl, "\\b")
    if (grepl(pat, cleaned, ignore.case = TRUE, perl = TRUE)) {
      found <- c(found, tbl)
    }
  }
  if (!length(found)) {
    return("transcripts")
  }
  found
}

quail_estimate_tokens <- function(tables) {
  total_chars <- 0
  for (tbl in tables) {
    for (col in tbl) {
      if (is.character(col)) {
        total_chars <- total_chars + sum(nchar(col[!is.na(col)]), na.rm = TRUE)
      }
    }
  }
  ceiling(total_chars / 4)
}
