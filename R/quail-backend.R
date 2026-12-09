#' Configure execution budgets for remote or model-backed scans
#'
#' `scans_budget()` sets explicit safety bounds before sending trajectory tables
#' to a remote inference engine such as Quail. Queries that exceed
#' `max_trajectories`, `max_rows`, or `max_input_tokens` fail before any
#' network request is issued.
#'
#' @param max_trajectories Maximum number of trajectories allowed in one call.
#' @param max_rows Maximum total rows across exported tables in one call.
#' @param max_input_tokens Maximum estimated input tokens (approximated as
#'   `ceiling(nchar / 4)` across character columns) allowed in one call.
#' @param timeout Maximum seconds to wait for a remote run to complete.
#'
#' @returns A `scans_budget` object.
#' @export
#' @examples
#' scans_budget(max_trajectories = 500L, max_input_tokens = 2000000L)
scans_budget <- function(
  max_trajectories = 10000L,
  max_rows = 100000L,
  max_input_tokens = 50000000L,
  timeout = 300
) {
  call <- rlang::caller_env()
  max_trajectories <- quail_check_pos_int(
    max_trajectories,
    "max_trajectories",
    call
  )
  max_rows <- quail_check_pos_int(max_rows, "max_rows", call)
  max_input_tokens <- quail_check_pos_num(
    max_input_tokens,
    "max_input_tokens",
    call
  )
  timeout <- quail_check_pos_num(timeout, "timeout", call)

  structure(
    list(
      max_trajectories = max_trajectories,
      max_rows = max_rows,
      max_input_tokens = max_input_tokens,
      timeout = timeout
    ),
    class = "scans_budget"
  )
}

#' @export
print.scans_budget <- function(x, ...) {
  cli::cli_text(
    "{.cls scans_budget}: {x$max_trajectories} trajectories, {x$max_rows} rows, {format(x$max_input_tokens, scientific = FALSE, big.mark = ',')} est. input tokens, {x$timeout}s timeout"
  )
  invisible(x)
}

scans_budget_check <- function(
  budget,
  n_trajectories,
  n_rows,
  estimated_input_tokens,
  call = rlang::caller_env()
) {
  if (!inherits(budget, "scans_budget")) {
    scans_abort(
      "{.arg budget} must be created with {.fn scans_budget}.",
      class = "scans_error_budget",
      call = call
    )
  }
  problems <- character()
  if (n_trajectories > budget$max_trajectories) {
    problems <- c(
      problems,
      x = "Selected {n_trajectories} trajectories (limit: {budget$max_trajectories})."
    )
  }
  if (n_rows > budget$max_rows) {
    problems <- c(
      problems,
      x = "Exported {n_rows} table rows (limit: {budget$max_rows})."
    )
  }
  if (estimated_input_tokens > budget$max_input_tokens) {
    problems <- c(
      problems,
      x = "Estimated {estimated_input_tokens} input tokens (limit: {budget$max_input_tokens})."
    )
  }
  if (length(problems)) {
    scans_abort(
      c(
        "Query exceeds the configured {.fn scans_budget}.",
        problems,
        i = "Narrow the bundle or increase limits in {.fn scans_budget}."
      ),
      class = "scans_error_budget",
      call = call
    )
  }
  invisible(TRUE)
}

#' Configure a Quail AI-SQL backend
#'
#' `quail_backend()` configures an explicit connection to a remote
#' `quail-server` (for example running on a dedicated GPU host or Modal) for
#' [quail_query()], [quail_scanner()], and [triage_trajectories()]. Creating a
#' backend never contacts the server or reads credentials until a query runs.
#'
#' @param endpoint Base HTTP(S) URL of a running `quail-server`, defaulting to
#'   `Sys.getenv("QUAIL_ENDPOINT")`.
#' @param model Model identifier served by Quail (for example `"qwen3-4b-fp8"`
#'   or `"qwen3-32b-fp8"`).
#' @param api_key Optional Bearer token sent in the `Authorization` header,
#'   defaulting to `Sys.getenv("QUAIL_API_KEY")`. Never written to saved
#'   investigations or printed.
#' @param mode Execution protocol: `"server"` (default) submits an asynchronous
#'   job via `POST /v1/runs` and polls `GET /v1/runs/{run_id}` so long queries
#'   survive client disconnects; `"sync"` posts directly to `POST /v1/query`.
#' @param timeout Maximum seconds to wait for a run before aborting. Defaults
#'   to `300`.
#' @param poll_interval Seconds between status polls in `"server"` mode.
#'   Defaults to `1`.
#' @param budget Default [scans_budget()] applied to queries using this
#'   backend.
#' @param transport Optional custom execution function
#'   `function(tables, sql, model, budget)` returning a data frame (or list with
#'   `rows` / `columns`), primarily for offline testing or custom runners.
#'
#' @returns A `scans_quail_backend` object.
#' @export
#' @examples
#' backend <- quail_backend(
#'   endpoint = "https://quail.example.com",
#'   model = "qwen3-4b-fp8",
#'   api_key = ""
#' )
#' backend
quail_backend <- function(
  endpoint = Sys.getenv("QUAIL_ENDPOINT"),
  model = "qwen3-4b-fp8",
  api_key = Sys.getenv("QUAIL_API_KEY"),
  mode = c("server", "sync"),
  timeout = 300,
  poll_interval = 1,
  budget = scans_budget(),
  transport = NULL
) {
  call <- rlang::caller_env()
  if (!rlang::is_string(endpoint) || is.na(endpoint)) {
    scans_abort(
      "{.arg endpoint} must be a single string.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  endpoint <- sub("/+$", "", trimws(endpoint))
  if (nzchar(endpoint)) {
    quail_check_endpoint(endpoint, call = call)
  }
  if (!rlang::is_string(model) || is.na(model) || !nzchar(trimws(model))) {
    scans_abort(
      "{.arg model} must be one non-empty string.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  if (!rlang::is_string(api_key) || is.na(api_key)) {
    scans_abort(
      "{.arg api_key} must be a single string.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  mode <- rlang::arg_match(mode, c("server", "sync"), error_call = call)
  timeout <- quail_check_pos_num(timeout, "timeout", call)
  poll_interval <- quail_check_pos_num(poll_interval, "poll_interval", call)
  if (!inherits(budget, "scans_budget")) {
    scans_abort(
      "{.arg budget} must be created with {.fn scans_budget}.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  if (!is.null(transport) && !is.function(transport)) {
    scans_abort(
      "{.arg transport} must be a function or {.code NULL}.",
      class = "scans_error_quail_config",
      call = call
    )
  }

  structure(
    list(
      endpoint = endpoint,
      model = trimws(model),
      api_key = api_key,
      mode = mode,
      timeout = timeout,
      poll_interval = poll_interval,
      budget = budget,
      transport = transport
    ),
    class = "scans_quail_backend"
  )
}

#' @export
print.scans_quail_backend <- function(x, ...) {
  endpoint_label <- if (nzchar(x$endpoint)) x$endpoint else "<unset>"
  key_label <- if (nzchar(x$api_key)) "<set>" else "<unset>"
  transport_label <- if (is.null(x$transport)) "http" else "custom"
  cli::cli_text("{.cls scans_quail_backend} ({x$model}, mode: {x$mode})")
  cli::cli_text(
    "Endpoint: {endpoint_label} | Transport: {transport_label} | API key: {key_label}"
  )
  invisible(x)
}

quail_check_backend <- function(
  x,
  arg = "backend",
  call = rlang::caller_env()
) {
  if (!inherits(x, "scans_quail_backend")) {
    scans_abort(
      "{.arg {arg}} must be created with {.fn quail_backend}.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  invisible(x)
}

quail_check_endpoint <- function(endpoint, call = rlang::caller_env()) {
  is_https <- grepl("^https://[^/[:space:]]+", endpoint, ignore.case = TRUE)
  is_loopback_http <- grepl(
    "^http://(localhost|127\\.0\\.0\\.1|\\[::1\\])(:[0-9]+)?(/|$)",
    endpoint,
    ignore.case = TRUE
  )
  if (!is_https && !is_loopback_http) {
    scans_abort(
      c(
        "Quail {.arg endpoint} must use {.code https://} (or {.code http://} for loopback hosts only).",
        i = "Pass an {.code https://} {.arg endpoint} to {.fn quail_backend} or set {.envvar QUAIL_ENDPOINT}."
      ),
      class = "scans_error_quail_config",
      call = call
    )
  }
  invisible(endpoint)
}

quail_execute <- function(
  backend,
  tables,
  sql,
  budget = backend$budget,
  call = rlang::caller_env()
) {
  quail_check_backend(backend, call = call)
  if (!is.null(backend$transport)) {
    res <- backend$transport(
      tables = tables,
      sql = sql,
      model = backend$model,
      budget = budget
    )
    return(quail_normalize_result(res, call = call))
  }

  rlang::check_installed(
    c("httr2", "jsonlite"),
    reason = "to execute Quail queries over HTTP."
  )
  quail_check_endpoint(backend$endpoint, call = call)

  timeout <- min(backend$timeout, budget$timeout)
  payload <- list(
    model = backend$model,
    sql = sql,
    tables = lapply(tables, quail_table_payload)
  )

  if (identical(backend$mode, "sync")) {
    req <- quail_build_request(
      paste0(backend$endpoint, "/v1/query"),
      backend$api_key,
      timeout
    )
    req <- httr2::req_body_json(req, payload, auto_unbox = TRUE, na = "null")
    body <- quail_perform_json(req, call = call)
    return(quail_normalize_result(body, call = call))
  }

  deadline <- proc.time()[["elapsed"]] + timeout
  submit_req <- quail_build_request(
    paste0(backend$endpoint, "/v1/runs"),
    backend$api_key,
    timeout
  )
  submit_req <- httr2::req_body_json(
    submit_req,
    payload,
    auto_unbox = TRUE,
    na = "null"
  )
  submitted <- quail_perform_json(submit_req, call = call)
  if (identical(submitted$status, "completed")) {
    return(quail_normalize_result(submitted, call = call))
  }
  run_id <- submitted$run_id
  if (!rlang::is_string(run_id) || !nzchar(run_id)) {
    scans_abort(
      "Quail server did not return a {.field run_id} from {.code POST /v1/runs}.",
      class = "scans_error_quail_transport",
      call = call
    )
  }

  repeat {
    remaining <- deadline - proc.time()[["elapsed"]]
    if (remaining <= 0) {
      scans_abort(
        "Timed out after {timeout}s waiting for Quail run {.val {run_id}}.",
        class = "scans_error_quail_timeout",
        call = call
      )
    }
    status_req <- quail_build_request(
      paste0(
        backend$endpoint,
        "/v1/runs/",
        utils::URLencode(run_id, reserved = TRUE)
      ),
      backend$api_key,
      max(remaining, 0.001)
    )
    state <- quail_perform_json(status_req, call = call)
    status <- state$status %||% ""
    if (identical(status, "completed")) {
      return(quail_normalize_result(state, call = call))
    }
    if (status %in% c("failed", "cancelled")) {
      err_msg <- paste(
        as.character(state$error %||% "Remote Quail run failed."),
        collapse = " "
      )
      scans_abort(
        c(
          "Quail run {.val {run_id}} ended with status {.val {status}}.",
          x = "{err_msg}"
        ),
        class = "scans_error_quail_execution",
        call = call
      )
    }
    remaining <- deadline - proc.time()[["elapsed"]]
    if (remaining <= 0) {
      scans_abort(
        "Timed out after {timeout}s waiting for Quail run {.val {run_id}}.",
        class = "scans_error_quail_timeout",
        call = call
      )
    }
    if (remaining <= backend$poll_interval) {
      Sys.sleep(remaining)
      scans_abort(
        "Timed out after {timeout}s waiting for Quail run {.val {run_id}}.",
        class = "scans_error_quail_timeout",
        call = call
      )
    }
    Sys.sleep(backend$poll_interval)
  }
}

quail_build_request <- function(url, api_key, timeout) {
  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, "scans (Quail AI-SQL client)")
  req <- httr2::req_timeout(req, timeout)
  if (nzchar(api_key)) {
    req <- httr2::req_headers_redacted(
      req,
      Authorization = paste("Bearer", api_key)
    )
  }
  req
}

quail_perform_json <- function(req, call = rlang::caller_env()) {
  resp <- tryCatch(
    httr2::req_perform(req),
    error = function(cnd) {
      scans_abort(
        "Quail HTTP request failed.",
        class = "scans_error_quail_transport",
        parent = cnd,
        call = call
      )
    }
  )
  tryCatch(
    httr2::resp_body_json(resp, simplifyVector = TRUE, simplifyMatrix = FALSE),
    error = function(cnd) {
      scans_abort(
        "Quail server returned invalid JSON.",
        class = "scans_error_quail_transport",
        parent = cnd,
        call = call
      )
    }
  )
}

quail_table_payload <- function(tbl) {
  if (nrow(tbl) == 0L) {
    return(stats::setNames(
      lapply(tbl, function(col) list()),
      names(tbl)
    ))
  }
  stats::setNames(lapply(tbl, I), names(tbl))
}

quail_normalize_result <- function(x, call = rlang::caller_env()) {
  if (is.data.frame(x)) {
    return(tibble::as_tibble(x))
  }
  if (!is.list(x)) {
    scans_abort(
      "Quail response must be a data frame or named list.",
      class = "scans_error_quail_transport",
      call = call
    )
  }
  payload <- x$result %||% x$data %||% x
  if (is.data.frame(payload)) {
    return(tibble::as_tibble(payload))
  }
  if (
    is.list(payload) && !is.null(payload$columns) && is.list(payload$columns)
  ) {
    return(quail_columns_to_tibble(payload$columns))
  }
  if (is.list(payload) && !is.null(payload$rows)) {
    return(quail_rows_to_tibble(payload$rows))
  }
  if (is.list(x$columns)) {
    return(quail_columns_to_tibble(x$columns))
  }
  if (!is.null(x$rows)) {
    return(quail_rows_to_tibble(x$rows))
  }
  scans_abort(
    "Quail response did not contain tabular {.field rows} or {.field columns}.",
    class = "scans_error_quail_transport",
    call = call
  )
}

quail_columns_to_tibble <- function(cols) {
  if (!length(cols)) {
    return(tibble::tibble())
  }
  cleaned <- lapply(cols, function(col) {
    if (is.null(col)) {
      return(logical())
    }
    if (is.matrix(col)) {
      return(lapply(seq_len(nrow(col)), function(i) unname(col[i, ])))
    }
    if (is.list(col)) {
      null_mask <- vapply(col, is.null, logical(1))
      if (all(null_mask)) {
        return(rep(NA_character_, length(col)))
      }
      non_null <- col[!null_mask]
      all_scalar <- all(vapply(
        non_null,
        function(el) is.atomic(el) && length(el) == 1L,
        logical(1)
      ))
      if (all_scalar) {
        col[null_mask] <- NA
        return(unlist(col, use.names = FALSE))
      }
      return(col)
    }
    col
  })
  tibble::as_tibble(cleaned)
}

quail_rows_to_tibble <- function(rows) {
  if (is.data.frame(rows)) {
    for (nm in names(rows)) {
      if (is.matrix(rows[[nm]])) {
        mat <- rows[[nm]]
        rows[[nm]] <- lapply(seq_len(nrow(mat)), function(i) unname(mat[i, ]))
      }
    }
    return(tibble::as_tibble(rows))
  }
  if (!is.list(rows) || !length(rows)) {
    return(tibble::tibble())
  }
  row_tibbles <- lapply(rows, function(r) {
    r <- lapply(r, function(v) {
      if (is.null(v)) {
        NA
      } else if (!is.atomic(v) || length(v) != 1L) {
        list(v)
      } else {
        v
      }
    })
    tibble::as_tibble(r)
  })
  trajectory_bind_rows(row_tibbles)
}

quail_check_pos_int <- function(x, arg, call) {
  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      is.na(x) ||
      !is.finite(x) ||
      x < 1 ||
      x != floor(x)
  ) {
    scans_abort(
      "{.arg {arg}} must be a positive whole number.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  as.integer(x)
}

quail_check_pos_num <- function(x, arg, call) {
  if (
    !is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) || x <= 0
  ) {
    scans_abort(
      "{.arg {arg}} must be a positive finite number.",
      class = "scans_error_quail_config",
      call = call
    )
  }
  as.numeric(x)
}
