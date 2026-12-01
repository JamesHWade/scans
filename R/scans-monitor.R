#' Configure thresholds for passive trajectory monitoring
#'
#' `scans_monitor_thresholds()` constructs explicit, denominator-aware alert
#' thresholds for [scans_monitor()] and [scans_monitor_connect()]. Each check
#' evaluates a recorded rate or coverage value directly rather than collapsing
#' metrics into a composite health score. Checks with fewer observations than
#' `min_trajectories` or `min_tool_calls` report `"insufficient_data"` instead
#' of firing noisy alerts on low traffic.
#'
#' @param min_trajectories Minimum assessed trajectories required before rate
#'   and latency checks warn or alert. Defaults to `10L`.
#' @param min_tool_calls Minimum recorded tool calls required before tool error
#'   rate checks warn or alert. Defaults to `10L`.
#' @param finding_rate_warn,finding_rate_alert Warning and alert thresholds (0
#'   to 1) for the share of assessed trajectories with at least one finding.
#'   Pass `NULL` to disable a threshold.
#' @param error_finding_rate_warn,error_finding_rate_alert Warning and alert
#'   thresholds (0 to 1) for the share of assessed trajectories with at least
#'   one error-severity finding.
#' @param tool_error_rate_warn,tool_error_rate_alert Warning and alert
#'   thresholds (0 to 1) for the share of recorded tool calls that failed.
#' @param coverage_rate_warn Minimum share (0 to 1) of trajectories that at
#'   least one selected scan could assess before warning about telemetry or
#'   coverage degradation. Defaults to `0.80`.
#' @param pattern_increase_warn,pattern_increase_alert Warning and alert
#'   thresholds (0 to 1) for period-over-period increases in any scan pattern's
#'   share of assessed trajectories when a `previous` snapshot is supplied.
#' @param elapsed_p95_warn,elapsed_p95_alert Optional p95 elapsed-time
#'   thresholds in seconds. Defaults to `NULL` (disabled), because elapsed time
#'   can include pauses between user turns.
#'
#' @returns A `scans_monitor_thresholds` list.
#' @seealso [scans_monitor()], [scans_monitor_connect()]
#' @export
#' @examples
#' scans_monitor_thresholds(finding_rate_warn = 0.15, finding_rate_alert = 0.30)
scans_monitor_thresholds <- function(
  min_trajectories = 10L,
  min_tool_calls = 10L,
  finding_rate_warn = 0.10,
  finding_rate_alert = 0.25,
  error_finding_rate_warn = 0.05,
  error_finding_rate_alert = 0.15,
  tool_error_rate_warn = 0.05,
  tool_error_rate_alert = 0.15,
  coverage_rate_warn = 0.80,
  pattern_increase_warn = 0.05,
  pattern_increase_alert = 0.15,
  elapsed_p95_warn = NULL,
  elapsed_p95_alert = NULL
) {
  scans_tools_integer(min_trajectories, "min_trajectories", 1L)
  scans_tools_integer(min_tool_calls, "min_tool_calls", 1L)
  monitor_check_rate(finding_rate_warn, "finding_rate_warn")
  monitor_check_rate(finding_rate_alert, "finding_rate_alert")
  monitor_check_pair(
    finding_rate_warn,
    finding_rate_alert,
    "finding_rate_warn",
    "finding_rate_alert"
  )
  monitor_check_rate(error_finding_rate_warn, "error_finding_rate_warn")
  monitor_check_rate(error_finding_rate_alert, "error_finding_rate_alert")
  monitor_check_pair(
    error_finding_rate_warn,
    error_finding_rate_alert,
    "error_finding_rate_warn",
    "error_finding_rate_alert"
  )
  monitor_check_rate(tool_error_rate_warn, "tool_error_rate_warn")
  monitor_check_rate(tool_error_rate_alert, "tool_error_rate_alert")
  monitor_check_pair(
    tool_error_rate_warn,
    tool_error_rate_alert,
    "tool_error_rate_warn",
    "tool_error_rate_alert"
  )
  monitor_check_rate(coverage_rate_warn, "coverage_rate_warn")
  monitor_check_rate(pattern_increase_warn, "pattern_increase_warn")
  monitor_check_rate(pattern_increase_alert, "pattern_increase_alert")
  monitor_check_pair(
    pattern_increase_warn,
    pattern_increase_alert,
    "pattern_increase_warn",
    "pattern_increase_alert"
  )
  monitor_check_seconds(elapsed_p95_warn, "elapsed_p95_warn")
  monitor_check_seconds(elapsed_p95_alert, "elapsed_p95_alert")
  monitor_check_pair(
    elapsed_p95_warn,
    elapsed_p95_alert,
    "elapsed_p95_warn",
    "elapsed_p95_alert"
  )

  structure(
    list(
      min_trajectories = as.integer(min_trajectories),
      min_tool_calls = as.integer(min_tool_calls),
      finding_rate_warn = finding_rate_warn,
      finding_rate_alert = finding_rate_alert,
      error_finding_rate_warn = error_finding_rate_warn,
      error_finding_rate_alert = error_finding_rate_alert,
      tool_error_rate_warn = tool_error_rate_warn,
      tool_error_rate_alert = tool_error_rate_alert,
      coverage_rate_warn = coverage_rate_warn,
      pattern_increase_warn = pattern_increase_warn,
      pattern_increase_alert = pattern_increase_alert,
      elapsed_p95_warn = elapsed_p95_warn,
      elapsed_p95_alert = elapsed_p95_alert
    ),
    class = "scans_monitor_thresholds"
  )
}

#' Run a passive diagnostic check for scheduled jobs and CI
#'
#' `scans_monitor()` is the headless entry point for passive, scheduled
#' performance analysis of an AI agent application. It captures an immutable
#' [investigation_snapshot()], generates a deterministic
#' [investigation_report()], evaluates explicit denominator-aware alert
#' thresholds from [scans_monitor_thresholds()], optionally computes
#' period-over-period drift against a `previous` snapshot, and optionally
#' appends a bounded, evidence-grounded LLM takeaway briefing via `client`.
#'
#' Monitoring is deterministic first: if `client` is `NULL` (the default), no
#' model is contacted. If `client` is supplied and the provider fails, the
#' error is recorded in `takeaways_error` while the deterministic snapshot,
#' alerts, drift tables, and report artifacts still complete.
#'
#' When `output_dir` is supplied, `scans_monitor()` writes four artifacts ready
#' for Posit Connect scheduled reports, GitHub Actions, or cron jobs:
#' - `snapshot.json`: saved investigation that can be reopened in [scans_app()]
#'   or passed as `previous` on the next scheduled run for drift detection.
#' - `report.html`: standalone HTML investigation report (when `htmltools` is
#'   installed).
#' - `summary.md`: concise Markdown digest suitable for email or chat alerts.
#' - `summary.json`: machine-readable status, alerts, headline metrics, and
#'   period-over-period deltas (when `jsonlite` is installed).
#'
#' @param x A [TrajectoryBundle], a saved [investigation_snapshot()], a path to
#'   a saved investigation JSON file, or a zero-argument function returning one.
#' @param application Optional application name. Defaults to the snapshot's
#'   application name or `"Trajectories"`.
#' @param previous Optional baseline for period-over-period drift detection: a
#'   saved [investigation_snapshot()], a prior `scans_monitor()` result, or a
#'   file path to a prior `snapshot.json`. If a character path does not yet
#'   exist (for example on the first scheduled run), `previous` is treated as
#'   `NULL`.
#' @param thresholds Threshold configuration from [scans_monitor_thresholds()].
#' @param scanners Optional custom scanners: one [scanner()] or a list of them.
#'   Must be `NULL` when `x` is already a saved investigation.
#' @param client Optional ellmer client configuration (same forms accepted by
#'   [scans_chat()]: factory function, `"provider/model"` string, or `Chat`
#'   object) to generate an optional evidence-grounded takeaway briefing.
#'   Defaults to `NULL` (deterministic only).
#' @param prompt Optional prompt used when `client` is supplied. Defaults to
#'   `scans_chat_prompts()[["Top takeaways"]]`.
#' @param app_url Optional deployed [scans_app()] URL forwarded to
#'   [investigation_report()] for deep links into individual trajectories and
#'   events.
#' @param include_users,include_errors Forwarded to [investigation_report()].
#'   Both default to `FALSE`.
#' @param output_dir Optional directory path where `snapshot.json`,
#'   `report.html`, `summary.md`, and `summary.json` are written.
#'
#' @returns A `scans_monitor_result` S3 object containing `status` (`"ok"`,
#'   `"warning"`, `"alert"`, or `"insufficient_data"`), `application`,
#'   `checked_at`, `snapshot`, `report`, `alerts`, `changes`, `takeaways`,
#'   `takeaways_error`, and `files`.
#' @seealso [scans_monitor_connect()], [scans_monitor_thresholds()],
#'   [investigation_report()], [scans_chat()]
#' @export
#' @examples
#' bundle <- TrajectoryBundle(
#'   data.frame(
#'     trajectory_id = "run-1",
#'     source_type = "manual",
#'     status = "completed"
#'   ),
#'   data.frame(),
#'   data.frame()
#' )
#' res <- scans_monitor(bundle, application = "Demo agent")
#' res
scans_monitor <- function(
  x,
  application = NULL,
  previous = NULL,
  thresholds = scans_monitor_thresholds(),
  scanners = NULL,
  client = NULL,
  prompt = NULL,
  app_url = NULL,
  include_users = FALSE,
  include_errors = FALSE,
  output_dir = NULL
) {
  if (!inherits(thresholds, "scans_monitor_thresholds")) {
    scans_abort(
      "{.arg thresholds} must be created by {.fn scans_monitor_thresholds}.",
      class = "scans_error_monitor_input"
    )
  }
  rlang::check_bool(include_users)
  rlang::check_bool(include_errors)
  if (
    !is.null(prompt) && (!rlang::is_string(prompt) || !nzchar(trimws(prompt)))
  ) {
    scans_abort(
      "{.arg prompt} must be a non-empty string or {.code NULL}.",
      class = "scans_error_monitor_input"
    )
  }
  if (
    !is.null(output_dir) &&
      (!rlang::is_string(output_dir) || !nzchar(trimws(output_dir)))
  ) {
    scans_abort(
      "{.arg output_dir} must be a single non-empty directory path or {.code NULL}.",
      class = "scans_error_monitor_input"
    )
  }

  loaded <- monitor_load_input(
    x,
    application = application,
    scanners = scanners
  )
  snapshot <- loaded$snapshot
  app_name <- snapshot$manifest$application
  report <- investigation_report(
    snapshot,
    app_url = app_url,
    include_users = include_users,
    include_errors = include_errors,
    verify = FALSE
  )

  prev_snapshot <- monitor_resolve_previous(previous)
  prev_report <- if (!is.null(prev_snapshot)) {
    investigation_report(
      prev_snapshot,
      include_users = include_users,
      include_errors = include_errors,
      verify = FALSE
    )
  }

  changes <- if (!is.null(prev_report)) {
    monitor_compute_changes(report, prev_report)
  }

  alerts <- monitor_evaluate_alerts(report, changes, thresholds)
  status <- monitor_overall_status(alerts, report$headline, thresholds)

  takeaways <- NULL
  takeaways_error <- NULL
  if (!is.null(client)) {
    briefing <- monitor_generate_takeaways(
      snapshot = snapshot,
      client = client,
      prompt = prompt %||% scans_chat_prompts()[["Top takeaways"]],
      app_url = app_url
    )
    takeaways <- briefing$text
    takeaways_error <- briefing$error
  }

  result <- structure(
    list(
      status = status,
      application = app_name,
      checked_at = as.POSIXct(Sys.time(), tz = "UTC"),
      snapshot = snapshot,
      report = report,
      alerts = alerts,
      changes = changes,
      thresholds = thresholds,
      takeaways = takeaways,
      takeaways_error = takeaways_error,
      files = list()
    ),
    class = "scans_monitor_result"
  )

  if (!is.null(output_dir)) {
    result$files <- monitor_write_outputs(result, output_dir)
  }
  result
}

#' Monitor Posit Connect applications on a schedule
#'
#' `scans_monitor_connect()` reads recent completed conversations from Posit
#' Connect's content observability store for one or more deployed applications
#' and runs [scans_monitor()] on each. When `previous_dir` (defaulting to
#' `output_dir`) already holds a `<slug>/snapshot.json` from an earlier run,
#' that snapshot is automatically loaded as `previous` for period-over-period
#' drift detection before the new artifacts are written.
#'
#' Requires `CONNECT_SERVER`, `CONNECT_API_KEY`, and editor access to every
#' configured content item, matching [scans_app_connect()].
#'
#' @param x A named character vector or list of Posit Connect content GUIDs.
#' @param days Rolling window length in days when `from` and `to` are omitted.
#'   Defaults to `7`.
#' @param n Maximum recent conversations per application. Defaults to `100L`.
#' @param reader Trace reader: `"otel"` (default) or `"commons"`.
#' @param jobs Forwarded to [read_connect_traces()]. Defaults to `TRUE`.
#' @param from,to Optional explicit activity bounds forwarded to the reader.
#' @param previous_dir Optional directory containing prior per-application
#'   `<slug>/snapshot.json` files for drift detection. Defaults to `output_dir`.
#' @inheritParams scans_monitor
#'
#' @returns A `scans_monitor_batch` S3 object containing overall `status`,
#'   `checked_at`, a one-row-per-app `summary` tibble, and a named `results`
#'   list of `scans_monitor_result` objects.
#' @seealso [scans_monitor()], [scans_monitor_thresholds()],
#'   [scans_app_connect()]
#' @export
#' @examples
#' if (interactive()) {
#'   scans_monitor_connect(
#'     c("Support assistant" = "11111111-1111-4111-8111-111111111111"),
#'     days = 7,
#'     output_dir = "monitor-out"
#'   )
#' }
scans_monitor_connect <- function(
  x,
  days = 7,
  n = 100L,
  reader = c("otel", "commons"),
  jobs = TRUE,
  from = NULL,
  to = NULL,
  previous_dir = output_dir,
  thresholds = scans_monitor_thresholds(),
  scanners = NULL,
  client = NULL,
  prompt = NULL,
  app_url = NULL,
  include_users = FALSE,
  include_errors = FALSE,
  output_dir = NULL
) {
  default_from <- missing(from)
  default_to <- missing(to)
  rlang::check_number_whole(n, min = 1, allow_null = TRUE)
  rlang::check_bool(jobs)
  rlang::check_number_whole(days, min = 1)
  from <- otel_check_bound(from, "from", class = connect_window_class)
  to <- otel_check_bound(to, "to", class = connect_window_class)
  reader <- rlang::arg_match(reader)
  if (identical(reader, "commons")) {
    scans_app_connect_check_package()
  }

  loaders <- scans_app_connect_loaders(
    x,
    n = n,
    from = from,
    to = to,
    default_from = default_from,
    default_to = default_to,
    reader = reader,
    jobs = jobs,
    days = days
  )

  guids <- as.list(x)
  dir_names <- vapply(
    names(loaders),
    function(label) monitor_app_dir(label, guids[[label]]),
    character(1)
  )
  if (anyDuplicated(dir_names) > 0L) {
    scans_abort(
      "Monitored applications map to duplicate output directory names.",
      class = "scans_error_monitor_input"
    )
  }

  results <- Map(
    function(label, loader, dir_name) {
      prev_path <- if (scans_app_has_string(previous_dir)) {
        file.path(previous_dir, dir_name, "snapshot.json")
      }
      app_out <- if (scans_app_has_string(output_dir)) {
        file.path(output_dir, dir_name)
      }
      scans_monitor(
        x = loader,
        application = label,
        previous = prev_path,
        thresholds = thresholds,
        scanners = scanners,
        client = client,
        prompt = prompt,
        app_url = app_url,
        include_users = include_users,
        include_errors = include_errors,
        output_dir = app_out
      )
    },
    names(loaders),
    loaders,
    unname(dir_names)
  )
  names(results) <- names(loaders)

  summary_rows <- lapply(results, function(res) {
    hl <- res$report$headline
    tibble::tibble(
      application = res$application,
      status = res$status,
      n = hl$n,
      n_assessed = hl$n_assessed,
      n_with_findings = hl$n_findings,
      n_error_findings = hl$n_error,
      finding_rate = if (hl$n_assessed > 0L) {
        hl$n_findings / hl$n_assessed
      } else {
        NA_real_
      },
      tool_calls = hl$tool_calls,
      tool_failed = hl$tool_failed,
      n_alerts = sum(res$alerts$status == "alert"),
      n_warnings = sum(res$alerts$status == "warning")
    )
  })
  summary_tbl <- trajectory_bind_rows(summary_rows)
  statuses <- summary_tbl$status
  overall <- if ("alert" %in% statuses) {
    "alert"
  } else if ("warning" %in% statuses) {
    "warning"
  } else if ("insufficient_data" %in% statuses) {
    "insufficient_data"
  } else {
    "ok"
  }

  structure(
    list(
      status = overall,
      checked_at = as.POSIXct(Sys.time(), tz = "UTC"),
      summary = summary_tbl,
      results = results
    ),
    class = "scans_monitor_batch"
  )
}

#' @export
format.scans_monitor_result <- function(x, ...) {
  hl <- x$report$headline
  noun <- x$report$scope$noun %||% scans_app_noun()
  lines <- c(
    sprintf("# %s \u2014 %s", x$application, toupper(x$status)),
    "",
    sprintf(
      "- **Checked**: %s UTC",
      format(x$checked_at, "%Y-%m-%d %H:%M:%S", tz = "UTC")
    ),
    sprintf(
      "- **Snapshot**: `%s`",
      substr(x$snapshot$manifest$snapshot_id, 1L, 20L)
    ),
    sprintf(
      "- **Scope**: %d %s (%d assessed, %d not assessed)",
      hl$n,
      if (hl$n == 1L) noun$one else noun$many,
      hl$n_assessed,
      hl$n_not_assessed
    ),
    sprintf(
      "- **Findings**: %d of %d assessed (%s) with findings; %d with error findings",
      hl$n_findings,
      hl$n_assessed,
      monitor_fmt_pct(
        if (hl$n_assessed > 0L) hl$n_findings / hl$n_assessed else NA_real_
      ),
      hl$n_error
    ),
    sprintf(
      "- **Tool calls**: %d failed of %d (%s)",
      hl$tool_failed,
      hl$tool_calls,
      monitor_fmt_pct(
        if (hl$tool_calls > 0L) hl$tool_failed / hl$tool_calls else NA_real_
      )
    ),
    sprintf(
      "- **Elapsed**: median %s, p95 %s (timed for %d of %d)",
      scans_app_seconds(hl$median_elapsed),
      scans_app_seconds(hl$p95_elapsed),
      hl$n_timed,
      hl$n
    )
  )

  flagged <- x$alerts[
    x$alerts$status %in% c("alert", "warning"),
    ,
    drop = FALSE
  ]
  lines <- c(lines, "", "## Checks")
  if (nrow(flagged) == 0L) {
    lines <- c(
      lines,
      sprintf("No thresholds triggered (overall status: `%s`).", x$status)
    )
  } else {
    for (i in seq_len(nrow(flagged))) {
      row <- flagged[i, , drop = FALSE]
      lines <- c(
        lines,
        sprintf(
          "- **[%s] `%s`**: %s",
          toupper(row$status[[1L]]),
          row$check[[1L]],
          row$detail[[1L]]
        )
      )
    }
  }

  if (!is.null(x$changes)) {
    lines <- c(lines, "", "## Period-over-period drift")
    pat <- x$changes$patterns
    moved <- pat[
      pat$status %in% c("new", "increased", "resolved", "decreased"),
      ,
      drop = FALSE
    ]
    if (nrow(moved) == 0L) {
      lines <- c(
        lines,
        "No pattern prevalence changes compared with the previous snapshot."
      )
    } else {
      for (i in seq_len(min(nrow(moved), 10L))) {
        row <- moved[i, , drop = FALSE]
        lines <- c(
          lines,
          sprintf(
            "- **%s** (`%s`): %s (%d/%d assessed) vs %s (%d/%d assessed) previously",
            row$scan[[1L]],
            row$status[[1L]],
            monitor_fmt_pct(row$current_share[[1L]]),
            row$current_trajectories[[1L]],
            row$current_assessed[[1L]],
            monitor_fmt_pct(row$previous_share[[1L]]),
            row$previous_trajectories[[1L]],
            row$previous_assessed[[1L]]
          )
        )
      }
    }
  }

  if (nrow(x$report$patterns) > 0L) {
    lines <- c(lines, "", "## Top diagnostic patterns")
    top_p <- utils::head(x$report$patterns, 8L)
    for (i in seq_len(nrow(top_p))) {
      row <- top_p[i, , drop = FALSE]
      lines <- c(
        lines,
        sprintf(
          "- **%s** (%s): %d of %d assessed (%s), %d findings",
          row$label[[1L]],
          row$severity[[1L]],
          row$trajectories[[1L]],
          row$assessed[[1L]],
          monitor_fmt_pct(row$share[[1L]]),
          row$findings[[1L]]
        )
      )
    }
  }

  if (scans_app_has_string(x$takeaways)) {
    lines <- c(
      lines,
      "",
      "## AI takeaways (model interpretation over recorded evidence)",
      "",
      x$takeaways
    )
  } else if (scans_app_has_string(x$takeaways_error)) {
    lines <- c(
      lines,
      "",
      sprintf(
        "> AI takeaway summary unavailable: %s",
        x$takeaways_error
      )
    )
  }

  lines <- c(
    lines,
    "",
    "_Findings describe recorded execution behavior, not answer quality or root cause. No findings is not proof of success; unknown measurements are not zero._"
  )
  paste(lines, collapse = "\n")
}

#' @export
print.scans_monitor_result <- function(x, ...) {
  hl <- x$report$headline
  cli::cli_text(
    "{.cls scans_monitor_result} {x$application} [{toupper(x$status)}]"
  )
  cli::cli_text(
    "{hl$n} trajectories ({hl$n_assessed} assessed) \u00b7 {hl$n_findings} with findings ({hl$n_error} error) \u00b7 {hl$tool_failed}/{hl$tool_calls} failed tool calls"
  )
  n_alert <- sum(x$alerts$status == "alert")
  n_warn <- sum(x$alerts$status == "warning")
  cli::cli_text(
    "{n_alert} alert{?s} \u00b7 {n_warn} warning{?s}{if (!is.null(x$changes)) ' \u00b7 drift computed' else ''}{if (!is.null(x$takeaways)) ' \u00b7 AI takeaways included' else ''}"
  )
  invisible(x)
}

#' @export
format.scans_monitor_batch <- function(x, ...) {
  sections <- vapply(x$results, format, character(1))
  paste(
    c(
      sprintf("# Scheduled scans monitor \u2014 %s", toupper(x$status)),
      "",
      sprintf(
        "Monitored %d application%s at %s UTC.",
        length(x$results),
        if (length(x$results) == 1L) "" else "s",
        format(x$checked_at, "%Y-%m-%d %H:%M:%S", tz = "UTC")
      ),
      "",
      paste(sections, collapse = "\n\n---\n\n")
    ),
    collapse = "\n"
  )
}

#' @export
print.scans_monitor_batch <- function(x, ...) {
  cli::cli_text(
    "{.cls scans_monitor_batch} [{toupper(x$status)}] ({length(x$results)} application{?s})"
  )
  print(x$summary)
  invisible(x)
}

monitor_check_rate <- function(value, arg, call = rlang::caller_env()) {
  if (is.null(value)) {
    return(invisible(NULL))
  }
  if (
    !is.numeric(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !is.finite(value) ||
      value < 0 ||
      value > 1
  ) {
    scans_abort(
      "{.arg {arg}} must be a number between 0 and 1, or {.code NULL}.",
      class = "scans_error_monitor_input",
      call = call
    )
  }
  invisible(value)
}

monitor_check_seconds <- function(value, arg, call = rlang::caller_env()) {
  if (is.null(value)) {
    return(invisible(NULL))
  }
  if (
    !is.numeric(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !is.finite(value) ||
      value <= 0
  ) {
    scans_abort(
      "{.arg {arg}} must be a positive number of seconds, or {.code NULL}.",
      class = "scans_error_monitor_input",
      call = call
    )
  }
  invisible(value)
}

monitor_check_pair <- function(
  warn,
  alert,
  warn_arg,
  alert_arg,
  call = rlang::caller_env()
) {
  if (!is.null(warn) && !is.null(alert) && alert < warn) {
    scans_abort(
      "{.arg {alert_arg}} ({alert}) must be greater than or equal to {.arg {warn_arg}} ({warn}).",
      class = "scans_error_monitor_input",
      call = call
    )
  }
  invisible(NULL)
}

monitor_load_input <- function(
  x,
  application = NULL,
  scanners = NULL,
  call = rlang::caller_env()
) {
  read_info <- NULL
  if (is.function(x)) {
    scans_app_check_loader(x, "x", call)
    x <- x()
  }
  if (inherits(x, "scans_app_loaded_source")) {
    read_info <- x$read_info
    x <- x$bundle
  }
  if (rlang::is_string(x)) {
    x <- read_investigation(x)
  }
  if (inherits(x, "scans_investigation")) {
    if (!is.null(scanners)) {
      scans_abort(
        "{.arg scanners} cannot be supplied when {.arg x} is already a saved investigation.",
        class = "scans_error_monitor_input",
        call = call
      )
    }
    investigation_validate(x)
    return(list(snapshot = x))
  }
  if (!is_trajectory_bundle(x)) {
    scans_abort(
      "{.arg x} must be a {.cls TrajectoryBundle}, {.cls scans_investigation}, file path, or zero-argument loader.",
      class = "scans_error_monitor_input",
      call = call
    )
  }
  app_label <- if (scans_app_has_string(application)) {
    application
  } else {
    "Trajectories"
  }
  source_meta <- if (!is.null(read_info)) {
    list(read_info = read_info, loaded_at = as.POSIXct(Sys.time(), tz = "UTC"))
  } else {
    list()
  }
  snapshot <- investigation_snapshot(
    x,
    application = app_label,
    source = source_meta,
    scanners = scanners
  )
  list(snapshot = snapshot)
}

monitor_resolve_previous <- function(previous, call = rlang::caller_env()) {
  if (is.null(previous)) {
    return(NULL)
  }
  if (inherits(previous, "scans_monitor_result")) {
    return(previous$snapshot)
  }
  if (inherits(previous, "scans_investigation")) {
    investigation_validate(previous)
    return(previous)
  }
  if (rlang::is_string(previous)) {
    if (!file.exists(previous)) {
      return(NULL)
    }
    return(read_investigation(previous))
  }
  scans_abort(
    "{.arg previous} must be a {.cls scans_investigation}, {.cls scans_monitor_result}, file path, or {.code NULL}.",
    class = "scans_error_monitor_input",
    call = call
  )
}

monitor_compute_changes <- function(current, previous) {
  c_hl <- current$headline
  p_hl <- previous$headline

  rate <- function(num, den) if (den > 0L) num / den else NA_real_
  delta_row <- function(metric, cur, prev) {
    tibble::tibble(
      metric = metric,
      current = as.double(cur),
      previous = as.double(prev),
      delta = if (is.na(cur) || is.na(prev)) NA_real_ else as.double(cur - prev)
    )
  }

  headline <- trajectory_bind_rows(list(
    delta_row("trajectories", c_hl$n, p_hl$n),
    delta_row("assessed", c_hl$n_assessed, p_hl$n_assessed),
    delta_row(
      "finding_rate",
      rate(c_hl$n_findings, c_hl$n_assessed),
      rate(p_hl$n_findings, p_hl$n_assessed)
    ),
    delta_row(
      "error_finding_rate",
      rate(c_hl$n_error, c_hl$n_assessed),
      rate(p_hl$n_error, p_hl$n_assessed)
    ),
    delta_row(
      "tool_error_rate",
      rate(c_hl$tool_failed, c_hl$tool_calls),
      rate(p_hl$tool_failed, p_hl$tool_calls)
    ),
    delta_row(
      "coverage_rate",
      rate(c_hl$n_assessed, c_hl$n),
      rate(p_hl$n_assessed, p_hl$n)
    ),
    delta_row("median_elapsed", c_hl$median_elapsed, p_hl$median_elapsed),
    delta_row("p95_elapsed", c_hl$p95_elapsed, p_hl$p95_elapsed),
    delta_row("median_tokens", c_hl$median_tokens, p_hl$median_tokens)
  ))

  all_scans <- sort(unique(c(current$patterns$scan, previous$patterns$scan)))
  pattern_rows <- lapply(all_scans, function(scan) {
    ci <- match(scan, current$patterns$scan)
    pi <- match(scan, previous$patterns$scan)
    c_traj <- if (is.na(ci)) 0L else current$patterns$trajectories[[ci]]
    c_ass <- if (is.na(ci)) {
      monitor_scan_assessed(current, scan)
    } else {
      current$patterns$assessed[[ci]]
    }
    c_share <- if (c_ass > 0L) c_traj / c_ass else NA_real_
    p_traj <- if (is.na(pi)) 0L else previous$patterns$trajectories[[pi]]
    p_ass <- if (is.na(pi)) {
      monitor_scan_assessed(previous, scan)
    } else {
      previous$patterns$assessed[[pi]]
    }
    p_share <- if (p_ass > 0L) p_traj / p_ass else NA_real_
    delta <- if (is.na(c_share) || is.na(p_share)) {
      NA_real_
    } else {
      c_share - p_share
    }
    state <- if (is.na(c_share) || is.na(p_share)) {
      "unassessed"
    } else if (p_traj == 0L && c_traj > 0L) {
      "new"
    } else if (c_traj == 0L && p_traj > 0L) {
      "resolved"
    } else if (delta > 1e-9) {
      "increased"
    } else if (delta < -1e-9) {
      "decreased"
    } else {
      "unchanged"
    }
    tibble::tibble(
      scan = scan,
      severity = if (!is.na(ci)) {
        current$patterns$severity[[ci]]
      } else {
        previous$patterns$severity[[pi]]
      },
      current_trajectories = as.integer(c_traj),
      current_assessed = as.integer(c_ass),
      current_share = c_share,
      previous_trajectories = as.integer(p_traj),
      previous_assessed = as.integer(p_ass),
      previous_share = p_share,
      delta_share = delta,
      status = state
    )
  })
  patterns <- if (length(pattern_rows)) {
    out <- trajectory_bind_rows(pattern_rows)
    out[
      order(-ifelse(is.na(out$delta_share), -Inf, out$delta_share), out$scan),
      ,
      drop = FALSE
    ]
  } else {
    tibble::tibble(
      scan = character(),
      severity = character(),
      current_trajectories = integer(),
      current_assessed = integer(),
      current_share = double(),
      previous_trajectories = integer(),
      previous_assessed = integer(),
      previous_share = double(),
      delta_share = double(),
      status = character()
    )
  }

  all_tools <- sort(unique(c(current$tools$tool, previous$tools$tool)))
  tool_rows <- lapply(all_tools, function(tool) {
    ci <- match(tool, current$tools$tool)
    pi <- match(tool, previous$tools$tool)
    c_calls <- if (is.na(ci)) 0L else current$tools$calls[[ci]]
    c_fail <- if (is.na(ci)) 0L else current$tools$failed[[ci]]
    c_rate <- if (c_calls > 0L) c_fail / c_calls else NA_real_
    p_calls <- if (is.na(pi)) 0L else previous$tools$calls[[pi]]
    p_fail <- if (is.na(pi)) 0L else previous$tools$failed[[pi]]
    p_rate <- if (p_calls > 0L) p_fail / p_calls else NA_real_
    tibble::tibble(
      tool = tool,
      current_calls = as.integer(c_calls),
      current_failed = as.integer(c_fail),
      current_error_rate = c_rate,
      previous_calls = as.integer(p_calls),
      previous_failed = as.integer(p_fail),
      previous_error_rate = p_rate,
      delta_error_rate = if (is.na(c_rate) || is.na(p_rate)) {
        NA_real_
      } else {
        c_rate - p_rate
      }
    )
  })
  tools <- if (length(tool_rows)) {
    out <- trajectory_bind_rows(tool_rows)
    out[
      order(
        -ifelse(is.na(out$delta_error_rate), -Inf, out$delta_error_rate),
        out$tool
      ),
      ,
      drop = FALSE
    ]
  } else {
    tibble::tibble(
      tool = character(),
      current_calls = integer(),
      current_failed = integer(),
      current_error_rate = double(),
      previous_calls = integer(),
      previous_failed = integer(),
      previous_error_rate = double(),
      delta_error_rate = double()
    )
  }

  list(headline = headline, patterns = patterns, tools = tools)
}

monitor_scan_assessed <- function(report, scan) {
  cov <- report$coverage
  if (is.null(cov) || nrow(cov) == 0L) {
    return(0L)
  }
  rows <- cov[
    cov$scan == scan &
      cov$status %in% c("assessed_with_findings", "assessed_no_findings"),
    ,
    drop = FALSE
  ]
  if (nrow(rows) == 0L) {
    return(0L)
  }
  as.integer(sum(rows$trajectories))
}

monitor_evaluate_alerts <- function(report, changes, thresholds) {
  hl <- report$headline
  state <- new.env(parent = emptyenv())
  state$rows <- list()

  add_check <- function(check, status, value, threshold, denominator, detail) {
    state$rows[[length(state$rows) + 1L]] <- tibble::tibble(
      check = check,
      status = status,
      value = as.double(value),
      threshold = as.double(threshold),
      denominator = as.integer(denominator),
      detail = detail
    )
  }

  eval_upper <- function(
    check,
    num,
    den,
    min_den,
    warn,
    alert,
    label,
    is_rate = TRUE
  ) {
    if (is.null(warn) && is.null(alert)) {
      return(invisible(NULL))
    }
    if (den < min_den || is.na(num)) {
      add_check(
        check,
        "insufficient_data",
        NA_real_,
        warn %||% alert,
        den,
        sprintf("Only %d %s (minimum %d required).", den, label, min_den)
      )
      return(invisible(NULL))
    }
    val <- if (is_rate) num / den else num
    fmt_val <- if (is_rate) monitor_fmt_pct(val) else scans_app_seconds(val)
    if (!is.null(alert) && val >= alert) {
      fmt_thr <- if (is_rate) {
        monitor_fmt_pct(alert)
      } else {
        scans_app_seconds(alert)
      }
      add_check(
        check,
        "alert",
        val,
        alert,
        den,
        sprintf("%s (%s; alert threshold %s).", fmt_val, label, fmt_thr)
      )
    } else if (!is.null(warn) && val >= warn) {
      fmt_thr <- if (is_rate) monitor_fmt_pct(warn) else scans_app_seconds(warn)
      add_check(
        check,
        "warning",
        val,
        warn,
        den,
        sprintf("%s (%s; warning threshold %s).", fmt_val, label, fmt_thr)
      )
    } else {
      add_check(
        check,
        "ok",
        val,
        warn %||% alert,
        den,
        sprintf("%s (%s).", fmt_val, label)
      )
    }
  }

  eval_upper(
    "finding_rate",
    hl$n_findings,
    hl$n_assessed,
    thresholds$min_trajectories,
    thresholds$finding_rate_warn,
    thresholds$finding_rate_alert,
    sprintf("%d of %d assessed trajectories", hl$n_findings, hl$n_assessed)
  )
  eval_upper(
    "error_finding_rate",
    hl$n_error,
    hl$n_assessed,
    thresholds$min_trajectories,
    thresholds$error_finding_rate_warn,
    thresholds$error_finding_rate_alert,
    sprintf(
      "%d of %d assessed trajectories with error findings",
      hl$n_error,
      hl$n_assessed
    )
  )
  eval_upper(
    "tool_error_rate",
    hl$tool_failed,
    hl$tool_calls,
    thresholds$min_tool_calls,
    thresholds$tool_error_rate_warn,
    thresholds$tool_error_rate_alert,
    sprintf(
      "%d of %d recorded tool calls failed",
      hl$tool_failed,
      hl$tool_calls
    )
  )

  if (!is.null(thresholds$coverage_rate_warn)) {
    if (hl$n == 0L) {
      add_check(
        "coverage_rate",
        "insufficient_data",
        NA_real_,
        thresholds$coverage_rate_warn,
        0L,
        "No trajectories recorded in scope."
      )
    } else {
      cov_rate <- hl$n_assessed / hl$n
      status <- if (cov_rate < thresholds$coverage_rate_warn) {
        "warning"
      } else {
        "ok"
      }
      add_check(
        "coverage_rate",
        status,
        cov_rate,
        thresholds$coverage_rate_warn,
        hl$n,
        sprintf(
          "%s of trajectories assessed (%d of %d; warning below %s).",
          monitor_fmt_pct(cov_rate),
          hl$n_assessed,
          hl$n,
          monitor_fmt_pct(thresholds$coverage_rate_warn)
        )
      )
    }
  }

  read_info <- report$scope$source %||% list()
  if (isTRUE(read_info$truncated) || isTRUE(read_info$incomplete)) {
    reasons <- c(
      if (isTRUE(read_info$truncated)) "span ceiling truncated the read",
      if (isTRUE(read_info$incomplete)) "some trace pages failed to load"
    )
    add_check(
      "capture_completeness",
      "warning",
      1,
      0,
      hl$n,
      paste0("Trace read was partial: ", paste(reasons, collapse = "; "), ".")
    )
  }

  if (
    !is.null(thresholds$elapsed_p95_warn) ||
      !is.null(thresholds$elapsed_p95_alert)
  ) {
    eval_upper(
      "elapsed_p95",
      hl$p95_elapsed,
      hl$n_timed,
      thresholds$min_trajectories,
      thresholds$elapsed_p95_warn,
      thresholds$elapsed_p95_alert,
      sprintf("p95 elapsed across %d timed trajectories", hl$n_timed),
      is_rate = FALSE
    )
  }

  if (
    !is.null(changes) &&
      (!is.null(thresholds$pattern_increase_warn) ||
        !is.null(thresholds$pattern_increase_alert))
  ) {
    pat <- changes$patterns
    for (i in seq_len(nrow(pat))) {
      row <- pat[i, , drop = FALSE]
      delta <- row$delta_share[[1L]]
      if (
        is.na(delta) ||
          is.na(row$current_assessed[[1L]]) ||
          is.na(row$previous_assessed[[1L]]) ||
          row$current_assessed[[1L]] < thresholds$min_trajectories ||
          row$previous_assessed[[1L]] < thresholds$min_trajectories
      ) {
        next
      }
      if (
        !is.null(thresholds$pattern_increase_alert) &&
          delta >= thresholds$pattern_increase_alert
      ) {
        add_check(
          paste0("pattern_regression:", row$scan[[1L]]),
          "alert",
          delta,
          thresholds$pattern_increase_alert,
          row$current_assessed[[1L]],
          sprintf(
            "%s rose by +%s (%s vs %s previously).",
            row$scan[[1L]],
            monitor_fmt_pct(delta),
            monitor_fmt_pct(row$current_share[[1L]]),
            monitor_fmt_pct(row$previous_share[[1L]])
          )
        )
      } else if (
        !is.null(thresholds$pattern_increase_warn) &&
          delta >= thresholds$pattern_increase_warn
      ) {
        add_check(
          paste0("pattern_regression:", row$scan[[1L]]),
          "warning",
          delta,
          thresholds$pattern_increase_warn,
          row$current_assessed[[1L]],
          sprintf(
            "%s rose by +%s (%s vs %s previously).",
            row$scan[[1L]],
            monitor_fmt_pct(delta),
            monitor_fmt_pct(row$current_share[[1L]]),
            monitor_fmt_pct(row$previous_share[[1L]])
          )
        )
      }
    }
  }

  trajectory_bind_rows(state$rows)
}

monitor_overall_status <- function(alerts, headline, thresholds) {
  if ("alert" %in% alerts$status) {
    return("alert")
  }
  if ("warning" %in% alerts$status) {
    return("warning")
  }
  if (headline$n_assessed < thresholds$min_trajectories) {
    return("insufficient_data")
  }
  "ok"
}

monitor_generate_takeaways <- function(
  snapshot,
  client,
  prompt,
  app_url = NULL
) {
  tryCatch(
    {
      ellmer_check_installed(version = "0.5.0")
      rlang::check_installed(c("jsonlite", "digest"))
      factory <- scans_chat_resolve_client(client)
      chat <- scans_app_chat_client(factory)
      context <- scans_tools_context(snapshot)
      chat$set_system_prompt(paste(
        chat$get_system_prompt(),
        scans_chat_prompt(context, allow_update = FALSE, allow_explain = TRUE),
        sep = "\n\n"
      ))
      chat$set_tools(scans_tools_build(
        context,
        on_evidence = monitor_evidence_linker(snapshot, app_url)
      ))
      text <- chat$chat(prompt, echo = "none")
      list(text = as.character(text), error = NULL)
    },
    error = function(cnd) {
      list(text = NULL, error = conditionMessage(cnd))
    }
  )
}

monitor_evidence_linker <- function(snapshot, app_url) {
  if (!scans_app_has_string(app_url)) {
    return(NULL)
  }
  app_name <- snapshot$manifest$application
  if (!scans_app_has_string(app_name)) {
    app_name <- "Trajectories"
  }
  open_link <- scans_app_link(app_url, app_name, scope = NULL)
  function(refs) {
    lapply(refs, function(ref) {
      if (scans_app_has_string(ref$trajectory_id)) {
        url <- open_link(ref$trajectory_id)
        if (scans_app_has_string(ref$event_id)) {
          url <- paste0(
            url,
            "?event=",
            utils::URLencode(ref$event_id, reserved = TRUE, repeated = TRUE)
          )
        }
        ref$url <- url
      }
      ref
    })
  }
}

monitor_write_outputs <- function(result, output_dir) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  files <- list()

  snapshot_path <- file.path(output_dir, "snapshot.json")
  write_investigation(result$snapshot, snapshot_path, overwrite = TRUE)
  files$snapshot <- snapshot_path

  if (requireNamespace("htmltools", quietly = TRUE)) {
    report_path <- file.path(output_dir, "report.html")
    write_investigation_report(
      result$report,
      report_path,
      format = "html",
      overwrite = TRUE
    )
    files$report_html <- report_path
  }

  md_path <- file.path(output_dir, "summary.md")
  writeLines(format(result), md_path, useBytes = TRUE)
  files$summary_md <- md_path

  if (requireNamespace("jsonlite", quietly = TRUE)) {
    json_path <- file.path(output_dir, "summary.json")
    payload <- list(
      application = result$application,
      status = result$status,
      checked_at = format(result$checked_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      snapshot_id = result$snapshot$manifest$snapshot_id,
      revision_id = result$snapshot$manifest$revision_id,
      headline = as.list(result$report$headline),
      alerts = result$alerts,
      patterns = result$report$patterns[c(
        "scan",
        "severity",
        "trajectories",
        "assessed",
        "share",
        "findings"
      )],
      changes = if (!is.null(result$changes)) result$changes$headline,
      takeaways = result$takeaways,
      takeaways_error = result$takeaways_error
    )
    jsonlite::write_json(
      payload,
      json_path,
      auto_unbox = TRUE,
      pretty = TRUE,
      na = "null",
      null = "null"
    )
    files$summary_json <- json_path
  }

  files
}

monitor_slug <- function(label) {
  slug <- tolower(gsub("[^A-Za-z0-9]+", "-", trimws(label)))
  slug <- gsub("^-+|-+$", "", slug)
  if (!nzchar(slug)) "app" else slug
}

monitor_app_dir <- function(label, guid = NULL) {
  slug <- monitor_slug(label)
  key <- if (scans_app_has_string(guid)) {
    paste0(enc2utf8(label), "\n", tolower(trimws(guid)))
  } else {
    enc2utf8(label)
  }
  suffix <- if (requireNamespace("digest", quietly = TRUE)) {
    substr(digest::digest(key, algo = "sha256", serialize = FALSE), 1L, 8L)
  } else {
    paste(sprintf("%02x", as.integer(charToRaw(key))), collapse = "")
  }
  paste0(slug, "-", suffix)
}

monitor_fmt_pct <- function(x) {
  if (is.na(x)) "Unknown" else sprintf("%.1f%%", x * 100)
}
