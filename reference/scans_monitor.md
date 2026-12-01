# Run a passive diagnostic check for scheduled jobs and CI

`scans_monitor()` is the headless entry point for passive, scheduled
performance analysis of an AI agent application. It captures an
immutable
[`investigation_snapshot()`](https://jameshwade.github.io/scans/reference/investigation_snapshot.md),
generates a deterministic
[`investigation_report()`](https://jameshwade.github.io/scans/reference/investigation_report.md),
evaluates explicit denominator-aware alert thresholds from
[`scans_monitor_thresholds()`](https://jameshwade.github.io/scans/reference/scans_monitor_thresholds.md),
optionally computes period-over-period drift against a `previous`
snapshot, and optionally appends a bounded, evidence-grounded LLM
takeaway briefing via `client`.

## Usage

``` r
scans_monitor(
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
)
```

## Arguments

- x:

  A
  [TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md),
  a saved
  [`investigation_snapshot()`](https://jameshwade.github.io/scans/reference/investigation_snapshot.md),
  a path to a saved investigation JSON file, or a zero-argument function
  returning one.

- application:

  Optional application name. Defaults to the snapshot's application name
  or `"Trajectories"`.

- previous:

  Optional baseline for period-over-period drift detection: a saved
  [`investigation_snapshot()`](https://jameshwade.github.io/scans/reference/investigation_snapshot.md),
  a prior `scans_monitor()` result, or a file path to a prior
  `snapshot.json`. If a character path does not yet exist (for example
  on the first scheduled run), `previous` is treated as `NULL`.

- thresholds:

  Threshold configuration from
  [`scans_monitor_thresholds()`](https://jameshwade.github.io/scans/reference/scans_monitor_thresholds.md).

- scanners:

  Optional custom scanners: one
  [`scanner()`](https://jameshwade.github.io/scans/reference/scanner.md)
  or a list of them. Must be `NULL` when `x` is already a saved
  investigation.

- client:

  Optional ellmer client configuration (same forms accepted by
  [`scans_chat()`](https://jameshwade.github.io/scans/reference/scans_chat.md):
  factory function, `"provider/model"` string, or `Chat` object) to
  generate an optional evidence-grounded takeaway briefing. Defaults to
  `NULL` (deterministic only).

- prompt:

  Optional prompt used when `client` is supplied. Defaults to
  `scans_chat_prompts()[["Top takeaways"]]`.

- app_url:

  Optional deployed
  [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  URL forwarded to
  [`investigation_report()`](https://jameshwade.github.io/scans/reference/investigation_report.md)
  for deep links into individual trajectories and events.

- include_users, include_errors:

  Forwarded to
  [`investigation_report()`](https://jameshwade.github.io/scans/reference/investigation_report.md).
  Both default to `FALSE`.

- output_dir:

  Optional directory path where `snapshot.json`, `report.html`,
  `summary.md`, and `summary.json` are written.

## Value

A `scans_monitor_result` S3 object containing `status` (`"ok"`,
`"warning"`, `"alert"`, or `"insufficient_data"`), `application`,
`checked_at`, `snapshot`, `report`, `alerts`, `changes`, `takeaways`,
`takeaways_error`, and `files`.

## Details

Monitoring is deterministic first: if `client` is `NULL` (the default),
no model is contacted. If `client` is supplied and the provider fails,
the error is recorded in `takeaways_error` while the deterministic
snapshot, alerts, drift tables, and report artifacts still complete.

When `output_dir` is supplied, `scans_monitor()` writes four artifacts
ready for Posit Connect scheduled reports, GitHub Actions, or cron jobs:

- `snapshot.json`: saved investigation that can be reopened in
  [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  or passed as `previous` on the next scheduled run for drift detection.

- `report.html`: standalone HTML investigation report (when `htmltools`
  is installed).

- `summary.md`: concise Markdown digest suitable for email or chat
  alerts.

- `summary.json`: machine-readable status, alerts, headline metrics, and
  period-over-period deltas (when `jsonlite` is installed).

## See also

[`scans_monitor_connect()`](https://jameshwade.github.io/scans/reference/scans_monitor_connect.md),
[`scans_monitor_thresholds()`](https://jameshwade.github.io/scans/reference/scans_monitor_thresholds.md),
[`investigation_report()`](https://jameshwade.github.io/scans/reference/investigation_report.md),
[`scans_chat()`](https://jameshwade.github.io/scans/reference/scans_chat.md)

## Examples

``` r
bundle <- TrajectoryBundle(
  data.frame(
    trajectory_id = "run-1",
    source_type = "manual",
    status = "completed"
  ),
  data.frame(),
  data.frame()
)
res <- scans_monitor(bundle, application = "Demo agent")
res
#> <scans_monitor_result> Demo agent [INSUFFICIENT_DATA]
#> 1 trajectories (1 assessed) · 0 with findings (0 error) · 0/0 failed tool calls
#> 0 alerts · 0 warnings
```
