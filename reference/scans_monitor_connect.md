# Monitor Posit Connect applications on a schedule

`scans_monitor_connect()` reads recent completed conversations from
Posit Connect's content observability store for one or more deployed
applications and runs
[`scans_monitor()`](https://jameshwade.github.io/scans/reference/scans_monitor.md)
on each. When `previous_dir` (defaulting to `output_dir`) already holds
a `<slug>/snapshot.json` from an earlier run, that snapshot is
automatically loaded as `previous` for period-over-period drift
detection before the new artifacts are written.

## Usage

``` r
scans_monitor_connect(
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
)
```

## Arguments

- x:

  A named character vector or list of Posit Connect content GUIDs.

- days:

  Rolling window length in days when `from` and `to` are omitted.
  Defaults to `7`.

- n:

  Maximum recent conversations per application. Defaults to `100L`.

- reader:

  Trace reader: `"otel"` (default) or `"commons"`.

- jobs:

  Forwarded to
  [`read_connect_traces()`](https://jameshwade.github.io/scans/reference/read_connect_traces.md).
  Defaults to `TRUE`.

- from, to:

  Optional explicit activity bounds forwarded to the reader.

- previous_dir:

  Optional directory containing prior per-application
  `<slug>/snapshot.json` files for drift detection. Defaults to
  `output_dir`.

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

A `scans_monitor_batch` S3 object containing overall `status`,
`checked_at`, a one-row-per-app `summary` tibble, and a named `results`
list of `scans_monitor_result` objects.

## Details

Requires `CONNECT_SERVER`, `CONNECT_API_KEY`, and editor access to every
configured content item, matching
[`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md).

## See also

[`scans_monitor()`](https://jameshwade.github.io/scans/reference/scans_monitor.md),
[`scans_monitor_thresholds()`](https://jameshwade.github.io/scans/reference/scans_monitor_thresholds.md),
[`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)

## Examples

``` r
if (interactive()) {
  scans_monitor_connect(
    c("Support assistant" = "11111111-1111-4111-8111-111111111111"),
    days = 7,
    output_dir = "monitor-out"
  )
}
```
