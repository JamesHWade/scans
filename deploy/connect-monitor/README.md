# Scheduled passive monitoring with `scans`

This directory contains a ready-to-schedule Quarto report (`monitor.qmd`) for
passive performance monitoring of deployed AI agent apps on Posit Connect (and
patterns for running the same entry points in GitHub Actions or cron).

## How it works

Each scheduled run calls `scans_monitor_connect()`, which:

1. Reads each configured application's rolling window from Posit Connect's
   content observability store (`read_connect_traces()` or `commons`).
2. Loads the previous run's `snapshot.json` (if present in `SCANS_MONITOR_DIR`)
   for automatic period-over-period drift detection.
3. Evaluates explicit, denominator-aware checks (`scans_monitor_thresholds()`)
   across finding rate, error-finding rate, tool failure rate, scanner
   assessment coverage, capture completeness, and pattern regressions — without
   collapsing metrics into an opaque health score.
4. Optionally runs one bounded, tool-grounded takeaway pass when
   `SCANS_CHAT_CLIENT` is configured (falling back cleanly to the deterministic
   report if the model provider is unavailable).
5. Writes per-app artifacts (`snapshot.json`, `report.html`, `summary.md`,
   `summary.json`) so any engineer can immediately open a flagged snapshot in
   `scans_app(read_investigation(".../snapshot.json"))`.
6. On Posit Connect, suppresses scheduled emails when all monitored apps are
   clean and `SCANS_MONITOR_ALERT_ONLY=true`, so teams only get alerted on
   warnings, alerts, or pattern regressions.

## Environment variables

- `SCANS_CONNECT_SOURCES`: `"Label=<guid>;Other label=<guid>"` (same format as
  `deploy/connect/`)
- `SCANS_MONITOR_DAYS`: rolling window in days (default `7`)
- `SCANS_MONITOR_DIR`: persistent directory for rolling `snapshot.json` drift
  state and artifacts (default `"monitor-output"`)
- `SCANS_MONITOR_APP_URL`: optional deployed `scans_app()` URL for deep links
- `SCANS_MONITOR_ALERT_ONLY`: `"true"` (default) to email only on
  `"warning"` / `"alert"`, or `"false"` for a routine digest
- `SCANS_CHAT_CLIENT`: optional `"provider/model"` string (for example
  `"openai/gpt-4.1"`) for optional evidence-grounded AI takeaways

## GitHub Actions / cron example

```r
res <- scans::scans_monitor_connect(
  c("Support assistant" = Sys.getenv("SUPPORT_APP_GUID")),
  days = 7,
  output_dir = "monitor-output"
)
cat(format(res), "\n")
if (identical(res$status, "alert")) {
  quit(status = 1L)
}
```

## Optional Quail AI-SQL scanners

To include model-backed semantic detectors in scheduled runs, deploy
`deploy/quail-modal/app.py`, provide `QUAIL_ENDPOINT` and `QUAIL_API_KEY`, and
pass `scanners = list(scans::quail_scanner(...))` to
`scans::scans_monitor_connect()`. Each scheduled `snapshot.json` retains the
exact model findings, `char_span` excerpts, and prompt/SQL provenance hashes so
engineers can inspect alerts offline in `scans_app()`.
