# Configure thresholds for passive trajectory monitoring

`scans_monitor_thresholds()` constructs explicit, denominator-aware
alert thresholds for
[`scans_monitor()`](https://jameshwade.github.io/scans/reference/scans_monitor.md)
and
[`scans_monitor_connect()`](https://jameshwade.github.io/scans/reference/scans_monitor_connect.md).
Each check evaluates a recorded rate or coverage value directly rather
than collapsing metrics into a composite health score. Checks with fewer
observations than `min_trajectories` or `min_tool_calls` report
`"insufficient_data"` instead of firing noisy alerts on low traffic.

## Usage

``` r
scans_monitor_thresholds(
  min_trajectories = 10L,
  min_tool_calls = 10L,
  finding_rate_warn = 0.1,
  finding_rate_alert = 0.25,
  error_finding_rate_warn = 0.05,
  error_finding_rate_alert = 0.15,
  tool_error_rate_warn = 0.05,
  tool_error_rate_alert = 0.15,
  coverage_rate_warn = 0.8,
  pattern_increase_warn = 0.05,
  pattern_increase_alert = 0.15,
  elapsed_p95_warn = NULL,
  elapsed_p95_alert = NULL
)
```

## Arguments

- min_trajectories:

  Minimum assessed trajectories required before rate and latency checks
  warn or alert. Defaults to `10L`.

- min_tool_calls:

  Minimum recorded tool calls required before tool error rate checks
  warn or alert. Defaults to `10L`.

- finding_rate_warn, finding_rate_alert:

  Warning and alert thresholds (0 to 1) for the share of assessed
  trajectories with at least one finding. Pass `NULL` to disable a
  threshold.

- error_finding_rate_warn, error_finding_rate_alert:

  Warning and alert thresholds (0 to 1) for the share of assessed
  trajectories with at least one error-severity finding.

- tool_error_rate_warn, tool_error_rate_alert:

  Warning and alert thresholds (0 to 1) for the share of recorded tool
  calls that failed.

- coverage_rate_warn:

  Minimum share (0 to 1) of trajectories that at least one selected scan
  could assess before warning about telemetry or coverage degradation.
  Defaults to `0.80`.

- pattern_increase_warn, pattern_increase_alert:

  Warning and alert thresholds (0 to 1) for period-over-period increases
  in any scan pattern's share of assessed trajectories when a `previous`
  snapshot is supplied.

- elapsed_p95_warn, elapsed_p95_alert:

  Optional p95 elapsed-time thresholds in seconds. Defaults to `NULL`
  (disabled), because elapsed time can include pauses between user
  turns.

## Value

A `scans_monitor_thresholds` list.

## See also

[`scans_monitor()`](https://jameshwade.github.io/scans/reference/scans_monitor.md),
[`scans_monitor_connect()`](https://jameshwade.github.io/scans/reference/scans_monitor_connect.md)

## Examples

``` r
scans_monitor_thresholds(finding_rate_warn = 0.15, finding_rate_alert = 0.30)
#> $min_trajectories
#> [1] 10
#> 
#> $min_tool_calls
#> [1] 10
#> 
#> $finding_rate_warn
#> [1] 0.15
#> 
#> $finding_rate_alert
#> [1] 0.3
#> 
#> $error_finding_rate_warn
#> [1] 0.05
#> 
#> $error_finding_rate_alert
#> [1] 0.15
#> 
#> $tool_error_rate_warn
#> [1] 0.05
#> 
#> $tool_error_rate_alert
#> [1] 0.15
#> 
#> $coverage_rate_warn
#> [1] 0.8
#> 
#> $pattern_increase_warn
#> [1] 0.05
#> 
#> $pattern_increase_alert
#> [1] 0.15
#> 
#> $elapsed_p95_warn
#> NULL
#> 
#> $elapsed_p95_alert
#> NULL
#> 
#> attr(,"class")
#> [1] "scans_monitor_thresholds"
```
