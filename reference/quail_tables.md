# Export flat relational tables for Quail AI-SQL

`quail_tables()` projects canonical tables and derived views from a
[TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md)
into flat, scalar tibbles with UTC ISO-8601 timestamps and no list
columns. By default list columns (`value`, `metadata`, `target`) are
omitted to minimize upload size and input tokenization; set
`include_json = TRUE` to retain them as JSON strings (`*_json`).

## Usage

``` r
quail_tables(
  x,
  tables = quail_table_names,
  include_json = FALSE,
  max_exchange_chars = 8000L,
  max_transcript_chars = 32000L
)
```

## Arguments

- x:

  A
  [TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md).

- tables:

  Character vector of table names to export: any subset of
  `c("trajectories", "turns", "events", "evaluations", "losses", "exchanges", "transcripts")`.

- include_json:

  Logical; if `TRUE`, serialize list columns to `*_json` strings using
  `jsonlite`. Defaults to `FALSE`.

- max_exchange_chars, max_transcript_chars:

  Character limits forwarded to
  [`trajectory_exchanges()`](https://jameshwade.github.io/scans/reference/trajectory_views.md)
  and
  [`trajectory_transcripts()`](https://jameshwade.github.io/scans/reference/trajectory_views.md).

## Value

A named list of flat
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
objects.

## Examples

``` r
bundle <- TrajectoryBundle(
  data.frame(trajectory_id = "run-1", source_type = "manual"),
  data.frame(trajectory_id = "run-1", turn_id = "t-1", turn_index = 1L,
             role = "assistant"),
  data.frame(trajectory_id = "run-1", event_id = "e-1", event_index = 1L,
             turn_id = "t-1", event_type = "content", text = "Hello")
)
tbls <- quail_tables(bundle, tables = c("trajectories", "transcripts"))
tbls$transcripts
#> # A tibble: 1 × 15
#>   trajectory_id source_type agent model status n_turns n_events n_tool_calls
#>   <chr>         <chr>       <chr> <chr> <chr>    <int>    <int>        <int>
#> 1 run-1         manual      NA    NA    NA           1        1            0
#> # ℹ 7 more variables: n_tool_errors <int>, n_losses <int>,
#> #   has_capture_loss <lgl>, has_content <lgl>, transcript <chr>,
#> #   char_count <int>, truncated <lgl>
```
