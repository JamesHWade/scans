# Project canonical exchange and transcript views

These functions project a
[TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md)
into flat, scalar tibbles with no list columns so they can be filtered
with base R or dplyr, exported to Arrow/Parquet, or queried with AI-SQL
engines such as
[`quail_query()`](https://jameshwade.github.io/scans/reference/quail_query.md).

## Usage

``` r
trajectory_exchanges(x, max_chars = 8000L)

trajectory_transcripts(
  x,
  max_chars = 32000L,
  include_system = FALSE,
  include_tool_io = TRUE
)
```

## Arguments

- x:

  A
  [TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md).

- max_chars:

  Positive integer character limit applied to rendered `exchange_text`
  or `transcript`. Longer text is truncated and marked with
  `truncated = TRUE`.

- include_system:

  Logical; whether `trajectory_transcripts()` includes turns with
  `role == "system"`. Defaults to `FALSE`.

- include_tool_io:

  Logical; whether `trajectory_transcripts()` includes `tool_call` and
  `tool_result` events. Defaults to `TRUE`.

## Value

A flat
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with no list columns.

## Details

`trajectory_exchanges()` returns one row per conversation exchange using
the same boundary rule as `scans`'s internal route analysis
(`round_index` when recorded; otherwise user turns that carry no tool
result and are not marked `commons_internal`).

`trajectory_transcripts()` returns one row per trajectory in bundle
order with an XML-delimited rendering of its turns and optional tool
traffic.
