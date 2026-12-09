# Configure execution budgets for remote or model-backed scans

`scans_budget()` sets explicit safety bounds before sending trajectory
tables to a remote inference engine such as Quail. Queries that exceed
`max_trajectories`, `max_rows`, or `max_input_tokens` fail before any
network request is issued.

## Usage

``` r
scans_budget(
  max_trajectories = 10000L,
  max_rows = 100000L,
  max_input_tokens = 50000000L,
  timeout = 300
)
```

## Arguments

- max_trajectories:

  Maximum number of trajectories allowed in one call.

- max_rows:

  Maximum total rows across exported tables in one call.

- max_input_tokens:

  Maximum estimated input tokens (approximated as `ceiling(nchar / 4)`
  across character columns) allowed in one call.

- timeout:

  Maximum seconds to wait for a remote run to complete.

## Value

A `scans_budget` object.

## Examples

``` r
scans_budget(max_trajectories = 500L, max_input_tokens = 2000000L)
#> <scans_budget>: 500 trajectories, 100000 rows, 2,000,000 est. input tokens,
#> 300s timeout
```
