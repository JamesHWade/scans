# Execute a hybrid SQL and AI query with Quail

`quail_query()` projects the tables referenced by `sql` from a
[TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md),
checks
[`scans_budget()`](https://jameshwade.github.io/scans/reference/scans_budget.md),
and executes the AI-SQL query against a
[`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md).
Use `dry_run = TRUE` to inspect the compiled SQL, table row counts, and
estimated input tokens before contacting a GPU endpoint.

## Usage

``` r
quail_query(
  x,
  sql,
  backend = NULL,
  tables = NULL,
  params = list(),
  budget = NULL,
  include_json = FALSE,
  dry_run = FALSE
)
```

## Arguments

- x:

  A
  [TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md).

- sql:

  A SQL query string (which may use Quail functions such as `AI.IF`,
  `AI.SCORE`, `AI.CLASSIFY`, `AI.EXTRACT`, or `AI.EXTRACT_SPAN`).

- backend:

  A
  [`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md).
  Required unless `dry_run = TRUE`.

- tables:

  Optional character vector of table names from
  [`quail_tables()`](https://jameshwade.github.io/scans/reference/quail_tables.md)
  to upload. When `NULL` (default), referenced canonical tables are
  detected from `sql` (defaulting to `"transcripts"`).

- params:

  Optional named list of scalar atomic values interpolated into `{name}`
  placeholders in `sql`.

- budget:

  Optional
  [`scans_budget()`](https://jameshwade.github.io/scans/reference/scans_budget.md),
  overriding `backend$budget`.

- include_json:

  Logical; forwarded to
  [`quail_tables()`](https://jameshwade.github.io/scans/reference/quail_tables.md).

- dry_run:

  Logical; if `TRUE`, return a `scans_quail_plan` summary without
  calling `backend`.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
of query results (or a `scans_quail_plan` when `dry_run = TRUE`).

## Details

Named `{param}` placeholders in `sql` are interpolated safely from
`params` using typed SQL literals (numeric, logical, and
single-quote-escaped strings).

## Examples

``` r
bundle <- TrajectoryBundle(
  data.frame(trajectory_id = "run-1", source_type = "manual"),
  data.frame(trajectory_id = "run-1", turn_id = "t-1", turn_index = 1L,
             role = "assistant"),
  data.frame(trajectory_id = "run-1", event_id = "e-1", event_index = 1L,
             turn_id = "t-1", event_type = "content",
             text = "Your refund has been issued.")
)
plan <- quail_query(
  bundle,
  paste(
    "SELECT trajectory_id,",
    "AI.SCORE(PROMPT('Refund issued? {0}', transcript)) AS score",
    "FROM transcripts WHERE has_content"
  ),
  dry_run = TRUE
)
plan
#> <scans_quail_plan> (dry run)
#> Model: <unset> | Trajectories: 1 | Rows: 1 | Est. input tokens: 21
#> Tables: transcripts
```
