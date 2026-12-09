# Configure a Quail AI-SQL backend

`quail_backend()` configures an explicit connection to a remote
`quail-server` (for example running on a dedicated GPU host or Modal)
for
[`quail_query()`](https://jameshwade.github.io/scans/reference/quail_query.md),
[`quail_scanner()`](https://jameshwade.github.io/scans/reference/quail_scanner.md),
and
[`triage_trajectories()`](https://jameshwade.github.io/scans/reference/triage_trajectories.md).
Creating a backend never contacts the server or reads credentials until
a query runs.

## Usage

``` r
quail_backend(
  endpoint = Sys.getenv("QUAIL_ENDPOINT"),
  model = "qwen3-4b-fp8",
  api_key = Sys.getenv("QUAIL_API_KEY"),
  mode = c("server", "sync"),
  timeout = 300,
  poll_interval = 1,
  budget = scans_budget(),
  transport = NULL
)
```

## Arguments

- endpoint:

  Base HTTP(S) URL of a running `quail-server`, defaulting to
  `Sys.getenv("QUAIL_ENDPOINT")`.

- model:

  Model identifier served by Quail (for example `"qwen3-4b-fp8"` or
  `"qwen3-32b-fp8"`).

- api_key:

  Optional Bearer token sent in the `Authorization` header, defaulting
  to `Sys.getenv("QUAIL_API_KEY")`. Never written to saved
  investigations or printed.

- mode:

  Execution protocol: `"server"` (default) submits an asynchronous job
  via `POST /v1/runs` and polls `GET /v1/runs/{run_id}` so long queries
  survive client disconnects; `"sync"` posts directly to
  `POST /v1/query`.

- timeout:

  Maximum seconds to wait for a run before aborting. Defaults to `300`.

- poll_interval:

  Seconds between status polls in `"server"` mode. Defaults to `1`.

- budget:

  Default
  [`scans_budget()`](https://jameshwade.github.io/scans/reference/scans_budget.md)
  applied to queries using this backend.

- transport:

  Optional custom execution function
  `function(tables, sql, model, budget)` returning a data frame (or list
  with `rows` / `columns`), primarily for offline testing or custom
  runners.

## Value

A `scans_quail_backend` object.

## Examples

``` r
backend <- quail_backend(
  endpoint = "https://quail.example.com",
  model = "qwen3-4b-fp8",
  api_key = ""
)
backend
#> <scans_quail_backend> (qwen3-4b-fp8, mode: server)
#> Endpoint: https://quail.example.com | Transport: http | API key: <unset>
```
