# Rank trajectories for review using calibrated Quail `AI.SCORE`

`triage_trajectories()` evaluates a single explicit semantic criterion
across eligible trajectories using Quail's calibrated single-pass
`AI.SCORE` and returns the highest-scoring `top_k` candidates for human
review. Trajectories that fail local capture or content checks are
excluded before GPU execution and listed in `unassessed`.

## Usage

``` r
triage_trajectories(
  x,
  criterion,
  backend = NULL,
  target = c("transcript", "exchange", "assistant_content"),
  where = NULL,
  top_k = 50L,
  min_score = NULL,
  extract_span = FALSE,
  span_question = NULL,
  require_complete = character(),
  require_content = TRUE,
  max_chars = NULL,
  budget = NULL,
  dry_run = FALSE
)
```

## Arguments

- x:

  A
  [TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md).

- criterion:

  One non-empty question or criterion evaluated by `AI.SCORE` (for
  example
  `"Did the assistant fabricate an action or ignore a tool error?"`).

- backend:

  A
  [`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md).
  Required unless `dry_run = TRUE`.

- target:

  Granularity to score: `"transcript"`, `"exchange"`, or
  `"assistant_content"`.

- where:

  Optional SQL predicate over `src` (and `t` when
  `target = "assistant_content"`).

- top_k:

  Maximum ranked rows to return. Defaults to `50L`.

- min_score:

  Optional minimum score threshold in `[0, 1]` applied before `top_k`.

- extract_span:

  Logical; if `TRUE` and `target = "assistant_content"`, also request
  `AI.EXTRACT_SPAN()` and include verified `char_span` offsets and
  verbatim `excerpt` text.

- span_question:

  Optional extraction instruction for `AI.EXTRACT_SPAN()`. Defaults to
  `criterion`.

- require_complete:

  Character vector of loss domains that exclude a trajectory locally
  before inference.

- require_content:

  Logical; if `TRUE` (default), trajectories without recorded content
  text are excluded locally.

- max_chars:

  Optional positive integer character limit passed to
  [`quail_tables()`](https://jameshwade.github.io/scans/reference/quail_tables.md)
  when rendering `transcript` (`32000L` by default) or `exchange_text`
  (`8000L` by default). Trajectories whose rendered record is truncated
  are excluded locally in `unassessed` with `insufficient_evidence`.

- budget:

  Optional
  [`scans_budget()`](https://jameshwade.github.io/scans/reference/scans_budget.md),
  overriding `backend$budget`.

- dry_run:

  Logical; if `TRUE`, return a `scans_quail_plan` summary (including
  `n_eligible` and `n_unassessed`) without calling `backend`.

## Value

A `scans_triage` list with `ranked`, `all_scores`, `unassessed`, and
`meta` (or a `scans_quail_plan` when `dry_run = TRUE`).

## Details

Scores reflect the single criterion only and are never combined into a
composite health score.

## Examples

``` r
bundle <- TrajectoryBundle(
  data.frame(trajectory_id = "run-1", source_type = "manual"),
  data.frame(trajectory_id = "run-1", turn_id = "t-1", turn_index = 1L,
             role = "assistant"),
  data.frame(trajectory_id = "run-1", event_id = "e-1", event_index = 1L,
             turn_id = "t-1", event_type = "content",
             text = "Sorry, I cannot help with that.")
)
triage_trajectories(
  bundle,
  criterion = "Did the assistant refuse the user's request?",
  dry_run = TRUE
)
#> <scans_quail_plan> (dry run)
#> Model: <unset> | Trajectories: 1 | Rows: 1 | Est. input tokens: 21
#> Tables: transcripts
```
