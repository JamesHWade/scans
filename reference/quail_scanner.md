# Define a model-backed batch scanner using Quail AI-SQL

`quail_scanner()` creates a `scans_quail_scanner` (inheriting from
[`batch_scanner()`](https://jameshwade.github.io/scans/reference/scanner.md))
that evaluates semantic conditions over retained trajectory records
using a
[`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md).

## Usage

``` r
quail_scanner(
  name,
  description,
  required_evidence,
  backend,
  op = c("if", "score", "classify"),
  prompt = NULL,
  target = c("transcript", "exchange", "assistant_content", "event"),
  where = NULL,
  threshold = 0.5,
  labels = NULL,
  flag_labels = NULL,
  extract_span = FALSE,
  span_question = NULL,
  sql = NULL,
  require_complete = character(),
  require_content = TRUE,
  eligibility_fn = NULL,
  label = NULL,
  explanation = NULL,
  version = "1",
  severity = "warning",
  settings = list(),
  max_chars = NULL,
  budget = NULL
)
```

## Arguments

- name:

  One scanner name: lower-case letters, digits, and underscores,
  starting with a letter, not matching a built-in name in
  [`scan_registry()`](https://jameshwade.github.io/scans/reference/scan_registry.md).

- description:

  One sentence describing what a finding means.

- required_evidence:

  One sentence naming the recorded evidence the scanner needs before it
  can assess a trajectory.

- backend:

  A
  [`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md).

- op:

  Quail operator when `sql` is `NULL`: `"if"` (`AI.IF`), `"score"`
  (`AI.SCORE`), or `"classify"` (`AI.CLASSIFY`).

- prompt:

  Prompt instruction evaluated against the target record when `sql` is
  `NULL`. Interpolated record text is wrapped in XML `<record>` tags.

- target:

  Granularity queried when `sql` is `NULL`: `"transcript"`,
  `"exchange"`, `"assistant_content"`, or `"event"`.

- where:

  Optional extra SQL predicate over `src` (and `t` when
  `target = "assistant_content"`), for example `"src.has_tool_error"`.

- threshold:

  Numeric score cutoff in `[0, 1]` used when `op = "score"`. Defaults to
  `0.5`.

- labels:

  Character vector of at least two class labels used when
  `op = "classify"`.

- flag_labels:

  Non-empty subset of `labels` that produces findings when
  `op = "classify"`.

- extract_span:

  Logical; if `TRUE` (for `"assistant_content"` or `"event"` targets),
  also run `AI.EXTRACT_SPAN()` and attach validated 1-based `char_span`
  offsets to each finding's `value`.

- span_question:

  Optional extraction instruction for `AI.EXTRACT_SPAN()`. Defaults to
  `description`.

- sql:

  Optional custom AI-SQL query string overriding generated SQL. Must
  return `trajectory_id` (plus optional `turn_id`, `event_id`, `score`,
  `class`, `span_start`, `span_end`, `label`, `explanation`).

- require_complete:

  Character vector of loss domains that mark a trajectory
  `insufficient_evidence` locally before inference (such as `"capture"`,
  `"turns"`, `"events"`, `"tool_capture"`, `"provenance"`).

- require_content:

  Logical; if `TRUE` (default), trajectories without recorded non-blank
  content text are marked `insufficient_evidence` locally.

- eligibility_fn:

  Optional additional per-trajectory gating function
  `function(trajectory, settings)` run after `require_complete` and
  `require_content`.

- label:

  Optional short finding label; defaults to `name`.

- explanation:

  Optional one-sentence finding explanation; defaults to `description`.

- version:

  Non-empty scanner version string.

- severity:

  `"warning"` or `"error"`.

- settings:

  Optional named list of serializable user settings merged with
  provenance metadata.

- max_chars:

  Optional positive integer character limit passed to
  [`quail_tables()`](https://jameshwade.github.io/scans/reference/quail_tables.md)
  when rendering `transcript` (`32000L` by default) or `exchange_text`
  (`8000L` by default). Trajectories whose rendered record is truncated
  are marked `insufficient_evidence` locally instead of being scored on
  a prefix.

- budget:

  Optional
  [`scans_budget()`](https://jameshwade.github.io/scans/reference/scans_budget.md),
  overriding `backend$budget`.

## Value

A `scans_quail_scanner` (inheriting from `scans_batch_scanner` and
`scans_scanner`).

## Details

Before contacting Quail, `quail_scanner()` runs deterministic local
gating in R (`require_complete`, `require_content`, and optional
`eligibility_fn`) so trajectories with capture losses or missing content
are marked `insufficient_evidence` locally and never sent to the model.
Only serializable provenance (`backend`, `model`, `op`, `target`,
`threshold`, `labels`, `prompt_hash`, `sql_hash`) is recorded in
`settings`; endpoints, API keys, and transport closures are never saved
in investigations.

When multiple compatible `quail_scanner()` objects (sharing the same
backend, `target`, `where`, and `extract_span = FALSE`) are passed
together to
[`assess_trajectory_scans()`](https://jameshwade.github.io/scans/reference/assess_trajectory_scans.md)
or
[`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md),
`scans` fuses them into a single AI-SQL query so shared transcripts are
prefilled once.

## Examples

``` r
if (rlang::is_installed("digest")) {
  backend <- quail_backend(
    endpoint = "https://quail.example.com",
    model = "qwen3-4b-fp8",
    api_key = ""
  )
  s <- quail_scanner(
    name = "support_frustrated_user",
    description = "The user expressed frustration or dissatisfaction.",
    required_evidence = "Recorded conversation transcript without capture loss.",
    backend = backend,
    op = "score",
    prompt = "Did the user express frustration, anger, or dissatisfaction?",
    threshold = 0.75,
    require_complete = c("turns", "events")
  )
  s
}
#> <scans_scanner> support_frustrated_user (version 1) [batch, model]
#> The user expressed frustration or dissatisfaction.
#> Requires: Recorded conversation transcript without capture loss.
```
