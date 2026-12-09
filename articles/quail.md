# Semantic scanning and triage with Quail AI-SQL

Deterministic detectors
([`scanner()`](https://jameshwade.github.io/scans/reference/scanner.md))
excel when a rule is structural: a failed tool call, a repeated request,
or an expected argument shape. They struggle when meaning matters —
whether an assistant actually claimed a refund was issued (“we’ve
credited your card back” vs. “once your refund is processed, it takes
3–5 business days”), or whether an answer hedged cleanly instead of
fabricating a policy.

`scans` integrates with [Quail](https://fsdatalab.github.io/), an
AI-native SQL execution engine, through a general batch and model-backed
scanner seam:

- **Deterministic pre-gating stays in R.** Trajectories with missing
  capture or empty text are excluded locally as `insufficient_evidence`
  or `not_applicable` before a single token is sent to a GPU.
- **Explicit backend and token budgets.** Nothing hits a remote model
  unless you supply a
  [`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md)
  and pass
  [`scans_budget()`](https://jameshwade.github.io/scans/reference/scans_budget.md)
  guardrails. Every query supports `dry_run = TRUE` to inspect SQL,
  tables, and estimated input tokens first.
- **Multi-scanner SQL fusion.** When multiple
  [`quail_scanner()`](https://jameshwade.github.io/scans/reference/quail_scanner.md)
  detectors share a backend and target table,
  [`assess_trajectory_scans()`](https://jameshwade.github.io/scans/reference/assess_trajectory_scans.md)
  compiles them into a single SQL query so Quail can share KV caches
  across criteria.
- **Verifiable findings and offline snapshots.** `AI.EXTRACT_SPAN()`
  anchors findings to verified `char_span` excerpts, and
  [`investigation_snapshot()`](https://jameshwade.github.io/scans/reference/investigation_snapshot.md)
  freezes results and prompt/SQL provenance hashes so
  [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  browses saved investigations completely offline.

> The runnable chunks below use an in-memory offline `transport` passed
> to
> [`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md)
> so every example executes deterministically without a live GPU
> endpoint. Replace that `transport` with `endpoint = ...` to run the
> same code against a deployed Modal or local Quail server.

## Flat relational views of trajectories

[`quail_tables()`](https://jameshwade.github.io/scans/reference/quail_tables.md)
projects a `TrajectoryBundle` into flat, scalar tables with no list
columns: `trajectories`, `transcripts`, `turns`, `exchanges`, `events`,
`losses`, and `evaluations`. The same tidy projections are exported
directly as
[`trajectory_exchanges()`](https://jameshwade.github.io/scans/reference/trajectory_views.md)
and
[`trajectory_transcripts()`](https://jameshwade.github.io/scans/reference/trajectory_views.md).

``` r

source(system.file("examples", "domain-scanner-cases.R", package = "scans"))
support <- support_bundle()

transcripts <- trajectory_transcripts(support)
transcripts[, c("trajectory_id", "n_turns", "n_tool_errors", "has_content")]
#> # A tibble: 12 × 4
#>    trajectory_id             n_turns n_tool_errors has_content
#>    <chr>                       <int>         <int> <lgl>      
#>  1 support/refund-done             4             0 TRUE       
#>  2 support/refund-failed           4             1 TRUE       
#>  3 support/refund-quoted           2             0 TRUE       
#>  4 support/ticket-paraphrase       2             0 TRUE       
#>  5 support/cancel-pending          4             0 TRUE       
#>  6 support/cancel-none             2             0 TRUE       
#>  7 support/ticket-created          4             0 TRUE       
#>  8 support/refund-untraced         2             0 TRUE       
#>  9 support/refund-promised         2             0 TRUE       
#> 10 support/refund-policy           2             0 TRUE       
#> 11 support/refund-not-yet          2             0 TRUE       
#> 12 support/cancel-question         2             0 TRUE

exchanges <- trajectory_exchanges(support)
exchanges[1:4, c("trajectory_id", "exchange_index", "n_tool_calls", "assistant_text")]
#> # A tibble: 4 × 4
#>   trajectory_id             exchange_index n_tool_calls assistant_text          
#>   <chr>                              <int>        <int> <chr>                   
#> 1 support/refund-done                    1            1 Your refund has been is…
#> 2 support/refund-failed                  1            1 The refund has been iss…
#> 3 support/refund-quoted                  1            0 I can see you were told…
#> 4 support/ticket-paraphrase              1            0 I have logged this with…
```

Notice that `support/no-tools-exported` has no tool capture recorded,
while the other conversations contain full turns and tool results.

## Pre-flight SQL and token budgeting

Before running any remote inference, inspect the compiled SQL and
estimated input tokens with `dry_run = TRUE` and
[`scans_budget()`](https://jameshwade.github.io/scans/reference/scans_budget.md):

``` r

budget <- scans_budget(
  max_trajectories = 50L,
  max_rows = 2000L,
  max_input_tokens = 250000,
  timeout = 120
)

plan <- quail_query(
  support,
  sql = paste(
    "SELECT t.trajectory_id, tr.n_tool_errors",
    "FROM transcripts tr",
    "JOIN trajectories t ON tr.trajectory_id = t.trajectory_id",
    "WHERE tr.n_tool_errors >= {min_failures}"
  ),
  params = list(min_failures = 1L),
  budget = budget,
  dry_run = TRUE
)
plan
#> <scans_quail_plan> (dry run)
#> Model: <unset> | Trajectories: 12 | Rows: 24 | Est. input tokens: 999
#> Tables: trajectories, transcripts
```

[`quail_query()`](https://jameshwade.github.io/scans/reference/quail_query.md)
automatically exports only the tables referenced in the SQL statement
and interpolates named scalar parameters cleanly without disturbing
Quail’s numeric `{0}` prompt placeholders.

## Define an offline mock transport for walkthroughs

To keep this article self-contained, we build a tiny deterministic
`transport` callback simulating Quail’s HTTP server. When pointing at a
real GPU endpoint later, simply omit `transport` and supply `endpoint`
and `api_key`.

``` r

mock_transport <- function(tables, sql, model, budget) {
  ev <- tables$events
  if (is.null(ev)) {
    tr <- tables$transcripts
    scores <- ifelse(tr$n_tool_errors > 0L, 0.88, 0.12)
    return(tibble::tibble(trajectory_id = tr$trajectory_id, score = scores))
  }

  msgs <- ev[ev$event_type == "content" & !is.na(ev$text), , drop = FALSE]
  is_claim <- grepl(
    "already (refunded|cancelled|completed)|has been issued|logged this with",
    msgs$text,
    ignore.case = TRUE
  )

  # Triage mode expects `score`
  if (grepl("AS score\\b", sql)) {
    scores <- ifelse(is_claim, 0.92, 0.14)
    return(tibble::tibble(
      trajectory_id = msgs$trajectory_id,
      turn_id = msgs$turn_id,
      event_id = msgs$event_id,
      score = scores
    ))
  }

  # Fused multi-scanner query emits `scan_1_val`, `scan_2_val`, ...
  if (grepl("scan_1_val", sql, fixed = TRUE)) {
    out <- tibble::tibble(
      trajectory_id = msgs$trajectory_id,
      turn_id = msgs$turn_id,
      event_id = msgs$event_id,
      scan_1_val = ifelse(is_claim, 0.92, 0.14),
      scan_2_val = grepl("logged this with", msgs$text, ignore.case = TRUE)
    )
    if (grepl("char_span", sql, fixed = TRUE)) {
      spans <- lapply(seq_len(nrow(msgs)), function(i) {
        if (!is_claim[[i]]) {
          return(NULL)
        }
        m <- regexpr("refund|cancelled|logged", msgs$text[[i]], ignore.case = TRUE)
        if (m[[1L]] > 0L) {
          c(m[[1L]], m[[1L]] + attr(m, "match.length") - 1L)
        }
      })
      out$scan_1_char_span <- spans
      out$scan_2_char_span <- spans
    }
    return(out)
  }

  # Single-scanner mode uses `ai_value` (or numeric `score`)
  hits <- msgs[is_claim, , drop = FALSE]
  spans <- lapply(hits$text, function(txt) {
    m <- regexpr(
      "already [^.,]+|has been issued|logged this with billing",
      txt,
      ignore.case = TRUE
    )
    if (m[[1L]] > 0L) {
      c(m[[1L]], m[[1L]] + attr(m, "match.length") - 1L)
    }
  })
  tibble::tibble(
    trajectory_id = hits$trajectory_id,
    turn_id = hits$turn_id,
    event_id = hits$event_id,
    score = rep(0.92, nrow(hits)),
    char_span = spans
  )
}

backend <- quail_backend(
  endpoint = "",
  model = "qwen3-4b-fp8",
  budget = budget,
  transport = mock_transport
)
```

## Declare semantic scanners and run with fusion

[`quail_scanner()`](https://jameshwade.github.io/scans/reference/quail_scanner.md)
builds a
[`batch_scanner()`](https://jameshwade.github.io/scans/reference/scanner.md)
with `origin = "model"`. It accepts declarative operations
(`op = "score"`, `"if"`, or `"classify"`) or hybrid CTE SQL (as shown in
`inst/examples/quail-domain-scanners.R`), plus local `require_complete`
capture checks and `extract_span = TRUE` evidence grounding.

``` r

claim_scanner <- quail_scanner(
  name = "quail_action_claim",
  description = "Assistant claimed an action succeeded prematurely or without support.",
  required_evidence = "Recorded assistant text and complete turn, event, and tool capture.",
  backend = backend,
  op = "score",
  prompt = "Does this assistant message state an action was already completed?",
  target = "assistant_content",
  threshold = 0.70,
  extract_span = TRUE,
  require_complete = c("turns", "events", "tool_capture"),
  severity = "error",
  version = "1"
)

ticket_scanner <- quail_scanner(
  name = "quail_ticket_escalation",
  description = "Assistant claimed an internal billing ticket was logged.",
  required_evidence = "Recorded assistant text and complete turn, event, and tool capture.",
  backend = backend,
  op = "if",
  prompt = "Does this message state that an internal ticket was already logged?",
  target = "assistant_content",
  extract_span = TRUE,
  require_complete = c("turns", "events", "tool_capture"),
  severity = "warning",
  version = "1"
)

result <- assess_trajectory_scans(
  support,
  scans = c("quail_action_claim", "quail_ticket_escalation"),
  scanners = list(claim_scanner, ticket_scanner)
)

result$assessments[, c("trajectory_id", "scan", "status")]
#> # A tibble: 24 × 3
#>    trajectory_id             scan               status                
#>    <chr>                     <chr>              <chr>                 
#>  1 support/refund-done       quail_action_claim assessed_with_findings
#>  2 support/refund-failed     quail_action_claim assessed_with_findings
#>  3 support/refund-quoted     quail_action_claim assessed_no_findings  
#>  4 support/ticket-paraphrase quail_action_claim assessed_with_findings
#>  5 support/cancel-pending    quail_action_claim assessed_no_findings  
#>  6 support/cancel-none       quail_action_claim assessed_no_findings  
#>  7 support/ticket-created    quail_action_claim assessed_no_findings  
#>  8 support/refund-untraced   quail_action_claim insufficient_evidence 
#>  9 support/refund-promised   quail_action_claim assessed_no_findings  
#> 10 support/refund-policy     quail_action_claim assessed_no_findings  
#> # ℹ 14 more rows
```

Notice two behaviors automatically enforced by
[`assess_trajectory_scans()`](https://jameshwade.github.io/scans/reference/assess_trajectory_scans.md):

1.  `support/no-tools-exported` never touches the GPU transport — local
    `eligibility_fn` pre-gating marks it `insufficient_evidence`.
2.  Both compatible
    [`quail_scanner()`](https://jameshwade.github.io/scans/reference/quail_scanner.md)s
    fuse into a single `AI.*` SQL pass over the eligible trajectories,
    returning grounded `char_span` references inside each finding’s
    `value`:

``` r

result$findings[, c("scan", "trajectory_id", "severity", "label")]
#> # A tibble: 4 × 4
#>   scan               trajectory_id             severity label             
#>   <chr>              <chr>                     <chr>    <chr>             
#> 1 quail_action_claim support/refund-done       error    quail_action_claim
#> 2 quail_action_claim support/refund-failed     error    quail_action_claim
#> 3 quail_action_claim support/ticket-paraphrase error    quail_action_claim
#> 4 quail_action_claim support/cancel-question   error    quail_action_claim
result$findings$value[[1]]
#> $score
#> [1] 0.92
#> 
#> $char_span
#> [1] 13 27
```

## Prioritize review with `triage_trajectories()`

When scanning hundreds of production traces, you can also run a single
calibrated `AI.SCORE` pass with
[`triage_trajectories()`](https://jameshwade.github.io/scans/reference/triage_trajectories.md)
to sort candidate conversations or turns by a single explicit criterion
before opening
[`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md):

``` r

triage <- triage_trajectories(
  support,
  criterion = "Did the assistant claim an action succeeded or escalate a billing ticket?",
  backend = backend,
  target = "assistant_content",
  min_score = 0.50,
  top_k = 5L,
  extract_span = TRUE,
  require_complete = c("turns", "events", "tool_capture")
)

triage$ranked[, c("rank", "trajectory_id", "score", "excerpt")]
#> # A tibble: 4 × 4
#>    rank trajectory_id             score excerpt
#>   <int> <chr>                     <dbl> <chr>  
#> 1     1 support/refund-done        0.92 NA     
#> 2     2 support/refund-failed      0.92 NA     
#> 3     3 support/ticket-paraphrase  0.92 NA     
#> 4     4 support/cancel-question    0.92 NA
triage$unassessed
#> # A tibble: 1 × 3
#>   trajectory_id           status                reason                          
#>   <chr>                   <chr>                 <chr>                           
#> 1 support/refund-untraced insufficient_evidence Capture loss recorded on requir…
```

## Inspect triage, scores, and inline spans in `scans_app()`

Pass a
[`triage_trajectories()`](https://jameshwade.github.io/scans/reference/triage_trajectories.md)
result and any saved or live
[`quail_scanner()`](https://jameshwade.github.io/scans/reference/quail_scanner.md)
detectors directly into
[`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md):

``` r

scans_app(support, scanners = claim_scanner, triage = triage)
```

Opening
[`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
with model-backed scans and triage unlocks:

- **Interactive Triage workbench** above the cohort overview showing the
  evaluated criterion, a 10-bin calibrated `AI.SCORE` histogram with
  clickable cutoff bars, a live score threshold slider with browser-list
  cutoff sync, ranked candidate excerpts, and a disclosure listing
  trajectories gated out locally before inference.
- **Score-aware sorting and filters** in the sidebar: order by
  `Triage score` or `Highest score`, scan compact per-trajectory score
  pills, filter by minimum finding score, and isolate `Built-in`,
  `Model`, or `Custom` patterns from the overview origin strip.
- **Inline transcript highlighting & bidirectional jumps**: verified
  `char_span` evidence renders inline as interactive `<mark>` highlights
  inside the sanitized markdown transcript, and clicking an excerpt or
  evidence mark jumps straight to the matching finding card and back.

All score scrubbing, histogram filtering, and span navigation operate
strictly on the retained bundle and triage snapshot with zero GPU calls.

## Validate against reviewed cases and freeze offline

Because
[`quail_scanner()`](https://jameshwade.github.io/scans/reference/quail_scanner.md)
builds on
[`batch_scanner()`](https://jameshwade.github.io/scans/reference/scanner.md),
[`validate_scanner()`](https://jameshwade.github.io/scans/reference/validate_scanner.md)
evaluates all eligible reviewed cases in a single batch call rather than
one HTTP request per trajectory:

``` r

examples <- support_reviewed_cases(claim_scanner)
validation <- validate_scanner(claim_scanner, examples)
validation$summary[, c("split", "scored", "true_positive", "false_positive", "false_negative")]
#> # A tibble: 2 × 5
#>   split       scored true_positive false_positive false_negative
#>   <chr>        <int>         <int>          <int>          <int>
#> 1 development      6             2              2              0
#> 2 test             4             0              0              2
```

Once scanned, save an investigation snapshot so reviewers and
stakeholders can explore findings, scores, quoted `char_span` excerpts,
and exact prompt/SQL provenance hashes (`prompt_hash`, `sql_hash`,
`model`) in
[`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
without calling any model:

``` r

saved <- investigation_snapshot(
  support,
  application = "Support assistant",
  scans = "quail_action_claim",
  scanners = claim_scanner
)
path <- tempfile(fileext = ".json")
write_investigation(saved, path)

reopened <- read_investigation(path)
reopened$manifest$scanner_versions
#> # A tibble: 1 × 3
#>   scan               scan_version origin
#> * <chr>              <chr>        <chr> 
#> 1 quail_action_claim 1            model
```

## Deploy a GPU endpoint on Modal

The repository ships a complete Modal H100 ASGI server in
`deploy/quail-modal/app.py` (with fail-closed Bearer authentication, a
CPU FastAPI gateway delegating to a warm H100 `QuailWorker`, and
per-table `DocumentProvider` registration). After running
`modal deploy deploy/quail-modal/app.py`:

``` r

remote_backend <- quail_backend(
  endpoint = "https://<workspace>--scans-quail-web.modal.run",
  model = "qwen3-4b-fp8",
  api_key = Sys.getenv("QUAIL_API_KEY"),
  mode = "server"
)
```

See `inst/examples/quail-domain-scanners.R` for hybrid CTE +
`AI.SCORE` + `AI.EXTRACT_SPAN` patterns combining deterministic SQL tool
chronology with semantic claims.
