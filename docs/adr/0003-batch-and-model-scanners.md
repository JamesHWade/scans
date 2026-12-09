# ADR 0003: Support batch and model-backed scanners as explicit extensions

## Status

Accepted on 2026-12-08 as part of the Quail AI-SQL integration.

## Context

`scans` began with deterministic, offline-by-default diagnostics: built-in
scanners (`scan_registry()`) and custom `scanner()` functions that inspect one
trajectory at a time (`fn(trajectory, settings)`). This preserves strict
per-trajectory error isolation and predictable offline execution.

Two requirements in `docs/design/application-diagnostics-direction.md` and
`docs/design/custom-scanners.md` outgrow a purely per-trajectory deterministic
interface:

1. **Semantic failures that deterministic rules miss.** Regex-based domain
   scanners (`inst/examples/domain-scanners.R`) cannot reliably distinguish
   conditionals, quoted claims, negations, or paraphrases.
2. **High-throughput batch inference (Quail AI-SQL).** Query-aware inference
   engines such as Quail (`fsdatalab/quail`) co-plan SQL predicates and
   single-token / span LLM operations across thousands of rows to maximize
   KV-cache reuse. Invoking a model per trajectory inside a serial R loop
   destroys batching and prefix sharing.

At the same time, `scans`'s core epistemic and operational guarantees must hold:
ordinary inspection remains offline and deterministic, incomplete captures must
never produce silent negatives, findings must cite valid retained evidence, and
saved investigations must freeze analysis as data without retaining live
connections, credentials, or closures.

## Decision

Introduce an engine-agnostic batch and model-backed scanner seam alongside the
existing `scanner()` contract:

1. **Explicit execution only.** Built-in scans (`scan_trajectories()`,
   `assess_trajectory_scans()`, `investigation_snapshot()`, `scans_app()`)
   never call a model unless the caller explicitly supplies a model-backed
   scanner or calls an explicit AI-SQL entry point (`quail_query()`,
   `triage_trajectories()`).
2. **Batch scanner interface (`batch_scanner()`).** A `batch_scanner()` accepts
   `fn(bundle, settings)` over an eligible `TrajectoryBundle` subset and returns
   `scanner_batch_results()` (or a `scanner_findings()` tibble with
   `trajectory_id`).
3. **Local deterministic pre-gating (`eligibility_fn`).** Before invoking a
   batch function or remote GPU endpoint, `scanner_run()` evaluates
   `eligibility_fn(trajectory, settings)` per trajectory in R. Trajectories
   lacking required capture or content are recorded immediately as
   `insufficient_evidence` or `not_applicable` and excluded from the batch sent
   to the model.
4. **Per-trajectory validation and failure isolation.** Every returned finding
   is validated per trajectory through `scanner_check_findings()`, including
   optional `value$char_span` character bounds (`1 <= start <= end <=
   nchar(text)`) against the primary event's text. Bad references fail only the
   affected trajectory (`execution_failure`), or the batch when an unknown or
   ineligible trajectory is cited.
5. **Explicit budgets and pre-flight planning.** Remote execution accepts
   `scans_budget()` caps (`max_trajectories`, `max_rows`, `max_input_tokens`,
   `timeout`) and `dry_run = TRUE` to inspect compiled SQL, candidate row
   counts, and estimated input tokens before execution.
6. **Model provenance without credentials.** `manifest$scanner_versions$origin`
   gains `"model"` alongside `"builtin"` and `"custom"`. Model-backed scanners
   record serializable provenance in `settings` (`backend`, `model`, `op`,
   `target`, `threshold`, `prompt_hash`, `sql_hash`), never endpoints, API keys,
   or transport functions. Saved investigations and reports remain 100% offline.
7. **Single-criterion scores only.** `AI.SCORE` outputs in `triage_trajectories()`
   and `quail_scanner()` represent one explicit criterion in `[0, 1]` and are
   never combined into a composite agent-health score.

## Consequences

- `scans` remains CPU-only, offline-by-default, and free of Python or CUDA
  dependencies; Quail runs remotely over `httr2` (`quail-server` or Modal).
- Multiple compatible `quail_scanner()` detectors passed in the same call can
  be fused into one AI-SQL query so shared prefixes and transcripts are
  prefilled once.
- `validate_scanner()` can batch-evaluate `batch_scanner()` objects over held-out
  reviewed cases in a single backend call while keeping exact per-case metrics.
- Older saved investigations with `"builtin"` and `"custom"` origins remain
  valid and unchanged.

## Rejected alternatives

### Calling Quail inside per-trajectory `scanner()`

Executing one HTTP/GPU call per trajectory defeats prefix caching, adds
round-trip overhead proportional to cohort size, and offers no clean way to
co-optimize multiple scanners over the same transcript.

### Making `TrajectoryBundle` hold a lazy database/Quail handle

Violates ADR 0001: `TrajectoryBundle` must remain an immutable, serializable
value object without live connections or external pointers. Canonical flat views
(`trajectory_exchanges()`, `trajectory_transcripts()`, `quail_tables()`) project
the bundle cleanly on demand instead.

### Allowing arbitrary LLM-generated SQL from `scans_chat()`

Giving a chat model unrestricted SQL over raw tables risks scope leaks and
bypasses loss gating. Chat integration should remain scoped and parameterized.
