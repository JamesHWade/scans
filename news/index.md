# Changelog

## scans 0.0.0.9000

- The deputy and dsprrr adapters now require deputy 0.0.0.9009 and
  dsprrr 0.1.0.
  [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  no longer records Deputy’s new `time_limit` and `wrap_up_requested`
  stop reasons as a `RunEndingStopped` ending; like other limit reasons,
  they leave `ending$class` as `NA`. It also keeps the tool name of
  Deputy’s new `provider_tool_call` events.

- New
  [`trajectory_exchanges()`](https://jameshwade.github.io/scans/reference/trajectory_views.md)
  and
  [`trajectory_transcripts()`](https://jameshwade.github.io/scans/reference/trajectory_views.md)
  project a `TrajectoryBundle` into flat, scalar tibbles with no list
  columns for tidy inspection and AI-SQL export.

- New
  [`batch_scanner()`](https://jameshwade.github.io/scans/reference/scanner.md)
  and
  [`scanner_batch_results()`](https://jameshwade.github.io/scans/reference/scanner.md)
  add an engine-agnostic batch scanner seam with local `eligibility_fn`
  pre-gating, `origin = "model"` provenance tracking in saved
  investigations, `char_span` reference validation and blockquote
  rendering in
  [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md),
  and single-batch execution inside
  [`validate_scanner()`](https://jameshwade.github.io/scans/reference/validate_scanner.md).

- New Quail AI-SQL integration
  ([`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md),
  [`quail_tables()`](https://jameshwade.github.io/scans/reference/quail_tables.md),
  [`quail_query()`](https://jameshwade.github.io/scans/reference/quail_query.md),
  [`quail_scanner()`](https://jameshwade.github.io/scans/reference/quail_scanner.md),
  [`triage_trajectories()`](https://jameshwade.github.io/scans/reference/triage_trajectories.md),
  and
  [`scans_budget()`](https://jameshwade.github.io/scans/reference/scans_budget.md))
  adds explicit remote GPU query execution, pre-flight `dry_run` token
  budgeting, multi-scanner SQL fusion, single-pass `AI.SCORE` triage,
  `AI.EXTRACT_SPAN` evidence grounding, worked domain scanner examples
  in `inst/examples/quail-domain-scanners.R`, and a Modal H100
  deployment template in `deploy/quail-modal/`.

- Upgraded
  [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  for model-backed findings and Quail triage: accepts
  `triage = triage_trajectories(...)` to open an interactive **Triage
  workbench** with a clickable calibrated score histogram, live
  threshold slider, browser cutoff sync, and pre-inference unassessed
  gate disclosure; adds inline `<mark>` `char_span` highlighting in the
  sanitized markdown transcript with bidirectional finding jumps; adds
  `Triage score` and `Highest score` sorting, sidebar score pills,
  minimum-score slider filtering, and a `Built-in` / `Model` / `Custom`
  scanner origin filter strip on the overview.

- [`as_trajectory_ellmer()`](https://jameshwade.github.io/scans/reference/as_trajectory_ellmer.md)
  now retains a non-empty `Chat$conversation_id` in
  `metadata$conversation_id` and uses it as the default `source_id` when
  `source_id` is omitted, matching
  [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  for joining client snapshots with OpenTelemetry traces. Plain-data
  `ContentToolResult@extra$graft` recall metadata is verified to pass
  through `ellmer`, `deputy`, and `vitals` adapters and investigation
  round-trips without losses
  ([\#90](https://github.com/JamesHWade/scans/issues/90)).

- New
  [`scans_monitor()`](https://jameshwade.github.io/scans/reference/scans_monitor.md),
  [`scans_monitor_connect()`](https://jameshwade.github.io/scans/reference/scans_monitor_connect.md),
  and
  [`scans_monitor_thresholds()`](https://jameshwade.github.io/scans/reference/scans_monitor_thresholds.md)
  provide headless scheduled/passive performance monitoring for AI agent
  apps with denominator-aware alerts, rolling period-over-period drift
  detection against prior snapshots, optional tool-grounded AI
  takeaways, artifact exports (`snapshot.json`, `report.html`,
  `summary.md`, `summary.json`), and a ready-to-schedule Posit Connect
  Quarto template in `deploy/connect-monitor/`.

- New
  [`scans_chat_prompts()`](https://jameshwade.github.io/scans/reference/scans_chat_prompts.md)
  provides curated one-click takeaway prompt presets (`Top takeaways`,
  `Failure patterns`, `Latency & tokens`, `Next fixes`) surfaced in both
  [`scans_chat()`](https://jameshwade.github.io/scans/reference/scans_chat.md)
  and
  [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)’s
  Ask pane.

- New
  [`scans_chat()`](https://jameshwade.github.io/scans/reference/scans_chat.md)
  and
  [`scans_chat_app()`](https://jameshwade.github.io/scans/reference/scans_chat_app.md)
  provide a reusable, `querychat`-style `ScansChat` R6 module (`$ui()`,
  `$sidebar()`, `$server()`, `$app()`, plus session-isolated reactive
  `$trajectories()`, `$findings()`, `$assessments()`, `$measures()`,
  `$filter()`, `$title()`, `$focus()`, `$reset()`, and `$ask()`) for
  explaining findings in detail and filtering trajectories in natural
  language without SQL or database dependencies.

- [`scans_tools()`](https://jameshwade.github.io/scans/reference/scans_tools.md)
  gains `scans_explain_finding` to retrieve a finding’s complete bounded
  evidence packet (cited and surrounding events, scanner assessment and
  settings, cohort prevalence, evaluations, and capture losses) in one
  call.

- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)’s
  optional Ask tab gains `scans_explain_finding`,
  `scans_update_dashboard` / `scans_reset_dashboard` for
  natural-language cohort filtering with an active filter banner and
  reset control, a data-aware greeting, and per-finding and
  active-pattern Explain buttons.

- New article “Write and validate a domain-specific scanner”, with two
  example scanners and reviewed fixture cases in `inst/examples/`.
  [`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)
  forwards `scanners`
  ([\#43](https://github.com/JamesHWade/scans/issues/43)).

- New
  [`validate_scanner()`](https://jameshwade.github.io/scans/reference/validate_scanner.md)
  compares a custom scanner with reviewed cases and reports, per
  development and test split, true and false positives and negatives,
  precision and recall with denominators, and the cases it could not
  score.
  [`validate_review_examples()`](https://jameshwade.github.io/scans/reference/validate_review_examples.md)
  gains `scanners` and reports the reviewed scanner version
  ([\#43](https://github.com/JamesHWade/scans/issues/43)).

- New
  [`scanner()`](https://jameshwade.github.io/scans/reference/scanner.md),
  [`scanner_findings()`](https://jameshwade.github.io/scans/reference/scanner.md),
  and
  [`scanner_unassessed()`](https://jameshwade.github.io/scans/reference/scanner.md)
  define custom deterministic scanners, passed per call through the new
  `scanners` argument of
  [`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md),
  [`assess_trajectory_scans()`](https://jameshwade.github.io/scans/reference/assess_trajectory_scans.md),
  [`investigation_snapshot()`](https://jameshwade.github.io/scans/reference/investigation_snapshot.md),
  [`scans_tools()`](https://jameshwade.github.io/scans/reference/scans_tools.md),
  and
  [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md).
  A scanner that throws, returns anything else, or cites evidence
  outside a trajectory is an `execution_failure` for that scanner and
  trajectory only; built-in results are unchanged. Saved investigations
  record whether each scan is built-in or custom
  ([\#43](https://github.com/JamesHWade/scans/issues/43)).

- A trajectory with a failed scan says so in the review queue and the
  overview.

- New article
  [`vignette("matched-comparison")`](https://jameshwade.github.io/scans/articles/matched-comparison.md)
  and offline recipe `inst/examples/matched-comparison.R` compare a
  baseline and a candidate on reviewed held-out cases
  ([\#42](https://github.com/JamesHWade/scans/issues/42)).

- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  opens a comparison: what could not be compared first, then matched
  cases filterable to regressions, improvements, pattern changes, and
  resource changes, each linked to both trajectories
  ([\#42](https://github.com/JamesHWade/scans/issues/42)).

- New
  [`compare_trajectories()`](https://jameshwade.github.io/scans/reference/compare_trajectories.md)
  reports per-case changes in outcomes, diagnostic patterns, and
  resource measures as three separate tables, with paired counts and an
  exact sign test where justified, and an unpaired description when no
  case matches. A pattern whose scan stops or starts applying is counted
  apart from resolved and appeared
  ([\#42](https://github.com/JamesHWade/scans/issues/42)).

- New
  [`pair_trajectories()`](https://jameshwade.github.io/scans/reference/pair_trajectories.md)
  matches the trajectories of two saved investigations on an explicit
  key and a declared dataset version, and reports unmatched, duplicated,
  and missing-key cases instead of dropping them.
  [`comparison_scorer()`](https://jameshwade.github.io/scans/reference/comparison_scorer.md)
  declares the scorer version, scale, and direction that vitals does not
  record; outcomes pair only under a compatible scorer
  ([\#42](https://github.com/JamesHWade/scans/issues/42)).

- The browser lists the first 500 trajectories of a large cohort, says
  how many it left out, and always shows the open trajectory.
  [`assess_trajectory_scans()`](https://jameshwade.github.io/scans/reference/assess_trajectory_scans.md)
  is about seven times faster on a 10,000-trajectory bundle, and an app
  session over one starts in seconds. `docs/design/scale-profile.md`
  records the measured baseline and its limits
  ([\#44](https://github.com/JamesHWade/scans/issues/44)).

- The review app’s Export \> Report is now
  [`investigation_report()`](https://jameshwade.github.io/scans/reference/investigation_report.md),
  downloadable as HTML or Markdown and identical to the script-rendered
  report for an opened investigation. Exported links and CSV scope carry
  source, status, text, and annotation filters; a text filter that
  matches a user identifier is left out unless user identifiers are
  requested. The offline investigation article gains a report recipe
  ([\#44](https://github.com/JamesHWade/scans/issues/44)).

- New
  [`investigation_report()`](https://jameshwade.github.io/scans/reference/investigation_report.md)
  computes a shareable report from a saved investigation without
  starting the app, and
  [`write_investigation_report()`](https://jameshwade.github.io/scans/reference/investigation_report.md)
  writes it as one standalone HTML file or as Markdown. It names every
  active filter and what the source read covered, reports assessed and
  not-assessed denominators, measurement coverage, and capture losses,
  and lists the trajectory, turn, and event identities behind each
  pattern. User identifiers, transcript text, recorded error text, and
  free-form source details are omitted unless requested
  ([\#44](https://github.com/JamesHWade/scans/issues/44)).

- Links exported from the review app set their whole scope, so opening
  one resets filters it does not name, and the app says when it cannot
  apply a filter a link carries.

- The ecosystem audit records a 2026-11-26 refresh for shinychat 0.5.0:
  there is still no public settled snapshot of displayed messages or
  branches, so shinychat apps continue to convert through the ellmer
  client or OTel spans. The capture table and adapters article say so
  ([\#9](https://github.com/JamesHWade/scans/issues/9)).

- The review app no longer presents a trajectory that no selected scan
  could assess as having zero findings. The conversations CSV leaves
  `n_findings` and `n_error_findings` empty for it and adds an
  `assessed` column; the Models and Users tables, pattern rows, the
  trajectory summary, and the timing table state findings over the
  assessed count or say “Not assessed”. `scans_summarize` returns
  `n_assessed` and `scans_list_trajectories` returns `assessed`.

- CSV exports from the review app no longer carry user identifiers by
  default. The conversations CSV omits its `user` column, and neither
  CSV names a user filter in `scope` or `link`, unless “Include user
  identifiers in CSVs” is ticked in the Export menu.

- Fixed [`print()`](https://rdrr.io/r/base/print.html) for saved
  investigations and annotation stores falling back to the default list
  print under S7 1.0.0.

- [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md),
  [`read_connect_traces()`](https://jameshwade.github.io/scans/reference/read_connect_traces.md),
  and
  [`read_otel_traces()`](https://jameshwade.github.io/scans/reference/read_otel_traces.md)
  join a turn recorded without a conversation id to the conversation it
  continues in the same Shiny session, recognized by a later model call
  whose history begins with the turn’s history and answer. Apps that
  learn the id only at the first save (such as
  `chat_history_current_id()` users) no longer show each conversation’s
  first turn as a conversation of its own, and turns from apps that
  record no id chain into one conversation. Joined trace ids are kept in
  `metadata$otel$stitched`.

- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  opens on a diagnostic overview: stat tiles with denominators, an
  activity chart by start day or hour, pattern reach and trend, a
  per-tool failure table, and breakdowns by model and user. Selecting a
  bar, pattern, tool, user, or model narrows the overview, the
  trajectory browser, and Ask together, and active filters appear as
  removable chips. Copy says “conversations” for OTel and commons
  cohorts and “trajectories” otherwise.

- With an annotation store the browser is a review queue. Entries show
  why they are flagged and whether they are reviewed, “Needs review”
  orders them by a fixed rule, and a bar above the transcript marks a
  trajectory with one click or key (`1`-`9`, `E`) and opens the next
  unreviewed one. The overview offers the trajectories and findings in
  view as CSV, a Markdown report with counts and links (no transcript
  text; user identifiers only on request), and an R snippet that
  rebuilds the snapshot. Links can carry the active filters. The app
  says what it is reading while a source loads.

- The app shows Deputy run evidence and commons provenance when a source
  records them: the run ending in the trajectory header (including a
  cut-off answer on a completed run), recorded delegation lineage, run
  interventions by kind, answer provenance counts with unclassified kept
  apart from untrusted, and recurring exploratory tool routes as
  promotion candidates with recorded tool input and output shown as
  text. A trajectory with timed events gets a timeline above its
  transcript: model and tool calls as bars, lifecycle and provenance
  events as ticks, and long idle gaps shortened to a marked break. Token
  totals count a delegated run once, through its lead.

- [`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)
  gains `days` for the length of its rolling window, passes `source_uri`
  to the commons reader, and requires commons 0.2.0 for
  `reader = "commons"`. The bundled Connect app accepts
  `SCANS_CONNECT_DAYS`, `SCANS_CONNECT_READER`, `SCANS_CONNECT_JOBS`,
  `SCANS_REVIEWS`, `SCANS_INVESTIGATIONS`, and
  `SCANS_ANNOTATION_LABELS`, and stops with a message naming any Var it
  cannot parse.

- [`scans_tools()`](https://jameshwade.github.io/scans/reference/scans_tools.md)
  gains `scans_route_counts` and `scans_route_candidates`. They count
  exchanges by recorded commons provenance (trusted, cited, untrusted,
  unclassified, or not applicable for sources without provenance) with
  explicit denominators, and rank recurring exploratory tool routes as
  measure-promotion candidates with evidence references, bounded
  recorded tool inputs and outputs, and resource coverage. Captured SQL
  and R are never executed
  ([\#70](https://github.com/JamesHWade/scans/issues/70)).

- [`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md)
  and
  [`assess_trajectory_scans()`](https://jameshwade.github.io/scans/reference/assess_trajectory_scans.md)
  gain two built-in scans for Deputy run evidence (`metadata$ending` and
  `deputy:*` events) from any adapter that records it. `cut_off_answer`
  flags a final answer the provider cut short even though the run’s
  status is `"completed"`. `run_intervention` flags limit wrap-ups and
  limit stops, provider fallbacks, failed or repeated compaction, denied
  permissions, unresolved approvals, and a delegated subagent’s reported
  missing evidence or unresolved work, with the recording event as
  evidence ([\#72](https://github.com/JamesHWade/scans/issues/72)).

- [`scans_tools()`](https://jameshwade.github.io/scans/reference/scans_tools.md)
  trajectory listings show the run ending (`run_ending`,
  `ending_reason`, `finish_reason`, `cut_off`, `wrapped_up`) when one is
  recorded, and `scans_get_findings` can be narrowed to named scans
  ([\#72](https://github.com/JamesHWade/scans/issues/72)).

- [`as_trajectory_deputy()`](https://jameshwade.github.io/scans/reference/as_trajectory_deputy.md)
  converts disclosed Deputy delegation views from
  [`deputy::delegation_history()`](https://jameshwade.github.io/deputy/reference/delegation_history.html)
  or `$inspect_subagents(transcript = TRUE)`, on their own or through
  the new `delegations` argument beside the lead `AgentResult`. Each
  child, including a nested one, links to its parent through Deputy’s
  run and delegation lineage and keeps its manifest configuration,
  claims, and reference availability under `metadata$delegation`. A
  withheld transcript is recorded as a `capture$transcript` loss, and a
  tool result Deputy offloaded as a reference is recorded as an
  externalized `contents$value` loss. A lead run’s usage already
  includes its delegated runs, so do not sum usage across a lead and its
  children ([\#66](https://github.com/JamesHWade/scans/issues/66)).

- [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  recognizes Deputy `deputy.run` spans: run identity, Deputy’s ten-field
  `metadata$ending` as far as the span records it, status mapped as in
  [`as_trajectory_deputy()`](https://jameshwade.github.io/scans/reference/as_trajectory_deputy.md),
  and timestamped `deputy:*` events for permissions, fallbacks,
  compactions, hooks, checkpoints, warnings, structured attempts,
  delegations, and stops. A delegated subagent run filed under its
  lead’s conversation gets its own trajectory, linked through
  `parent_trajectory_id`. Deputy run spans never count against
  `max_spans` ([\#67](https://github.com/JamesHWade/scans/issues/67)).

- [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  keeps commons agents’ turn and provenance spans. Each exchange becomes
  a timestamped `commons:provenance` event with full citation decisions,
  in the same form as
  [`as_trajectory_commons()`](https://jameshwade.github.io/scans/reference/as_trajectory_commons.md);
  turns get commons round indices; conflicting records leave an exchange
  unclassified with a loss; and the commons Connect user is kept in
  `metadata$otel$user`. These spans never count against `max_spans` or
  change resource measures
  ([\#69](https://github.com/JamesHWade/scans/issues/69)).

- Invalid `from`/`to` bounds now raise `scans_error_otel_window`;
  Connect readers also keep `scans_error_connect_window`
  ([\#69](https://github.com/JamesHWade/scans/issues/69)).

- [`as_trajectory_deputy()`](https://jameshwade.github.io/scans/reference/as_trajectory_deputy.md)
  keeps each run’s ending in `metadata$ending` (class, reason, by, limit
  details, wrap-up, phase, finish reason, cut-off) and sets status from
  it; a cut-off answer stays `"completed"` with `ending$cut_off = TRUE`.
  Current lifecycle events (request, compaction, fallback, approval,
  trusted result, structured attempt, run error) are projected with
  failed statuses and error messages, and Deputy usage, limits, endings,
  and conditions are kept as plain data instead of recorded as losses.
  Support for earlier R6 results is removed
  ([\#65](https://github.com/JamesHWade/scans/issues/65)).

- Deputy’s `file_checkpoint_error`, `delegation_error`, `batch_error`,
  `setup_error`, and `setup_failed` stop reasons now map to `"failed"`,
  and `"abandoned"` maps to `"interrupted"`
  ([\#65](https://github.com/JamesHWade/scans/issues/65)).

- [`measure_trajectories()`](https://jameshwade.github.io/scans/reference/measure_trajectories.md)
  reports Deputy token usage and elapsed time from the run’s own usage
  and duration, so compacted runs are no longer undercounted. Coverage
  is `unknown` because Deputy counts unreported usage as zero
  ([\#65](https://github.com/JamesHWade/scans/issues/65)).

- [`as_trajectory_commons()`](https://jameshwade.github.io/scans/reference/as_trajectory_commons.md)
  now matches commons 0.2.0.9000. `round_index` follows commons’
  exchanges, so it lines up with provenance `exchange_index`; internal
  reminder turns stay in the transcript, marked `commons_internal`. The
  conversation `user` is kept in `metadata$otel$user`, as with
  [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md).
  Placeholder turns that commons substitutes for uncaptured input or
  tool results are recorded as `capture$input` and `capture$tool_result`
  losses. A missing outer source descriptor is no longer reported as a
  loss, and a new `source_uri` argument (third, before `metadata`)
  records where the traces were read from
  ([\#68](https://github.com/JamesHWade/scans/issues/68)).

- New
  [`read_otel_traces()`](https://jameshwade.github.io/scans/reference/read_otel_traces.md)
  reads local OTLP NDJSON trace files from otelsdk’s file exporter, as
  written by `commons::agent(log = TRUE)` or by deputy and ellmer apps.
  It returns conversations for
  [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  with the same `n`, `from`, `to`, and `max_spans` handling as
  [`read_connect_traces()`](https://jameshwade.github.io/scans/reference/read_connect_traces.md),
  and reads each span once even when `trace-latest.jsonl` duplicates a
  rotated file ([\#71](https://github.com/JamesHWade/scans/issues/71)).

- [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  no longer rebuilds a conversation from a shinychat title call that
  started last. Title-call usage stays in the totals and is reported in
  `metadata$otel$title_calls`
  ([\#71](https://github.com/JamesHWade/scans/issues/71)).

- [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  recovers earlier turns when the latest model call omitted
  `gen_ai.input.messages`, and records `capture$input` or
  `capture$tool_result` losses for what it could not recover
  ([\#71](https://github.com/JamesHWade/scans/issues/71)).

- Internal: `scans_app_server()` and the Posit Connect trace reader are
  split into single-purpose files, and `<<-` super-assignments are
  replaced with explicit state environments. No user-visible changes. CI
  now lints with Jarl 0.7.1
  ([\#74](https://github.com/JamesHWade/scans/issues/74),
  [\#64](https://github.com/JamesHWade/scans/issues/64)).

- The minimum ellmer version is now consistently 0.5.0 across adapter
  checks and examples, and the commons adapter requires commons 0.2.0.
  One-off UX review screenshots and notes were removed from the
  repository, and the ellmerverse integration audit was refreshed for
  those versions
  ([\#73](https://github.com/JamesHWade/scans/issues/73)).

- [`as_trajectory_tempest()`](https://jameshwade.github.io/scans/reference/as_trajectory_tempest.md)
  now requires Tempest trajectory schema 3, keeping input artifact
  identities distinct from output publication and historical acceptance
  decisions without native graph snapshots. Reviews using any other
  schema, including schemas 1 and 2, must be regenerated.

- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  now leads with patterns and a suggested trajectory, uses the shinychat
  theme, places findings before detailed coverage, and reveals cited
  events with stable links and keyboard focus. Unambiguous recorded
  call/result pairs share a disclosure.

- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  and
  [`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)
  accept an optional `chat_factory` for session-local Ask with native
  streaming and cancellation, fixed per-question scope, and links back
  to retained evidence.

- [`scans_tools()`](https://jameshwade.github.io/scans/reference/scans_tools.md)
  creates six bounded, read-only ellmer tools for searching
  trajectories, reading events, inspecting findings and coverage, and
  computing resource comparisons from an immutable bundle or saved
  investigation.

- A bundled, provider-free support-assistant investigation demonstrates
  repeated failures, overlapping tools, conversation pauses, and
  incomplete capture through public functions. The new article includes
  a capture table and instructions for using the same evidence in the
  app ([\#45](https://github.com/JamesHWade/scans/issues/45)).

- [`as_trajectory_commons()`](https://jameshwade.github.io/scans/reference/as_trajectory_commons.md)
  accepts current conversations with `turns` and `last_active` fields as
  well as earlier turn-list results. Provenance remains attached to the
  turns, and missing source descriptors are reported instead of inferred
  ([\#56](https://github.com/JamesHWade/scans/issues/56)).

- [`as_trajectory_deputy()`](https://jameshwade.github.io/scans/reference/as_trajectory_deputy.md)
  reads current Deputy S7 results, event payloads, and usage records
  through their public properties while preserving support for earlier
  R6 results.

- [`assess_trajectory_scans()`](https://jameshwade.github.io/scans/reference/assess_trajectory_scans.md)
  reports each selected built-in scanner as assessed with or without
  findings, insufficient evidence, not applicable, or execution failure,
  with requirements, version, settings, capture limitations, and links
  to findings.
  [`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md)
  retains its findings-only contract
  ([\#52](https://github.com/JamesHWade/scans/issues/52)).

- [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  retains bounded resource aggregates across distinct captured calls,
  including coverage and a versioned adapter contract. Duplicate spans
  in pre-grouped conversations no longer inflate resources
  ([\#40](https://github.com/JamesHWade/scans/issues/40)).

- [`as_trajectory_tempest()`](https://jameshwade.github.io/scans/reference/as_trajectory_tempest.md)
  accepts the initial Tempest development version when its public review
  accessor and supported schema are available.

- [`investigation_snapshot()`](https://jameshwade.github.io/scans/reference/investigation_snapshot.md),
  [`write_investigation()`](https://jameshwade.github.io/scans/reference/investigation_files.md),
  and
  [`read_investigation()`](https://jameshwade.github.io/scans/reference/investigation_files.md)
  save and reopen selected evidence with its analysis, capture limits,
  scanner settings, view state, and revision identity. With
  `investigations = TRUE`,
  [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  and
  [`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)
  can download the visible selection and reopen a file without
  contacting its source or implicitly rerunning scanners. Files contain
  retained content and preserve existing redactions; they do not add
  anonymization ([\#44](https://github.com/JamesHWade/scans/issues/44)).

- [`measure_trajectories()`](https://jameshwade.github.io/scans/reference/measure_trajectories.md)
  reports resource values with recording denominators, source units,
  attribution, and limitations while preserving
  [`summarize_trajectories()`](https://jameshwade.github.io/scans/reference/summarize_trajectories.md)
  semantics. It normalizes ellmer’s separate input/cache components when
  both are recorded and identifies known cache-inclusive totals. It
  distinguishes inclusive model/tool durations, overlap-aware recorded
  work, and time outside recorded work; unsupported first-token latency
  and comparable cost remain unavailable
  ([\#40](https://github.com/JamesHWade/scans/issues/40)).

- [`review_case()`](https://jameshwade.github.io/scans/reference/review_case.md)
  and
  [`review_decision()`](https://jameshwade.github.io/scans/reference/review_case.md)
  bind append-only human judgments and expectations to exact
  investigation evidence.
  [`review_examples()`](https://jameshwade.github.io/scans/reference/review_examples.md)
  selects versioned application or scanner cases with explicit mappings,
  provenance-preserving JSON files, and development/test group
  isolation;
  [`review_dataset()`](https://jameshwade.github.io/scans/reference/review_dataset.md)
  supplies vitals and dsprrr inputs, and
  [`validate_review_examples()`](https://jameshwade.github.io/scans/reference/validate_review_examples.md)
  checks scanner predicates without converting uncertainty to negative
  labels ([\#41](https://github.com/JamesHWade/scans/issues/41)).

- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  and
  [`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)
  offer optional session-local review and example export controls with
  `reviews = TRUE`
  ([\#41](https://github.com/JamesHWade/scans/issues/41)).

- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  shows scanner assessment details and filtered coverage counts, keeps
  detector execution failures visible, and no longer presents missing
  diagnostic evidence as a clean result
  ([\#52](https://github.com/JamesHWade/scans/issues/52)).

- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  uses the public resource measurements, shows where recorded time went,
  and exposes individual values and coverage in Resource measurements.
  Incomplete captured timestamps cannot establish conversation elapsed
  time, and partial recorded-work values are excluded from the
  overview’s timing medians
  ([\#40](https://github.com/JamesHWade/scans/issues/40)).

### Review app and Connect reader

- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  opens with an application overview that follows the browser filters,
  counts distinct trajectories affected by each diagnostic pattern,
  summarizes elapsed time and recorded tokens with coverage counts, and
  opens ranked trajectories in the evidence inspector. Selecting a
  pattern narrows the browser and a visible Clear control restores the
  cohort ([\#39](https://github.com/JamesHWade/scans/issues/39)).
- [`read_connect_traces()`](https://jameshwade.github.io/scans/reference/read_connect_traces.md)
  no longer fails when Connect omits the `X-Total-Count` header,
  converts `Date` and ISO 8601 string bounds instead of mis-scaling
  them, keeps the pages it has already read when a later page fails
  (with a warning and `read_info$incomplete = TRUE`, distinct from the
  `truncated` flag the span ceiling sets), and counts a span once even
  when it appears in two stores or on two pages. A conversation is
  selected by a model call inside the window and then keeps its earlier
  history, so a tool failure before `from` is not lost.
- [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  attaches tool spans that carry no conversation id to the conversation
  of their trace, which is how ellmer emits them, so tool timing and
  failures reach the transcript. A conversation’s status follows its
  latest model call, tool results link to their calls through
  `parent_event_id`, and HTTP transport attributes and URL query strings
  no longer reach trajectory metadata.
- `trajectory_sensitive_name()` matched credential fields only when they
  were lowercase, so `API_KEY`, `Authorization`, and `PASSWORD` reached
  bundles unredacted through every adapter. Fields now match regardless
  of case, and common credential shapes (`X-Api-Key`, `GITHUB_TOKEN`,
  `client_secret`) are covered. Unknown ellmer content classes have
  their `uri` scrubbed like remote images.
- The trajectory list marks annotated trajectories with their latest
  label and gains an **Annotated** filter, and the URL hash now
  identifies the selected application and trajectory so a reviewer can
  share a link straight to it.
- Tool arguments, results, and evaluation values render as themselves
  (scalars plainly, flat lists as `key: value`, nested values as JSON)
  instead of [`str()`](https://rdrr.io/r/utils/str.html) output; payload
  text is bounded at 20,000 characters with a marker; list titles drop
  markdown markers.
- Fixed three review-app bugs: the transcript sanitizer let raw-text
  elements such as `<xmp>` smuggle live markup; the cache refresh timer
  reset the selection, filters, and annotation draft every thirty
  minutes; and a failed reload in one session was shown as a cached
  failure to every other session. Annotation store failures are no
  longer echoed to the browser.
- Loading Connect traces is much faster and shows progress.
  [`read_connect_traces()`](https://jameshwade.github.io/scans/reference/read_connect_traces.md)
  fetches pages several at a time, parses each once, counts only GenAI
  spans against `max_spans`, and reads retained per-job stores only when
  they predate the content-wide store and overlap the window
  (`jobs = FALSE` skips them). The app caches each loaded snapshot for
  every session of the deployment, refreshed after thirty minutes or on
  **Reload traces**.
- The app says what a Connect read found: when it loaded, how many spans
  and conversations it read, the window it covered, and whether the
  `max_spans` ceiling or the `n` limit left conversations out. Non-GenAI
  span and resource attributes – such as `enduser.id` or a session id –
  are kept in trajectory metadata, shown in the Context panel, and the
  user surfaces as a badge and a search term.
- The trajectory browser can be ordered by time, findings, or length,
  and stepped through with the header buttons or the arrow keys; the
  selected entry is highlighted without re-rendering the list. Summary
  counts moved from value boxes into a stat strip in the workspace
  header, annotations sit beside the evidence, and the transcript has
  expand/collapse controls for tool activity.
- [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  and
  [`read_connect_traces()`](https://jameshwade.github.io/scans/reference/read_connect_traces.md)
  read OpenTelemetry GenAI spans from Posit Connect’s content
  observability store without going through commons. A conversation is
  reconstructed from its most recent `chat` span, which carries the
  whole message history, and `execute_tool` spans supply each call’s
  duration and failure. The reader merges Connect’s current content-wide
  store with retained per-job traces, and uses the per-job endpoint
  alone whenever the aggregate one fails.
  [`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)
  gains `reader`, defaulting to `"otel"`; pass `reader = "commons"` for
  agents built with commons, whose provenance records only that reader
  recovers.
- [`scan_registry()`](https://jameshwade.github.io/scans/reference/scan_registry.md)
  lists the available detectors, and
  [`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md)
  gains `scans` to run a subset. Finding identifiers do not shift with
  the selection: a finding keeps its id whether or not its neighbours
  ran. The app grows a scanner panel that re-scans the loaded bundle as
  the selection changes, without refetching traces.
- [`scans_annotations()`](https://jameshwade.github.io/scans/reference/scans_annotations.md)
  creates an append-only store for reviewer labels and notes, passed to
  [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  or
  [`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)
  through `annotations`. Saving never rewrites an earlier record, so two
  reviewers cannot overwrite each other and a revised judgement does not
  erase the one before it. Each store enforces its configured label
  vocabulary while still allowing note-only records. Without a store the
  app makes no writes and shows no annotation controls.
- The transcript renders as a chat: markdown is rendered rather than
  shown as source, user turns sit in a trailing bubble, tool activity
  collapses into compact rows, and the system prompt is behind a
  disclosure. Model-authored HTML is rebuilt against an element and
  attribute allowlist; markup that carries no readable children is shown
  as escaped source rather than dropped, so a model emitting a
  `<script>` tag is visible to whoever is diagnosing it and inert in the
  page.
- An application whose traces fail to load now says so, and says why.
  The failure was previously swallowed, which rendered an empty app with
  nothing in the log and read as “this application has no
  conversations”.

### Trajectory contract and adapters

- Adapters share one trajectory status vocabulary (`completed`,
  `failed`, `interrupted`, `cancelled`), so a Deputy run that hit a
  budget limit is classified the same way whether it arrived through
  Deputy or Tempest. A dsprrr trace exported without turns is
  `completed` rather than `interrupted`; Tempest finding severities live
  in the event value instead of the event status; the ellmer adapter
  records the omitted provider JSON as `unsupported` rather than
  `redacted`.
- [`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md)
  gains `trajectory_error` and `turn_error`, so a run that died with a
  failed status, or a turn cut off at a token limit, produces a finding
  even when no event recorded the failure. Such findings carry no
  `event_id`. `suspicious_tool_loop` now tolerates tool results and the
  assistant’s own narration between identical calls, which is how real
  retry loops look; content from a user turn, or any other event, ends
  the run.
- [`summarize_trajectories()`](https://jameshwade.github.io/scans/reference/summarize_trajectories.md)
  carries `model`, `agent`, `task_id`, `sample_id`, `epoch`,
  `started_at`, and `completed_at`, so grouped summaries no longer need
  a join back to
  [`trajectory_info()`](https://jameshwade.github.io/scans/reference/trajectory_accessors.md).
- Bundle validation, tool correlation, and row binding are linear in the
  number of events. Constructing a bundle with a 3,000-event parent
  chain took minutes and scanning 60,000 events took ten seconds; both
  now take seconds at most.
- Initial package scaffold.
- Tool results now resolve only calls that precede them in canonical
  event order, and causal mismatch findings distinguish missing
  preceding calls from missing subsequent results. Deputy lifecycle
  boundaries retain their causal position, and source-wide dsprrr and
  Commons provenance events no longer claim an unsupported turn
  association.
- Optional R6 adapters now accept valid upstream subclasses and method
  overrides through their public class contracts.
- [`as_trajectory()`](https://jameshwade.github.io/scans/reference/as_trajectory.md)
  no longer treats an empty list as an ellmer source only because ellmer
  is installed ([\#14](https://github.com/JamesHWade/scans/issues/14)).
- [`as_trajectory_commons()`](https://jameshwade.github.io/scans/reference/as_trajectory_commons.md)
  snapshots already-read commons conversations, preserving source
  identity, activity time, trust tags, and citation decisions without
  performing filesystem or Connect I/O
  ([\#20](https://github.com/JamesHWade/scans/issues/20)).
- [`as_trajectory_deputy()`](https://jameshwade.github.io/scans/reference/as_trajectory_deputy.md)
  snapshots completed Deputy results, lifecycle events, run context,
  usage, and delegation correlation into canonical trajectories
  ([\#18](https://github.com/JamesHWade/scans/issues/18)).
- [`as_trajectory_dsprrr()`](https://jameshwade.github.io/scans/reference/as_trajectory_dsprrr.md)
  snapshots dsprrr modules and exported traces, preserving semantic
  turns, program artifact identity, metrics, and caller-supplied run
  correlation without treating artifact integrity as authenticity
  ([\#19](https://github.com/JamesHWade/scans/issues/19)).
- [`as_trajectory_ellmer()`](https://jameshwade.github.io/scans/reference/as_trajectory_ellmer.md)
  converts completed ellmer chats and turns into canonical trajectory
  bundles without provider calls
  ([\#6](https://github.com/JamesHWade/scans/issues/6)).
- [`as_trajectory_ellmer()`](https://jameshwade.github.io/scans/reference/as_trajectory_ellmer.md)
  now redacts sensitive named-vector elements and attributes, preserves
  sanitized properties from unknown content classes, and avoids
  ambiguous tool-result parent links
  ([\#14](https://github.com/JamesHWade/scans/issues/14)).
- [`as_trajectory_tempest()`](https://jameshwade.github.io/scans/reference/as_trajectory_tempest.md)
  converts Tempest’s authoritative closed review projection into
  product, stage, agent-run, program, knowledge, evidence, join, and
  finding events while preserving authority distinctions and explicit
  source omissions. Tempest owns review validity; scans validates only
  its generated identities and projected-record bounds
  ([\#21](https://github.com/JamesHWade/scans/issues/21)).
- [`as_trajectory_vitals()`](https://jameshwade.github.io/scans/reference/as_trajectory_vitals.md)
  snapshots evaluated vitals tasks and sample data, including the
  development `vitals_log_read()` output, into solver trajectories
  joined to canonical evaluations
  ([\#8](https://github.com/JamesHWade/scans/issues/8)).
- [`filter_trajectory_events()`](https://jameshwade.github.io/scans/reference/filter_trajectory_events.md)
  selects events by trajectory, role, type, tool, status, and metadata
  ([\#7](https://github.com/JamesHWade/scans/issues/7)). It preserves
  source columns and exposes containing-turn context in reserved
  dot-prefixed columns
  ([\#14](https://github.com/JamesHWade/scans/issues/14)).
- [`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md)
  emits deterministic findings for ambiguous, unresolved, unmatched,
  repeated, looping, and failed agent activity, and compares named tool
  arguments independently of key order
  ([\#7](https://github.com/JamesHWade/scans/issues/7),
  [\#14](https://github.com/JamesHWade/scans/issues/14)).
- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  launches a read-only Shiny app for filtering trajectories, browsing
  canonical turns and events, and inspecting linked findings,
  evaluations, losses, and source context. Named bundle or loader lists
  add a lazy, reloadable application switcher suited to reviewing
  multiple deployments on Posit Connect. Loaders must be callable
  without arguments, evaluation cards show their canonical IDs, and
  source context includes canonical task identities plus bounded
  metadata ([\#2](https://github.com/JamesHWade/scans/issues/2)).
- [`summarize_trajectories()`](https://jameshwade.github.io/scans/reference/summarize_trajectories.md)
  reports activity, failures, usage, and execution depth for each
  trajectory with grouped linear-time aggregation and an
  ambiguous-correlation count
  ([\#7](https://github.com/JamesHWade/scans/issues/7),
  [\#14](https://github.com/JamesHWade/scans/issues/14)).
- [`TrajectoryBundle()`](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md)
  provides the validated S7 trajectory contract, source-adapter generic,
  and tibble accessors
  ([\#4](https://github.com/JamesHWade/scans/issues/4)). Metadata
  entries must have unique names
  ([\#14](https://github.com/JamesHWade/scans/issues/14)).
