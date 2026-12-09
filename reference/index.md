# Package index

## Trajectory bundles

- [`TrajectoryBundle()`](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md)
  : A canonical agent trajectory bundle
- [`as_trajectory()`](https://jameshwade.github.io/scans/reference/as_trajectory.md)
  : Convert an object to a trajectory bundle
- [`as_trajectory_commons()`](https://jameshwade.github.io/scans/reference/as_trajectory_commons.md)
  : Convert completed commons conversations
- [`as_trajectory_deputy()`](https://jameshwade.github.io/scans/reference/as_trajectory_deputy.md)
  : Convert completed Deputy agent results and delegations
- [`as_trajectory_dsprrr()`](https://jameshwade.github.io/scans/reference/as_trajectory_dsprrr.md)
  : Convert completed dsprrr traces
- [`as_trajectory_ellmer()`](https://jameshwade.github.io/scans/reference/as_trajectory_ellmer.md)
  : Convert completed ellmer conversations
- [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  [`otel_group_conversations()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
  : Convert OpenTelemetry GenAI spans
- [`as_trajectory_tempest()`](https://jameshwade.github.io/scans/reference/as_trajectory_tempest.md)
  : Convert completed Tempest trajectory reviews
- [`as_trajectory_vitals()`](https://jameshwade.github.io/scans/reference/as_trajectory_vitals.md)
  : Convert vitals evaluation samples
- [`is_trajectory_bundle()`](https://jameshwade.github.io/scans/reference/trajectory_accessors.md)
  [`trajectory_info()`](https://jameshwade.github.io/scans/reference/trajectory_accessors.md)
  [`trajectory_turns()`](https://jameshwade.github.io/scans/reference/trajectory_accessors.md)
  [`trajectory_events()`](https://jameshwade.github.io/scans/reference/trajectory_accessors.md)
  [`trajectory_evaluations()`](https://jameshwade.github.io/scans/reference/trajectory_accessors.md)
  [`trajectory_losses()`](https://jameshwade.github.io/scans/reference/trajectory_accessors.md)
  : Test for or extract data from a trajectory bundle
- [`trajectory_exchanges()`](https://jameshwade.github.io/scans/reference/trajectory_views.md)
  [`trajectory_transcripts()`](https://jameshwade.github.io/scans/reference/trajectory_views.md)
  : Project canonical exchange and transcript views

## Trajectory diagnostics

- [`filter_trajectory_events()`](https://jameshwade.github.io/scans/reference/filter_trajectory_events.md)
  : Filter trajectory events
- [`summarize_trajectories()`](https://jameshwade.github.io/scans/reference/summarize_trajectories.md)
  : Summarize trajectories
- [`measure_trajectories()`](https://jameshwade.github.io/scans/reference/measure_trajectories.md)
  : Measure recorded trajectory resources
- [`assess_trajectory_scans()`](https://jameshwade.github.io/scans/reference/assess_trajectory_scans.md)
  : Assess trajectory scans and their evidence coverage
- [`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md)
  : Scan trajectories for diagnostic findings
- [`scan_registry()`](https://jameshwade.github.io/scans/reference/scan_registry.md)
  : Available trajectory scans
- [`scanner()`](https://jameshwade.github.io/scans/reference/scanner.md)
  [`batch_scanner()`](https://jameshwade.github.io/scans/reference/scanner.md)
  [`scanner_batch_results()`](https://jameshwade.github.io/scans/reference/scanner.md)
  [`scanner_findings()`](https://jameshwade.github.io/scans/reference/scanner.md)
  [`scanner_unassessed()`](https://jameshwade.github.io/scans/reference/scanner.md)
  : Define a custom deterministic scanner
- [`scans_budget()`](https://jameshwade.github.io/scans/reference/scans_budget.md)
  : Configure execution budgets for remote or model-backed scans
- [`read_connect_traces()`](https://jameshwade.github.io/scans/reference/read_connect_traces.md)
  : Read OpenTelemetry traces from Posit Connect
- [`read_otel_traces()`](https://jameshwade.github.io/scans/reference/read_otel_traces.md)
  : Read local OpenTelemetry trace files
- [`scans_annotations()`](https://jameshwade.github.io/scans/reference/scans_annotations.md)
  : Store trajectory annotations
- [`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
  : Explore trajectory diagnostics with the scans app
- [`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)
  : Review Posit Connect traces with the scans app
- [`scans_chat()`](https://jameshwade.github.io/scans/reference/scans_chat.md)
  : Create a querychat-style chatbot for exploring trajectory findings
- [`scans_chat_app()`](https://jameshwade.github.io/scans/reference/scans_chat_app.md)
  : Launch a standalone querychat-style app for trajectory findings
- [`scans_chat_prompts()`](https://jameshwade.github.io/scans/reference/scans_chat_prompts.md)
  : Built-in takeaway prompt presets for scans chat
- [`is_scans_chat()`](https://jameshwade.github.io/scans/reference/is_scans_chat.md)
  : Test whether an object is a ScansChat instance
- [`scans_monitor()`](https://jameshwade.github.io/scans/reference/scans_monitor.md)
  : Run a passive diagnostic check for scheduled jobs and CI
- [`scans_monitor_connect()`](https://jameshwade.github.io/scans/reference/scans_monitor_connect.md)
  : Monitor Posit Connect applications on a schedule
- [`scans_monitor_thresholds()`](https://jameshwade.github.io/scans/reference/scans_monitor_thresholds.md)
  : Configure thresholds for passive trajectory monitoring
- [`scans_tools()`](https://jameshwade.github.io/scans/reference/scans_tools.md)
  : Create tools for exploring retained trajectories

## Saved investigations

- [`investigation_snapshot()`](https://jameshwade.github.io/scans/reference/investigation_snapshot.md)
  : Capture an investigation for saving and reopening
- [`write_investigation()`](https://jameshwade.github.io/scans/reference/investigation_files.md)
  [`read_investigation()`](https://jameshwade.github.io/scans/reference/investigation_files.md)
  : Write or read a saved investigation
- [`investigation_report()`](https://jameshwade.github.io/scans/reference/investigation_report.md)
  [`write_investigation_report()`](https://jameshwade.github.io/scans/reference/investigation_report.md)
  [`format(`*`<scans_investigation_report>`*`)`](https://jameshwade.github.io/scans/reference/investigation_report.md)
  : Report a saved investigation

## Matched comparisons

- [`pair_trajectories()`](https://jameshwade.github.io/scans/reference/pair_trajectories.md)
  : Pair baseline and candidate trajectories on an explicit key
- [`comparison_scorer()`](https://jameshwade.github.io/scans/reference/comparison_scorer.md)
  : Declare what a recorded scorer measures
- [`compare_trajectories()`](https://jameshwade.github.io/scans/reference/compare_trajectories.md)
  : Compare a change on matched cases

## Reviewed examples

- [`review_case()`](https://jameshwade.github.io/scans/reference/review_case.md)
  [`review_decision()`](https://jameshwade.github.io/scans/reference/review_case.md)
  [`review_status()`](https://jameshwade.github.io/scans/reference/review_case.md)
  : Review exact trajectory evidence
- [`review_examples()`](https://jameshwade.github.io/scans/reference/review_examples.md)
  : Select versioned examples from reviewed evidence
- [`review_dataset()`](https://jameshwade.github.io/scans/reference/review_dataset.md)
  : Build explicitly mapped evaluation or optimization data
- [`write_review_examples()`](https://jameshwade.github.io/scans/reference/review_example_files.md)
  [`read_review_examples()`](https://jameshwade.github.io/scans/reference/review_example_files.md)
  : Save or reopen selected review examples
- [`validate_review_examples()`](https://jameshwade.github.io/scans/reference/validate_review_examples.md)
  : Check reviewed scanner targets against retained evidence
- [`validate_scanner()`](https://jameshwade.github.io/scans/reference/validate_scanner.md)
  : Validate a custom scanner against reviewed cases

## Quail AI-SQL engine

- [`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md)
  : Configure a Quail AI-SQL backend

- [`quail_tables()`](https://jameshwade.github.io/scans/reference/quail_tables.md)
  : Export flat relational tables for Quail AI-SQL

- [`quail_query()`](https://jameshwade.github.io/scans/reference/quail_query.md)
  : Execute a hybrid SQL and AI query with Quail

- [`quail_scanner()`](https://jameshwade.github.io/scans/reference/quail_scanner.md)
  : Define a model-backed batch scanner using Quail AI-SQL

- [`triage_trajectories()`](https://jameshwade.github.io/scans/reference/triage_trajectories.md)
  :

  Rank trajectories for review using calibrated Quail `AI.SCORE`
