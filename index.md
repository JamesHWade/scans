# scans

Inspect completed R agent and chat runs to find failed tools, repeated
requests, and changes in recorded resource use. scans imports the
captured record, returns summaries and diagnostic findings as tibbles,
and opens the same evidence in a Shiny review app. Ordinary inspection
does not call a model or replay the original tools.

Use scans to investigate how a run unfolded. Use outcome evaluations
from vitals to assess the result. Findings identify behavior to review;
an empty findings table does not establish that a run succeeded or was
fully captured.

scans is experimental. Its trajectory contract is stable enough to build
on, but function signatures and finding vocabularies may still change.

## Installation

``` r

pak::pak("JamesHWade/scans")
```

The core analysis layer depends on cli, rlang, S7, tibble, and vctrs.
Adapters and the review app use optional packages that are loaded when
you need them. This development version requires ellmer 0.5.0 and pins a
compatible shinychat revision in `DESCRIPTION`;
[`pak::pak()`](https://pak.r-lib.org/reference/pak.html) resolves these
dependencies. The deputy and commons adapters need deputy 0.0.0.9007 and
commons 0.2.0 or later.

## Try the offline example

Start without a provider account using the bundled support-assistant
example:

``` r

library(scans)
path <- system.file("extdata", "support-investigation.json", package = "scans")
bundle <- as_trajectory_otel(jsonlite::read_json(path))
scan_trajectories(bundle)
measure_trajectories(bundle)
scans_app(list("Support assistant example" = bundle))
```

The [offline
investigation](https://jameshwade.github.io/scans/articles/investigate.html)
walks from three failed order lookups to their exact events, separates
recorded work from conversation elapsed time, and makes incomplete
capture visible. It includes optional-package installation instructions
and a capture table for bringing your own evidence.

After an ellmer chat has run, snapshot it and work entirely from the
completed record:

``` r

library(scans)

bundle <- as_trajectory(chat)

summarize_trajectories(bundle)

findings <- scan_trajectories(bundle)
findings[, c("severity", "label", "explanation", "event_ids")]

scans_app(bundle)
```

[`summarize_trajectories()`](https://jameshwade.github.io/scans/reference/summarize_trajectories.md)
gives one row per trajectory: turns, tool calls, unresolved calls,
failures, token usage, and duration.
[`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md)
runs the deterministic detectors listed by
[`scan_registry()`](https://jameshwade.github.io/scans/reference/scan_registry.md)
and returns one finding per detected pattern. Findings identify their
supporting trajectory, turn, or events.
[`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
opens the same bundle and links findings to that evidence.

Use
[`assess_trajectory_scans()`](https://jameshwade.github.io/scans/reference/assess_trajectory_scans.md)
when an empty finding set needs interpretation:

``` r

result <- assess_trajectory_scans(bundle)
result$assessments[, c("scan", "status", "reason")]
result$findings
```

Each selected scanner reports assessed with or without findings,
insufficient evidence, not applicable, or execution failure for each
trajectory. Requirements, scanner version, settings, capture
limitations, and finding identities travel with the assessment. Missing
tool identities or incomplete arguments cannot become assessed tool
findings. Conclusions cover retained evidence; they do not establish
complete capture or overall success. The app uses this same result in
Scanner assessments and the overview’s Scanner coverage table.

The following runnable example builds a trajectory in which the agent
repeats a tool request after receiving its result:

``` r

first_request <- ellmer::ContentToolRequest(
  "call-weather-1",
  "weather",
  list(city = "Detroit")
)
second_request <- ellmer::ContentToolRequest(
  "call-weather-2",
  "weather",
  list(city = "Detroit")
)

turns <- list(
  ellmer::AssistantTurn(list(first_request)),
  ellmer::UserTurn(list(ellmer::ContentToolResult(
    "Cloudy",
    request = first_request
  ))),
  ellmer::AssistantTurn(list(second_request))
)

bundle <- as_trajectory(turns)
scan_trajectories(bundle)
```

The scan reports both the repeated request and its missing result.

## Save an investigation

Keep the evidence and diagnostic results behind a review, including what
was not captured. Enable the controls with
`scans_app(bundle, investigations = TRUE)` (or the same argument to
[`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)).
Then filter the trajectory list and choose **Save or open** then **Save
visible trajectories**. The download preview explains which retained
content goes into the file. Saving requires the optional `jsonlite` and
`digest` packages.

``` r

saved <- investigation_snapshot(bundle, application = "Support assistant")
write_investigation(saved, "support-review.json")
reopened <- read_investigation("support-review.json")
scans_app(reopened)
```

Opening restores saved analysis without contacting its source or
rerunning scanners. Choose **Apply current scanners** to derive a new
analysis. Files include retained text and tool payloads with existing
redactions; they do not perform additional anonymization. The [saved
investigation
recipe](https://jameshwade.github.io/scans/articles/investigate.html#save-and-reopen-the-evidence)
uses the bundled example and checks the reopened results.

## Review deployed apps on Posit Connect

When Posit Connect’s content observability is enabled, it retains the
OpenTelemetry traces that ellmer emits. scans reads those traces
directly and rebuilds each conversation, including per-call tool timing
and failures:

``` r

conversations <- read_connect_traces("11111111-1111-4111-8111-111111111111")
bundle <- as_trajectory_otel(conversations)
```

To review several deployed applications from one place, deploy the app
in `deploy/connect/` or call
[`scans_app_connect()`](https://jameshwade.github.io/scans/reference/scans_app_connect.md)
from your own `app.R` with a named allow-list of content GUIDs:

``` r

scans_app_connect(c(
  "Support assistant" = "11111111-1111-4111-8111-111111111111",
  "Research assistant" = "22222222-2222-4222-8222-222222222222"
))
```

Each application is read when first selected, shared by every session of
the deployment, and refreshed after thirty minutes or with **Reload
traces**. The producing apps must run with message capture enabled and
set a conversation identifier; the review app reads with its deployment
owner’s Connect API key, so restrict its viewers to people allowed to
see every configured conversation.
[`vignette("connect")`](https://jameshwade.github.io/scans/articles/connect.md)
walks through the setup, the reader’s window and span limits, and the
security model.

## Where runs come from

Adapters normalize completed runs from different frameworks into the
same validated `TrajectoryBundle`.
[`as_trajectory()`](https://jameshwade.github.io/scans/reference/as_trajectory.md)
dispatches on classed inputs; the explicit functions accept unclassed
data.

| Source | Function | What it preserves |
|----|----|----|
| ellmer chats and turns | [`as_trajectory()`](https://jameshwade.github.io/scans/reference/as_trajectory.md), [`as_trajectory_ellmer()`](https://jameshwade.github.io/scans/reference/as_trajectory_ellmer.md) | Messages, tool calls and results, token usage, redacted sensitive fields |
| OpenTelemetry GenAI spans (Posit Connect) | [`read_connect_traces()`](https://jameshwade.github.io/scans/reference/read_connect_traces.md), [`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md) | Whole conversations, tool span timing and failures, user and session attributes |
| vitals evaluations | [`as_trajectory_vitals()`](https://jameshwade.github.io/scans/reference/as_trajectory_vitals.md) | Solver trajectories joined to scores by `trajectory_id` |
| Deputy agent results | [`as_trajectory_deputy()`](https://jameshwade.github.io/scans/reference/as_trajectory_deputy.md) | Run lifecycle, tool timing, delegation between runs |
| dsprrr modules and traces | [`as_trajectory_dsprrr()`](https://jameshwade.github.io/scans/reference/as_trajectory_dsprrr.md) | Semantic turns, metrics, program artifact identity |
| commons conversations | [`as_trajectory_commons()`](https://jameshwade.github.io/scans/reference/as_trajectory_commons.md) | Provenance tags and citation decisions |
| Tempest product reviews | [`as_trajectory_tempest()`](https://jameshwade.github.io/scans/reference/as_trajectory_tempest.md) | Stage order, agent runs, input artifacts, publication decisions, evidence joins |
| Your own rectangular data | [`TrajectoryBundle()`](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md) | Whatever you supply; empty tables are valid |

Every adapter records what it could not carry over as an explicit loss
in
[`trajectory_losses()`](https://jameshwade.github.io/scans/reference/trajectory_accessors.md)
rather than inventing events.
[`vignette("adapters")`](https://jameshwade.github.io/scans/articles/adapters.md)
describes each adapter’s contract and how to build one for another
framework.

## The reviewer workflow

- **Understand the application** in the overview: see recurring finding
  patterns, median and 95th-percentile elapsed time, recorded token
  usage, and evidence coverage for the trajectories matching your
  browser filters. Select a pattern to narrow the list, or open a ranked
  trajectory to inspect its evidence. Unknown measurements stay visible
  as missing; conversation elapsed time may include pauses between user
  messages.
- **Triage** in the app’s left rail: search by identifier, user, model,
  or transcript text; filter by source and status; sort by time,
  findings, or length; step through trajectories with the arrow keys.
- **Diagnose** in the transcript: turns render as chat, tool activity
  collapses into compact rows, and each finding links to the events
  behind it.
- **Choose the scans** that matter for your agent with the scanner
  panel, or in code with
  `scan_trajectories(bundle, scans = c("event_error", "error_chain"))`.
- **Record judgments** by passing a
  [`scans_annotations()`](https://jameshwade.github.io/scans/reference/scans_annotations.md)
  store to the app. Labels and notes append to a JSON-lines log that
  never rewrites earlier records. Earlier judgments remain available to
  your own analysis. See the [Connect
  guide](https://jameshwade.github.io/scans/articles/connect.html) for
  storage and single-process deployment requirements.

Core diagnostics return ordinary tibbles and compose with the base pipe:

``` r

bundle |>
  filter_trajectory_events(role = "assistant", event_type = "tool_call")

bundle |>
  scan_trajectories(scans = "repeated_tool_call")
```

## Ask about retained evidence

The app opens with patterns and a suggested trajectory. Findings link
directly to expanded events; detailed measurements and coverage stay
available on demand. To add a small chat beside the findings, supply a
factory for your chosen ellmer provider:

``` r

scans_app(bundle, chat_factory = function() ellmer::chat_openai())
```

Each question is bound to **This trajectory** or **Filtered
trajectories** and the snapshot visible at submission. Earlier answers
keep their evidence links. Changing scope starts fresh model context.
Chat is session-local, and the configured provider receives only
submitted questions and evidence read through the tools. Use a recent
shinychat with `page_chat_theme()` and `chat_server()$set_client()`.

The same tools work outside the app:

``` r

tools <- scans_tools(bundle, trajectory_ids = trajectory_info(bundle)$trajectory_id[1])
chat <- ellmer::chat_openai()
chat$set_tools(tools)
```

[`scans_tools()`](https://jameshwade.github.io/scans/reference/scans_tools.md)
returns ordinary ellmer tools with bounded pages, evidence identities,
exact R-computed summaries, and explicit missing-data and content
limits. Saved investigations retain their saved findings and settings.
The tools cannot replay agent actions, execute arbitrary code, fetch
sources, or write reviews. See [the tool
reference](https://jameshwade.github.io/scans/reference/scans_tools.html).

## Semantic scanning and triage with Quail AI-SQL

When structural or regex rules miss paraphrases, you can optionally
connect a [Quail](https://fsdatalab.github.io/) AI-SQL backend using
[`quail_backend()`](https://jameshwade.github.io/scans/reference/quail_backend.md),
inspect estimated token budgets first with `dry_run = TRUE`, declare
semantic detectors with
[`quail_scanner()`](https://jameshwade.github.io/scans/reference/quail_scanner.md),
and rank trajectories for review with
[`triage_trajectories()`](https://jameshwade.github.io/scans/reference/triage_trajectories.md).
Capture-loss gating runs locally in R before any remote execution,
compatible scanners fuse into one SQL query, and saved investigations
store `origin = "model"` provenance (`model`, `prompt_hash`, `sql_hash`)
plus verified `char_span` excerpts so
[`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)
stays zero-model and offline at review time. See [Semantic scanning and
triage with Quail
AI-SQL](https://jameshwade.github.io/scans/articles/quail.html) and
`deploy/quail-modal/`.

## Scope

scans is post-run and read-only. It does not execute an agent, replay
tools, or score answer quality. Use
[vitals](https://vitals.tidyverse.org/) to ask “Did the agent succeed?”
and scans to ask “What did it do, what deserves attention, and where is
the evidence?”

Its design is inspired by Meridian Labs’
[inspect_scout](https://meridianlabs-ai.github.io/inspect_scout/). scans
is independently maintained and borrows conventions from tidyverse
packages without being part of the tidyverse.

## Getting help and contributing

See
[SUPPORT.md](https://github.com/JamesHWade/scans/blob/main/.github/SUPPORT.md)
for where to ask questions and
[CONTRIBUTING.md](https://github.com/JamesHWade/scans/blob/main/.github/CONTRIBUTING.md)
for the development workflow. Please note that scans is released with a
[Contributor Code of
Conduct](https://github.com/JamesHWade/scans/blob/main/.github/CODE_OF_CONDUCT.md).
By contributing, you agree to abide by its terms.

### Turn reviews into regression cases

Freeze an investigation, record a decision against exact evidence, and
select explicit examples for scanner validation, vitals evaluation, or
dsprrr prompt optimization. Application targets remain separate from
scanner judgments, and related cases cannot cross development/test
splits. Enable the optional app controls with
`scans_app(bundle, reviews = TRUE)`.

See [Turn a review into an improvement
example](https://jameshwade.github.io/scans/articles/reviewed-examples.html)
for the review/export round trip and an offline recipe that runs public
dsprrr and vitals producers and brings the resulting traces back into
Scans.
