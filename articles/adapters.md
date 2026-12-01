# Adapters and building your own

An adapter snapshots a completed run from one framework into the
`TrajectoryBundle` contract. All adapters share three rules:

- **Post-run and read-only.** An adapter reads a settled value. It never
  calls a provider, replays a tool, or reaches into live objects.
- **No invention.** When the source lacks something the contract can
  express, the adapter records a **loss** naming the field and the
  reason (`unsupported`, `redacted`, `truncated`, or `externalized`)
  rather than filling the gap.
- **Sanitized.** Sensitive named fields in tool arguments, results, and
  metadata are redacted before they enter a bundle, and the redaction is
  itself a loss.

[`as_trajectory()`](https://jameshwade.github.io/scans/reference/as_trajectory.md)
dispatches on the input’s class. Sources that arrive as unclassed lists
or tibbles use an explicit `as_trajectory_*()` function so scans never
guesses what a bare list is.

## ellmer

[`as_trajectory_ellmer()`](https://jameshwade.github.io/scans/reference/as_trajectory_ellmer.md)
converts a completed `Chat` or a list of public turn objects. It is also
the foundation the other adapters reuse for model-visible turns.

``` r

request <- ellmer::ContentToolRequest("call-1", "lookup", list(id = 7L))
turns <- list(
  ellmer::UserTurn("Look up record 7"),
  ellmer::AssistantTurn(list(request)),
  ellmer::UserTurn(list(ellmer::ContentToolResult("found", request = request))),
  ellmer::AssistantTurn("Record 7 was found.")
)
bundle <- as_trajectory(turns)
trajectory_events(bundle)[, c("event_type", "name", "call_id", "status")]
#> # A tibble: 4 × 4
#>   event_type  name   call_id status   
#>   <chr>       <chr>  <chr>   <chr>    
#> 1 content     NA     NA      completed
#> 2 tool_call   lookup call-1  completed
#> 3 tool_result lookup call-1  completed
#> 4 content     NA     NA      completed
```

Text, tool requests and results, thinking, and token usage become
events. Tool results link to their request through `call_id`; an
ambiguous match is left unlinked and reported by the
`ambiguous_tool_correlation` scan rather than guessed.

A shinychat app has no adapter of its own. Convert the `client` that
[`shinychat::chat_server()`](https://posit-dev.github.io/shinychat/r/reference/chat_app.html)
returns, which is the ellmer `Chat` (its `conversation_id` is retained
in `metadata$conversation_id` and as the default `source_id`, matching
[`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)).
When a user edits a message or switches branch, shinychat resets the
client to the active path, so the trajectory holds what the model last
saw and not the turns that were edited away. shinychat 0.5.0 has no
public snapshot of those branches or of the displayed messages, so scans
does not read them; use
[`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
when multi-conversation or edited-branch spans are needed.

## OpenTelemetry GenAI spans

[`as_trajectory_otel()`](https://jameshwade.github.io/scans/reference/as_trajectory_otel.md)
accepts the conversations returned by
[`read_connect_traces()`](https://jameshwade.github.io/scans/reference/read_connect_traces.md)
or
[`read_otel_traces()`](https://jameshwade.github.io/scans/reference/read_otel_traces.md),
or a flat list of spans that it groups itself. The most recent `chat`
span of a conversation carries the whole message history; `execute_tool`
spans add each call’s duration and failure. Non-GenAI span and resource
attributes are kept in trajectory metadata. See
[`vignette("connect")`](https://jameshwade.github.io/scans/articles/connect.md).

## vitals

[`as_trajectory_vitals()`](https://jameshwade.github.io/scans/reference/as_trajectory_vitals.md)
converts an evaluated vitals `Task` or the samples returned by
[`vitals::vitals_log_read()`](https://vitals.tidyverse.org/reference/vitals_log_read.html).
Each sample and epoch becomes a trajectory with a stable identifier, the
solver chat is converted through the ellmer adapter, and scores join as
evaluations:

``` r

bundle <- as_trajectory_vitals(task)
trajectory_evaluations(bundle)

samples <- vitals::vitals_log_read(log_path)
bundle <- as_trajectory_vitals(samples, source_uri = log_path)
```

## Deputy

A completed Deputy result adds run lifecycle events, tool timing, usage,
immutable run context, and delegation identity to its ellmer turns.
Passing a list of results keeps each run as its own trajectory, and a
child is linked through `parent_trajectory_id` only when its parent is
in the same snapshot:

``` r

bundle <- as_trajectory_deputy(list(parent_result, child_result))
trajectory_info(bundle)[, c("trajectory_id", "run_id", "parent_trajectory_id")]
```

Unresolved parent identifiers and missing run identifiers are recorded
as losses.

The result’s `RunEnding` sets the trajectory status and is kept in
`metadata$ending` with one stable set of fields. A run whose answer the
provider cut short (`max_tokens`, `context_window`, or `content_filter`)
still completed, so its status is `"completed"`; check `ending$cut_off`
when a whole answer matters:

``` r

ending <- trajectory_info(bundle)$metadata[[1]]$ending
ending[c("class", "finish_reason", "cut_off")]
```

[`scan_trajectories()`](https://jameshwade.github.io/scans/reference/scan_trajectories.md)
reports such an answer as a `cut_off_answer` finding, and limit wrap-ups
and stops, provider fallbacks, compaction trouble, denied permissions,
and pending approvals as `run_intervention` findings with the event that
recorded them. A delegated subagent’s reported missing evidence or
unresolved work is a `run_intervention` finding on its own trajectory.

[`measure_trajectories()`](https://jameshwade.github.io/scans/reference/measure_trajectories.md)
reports Deputy’s run-level usage and duration, which still count turns
that compaction removed from the result.

A `LeadAgent`’s delegations arrive as disclosed views rather than
results. Read a saved `$export_subagents()` snapshot back through
[`deputy::delegation_history()`](https://jameshwade.github.io/deputy/reference/delegation_history.html),
which checks your `DelegationDisclosure` again, and pass the views
beside the lead result. Each delegation becomes a trajectory linked to
its parent run, including nested delegations:

``` r

history <- deputy::delegation_history(export, requester, disclosure, scope)
bundle <- as_trajectory_deputy(lead_result, delegations = history)
delegation <- trajectory_info(bundle)$metadata[[2]]$delegation
delegation$claims
delegation$manifest[c("provider", "model", "tools")]
```

The views alone also convert, with the lead’s run recorded as an
unresolved parent. Each child keeps its manifest configuration, its
claimed `missing_evidence` and `unresolved_work`, and its artifact
references with their availability; scans never reads a reference. A
transcript that disclosure withheld is a `capture$transcript` loss, and
a tool result that Deputy offloaded keeps only its preview, recorded as
an externalized `contents$value` loss.

## dsprrr

A dsprrr module converts through its public trace exporter; an already
exported trace tibble uses the explicit function because it has no class
of its own:

``` r

bundle <- as_trajectory(program)

traces <- dsprrr::export_traces(program, include_prompts = TRUE, include_outputs = TRUE)
bundle <- as_trajectory_dsprrr(traces)
```

Each trace becomes a trajectory with token, cost, latency, model, and
output context. The program artifact digest is the source identity; it
establishes integrity, not authenticity.

## commons

commons reconstructs conversations and their provenance from
OpenTelemetry traces. Current conversations contain `turns`,
`last_active`, and `user` fields; earlier turn-list results remain
supported. Provenance stays attached to the turns. Read through commons,
then convert the settled value, passing `source_uri` if you want to
record where the traces came from:

``` r

conversations <- commons::trajectory_read("path/to/otel-traces")
bundle <- as_trajectory_commons(conversations, source_uri = "file:///traces")
filter_trajectory_events(bundle, event_type = "commons:provenance")
```

Model-visible turns reuse the ellmer adapter. Activity time remains
trajectory timing. Rounds follow commons’ exchanges, so each
`commons:provenance` event’s `exchange_index` matches the `round_index`
of its turns. Internal reminder turns that commons injects stay in the
transcript, marked with `commons_internal = TRUE` in turn metadata, and
belong to the round they follow. The Connect user is kept in
`metadata$otel$user`, the same slot the OpenTelemetry adapter uses.

Trust tags and citation decisions remain inspectable as
`commons:provenance` events. Missing or conflicting provenance becomes a
loss; scans never infers a stronger trust claim. When a trace omitted
input history or tool results, commons fills the gap with placeholder
turns. scans keeps them and records a `capture$input` or
`capture$tool_result` loss on each, so scans that need a complete
transcript report insufficient evidence.

To find questions worth promoting to a governed measure, register
`scans_tools(bundle)` with a chat. `scans_route_counts` counts exchanges
as Trusted, Cited, Untrusted, or Unclassified (tags A, B, C, or an
absent or conflicting tag) with their denominators. Sources without
provenance, such as plain ellmer chats, count as not applicable.
`scans_route_candidates` ranks tool routes that recur across untrusted
and cited exchanges, such as `describe_table > run_sql > run_r`, and
returns the recorded SQL and R inputs and outputs behind each one.
Captured code is shown, never run. A returned trajectory and its event
ids can be passed to
[`review_case()`](https://jameshwade.github.io/scans/reference/review_case.md)
to record the promotion decision.

## Tempest

Tempest exposes a bounded, deterministic review of a completed STORM or
Co-STORM product. The adapter uses that authoritative projection rather
than re-deriving it:

``` r

review <- tempest::tempest_trajectory_review(result)
bundle <- as_trajectory_tempest(review)
filter_trajectory_events(bundle, event_type = "tempest:join")
```

The adapter accepts Tempest review schema 3. Input selections and their
bounded artifact identity rows remain separate from output publications
and verified acceptance decisions. Input `reported_decision` metadata is
explicitly unverified host provenance; it never establishes
authenticated acceptance. An old acceptance is historical evidence, not
current reuse permission. Omitted input rows are reported as adapter
losses. Reviews using any other schema, including schemas 1 and 2, must
be regenerated with the current Tempest package.

The product is one trajectory. Stage order is authoritative; agent runs,
programs, knowledge, evidence identities, joins, and findings keep their
source order. Prompts, responses, source content, paths, and credentials
are excluded and recorded as losses.

## Build a bundle from your own framework

[`TrajectoryBundle()`](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md)
accepts rectangular data directly. Non-empty tables need only a few
columns; optional canonical columns are filled with typed missing values
and extra columns are kept.

| Table          | Required columns                                         |
|----------------|----------------------------------------------------------|
| `trajectories` | `trajectory_id`, `source_type`                           |
| `turns`        | `trajectory_id`, `turn_id`, `turn_index`, `role`         |
| `events`       | `trajectory_id`, `event_id`, `event_index`, `event_type` |
| `evaluations`  | `trajectory_id`, `evaluation_id`                         |
| `losses`       | `field`, `reason`, `detail`                              |

The scans rely on a handful of event columns: `event_type` values
`tool_call` and `tool_result`, the tool `name`, a `call_id` shared by a
call and its result, the canonical `value` list-column for tool-call
arguments and tool-result payloads, and `status` or `error` for
failures.

``` r

trajectories <- data.frame(
  trajectory_id = "run-1",
  source_type = "my-framework",
  status = "completed"
)

turns <- data.frame(
  trajectory_id = "run-1",
  turn_id = c("turn-1", "turn-2"),
  turn_index = 1:2,
  role = c("assistant", "user")
)

events <- tibble::tibble(
  trajectory_id = "run-1",
  turn_id = c("turn-1", "turn-2", "turn-2"),
  event_id = c("event-1", "event-2", "event-3"),
  event_index = 1:3,
  event_type = c("tool_call", "tool_result", "tool_result"),
  name = "search",
  call_id = c("call-1", "call-1", "call-2"),
  value = list(list(query = "Detroit"), "sunny", NULL),
  status = c("completed", "completed", "failed"),
  error = c(NA, NA, "timeout")
)

losses <- data.frame(
  trajectory_id = "run-1",
  field = "latency",
  reason = "unsupported",
  detail = "The framework does not record per-call latency."
)

bundle <- TrajectoryBundle(trajectories, turns, events, losses = losses)
scan_trajectories(bundle)[, c("severity", "label", "event_ids")]
#> # A tibble: 2 × 3
#>   severity label                 event_ids
#>   <chr>    <chr>                 <list>   
#> 1 warning  Unmatched tool result <chr [1]>
#> 2 error    Event error           <chr [1]>
trajectory_losses(bundle)
#> # A tibble: 1 × 7
#>   trajectory_id turn_id event_id field   reason      detail             metadata
#>   <chr>         <chr>   <chr>    <chr>   <chr>       <chr>              <list>  
#> 1 run-1         NA      NA       latency unsupported The framework doe… <list>
```

Validation errors name the table and column so a new adapter can be
built up incrementally. Once the tables are right, wrap the conversion
in a function and, if your framework’s objects carry a class, register
an
[`as_trajectory()`](https://jameshwade.github.io/scans/reference/as_trajectory.md)
method for it with
[`S7::method()`](https://rconsortium.github.io/S7/reference/method.html).
