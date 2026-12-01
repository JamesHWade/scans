# Create a querychat-style chatbot for exploring trajectory findings

`scans_chat()` builds a reusable `ScansChat` object (modeled on
`querychat::QueryChat`) backed by deterministic `scans` tools, `ellmer`,
and `shinychat`. Users ask natural-language questions to explain
findings in detail, inspect underlying events and tool calls, and filter
or focus the dashboard view reactively.

## Usage

``` r
scans_chat(
  x,
  client = NULL,
  id = "scans_chat",
  greeting = NULL,
  extra_instructions = NULL,
  scanners = NULL,
  trajectory_ids = NULL,
  tools = c("update", "query", "explain"),
  prompts = scans_chat_prompts(),
  max_rows = 100L,
  max_chars = 4000L
)
```

## Arguments

- x:

  A
  [TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md)
  or saved
  [`investigation_snapshot()`](https://jameshwade.github.io/scans/reference/investigation_snapshot.md).

- client:

  Model client configuration: a zero-argument function returning an
  ellmer `Chat` (for example `function() ellmer::chat_openai()`), a
  `"provider/model"` string passed lazily to
  [`ellmer::chat()`](https://ellmer.tidyverse.org/reference/chat-any.html),
  or an existing ellmer `Chat` object (cloned per session with clean
  history). When `NULL`, falls back to the `SCANS_CHAT_CLIENT`
  environment variable.

- id:

  Module identifier used to connect `$ui()` / `$sidebar()` and
  `$server()`. Defaults to `"scans_chat"`.

- greeting:

  Optional Markdown greeting shown when the chat opens. Defaults to
  `NULL`, which builds a deterministic, data-aware greeting with
  clickable suggestion prompts tailored to the snapshot's findings.

- extra_instructions:

  Optional extra guidance appended to the system prompt (for example,
  domain terminology or tool conventions for your agent).

- scanners:

  Optional custom scanners: one
  [`scanner()`](https://jameshwade.github.io/scans/reference/scanner.md)
  or a list of them. Must be `NULL` when `x` is a saved investigation.

- trajectory_ids:

  Optional character vector of permitted trajectory IDs. `NULL` permits
  all trajectories in `x`.

- tools:

  Which tool capabilities to enable: any non-empty subset of
  `c("update", "query", "explain")`. `"query"` enables the read-only
  inspection tools from
  [`scans_tools()`](https://jameshwade.github.io/scans/reference/scans_tools.md),
  `"explain"` enables `scans_explain_finding`, and `"update"` enables
  `scans_update_dashboard` and `scans_reset_dashboard`.

- prompts:

  Optional named character vector of pre-written takeaway prompts shown
  as one-click buttons above the chat input. Defaults to
  [`scans_chat_prompts()`](https://jameshwade.github.io/scans/reference/scans_chat_prompts.md).
  Pass `NULL` to hide the quick-prompt bar.

- max_rows:

  Maximum rows returned per tool call, from 1 to 1000.

- max_chars:

  Maximum characters per field before slicing, from 100 to 16000.

## Value

A `ScansChat` R6 object.

## Details

Unlike SQL-based chat components, `scans_chat()` operates directly over
the immutable
[TrajectoryBundle](https://jameshwade.github.io/scans/reference/TrajectoryBundle.md)
or saved
[`investigation_snapshot()`](https://jameshwade.github.io/scans/reference/investigation_snapshot.md)
through bounded, validated tools. It requires no database driver,
preserves scanner assessment coverage and unknown-value semantics, and
returns clickable evidence references back to recorded trajectories and
events.

Creating a `ScansChat` object never calls a model provider. Each Shiny
session clones the configured ellmer client with clean turn history and
session-local reactive state so concurrent users never share
conversation or filter state.

## Methods

The returned `ScansChat` R6 object provides:

- `$sidebar(id = self$id, width = 400, fillable = TRUE, open = "desktop", ...)`:
  Returns a
  [`bslib::sidebar()`](https://rstudio.github.io/bslib/reference/sidebar.html)
  containing the chat interface, suitable for
  [`bslib::page_sidebar()`](https://rstudio.github.io/bslib/reference/page_sidebar.html)
  or
  [`bslib::layout_sidebar()`](https://rstudio.github.io/bslib/reference/sidebar.html).

- `$ui(id = self$id, height = "100%", fill = TRUE, ...)`: Returns the
  chat UI panel without a sidebar wrapper, suitable for cards, tabs, or
  drawers.

- `$server(id = self$id, session = shiny::getDefaultReactiveDomain(), on_update = NULL, on_reset = NULL, on_navigate = NULL)`:
  Initializes the Shiny module server and registers reactive session
  state.

- `$app(...)`: Returns a standalone
  [`shiny::shinyApp()`](https://rdrr.io/pkg/shiny/man/shinyApp.html)
  combining `$sidebar()` with live summary cards, filtered findings and
  trajectory tables, and a focused evidence panel.

- `$trajectories()`, `$findings()`, `$assessments()`, `$measures()`,
  `$trajectory_ids()`: Reactive accessors returning the filtered tibbles
  or trajectory IDs for the current Shiny session.

- `$filter()`, `$title()`, `$focus()`: Reactive accessors returning the
  active structured filter, the chatbot's descriptive view title, and
  the focused trajectory/event reference.

- `$reset()`: Clears active chat filters and resets the view title to
  `NULL`.

- `$ask(prompt, submit = TRUE)`: Sends a prompt (such as a finding
  explanation request) to the chat input.

- `$client()`: Returns the active session's cloned ellmer `Chat` client.

- `$tools()`, `$system_prompt()`, `$greeting()`, `$snapshot()`:
  Non-reactive inspection helpers usable outside Shiny.

## See also

[`scans_chat_app()`](https://jameshwade.github.io/scans/reference/scans_chat_app.md),
[`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md),
[`scans_tools()`](https://jameshwade.github.io/scans/reference/scans_tools.md)

## Examples

``` r
if (
  rlang::is_installed(c("R6", "jsonlite", "digest")) &&
    rlang::is_installed("ellmer", version = "0.5.0")
) {
  bundle <- TrajectoryBundle(
    data.frame(trajectory_id = "run-1", source_type = "manual"),
    data.frame(),
    data.frame()
  )
  sc <- scans_chat(bundle, client = "openai/gpt-4.1")
  sc$snapshot()
  if (interactive()) {
    sc$app()
  }
}
```
