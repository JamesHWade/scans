# Launch a standalone querychat-style app for trajectory findings

`scans_chat_app()` is a convenience wrapper around
`scans_chat(...)$app()` that launches a self-contained Shiny app pairing
a `ScansChat` sidebar with reactive findings, trajectory summaries, and
focused evidence details.

## Usage

``` r
scans_chat_app(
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
  max_chars = 4000L,
  ...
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

- ...:

  Additional arguments passed to
  [`shiny::shinyApp()`](https://rdrr.io/pkg/shiny/man/shinyApp.html).

## Value

A [`shiny::shinyApp()`](https://rdrr.io/pkg/shiny/man/shinyApp.html)
object.

## See also

[`scans_chat()`](https://jameshwade.github.io/scans/reference/scans_chat.md),
[`scans_app()`](https://jameshwade.github.io/scans/reference/scans_app.md)

## Examples

``` r
if (
  interactive() &&
    rlang::is_installed(c("R6", "shiny", "bslib", "shinychat", "ellmer"))
) {
  bundle <- TrajectoryBundle(
    data.frame(trajectory_id = "run-1", source_type = "manual"),
    data.frame(),
    data.frame()
  )
  scans_chat_app(bundle, client = "openai/gpt-4.1")
}
```
