scans_chat_state <- new.env(parent = emptyenv())
scans_chat_state$next_id <- 0L
scans_chat_state$class <- NULL

#' Create a querychat-style chatbot for exploring trajectory findings
#'
#' `scans_chat()` builds a reusable `ScansChat` object (modeled on
#' `querychat::QueryChat`) backed by deterministic `scans` tools, `ellmer`, and
#' `shinychat`. Users ask natural-language questions to explain findings in
#' detail, inspect underlying events and tool calls, and filter or focus the
#' dashboard view reactively.
#'
#' Unlike SQL-based chat components, `scans_chat()` operates directly over the
#' immutable [TrajectoryBundle] or saved [investigation_snapshot()] through
#' bounded, validated tools. It requires no database driver, preserves scanner
#' assessment coverage and unknown-value semantics, and returns clickable
#' evidence references back to recorded trajectories and events.
#'
#' Creating a `ScansChat` object never calls a model provider. Each Shiny
#' session clones the configured ellmer client with clean turn history and
#' session-local reactive state so concurrent users never share conversation or
#' filter state.
#'
#' @section Methods:
#' The returned `ScansChat` R6 object provides:
#' - `$sidebar(id = self$id, width = 400, fillable = TRUE, open = "desktop", ...)`:
#'   Returns a [bslib::sidebar()] containing the chat interface, suitable for
#'   [bslib::page_sidebar()] or [bslib::layout_sidebar()].
#' - `$ui(id = self$id, height = "100%", fill = TRUE, ...)`:
#'   Returns the chat UI panel without a sidebar wrapper, suitable for cards,
#'   tabs, or drawers.
#' - `$server(id = self$id, session = shiny::getDefaultReactiveDomain(), on_update = NULL, on_reset = NULL, on_navigate = NULL)`:
#'   Initializes the Shiny module server and registers reactive session state.
#' - `$app(...)`:
#'   Returns a standalone [shiny::shinyApp()] combining `$sidebar()` with live
#'   summary cards, filtered findings and trajectory tables, and a focused
#'   evidence panel.
#' - `$trajectories()`, `$findings()`, `$assessments()`, `$measures()`,
#'   `$trajectory_ids()`:
#'   Reactive accessors returning the filtered tibbles or trajectory IDs for
#'   the current Shiny session.
#' - `$filter()`, `$title()`, `$focus()`:
#'   Reactive accessors returning the active structured filter, the chatbot's
#'   descriptive view title, and the focused trajectory/event reference.
#' - `$reset()`:
#'   Clears active chat filters and resets the view title to `NULL`.
#' - `$ask(prompt, submit = TRUE)`:
#'   Sends a prompt (such as a finding explanation request) to the chat input.
#' - `$client()`:
#'   Returns the active session's cloned ellmer `Chat` client.
#' - `$tools()`, `$system_prompt()`, `$greeting()`, `$snapshot()`:
#'   Non-reactive inspection helpers usable outside Shiny.
#'
#' @param x A [TrajectoryBundle] or saved [investigation_snapshot()].
#' @param client Model client configuration: a zero-argument function returning
#'   an ellmer `Chat` (for example `function() ellmer::chat_openai()`), a
#'   `"provider/model"` string passed lazily to `ellmer::chat()`, or an
#'   existing ellmer `Chat` object (cloned per session with clean history).
#'   When `NULL`, falls back to the `SCANS_CHAT_CLIENT` environment variable.
#' @param id Module identifier used to connect `$ui()` / `$sidebar()` and
#'   `$server()`. Defaults to `"scans_chat"`.
#' @param greeting Optional Markdown greeting shown when the chat opens.
#'   Defaults to `NULL`, which builds a deterministic, data-aware greeting with
#'   clickable suggestion prompts tailored to the snapshot's findings.
#' @param extra_instructions Optional extra guidance appended to the system
#'   prompt (for example, domain terminology or tool conventions for your
#'   agent).
#' @param scanners Optional custom scanners: one [scanner()] or a list of them.
#'   Must be `NULL` when `x` is a saved investigation.
#' @param trajectory_ids Optional character vector of permitted trajectory IDs.
#'   `NULL` permits all trajectories in `x`.
#' @param tools Which tool capabilities to enable: any non-empty subset of
#'   `c("update", "query", "explain")`. `"query"` enables the read-only
#'   inspection tools from [scans_tools()], `"explain"` enables
#'   `scans_explain_finding`, and `"update"` enables `scans_update_dashboard`
#'   and `scans_reset_dashboard`.
#' @param prompts Optional named character vector of pre-written takeaway
#'   prompts shown as one-click buttons above the chat input. Defaults to
#'   [scans_chat_prompts()]. Pass `NULL` to hide the quick-prompt bar.
#' @param max_rows Maximum rows returned per tool call, from 1 to 1000.
#' @param max_chars Maximum characters per field before slicing, from 100 to
#'   16000.
#'
#' @returns A `ScansChat` R6 object.
#' @seealso [scans_chat_app()], [scans_app()], [scans_tools()]
#' @export
#' @examples
#' if (
#'   rlang::is_installed(c("R6", "jsonlite", "digest")) &&
#'     rlang::is_installed("ellmer", version = "0.5.0")
#' ) {
#'   bundle <- TrajectoryBundle(
#'     data.frame(trajectory_id = "run-1", source_type = "manual"),
#'     data.frame(),
#'     data.frame()
#'   )
#'   sc <- scans_chat(bundle, client = "openai/gpt-4.1")
#'   sc$snapshot()
#'   if (interactive()) {
#'     sc$app()
#'   }
#' }
scans_chat <- function(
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
) {
  rlang::check_installed(c("R6", "jsonlite", "digest"))
  ellmer_check_installed(version = "0.5.0")
  if (!rlang::is_string(id) || !nzchar(trimws(id))) {
    scans_abort(
      "{.arg id} must be a single non-empty string.",
      class = "scans_error_chat_input"
    )
  }
  if (!is.null(greeting) && !rlang::is_string(greeting)) {
    scans_abort(
      "{.arg greeting} must be a single string or {.code NULL}.",
      class = "scans_error_chat_input"
    )
  }
  if (!is.null(extra_instructions) && !rlang::is_string(extra_instructions)) {
    scans_abort(
      "{.arg extra_instructions} must be a single string or {.code NULL}.",
      class = "scans_error_chat_input"
    )
  }
  tools <- rlang::arg_match(
    tools,
    c("update", "query", "explain"),
    multiple = TRUE
  )
  prompts <- scans_chat_check_prompts(prompts)
  scans_tools_integer(max_rows, "max_rows", 1L, 1000L)
  scans_tools_integer(max_chars, "max_chars", 100L, 16000L)

  factory <- scans_chat_resolve_client(client)
  context <- scans_tools_context(x, trajectory_ids, scanners)
  scans_chat_class()$new(
    context = context,
    factory = factory,
    id = trimws(id),
    greeting = greeting,
    extra_instructions = extra_instructions,
    tools = tools,
    prompts = prompts,
    max_rows = as.integer(max_rows),
    max_chars = as.integer(max_chars)
  )
}

#' Launch a standalone querychat-style app for trajectory findings
#'
#' `scans_chat_app()` is a convenience wrapper around `scans_chat(...)$app()`
#' that launches a self-contained Shiny app pairing a `ScansChat` sidebar with
#' reactive findings, trajectory summaries, and focused evidence details.
#'
#' @inheritParams scans_chat
#' @param ... Additional arguments passed to [shiny::shinyApp()].
#' @returns A [shiny::shinyApp()] object.
#' @seealso [scans_chat()], [scans_app()]
#' @export
#' @examples
#' if (
#'   interactive() &&
#'     rlang::is_installed(c("R6", "shiny", "bslib", "shinychat", "ellmer"))
#' ) {
#'   bundle <- TrajectoryBundle(
#'     data.frame(trajectory_id = "run-1", source_type = "manual"),
#'     data.frame(),
#'     data.frame()
#'   )
#'   scans_chat_app(bundle, client = "openai/gpt-4.1")
#' }
scans_chat_app <- function(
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
) {
  sc <- scans_chat(
    x = x,
    client = client,
    id = id,
    greeting = greeting,
    extra_instructions = extra_instructions,
    scanners = scanners,
    trajectory_ids = trajectory_ids,
    tools = tools,
    prompts = prompts,
    max_rows = max_rows,
    max_chars = max_chars
  )
  sc$app(...)
}

#' Test whether an object is a ScansChat instance
#'
#' @param x An R object.
#' @returns `TRUE` if `x` inherits from `"ScansChat"`, `FALSE` otherwise.
#' @export
is_scans_chat <- function(x) {
  inherits(x, "ScansChat")
}

scans_chat_resolve_client <- function(client, call = rlang::caller_env()) {
  if (is.null(client)) {
    env_client <- trimws(Sys.getenv("SCANS_CHAT_CLIENT", unset = ""))
    if (nzchar(env_client)) {
      client <- env_client
    } else {
      scans_abort(
        c(
          "{.arg client} must be supplied to {.fn scans_chat}.",
          "i" = "Pass a zero-argument function like {.code function() ellmer::chat_openai()}, a {.val provider/model} string, or an ellmer {.cls Chat} object.",
          "i" = "Or set the {.envvar SCANS_CHAT_CLIENT} environment variable."
        ),
        class = "scans_error_chat_client",
        call = call
      )
    }
  }
  if (is.function(client)) {
    scans_app_check_loader(client, "client", call)
    return(client)
  }
  if (inherits(client, "Chat")) {
    template <- client
    return(function() {
      template$clone(deep = TRUE)
    })
  }
  if (rlang::is_string(client) && nzchar(trimws(client))) {
    spec <- trimws(client)
    return(function() {
      if (!exists("chat", envir = asNamespace("ellmer"), inherits = FALSE)) {
        scans_abort(
          "String {.arg client} specs require {.pkg ellmer} with {.fn ellmer::chat}.",
          class = "scans_error_chat_client"
        )
      }
      ellmer::chat(spec)
    })
  }
  scans_abort(
    c(
      "{.arg client} must be a zero-argument function returning an ellmer {.cls Chat}, a {.val provider/model} string, or an ellmer {.cls Chat} object.",
      "x" = "It is {.obj_type_friendly {client}}."
    ),
    class = "scans_error_chat_client",
    call = call
  )
}

scans_chat_build_tools <- function(
  context,
  tool_groups = c("update", "query", "explain"),
  max_rows = 100L,
  max_chars = 4000L,
  on_update = NULL,
  on_reset = NULL,
  on_evidence = NULL
) {
  out <- list()
  if ("query" %in% tool_groups || "explain" %in% tool_groups) {
    built <- scans_tools_build(
      context,
      max_rows = max_rows,
      max_chars = max_chars,
      on_evidence = on_evidence
    )
    if ("query" %in% tool_groups) {
      query_names <- setdiff(names(built), "scans_explain_finding")
      out <- c(out, built[query_names])
    }
    if (
      "explain" %in% tool_groups && "scans_explain_finding" %in% names(built)
    ) {
      out <- c(out, built["scans_explain_finding"])
    }
  }
  if ("update" %in% tool_groups) {
    out <- c(
      out,
      scans_chat_dashboard_tools(
        context,
        on_update = on_update,
        on_reset = on_reset,
        on_evidence = on_evidence,
        max_chars = max_chars
      )
    )
  }
  out
}

scans_chat_evidence_script <- function() {
  htmltools::singleton(htmltools::tags$script(htmltools::HTML(
    paste(
      "(function () {",
      "  if (window.__scansChatBound) return;",
      "  window.__scansChatBound = true;",
      "  document.addEventListener('click', function (event) {",
      "    var link = event.target.closest('a[href^=\"#scans-evidence=\"]');",
      "    if (link) {",
      "      var root = link.closest('[data-scans-chat-evidence-input]');",
      "      if (root && window.Shiny) {",
      "        event.preventDefault();",
      "        event.stopPropagation();",
      "        Shiny.setInputValue(",
      "          root.dataset.scansChatEvidenceInput,",
      "          link.getAttribute('href').slice(16),",
      "          { priority: 'event' }",
      "        );",
      "      }",
      "      return;",
      "    }",
      "    var preset = event.target.closest('[data-scans-chat-prompt-input]');",
      "    if (preset && window.Shiny) {",
      "      event.preventDefault();",
      "      Shiny.setInputValue(",
      "        preset.dataset.scansChatPromptInput,",
      "        {",
      "          label: preset.dataset.scansChatPromptLabel || null,",
      "          nonce: Date.now()",
      "        },",
      "        { priority: 'event' }",
      "      );",
      "      return;",
      "    }",
      "    var explain = event.target.closest('[data-scans-chat-explain-input]');",
      "    if (explain && window.Shiny) {",
      "      event.preventDefault();",
      "      Shiny.setInputValue(",
      "        explain.dataset.scansChatExplainInput,",
      "        {",
      "          finding_id: explain.dataset.scansChatFindingId || null,",
      "          label: explain.dataset.scansChatFindingLabel || null,",
      "          nonce: Date.now()",
      "        },",
      "        { priority: 'event' }",
      "      );",
      "    }",
      "  }, true);",
      "})();",
      sep = "\n"
    )
  )))
}

scans_chat_class <- function() {
  if (!is.null(scans_chat_state$class)) {
    return(scans_chat_state$class)
  }
  rlang::check_installed("R6")
  # Silence R CMD check codetools notes for R6's dynamic self/private bindings.
  self <- NULL
  private <- NULL
  scans_chat_state$class <- R6::R6Class(
    "ScansChat",
    public = list(
      id = NULL,

      initialize = function(
        context,
        factory,
        id = "scans_chat",
        greeting = NULL,
        extra_instructions = NULL,
        tools = c("update", "query", "explain"),
        prompts = scans_chat_prompts(),
        max_rows = 100L,
        max_chars = 4000L
      ) {
        scans_chat_state$next_id <- scans_chat_state$next_id + 1L
        self$id <- id
        private$instance_key <- paste0("scans_chat_", scans_chat_state$next_id)
        private$context <- context
        private$factory <- factory
        private$custom_greeting <- greeting
        private$extra_instructions <- extra_instructions
        private$tool_groups <- tools
        private$prompts <- prompts
        private$max_rows <- max_rows
        private$max_chars <- max_chars
      },

      ui = function(id = self$id, height = "100%", fill = TRUE, ...) {
        scans_app_check_packages()
        ns <- shiny::NS(id)
        allow_update <- "update" %in% private$tool_groups
        presets <- private$prompts
        htmltools::tagList(
          scans_chat_evidence_script(),
          htmltools::div(
            class = "scans-chat-root d-flex flex-column",
            style = if (isTRUE(fill)) {
              paste0(
                "height: ",
                htmltools::validateCssUnit(height),
                "; min-height: 0; gap: 0.45rem;"
              )
            } else {
              "gap: 0.45rem;"
            },
            `data-scans-chat-evidence-input` = ns("evidence"),
            if (allow_update) {
              shiny::uiOutput(ns("filter_banner"))
            },
            htmltools::div(
              class = "text-body-secondary small",
              shiny::textOutput(ns("model"), inline = TRUE)
            ),
            if (length(presets) > 0L) {
              htmltools::div(
                class = "d-flex flex-wrap align-items-center gap-1",
                role = "group",
                `aria-label` = "Takeaway prompts",
                lapply(names(presets), function(label) {
                  htmltools::tags$button(
                    type = "button",
                    class = "btn btn-sm btn-outline-secondary rounded-pill py-0 px-2",
                    style = "font-size: 0.76rem;",
                    title = presets[[label]],
                    `data-scans-chat-prompt-input` = ns("preset"),
                    `data-scans-chat-prompt-label` = label,
                    label
                  )
                })
              )
            },
            htmltools::div(
              class = "flex-grow-1 d-flex flex-column",
              style = "min-height: 0;",
              shiny::uiOutput(
                ns("body"),
                class = "flex-grow-1 d-flex flex-column",
                style = "min-height: 0;"
              )
            )
          )
        )
      },

      sidebar = function(
        id = self$id,
        width = 400,
        fillable = TRUE,
        open = "desktop",
        title = "Ask scans",
        ...
      ) {
        scans_app_check_packages()
        bslib::sidebar(
          title = title,
          width = width,
          fillable = fillable,
          open = open,
          self$ui(id = id, fill = fillable),
          ...
        )
      },

      server = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain(),
        on_update = NULL,
        on_reset = NULL,
        on_navigate = NULL
      ) {
        scans_app_check_packages()
        if (!"history" %in% names(formals(shinychat::chat_server))) {
          scans_abort(
            "ScansChat requires a version of shinychat with session-local chat history controls. Update shinychat.",
            class = "scans_error_app_chat"
          )
        }
        context <- private$context
        factory <- private$factory
        tool_groups <- private$tool_groups
        max_rows <- private$max_rows
        max_chars <- private$max_chars
        greeting_text <- self$greeting()
        prompt_text <- self$system_prompt()
        session_key <- private$session_key(id)

        shiny::moduleServer(
          id,
          function(input, output, session) {
            filter_val <- shiny::reactiveVal(scans_chat_empty_filter())
            title_val <- shiny::reactiveVal(NULL)
            focus_val <- shiny::reactiveVal(NULL)
            references <- new.env(parent = emptyenv())

            matched <- shiny::reactive({
              scans_chat_filter_apply(context, filter_val())
            })
            trajectories_rx <- shiny::reactive({
              idx <- matched()$indices
              cols <- setdiff(names(context$data$records), c("search", "index"))
              rows <- context$data$records[idx, cols, drop = FALSE]
              rows$assessed <- cohort_assessed(context$data, rows$trajectory_id)
              rows
            })
            findings_rx <- shiny::reactive({
              tids <- matched()$trajectory_ids
              context$data$findings[
                context$data$findings$trajectory_id %in% tids,
                ,
                drop = FALSE
              ]
            })
            assessments_rx <- shiny::reactive({
              tids <- matched()$trajectory_ids
              context$data$assessments[
                context$data$assessments$trajectory_id %in% tids,
                ,
                drop = FALSE
              ]
            })
            measures_rx <- shiny::reactive({
              tids <- matched()$trajectory_ids
              context$data$measures[
                context$data$measures$trajectory_id %in% tids,
                ,
                drop = FALSE
              ]
            })
            trajectory_ids_rx <- shiny::reactive({
              matched()$trajectory_ids
            })

            reset_fn <- function() {
              filter_val(scans_chat_empty_filter())
              title_val(NULL)
              focus_val(NULL)
              if (is.function(on_reset)) {
                on_reset()
              }
              invisible(NULL)
            }

            handle_update <- function(filter, title, focus, matched_info) {
              filter_val(filter)
              title_val(title)
              if (!is.null(focus)) {
                focus_val(focus)
              }
              if (is.function(on_update)) {
                on_update(
                  filter = filter,
                  title = title,
                  focus = focus,
                  matched = matched_info
                )
              }
              invisible(NULL)
            }

            register_refs <- function(refs) {
              lapply(refs, function(ref) {
                assign(ref$key, ref, envir = references)
                ref$url <- paste0("#scans-evidence=", ref$key)
                ref
              })
            }

            base <- tryCatch(scans_app_chat_client(factory), error = identity)
            mod <- NULL
            if (inherits(base, "error")) {
              output$body <- shiny::renderUI(scans_app_empty_ui(
                "Chat could not initialize. Check the client and provider configuration."
              ))
              output$model <- shiny::renderText("")
            } else {
              client <- base$clone(deep = TRUE)
              existing_prompt <- trimws(base$get_system_prompt() %||% "")
              client$set_system_prompt(
                if (nzchar(existing_prompt)) {
                  paste(existing_prompt, prompt_text, sep = "\n\n")
                } else {
                  prompt_text
                }
              )
              client$set_tools(scans_chat_build_tools(
                context = context,
                tool_groups = tool_groups,
                max_rows = max_rows,
                max_chars = max_chars,
                on_update = handle_update,
                on_reset = reset_fn,
                on_evidence = register_refs
              ))

              output$body <- shiny::renderUI(
                shinychat::chat_ui(
                  session$ns("chat"),
                  greeting = greeting_text,
                  width = "100%",
                  height = "100%",
                  placeholder = "Ask about findings, or filter trajectories\u2026",
                  show_history = FALSE,
                  allow_attachments = FALSE,
                  enable_cancel = TRUE,
                  footer = "Answers use retained evidence. Interpretations can be mistaken."
                )
              )
              output$model <- shiny::renderText(paste(
                sub("^(.*::)?Provider", "", class(base$get_provider())[[1L]]),
                base$get_model(),
                "\u00b7 Session only"
              ))

              mod <- shinychat::chat_server(
                "chat",
                client,
                history = FALSE,
                session = session
              )
              shiny::observe({
                err <- mod$last_error()
                if (!is.null(err)) {
                  shiny::showNotification(
                    "Chat could not complete the response. You can still inspect the recorded evidence.",
                    type = "error",
                    session = session
                  )
                }
              })
            }

            output$filter_banner <- shiny::renderUI({
              active_title <- title_val()
              active_filter <- filter_val()
              if (
                is.null(active_title) &&
                  scans_chat_is_empty_filter(active_filter)
              ) {
                return(NULL)
              }
              labels <- scans_chat_filter_labels(active_filter)
              htmltools::div(
                class = "alert alert-light border py-2 px-2 mb-0 d-flex align-items-start justify-content-between gap-2 small",
                role = "status",
                htmltools::div(
                  htmltools::tags$strong(active_title %||% "Filtered view"),
                  if (length(labels)) {
                    htmltools::div(
                      class = "text-body-secondary",
                      paste(unname(labels), collapse = " \u00b7 ")
                    )
                  }
                ),
                shiny::actionLink(
                  session$ns("reset_filter"),
                  "Reset",
                  class = "text-nowrap small"
                )
              )
            })

            shiny::observeEvent(input$reset_filter, {
              reset_fn()
            })

            shiny::observeEvent(input$evidence, {
              key <- input$evidence
              if (
                !rlang::is_string(key) ||
                  !exists(key, references, inherits = FALSE)
              ) {
                shiny::showNotification(
                  "This evidence reference was not returned by a scans tool.",
                  type = "error",
                  session = session
                )
                return()
              }
              ref <- get(key, references, inherits = FALSE)
              focus_val(ref)
              if (is.function(on_navigate)) {
                on_navigate(ref)
              }
            })

            ask_fn <- function(prompt, submit = TRUE) {
              scans_tools_string(prompt, "prompt")
              rlang::check_bool(submit)
              if (is.null(mod)) {
                return(invisible(NULL))
              }
              if (is.function(mod$update_user_input)) {
                mod$update_user_input(value = prompt, submit = submit)
              } else {
                shinychat::update_chat_user_input(
                  "chat",
                  value = prompt,
                  submit = submit,
                  session = session
                )
              }
              invisible(prompt)
            }

            shiny::observeEvent(input$preset, {
              label <- input$preset$label
              if (
                scans_app_has_string(label) &&
                  label %in% names(private$prompts)
              ) {
                ask_fn(private$prompts[[label]], submit = TRUE)
              }
            })

            handle <- list(
              trajectories = trajectories_rx,
              findings = findings_rx,
              assessments = assessments_rx,
              measures = measures_rx,
              trajectory_ids = trajectory_ids_rx,
              filter = shiny::reactive(filter_val()),
              title = shiny::reactive(title_val()),
              focus = shiny::reactive(focus_val()),
              clear_focus = function() {
                focus_val(NULL)
                invisible(NULL)
              },
              reset = reset_fn,
              ask = ask_fn,
              client = function() if (is.null(mod)) NULL else mod$client,
              module = mod,
              references = references
            )
            session$userData[[session_key]] <- handle
            handle
          },
          session = session
        )
      },

      trajectories = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$trajectories()
      },

      findings = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$findings()
      },

      assessments = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$assessments()
      },

      measures = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$measures()
      },

      trajectory_ids = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$trajectory_ids()
      },

      filter = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$filter()
      },

      title = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$title()
      },

      focus = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$focus()
      },

      reset = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$reset()
      },

      ask = function(
        prompt,
        submit = TRUE,
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$ask(prompt, submit = submit)
      },

      client = function(
        id = self$id,
        session = shiny::getDefaultReactiveDomain()
      ) {
        private$session_handle(id, session)$client()
      },

      tools = function() {
        scans_chat_build_tools(
          context = private$context,
          tool_groups = private$tool_groups,
          max_rows = private$max_rows,
          max_chars = private$max_chars
        )
      },

      system_prompt = function() {
        scans_chat_prompt(
          context = private$context,
          extra_instructions = private$extra_instructions,
          allow_update = "update" %in% private$tool_groups,
          allow_explain = "explain" %in% private$tool_groups
        )
      },

      greeting = function() {
        if (!is.null(private$custom_greeting)) {
          return(private$custom_greeting)
        }
        scans_chat_greeting(
          context = private$context,
          allow_update = "update" %in% private$tool_groups
        )
      },

      snapshot = function() {
        matched <- scans_chat_filter_apply(
          private$context,
          scans_chat_empty_filter()
        )
        list(
          snapshot_id = private$context$snapshot_id,
          revision_id = private$context$revision_id,
          analysis_source = private$context$analysis_source,
          n_trajectories = matched$n_trajectories,
          n_assessed = matched$n_assessed,
          n_with_findings = matched$n_with_findings,
          n_findings = matched$n_findings
        )
      },

      app = function(...) {
        scans_app_check_packages()
        chat_obj <- self
        context <- private$context
        total_n <- length(context$ids)

        ui <- bslib::page_sidebar(
          window_title = "scans chat",
          title = "scans findings explorer",
          theme = shinychat::page_chat_theme(
            primary = "#0d6efd",
            fg = "#171c32",
            bg = "#ffffff",
            `primary-bg-subtle` = "#edf5ff",
            `body-tertiary-bg` = "#f4f6f9",
            `body-secondary-color` = "#667085",
            `border-color` = "#dfe4ed",
            `border-radius` = "0.4rem"
          ),
          sidebar = chat_obj$sidebar(width = 420),
          htmltools::div(
            class = "d-flex align-items-center justify-content-between gap-2 mb-3",
            shiny::uiOutput("scans_chat_view_header"),
            shiny::uiOutput("scans_chat_reset_btn")
          ),
          shiny::uiOutput("scans_chat_summary_boxes"),
          shiny::uiOutput("scans_chat_focus_card"),
          bslib::navset_card_underline(
            bslib::nav_panel(
              "Findings",
              shiny::uiOutput("scans_chat_findings_table")
            ),
            bslib::nav_panel(
              "Trajectories",
              shiny::uiOutput("scans_chat_trajectories_table")
            )
          )
        )

        server <- function(input, output, session) {
          chat_obj$server()

          output$scans_chat_view_header <- shiny::renderUI({
            title <- chat_obj$title() %||% "All trajectories"
            labels <- scans_chat_filter_labels(chat_obj$filter())
            htmltools::div(
              htmltools::tags$h4(class = "mb-0", title),
              if (length(labels)) {
                htmltools::tags$small(
                  class = "text-body-secondary",
                  paste(unname(labels), collapse = " \u00b7 ")
                )
              }
            )
          })

          output$scans_chat_reset_btn <- shiny::renderUI({
            if (
              is.null(chat_obj$title()) &&
                scans_chat_is_empty_filter(chat_obj$filter())
            ) {
              return(NULL)
            }
            shiny::actionButton(
              "scans_chat_reset_main",
              "Reset filter",
              class = "btn-sm btn-outline-secondary"
            )
          })

          shiny::observeEvent(input$scans_chat_reset_main, {
            chat_obj$reset()
          })

          shiny::observeEvent(input$scans_chat_explain_finding, {
            req_info <- input$scans_chat_explain_finding
            fid <- req_info$finding_id
            if (!scans_app_has_string(fid)) {
              return()
            }
            label <- req_info$label
            prompt <- if (scans_app_has_string(label)) {
              sprintf(
                "Explain finding \"%s\" (%s) in detail, including the recorded events, tool inputs/outputs, surrounding context, and limitations.",
                label,
                fid
              )
            } else {
              sprintf(
                "Explain finding %s in detail, including the recorded events, tool inputs/outputs, surrounding context, and limitations.",
                fid
              )
            }
            chat_obj$ask(prompt, submit = TRUE)
          })

          output$scans_chat_summary_boxes <- shiny::renderUI({
            trajs <- chat_obj$trajectories()
            fnd <- chat_obj$findings()
            n_view <- nrow(trajs)
            n_assessed <- sum(trajs$assessed)
            n_with <- sum(trajs$n_findings > 0L)
            n_patterns <- length(unique(fnd$scan))
            timed <- trajs$elapsed[!is.na(trajs$elapsed)]
            med_elapsed <- if (length(timed)) {
              scans_app_seconds(stats::median(timed))
            } else {
              "Unknown"
            }
            bslib::layout_columns(
              col_widths = c(3, 3, 3, 3),
              class = "mb-3",
              bslib::value_box(
                title = "Trajectories",
                value = scans_app_count(n_view),
                htmltools::tags$p(
                  class = "mb-0 small text-body-secondary",
                  sprintf("of %s in scope", scans_app_count(total_n))
                )
              ),
              bslib::value_box(
                title = "With findings",
                value = scans_app_count(n_with),
                htmltools::tags$p(
                  class = "mb-0 small text-body-secondary",
                  sprintf("of %s assessed", scans_app_count(n_assessed))
                )
              ),
              bslib::value_box(
                title = "Findings",
                value = scans_app_count(nrow(fnd)),
                htmltools::tags$p(
                  class = "mb-0 small text-body-secondary",
                  sprintf(
                    "across %d %s",
                    n_patterns,
                    if (n_patterns == 1L) "pattern" else "patterns"
                  )
                )
              ),
              bslib::value_box(
                title = "Median elapsed",
                value = med_elapsed,
                htmltools::tags$p(
                  class = "mb-0 small text-body-secondary",
                  sprintf(
                    "timed for %s of %s",
                    scans_app_count(length(timed)),
                    scans_app_count(n_view)
                  )
                )
              )
            )
          })

          output$scans_chat_focus_card <- shiny::renderUI({
            ref <- chat_obj$focus()
            if (is.null(ref) || !scans_app_has_string(ref$trajectory_id)) {
              return(NULL)
            }
            tid <- ref$trajectory_id
            ev_block <- NULL
            if (scans_app_has_string(ref$event_id)) {
              ev <- context$data$events[
                context$data$events$event_id == ref$event_id,
                ,
                drop = FALSE
              ]
              if (nrow(ev) > 0L) {
                ev_block <- htmltools::div(
                  class = "mt-2 small",
                  htmltools::tags$strong(sprintf(
                    "Event %d (%s%s)",
                    ev$event_index[[1L]],
                    scans_app_first_string(ev$name[[1L]], ev$event_type[[1L]]),
                    if (scans_app_has_string(ev$status[[1L]])) {
                      paste0(" \u00b7 ", ev$status[[1L]])
                    } else {
                      ""
                    }
                  )),
                  if (scans_app_has_string(ev$error[[1L]])) {
                    htmltools::tags$p(
                      class = "text-danger mb-1",
                      ev$error[[1L]]
                    )
                  },
                  if (scans_app_has_string(ev$text[[1L]])) {
                    htmltools::tags$p(
                      class = "mb-0",
                      scans_app_truncate(ev$text[[1L]], 400L)
                    )
                  }
                )
              }
            }
            bslib::card(
              class = "mb-3 border-primary",
              bslib::card_header(
                class = "d-flex justify-content-between align-items-center",
                paste("Focused evidence:", tid),
                shiny::actionLink("scans_chat_clear_focus", "Dismiss")
              ),
              bslib::card_body(
                ev_block %||%
                  htmltools::tags$p(
                    class = "mb-0 small text-body-secondary",
                    sprintf(
                      "Trajectory %s is focused. Ask the chatbot to walk through its events or findings.",
                      tid
                    )
                  )
              )
            )
          })

          shiny::observeEvent(input$scans_chat_clear_focus, {
            private$session_handle(chat_obj$id, session)$clear_focus()
          })

          output$scans_chat_findings_table <- shiny::renderUI({
            fnd <- chat_obj$findings()
            if (nrow(fnd) == 0L) {
              return(htmltools::tags$p(
                class = "text-body-secondary mb-0",
                "No findings match the current view. Remember: no findings is not proof of success."
              ))
            }
            shown <- utils::head(fnd, 100L)
            htmltools::div(
              class = "table-responsive",
              htmltools::tags$table(
                class = "table table-sm align-middle mb-0",
                htmltools::tags$thead(htmltools::tags$tr(
                  htmltools::tags$th("Severity"),
                  htmltools::tags$th("Scan"),
                  htmltools::tags$th("Trajectory"),
                  htmltools::tags$th("Explanation"),
                  htmltools::tags$th("")
                )),
                htmltools::tags$tbody(lapply(seq_len(nrow(shown)), function(i) {
                  row <- shown[i, , drop = FALSE]
                  label <- scans_app_first_string(
                    row$label[[1L]],
                    row$scan[[1L]]
                  )
                  sev <- tolower(row$severity[[1L]] %||% "info")
                  badge_class <- switch(
                    sev,
                    error = "badge text-bg-danger",
                    warning = "badge text-bg-warning",
                    "badge text-bg-secondary"
                  )
                  htmltools::tags$tr(
                    htmltools::tags$td(htmltools::tags$span(
                      class = badge_class,
                      scans_app_title_case(sev)
                    )),
                    htmltools::tags$td(htmltools::tags$strong(label)),
                    htmltools::tags$td(htmltools::tags$code(
                      row$trajectory_id[[1L]]
                    )),
                    htmltools::tags$td(row$explanation[[1L]] %||% ""),
                    htmltools::tags$td(
                      htmltools::tags$button(
                        type = "button",
                        class = "btn btn-sm btn-outline-primary text-nowrap",
                        `data-scans-chat-explain-input` = "scans_chat_explain_finding",
                        `data-scans-chat-finding-id` = row$finding_id[[1L]],
                        `data-scans-chat-finding-label` = label,
                        "Explain"
                      )
                    )
                  )
                }))
              )
            )
          })

          output$scans_chat_trajectories_table <- shiny::renderUI({
            trajs <- chat_obj$trajectories()
            if (nrow(trajs) == 0L) {
              return(htmltools::tags$p(
                class = "text-body-secondary mb-0",
                "No trajectories match the current filter."
              ))
            }
            shown <- utils::head(trajs, 100L)
            htmltools::div(
              class = "table-responsive",
              htmltools::tags$table(
                class = "table table-sm align-middle mb-0",
                htmltools::tags$thead(htmltools::tags$tr(
                  htmltools::tags$th("Trajectory"),
                  htmltools::tags$th("Status"),
                  htmltools::tags$th("Turns"),
                  htmltools::tags$th("Events"),
                  htmltools::tags$th("Findings"),
                  htmltools::tags$th("Elapsed")
                )),
                htmltools::tags$tbody(lapply(seq_len(nrow(shown)), function(i) {
                  row <- shown[i, , drop = FALSE]
                  htmltools::tags$tr(
                    htmltools::tags$td(
                      htmltools::tags$strong(row$title[[1L]]),
                      htmltools::tags$div(
                        class = "small text-body-secondary",
                        row$trajectory_id[[1L]]
                      )
                    ),
                    htmltools::tags$td(row$status[[1L]] %||% "unknown"),
                    htmltools::tags$td(row$n_turns[[1L]]),
                    htmltools::tags$td(row$n_events[[1L]]),
                    htmltools::tags$td(
                      if (row$assessed[[1L]] || row$n_findings[[1L]] > 0L) {
                        row$n_findings[[1L]]
                      } else {
                        "Not assessed"
                      }
                    ),
                    htmltools::tags$td(scans_app_seconds(row$elapsed[[1L]]))
                  )
                }))
              )
            )
          })
        }

        shiny::shinyApp(ui = ui, server = server, ...)
      },

      print = function(...) {
        info <- self$snapshot()
        cat(
          sprintf(
            "<ScansChat id=%s>\n  Snapshot: %s (%s)\n  Scope: %d trajectories (%d assessed, %d findings)\n  Tools: %s\n",
            self$id,
            substr(info$snapshot_id, 1L, 20L),
            info$analysis_source,
            info$n_trajectories,
            info$n_assessed,
            info$n_findings,
            paste(private$tool_groups, collapse = ", ")
          )
        )
        invisible(self)
      }
    ),

    private = list(
      instance_key = NULL,
      context = NULL,
      factory = NULL,
      custom_greeting = NULL,
      extra_instructions = NULL,
      tool_groups = NULL,
      prompts = character(),
      max_rows = 100L,
      max_chars = 4000L,

      session_key = function(id) {
        paste0(private$instance_key, ":", id)
      },

      session_handle = function(id, session) {
        if (is.null(session)) {
          scans_abort(
            c(
              "No active Shiny session found.",
              "i" = "Call {.code $server()} inside a Shiny server function before reading reactive values."
            ),
            class = "scans_error_chat_session"
          )
        }
        key <- private$session_key(id)
        handle <- session$userData[[key]]
        if (is.null(handle)) {
          scans_abort(
            c(
              "{.cls ScansChat} server has not been started for id {.val {id}} in this session.",
              "i" = "Call {.code $server(id = {deparse(id)})} in your Shiny server function."
            ),
            class = "scans_error_chat_session"
          )
        }
        handle
      }
    )
  )
  scans_chat_state$class
}
