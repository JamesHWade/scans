scans_app_check_chat_factory <- function(factory) {
  if (is.null(factory)) {
    return(invisible(NULL))
  }
  if (!is.function(factory)) {
    scans_abort(
      "{.arg chat_factory} must be a zero-argument function returning a new ellmer chat.",
      class = "scans_error_app_chat"
    )
  }
  scans_app_check_loader(factory, "Ask", rlang::caller_env())
  ellmer_check_installed(version = "0.5.0")
  rlang::check_installed(c("jsonlite", "digest"))
  if (!"history" %in% names(formals(shinychat::chat_server))) {
    scans_abort(
      "Ask requires a version of shinychat with session-local chat history controls. Update shinychat.",
      class = "scans_error_app_chat"
    )
  }
  invisible(factory)
}

scans_app_ask_ui <- function(prompts = scans_chat_prompts()) {
  htmltools::div(
    class = "scans-app-ask",
    htmltools::div(
      class = "scans-app-ask-scope-row",
      shiny::selectInput(
        "scans_app_ask_scope",
        "Scope",
        c(
          "This trajectory" = "trajectory",
          "Filtered trajectories" = "filtered"
        ),
        selectize = FALSE
      )
    ),
    shiny::uiOutput("scans_app_ask_filter"),
    shiny::textOutput("scans_app_ask_model", inline = TRUE),
    if (length(prompts) > 0L) {
      htmltools::div(
        class = "scans-app-quick-prompts",
        role = "group",
        `aria-label` = "Takeaway prompts",
        htmltools::tags$span(
          class = "scans-app-quick-prompts-label",
          "Takeaways"
        ),
        lapply(names(prompts), function(label) {
          htmltools::tags$button(
            type = "button",
            class = "scans-app-quick-prompt-btn",
            title = prompts[[label]],
            `data-scans-ask-prompt` = label,
            label
          )
        })
      )
    },
    shiny::uiOutput("scans_app_ask_body", class = "scans-app-ask-body")
  )
}

scans_app_chat_ui <- function(greeting = NULL) {
  shinychat::chat_ui(
    "scans_app_ask",
    greeting = greeting,
    width = "100%",
    height = "100%",
    placeholder = "Ask about the recorded evidence\u2026",
    show_history = FALSE,
    allow_attachments = FALSE,
    enable_cancel = TRUE,
    footer = "Answers use retained evidence. Interpretations can be mistaken."
  )
}

scans_app_chat_client <- function(factory) {
  client <- factory()
  if (!inherits(client, "Chat")) {
    scans_abort(
      "{.arg chat_factory} must return an ellmer chat.",
      class = "scans_error_app_chat"
    )
  }
  client <- client$clone(deep = TRUE)
  client$set_turns(list())
  client$set_tools(list())
  client
}

scans_app_chat_prompt <- function(context, allow_update = TRUE) {
  scans_chat_prompt(
    context,
    allow_update = allow_update,
    allow_explain = TRUE
  )
}

scans_app_chat_server <- function(
  input,
  output,
  session,
  factory,
  snapshot,
  scope,
  navigate,
  on_update = NULL,
  on_reset = NULL
) {
  # No provider is called during setup. Even a factory returning a shared
  # client is cloned before turns or tools are changed.
  base <- tryCatch(scans_app_chat_client(factory), error = identity)
  if (inherits(base, "error")) {
    output$scans_app_ask_body <- shiny::renderUI(scans_app_empty_ui(
      "Ask could not initialize. Check the chat factory and provider configuration."
    ))
    return(invisible(NULL))
  }
  allow_update <- is.function(on_update) || is.function(on_reset)
  initial_greeting <- function() {
    greeting <- tryCatch(
      {
        saved <- shiny::isolate(snapshot())
        selection <- shiny::isolate(scope())
        scans_chat_greeting(
          scans_tools_context(saved, selection$ids),
          allow_update = allow_update
        )
      },
      error = function(cnd) NULL
    )
    if (!is.null(greeting)) {
      return(greeting)
    }
    paste(
      "Explore and explain the recorded evidence with scans.",
      "",
      '- <span class="suggestion">Explain the main findings in detail with evidence.</span>',
      '- <span class="suggestion">Which trajectories should I inspect first?</span>',
      '- <span class="suggestion">Is elapsed time explained by recorded work?</span>',
      sep = "\n"
    )
  }
  output$scans_app_ask_body <- shiny::renderUI(scans_app_chat_ui(
    greeting = initial_greeting()
  ))
  output$scans_app_ask_model <- shiny::renderText(paste(
    sub("^(.*::)?Provider", "", class(base$get_provider())[[1L]]),
    base$get_model(),
    "\u00b7 Session only"
  ))
  mod <- shinychat::chat_server(
    "scans_app_ask",
    base,
    history = FALSE,
    session = session
  )
  if (!is.function(mod$set_client)) {
    scans_abort(
      "Ask requires shinychat with {.code chat_server()$set_client()}. Update shinychat.",
      class = "scans_error_app_chat"
    )
  }
  references <- new.env(parent = emptyenv())
  state <- new.env(parent = emptyenv())
  state$last_scope <- NULL
  state$pinned <- NULL
  # Run before chat_server's submit observer. Only a submission changes the
  # tools. Navigating or filtering while a response streams cannot retarget it.
  shiny::observeEvent(input$scans_app_ask_user_input, priority = 1000L, {
    if (identical(mod$status(), "streaming")) {
      return()
    }
    prepared <- tryCatch(
      {
        saved <- snapshot()
        selection <- scope()
        list(
          saved = saved,
          selection = selection,
          context = scans_tools_context(saved, selection$ids)
        )
      },
      error = identity
    )
    if (inherits(prepared, "error")) {
      # An unsuccessful preparation must never reuse an earlier scope.
      empty_client <- base$clone(deep = TRUE)
      empty_client$set_turns(list())
      empty_client$set_tools(list())
      empty_client$set_system_prompt(paste(
        "The requested trajectory snapshot could not be prepared.",
        "No evidence or tools are available. Explain that the user can still",
        "browse the app but this question cannot inspect the snapshot."
      ))
      mod$set_client(empty_client, sync = FALSE)
      state$last_scope <- NULL
      state$pinned <- NULL
      shiny::showNotification(
        "Ask could not prepare the selected snapshot.",
        type = "error",
        session = session
      )
      return()
    }
    saved <- prepared$saved
    selection <- prepared$selection
    context <- prepared$context
    key <- list(context$snapshot_id, context$revision_id, context$ids)
    client <- base$clone(deep = TRUE)
    if (identical(key, state$last_scope)) {
      client$set_turns(mod$client$get_turns())
    } else {
      client$set_turns(list())
    }
    client$set_system_prompt(paste(
      base$get_system_prompt(),
      scans_app_chat_prompt(context, allow_update = allow_update),
      sep = "\n\n"
    ))
    record_evidence <- function(refs) {
      lapply(refs, function(ref) {
        assign(
          ref$key,
          list(reference = ref, snapshot = saved),
          envir = references
        )
        ref$url <- paste0("#scans-evidence=", ref$key)
        ref
      })
    }
    tools <- scans_tools_build(context, on_evidence = record_evidence)
    if (allow_update) {
      check_current_snapshot <- function() {
        live <- tryCatch(shiny::isolate(snapshot()), error = function(e) NULL)
        if (
          is.null(live) ||
            !identical(live$manifest$snapshot_id, saved$manifest$snapshot_id) ||
            !identical(live$manifest$revision_id, saved$manifest$revision_id)
        ) {
          scans_abort(
            "The dashboard switched to a different snapshot while this response was running; this filter update was not applied.",
            class = "scans_error_chat_filter"
          )
        }
        invisible(NULL)
      }
      bound_update <- if (is.function(on_update)) {
        function(filter, title, focus, matched) {
          check_current_snapshot()
          on_update(
            filter = filter,
            title = title,
            focus = focus,
            matched = matched,
            snapshot = saved
          )
        }
      }
      bound_reset <- if (is.function(on_reset)) {
        function() {
          check_current_snapshot()
          on_reset(snapshot = saved)
        }
      }
      # Dashboard filter updates replace the app's active filters across the
      # full snapshot, so evaluate counts and evidence against all snapshot IDs
      # rather than only the pre-filtered Ask scope.
      dashboard_context <- context
      dashboard_context$ids <- unique(context$data$info$trajectory_id)
      tools <- c(
        tools,
        scans_chat_dashboard_tools(
          dashboard_context,
          on_update = bound_update,
          on_reset = bound_reset,
          on_evidence = record_evidence
        )
      )
    }
    client$set_tools(tools)
    mod$set_client(client, sync = FALSE)
    state$last_scope <- key
    state$pinned <- list(context = context, label = selection$label)
    mod$append(htmltools::div(
      class = "scans-app-answer-scope",
      selection$label,
      " \u00b7 Snapshot ",
      substr(context$snapshot_id, 10L, 17L)
    ))
  })
  shiny::observeEvent(input$scans_app_chat_evidence, {
    key <- input$scans_app_chat_evidence
    if (!rlang::is_string(key) || !exists(key, references, inherits = FALSE)) {
      shiny::showNotification(
        "This evidence reference was not returned by a scans tool.",
        type = "error",
        session = session
      )
      session$sendCustomMessage(
        "scans-app-evidence-unavailable",
        list(key = key)
      )
      return()
    }
    value <- get(key, references, inherits = FALSE)
    navigate(value$snapshot, value$reference)
  })
  shiny::observe({
    error <- mod$last_error()
    if (!is.null(error)) {
      shiny::showNotification(
        "Ask could not complete the response. You can still inspect the recorded evidence.",
        type = "error",
        session = session
      )
    }
  })
  ask_fn <- function(prompt, submit = TRUE) {
    scans_tools_string(prompt, "prompt")
    rlang::check_bool(submit)
    if (is.function(mod$update_user_input)) {
      mod$update_user_input(value = prompt, submit = submit)
    } else {
      shinychat::update_chat_user_input(
        "scans_app_ask",
        value = prompt,
        submit = submit,
        session = session
      )
    }
    invisible(prompt)
  }
  list(
    module = mod,
    pinned = function() state$pinned,
    references = references,
    ask = ask_fn
  )
}

scans_app_ask_server <- function(
  input,
  output,
  session,
  state,
  chat_factory
) {
  chat_snapshot <- shiny::reactive({
    entry <- state$active()
    shiny::req(!is.null(entry$bundle))
    if (!is.null(entry$investigation) && !state$rescan_investigation()) {
      return(entry$investigation)
    }
    current <- state$data()
    investigation_build(
      entry$bundle,
      NULL,
      state$application(),
      list(read_info = entry$read_info, loaded_at = entry$loaded_at),
      state$scan_config(),
      list(),
      current[c("summaries", "findings", "assessments", "measures")],
      previous = entry$investigation,
      model_scans = scanner_model_names(state$custom_scanners)
    )
  })
  chat_scope <- shiny::reactive({
    current <- state$data()
    one <- identical(input$scans_app_ask_scope, "trajectory") &&
      identical(input$scans_app_view, "trajectory") &&
      !is.null(state$selected())
    ids <- if (one) {
      current$info$trajectory_id[[state$selected()]]
    } else {
      current$info$trajectory_id[state$visible()]
    }
    list(
      ids = ids,
      label = if (one) {
        paste("This trajectory:", current$records$title[[state$selected()]])
      } else {
        sprintf("Filtered trajectories (%d)", length(ids))
      }
    )
  })
  if (!is.null(chat_factory)) {
    chat_view <- new.env(parent = emptyenv())
    chat_view$previous <- NULL
    shiny::observe({
      one <- identical(input$scans_app_view, "trajectory") &&
        !is.null(state$selected())
      choices <- c(
        if (one) c("This trajectory" = "trajectory"),
        stats::setNames(
          "filtered",
          sprintf("Filtered trajectories (%d)", length(state$visible()))
        )
      )
      chosen <- shiny::isolate(input$scans_app_ask_scope)
      if (one && !identical(chat_view$previous, "trajectory")) {
        chosen <- "trajectory"
      }
      chat_view$previous <- input$scans_app_view
      if (is.null(chosen) || !chosen %in% choices) {
        chosen <- unname(choices[[1L]])
      }
      shiny::updateSelectInput(
        session,
        "scans_app_ask_scope",
        choices = choices,
        selected = chosen
      )
    })
  }
  chat_target <- shiny::reactiveVal(NULL)
  state$chat_filter_title <- shiny::reactiveVal(NULL)
  state$viewing_chat_snapshot <- shiny::reactiveVal(FALSE)
  state$close_opened_investigation <- function() {
    state$opened_investigation(NULL)
    state$viewing_chat_snapshot(FALSE)
  }

  check_chat_snapshot <- function(snapshot) {
    if (is.null(snapshot)) {
      return(invisible(NULL))
    }
    live <- tryCatch(shiny::isolate(chat_snapshot()), error = function(e) NULL)
    if (
      is.null(live) ||
        !identical(live$manifest$snapshot_id, snapshot$manifest$snapshot_id) ||
        !identical(live$manifest$revision_id, snapshot$manifest$revision_id)
    ) {
      scans_abort(
        "The dashboard switched to a different snapshot while this response was running; this filter update was not applied.",
        class = "scans_error_chat_filter"
      )
    }
    invisible(NULL)
  }

  apply_chat_filter <- function(
    filter,
    title,
    focus,
    matched,
    snapshot = NULL
  ) {
    check_chat_snapshot(snapshot)
    current <- shiny::isolate(state$data())
    if (is.null(current)) {
      return(invisible(NULL))
    }
    choices <- scans_app_filter_choices(current)
    bslib::update_toolbar_input_select(
      "scans_app_source",
      choices = choices$source,
      selected = filter$source_type %||% choices$source_all,
      session = session
    )
    bslib::update_toolbar_input_select(
      "scans_app_status",
      choices = choices$status,
      selected = scans_app_view_status_input(current, filter$status),
      session = session
    )
    shiny::updateTextInput(
      session,
      "scans_app_query",
      value = filter$query %||% ""
    )
    bslib::update_switch(
      "scans_app_findings_only",
      value = isTRUE(filter$findings_only),
      session = session
    )
    if (
      isTRUE(state$has_store) || isTRUE(shiny::isolate(state$annotated_only()))
    ) {
      bslib::update_switch(
        "scans_app_annotated_only",
        value = FALSE,
        session = session
      )
    }
    if (isTRUE(state$has_store)) {
      shiny::updateSelectInput(
        session,
        "scans_app_review_state",
        selected = "all"
      )
      shiny::updateSelectInput(
        session,
        "scans_app_review_label",
        selected = ""
      )
    }
    state$pattern_filter(filter$pattern)
    state$facets(scans_app_facet_validate(current, filter$facets %||% list()))
    state$chat_filter_title(title)

    if (!is.null(focus) && scans_app_has_string(focus$trajectory_id)) {
      index <- match(focus$trajectory_id, current$info$trajectory_id)
      if (!is.na(index)) {
        state$selected(index)
        bslib::nav_select("scans_app_view", "trajectory", session = session)
        if (scans_app_has_string(focus$event_id)) {
          session$sendCustomMessage(
            "scans-app-reveal",
            list(
              id = scans_app_event_dom_id(focus$event_id),
              event_id = focus$event_id
            )
          )
        }
      }
    }
    invisible(NULL)
  }

  reset_chat_filter <- function(snapshot = NULL) {
    check_chat_snapshot(snapshot)
    current <- shiny::isolate(state$data())
    if (!is.null(current)) {
      choices <- scans_app_filter_choices(current)
      bslib::update_toolbar_input_select(
        "scans_app_source",
        choices = choices$source,
        selected = choices$source_all,
        session = session
      )
      bslib::update_toolbar_input_select(
        "scans_app_status",
        choices = choices$status,
        selected = choices$status_all,
        session = session
      )
      shiny::updateTextInput(session, "scans_app_query", value = "")
      bslib::update_switch(
        "scans_app_findings_only",
        value = FALSE,
        session = session
      )
      if (
        isTRUE(state$has_store) ||
          isTRUE(shiny::isolate(state$annotated_only()))
      ) {
        bslib::update_switch(
          "scans_app_annotated_only",
          value = FALSE,
          session = session
        )
      }
      if (isTRUE(state$has_store)) {
        shiny::updateSelectInput(
          session,
          "scans_app_review_state",
          selected = "all"
        )
        shiny::updateSelectInput(
          session,
          "scans_app_review_label",
          selected = ""
        )
      }
    }
    state$pattern_filter(NULL)
    state$facets(list())
    state$chat_filter_title(NULL)
    invisible(NULL)
  }

  state$chat_state <- if (!is.null(chat_factory)) {
    scans_app_chat_server(
      input,
      output,
      session,
      chat_factory,
      chat_snapshot,
      chat_scope,
      navigate = function(snapshot, reference) {
        current <- chat_snapshot()
        if (
          !identical(
            current$manifest$revision_id,
            snapshot$manifest$revision_id
          )
        ) {
          side <- state$comparison_side(snapshot)
          if (is.null(side)) {
            state$opened_investigation(snapshot)
            state$viewing_chat_snapshot(TRUE)
          } else {
            state$close_opened_investigation()
            shiny::updateSelectInput(
              session,
              "scans_app_application",
              selected = side
            )
          }
        }
        chat_target(reference)
      },
      on_update = apply_chat_filter,
      on_reset = reset_chat_filter
    )
  }

  output$scans_app_ask_filter <- shiny::renderUI({
    title <- state$chat_filter_title()
    if (!scans_app_has_string(title)) {
      return(NULL)
    }
    htmltools::div(
      class = "scans-app-ask-filter",
      role = "status",
      htmltools::tags$span(
        htmltools::tags$strong("Chat filter: "),
        title
      ),
      shiny::actionLink("scans_app_ask_reset_filter", "Reset")
    )
  })

  shiny::observeEvent(input$scans_app_ask_reset_filter, {
    reset_chat_filter()
  })
  shiny::observeEvent(state$application(), {
    state$chat_filter_title(NULL)
  })
  shiny::observeEvent(input$scans_app_facet_clear, {
    if (identical(input$scans_app_facet_clear$facet, "all")) {
      state$chat_filter_title(NULL)
    }
  })

  shiny::observeEvent(input$scans_app_ask_preset, {
    shiny::req(!is.null(chat_factory), !is.null(state$chat_state))
    label <- input$scans_app_ask_preset$label
    presets <- scans_chat_prompts()
    if (!scans_app_has_string(label) || !label %in% names(presets)) {
      return()
    }
    state$chat_state$ask(presets[[label]], submit = TRUE)
  })

  shiny::observeEvent(input$scans_app_explain_finding, {
    shiny::req(!is.null(chat_factory), !is.null(state$chat_state))
    req_info <- input$scans_app_explain_finding
    fid <- req_info$finding_id
    if (!scans_app_has_string(fid)) {
      return()
    }
    label <- req_info$label
    prompt <- if (scans_app_has_string(label)) {
      sprintf(
        "Explain finding \"%s\" (%s) in detail using the recorded events, tool calls, surrounding context, and evidence limitations.",
        label,
        fid
      )
    } else {
      sprintf(
        "Explain finding %s in detail using the recorded events, tool calls, surrounding context, and evidence limitations.",
        fid
      )
    }
    shiny::updateSelectInput(
      session,
      "scans_app_ask_scope",
      selected = "trajectory"
    )
    bslib::toggle_sidebar(
      "scans_app_investigation_pane",
      open = TRUE,
      session = session
    )
    bslib::nav_select("scans_app_investigation_tab", "ask", session = session)
    state$chat_state$ask(prompt, submit = TRUE)
  })

  shiny::observeEvent(input$scans_app_explain_pattern, {
    shiny::req(!is.null(chat_factory), !is.null(state$chat_state))
    pattern <- state$pattern_filter()
    shiny::req(scans_app_has_string(pattern))
    label <- scans_app_pattern_label(pattern)
    prompt <- sprintf(
      "Explain the %s (%s) findings across the filtered trajectories in detail, citing the recorded events, tool calls, prevalence, and limitations.",
      tolower(label),
      pattern
    )
    shiny::updateSelectInput(
      session,
      "scans_app_ask_scope",
      selected = "filtered"
    )
    bslib::toggle_sidebar(
      "scans_app_investigation_pane",
      open = TRUE,
      session = session
    )
    bslib::nav_select("scans_app_investigation_tab", "ask", session = session)
    state$chat_state$ask(prompt, submit = TRUE)
  })
  shiny::observe({
    target <- chat_target()
    current <- state$data()
    if (is.null(target) || is.null(current)) {
      return()
    }
    if (!identical(chat_snapshot()$manifest$revision_id, target$revision_id)) {
      return()
    }
    index <- match(target$trajectory_id, current$info$trajectory_id)
    if (is.na(index)) {
      return()
    }
    state$selected(index)
    bslib::nav_select("scans_app_view", "trajectory", session = session)
    if (scans_app_has_string(target$event_id)) {
      session$sendCustomMessage(
        "scans-app-reveal",
        list(
          id = scans_app_event_dom_id(target$event_id),
          event_id = target$event_id
        )
      )
    }
    chat_target(NULL)
  })
  output$scans_app_retained_notice <- shiny::renderUI({
    if (!state$viewing_chat_snapshot()) {
      return(NULL)
    }
    htmltools::div(
      class = "scans-app-retained-notice",
      role = "status",
      "Viewing the retained snapshot cited in Ask. ",
      shiny::actionLink("scans_app_return_source", "Return to current source")
    )
  })
  shiny::observeEvent(input$scans_app_return_source, {
    state$close_opened_investigation()
  })
}
