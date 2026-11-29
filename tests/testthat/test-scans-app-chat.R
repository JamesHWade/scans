test_that("Ask is optional and creates no shared conversation state", {
  skip_if_not_installed("shinychat", "0.5.0")
  skip_if_not_installed("ellmer", "0.5.0")
  recorded <- new.env(parent = emptyenv())
  recorded$calls <- 0L
  shared <- scans_test_chat()
  shared$set_turns(list(ellmer::UserTurn(list(ellmer::ContentText(
    "Private history"
  )))))
  factory <- function() {
    recorded$calls <- recorded$calls + 1L
    shared
  }
  app <- scans_app(scans_support_bundle(), chat_factory = factory)
  expect_equal(recorded$calls, 0L)
  first <- scans_app_chat_client(factory)
  second <- scans_app_chat_client(factory)
  first$set_system_prompt("First session only")
  first$set_turns(list(ellmer::UserTurn(list(ellmer::ContentText(
    "New question"
  )))))
  expect_length(second$get_turns(), 0L)
  expect_identical(second$get_system_prompt(), "")
  expect_length(shared$get_turns(), 1L)
  expect_length(shared$get_tools(), 0L)
  plain <- scans_app_ui(scans_app_sources(scans_support_bundle()))
  expect_equal(
    htmltools::tagQuery(plain)$find("#scans_app_ask_scope")$length(),
    0L
  )
  expect_error(
    scans_app(scans_support_bundle(), chat_factory = shared),
    class = "scans_error_app_chat"
  )
})

test_that("native streaming pins tools and evidence while navigation changes", {
  skip_if_not_installed("shinychat", "0.5.0")
  skip_if_not_installed("ellmer", "0.5.0")
  control <- new.env(parent = emptyenv())
  control$hold <- TRUE
  app <- scans_app(scans_support_bundle(), chat_factory = function() {
    scans_test_chat(control)
  })
  shiny::testServer(app$serverFuncSource(), {
    session$setInputs(
      scans_app_scans = scan_registry()$scan,
      scans_app_view = "trajectory",
      scans_app_ask_scope = "trajectory",
      scans_app_inspect = "otel/retry"
    )
    session$setInputs(scans_app_ask_user_input = list("What stands out?"))
    scans_test_drain(session, function() !is.null(control$resume))
    expect_identical(chat_state$module$status(), "streaming")
    expect_identical(chat_state$pinned()$context$ids, "otel/retry")
    session$setInputs(
      scans_app_inspect = "otel/follow-up",
      scans_app_query = "return"
    )
    expect_identical(chat_state$pinned()$context$ids, "otel/retry")
    pinned_tools <- chat_state$module$client$get_tools()
    expect_error(
      pinned_tools$scans_read_trajectory("otel/follow-up"),
      class = "scans_error_tools_scope"
    )
    control$hold <- FALSE
    control$resume(NULL)
    scans_test_drain(session, function() {
      !is.null(chat_state$module$last_turn())
    })
    expect_null(chat_state$module$last_error())
    expect_identical(chat_state$module$status(), "idle")
    expect_length(ls(chat_state$references), 3L)
    references <- as.list(chat_state$references)
    expect_equal(
      vapply(references, function(x) x$reference$trajectory_id, character(1)),
      stats::setNames(rep("otel/retry", 3L), names(references))
    )
    key <- names(references)[[1L]]
    session$setInputs(scans_app_chat_evidence = key)
    expect_identical(selected_trajectory_id(), "otel/retry")
  })
})

test_that("native cancellation stops the pending fixture stream", {
  skip_if_not_installed("shinychat", "0.5.0")
  skip_if_not_installed("ellmer", "0.5.0")
  control <- new.env(parent = emptyenv())
  control$hold <- TRUE
  app <- scans_app(scans_support_bundle(), chat_factory = function() {
    scans_test_chat(control)
  })
  shiny::testServer(app$serverFuncSource(), {
    session$setInputs(
      scans_app_view = "application",
      scans_app_ask_scope = "filtered"
    )
    session$setInputs(
      scans_app_ask_user_input = list("Inspect these trajectories")
    )
    scans_test_drain(session, function() !is.null(control$resume))
    active_client <- control$instances[[length(control$instances)]]
    session$setInputs(scans_app_ask_cancel = 1L)
    expect_true(active_client$controller$cancelled)
    control$hold <- FALSE
    control$resume(NULL)
    scans_test_drain(session, function() {
      identical(chat_state$module$status(), "idle")
    })
    expect_length(ls(chat_state$references), 0L)
    expect_null(chat_state$module$last_error())
  })
})

test_that("later questions change scope without importing earlier model context", {
  skip_if_not_installed("shinychat", "0.5.0")
  skip_if_not_installed("ellmer", "0.5.0")
  app <- scans_app(scans_support_bundle(), chat_factory = scans_test_chat)
  shiny::testServer(app$serverFuncSource(), {
    session$setInputs(
      scans_app_scans = scan_registry()$scan,
      scans_app_view = "trajectory",
      scans_app_ask_scope = "trajectory",
      scans_app_inspect = "otel/retry"
    )
    session$setInputs(scans_app_ask_user_input = list("First question"))
    scans_test_drain(session, function() {
      !is.null(chat_state$module$last_turn())
    })
    first_keys <- ls(chat_state$references)
    session$setInputs(scans_app_inspect = "otel/follow-up")
    session$setInputs(scans_app_ask_user_input = list("Second question"))
    scans_test_drain(session, function() {
      identical(chat_state$module$status(), "idle")
    })
    expect_identical(chat_state$pinned()$context$ids, "otel/follow-up")
    expect_length(chat_state$module$client$get_turns(), 2L)
    expect_equal(ls(chat_state$references), first_keys)
    expect_error(
      chat_state$module$client$get_tools()$scans_read_trajectory("otel/retry"),
      class = "scans_error_tools_scope"
    )
  })
})

test_that("old answer references restore retained evidence after a source change", {
  skip_if_not_installed("shinychat", "0.5.0")
  skip_if_not_installed("ellmer", "0.5.0")
  app <- scans_app(
    list(
      "Support" = scans_support_bundle(),
      "Other" = trajectory_fixture("simple_exchange")
    ),
    chat_factory = scans_test_chat
  )
  shiny::testServer(app$serverFuncSource(), {
    session$setInputs(
      scans_app_scans = scan_registry()$scan,
      scans_app_view = "trajectory",
      scans_app_ask_scope = "trajectory",
      scans_app_inspect = "otel/retry"
    )
    session$setInputs(scans_app_ask_user_input = list("First question"))
    scans_test_drain(session, function() {
      !is.null(chat_state$module$last_turn())
    })
    key <- ls(chat_state$references)[[1L]]
    session$setInputs(scans_app_application = "Other")
    expect_identical(application(), "Other")
    session$setInputs(scans_app_chat_evidence = key)
    expect_identical(application(), "Support")
    expect_identical(selected_trajectory_id(), "otel/retry")
    expect_true(viewing_chat_snapshot())
    expect_match(output$scans_app_retained_notice$html, "retained snapshot")
    session$setInputs(scans_app_return_source = 1L)
    expect_identical(application(), "Other")
    expect_false(viewing_chat_snapshot())
  })
})

test_that("Ask rejects outdated ellmer before initializing a provider", {
  check <- ellmer_check_installed
  local_mocked_bindings(ellmer_check_installed = function(...) {
    check(..., installed = function(pkg, version) {
      numeric_version("0.4.9") >= numeric_version(version)
    })
  })
  recorded <- new.env(parent = emptyenv())
  recorded$calls <- 0L
  factory <- function() {
    recorded$calls <- recorded$calls + 1L
    NULL
  }
  expect_error(
    scans_app_check_chat_factory(factory),
    regexp = "ellmer.*0[.]5[.]0",
    class = "scans_error_missing_dependency"
  )
  expect_equal(recorded$calls, 0L)
})

test_that("scans_app Ask wires explain and dashboard filter tools and renders Explain buttons", {
  skip_if_not_installed("shinychat", "0.5.0")
  skip_if_not_installed("ellmer", "0.5.0")
  bundle <- scans_support_bundle()
  data <- scans_app_data(bundle)
  retry_idx <- match("otel/retry", data$info$trajectory_id)

  without_chat <- as.character(scans_app_evidence_ui(
    data,
    retry_idx,
    chat = FALSE
  ))
  with_chat <- as.character(scans_app_evidence_ui(data, retry_idx, chat = TRUE))
  expect_no_match(without_chat, "data-scans-explain-finding", fixed = TRUE)
  expect_match(with_chat, "data-scans-explain-finding", fixed = TRUE)

  app <- scans_app(bundle, chat_factory = scans_test_chat)
  shiny::testServer(app$serverFuncSource(), {
    session$setInputs(
      scans_app_scans = scan_registry()$scan,
      scans_app_view = "application",
      scans_app_ask_scope = "filtered"
    )
    session$setInputs(
      scans_app_ask_user_input = list("Show repeated tool calls")
    )
    scans_test_drain(session, function() {
      !is.null(chat_state$module$last_turn())
    })
    tools <- chat_state$module$client$get_tools()
    expect_true("scans_explain_finding" %in% names(tools))
    expect_true("scans_update_dashboard" %in% names(tools))
    expect_true("scans_reset_dashboard" %in% names(tools))

    res <- jsonlite::fromJSON(
      tools$scans_update_dashboard(
        title = "Repeated lookup_order calls",
        pattern = "repeated_tool_call",
        tool = "lookup_order"
      ),
      simplifyVector = FALSE
    )
    session$flushReact()
    expect_equal(res$matched$trajectories, 1L)
    expect_identical(chat_filter_title(), "Repeated lookup_order calls")
    expect_identical(pattern_filter(), "repeated_tool_call")
    expect_identical(facets()$tool, "lookup_order")
    expect_match(
      output$scans_app_ask_filter$html,
      "Repeated lookup_order calls",
      fixed = TRUE
    )

    # Reset via tool clears pattern, facets, and title.
    scans_tool_result(tools$scans_reset_dashboard)
    session$flushReact()
    expect_null(chat_filter_title())
    expect_null(pattern_filter())
    expect_length(facets(), 0L)
  })
})

test_that("Explain buttons in scans_app prepare finding and pattern prompts", {
  skip_if_not_installed("shinychat", "0.5.0")
  skip_if_not_installed("ellmer", "0.5.0")
  bundle <- scans_support_bundle()
  app <- scans_app(bundle, chat_factory = scans_test_chat)

  shiny::testServer(app$serverFuncSource(), {
    session$setInputs(
      scans_app_scans = scan_registry()$scan,
      scans_app_view = "trajectory",
      scans_app_inspect = "otel/retry"
    )
    session$flushReact()
    asked <- new.env(parent = emptyenv())
    asked$prompts <- character()
    orig_ask <- state$chat_state$ask
    state$chat_state$ask <- function(prompt, submit = TRUE) {
      asked$prompts <- c(asked$prompts, prompt)
      invisible(prompt)
    }
    fid <- data()$findings$finding_id[[1L]]
    session$setInputs(
      scans_app_explain_finding = list(
        finding_id = fid,
        label = "Repeated tool call",
        nonce = 1
      )
    )
    expect_length(asked$prompts, 1L)
    expect_match(asked$prompts[[1L]], fid, fixed = TRUE)
    expect_match(asked$prompts[[1L]], "Repeated tool call", fixed = TRUE)

    pattern_filter("repeated_tool_call")
    session$flushReact()
    session$setInputs(scans_app_explain_pattern = 1L)
    expect_length(asked$prompts, 2L)
    expect_match(asked$prompts[[2L]], "repeated_tool_call", fixed = TRUE)

    session$setInputs(
      scans_app_ask_preset = list(label = "Top takeaways", nonce = 2)
    )
    expect_length(asked$prompts, 3L)
    expect_match(asked$prompts[[3L]], "top 3 to 5 takeaways", fixed = TRUE)
    state$chat_state$ask <- orig_ask
  })
})

test_that("scans_update_dashboard and scans_reset_dashboard reject stale snapshot updates", {
  skip_if_not_installed("shinychat", "0.5.0")
  skip_if_not_installed("ellmer", "0.5.0")
  app <- scans_app(
    list(
      "App A" = scans_support_bundle(),
      "App B" = trajectory_fixture("simple_exchange")
    ),
    chat_factory = scans_test_chat
  )

  shiny::testServer(app$serverFuncSource(), {
    session$setInputs(
      scans_app_application = "App A",
      scans_app_scans = scan_registry()$scan,
      scans_app_view = "application",
      scans_app_ask_scope = "filtered"
    )
    session$setInputs(
      scans_app_ask_user_input = list("Show repeated tool calls")
    )
    scans_test_drain(session, function() {
      !is.null(chat_state$module$last_turn())
    })
    tools_a <- chat_state$module$client$get_tools()

    # Switch to App B while App A's pinned tools remain active.
    session$setInputs(scans_app_application = "App B")
    session$flushReact()

    expect_error(
      tools_a$scans_update_dashboard(
        title = "Stale filter from App A",
        pattern = "repeated_tool_call"
      ),
      class = "scans_error_chat_filter"
    )
    expect_error(
      tools_a$scans_reset_dashboard(),
      class = "scans_error_chat_filter"
    )
    expect_null(chat_filter_title())
    expect_null(pattern_filter())
    expect_length(facets(), 0L)
  })
})

test_that("scans_update_dashboard reports full-snapshot matches even when Ask started from a filtered cohort", {
  skip_if_not_installed("shinychat", "0.5.0")
  skip_if_not_installed("ellmer", "0.5.0")
  app <- scans_app(scans_support_bundle(), chat_factory = scans_test_chat)

  shiny::testServer(app$serverFuncSource(), {
    session$setInputs(
      scans_app_scans = scan_registry()$scan,
      scans_app_view = "application",
      scans_app_query = "invoice",
      scans_app_ask_scope = "filtered"
    )
    session$flushReact()
    expect_true(length(visible()) < nrow(data()$info))
    narrow_count <- length(visible())

    session$setInputs(
      scans_app_ask_user_input = list("Show all repeated tool calls")
    )
    scans_test_drain(session, function() {
      !is.null(chat_state$module$last_turn())
    })
    tools <- chat_state$module$client$get_tools()

    # Read-only tools stay scoped to the pre-filtered Ask cohort.
    findings <- scans_tool_result(tools$scans_get_findings)
    expect_equal(findings$scope$trajectories, narrow_count)

    # Dashboard filter tools evaluate against the full snapshot that the
    # updated dashboard filters will display.
    updated <- jsonlite::fromJSON(
      tools$scans_update_dashboard(
        title = "Repeated tool calls across snapshot",
        pattern = "repeated_tool_call"
      ),
      simplifyVector = FALSE
    )
    expect_equal(updated$matched$total_in_scope, nrow(data()$info))
    expect_equal(updated$matched$trajectories, 1L)

    reset <- scans_tool_result(tools$scans_reset_dashboard)
    expect_equal(reset$matched$total_in_scope, nrow(data()$info))
    expect_equal(reset$matched$trajectories, nrow(data()$info))
  })
})
