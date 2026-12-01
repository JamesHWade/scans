test_that("scans_explain_finding returns cited events, context, prevalence, and enforces scope", {
  skip_if_not_installed("ellmer", "0.5.0")
  bundle <- scans_support_bundle()
  tools <- scans_tools(bundle)
  findings <- scans_tool_result(tools$scans_get_findings)$data
  expect_true(length(findings) > 0L)
  target_id <- findings[[1L]]$finding_id

  explained <- scans_tool_result(
    tools$scans_explain_finding,
    finding_id = target_id,
    context_events = 2L
  )
  expect_equal(explained$paging$total, 1L)
  expect_length(explained$data, 1L)
  packet <- explained$data[[1L]]
  expect_identical(packet$finding$finding_id, target_id)
  expect_identical(
    packet$trajectory$trajectory_id,
    findings[[1L]]$trajectory_id
  )
  expect_identical(packet$assessment$scan, findings[[1L]]$scan)
  expected_assessed <- sum(
    assess_trajectory_scans(bundle)$assessments$scan == findings[[1L]]$scan &
      assess_trajectory_scans(bundle)$assessments$status %in%
        c("assessed_no_findings", "assessed_with_findings")
  )
  expect_equal(packet$pattern_prevalence$total_in_scope, 4L)
  expect_equal(
    packet$pattern_prevalence$trajectories_assessed,
    expected_assessed
  )
  expect_true(length(packet$cited_events) >= 1L)
  expect_true(length(explained$evidence) >= 1L)

  narrow <- scans_tool_result(
    tools$scans_explain_finding,
    scan = "repeated_tool_call",
    context_events = 0L
  )
  expect_equal(narrow$paging$total, 1L)
  expect_length(narrow$data[[1L]]$context_events, 0L)

  scoped <- scans_tools(bundle, trajectory_ids = "otel/follow-up")
  expect_error(
    scoped$scans_explain_finding(finding_id = target_id),
    class = "scans_error_tools_scope"
  )
  expect_error(
    tools$scans_explain_finding(finding_id = "finding-does-not-exist"),
    class = "scans_error_tools_input"
  )
})

test_that("scans_chat validates clients lazily and never calls a provider at setup", {
  skip_if_not_installed("R6")
  skip_if_not_installed("ellmer", "0.5.0")
  bundle <- scans_support_bundle()

  withr::local_envvar(SCANS_CHAT_CLIENT = "")
  expect_error(
    scans_chat(bundle),
    class = "scans_error_chat_client"
  )
  expect_error(
    scans_chat(bundle, client = 123L),
    class = "scans_error_chat_client"
  )
  expect_error(
    scans_chat(bundle, client = "openai/gpt-4.1", id = ""),
    class = "scans_error_chat_input"
  )

  withr::local_envvar(SCANS_CHAT_CLIENT = "openai/gpt-4.1")
  from_env <- scans_chat(bundle)
  expect_true(is_scans_chat(from_env))
  expect_false(is_scans_chat(bundle))

  recorded <- new.env(parent = emptyenv())
  recorded$calls <- 0L
  sc <- scans_chat(
    bundle,
    client = function() {
      recorded$calls <- recorded$calls + 1L
      scans_test_chat()
    },
    extra_instructions = "Prioritize lookup_order failures."
  )
  expect_equal(recorded$calls, 0L)
  expect_identical(sc$id, "scans_chat")
  snap <- sc$snapshot()
  expect_equal(snap$n_trajectories, 4L)
  expect_equal(snap$n_findings, 5L)
  expect_match(sc$greeting(), "5 findings", fixed = TRUE)
  expect_match(sc$system_prompt(), "scans_explain_finding", fixed = TRUE)
  expect_match(sc$system_prompt(), "scans_update_dashboard", fixed = TRUE)
  expect_match(
    sc$system_prompt(),
    "Prioritize lookup_order failures.",
    fixed = TRUE
  )
  expect_output(print(sc), "<ScansChat id=scans_chat>")

  all_tools <- sc$tools()
  expect_true(all(
    c(
      "scans_list_trajectories",
      "scans_explain_finding",
      "scans_update_dashboard",
      "scans_reset_dashboard"
    ) %in%
      names(all_tools)
  ))

  explain_only <- scans_chat(
    bundle,
    client = scans_test_chat,
    tools = "explain"
  )
  expect_named(explain_only$tools(), "scans_explain_finding")
  expect_no_match(
    explain_only$system_prompt(),
    "scans_update_dashboard",
    fixed = TRUE
  )
})

test_that("scans_chat accepts an ellmer Chat object and isolates caller state", {
  skip_if_not_installed("R6")
  skip_if_not_installed("ellmer", "0.5.0")
  skip_if_not_installed("shinychat", "0.5.0")
  bundle <- scans_support_bundle()
  shared <- scans_test_chat()
  shared$set_turns(list(ellmer::UserTurn(list(ellmer::ContentText("Private")))))

  sc <- scans_chat(bundle, client = shared)
  shiny::testServer(
    function(input, output, session) {
      handle <- sc$server()
      client <- sc$client()
    },
    {
      expect_length(client$get_turns(), 0L)
      expect_length(shared$get_turns(), 1L)
      expect_length(shared$get_tools(), 0L)
      expect_true("scans_explain_finding" %in% names(client$get_tools()))
      expect_true("scans_update_dashboard" %in% names(client$get_tools()))
    }
  )
})

test_that("ScansChat UI, sidebar, and standalone app construct cleanly", {
  skip_if_not_installed("R6")
  skip_if_not_installed("ellmer", "0.5.0")
  skip_if_not_installed("shinychat", "0.5.0")
  bundle <- scans_support_bundle()
  sc <- scans_chat(bundle, client = scans_test_chat, id = "custom_chat")

  ui_html <- as.character(sc$ui())
  expect_match(
    ui_html,
    "data-scans-chat-evidence-input=\"custom_chat-evidence\"",
    fixed = TRUE
  )
  expect_match(ui_html, "custom_chat-filter_banner", fixed = TRUE)

  sb <- sc$sidebar(width = 360)
  expect_s3_class(sb, "sidebar")

  app <- scans_chat_app(bundle, client = scans_test_chat)
  expect_s3_class(app, "shiny.appobj")
})

test_that("ScansChat reactive accessors error outside a Shiny session", {
  skip_if_not_installed("R6")
  skip_if_not_installed("ellmer", "0.5.0")
  sc <- scans_chat(scans_support_bundle(), client = scans_test_chat)
  expect_error(sc$trajectories(), class = "scans_error_chat_session")
  expect_error(sc$findings(), class = "scans_error_chat_session")
})

test_that("ScansChat dashboard tools filter, focus, reset, and stay session-isolated", {
  skip_if_not_installed("R6")
  skip_if_not_installed("ellmer", "0.5.0")
  skip_if_not_installed("shinychat", "0.5.0")
  bundle <- cohort_fixture()
  sc <- scans_chat(bundle, client = scans_test_chat)

  navigated <- new.env(parent = emptyenv())
  navigated$refs <- list()

  shiny::testServer(
    function(input, output, session) {
      handle <- sc$server(on_navigate = function(ref) {
        navigated$refs <- c(navigated$refs, list(ref))
      })
    },
    {
      expect_equal(nrow(sc$trajectories()), 5L)
      expect_null(sc$title())
      expect_null(sc$focus())

      tools <- sc$client()$get_tools()
      expect_error(
        tools$scans_update_dashboard(
          title = "Bad scan",
          pattern = "no_such_scan"
        ),
        class = "scans_error_chat_filter"
      )
      expect_error(
        tools$scans_update_dashboard(
          title = "Bad traj",
          trajectory_id = "missing"
        ),
        class = "scans_error_tools_scope"
      )

      updated <- scans_tool_result(
        tools$scans_update_dashboard,
        title = "Large model runs",
        model = "large"
      )
      session$flushReact()
      expect_identical(sc$title(), "Large model runs")
      expect_setequal(sc$trajectory_ids(), c("c", "d"))
      expect_equal(nrow(sc$trajectories()), 2L)
      expect_equal(updated$matched$trajectories, 2L)
      expect_true(length(updated$evidence) >= 1L)

      # Clicking a registered evidence key focuses that reference.
      key <- updated$evidence[[1L]]$key
      session$setInputs("scans_chat-evidence" = key)
      expect_identical(sc$focus()$key, key)
      expect_length(navigated$refs, 1L)

      # Reset tool restores full scope.
      reset_res <- scans_tool_result(tools$scans_reset_dashboard)
      session$flushReact()
      expect_true(reset_res$reset)
      expect_null(sc$title())
      expect_equal(nrow(sc$trajectories()), 5L)
      expect_null(sc$focus())
    }
  )

  # A second session sharing the same ScansChat object starts clean.
  shiny::testServer(
    function(input, output, session) {
      sc$server()
    },
    {
      expect_null(sc$title())
      expect_equal(nrow(sc$trajectories()), 5L)
    }
  )
})

test_that("scans tools accept explicit NULL optional args and JSON-list arrays", {
  skip_if_not_installed("ellmer", "0.5.0")
  bundle <- scans_support_bundle()
  tools <- scans_tools(bundle)
  target_id <- scans_tool_result(tools$scans_get_findings)$data[[1L]]$finding_id

  explained <- scans_tool_result(
    tools$scans_explain_finding,
    finding_id = target_id,
    scan = NULL,
    trajectory_id = NULL,
    context_events = NULL,
    offset = NULL,
    limit = NULL,
    content_offset = NULL
  )
  expect_equal(explained$paging$total, 1L)

  listed <- scans_tool_result(
    tools$scans_list_trajectories,
    query = NULL,
    source = NULL,
    status = NULL,
    findings_only = NULL,
    sort = NULL,
    offset = NULL,
    limit = NULL,
    content_offset = NULL
  )
  expect_equal(listed$paging$total, 4L)

  read_res <- scans_tool_result(
    tools$scans_read_trajectory,
    trajectory_id = "otel/retry",
    table = NULL,
    event_id = NULL,
    offset = NULL,
    limit = NULL,
    content_offset = NULL
  )
  expect_true(read_res$paging$total > 0L)

  found <- jsonlite::fromJSON(
    tools$scans_find_events(
      query = NULL,
      trajectory_ids = list("otel/retry"),
      role = NULL,
      event_type = NULL,
      tool = NULL,
      status = NULL,
      offset = NULL,
      limit = NULL,
      content_offset = NULL
    ),
    simplifyVector = FALSE
  )
  expect_true(found$paging$total > 0L)

  fnd <- scans_tool_result(
    tools$scans_get_findings,
    trajectory_ids = list("otel/retry"),
    table = NULL,
    scans = list("repeated_tool_call"),
    offset = NULL,
    limit = NULL,
    content_offset = NULL
  )
  expect_equal(fnd$paging$total, 1L)

  meas <- scans_tool_result(
    tools$scans_measure,
    trajectory_ids = list("otel/retry"),
    measures = list("elapsed"),
    offset = NULL,
    limit = NULL,
    content_offset = NULL
  )
  expect_equal(meas$paging$total, 1L)

  rc <- scans_tool_result(
    tools$scans_route_counts,
    trajectory_ids = list("otel/retry"),
    by = NULL,
    offset = NULL,
    limit = NULL,
    content_offset = NULL
  )
  expect_equal(rc$paging$total, 5L)

  cand <- scans_tool_result(
    tools$scans_route_candidates,
    trajectory_ids = list("otel/retry"),
    signature = NULL,
    basis = NULL,
    min_exchanges = NULL,
    offset = NULL,
    limit = NULL,
    content_offset = NULL
  )
  expect_equal(cand$paging$total, 0L)
})

test_that("scans_chat_prompts renders takeaway buttons and validates custom prompts", {
  skip_if_not_installed("R6")
  skip_if_not_installed("ellmer", "0.5.0")
  skip_if_not_installed("shinychat", "0.5.0")
  presets <- scans_chat_prompts()
  expect_true("Top takeaways" %in% names(presets))
  expect_true(length(presets) >= 4L)

  bundle <- scans_support_bundle()
  expect_error(
    scans_chat(bundle, client = scans_test_chat, prompts = c("unnamed")),
    class = "scans_error_chat_input"
  )

  sc <- scans_chat(bundle, client = scans_test_chat)
  ui_html <- as.character(sc$ui())
  expect_match(ui_html, "Top takeaways", fixed = TRUE)
  expect_match(ui_html, "data-scans-chat-prompt-label", fixed = TRUE)

  no_prompts <- scans_chat(bundle, client = scans_test_chat, prompts = NULL)
  expect_no_match(
    as.character(no_prompts$ui()),
    "data-scans-chat-prompt-label",
    fixed = TRUE
  )
})

test_that("scans tools tolerate blank optional strings and guide route basis mismatches", {
  skip_if_not_installed("ellmer", "0.5.0")
  bundle <- scans_support_bundle()
  tools <- scans_tools(bundle)
  target_id <- scans_tool_result(tools$scans_get_findings)$data[[1L]]$finding_id

  # Blank optional strings coalesce cleanly to NULL.
  explained <- scans_tool_result(
    tools$scans_explain_finding,
    finding_id = target_id,
    scan = "",
    trajectory_id = ""
  )
  expect_equal(explained$paging$total, 1L)

  listed <- scans_tool_result(
    tools$scans_list_trajectories,
    source = "",
    status = ""
  )
  expect_equal(listed$paging$total, 4L)

  route_tools <- scans_tools(route_ellmer_bundle())
  ranked <- scans_tool_result(
    route_tools$scans_route_candidates,
    signature = "",
    basis = "",
    min_exchanges = 2L
  )
  expect_true(ranked$paging$total >= 1L)
  sig <- ranked$data[[1L]]$route_signature
  actual_basis <- ranked$data[[1L]]$candidate_basis
  expect_identical(actual_basis, "unclassified_source")

  expect_error(
    route_tools$scans_route_candidates(signature = sig, basis = "provenance"),
    regexp = "unclassified_source",
    class = "scans_error_tools_input"
  )
  snippets <- scans_tool_result(
    route_tools$scans_route_candidates,
    signature = sig,
    basis = ""
  )
  expect_true(snippets$paging$total >= 1L)
})

test_that("scans_explain_finding bounds and paginates nested events, evaluations, and losses", {
  skip_if_not_installed("ellmer", "0.5.0")
  bundle <- scans_support_bundle()
  # Use tight max_rows = 2 so nested event paging and continuation are exercised.
  tools <- scans_tools(bundle, max_rows = 2L)
  target_id <- scans_tool_result(
    tools$scans_get_findings,
    scans = "repeated_tool_call",
    limit = 1L
  )$data[[1L]]$finding_id

  page1 <- scans_tool_result(
    tools$scans_explain_finding,
    finding_id = target_id,
    context_events = 2L,
    event_offset = 0L,
    max_events = 2L,
    limit = 1L
  )
  pkt1 <- page1$data[[1L]]
  expect_equal(
    length(pkt1$cited_events) + length(pkt1$context_events),
    2L
  )
  expect_equal(pkt1$event_paging$returned, 2L)
  expect_true(pkt1$event_paging$total > 2L)
  expect_equal(pkt1$event_paging$omitted, pkt1$event_paging$total - 2L)
  expect_equal(pkt1$event_paging$next_offset, 2L)
  expect_true(length(page1$evidence) <= 3L)
  expect_length(pkt1$evaluations, pkt1$evaluations_paging$returned)
  expect_length(pkt1$losses, pkt1$losses_paging$returned)

  page2 <- scans_tool_result(
    tools$scans_explain_finding,
    finding_id = target_id,
    context_events = 2L,
    event_offset = pkt1$event_paging$next_offset,
    max_events = 2L,
    limit = 1L
  )
  pkt2 <- page2$data[[1L]]
  expect_equal(pkt2$event_paging$offset, 2L)
  expect_true(pkt2$event_paging$returned >= 1L)
  expect_error(
    tools$scans_explain_finding(
      finding_id = target_id,
      max_events = 3L,
      limit = 1L
    ),
    class = "scans_error_tools_limit"
  )
})
