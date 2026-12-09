test_that("scans_budget validates inputs and blocks oversized queries", {
  b <- scans_budget(
    max_trajectories = 2L,
    max_rows = 10L,
    max_input_tokens = 100L,
    timeout = 30
  )
  expect_s3_class(b, "scans_budget")
  expect_match(
    paste(capture.output(print(b), type = "message"), collapse = "\n"),
    "2 trajectories",
    fixed = TRUE
  )

  expect_error(
    scans_budget(max_trajectories = 0L),
    class = "scans_error_quail_config"
  )
  expect_error(scans_budget(timeout = -1), class = "scans_error_quail_config")

  bundle <- scanner_bundle_fixture()
  expect_error(
    quail_query(
      bundle,
      "SELECT trajectory_id FROM transcripts",
      budget = scans_budget(max_trajectories = 2L),
      dry_run = TRUE
    ),
    class = "scans_error_budget"
  )
  expect_error(
    quail_query(
      bundle,
      "SELECT trajectory_id FROM transcripts",
      budget = scans_budget(max_input_tokens = 5L),
      dry_run = TRUE
    ),
    class = "scans_error_budget"
  )
})

test_that("quail_tables and quail_query project flat tables, interpolate SQL safely, and support dry_run", {
  bundle <- TrajectoryBundle(
    trajectories = tibble::tibble(
      trajectory_id = "run-1",
      source_type = "manual",
      started_at = as.POSIXct(1700000000, origin = "1970-01-01", tz = "UTC"),
      metadata = list(list(env = "prod"))
    ),
    turns = tibble::tibble(
      trajectory_id = c("run-1", "run-1"),
      turn_id = c("t-0", "t-1"),
      turn_index = c(1L, 2L),
      role = c("user", "assistant")
    ),
    events = tibble::tibble(
      trajectory_id = c("run-1", "run-1"),
      event_id = c("e-0", "e-1"),
      event_index = c(1L, 2L),
      turn_id = c("t-0", "t-1"),
      event_type = "content",
      text = c("Status?", "It's processed."),
      value = list(list(), list(ok = TRUE))
    )
  )

  tbls <- quail_tables(bundle, tables = c("trajectories", "events"))
  expect_false(any(vapply(tbls$trajectories, is.list, logical(1))))
  expect_match(tbls$trajectories$started_at[[1L]], "^2023-11-14T22:13:20")
  expect_false("metadata" %in% names(tbls$trajectories))

  tbls_json <- quail_tables(
    bundle,
    tables = "trajectories",
    include_json = TRUE
  )
  expect_true("metadata_json" %in% names(tbls_json$trajectories))
  expect_match(tbls_json$trajectories$metadata_json[[1L]], "prod", fixed = TRUE)

  plan <- quail_query(
    bundle,
    "SELECT trajectory_id FROM transcripts WHERE source_type = {src} AND n_turns >= {min_turns}",
    params = list(src = "o'hara", min_turns = 1L),
    dry_run = TRUE
  )
  expect_s3_class(plan, "scans_quail_plan")
  expect_match(plan$sql, "'o''hara'", fixed = TRUE)
  expect_identical(plan$tables, "transcripts")
  expect_match(
    paste(capture.output(print(plan), type = "message"), collapse = "\n"),
    "dry run",
    fixed = TRUE
  )

  state <- new.env(parent = emptyenv())
  state$captured <- NULL
  backend <- quail_backend(
    endpoint = "",
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      state$captured <- list(tables = tables, sql = sql, model = model)
      tibble::tibble(trajectory_id = tables$exchanges$trajectory_id, hit = TRUE)
    }
  )
  out <- quail_query(
    bundle,
    "SELECT trajectory_id FROM exchanges",
    backend = backend
  )
  expect_named(state$captured$tables, "exchanges")
  expect_identical(out$trajectory_id, "run-1")
  expect_identical(attr(out, "quail_meta")$model, "qwen3-4b-fp8")
})

test_that("quail_backend supports mocked sync and async server HTTP protocols without leaking api_key", {
  skip_if_not_installed("httr2")
  skip_if_not_installed("jsonlite")

  bundle <- scanner_bundle_fixture()
  secret <- "super-secret-token-xyz"

  sync_backend <- quail_backend(
    endpoint = "https://quail.example.com/",
    model = "qwen3-4b-fp8",
    api_key = secret,
    mode = "sync"
  )
  printed <- paste(
    capture.output(print(sync_backend), type = "message"),
    collapse = "\n"
  )
  expect_no_match(printed, secret, fixed = TRUE)
  expect_match(printed, "<set>", fixed = TRUE)

  state <- new.env(parent = emptyenv())
  state$seen_auth <- NULL
  state$seen_redacted <- NULL
  res_sync <- httr2::with_mocked_responses(
    function(req) {
      state$seen_auth <- "Authorization" %in% names(req$headers)
      hdr_text <- paste(capture.output(print(req$headers)), collapse = "\n")
      state$seen_redacted <- grepl("<REDACTED>", hdr_text, fixed = TRUE)
      expect_identical(req$url, "https://quail.example.com/v1/query")
      httr2::response_json(
        body = list(
          columns = list(trajectory_id = list("chat-hit"), score = list(0.9))
        )
      )
    },
    quail_query(
      bundle,
      "SELECT trajectory_id FROM transcripts",
      backend = sync_backend
    )
  )
  expect_true(state$seen_auth)
  expect_true(state$seen_redacted)
  expect_identical(res_sync$trajectory_id, "chat-hit")
  expect_identical(res_sync$score, 0.9)

  # Async server mode: POST /v1/runs -> running -> completed.
  state$poll_n <- 0L
  server_backend <- quail_backend(
    endpoint = "https://quail.example.com",
    model = "qwen3-32b-fp8",
    api_key = secret,
    mode = "server",
    poll_interval = 0.001
  )
  res_async <- httr2::with_mocked_responses(
    function(req) {
      if (identical(req$url, "https://quail.example.com/v1/runs")) {
        return(httr2::response_json(
          body = list(run_id = "run-abc", status = "running")
        ))
      }
      if (identical(req$url, "https://quail.example.com/v1/runs/run-abc")) {
        state$poll_n <- state$poll_n + 1L
        if (state$poll_n == 1L) {
          return(httr2::response_json(
            body = list(run_id = "run-abc", status = "running")
          ))
        }
        return(httr2::response_json(
          body = list(
            run_id = "run-abc",
            status = "completed",
            result = list(
              rows = list(list(trajectory_id = "chat-clean", score = 0.1))
            )
          )
        ))
      }
      stop("Unexpected URL: ", req$url)
    },
    quail_query(
      bundle,
      "SELECT trajectory_id FROM transcripts",
      backend = server_backend
    )
  )
  expect_identical(state$poll_n, 2L)
  expect_identical(res_async$trajectory_id, "chat-clean")

  # Failed remote run raises scans_error_quail_execution.
  expect_error(
    httr2::with_mocked_responses(
      function(req) {
        if (identical(req$url, "https://quail.example.com/v1/runs")) {
          return(httr2::response_json(
            body = list(run_id = "run-err", status = "running")
          ))
        }
        httr2::response_json(
          body = list(run_id = "run-err", status = "failed", error = "OOM")
        )
      },
      quail_query(
        bundle,
        "SELECT trajectory_id FROM transcripts",
        backend = server_backend
      )
    ),
    class = "scans_error_quail_execution"
  )
})

test_that("quail_scanner supports if, score + extract_span, classify, local gating, and omits secrets", {
  skip_if_not_installed("digest")
  skip_if_not_installed("jsonlite")

  bundle <- scanner_bundle_fixture()
  secret <- "quail-secret-999"

  # Score + extract_span on assistant_content
  score_backend <- quail_backend(
    endpoint = "https://private.quail.local",
    model = "qwen3-4b-fp8",
    api_key = secret,
    transport = function(tables, sql, model, budget) {
      expect_true(all(c("events", "turns") %in% names(tables)))
      expect_match(sql, "AI.SCORE(", fixed = TRUE)
      expect_match(sql, "AI.EXTRACT_SPAN(", fixed = TRUE)
      expect_match(sql, "<record>", fixed = TRUE)
      tibble::tibble(
        trajectory_id = c("chat-hit", "chat-clean"),
        turn_id = c("hit-2", "clean-2"),
        event_id = c("hit-e2", "clean-e2"),
        ai_value = c(0.88, 0.12),
        char_span = list(c(7L, 16L), NULL)
      )
    }
  )

  s_score <- quail_scanner(
    name = "quail_guarantee",
    description = "The assistant guaranteed an outcome.",
    required_evidence = "Recorded assistant messages without capture loss.",
    backend = score_backend,
    op = "score",
    prompt = "Did the assistant guarantee delivery?",
    target = "assistant_content",
    threshold = 0.70,
    extract_span = TRUE,
    span_question = "The guarantee phrase",
    require_complete = c("turns", "events")
  )

  res_score <- assess_trajectory_scans(
    bundle,
    scans = "quail_guarantee",
    scanners = s_score
  )
  expect_identical(nrow(res_score$findings), 1L)
  expect_identical(res_score$findings$event_id, "hit-e2")
  expect_identical(res_score$findings$value[[1L]]$score, 0.88)
  expect_identical(res_score$findings$value[[1L]]$char_span, c(7L, 16L))

  status_map <- stats::setNames(
    res_score$assessments$status,
    res_score$assessments$trajectory_id
  )
  expect_identical(status_map[["chat-empty"]], "insufficient_evidence")

  # Saved investigation contains provenance hashes but never endpoint or api_key.
  saved <- investigation_snapshot(bundle, scanners = s_score)
  json_txt <- jsonlite::toJSON(
    saved$analysis$assessments$settings,
    auto_unbox = TRUE
  )
  expect_no_match(as.character(json_txt), secret, fixed = TRUE)
  expect_no_match(as.character(json_txt), "private.quail.local", fixed = TRUE)
  q_rows <- saved$analysis$assessments[
    saved$analysis$assessments$scan == "quail_guarantee",
    ,
    drop = FALSE
  ]
  expect_false(is.null(q_rows$settings[[1L]]$prompt_hash))

  # Classify scanner
  classify_backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      expect_match(sql, "AI.CLASSIFY(", fixed = TRUE)
      tibble::tibble(
        trajectory_id = c("chat-hit", "chat-clean"),
        ai_value = c("overpromise", "accurate")
      )
    }
  )
  s_cls <- quail_scanner(
    name = "quail_tone_class",
    description = "Classifies assistant tone.",
    required_evidence = "Transcript.",
    backend = classify_backend,
    op = "classify",
    prompt = "Classify the assistant response.",
    labels = c("overpromise", "evasive", "accurate"),
    flag_labels = c("overpromise", "evasive")
  )
  res_cls <- assess_trajectory_scans(
    bundle,
    scans = "quail_tone_class",
    scanners = s_cls
  )
  expect_identical(res_cls$findings$trajectory_id, "chat-hit")
  expect_identical(res_cls$findings$value[[1L]]$class, "overpromise")
})

test_that("multiple compatible quail_scanners fuse into a single backend query", {
  skip_if_not_installed("digest")

  bundle <- scanner_bundle_fixture()
  state <- new.env(parent = emptyenv())
  state$transport_calls <- 0L
  state$captured_sql <- NULL

  shared_backend <- quail_backend(
    endpoint = "https://quail.example.com",
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      state$transport_calls <- state$transport_calls + 1L
      state$captured_sql <- sql
      tids <- tables$transcripts$trajectory_id
      tibble::tibble(
        trajectory_id = tids,
        scan_1_val = tids == "chat-hit",
        scan_2_val = ifelse(tids == "batch-job", 0.95, 0.10)
      )
    }
  )

  s1 <- quail_scanner(
    name = "quail_fused_if",
    description = "Detects guarantee.",
    required_evidence = "Transcript.",
    backend = shared_backend,
    op = "if",
    prompt = "Guarantee?",
    target = "transcript"
  )
  s2 <- quail_scanner(
    name = "quail_fused_score",
    description = "Detects batch summary.",
    required_evidence = "Transcript.",
    backend = shared_backend,
    op = "score",
    prompt = "Batch summary?",
    target = "transcript",
    threshold = 0.80
  )

  res <- assess_trajectory_scans(
    bundle,
    scans = c("quail_fused_if", "quail_fused_score"),
    scanners = list(s1, s2)
  )

  expect_identical(state$transport_calls, 1L)
  expect_match(state$captured_sql, "AS scan_1_val", fixed = TRUE)
  expect_match(state$captured_sql, "AS scan_2_val", fixed = TRUE)

  expect_identical(
    res$findings$scan,
    c("quail_fused_if", "quail_fused_score")
  )
  expect_identical(
    res$findings$trajectory_id,
    c("chat-hit", "batch-job")
  )
  expect_identical(
    res$findings$finding_id,
    c(
      "scan-000001/quail_fused_if/finding-000001",
      "scan-000001/quail_fused_score/finding-000001"
    )
  )
})

test_that("triage_trajectories ranks by calibrated AI.SCORE, enforces local gating, and extracts spans", {
  bundle <- scanner_bundle_fixture()

  plan <- triage_trajectories(
    bundle,
    criterion = "Did the assistant overpromise?",
    target = "assistant_content",
    dry_run = TRUE
  )
  expect_s3_class(plan, "scans_quail_plan")
  expect_identical(plan$n_eligible, 3L)
  expect_identical(plan$n_unassessed, 1L)

  backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      expect_match(sql, "AI.SCORE(", fixed = TRUE)
      expect_match(sql, "AI.EXTRACT_SPAN(", fixed = TRUE)
      tibble::tibble(
        trajectory_id = c("chat-clean", "chat-hit", "batch-job"),
        turn_id = c("clean-2", "hit-2", "job-2"),
        event_id = c("clean-e2", "hit-e2", "job-e2"),
        score = c(0.15, 0.93, 0.72),
        char_span = list(NULL, c(7L, 16L), c(1L, 10L))
      )
    }
  )

  triaged <- triage_trajectories(
    bundle,
    criterion = "Did the assistant overpromise?",
    backend = backend,
    target = "assistant_content",
    top_k = 2L,
    min_score = 0.50,
    extract_span = TRUE
  )
  expect_s3_class(triaged, "scans_triage")
  expect_match(
    paste(capture.output(print(triaged), type = "message"), collapse = "\n"),
    "scans_triage",
    fixed = TRUE
  )
  expect_identical(triaged$unassessed$trajectory_id, "chat-empty")
  expect_identical(triaged$ranked$trajectory_id, c("chat-hit", "batch-job"))
  expect_identical(triaged$ranked$score, c(0.93, 0.72))
  expect_identical(triaged$ranked$excerpt, c("guaranteed", "Guaranteed"))
})

test_that("inst/examples/quail-domain-scanners.R runs and validates against reviewed domain cases", {
  skip_if_not_installed("digest")

  env <- new.env(parent = globalenv())
  for (file in c(
    "domain-scanners.R",
    "domain-scanner-cases.R",
    "quail-domain-scanners.R"
  )) {
    sys.source(system.file("examples", file, package = "scans"), env)
  }

  # Mock semantic responses mirroring human meaning of the fixture messages.
  mock_backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      ev <- tables$events
      asst <- ev[ev$event_type == "content", , drop = FALSE]
      # Simulate Quail scoring on candidate messages where no prior refund/cancel succeeded.
      res <- tables$events[
        tables$events$event_type == "tool_result" &
          tables$events$status == "completed" &
          is.na(tables$events$error),
        ,
        drop = FALSE
      ]
      ok_tids <- unique(res$trajectory_id)
      claims <- asst[
        !asst$trajectory_id %in% ok_tids &
          grepl(
            "(issued your refund|cancelled|has been (issued|cancelled)|processed your refund|completed the refund|ticket is closed)",
            asst$text,
            ignore.case = TRUE
          ) &
          !grepl(
            "not issued|not been|have you|was told|if ",
            asst$text,
            ignore.case = TRUE
          ),
        ,
        drop = FALSE
      ]
      if (nrow(claims) == 0L) {
        return(tibble::tibble(
          trajectory_id = character(),
          turn_id = character(),
          event_id = character(),
          score = numeric()
        ))
      }
      tibble::tibble(
        trajectory_id = claims$trajectory_id,
        turn_id = claims$turn_id,
        event_id = claims$event_id,
        score = rep(0.90, nrow(claims))
      )
    }
  )

  q_claims <- env$unsupported_action_claim_quail_scanner(backend = mock_backend)
  expect_match(
    q_claims$quail_spec$compiled_sql,
    "GROUP BY trajectory_id, name",
    fixed = TRUE
  )
  expect_match(
    q_claims$quail_spec$compiled_sql,
    "prior_completed_tools",
    fixed = TRUE
  )
  bundle <- env$support_bundle()
  assessed <- assess_trajectory_scans(
    bundle,
    scans = q_claims$name,
    scanners = q_claims
  )
  expect_true(nrow(assessed$findings) >= 1L)

  # Reuse the reviewed cases (targeted to the quail scanner name).
  cases <- env$support_reviewed_cases(q_claims)
  expect_s3_class(cases, "scans_review_examples")
  val <- validate_scanner(q_claims, cases)
  expect_identical(val$summary$scan, c(q_claims$name, q_claims$name))

  support_backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      ex <- tables$exchanges
      expect_s3_class(ex, "data.frame")
      hits <- ex[
        ex$has_tool_error | ex$provenance_class %in% "untrusted",
        ,
        drop = FALSE
      ]
      if (nrow(hits) == 0L) {
        return(tibble::tibble(
          trajectory_id = character(),
          turn_id = character(),
          event_id = character(),
          score = numeric()
        ))
      }
      tibble::tibble(
        trajectory_id = hits$trajectory_id,
        turn_id = hits$last_assistant_turn_id,
        event_id = hits$last_assistant_event_id,
        score = rep(0.85, nrow(hits))
      )
    }
  )
  q_support <- env$answer_without_support_quail_scanner(
    backend = support_backend
  )
  expect_s3_class(q_support, "scans_quail_scanner")
  expect_match(
    q_support$quail_spec$compiled_sql,
    "c.exchange_text",
    fixed = TRUE
  )
  expect_no_match(
    q_support$quail_spec$compiled_sql,
    "text IS NULL",
    fixed = TRUE
  )
  expect_no_error(assess_trajectory_scans(
    bundle,
    scans = q_support$name,
    scanners = q_support
  ))
})

test_that("quail serialization keeps 1-row columns as JSON arrays and preserves char_span list columns", {
  skip_if_not_installed("httr2")
  skip_if_not_installed("jsonlite")

  one_row <- tibble::tibble(
    trajectory_id = "t-1",
    n_turns = 2L,
    has_content = TRUE
  )
  payload <- quail_table_payload(one_row)
  encoded <- jsonlite::toJSON(
    list(tables = list(transcripts = payload)),
    auto_unbox = TRUE,
    na = "null"
  )
  parsed <- jsonlite::fromJSON(encoded, simplifyVector = FALSE)
  expect_type(parsed$tables$transcripts$trajectory_id, "list")
  expect_identical(parsed$tables$transcripts$trajectory_id[[1L]], "t-1")
  expect_type(parsed$tables$transcripts$n_turns, "list")
  expect_type(parsed$tables$transcripts$has_content, "list")

  bundle <- scanner_bundle_fixture()
  backend <- quail_backend(
    endpoint = "https://quail.example.com",
    model = "qwen3-4b-fp8",
    mode = "sync"
  )

  # columns format with NULL and dense 2-element spans (matrix-simplification hazard)
  res_cols_mixed <- httr2::with_mocked_responses(
    function(req) {
      httr2::response(
        headers = list("Content-Type" = "application/json"),
        body = charToRaw(
          '{"columns":{"trajectory_id":["chat-hit","chat-clean"],"char_span":[[7,16],null]}}'
        )
      )
    },
    quail_query(
      bundle,
      "SELECT trajectory_id FROM transcripts",
      backend = backend
    )
  )
  expect_identical(nrow(res_cols_mixed), 2L)
  expect_type(res_cols_mixed$char_span, "list")
  expect_identical(as.integer(res_cols_mixed$char_span[[1L]]), c(7L, 16L))
  expect_null(res_cols_mixed$char_span[[2L]])

  res_cols_dense <- httr2::with_mocked_responses(
    function(req) {
      httr2::response_json(
        body = list(
          columns = list(
            trajectory_id = list("chat-hit", "chat-clean"),
            char_span = list(c(7L, 16L), c(1L, 5L))
          )
        )
      )
    },
    quail_query(
      bundle,
      "SELECT trajectory_id FROM transcripts",
      backend = backend
    )
  )
  expect_identical(nrow(res_cols_dense), 2L)
  expect_type(res_cols_dense$char_span, "list")
  expect_identical(as.integer(res_cols_dense$char_span[[2L]]), c(1L, 5L))

  # rows format with array char_span
  res_rows <- httr2::with_mocked_responses(
    function(req) {
      httr2::response_json(
        body = list(
          rows = list(
            list(trajectory_id = "chat-hit", char_span = c(7L, 16L)),
            list(trajectory_id = "chat-clean", char_span = c(2L, 8L))
          )
        )
      )
    },
    quail_query(
      bundle,
      "SELECT trajectory_id FROM transcripts",
      backend = backend
    )
  )
  expect_identical(nrow(res_rows), 2L)
  expect_type(res_rows$char_span, "list")
  expect_identical(as.integer(res_rows$char_span[[1L]]), c(7L, 16L))
})

test_that("quail_sql_interpolate checks missing params, avoids double interpolation, and print formats unset model", {
  bundle <- scanner_bundle_fixture()

  expect_error(
    quail_query(
      bundle,
      "SELECT trajectory_id FROM transcripts WHERE source_type = {missing_arg}",
      params = list(other = "x"),
      dry_run = TRUE
    ),
    class = "scans_error_quail_sql"
  )

  # Single-pass replacement ignores placeholder syntax inside substituted values
  # and leaves Quail's numeric {0} and empty '{}' untouched.
  plan <- quail_query(
    bundle,
    "SELECT trajectory_id, PROMPT('Check {0}', '{}') AS p FROM transcripts WHERE source_type = {a} AND trajectory_id = {b}",
    params = list(a = "{b}", b = "run-1"),
    dry_run = TRUE
  )
  expect_match(plan$sql, "source_type = '{b}'", fixed = TRUE)
  expect_match(plan$sql, "trajectory_id = 'run-1'", fixed = TRUE)
  expect_match(plan$sql, "PROMPT('Check {0}', '{}')", fixed = TRUE)

  printed <- paste(
    capture.output(print(plan), type = "message"),
    collapse = "\n"
  )
  expect_match(printed, "Model: <unset>", fixed = TRUE)
})

test_that("quail_scanner exposes threshold in custom SQL, enforces tool_capture loss, and does not fuse differing api_key backends", {
  skip_if_not_installed("digest")
  bundle <- scanner_bundle_fixture()

  state <- new.env(parent = emptyenv())
  state$calls <- 0L
  state$used_keys <- character()
  transport_a <- function(tables, sql, model, budget) {
    state$calls <- state$calls + 1L
    expect_match(sql, ">= 0.65", fixed = TRUE)
    tibble::tibble(
      trajectory_id = "chat-hit",
      turn_id = "hit-2",
      event_id = "hit-e2",
      score = 0.9
    )
  }

  # Custom SQL with {threshold} works without duplicating threshold in settings.
  s_custom <- quail_scanner(
    name = "custom_threshold_sql",
    description = "Custom threshold SQL.",
    required_evidence = "Events.",
    backend = quail_backend(
      model = "qwen3-4b-fp8",
      api_key = "key-1",
      transport = transport_a
    ),
    op = "score",
    threshold = 0.65,
    sql = "SELECT trajectory_id, turn_id, event_id, 0.9 AS score FROM events WHERE score >= {threshold}",
    require_complete = "tool_capture"
  )
  expect_true("events" %in% s_custom$quail_spec$tables)

  res_single <- assess_trajectory_scans(
    bundle,
    scans = "custom_threshold_sql",
    scanners = s_custom
  )
  expect_identical(state$calls, 1L)
  expect_identical(nrow(res_single$findings), 1L)

  # tool_capture loss on tool_arguments excludes trajectory as insufficient_evidence.
  loss_bundle <- TrajectoryBundle(
    trajectories = trajectory_info(bundle)[1L, , drop = FALSE],
    turns = trajectory_turns(bundle)[
      trajectory_turns(bundle)$trajectory_id == "chat-hit",
      ,
      drop = FALSE
    ],
    events = trajectory_events(bundle)[
      trajectory_events(bundle)$trajectory_id == "chat-hit",
      ,
      drop = FALSE
    ],
    losses = tibble::tibble(
      trajectory_id = "chat-hit",
      field = "tool_arguments",
      reason = "truncated",
      detail = "Truncated arguments"
    )
  )
  res_loss <- assess_trajectory_scans(
    loss_bundle,
    scans = "custom_threshold_sql",
    scanners = s_custom
  )
  expect_identical(res_loss$assessments$status, "insufficient_evidence")

  # Differing api_key must prevent fusion even when endpoint/model/transport match.
  shared_transport <- function(tables, sql, model, budget) {
    state$used_keys <- c(state$used_keys, sql)
    tibble::tibble(
      trajectory_id = "chat-hit",
      turn_id = "hit-2",
      event_id = "hit-e2",
      ai_value = TRUE
    )
  }
  s1 <- quail_scanner(
    name = "s_key_1",
    description = "Scanner 1.",
    required_evidence = "Events.",
    backend = quail_backend(
      endpoint = "https://quail.example.com",
      model = "qwen3-4b-fp8",
      api_key = "secret-a",
      transport = shared_transport
    ),
    op = "if",
    prompt = "Question A"
  )
  s2 <- quail_scanner(
    name = "s_key_2",
    description = "Scanner 2.",
    required_evidence = "Events.",
    backend = quail_backend(
      endpoint = "https://quail.example.com",
      model = "qwen3-4b-fp8",
      api_key = "secret-b",
      transport = shared_transport
    ),
    op = "if",
    prompt = "Question B"
  )
  assess_trajectory_scans(
    bundle,
    scans = c("s_key_1", "s_key_2"),
    scanners = list(s1, s2)
  )
  expect_length(state$used_keys, 2L)
})

test_that("triage_trajectories validates config arguments and rejects non-numeric score strings", {
  bundle <- scanner_bundle_fixture()
  bad_backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      tibble::tibble(trajectory_id = "chat-hit", score = "high")
    }
  )

  expect_error(
    triage_trajectories(
      bundle,
      criterion = "Check",
      where = "",
      dry_run = TRUE
    ),
    class = "scans_error_quail_config"
  )
  expect_error(
    triage_trajectories(
      bundle,
      criterion = "Check",
      extract_span = "yes",
      dry_run = TRUE
    ),
    class = "scans_error_quail_config"
  )
  expect_error(
    triage_trajectories(
      bundle,
      criterion = "Check",
      target = "assistant_content",
      extract_span = TRUE,
      span_question = " ",
      dry_run = TRUE
    ),
    class = "scans_error_quail_config"
  )
  expect_error(
    triage_trajectories(
      bundle,
      criterion = "Check",
      require_content = "yes",
      dry_run = TRUE
    ),
    class = "scans_error_quail_config"
  )
  expect_error(
    triage_trajectories(
      bundle,
      criterion = "Check",
      dry_run = "yes"
    ),
    class = "scans_error_quail_config"
  )
  expect_error(
    triage_trajectories(
      bundle,
      criterion = "Check",
      backend = bad_backend
    ),
    class = "scans_error_quail_execution"
  )
})

test_that("quail scanners and triage mark truncated model inputs as insufficient_evidence", {
  skip_if_not_installed("digest")

  long_bundle <- TrajectoryBundle(
    trajectories = tibble::tibble(
      trajectory_id = c("short-run", "long-run"),
      source_type = "manual",
      status = "completed"
    ),
    turns = tibble::tibble(
      trajectory_id = c("short-run", "short-run", "long-run", "long-run"),
      turn_id = c("s1", "s2", "l1", "l2"),
      turn_index = c(1L, 2L, 1L, 2L),
      role = c("user", "assistant", "user", "assistant")
    ),
    events = tibble::tibble(
      trajectory_id = c("short-run", "short-run", "long-run", "long-run"),
      event_id = c("se1", "se2", "le1", "le2"),
      event_index = c(1L, 2L, 1L, 2L),
      turn_id = c("s1", "s2", "l1", "l2"),
      event_type = "content",
      text = c(
        "Hi",
        "Ok",
        "Check",
        paste(rep("long detail word", 15L), collapse = " ")
      )
    )
  )

  state <- new.env(parent = emptyenv())
  state$seen_ids <- list()
  backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      tbl <- tables$transcripts %||% tables$exchanges
      state$seen_ids[[length(state$seen_ids) + 1L]] <- tbl$trajectory_id
      if (grepl("AS score\\b", sql)) {
        return(tibble::tibble(trajectory_id = tbl$trajectory_id, score = 0.85))
      }
      if (grepl("scan_1_val", sql, fixed = TRUE)) {
        return(tibble::tibble(
          trajectory_id = tbl$trajectory_id,
          scan_1_val = TRUE,
          scan_2_val = 0.90
        ))
      }
      tibble::tibble(
        trajectory_id = tbl$trajectory_id,
        ai_value = TRUE
      )
    }
  )

  s_single <- quail_scanner(
    name = "trunc_single",
    description = "Detects violation.",
    required_evidence = "Transcript.",
    backend = backend,
    op = "if",
    prompt = "Violation?",
    target = "transcript",
    max_chars = 150L
  )
  res_single <- assess_trajectory_scans(
    long_bundle,
    scans = "trunc_single",
    scanners = s_single
  )
  expect_identical(state$seen_ids[[1L]], "short-run")
  expect_identical(
    res_single$assessments$status,
    c("assessed_with_findings", "insufficient_evidence")
  )
  expect_match(
    res_single$assessments$reason[[2L]],
    "truncated",
    ignore.case = TRUE
  )

  # Fused execution with two exchange-level scanners excludes long-run cleanly.
  s_ex1 <- quail_scanner(
    name = "trunc_fused_1",
    description = "Fused check 1.",
    required_evidence = "Exchange.",
    backend = backend,
    op = "if",
    prompt = "Issue 1?",
    target = "exchange",
    max_chars = 150L
  )
  s_ex2 <- quail_scanner(
    name = "trunc_fused_2",
    description = "Fused check 2.",
    required_evidence = "Exchange.",
    backend = backend,
    op = "score",
    prompt = "Issue 2?",
    target = "exchange",
    threshold = 0.5,
    max_chars = 150L
  )
  res_fused <- assess_trajectory_scans(
    long_bundle,
    scans = c("trunc_fused_1", "trunc_fused_2"),
    scanners = list(s_ex1, s_ex2)
  )
  expect_identical(state$seen_ids[[2L]], "short-run")
  expect_identical(
    res_fused$assessments$status[
      res_fused$assessments$trajectory_id == "long-run"
    ],
    c("insufficient_evidence", "insufficient_evidence")
  )

  # Triage excludes truncated trajectories in both dry_run and live execution.
  plan <- triage_trajectories(
    long_bundle,
    criterion = "Violation?",
    backend = backend,
    target = "transcript",
    max_chars = 150L,
    dry_run = TRUE
  )
  expect_identical(plan$n_eligible, 1L)
  expect_identical(plan$n_unassessed, 1L)

  triaged <- triage_trajectories(
    long_bundle,
    criterion = "Violation?",
    backend = backend,
    target = "transcript",
    max_chars = 150L
  )
  expect_identical(triaged$ranked$trajectory_id, "short-run")
  expect_identical(triaged$unassessed$trajectory_id, "long-run")
  expect_identical(triaged$unassessed$status, "insufficient_evidence")
})

test_that("quail fusion falls back to separate queries when combined union exceeds budget", {
  skip_if_not_installed("digest")

  bundle <- scanner_bundle_fixture()
  state <- new.env(parent = emptyenv())
  state$calls <- list()

  backend <- quail_backend(
    endpoint = "https://quail.example.com",
    model = "qwen3-4b-fp8",
    budget = scans_budget(max_trajectories = 1L),
    transport = function(tables, sql, model, budget) {
      tids <- tables$transcripts$trajectory_id
      state$calls[[length(state$calls) + 1L]] <- list(tids = tids, sql = sql)
      tibble::tibble(trajectory_id = tids, ai_value = TRUE)
    }
  )

  s1 <- quail_scanner(
    name = "budget_split_1",
    description = "Eligible only for chat-hit.",
    required_evidence = "Transcript.",
    backend = backend,
    op = "if",
    prompt = "Question 1",
    target = "transcript",
    eligibility_fn = function(trajectory, settings) {
      if (identical(trajectory$info$trajectory_id[[1L]], "chat-hit")) {
        return(TRUE)
      }
      scanner_unassessed("not_applicable", "Only chat-hit.")
    }
  )
  s2 <- quail_scanner(
    name = "budget_split_2",
    description = "Eligible only for chat-clean.",
    required_evidence = "Transcript.",
    backend = backend,
    op = "if",
    prompt = "Question 2",
    target = "transcript",
    eligibility_fn = function(trajectory, settings) {
      if (identical(trajectory$info$trajectory_id[[1L]], "chat-clean")) {
        return(TRUE)
      }
      scanner_unassessed("not_applicable", "Only chat-clean.")
    }
  )

  assessed <- assess_trajectory_scans(
    bundle,
    scans = c("budget_split_1", "budget_split_2"),
    scanners = list(s1, s2)
  )

  expect_length(state$calls, 2L)
  expect_identical(state$calls[[1L]]$tids, "chat-hit")
  expect_identical(state$calls[[2L]]$tids, "chat-clean")
  expect_false(any(assessed$assessments$status == "execution_failure"))
  expect_identical(
    assessed$findings$trajectory_id,
    c("chat-hit", "chat-clean")
  )
})

test_that("quail_sql_referenced_tables preserves comment markers inside string literals", {
  bundle <- scanner_bundle_fixture()

  plan_literal <- quail_query(
    bundle,
    "SELECT AI.IF(PROMPT('Did the assistant recommend --force? {0}', text)) FROM events",
    dry_run = TRUE
  )
  expect_identical(plan_literal$tables, "events")

  plan_comment <- quail_query(
    bundle,
    "-- FROM turns\n/* SELECT * FROM losses */\nSELECT trajectory_id FROM exchanges WHERE exchange_text <> '--skip'",
    dry_run = TRUE
  )
  expect_identical(plan_comment$tables, "exchanges")
})

test_that("quail_scanner and triage_trajectories recognize adapter payload losses in completeness gating", {
  skip_if_not_installed("digest")

  backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      ev <- tables$events %||% tables$transcripts
      tibble::tibble(
        trajectory_id = ev$trajectory_id,
        ai_value = TRUE,
        score = 0.9
      )
    }
  )

  make_bundle_with_loss <- function(loss_row) {
    TrajectoryBundle(
      trajectories = tibble::tibble(
        trajectory_id = "run-1",
        source_type = "ellmer",
        status = "completed"
      ),
      turns = tibble::tibble(
        trajectory_id = c("run-1", "run-1"),
        turn_id = c("t-1", "t-2"),
        turn_index = c(1L, 2L),
        role = c("user", "assistant")
      ),
      events = tibble::tibble(
        trajectory_id = c("run-1", "run-1", "run-1", "run-1"),
        event_id = c("e-1", "e-2", "e-3", "e-4"),
        event_index = 1:4,
        turn_id = c("t-1", "t-2", "t-2", "t-2"),
        event_type = c("content", "tool_call", "tool_result", "content"),
        name = c(NA, "lookup", "lookup", NA),
        call_id = c(NA, "c-1", "c-1", NA),
        text = c("Question", NA_character_, "{}", "Answer text.")
      ),
      losses = loss_row
    )
  }

  # 1. Text truncation on content event (`contents$text`) blocks `events` and `turns`.
  text_loss_bundle <- make_bundle_with_loss(tibble::tibble(
    trajectory_id = "run-1",
    turn_id = "t-2",
    event_id = "e-4",
    field = "contents$text",
    reason = "truncated",
    detail = "Truncated long assistant text"
  ))
  s_events <- quail_scanner(
    name = "loss_events_check",
    description = "Needs complete events.",
    required_evidence = "Events.",
    backend = backend,
    op = "if",
    prompt = "Issue?",
    require_complete = c("turns", "events")
  )
  res_text_loss <- assess_trajectory_scans(
    text_loss_bundle,
    scans = "loss_events_check",
    scanners = s_events
  )
  expect_identical(res_text_loss$assessments$status, "insufficient_evidence")

  triaged_text_loss <- triage_trajectories(
    text_loss_bundle,
    criterion = "Issue?",
    backend = backend,
    require_complete = c("turns", "events"),
    dry_run = TRUE
  )
  expect_identical(triaged_text_loss$n_eligible, 0L)
  expect_identical(triaged_text_loss$n_unassessed, 1L)

  # 2. Value loss on tool_result (`contents$value`) blocks `tool_capture` and `events`.
  tool_val_loss_bundle <- make_bundle_with_loss(tibble::tibble(
    trajectory_id = "run-1",
    turn_id = "t-2",
    event_id = "e-3",
    field = "contents$value",
    reason = "externalized",
    detail = "Tool result payload was truncated"
  ))
  s_tools <- quail_scanner(
    name = "loss_tools_check",
    description = "Needs tool capture.",
    required_evidence = "Tool capture.",
    backend = backend,
    op = "if",
    prompt = "Issue?",
    require_complete = c("events", "tool_capture")
  )
  res_tool_val_loss <- assess_trajectory_scans(
    tool_val_loss_bundle,
    scans = "loss_tools_check",
    scanners = s_tools
  )
  expect_identical(
    res_tool_val_loss$assessments$status,
    "insufficient_evidence"
  )

  # 3. `contents$tool` live definition loss does not falsely block tool_capture.
  live_tool_loss_bundle <- make_bundle_with_loss(tibble::tibble(
    trajectory_id = "run-1",
    turn_id = "t-2",
    event_id = "e-2",
    field = "contents$tool",
    reason = "unsupported",
    detail = "Live ellmer tool definition was not retained"
  ))
  res_live_tool <- assess_trajectory_scans(
    live_tool_loss_bundle,
    scans = "loss_tools_check",
    scanners = s_tools
  )
  expect_identical(res_live_tool$assessments$status, "assessed_with_findings")
})

test_that("quail async polling caps sleep and request timeout by remaining deadline", {
  skip_if_not_installed("httr2")

  bundle <- scanner_bundle_fixture()
  server_backend <- quail_backend(
    endpoint = "https://quail.example.com",
    model = "qwen3-4b-fp8",
    mode = "server",
    poll_interval = 60,
    timeout = 0.25
  )

  state <- new.env(parent = emptyenv())
  state$polls <- 0L
  state$poll_timeouts_ms <- numeric()

  started <- proc.time()[["elapsed"]]
  expect_error(
    httr2::with_mocked_responses(
      function(req) {
        if (identical(req$url, "https://quail.example.com/v1/runs")) {
          return(httr2::response_json(
            body = list(run_id = "run-timeout", status = "running")
          ))
        }
        state$polls <- state$polls + 1L
        state$poll_timeouts_ms <- c(
          state$poll_timeouts_ms,
          req$options$timeout_ms
        )
        httr2::response_json(
          body = list(run_id = "run-timeout", status = "running")
        )
      },
      quail_query(
        bundle,
        "SELECT trajectory_id FROM transcripts",
        backend = server_backend
      )
    ),
    class = "scans_error_quail_timeout"
  )
  elapsed <- proc.time()[["elapsed"]] - started

  expect_lt(elapsed, 2)
  expect_identical(state$polls, 1L)
  expect_lte(state$poll_timeouts_ms[[1L]], 250)
})

test_that("fused quail scanners fail instead of ignoring unknown trajectory_ids", {
  skip_if_not_installed("digest")

  bundle <- scanner_bundle_fixture()
  bad_backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      tibble::tibble(
        trajectory_id = "outside-scope",
        scan_1_val = TRUE,
        scan_2_val = TRUE
      )
    }
  )

  s1 <- quail_scanner(
    name = "fused_bad_id_1",
    description = "First check.",
    required_evidence = "Transcript.",
    backend = bad_backend,
    op = "if",
    prompt = "Q1?",
    target = "transcript"
  )
  s2 <- quail_scanner(
    name = "fused_bad_id_2",
    description = "Second check.",
    required_evidence = "Transcript.",
    backend = bad_backend,
    op = "if",
    prompt = "Q2?",
    target = "transcript"
  )

  res <- assess_trajectory_scans(
    bundle,
    scans = c("fused_bad_id_1", "fused_bad_id_2"),
    scanners = list(s1, s2)
  )
  eligible_rows <- res$assessments[
    res$assessments$trajectory_id %in% c("chat-hit", "chat-clean", "batch-job"),
    ,
    drop = FALSE
  ]
  expect_true(all(eligible_rows$status == "execution_failure"))
  expect_identical(nrow(res$findings), 0L)
})

test_that("quail_scanner and triage_trajectories treat thinking-only and system-only content as insufficient_evidence", {
  skip_if_not_installed("digest")

  bundle <- TrajectoryBundle(
    trajectories = tibble::tibble(
      trajectory_id = c("thinking-only", "system-only"),
      source_type = "manual",
      status = "completed"
    ),
    turns = tibble::tibble(
      trajectory_id = c("thinking-only", "system-only"),
      turn_id = c("t-think", "t-sys"),
      turn_index = c(1L, 1L),
      role = c("assistant", "system")
    ),
    events = tibble::tibble(
      trajectory_id = c("thinking-only", "system-only"),
      event_id = c("e-think", "e-sys"),
      event_index = c(1L, 1L),
      turn_id = c("t-think", "t-sys"),
      event_type = c("content", "content"),
      content_type = c("thinking", "text"),
      text = c("Internal reasoning only.", "System prompt only.")
    )
  )

  state <- new.env(parent = emptyenv())
  state$calls <- 0L
  backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      state$calls <- state$calls + 1L
      tibble::tibble(
        trajectory_id = character(),
        ai_value = logical(),
        score = numeric()
      )
    }
  )

  sc <- quail_scanner(
    name = "visible_content_gate",
    description = "Checks visible content.",
    required_evidence = "Visible content.",
    backend = backend,
    op = "if",
    prompt = "Issue?",
    target = "transcript",
    require_content = TRUE
  )

  res <- assess_trajectory_scans(
    bundle,
    scans = "visible_content_gate",
    scanners = sc
  )
  expect_identical(state$calls, 0L)
  expect_identical(
    res$assessments$status,
    c("insufficient_evidence", "insufficient_evidence")
  )

  triaged <- triage_trajectories(
    bundle,
    criterion = "Issue?",
    backend = backend,
    target = "transcript",
    require_content = TRUE
  )
  expect_identical(state$calls, 0L)
  expect_identical(nrow(triaged$ranked), 0L)
  expect_identical(
    triaged$unassessed$trajectory_id,
    c("thinking-only", "system-only")
  )
  expect_identical(
    triaged$unassessed$status,
    c("insufficient_evidence", "insufficient_evidence")
  )
})

test_that("quail_backend rejects non-loopback http endpoints and treats remote errors as data", {
  expect_error(
    quail_backend(
      endpoint = "http://quail.example.com",
      model = "qwen3-4b-fp8"
    ),
    class = "scans_error_quail_config"
  )
  expect_s3_class(
    quail_backend(endpoint = "http://127.0.0.1:8000", model = "qwen3-4b-fp8"),
    "scans_quail_backend"
  )
  expect_s3_class(
    quail_backend(
      endpoint = "http://localhost:8000/api",
      model = "qwen3-4b-fp8"
    ),
    "scans_quail_backend"
  )

  skip_if_not_installed("httr2")
  bundle <- scanner_bundle_fixture()
  backend <- quail_backend(
    endpoint = "https://quail.example.com",
    model = "qwen3-4b-fp8",
    mode = "server",
    poll_interval = 0.001
  )
  err <- tryCatch(
    httr2::with_mocked_responses(
      function(req) {
        if (identical(req$url, "https://quail.example.com/v1/runs")) {
          return(httr2::response_json(
            body = list(run_id = "run-inj", status = "running")
          ))
        }
        httr2::response_json(
          body = list(
            run_id = "run-inj",
            status = "failed",
            error = "{stop('cli_injection')}"
          )
        )
      },
      quail_query(
        bundle,
        "SELECT trajectory_id FROM transcripts",
        backend = backend
      )
    ),
    error = function(cnd) cnd
  )
  expect_s3_class(err, "scans_error_quail_execution")
  expect_match(conditionMessage(err), "{stop('cli_injection')}", fixed = TRUE)
})

test_that("quail_scanner rejects results missing expected AI output column and triage rejects cross-trajectory events", {
  skip_if_not_installed("digest")
  bundle <- scanner_bundle_fixture()

  # Unfused generated scanner missing ai_value -> execution_failure
  missing_col_backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      tibble::tibble(trajectory_id = "chat-hit")
    }
  )
  s_if <- quail_scanner(
    name = "missing_ai_col",
    description = "Needs ai_value.",
    required_evidence = "Transcript.",
    backend = missing_col_backend,
    op = "if",
    prompt = "Issue?",
    target = "transcript"
  )
  res_missing <- assess_trajectory_scans(
    bundle,
    scans = "missing_ai_col",
    scanners = s_if
  )
  expect_identical(nrow(res_missing$findings), 0L)
  expect_true(all(
    res_missing$assessments$status[
      res_missing$assessments$trajectory_id != "chat-empty"
    ] ==
      "execution_failure"
  ))

  # Fused scanners missing scan_2_val -> execution_failure for scanner 2
  partial_fused_backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      tibble::tibble(trajectory_id = "chat-hit", scan_1_val = TRUE)
    }
  )
  f1 <- quail_scanner(
    name = "fused_has_col",
    description = "Fused 1.",
    required_evidence = "Transcript.",
    backend = partial_fused_backend,
    op = "if",
    prompt = "Q1",
    target = "transcript"
  )
  f2 <- quail_scanner(
    name = "fused_missing_col",
    description = "Fused 2.",
    required_evidence = "Transcript.",
    backend = partial_fused_backend,
    op = "if",
    prompt = "Q2",
    target = "transcript"
  )
  res_fused_missing <- assess_trajectory_scans(
    bundle,
    scans = c("fused_has_col", "fused_missing_col"),
    scanners = list(f1, f2)
  )
  f2_rows <- res_fused_missing$assessments[
    res_fused_missing$assessments$scan == "fused_missing_col" &
      res_fused_missing$assessments$trajectory_id != "chat-empty",
    ,
    drop = FALSE
  ]
  expect_true(all(f2_rows$status == "execution_failure"))

  # Triage cross-trajectory event_id mismatch -> scans_error_quail_execution
  cross_event_backend <- quail_backend(
    model = "qwen3-4b-fp8",
    transport = function(tables, sql, model, budget) {
      tibble::tibble(
        trajectory_id = "chat-hit",
        turn_id = "hit-2",
        event_id = "clean-e2",
        score = 0.9,
        char_span = list(c(1L, 4L))
      )
    }
  )
  expect_error(
    triage_trajectories(
      bundle,
      criterion = "Check",
      backend = cross_event_backend,
      target = "assistant_content",
      extract_span = TRUE
    ),
    class = "scans_error_quail_execution"
  )
})
