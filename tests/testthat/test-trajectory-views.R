test_that("trajectory_exchanges projects flat scalar exchange rows matching route analysis", {
  bundle <- TrajectoryBundle(
    trajectories = tibble::tibble(
      trajectory_id = c("run-1", "run-2"),
      source_type = "manual",
      model = c("gpt-4.1", "claude-sonnet"),
      status = c("completed", "failed")
    ),
    turns = tibble::tibble(
      trajectory_id = c("run-1", "run-1", "run-1", "run-2", "run-2"),
      turn_id = c("r1-t1", "r1-t2", "r1-t3", "r2-t1", "r2-t2"),
      turn_index = c(1L, 2L, 3L, 1L, 2L),
      role = c("user", "assistant", "user", "user", "assistant")
    ),
    events = tibble::tibble(
      trajectory_id = c(
        "run-1",
        "run-1",
        "run-1",
        "run-1",
        "run-1",
        "run-2",
        "run-2"
      ),
      event_id = c("e1", "e2", "e3", "e4", "e5", "e6", "e7"),
      event_index = c(1L, 2L, 3L, 4L, 5L, 1L, 2L),
      turn_id = c(
        "r1-t1",
        "r1-t2",
        "r1-t2",
        "r1-t2",
        "r1-t3",
        "r2-t1",
        "r2-t2"
      ),
      event_type = c(
        "content",
        "tool_call",
        "tool_result",
        "content",
        "content",
        "content",
        "content"
      ),
      name = c(NA, "lookup_order", "lookup_order", NA, NA, NA, NA),
      call_id = c(NA, "c1", "c1", NA, NA, NA, NA),
      text = c(
        "Where is order 42?",
        "{\"id\":42}",
        "timeout",
        "Sorry, lookup failed.",
        "Can you retry?",
        "Hi",
        "Hello there."
      ),
      status = c(NA, "completed", "failed", NA, NA, NA, NA),
      error = c(NA, NA, "timed out", NA, NA, NA, NA)
    )
  )

  exchanges <- trajectory_exchanges(bundle)
  routes <- route_exchanges(bundle)

  expect_identical(nrow(exchanges), nrow(routes))
  expect_identical(exchanges$exchange_id, routes$exchange_id)
  expect_false(any(vapply(exchanges, is.list, logical(1))))

  expect_identical(
    exchanges$user_text,
    c("Where is order 42?", "Can you retry?", "Hi")
  )
  expect_identical(
    exchanges$assistant_text,
    c("Sorry, lookup failed.", NA_character_, "Hello there.")
  )
  expect_identical(
    exchanges$tool_names,
    c("lookup_order", NA_character_, NA_character_)
  )
  expect_identical(exchanges$n_tool_errors, c(1L, 0L, 0L))
  expect_identical(exchanges$has_tool_error, c(TRUE, FALSE, FALSE))
  expect_identical(
    exchanges$last_assistant_event_id,
    c("e4", NA_character_, "e7")
  )
  expect_match(
    exchanges$exchange_text[[1L]],
    "<tool_call name=\"lookup_order\"",
    fixed = TRUE
  )
  expect_match(
    exchanges$exchange_text[[1L]],
    "<tool_result name=\"lookup_order\"",
    fixed = TRUE
  )
  expect_false(any(exchanges$truncated))

  short <- trajectory_exchanges(bundle, max_chars = 15L)
  expect_true(short$truncated[[1L]])
  expect_identical(nchar(short$exchange_text[[1L]]), 15L)
})

test_that("trajectory_transcripts renders XML transcripts, respects flags, and detects losses", {
  bundle <- TrajectoryBundle(
    trajectories = tibble::tibble(
      trajectory_id = c("run-ok", "run-empty", "run-lossy"),
      source_type = "manual",
      agent = c("support", "support", "support"),
      model = "gpt-4.1",
      status = "completed"
    ),
    turns = tibble::tibble(
      trajectory_id = c("run-ok", "run-ok", "run-ok", "run-lossy"),
      turn_id = c("t0", "t1", "t2", "t3"),
      turn_index = c(1L, 2L, 3L, 1L),
      role = c("system", "user", "assistant", "assistant")
    ),
    events = tibble::tibble(
      trajectory_id = c("run-ok", "run-ok", "run-ok", "run-ok", "run-lossy"),
      event_id = c("e0", "e1", "e2", "e3", "e4"),
      event_index = c(1L, 2L, 3L, 4L, 1L),
      turn_id = c("t0", "t1", "t2", "t2", "t3"),
      event_type = c("content", "content", "tool_call", "content", "content"),
      name = c(NA, NA, "search", NA, NA),
      text = c(
        "System rules",
        "Find policy",
        "{}",
        "Here is the policy.",
        "Partial reply"
      )
    ),
    losses = tibble::tibble(
      trajectory_id = "run-lossy",
      field = "events",
      reason = "redacted",
      detail = "Tool events were not retained."
    )
  )

  tr <- trajectory_transcripts(bundle)
  expect_false(any(vapply(tr, is.list, logical(1))))
  expect_identical(tr$trajectory_id, c("run-ok", "run-empty", "run-lossy"))
  expect_identical(tr$has_content, c(TRUE, FALSE, TRUE))
  expect_identical(tr$has_capture_loss, c(FALSE, FALSE, TRUE))
  expect_identical(tr$transcript[[2L]], "")
  expect_identical(tr$char_count[[2L]], 0L)
  expect_no_match(tr$transcript[[1L]], "System rules", fixed = TRUE)
  expect_match(tr$transcript[[1L]], "<tool_call name=\"search\"", fixed = TRUE)

  with_sys <- trajectory_transcripts(
    bundle,
    include_system = TRUE,
    include_tool_io = FALSE
  )
  expect_match(with_sys$transcript[[1L]], "System rules", fixed = TRUE)
  expect_no_match(with_sys$transcript[[1L]], "<tool_call", fixed = TRUE)

  clipped <- trajectory_transcripts(bundle, max_chars = 20L)
  expect_true(clipped$truncated[[1L]])
  expect_identical(nchar(clipped$transcript[[1L]]), 20L)
  expect_gt(clipped$char_count[[1L]], 20L)
})

test_that("trajectory views return typed empty tables on empty bundles", {
  empty <- TrajectoryBundle(data.frame(), data.frame(), data.frame())
  ex <- trajectory_exchanges(empty)
  tr <- trajectory_transcripts(empty)

  expect_identical(nrow(ex), 0L)
  expect_identical(nrow(tr), 0L)
  expect_false(any(vapply(ex, is.list, logical(1))))
  expect_false(any(vapply(tr, is.list, logical(1))))
})

test_that("views serialize structured tool_call and tool_result values when text is NA", {
  bundle <- TrajectoryBundle(
    trajectories = tibble::tibble(
      trajectory_id = "run-struct",
      source_type = "ellmer",
      status = "completed"
    ),
    turns = tibble::tibble(
      trajectory_id = c("run-struct", "run-struct"),
      turn_id = c("t-u", "t-a"),
      turn_index = c(1L, 2L),
      role = c("user", "assistant")
    ),
    events = tibble::tibble(
      trajectory_id = rep("run-struct", 4L),
      event_id = c("e1", "e2", "e3", "e4"),
      event_index = 1:4,
      turn_id = c("t-u", "t-a", "t-a", "t-a"),
      event_type = c("content", "tool_call", "tool_result", "content"),
      name = c(NA, "issue_refund", "issue_refund", NA),
      call_id = c(NA, "c-9", "c-9", NA),
      text = c(
        "Please refund order 42.",
        NA_character_,
        NA_character_,
        "Done."
      ),
      value = list(
        NULL,
        list(order_id = 42L, action = "refund"),
        list(ok = FALSE, code = 500L),
        NULL
      ),
      status = c(NA, "completed", "failed", NA),
      error = c(NA, NA, NA, NA)
    )
  )

  tr <- trajectory_transcripts(bundle)
  ex <- trajectory_exchanges(bundle)

  expect_match(tr$transcript[[1L]], '"order_id":42', fixed = TRUE)
  expect_match(tr$transcript[[1L]], '"code":500', fixed = TRUE)
  expect_match(ex$exchange_text[[1L]], '"order_id":42', fixed = TRUE)
  expect_match(ex$exchange_text[[1L]], '"code":500', fixed = TRUE)
})

test_that("trajectory_transcripts has_content ignores thinking and excluded system turns", {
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
      text = c("Internal reasoning only.", "System instructions only.")
    )
  )

  tr_default <- trajectory_transcripts(bundle)
  expect_identical(tr_default$has_content, c(FALSE, FALSE))
  expect_identical(tr_default$transcript, c("", ""))

  tr_with_sys <- trajectory_transcripts(bundle, include_system = TRUE)
  expect_identical(tr_with_sys$has_content, c(FALSE, TRUE))
  expect_identical(tr_with_sys$transcript[[1L]], "")
  expect_match(
    tr_with_sys$transcript[[2L]],
    "System instructions only.",
    fixed = TRUE
  )
})
