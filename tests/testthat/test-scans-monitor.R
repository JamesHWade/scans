test_that("scans_monitor_thresholds validates bounds and pairs", {
  thr <- scans_monitor_thresholds()
  expect_s3_class(thr, "scans_monitor_thresholds")
  expect_equal(thr$min_trajectories, 10L)

  expect_error(
    scans_monitor_thresholds(finding_rate_warn = 1.5),
    class = "scans_error_monitor_input"
  )
  expect_error(
    scans_monitor_thresholds(
      finding_rate_warn = 0.30,
      finding_rate_alert = 0.10
    ),
    class = "scans_error_monitor_input"
  )
  expect_error(
    scans_monitor_thresholds(elapsed_p95_warn = -5),
    class = "scans_error_monitor_input"
  )
})

test_that("scans_monitor evaluates denominator-aware alerts, drift, and writes artifacts", {
  bundle <- scans_support_bundle()
  # With default min_trajectories = 10, a 4-trajectory bundle reports insufficient_data
  # rather than firing noisy rate alerts.
  small <- scans_monitor(bundle, application = "Support assistant")
  expect_s3_class(small, "scans_monitor_result")
  expect_identical(small$status, "insufficient_data")
  expect_true(all(
    c("check", "status", "value", "threshold", "denominator", "detail") %in%
      names(small$alerts)
  ))

  # With min_trajectories = 2, finding_rate (1/4 = 25%) triggers alert.
  out_dir <- withr::local_tempdir()
  res <- scans_monitor(
    bundle,
    application = "Support assistant",
    thresholds = scans_monitor_thresholds(
      min_trajectories = 2L,
      min_tool_calls = 2L,
      finding_rate_warn = 0.10,
      finding_rate_alert = 0.25
    ),
    output_dir = out_dir
  )
  expect_identical(res$status, "alert")
  expect_true(file.exists(res$files$snapshot))
  expect_true(file.exists(res$files$summary_md))
  expect_true(file.exists(res$files$summary_json))
  if (rlang::is_installed("htmltools")) {
    expect_true(file.exists(res$files$report_html))
  }
  expect_match(format(res), "Support assistant", fixed = TRUE)
  expect_match(format(res), "ALERT", fixed = TRUE)
  expect_message(print(res), "scans_monitor_result")

  # Saved snapshot reopens cleanly and drives period-over-period drift detection.
  clean_bundle <- trajectory_fixture("simple_exchange")
  baseline <- scans_monitor(
    clean_bundle,
    application = "Support assistant",
    thresholds = scans_monitor_thresholds(min_trajectories = 1L)
  )
  drifted <- scans_monitor(
    bundle,
    application = "Support assistant",
    previous = baseline,
    thresholds = scans_monitor_thresholds(
      min_trajectories = 1L,
      min_tool_calls = 1L,
      pattern_increase_warn = 0.05,
      pattern_increase_alert = 0.20
    )
  )
  expect_false(is.null(drifted$changes))
  expect_true(nrow(drifted$changes$headline) >= 5L)
  expect_true(nrow(drifted$changes$patterns) >= 1L)
  expect_match(format(drifted), "Period-over-period drift", fixed = TRUE)

  # Non-existent previous file path is treated gracefully as first run (NULL).
  first_run <- scans_monitor(
    bundle,
    application = "Support assistant",
    previous = file.path(out_dir, "does-not-exist.json")
  )
  expect_null(first_run$changes)
})

test_that("scans_monitor captures optional AI takeaways and degrades gracefully on provider error", {
  skip_if_not_installed("ellmer", "0.5.0")
  bundle <- scans_support_bundle()

  fake_client <- function() {
    chat <- scans_test_chat()
    chat$chat <- function(prompt, echo = "none") {
      "Top takeaway: lookup_order timed out repeatedly in otel/retry."
    }
    chat$clone <- function(deep = FALSE) chat
    chat
  }
  res <- scans_monitor(
    bundle,
    application = "Support assistant",
    client = fake_client
  )
  expect_match(res$takeaways, "lookup_order timed out", fixed = TRUE)
  expect_null(res$takeaways_error)
  expect_match(format(res), "AI takeaways", fixed = TRUE)

  failing_client <- function() {
    chat <- scans_test_chat()
    chat$chat <- function(prompt, echo = "none") {
      stop("Provider timeout")
    }
    chat$clone <- function(deep = FALSE) chat
    chat
  }
  degraded <- scans_monitor(
    bundle,
    application = "Support assistant",
    client = failing_client
  )
  expect_null(degraded$takeaways)
  expect_match(degraded$takeaways_error, "Provider timeout", fixed = TRUE)
  expect_match(
    format(degraded),
    "AI takeaway summary unavailable",
    fixed = TRUE
  )
})

test_that("scans_monitor_connect runs across named sources and rolls previous snapshots", {
  out_dir <- withr::local_tempdir()
  bundle <- scans_support_bundle()
  local_mocked_bindings(
    scans_app_connect_loaders = function(x, ...) {
      stats::setNames(
        lapply(names(x), function(label) {
          function() {
            scans_app_loaded_source(
              bundle,
              read_info = list(truncated = FALSE, incomplete = FALSE)
            )
          }
        }),
        names(x)
      )
    }
  )
  sources <- c(
    "Support assistant" = "11111111-1111-4111-8111-111111111111",
    "Billing helper" = "22222222-2222-4222-8222-222222222222"
  )
  first <- scans_monitor_connect(
    sources,
    thresholds = scans_monitor_thresholds(
      min_trajectories = 2L,
      min_tool_calls = 2L
    ),
    output_dir = out_dir
  )
  expect_s3_class(first, "scans_monitor_batch")
  expect_equal(nrow(first$summary), 2L)
  expect_identical(first$status, "alert")
  expect_null(first$results[["Support assistant"]]$changes)
  expect_match(format(first), "Scheduled scans monitor", fixed = TRUE)
  expect_message(print(first), "scans_monitor_batch")

  # Second run automatically loads the prior snapshot.json for drift detection.
  second <- scans_monitor_connect(
    sources,
    thresholds = scans_monitor_thresholds(
      min_trajectories = 2L,
      min_tool_calls = 2L
    ),
    output_dir = out_dir
  )
  expect_false(is.null(second$results[["Support assistant"]]$changes))
})

test_that("scans_monitor flags truncated or incomplete reads from report$scope$source", {
  clean <- trajectory_fixture("simple_exchange")
  loader <- function() {
    scans_app_loaded_source(
      clean,
      read_info = list(truncated = TRUE, incomplete = TRUE)
    )
  }
  res <- scans_monitor(
    loader,
    application = "Clean app",
    thresholds = scans_monitor_thresholds(min_trajectories = 1L)
  )
  expect_identical(res$status, "warning")
  cap <- res$alerts[res$alerts$check == "capture_completeness", , drop = FALSE]
  expect_equal(nrow(cap), 1L)
  expect_identical(cap$status[[1L]], "warning")
  expect_match(cap$detail[[1L]], "truncated", fixed = TRUE)
  expect_match(cap$detail[[1L]], "failed to load", fixed = TRUE)
})

test_that("scans_monitor_connect gives colliding application slugs distinct output directories", {
  out_dir <- withr::local_tempdir()
  bundle_a <- trajectory_fixture("simple_exchange")
  bundle_b <- scans_support_bundle()
  local_mocked_bindings(
    scans_app_connect_loaders = function(x, ...) {
      list(
        "Support assistant" = function() scans_app_loaded_source(bundle_a),
        "Support-assistant" = function() scans_app_loaded_source(bundle_b)
      )
    }
  )
  sources <- c(
    "Support assistant" = "11111111-1111-4111-8111-111111111111",
    "Support-assistant" = "22222222-2222-4222-8222-222222222222"
  )
  first <- scans_monitor_connect(
    sources,
    thresholds = scans_monitor_thresholds(min_trajectories = 1L),
    output_dir = out_dir
  )
  dir_a <- dirname(first$results[["Support assistant"]]$files$snapshot)
  dir_b <- dirname(first$results[["Support-assistant"]]$files$snapshot)
  expect_false(identical(dir_a, dir_b))
  expect_null(first$results[["Support assistant"]]$changes)
  expect_null(first$results[["Support-assistant"]]$changes)
  expect_equal(
    read_investigation(
      first$results[["Support assistant"]]$files$snapshot
    )$manifest$application,
    "Support assistant"
  )
  expect_equal(
    read_investigation(
      first$results[["Support-assistant"]]$files$snapshot
    )$manifest$application,
    "Support-assistant"
  )
})

test_that("scans_monitor skips pattern regression alerts when baseline lacks min_trajectories", {
  clean <- trajectory_fixture("simple_exchange")
  current <- scans_support_bundle()
  baseline <- scans_monitor(
    clean,
    application = "Support assistant",
    thresholds = scans_monitor_thresholds(min_trajectories = 1L)
  )
  # Current bundle has 4 assessed trajectories (>= 2), but baseline only has 1 (< 2).
  res <- scans_monitor(
    current,
    application = "Support assistant",
    previous = baseline,
    thresholds = scans_monitor_thresholds(
      min_trajectories = 2L,
      min_tool_calls = 2L,
      pattern_increase_warn = 0.05,
      pattern_increase_alert = 0.20
    )
  )
  regression_checks <- res$alerts$check[startsWith(
    res$alerts$check,
    "pattern_regression:"
  )]
  expect_length(regression_checks, 0L)
})

test_that("scans_monitor equips takeaway tools with navigable app_url evidence links", {
  skip_if_not_installed("ellmer", "0.5.0")
  bundle <- scans_support_bundle()
  captured <- new.env(parent = emptyenv())
  captured$tools <- NULL

  fake_client <- function() {
    chat <- scans_test_chat()
    chat$set_tools <- function(tools) {
      captured$tools <- tools
      invisible(chat)
    }
    chat$chat <- function(prompt, echo = "none") {
      "Reviewed findings with links."
    }
    chat$clone <- function(deep = FALSE) chat
    chat
  }

  scans_monitor(
    bundle,
    application = "Support assistant",
    client = fake_client,
    app_url = "https://connect.example.com/scans/"
  )
  expect_type(captured$tools, "list")
  findings <- scans_tool_result(captured$tools$scans_get_findings, limit = 1L)
  ref_url <- findings$evidence[[1L]]$url
  expect_match(
    ref_url,
    "^https://connect\\.example\\.com/scans/#Support%20assistant/"
  )
  expect_match(ref_url, "?event=", fixed = TRUE)

  # Without app_url, tool evidence references do not fabricate URLs.
  captured$tools <- NULL
  scans_monitor(
    bundle,
    application = "Support assistant",
    client = fake_client
  )
  plain <- scans_tool_result(captured$tools$scans_get_findings, limit = 1L)
  expect_null(plain$evidence[[1L]]$url)
})
