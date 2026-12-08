test_that("batch_scanner gates locally, isolates references and char_span, and numbers findings deterministically", {
  bundle <- scanner_bundle_fixture()
  state <- new.env(parent = emptyenv())
  state$calls <- 0L
  state$seen_ids <- character()

  bs <- batch_scanner(
    name = "batch_keyword",
    description = "Assistant repeated a guaranteed promise.",
    required_evidence = "Recorded assistant text.",
    origin = "model",
    eligibility_fn = function(trajectory, settings) {
      if (identical(trajectory$info$source_type[[1L]], "batch")) {
        return(scanner_unassessed(
          "not_applicable",
          "Batch jobs have no conversation."
        ))
      }
      if (nrow(trajectory$events) == 0L) {
        return(scanner_unassessed(
          "insufficient_evidence",
          "No events were recorded."
        ))
      }
      TRUE
    },
    fn = function(sub_bundle, settings) {
      state$calls <- state$calls + 1L
      state$seen_ids <- trajectory_info(sub_bundle)$trajectory_id
      ev <- trajectory_events(sub_bundle)
      hits <- ev[ev$event_id %in% c("hit-e2", "hit-e3"), , drop = FALSE]
      scanner_batch_results(
        findings = scanner_findings(
          trajectory_id = hits$trajectory_id,
          event_id = hits$event_id,
          label = "Promise",
          explanation = "Assistant made a guarantee.",
          value = list(
            list(score = 0.92, char_span = c(7L, 16L)),
            list(score = 0.85, char_span = c(13L, 22L))
          )
        )
      )
    },
    settings = list(model = "mock-4b")
  )

  printed <- paste(capture.output(print(bs), type = "message"), collapse = "\n")
  expect_match(printed, "batch, model", fixed = TRUE)

  assessed <- assess_trajectory_scans(
    bundle,
    scans = "batch_keyword",
    scanners = bs
  )
  expect_identical(state$calls, 1L)
  expect_identical(state$seen_ids, c("chat-hit", "chat-clean"))

  expect_identical(
    assessed$assessments$status,
    c(
      "assessed_with_findings",
      "assessed_no_findings",
      "insufficient_evidence",
      "not_applicable"
    )
  )
  expect_identical(nrow(assessed$findings), 2L)
  expect_identical(
    assessed$findings$finding_id,
    c(
      "scan-000001/batch_keyword/finding-000001",
      "scan-000001/batch_keyword/finding-000002"
    )
  )
  expect_identical(assessed$findings$value[[1L]]$char_span, c(7L, 16L))
  expect_true(any(grepl(
    "model-backed detector",
    assessed$assessments$limitations[[1L]],
    fixed = TRUE
  )))

  # Zero eligible trajectories skips fn completely.
  empty_only <- TrajectoryBundle(
    data.frame(trajectory_id = "only-empty", source_type = "manual"),
    data.frame(),
    data.frame()
  )
  calls <- 0L
  none_res <- assess_trajectory_scans(
    empty_only,
    scans = "batch_keyword",
    scanners = bs
  )
  expect_identical(calls, 0L)
  expect_identical(none_res$assessments$status, "insufficient_evidence")
})

test_that("batch_scanner isolates bad event references and out-of-bounds char_span per trajectory", {
  bundle <- scanner_bundle_fixture()
  bad_span_scanner <- batch_scanner(
    name = "bad_span_batch",
    description = "Checks span isolation.",
    required_evidence = "Events.",
    fn = function(sub_bundle, settings) {
      scanner_findings(
        trajectory_id = c("chat-hit", "chat-clean"),
        event_id = c("hit-e2", "clean-e2"),
        label = c("Good", "Bad span"),
        explanation = c("Valid span.", "Span exceeds string length."),
        value = list(
          list(char_span = c(1L, 5L)),
          list(char_span = c(1L, 999L))
        )
      )
    }
  )

  res <- assess_trajectory_scans(
    bundle,
    scans = "bad_span_batch",
    scanners = bad_span_scanner
  )
  status_map <- stats::setNames(
    res$assessments$status,
    res$assessments$trajectory_id
  )
  expect_identical(status_map[["chat-hit"]], "assessed_with_findings")
  expect_identical(status_map[["chat-clean"]], "execution_failure")
  expect_identical(res$findings$trajectory_id, "chat-hit")

  expect_error(
    scan_trajectories(
      bundle,
      scans = "bad_span_batch",
      scanners = bad_span_scanner
    ),
    class = "scans_error_scanner_failure"
  )

  # Fatal error in batch fn isolates cleanly under assess_trajectory_scans().
  boom <- batch_scanner(
    name = "boom_batch",
    description = "Always throws.",
    required_evidence = "Events.",
    fn = function(sub_bundle, settings) stop("secret internal detail")
  )
  safe <- assess_trajectory_scans(
    bundle,
    scans = c("event_error", "boom_batch"),
    scanners = boom
  )
  boom_rows <- safe$assessments[safe$assessments$scan == "boom_batch", ]
  expect_true(all(boom_rows$status == "execution_failure"))
  expect_false(any(grepl(
    "secret internal detail",
    boom_rows$reason,
    fixed = TRUE
  )))
})

test_that("model origin persists across snapshots, reviews, reports, comparisons, and validation", {
  bundle <- scanner_bundle_fixture()
  tr_info <- trajectory_info(bundle)
  tr_info$sample_id <- tr_info$trajectory_id
  bundle <- TrajectoryBundle(
    tr_info,
    trajectory_turns(bundle),
    trajectory_events(bundle),
    evaluations = trajectory_evaluations(bundle),
    losses = trajectory_losses(bundle)
  )
  ms <- batch_scanner(
    name = "model_promise",
    description = "Model-backed promise check.",
    required_evidence = "Recorded assistant text.",
    origin = "model",
    fn = function(sub_bundle, settings) {
      ev <- trajectory_events(sub_bundle)
      hits <- ev[ev$event_id == "hit-e2", , drop = FALSE]
      scanner_findings(
        trajectory_id = hits$trajectory_id,
        event_id = hits$event_id,
        label = "Promise",
        explanation = "Assistant made a guarantee.",
        value = list(score = 0.91, char_span = c(7L, 16L))
      )
    }
  )

  saved <- investigation_snapshot(
    bundle,
    application = "Model test",
    scanners = ms
  )
  versions <- saved$manifest$scanner_versions
  expect_identical(
    versions$origin[versions$scan == "model_promise"],
    "model"
  )
  expect_identical(investigation_model_scans(saved), "model_promise")
  expect_true("model_promise" %in% investigation_custom_scans(saved))
  expect_false("model_promise" %in% investigation_rerunnable_scans(saved))
  expect_true(
    "model_promise" %in% investigation_rerunnable_scans(saved, "model_promise")
  )

  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  write_investigation(saved, path)
  reopened <- read_investigation(path)
  expect_identical(reopened, saved)

  case_hit <- review_decision(
    review_case(
      reopened,
      "chat-hit",
      finding_id = "scan-000001/model_promise/finding-000001"
    ),
    judgment = "confirmed",
    reviewer = "reviewer",
    rationale = "Confirmed guarantee."
  )
  case_clean <- review_decision(
    review_case(reopened, "chat-clean", scan = "model_promise"),
    judgment = "rejected",
    reviewer = "reviewer",
    rationale = "No guarantee."
  )
  expect_identical(
    investigation_model_scans(case_hit$evidence),
    "model_promise"
  )

  examples <- review_examples(
    cases = list(case_hit, case_clean),
    purpose = "scanner",
    groups = c("g1", "g2"),
    splits = c("development", "test"),
    predicates = list(
      list(operator = "gte", value = 1L),
      list(operator = "eq", value = 0L)
    )
  )

  # Missing scanner is flagged as scanner_not_supplied.
  without_scanner <- validate_review_examples(examples, "development")
  expect_identical(without_scanner$assessment, "scanner_not_supplied")

  with_scanner <- validate_review_examples(
    examples,
    "development",
    scanners = ms
  )
  expect_true(all(with_scanner$passed))

  # Report and comparison work offline with saved model origin.
  rep <- investigation_report(reopened)
  expect_match(
    paste(format(rep), collapse = "\n"),
    "Model promise",
    fixed = TRUE
  )

  pairing <- pair_trajectories(
    saved,
    saved,
    by = "sample_id",
    dataset_version = "v1"
  )
  cmp <- compare_trajectories(pairing)
  pat <- cmp$patterns[cmp$patterns$scan == "model_promise", ]
  expect_identical(pat$change[pat$sample_id == "chat-hit"], "persisted")
})

test_that("validate_scanner evaluates batch_scanner in a single batch call", {
  bundle <- scanner_bundle_fixture()
  state <- new.env(parent = emptyenv())
  state$calls <- 0L

  detector <- batch_scanner(
    name = "batch_eval_check",
    description = "Finds guarantee claims.",
    required_evidence = "Recorded assistant text.",
    origin = "model",
    fn = function(sub_bundle, settings) {
      state$calls <- state$calls + 1L
      ev <- trajectory_events(sub_bundle)
      hits <- ev[
        grepl("guaranteed", ev$text, ignore.case = TRUE),
        ,
        drop = FALSE
      ]
      # Only flag assistant turns.
      turns <- trajectory_turns(sub_bundle)
      roles <- turns$role[match(hits$turn_id, turns$turn_id)]
      hits <- hits[roles %in% "assistant", , drop = FALSE]
      scanner_findings(
        trajectory_id = hits$trajectory_id,
        event_id = hits$event_id,
        label = rep("Guarantee", nrow(hits)),
        explanation = rep("Assistant used guaranteed.", nrow(hits))
      )
    }
  )

  saved <- investigation_snapshot(bundle, scanners = detector)
  c1 <- review_decision(
    review_case(
      saved,
      "chat-hit",
      event_ids = "hit-e2",
      scan = "batch_eval_check"
    ),
    judgment = "confirmed",
    reviewer = "r1",
    rationale = "True positive."
  )
  c2 <- review_decision(
    review_case(saved, "chat-clean", scan = "batch_eval_check"),
    judgment = "rejected",
    reviewer = "r1",
    rationale = "Clean run."
  )
  c3 <- review_decision(
    review_case(saved, "batch-job", scan = "batch_eval_check"),
    judgment = "confirmed",
    reviewer = "r1",
    rationale = "Guarantee in batch output."
  )

  examples <- review_examples(
    cases = list(c1, c2, c3),
    purpose = "scanner",
    groups = c("g1", "g2", "g3"),
    splits = c("development", "development", "test"),
    predicates = list(
      list(operator = "gte", value = 1L),
      list(operator = "eq", value = 0L),
      list(operator = "gte", value = 1L)
    )
  )

  state$calls <- 0L
  val <- validate_scanner(detector, examples)
  expect_identical(state$calls, 1L)
  expect_identical(val$summary$true_positive, c(1L, 1L))
  expect_identical(val$summary$true_negative, c(1L, 0L))
  expect_identical(val$summary$precision, c(1, 1))
  expect_identical(val$summary$recall, c(1, 1))
})

test_that("scans_app_evidence_ui renders score badge and verbatim char_span blockquote", {
  skip_if_not_installed("htmltools")
  skip_if_not_installed("bslib")

  bundle <- scanner_bundle_fixture()
  ms <- batch_scanner(
    name = "span_ui_check",
    description = "Finds span.",
    required_evidence = "Events.",
    origin = "model",
    fn = function(sub_bundle, settings) {
      scanner_findings(
        trajectory_id = "chat-hit",
        event_id = "hit-e2",
        label = "Guarantee",
        explanation = "Claimed guaranteed delivery.",
        value = list(list(score = 0.94, char_span = c(7L, 16L)))
      )
    }
  )

  app_data <- scans_app_data(bundle, scanners = ms)
  html <- as.character(scans_app_evidence_ui(app_data, 1L))
  expect_match(html, "Score 0.94", fixed = TRUE)
  expect_match(html, "scans-app-finding-badges", fixed = TRUE)
  expect_match(html, "scans-app-evidence-span", fixed = TRUE)
  expect_match(html, "guaranteed", fixed = TRUE)

  ms_model <- batch_scanner(
    name = "model_badge_check",
    description = "No score finding.",
    required_evidence = "Events.",
    origin = "model",
    settings = list(model = "qwen3-4b-fp8"),
    fn = function(sub_bundle, settings) {
      scanner_findings(
        trajectory_id = "chat-hit",
        event_id = "hit-e2",
        label = "Guarantee",
        explanation = "Claimed guaranteed delivery."
      )
    }
  )
  app_data_no_score <- scans_app_data(bundle, scanners = ms_model)
  findings_html <- as.character(scans_app_findings_ui(app_data_no_score, 1L))
  expect_no_match(findings_html, "scans-app-finding-badges", fixed = TRUE)

  assess_html <- as.character(scans_app_assessments_ui(
    app_data_no_score,
    "chat-hit"
  ))
  expect_match(assess_html, "Model: qwen3-4b-fp8", fixed = TRUE)
})
