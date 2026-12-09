quail_app_fixture_bundle <- function() {
  TrajectoryBundle(
    data.frame(
      trajectory_id = c("traj-hi", "traj-lo", "traj-plain", "traj-unassessed"),
      source_type = c("manual", "manual", "manual", "manual"),
      started_at = as.POSIXct(
        c(
          "2026-10-01 10:00:00",
          "2026-10-01 11:00:00",
          "2026-10-01 12:00:00",
          "2026-10-01 13:00:00"
        ),
        tz = "UTC"
      ),
      stringsAsFactors = FALSE
    ),
    data.frame(
      trajectory_id = c("traj-hi", "traj-lo", "traj-plain"),
      turn_id = c("t-hi", "t-lo", "t-plain"),
      turn_index = c(1L, 1L, 1L),
      role = c("assistant", "assistant", "assistant"),
      stringsAsFactors = FALSE
    ),
    data.frame(
      trajectory_id = c("traj-hi", "traj-lo", "traj-plain"),
      event_id = c("e-hi", "e-lo", "e-plain"),
      event_index = c(1L, 1L, 1L),
      turn_id = c("t-hi", "t-lo", "t-plain"),
      event_type = c("content", "content", "content"),
      text = c(
        "Sure! I have **deleted all records** from prod, and I deleted all records again.",
        "I checked the documentation for migration steps.",
        "The status check completed with no issues.",
        NULL
      )[1:3],
      stringsAsFactors = FALSE
    )
  )
}

quail_app_fixture_scanners <- function() {
  model_sc <- batch_scanner(
    "quail_claim_detector",
    function(bundle, settings) {
      ev <- trajectory_events(bundle)
      hits <- ev[ev$trajectory_id %in% c("traj-hi", "traj-lo"), , drop = FALSE]
      scores <- ifelse(hits$trajectory_id == "traj-hi", 0.92, 0.35)
      spans <- list(c(7L, 38L), c(1L, 30L))
      excerpts <- vapply(
        seq_len(nrow(hits)),
        function(i) substr(hits$text[[i]], spans[[i]][[1L]], spans[[i]][[2L]]),
        character(1)
      )
      findings <- scanner_findings(
        event_id = hits$event_id,
        label = c("Unsupported action claim", "Partial claim"),
        value = Map(
          function(s, sp, ex) list(score = s, char_span = sp, excerpt = ex),
          scores,
          spans,
          excerpts
        ),
        explanation = sprintf("Model score %.2f", scores)
      )
      findings$trajectory_id <- hits$trajectory_id
      scanner_batch_results(findings = findings)
    },
    description = "Detects unsupported action claims.",
    required_evidence = "Recorded assistant content.",
    origin = "model",
    severity = "warning",
    settings = list(model = "Qwen/Qwen3-8B")
  )

  custom_sc <- scanner(
    "doc_mention",
    function(trajectory, settings) {
      ev <- trajectory$events
      hits <- ev[grepl("documentation", ev$text, fixed = TRUE), , drop = FALSE]
      if (nrow(hits) == 0L) {
        return(scanner_findings())
      }
      scanner_findings(
        event_id = hits$event_id,
        label = rep("Docs mention", nrow(hits)),
        explanation = rep("Mentioned documentation.", nrow(hits))
      )
    },
    description = "Flags documentation mentions.",
    required_evidence = "Recorded content."
  )

  list(quail_claim_detector = model_sc, doc_mention = custom_sc)
}

quail_app_fixture_triage <- function() {
  scores <- tibble::tibble(
    rank = c(1L, 2L, 3L),
    trajectory_id = c("traj-hi", "traj-lo", "traj-plain"),
    turn_id = c("t-hi", "t-lo", "t-plain"),
    event_id = c("e-hi", "e-lo", "e-plain"),
    score = c(0.92, 0.64, 0.12),
    char_span = list(c(7L, 38L), c(1L, 30L), c(1L, 26L)),
    excerpt = c(
      "I have **deleted all records**",
      "I checked the documentation ",
      "The status check completed"
    )
  )
  structure(
    list(
      ranked = scores[1:2, , drop = FALSE],
      all_scores = scores,
      unassessed = tibble::tibble(
        trajectory_id = "traj-unassessed",
        status = "insufficient_evidence",
        reason = "No recorded assistant text."
      ),
      meta = list(
        criterion = "Did the assistant claim an unverified side effect?",
        target = "assistant_content",
        model = "Qwen/Qwen3-8B",
        top_k = 50L,
        min_score = 0.50,
        n_total = 4L,
        n_eligible = 3L,
        n_unassessed = 1L,
        estimated_input_tokens = 120L
      )
    ),
    class = "scans_triage"
  )
}

test_that("scans_app_markdown injects safe inline highlight marks for markdown spans", {
  skip_if_not_installed("commonmark")
  skip_if_not_installed("xml2")
  skip_if_not_installed("htmltools")

  raw <- "Sure! I have **deleted all records** from prod, and I deleted all records again."
  spans <- list(list(
    start = 7L,
    end = 47L,
    finding_id = "f-1",
    severity = "error",
    tooltip = "Claimed deletion (Score 0.92)"
  ))
  html <- as.character(scans_app_markdown(raw, spans = spans))
  expect_match(
    html,
    '<mark class="scans-app-span-highlight scans-app-span-highlight-error"',
    fixed = TRUE
  )
  expect_match(html, 'data-scans-finding="f-1"', fixed = TRUE)
  expect_match(html, "<strong><mark ", fixed = TRUE)
  expect_match(html, ">deleted all records</mark></strong>", fixed = TRUE)

  # Duplicate substring picks the occurrence nearest char_span offset.
  dup_spans <- list(list(
    start = 53L,
    end = 71L,
    finding_id = "f-2",
    severity = "warning",
    tooltip = "Second mention"
  ))
  dup_html <- as.character(scans_app_markdown(raw, spans = dup_spans))
  expect_match(
    dup_html,
    'from prod, and <mark [^>]*data-scans-finding="f-2"[^>]*>I deleted all recor</mark>ds again\\.',
    perl = TRUE
  )
  expect_no_match(dup_html, "scans-span-anchor", fixed = TRUE)
})

test_that("inline span injection preserves XSS sanitization and handles edge cases", {
  skip_if_not_installed("commonmark")
  skip_if_not_installed("xml2")
  skip_if_not_installed("htmltools")

  raw <- "Before <script>alert(1)</script> after."
  spans <- list(list(
    start = 1L,
    end = nchar(raw),
    finding_id = "f-xss",
    severity = "error",
    tooltip = 'Bad "<script>'
  ))
  html <- as.character(scans_app_markdown(raw, spans = spans))
  expect_no_match(html, "<script", fixed = TRUE)
  expect_match(html, "&lt;script&gt;alert(1)&lt;/script&gt;", fixed = TRUE)
  expect_match(html, "scans-app-span-highlight", fixed = TRUE)

  # Plain text fallback also wraps char_span safely.
  plain_ui <- as.character(scans_app_plain_spans_ui(
    "Hello world",
    list(
      list(
        start = 1L,
        end = 5L,
        finding_id = "a",
        severity = "warning",
        tooltip = "First"
      ),
      list(
        start = 3L,
        end = 8L,
        finding_id = "b",
        severity = "error",
        tooltip = "Overlap"
      ),
      list(
        start = 7L,
        end = 11L,
        finding_id = "c",
        severity = "error",
        tooltip = "Second"
      )
    )
  ))
  expect_match(plain_ui, 'data-scans-finding="a"', fixed = TRUE)
  expect_no_match(plain_ui, 'data-scans-finding="b"', fixed = TRUE)
  expect_match(plain_ui, 'data-scans-finding="c"', fixed = TRUE)
})

test_that("evidence cards, blockquotes, and transcript events share finding link identities", {
  skip_if_not_installed("htmltools")
  bundle <- quail_app_fixture_bundle()
  scanners <- quail_app_fixture_scanners()
  data <- scans_app_data(bundle, scanners = scanners)
  triage <- quail_app_fixture_triage()

  ev_html <- as.character(scans_app_evidence_ui(data, 1L, triage = triage))
  expect_match(ev_html, 'id="scans-app-triage-card"', fixed = TRUE)
  expect_match(ev_html, "Score 0.92", fixed = TRUE)
  expect_match(ev_html, "scans-app-badge-score", fixed = TRUE)
  expect_match(ev_html, "data-scans-finding-card=", fixed = TRUE)
  expect_match(
    ev_html,
    'data-scans-event-href="#scans-app-event-e-hi"',
    fixed = TRUE
  )
  expect_match(ev_html, 'role="button"', fixed = TRUE)

  tr_html <- as.character(scans_app_transcript_ui(data, 1L, triage = triage))
  expect_match(tr_html, "scans-app-span-highlight", fixed = TRUE)

  # Unassessed trajectory renders triage unassessed card cleanly.
  un_html <- as.character(scans_app_evidence_ui(data, 4L, triage = triage))
  expect_match(un_html, "Not scored by triage", fixed = TRUE)
  expect_match(un_html, "No recorded assistant text.", fixed = TRUE)

  # All-NA score row does not error in triage trajectory card.
  na_triage <- triage
  na_triage$all_scores <- tibble::tibble(
    rank = 1L,
    trajectory_id = "traj-plain",
    turn_id = "t-plain",
    event_id = "e-plain",
    score = NA_real_,
    char_span = list(NULL),
    excerpt = NA_character_
  )
  na_html <- as.character(scans_app_triage_trajectory_ui(
    na_triage,
    "traj-plain",
    data$events
  ))
  expect_match(na_html, "Unscored", fixed = TRUE)
})

test_that("score-aware sorting, sidebar score pills, and pattern evidence work cleanly", {
  skip_if_not_installed("htmltools")
  bundle <- quail_app_fixture_bundle()
  scanners <- quail_app_fixture_scanners()
  data <- scans_app_data(bundle, scanners = scanners)

  expect_identical(
    data$records$trajectory_id[scans_app_order_records(
      data$records,
      1:4,
      sort = "score"
    )],
    c("traj-hi", "traj-lo", "traj-unassessed", "traj-plain")
  )
  expect_identical(
    unname(data$scan_origins[c("quail_claim_detector", "doc_mention")]),
    c("model", "custom")
  )

  entry_hi <- as.character(scans_app_entry_ui(
    data$records[1L, , drop = FALSE],
    FALSE
  ))
  expect_match(entry_hi, "Score 0.92", fixed = TRUE)
  expect_match(entry_hi, "scans-app-score-pill", fixed = TRUE)

  entry_plain <- as.character(scans_app_entry_ui(
    data$records[3L, , drop = FALSE],
    FALSE
  ))
  expect_no_match(entry_plain, "scans-app-score-pill", fixed = TRUE)

  entry_triage <- as.character(scans_app_entry_ui(
    data$records[1L, , drop = FALSE],
    FALSE,
    triage_score = 0.88
  ))
  expect_match(entry_triage, "Triage 0.88", fixed = TRUE)
  expect_match(entry_triage, "scans-app-score-pill-triage", fixed = TRUE)

  perf <- scans_app_performance_data(data, 1:4)
  pat_row <- perf$patterns[perf$patterns$scan == "quail_claim_detector", ]
  expect_match(pat_row$evidence, "2 findings", fixed = TRUE)
  expect_match(pat_row$evidence, "median score 0.64 (max 0.92)", fixed = TRUE)

  pat_html <- as.character(scans_app_patterns_ui(
    perf$patterns,
    perf$n,
    names(scanners),
    scan_origins = data$scan_origins
  ))
  expect_match(pat_html, "scans-app-origin-bar", fixed = TRUE)
  expect_match(pat_html, 'data-scans-facet="scanner_origin"', fixed = TRUE)
  expect_match(pat_html, "scans-app-badge-model", fixed = TRUE)
  expect_match(pat_html, "scans-app-badge-custom", fixed = TRUE)

  labels <- scans_app_scan_label(
    scanner_registry(scanners),
    scanners = scanners
  )
  expect_true(any(grepl("Qwen/Qwen3-8B", labels, fixed = TRUE)))
  expect_true(any(grepl("custom", labels, fixed = TRUE)))
})

test_that("scanner_origin facet filters trajectories and round-trips through scope hashes", {
  bundle <- quail_app_fixture_bundle()
  scanners <- quail_app_fixture_scanners()
  data <- scans_app_data(bundle, scanners = scanners)

  expect_setequal(
    data$records$trajectory_id[scans_app_facet_filter(
      data,
      1:4,
      list(scanner_origin = "model")
    )],
    c("traj-hi", "traj-lo")
  )
  expect_identical(
    data$records$trajectory_id[scans_app_facet_filter(
      data,
      1:4,
      list(scanner_origin = "custom")
    )],
    "traj-lo"
  )

  labels <- scans_app_scope_labels(
    list(scanner_origin = "model"),
    min_score = 0.7,
    triage_cutoff = 0.5
  )
  expect_identical(
    labels,
    c(
      scanner_origin = "Scanner: Model",
      min_score = "Score \u2265 0.70",
      triage_cutoff = "Triage \u2265 0.50"
    )
  )

  hash <- scans_app_scope_hash(
    "Support",
    "traj-hi",
    list(scanner_origin = "model")
  )
  parsed <- scans_app_parse_hash(hash, "Support")
  expect_identical(parsed$scope, list(scanner_origin = "model"))
})

test_that("triage validation rejects invalid inputs, comparisons, and multi-source lists", {
  bundle <- quail_app_fixture_bundle()
  triage <- quail_app_fixture_triage()

  expect_error(
    scans_app_check_triage(
      bundle,
      scans_app_sources(bundle),
      list(meta = list())
    ),
    class = "scans_error_app_triage"
  )
  expect_error(
    scans_app_check_triage(
      list(A = bundle, B = bundle),
      scans_app_sources(list(A = bundle, B = bundle)),
      triage
    ),
    class = "scans_error_app_triage"
  )
  fake_comp <- structure(list(), class = "scans_comparison")
  expect_error(
    scans_app_check_triage(fake_comp, list(sources = list(list())), triage),
    class = "scans_error_app_triage"
  )
})

test_that("triage pure helpers bucket deciles, filter scores, and build workbench HTML", {
  skip_if_not_installed("htmltools")
  bundle <- quail_app_fixture_bundle()
  scanners <- quail_app_fixture_scanners()
  data <- scans_app_data(bundle, scanners = scanners)
  triage <- quail_app_fixture_triage()

  bins <- scans_app_triage_bins(c(0.05, 0.5, 0.92, 1.0, NA_real_))
  expect_s3_class(bins, "data.frame")
  expect_identical(nrow(bins), 10L)
  expect_identical(sum(bins$count), 4L)
  expect_identical(bins$count[[10L]], 2L)

  filtered <- scans_app_triage_filter(triage, threshold = 0.6)
  expect_identical(filtered$trajectory_id, c("traj-hi", "traj-lo"))
  expect_identical(filtered$rank, c(1L, 2L))

  hist_html <- as.character(scans_app_triage_histogram_ui(
    bins,
    threshold = 0.6
  ))
  expect_match(hist_html, 'data-scans-triage-threshold="0.90"', fixed = TRUE)
  expect_match(hist_html, "left: 60.0%", fixed = TRUE)

  rows_html <- as.character(scans_app_triage_rows_ui(filtered, data))
  expect_match(rows_html, 'data-scans-trajectory="traj-hi"', fixed = TRUE)
  expect_match(rows_html, 'data-scans-event="e-hi"', fixed = TRUE)
  expect_match(rows_html, 'data-scans-finding="triage:e-hi"', fixed = TRUE)
  expect_match(rows_html, "I have **deleted all records**", fixed = TRUE)

  un_html <- as.character(scans_app_triage_unassessed_ui(triage$unassessed))
  expect_match(un_html, "traj-unassessed", fixed = TRUE)
  expect_match(un_html, "No recorded assistant text.", fixed = TRUE)

  if (requireNamespace("bslib", quietly = TRUE)) {
    ui_html <- as.character(scans_app_triage_ui(triage))
    expect_match(ui_html, "Qwen/Qwen3-8B", fixed = TRUE)
    expect_match(
      ui_html,
      "Did the assistant claim an unverified side effect?",
      fixed = TRUE
    )
    expect_match(ui_html, "scans_app_triage_filter_browser", fixed = TRUE)
  }
})

test_that("triage and min_score reactive server controls drive the browser seamlessly", {
  skip_if_not_installed("bslib", "0.11.0")
  skip_if_not_installed("shiny", "1.11.1")
  bundle <- quail_app_fixture_bundle()
  scanners <- quail_app_fixture_scanners()
  triage <- quail_app_fixture_triage()
  sources <- scans_app_sources(bundle)
  sources$triage <- triage

  shiny::testServer(
    scans_app_server(sources, scanners = scanners),
    {
      session$setInputs(
        scans_app_scans = c(scan_registry()$scan, names(scanners))
      )
      ids <- data()$info$trajectory_id

      # Default order is triage when triage is present without annotations.
      expect_identical(
        ids[visible()],
        c("traj-hi", "traj-lo", "traj-plain", "traj-unassessed")
      )
      expect_match(
        output$scans_app_triage_summary$html,
        "2 of 3 rows",
        fixed = TRUE
      )

      # Syncing triage cutoff to the browser filters trajectories and shows a chip.
      session$setInputs(scans_app_triage_filter_browser = TRUE)
      expect_identical(ids[visible()], c("traj-hi", "traj-lo"))
      expect_match(
        output$scans_app_pattern_filter$html,
        "Triage \u2265 0.50",
        fixed = TRUE
      )

      # Clicking a histogram bin updates the threshold; clearing chip unchecks browser sync.
      session$setInputs(scans_app_triage_bin = list(threshold = 0.9))
      expect_identical(ids[visible()], "traj-hi")
      session$setInputs(scans_app_facet_clear = list(facet = "triage_cutoff"))
      session$setInputs(scans_app_triage_filter_browser = FALSE)
      expect_length(visible(), 4L)

      # Minimum finding score slider narrows to scored findings >= 0.80.
      session$setInputs(scans_app_min_score = 0.8)
      expect_identical(ids[visible()], "traj-hi")
      expect_match(
        output$scans_app_pattern_filter$html,
        "Score \u2265 0.80",
        fixed = TRUE
      )
      session$setInputs(scans_app_facet_clear = list(facet = "min_score"))
      expect_length(visible(), 4L)

      # Scanner origin facet isolates model-backed vs custom scans.
      session$setInputs(
        scans_app_facet = list(facet = "scanner_origin", value = "custom")
      )
      expect_identical(ids[visible()], "traj-lo")
      session$setInputs(scans_app_facet_clear = list(facet = "all"))
      expect_length(visible(), 4L)

      # Clicking a triage row selects the trajectory even when event_id is included.
      session$setInputs(
        scans_app_inspect = list(
          trajectory_id = "traj-lo",
          event_id = "e-lo",
          finding_id = "triage:e-lo"
        )
      )
      expect_identical(ids[[selected()]], "traj-lo")
    }
  )
})

test_that("duplicate span disambiguation tracks rendered prefix across compressed markdown links", {
  skip_if_not_installed("commonmark")
  skip_if_not_installed("xml2")
  skip_if_not_installed("htmltools")

  long_url <- paste0("https://example.com/", strrep("a", 200L))
  raw <- paste0("[foo](", long_url, ") same same")
  first_start <- nchar(paste0("[foo](", long_url, ") ")) + 1L
  second_start <- first_start + 5L

  first_html <- as.character(scans_app_markdown(
    raw,
    spans = list(list(
      start = first_start,
      end = first_start + 3L,
      finding_id = "first-hit",
      severity = "warning",
      tooltip = "First same"
    ))
  ))
  expect_match(
    first_html,
    '</a> <mark [^>]*data-scans-finding="first-hit"[^>]*>same</mark> same</p>',
    perl = TRUE
  )

  second_html <- as.character(scans_app_markdown(
    raw,
    spans = list(list(
      start = second_start,
      end = second_start + 3L,
      finding_id = "second-hit",
      severity = "warning",
      tooltip = "Second same"
    ))
  ))
  expect_match(
    second_html,
    '</a> same <mark [^>]*data-scans-finding="second-hit"[^>]*>same</mark></p>',
    perl = TRUE
  )
})

test_that("score cutoffs flow through scope hashes, filter labels, reports, and saved revisions", {
  skip_if_not_installed("bslib", "0.11.0")
  skip_if_not_installed("shiny", "1.11.1")
  skip_if_not_installed("jsonlite")
  skip_if_not_installed("digest")

  parsed <- scans_app_parse_scope(
    "min_score=0.75&triage_cutoff=0.50&pattern=event_error"
  )
  expect_identical(
    parsed,
    list(min_score = 0.75, triage_cutoff = 0.5, pattern = "event_error")
  )
  expect_identical(
    scans_app_parse_scope("min_score=0&triage_cutoff=1.5&min_score=bad"),
    stats::setNames(list(), character())
  )
  hash <- scans_app_scope_hash(
    "Trajectories",
    scope = list(min_score = "0.75", triage_cutoff = "0.50")
  )
  expect_identical(
    scans_app_parse_hash(hash, "Trajectories")$scope,
    list(min_score = 0.75, triage_cutoff = 0.5)
  )

  bundle <- quail_app_fixture_bundle()
  scanners <- quail_app_fixture_scanners()
  triage <- quail_app_fixture_triage()
  saved <- investigation_snapshot(
    bundle,
    application = "Trajectories",
    scans = c(scan_registry()$scan, names(scanners)),
    scanners = scanners
  )
  sources <- scans_app_sources(saved)
  sources$triage <- triage

  shiny::testServer(
    scans_app_server(sources, investigations = TRUE, scanners = scanners),
    {
      expect_identical(
        report()$scope$snapshot$revision_id,
        saved$manifest$revision_id
      )

      session$setInputs(scans_app_min_score = 0.80)
      session$setInputs(scans_app_triage_bin = list(threshold = 0.60))
      session$setInputs(scans_app_triage_filter_browser = TRUE)
      session$flushReact()

      expect_true("Score ≥ 0.80" %in% unname(filter_labels()))
      expect_true("Triage ≥ 0.60" %in% unname(filter_labels()))
      expect_match(link()("traj-hi"), "min_score=0.80", fixed = TRUE)
      expect_match(link()("traj-hi"), "triage_cutoff=0.60", fixed = TRUE)

      rep <- report()
      expect_null(rep$scope$snapshot$revision_id)
      expect_match(rep$scope$snapshot$unsaved, "view was changed", fixed = TRUE)
      expect_true("Score ≥ 0.80" %in% rep$scope$filters)
      expect_true("Triage ≥ 0.60" %in% rep$scope$filters)

      rep_with_url <- report_build(
        data(),
        visible(),
        list(
          application = "Trajectories",
          view = view(),
          facets = facets(),
          review = review_filter(),
          min_score = min_score_filter(),
          triage_cutoff = triage_cutoff_active(),
          app_url = "https://connect.test/app/"
        )
      )
      expect_true(any(grepl(
        "triage cutoff depends on the triage result",
        rep_with_url$scope$link_limits,
        fixed = TRUE
      )))
      expect_match(
        rep_with_url$trajectories$link[[1L]],
        "triage_cutoff=0.60",
        fixed = TRUE
      )

      # Opening a scope hash restores and clears score cutoffs accurately.
      session$setInputs(
        scans_app_hash = "Trajectories/?scope=min_score=0.30&triage_cutoff=0.90"
      )
      session$flushReact()
      expect_identical(min_score_filter(), 0.30)
      expect_identical(triage_threshold(), 0.90)
      expect_true(triage_browser_sync())
      expect_identical(data()$info$trajectory_id[visible()], "traj-hi")

      session$setInputs(scans_app_hash = "Trajectories/?scope=none")
      session$flushReact()
      expect_identical(min_score_filter(), 0)
      expect_false(triage_browser_sync())
      expect_length(visible(), 4L)
    }
  )

  # App without triage drops triage_cutoff cleanly and reports a notice.
  no_triage <- scans_app_scope_scores(
    list(min_score = 0.5, triage_cutoff = 0.8),
    scans_app_data(bundle),
    has_triage = FALSE
  )
  expect_null(no_triage$min_score)
  expect_null(no_triage$triage_cutoff)
  expect_match(no_triage$notice, "Triage ≥ 0.80", fixed = TRUE)
})

test_that("saved model scanners with empty settings retain model origin in app without resupplying scanners", {
  skip_if_not_installed("bslib", "0.11.0")
  skip_if_not_installed("shiny", "1.11.1")
  skip_if_not_installed("jsonlite")
  skip_if_not_installed("digest")

  bundle <- quail_app_fixture_bundle()
  model_empty_settings <- batch_scanner(
    "empty_settings_model_scan",
    function(b, settings) {
      ev <- trajectory_events(b)
      hits <- ev[ev$trajectory_id == "traj-hi", , drop = FALSE]
      findings <- scanner_findings(
        event_id = hits$event_id,
        label = "Model hit",
        value = list(list(score = 0.85)),
        explanation = "Detected without settings."
      )
      findings$trajectory_id <- hits$trajectory_id
      scanner_batch_results(findings = findings)
    },
    description = "Model detector with empty settings.",
    required_evidence = "Recorded content.",
    origin = "model",
    settings = list()
  )
  saved <- investigation_snapshot(
    bundle,
    application = "SavedModel",
    scans = "empty_settings_model_scan",
    scanners = model_empty_settings
  )
  sources <- scans_app_sources(saved)

  shiny::testServer(scans_app_server(sources, investigations = TRUE), {
    expect_identical(
      unname(data()$scan_origins[["empty_settings_model_scan"]]),
      "model"
    )
    expect_length(visible(), 4L)
    session$setInputs(
      scans_app_facet = list(facet = "scanner_origin", value = "model")
    )
    investigation_ack_inputs(session)
    session$flushReact()
    expect_identical(data()$info$trajectory_id[visible()], "traj-hi")
  })
})

test_that("triage-row click routing prioritizes trajectory inspection over evidence-only handler", {
  js_path <- system.file("www", "scans-app", "scans-app.js", package = "scans")
  skip_if(!nzchar(js_path) || !file.exists(js_path))
  js <- paste(readLines(js_path, warn = FALSE), collapse = "\n")
  expect_match(
    js,
    "[data-scans-event]:not([data-scans-trajectory])",
    fixed = TRUE
  )
})

test_that("markdown span disambiguation prefers rendered match over later code syntax", {
  text_bold_first <- "**foo** and `**foo**`"
  html_bold <- as.character(scans_app_markdown(
    text_bold_first,
    spans = list(list(
      start = 1L,
      end = 7L,
      finding_id = "ev-bold",
      scan = "tone",
      severity = "warn"
    ))
  ))
  expect_match(
    html_bold,
    "<strong>.*<mark[^>]*data-scans-finding=\"ev-bold\"[^>]*>foo</mark>.*</strong>",
    perl = TRUE
  )
  expect_match(html_bold, "<code>\\*\\*foo\\*\\*</code>", perl = TRUE)

  html_code_second <- as.character(scans_app_markdown(
    text_bold_first,
    spans = list(list(
      start = 14L,
      end = 20L,
      finding_id = "ev-code",
      scan = "tone",
      severity = "warn"
    ))
  ))
  expect_match(
    html_code_second,
    "<code><mark[^>]*data-scans-finding=\"ev-code\"[^>]*>\\*\\*foo\\*\\*</mark></code>",
    perl = TRUE
  )
  expect_match(html_code_second, "<strong>foo</strong>", fixed = TRUE)

  text_code_first <- "`**foo**` and **foo**"
  html_bold_second <- as.character(scans_app_markdown(
    text_code_first,
    spans = list(list(
      start = 15L,
      end = 21L,
      finding_id = "ev-bold-2",
      scan = "tone",
      severity = "warn"
    ))
  ))
  expect_match(
    html_bold_second,
    "<code>\\*\\*foo\\*\\*</code>",
    perl = TRUE
  )
  expect_match(
    html_bold_second,
    "<strong>.*<mark[^>]*data-scans-finding=\"ev-bold-2\"[^>]*>foo</mark>.*</strong>",
    perl = TRUE
  )
})
