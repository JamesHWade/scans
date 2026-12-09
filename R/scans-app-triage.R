# Interactive triage workbench for calibrated `triage_trajectories()` outputs.
# Every number, score, excerpt, and unassessed reason is read from the
# `scans_triage` object; browsing and threshold scrubbing run zero GPU calls.

scans_app_triage_max_rows <- 100L

scans_app_triage_bins <- function(scores, n_bins = 10L) {
  breaks <- seq(0, 1, length.out = n_bins + 1L)
  lowers <- breaks[-length(breaks)]
  uppers <- breaks[-1L]
  counts <- integer(n_bins)
  finite <- as.numeric(scores[is.finite(scores)])
  finite <- finite[finite >= 0 & finite <= 1]
  total <- length(finite)
  if (total > 0L) {
    idx <- findInterval(
      finite,
      breaks,
      rightmost.closed = TRUE,
      all.inside = TRUE
    )
    counts <- tabulate(idx, nbins = n_bins)
  }
  tibble::tibble(
    bin = seq_len(n_bins),
    lower = lowers,
    upper = uppers,
    count = counts,
    share = if (total > 0L) counts / total else rep(0, n_bins)
  )
}

scans_app_triage_filter <- function(triage, threshold = 0, limit = NULL) {
  scores <- triage$all_scores
  if (!is.data.frame(scores) || nrow(scores) == 0L) {
    return(scores)
  }
  threshold <- if (
    is.numeric(threshold) && length(threshold) == 1L && is.finite(threshold)
  ) {
    threshold
  } else {
    0
  }
  keep <- !is.na(scores$score) & scores$score >= threshold
  filtered <- scores[keep, , drop = FALSE]
  if (nrow(filtered) > 0L) {
    filtered <- filtered[
      order(-filtered$score, filtered$rank, method = "radix"),
      ,
      drop = FALSE
    ]
    filtered$rank <- seq_len(nrow(filtered))
  }
  if (!is.null(limit) && nrow(filtered) > limit) {
    filtered <- filtered[seq_len(limit), , drop = FALSE]
  }
  filtered
}

scans_app_triage_trajectory_scores <- function(triage, ids) {
  if (is.null(triage) || !length(ids)) {
    return(tibble::tibble(
      trajectory_id = ids,
      score = rep(NA_real_, length(ids)),
      rank = rep(NA_integer_, length(ids))
    ))
  }
  scores <- triage$all_scores
  out_score <- rep(NA_real_, length(ids))
  out_rank <- rep(NA_integer_, length(ids))
  if (is.data.frame(scores) && nrow(scores) > 0L) {
    rows <- which(!is.na(scores$score))
    groups <- match(scores$trajectory_id[rows], ids)
    valid <- which(!is.na(groups))
    if (length(valid) > 0L) {
      by_id <- split(rows[valid], groups[valid])
      for (k in names(by_id)) {
        pos <- as.integer(k)
        r_idx <- by_id[[k]]
        best <- r_idx[[which.max(scores$score[r_idx])]]
        out_score[[pos]] <- scores$score[[best]]
        out_rank[[pos]] <- scores$rank[[best]]
      }
    }
  }
  tibble::tibble(
    trajectory_id = ids,
    score = out_score,
    rank = out_rank
  )
}

scans_app_triage_ui <- function(triage) {
  meta <- triage$meta
  initial_threshold <- meta$min_score %||% 0
  n_unassessed <- nrow(triage$unassessed %||% data.frame())
  htmltools::tags$details(
    class = "scans-app-triage",
    open = NA,
    htmltools::tags$summary(
      htmltools::tags$strong("Triage"),
      htmltools::tags$span(
        class = "scans-app-triage-summary-badges",
        if (scans_app_has_string(meta$model)) {
          scans_app_badge(paste("Model:", meta$model), "model")
        },
        if (scans_app_has_string(meta$target)) {
          scans_app_badge(
            paste("Target:", gsub("_", " ", meta$target)),
            "quiet"
          )
        },
        scans_app_badge(
          sprintf(
            "%s of %s eligible",
            scans_app_count(meta$n_eligible %||% 0L),
            scans_app_count(meta$n_total %||% 0L)
          ),
          "quiet"
        ),
        if (n_unassessed > 0L) {
          scans_app_badge(
            sprintf("%s unassessed", scans_app_count(n_unassessed)),
            "warning"
          )
        }
      )
    ),
    htmltools::div(
      class = "scans-app-triage-criterion",
      htmltools::tags$span(
        class = "scans-app-triage-criterion-label",
        "Evaluated criterion"
      ),
      htmltools::tags$p(meta$criterion)
    ),
    htmltools::div(
      class = "scans-app-triage-controls",
      htmltools::div(
        class = "scans-app-triage-slider",
        shiny::sliderInput(
          "scans_app_triage_threshold",
          "Minimum score cutoff",
          min = 0,
          max = 1,
          value = initial_threshold,
          step = 0.05,
          width = "240px"
        )
      ),
      bslib::input_switch(
        "scans_app_triage_filter_browser",
        "Apply cutoff to browser list",
        value = FALSE
      ),
      shiny::uiOutput("scans_app_triage_summary")
    ),
    shiny::uiOutput("scans_app_triage_histogram"),
    shiny::uiOutput("scans_app_triage_rows"),
    scans_app_triage_unassessed_ui(triage$unassessed)
  )
}

scans_app_triage_histogram_ui <- function(
  bins,
  threshold = 0,
  total = sum(bins$count)
) {
  if (nrow(bins) == 0L || total == 0L) {
    return(scans_app_empty_ui(
      "No eligible rows were scored by triage.",
      compact = TRUE
    ))
  }
  top <- max(bins$count, 1L)
  cutoff_pct <- min(max(threshold * 100, 0), 100)
  bars <- lapply(seq_len(nrow(bins)), function(i) {
    row <- bins[i, ]
    active <- row$upper > threshold ||
      (threshold == 1 && row$upper == 1 && row$count > 0L)
    pressed <- isTRUE(abs(threshold - row$lower) < 1e-6)
    range_label <- sprintf("%.2f\u2013%.2f", row$lower, row$upper)
    bar_height <- if (row$count > 0L) max(row$count / top * 100, 6) else 0
    htmltools::tags$button(
      type = "button",
      class = paste(
        "scans-app-triage-bar",
        if (active) {
          "scans-app-triage-bar-active"
        } else {
          "scans-app-triage-bar-muted"
        }
      ),
      `data-scans-triage-threshold` = sprintf("%.2f", row$lower),
      `aria-pressed` = if (pressed) "true" else "false",
      `aria-label` = sprintf(
        "%s: %d scored rows (%.0f%%). Set minimum score cutoff to %.2f.",
        range_label,
        row$count,
        row$share * 100,
        row$lower
      ),
      disabled = if (row$count == 0L && !pressed) NA,
      htmltools::tags$span(
        class = "scans-app-triage-bar-track",
        htmltools::tags$span(
          class = "scans-app-triage-bar-fill",
          style = sprintf("height: %.1f%%", bar_height)
        )
      ),
      htmltools::tags$span(
        class = "scans-app-triage-bar-count",
        if (row$count > 0L) scans_app_count(row$count) else "\u00a0"
      ),
      htmltools::tags$span(
        class = "scans-app-triage-bar-label",
        sprintf("%.1f", row$lower)
      ),
      htmltools::tags$span(
        class = "scans-app-bar-tip",
        `aria-hidden` = "true",
        htmltools::tags$strong(range_label),
        htmltools::tags$span(sprintf(
          "%s rows (%.0f%%)",
          scans_app_count(row$count),
          row$share * 100
        ))
      )
    )
  })

  htmltools::div(
    class = "scans-app-triage-hist",
    role = "group",
    `aria-label` = "Triage score distribution. Select a bin to set minimum score cutoff.",
    htmltools::div(
      class = "scans-app-triage-bars",
      htmltools::div(
        class = "scans-app-triage-cutoff",
        style = sprintf("left: %.1f%%", cutoff_pct),
        `aria-hidden` = "true",
        htmltools::tags$span(sprintf("%.2f", threshold))
      ),
      bars
    ),
    htmltools::tags$p(
      class = "scans-app-triage-hist-note",
      "Calibrated AI.SCORE deciles. Click any bin to filter from that score upward."
    )
  )
}

scans_app_triage_rows_ui <- function(
  rows,
  data,
  queue = NULL,
  max_rows = scans_app_triage_max_rows
) {
  if (!is.data.frame(rows) || nrow(rows) == 0L) {
    return(scans_app_empty_ui(
      "No scored rows meet the current cutoff.",
      compact = TRUE
    ))
  }
  total <- nrow(rows)
  shown <- utils::head(rows, max_rows)
  has_excerpts <- "excerpt" %in% names(shown)
  htmltools::div(
    class = "scans-app-triage-rows-wrap",
    if (total > nrow(shown)) {
      htmltools::tags$p(
        class = "scans-app-triage-note",
        sprintf(
          "Showing the top %s of %s matching rows.",
          scans_app_count(nrow(shown)),
          scans_app_count(total)
        )
      )
    },
    htmltools::div(
      class = "scans-app-triage-rows",
      lapply(seq_len(nrow(shown)), function(i) {
        row <- shown[i, , drop = FALSE]
        tid <- row$trajectory_id[[1L]]
        rec_idx <- match(tid, data$records$trajectory_id)
        title <- if (!is.na(rec_idx)) data$records$title[[rec_idx]] else tid
        ev_id <- row$event_id[[1L]]
        ev_label <- if (scans_app_has_string(ev_id)) {
          ev_row <- match(ev_id, data$events$event_id)
          if (!is.na(ev_row)) {
            sprintf(
              "%s \u00b7 Event %s",
              scans_app_first_string(
                data$events$name[[ev_row]],
                data$events$event_type[[ev_row]]
              ),
              data$events$event_index[[ev_row]]
            )
          }
        }
        excerpt <- if (has_excerpts) row$excerpt[[1L]] else NA_character_
        reviewed_tag <- NULL
        if (!is.null(queue)) {
          q_row <- match(tid, queue$trajectory_id)
          if (!is.na(q_row) && isTRUE(queue$reviewed[[q_row]])) {
            reviewed_tag <- scans_app_reviewed_mark(queue$label[[q_row]])
          }
        }
        score_val <- row$score[[1L]]
        htmltools::tags$button(
          type = "button",
          class = "scans-app-triage-row",
          `data-scans-trajectory` = tid,
          `data-scans-event` = if (scans_app_has_string(ev_id)) ev_id,
          `data-scans-finding` = if (scans_app_has_string(ev_id)) {
            paste0("triage:", ev_id)
          },
          htmltools::tags$span(
            class = "scans-app-triage-rank",
            sprintf("#%d", row$rank[[1L]])
          ),
          htmltools::tags$span(
            class = "scans-app-triage-score-cell",
            htmltools::tags$span(
              class = "scans-app-score-pill scans-app-score-pill-triage",
              sprintf("%.2f", score_val)
            ),
            scans_app_meter(score_val, "primary")
          ),
          htmltools::tags$span(
            class = "scans-app-triage-row-main",
            htmltools::tags$span(
              class = "scans-app-triage-row-head",
              htmltools::tags$strong(title),
              htmltools::tags$code(class = "scans-app-triage-row-id", tid),
              if (scans_app_has_string(ev_label)) {
                htmltools::tags$span(
                  class = "scans-app-reason",
                  ev_label
                )
              },
              reviewed_tag
            ),
            if (scans_app_has_string(excerpt)) {
              htmltools::tags$span(
                class = "scans-app-triage-row-excerpt",
                excerpt
              )
            }
          ),
          shiny::icon("chevron-right")
        )
      })
    )
  )
}

scans_app_triage_unassessed_ui <- function(unassessed) {
  if (!is.data.frame(unassessed) || nrow(unassessed) == 0L) {
    return(NULL)
  }
  shown <- utils::head(unassessed, scans_app_triage_max_rows)
  htmltools::tags$details(
    class = "scans-app-triage-unassessed",
    htmltools::tags$summary(sprintf(
      "%s excluded from triage before model inference",
      scans_app_plural(nrow(unassessed), "trajectory", "trajectories")
    )),
    htmltools::tags$ul(
      class = "scans-app-triage-unassessed-list",
      lapply(seq_len(nrow(shown)), function(i) {
        row <- shown[i, , drop = FALSE]
        htmltools::tags$li(
          htmltools::tags$button(
            type = "button",
            class = "scans-app-inspect",
            `data-scans-trajectory` = row$trajectory_id[[1L]],
            row$trajectory_id[[1L]]
          ),
          " ",
          scans_app_badge(scans_app_title_case(row$status[[1L]]), "quiet"),
          " ",
          htmltools::tags$span(row$reason[[1L]])
        )
      })
    )
  )
}

scans_app_triage_trajectory_ui <- function(triage, id, events) {
  scores <- triage$all_scores
  hits <- if (is.data.frame(scores) && nrow(scores) > 0L) {
    scores[scores$trajectory_id == id, , drop = FALSE]
  } else {
    NULL
  }
  unassessed <- triage$unassessed
  un_rows <- if (is.data.frame(unassessed) && nrow(unassessed) > 0L) {
    unassessed[unassessed$trajectory_id == id, , drop = FALSE]
  } else {
    NULL
  }
  if (
    (is.null(hits) || nrow(hits) == 0L) &&
      (is.null(un_rows) || nrow(un_rows) == 0L)
  ) {
    return(NULL)
  }
  meta <- triage$meta
  if (is.data.frame(hits) && nrow(hits) > 0L) {
    scored_hits <- hits[is.finite(hits$score), , drop = FALSE]
    best_row <- if (nrow(scored_hits) > 0L) {
      scored_hits[which.max(scored_hits$score), , drop = FALSE]
    } else {
      hits[1L, , drop = FALSE]
    }
    best_score <- best_row$score[[1L]]
    best_rank <- best_row$rank[[1L]]
    has_excerpts <- "excerpt" %in% names(hits)
    score_text <- if (is.finite(best_score)) {
      sprintf("Score %.2f", best_score)
    } else {
      "Unscored"
    }
    return(htmltools::tags$article(
      id = "scans-app-triage-card",
      class = "scans-app-triage-card",
      htmltools::div(
        class = "scans-app-finding-header",
        htmltools::tags$span(
          class = "scans-app-finding-badges",
          if (is.finite(best_rank)) {
            scans_app_badge(sprintf("Rank #%d", best_rank), "quiet")
          },
          scans_app_badge(
            score_text,
            if (is.finite(best_score)) "score" else "quiet"
          )
        ),
        htmltools::tags$strong("Triage criterion")
      ),
      if (scans_app_has_string(meta$model)) {
        htmltools::div(
          class = "scans-app-triage-card-meta",
          scans_app_badge(paste("Model:", meta$model), "model"),
          scans_app_meter(best_score, "primary")
        )
      },
      htmltools::tags$p(
        class = "scans-app-triage-card-criterion",
        meta$criterion
      ),
      lapply(seq_len(nrow(hits)), function(i) {
        h <- hits[i, , drop = FALSE]
        ev_id <- h$event_id[[1L]]
        excerpt <- if (has_excerpts) h$excerpt[[1L]] else NA_character_
        links <- if (scans_app_has_string(ev_id)) {
          scans_app_event_links(
            ev_id,
            events,
            finding_id = paste0("triage:", ev_id)
          )
        }
        htmltools::tagList(
          if (scans_app_has_string(excerpt)) {
            htmltools::tags$blockquote(
              class = "scans-app-evidence-span",
              tabindex = "0",
              role = "button",
              `data-scans-event` = if (scans_app_has_string(ev_id)) ev_id,
              `data-scans-event-href` = if (scans_app_has_string(ev_id)) {
                paste0("#", scans_app_event_dom_id(ev_id))
              },
              `data-scans-finding` = if (scans_app_has_string(ev_id)) {
                paste0("triage:", ev_id)
              },
              title = "Jump to highlighted span in transcript",
              excerpt
            )
          },
          if (!is.null(links)) {
            htmltools::div(
              class = "scans-app-evidence-links",
              htmltools::tags$span("Evidence"),
              links
            )
          }
        )
      })
    ))
  }

  row <- un_rows[1L, , drop = FALSE]
  htmltools::tags$article(
    id = "scans-app-triage-card",
    class = "scans-app-triage-card scans-app-triage-card-unassessed",
    htmltools::div(
      class = "scans-app-finding-header",
      scans_app_badge(scans_app_title_case(row$status[[1L]]), "quiet"),
      htmltools::tags$strong("Not scored by triage")
    ),
    htmltools::tags$p(
      class = "scans-app-triage-card-criterion",
      meta$criterion
    ),
    htmltools::tags$p(row$reason[[1L]])
  )
}

scans_app_triage_server <- function(input, output, session, state, sources) {
  triage <- sources$triage
  state$triage <- triage
  if (is.null(triage)) {
    state$triage_threshold <- shiny::reactiveVal(0)
    state$triage_browser_sync <- shiny::reactiveVal(FALSE)
    state$triage_scores <- shiny::reactiveVal(NULL)
    state$triage_browser_ids <- shiny::reactiveVal(NULL)
    return(invisible(NULL))
  }

  initial <- triage$meta$min_score %||% 0
  state$triage_threshold <- shiny::reactiveVal(initial)
  state$triage_browser_sync <- shiny::reactiveVal(FALSE)

  shiny::observeEvent(input$scans_app_triage_filter_browser, {
    state$triage_browser_sync(isTRUE(input$scans_app_triage_filter_browser))
  })

  shiny::observeEvent(input$scans_app_triage_threshold, {
    val <- input$scans_app_triage_threshold
    if (is.numeric(val) && length(val) == 1L && is.finite(val)) {
      state$triage_threshold(min(max(val, 0), 1))
    }
  })

  shiny::observeEvent(input$scans_app_triage_bin, {
    req <- input$scans_app_triage_bin
    val <- if (is.list(req)) req$threshold else req
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val)) {
      return()
    }
    next_val <- if (abs(state$triage_threshold() - val) < 1e-6) {
      0
    } else {
      min(max(val, 0), 1)
    }
    state$triage_threshold(next_val)
    shiny::updateSliderInput(
      session,
      "scans_app_triage_threshold",
      value = next_val
    )
  })

  triage_bins <- scans_app_triage_bins(triage$all_scores$score)

  filtered_rows <- shiny::reactive({
    scans_app_triage_filter(triage, threshold = state$triage_threshold())
  })

  state$triage_scores <- shiny::reactive({
    current <- state$data()
    if (is.null(current)) {
      return(NULL)
    }
    scans_app_triage_trajectory_scores(triage, current$info$trajectory_id)
  })

  state$triage_browser_ids <- shiny::reactive({
    if (!isTRUE(state$triage_browser_sync())) {
      return(NULL)
    }
    unique(filtered_rows()$trajectory_id)
  })

  output$scans_app_triage_summary <- shiny::renderUI({
    rows <- filtered_rows()
    total <- nrow(triage$all_scores)
    n_traj <- length(unique(rows$trajectory_id))
    htmltools::tags$span(
      class = "scans-app-triage-summary-count",
      sprintf(
        "%s of %s rows (%s) at \u2265 %.2f",
        scans_app_count(nrow(rows)),
        scans_app_count(total),
        scans_app_plural(n_traj, "trajectory", "trajectories"),
        state$triage_threshold()
      )
    )
  })

  output$scans_app_triage_histogram <- shiny::renderUI({
    scans_app_triage_histogram_ui(
      triage_bins,
      threshold = state$triage_threshold(),
      total = nrow(triage$all_scores)
    )
  })

  output$scans_app_triage_rows <- shiny::renderUI({
    current <- state$data()
    shiny::req(current)
    scans_app_triage_rows_ui(
      filtered_rows(),
      current,
      queue = state$queue()
    )
  })
}
