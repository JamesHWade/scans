# Facets narrow the cohort from the overview: a time bucket, a tool, a user,
# or a model. They are session state and are not written to saved
# investigations, whose trajectory selection already reflects them.
scans_app_facet_names <- c(
  "day",
  "tool",
  "tool_failed",
  "user",
  "model",
  "kind",
  "provenance",
  "route",
  "scanner_origin"
)

scans_app_origin_labels <- c(
  builtin = "Built-in",
  model = "Model",
  custom = "Custom"
)

# Clicking the active value again clears it. A failed-tool request names the
# tool as its value; without one it means any failed tool call.
scans_app_facet_toggle <- function(facets, facet, value) {
  if (identical(facet, "tool_failed")) {
    tool <- if (scans_app_has_string(value)) value
    active <- isTRUE(facets$tool_failed) && identical(facets[["tool"]], tool)
    facets$tool <- if (active) NULL else tool
    facets$tool_failed <- if (active) NULL else TRUE
    return(scans_app_facet_list(facets))
  }
  if (!scans_app_has_string(value)) {
    return(facets)
  }
  active <- identical(facets[[facet]], value) &&
    !(facet == "tool" && isTRUE(facets$tool_failed))
  facets[[facet]] <- if (active) NULL else value
  if (facet == "tool") {
    facets$tool_failed <- NULL
  }
  scans_app_facet_list(facets)
}

# Removing the last entry leaves an empty named list; keep "no facets" one
# value so reactives do not see a change.
scans_app_facet_list <- function(facets) {
  if (length(facets)) facets else list()
}

scans_app_facet_values <- function(data, facet) {
  switch(
    facet,
    day = c(
      cohort_bucket_key(data$records$active_at, "day"),
      cohort_bucket_key(data$records$active_at, "hour")
    ),
    tool = cohort_label(data$tool_calls$tool),
    user = cohort_label(data$records$user),
    model = cohort_label(data$records$model),
    kind = data$interventions$kind,
    provenance = data$exchanges$provenance_class,
    route = data$exchanges$route_signature,
    scanner_origin = {
      scans <- unique(data$findings$scan)
      origins <- data$scan_origins[scans]
      origins[is.na(origins)] <- "builtin"
      unname(origins)
    }
  )
}

# Drop values the loaded snapshot no longer contains.
scans_app_facet_validate <- function(data, facets) {
  for (facet in setdiff(names(facets), "tool_failed")) {
    if (
      !facet %in% scans_app_facet_names ||
        !facets[[facet]] %in% scans_app_facet_values(data, facet)
    ) {
      facets[[facet]] <- NULL
      if (facet == "tool") facets$tool_failed <- NULL
    }
  }
  if (isTRUE(facets$tool_failed) && !any(data$tool_calls$failed)) {
    facets$tool_failed <- NULL
  }
  scans_app_facet_list(facets)
}

scans_app_facet_filter <- function(data, indices, facets) {
  records <- data$records[indices, , drop = FALSE]
  keep <- rep(TRUE, length(indices))
  if (!is.null(facets$day)) {
    unit <- cohort_bucket_key_unit(facets$day)
    keep <- keep &
      cohort_bucket_key(records$active_at, unit) %in% facets$day
  }
  if (!is.null(facets[["tool"]]) || isTRUE(facets$tool_failed)) {
    calls <- data$tool_calls
    if (!is.null(facets[["tool"]])) {
      calls <- calls[
        cohort_label(calls$tool) == facets[["tool"]],
        ,
        drop = FALSE
      ]
    }
    if (isTRUE(facets$tool_failed)) {
      calls <- calls[calls$failed, , drop = FALSE]
    }
    keep <- keep & records$trajectory_id %in% calls$trajectory_id
  }
  if (!is.null(facets$user)) {
    keep <- keep & cohort_label(records$user) == facets$user
  }
  if (!is.null(facets$model)) {
    keep <- keep & cohort_label(records$model) == facets$model
  }
  if (!is.null(facets$kind)) {
    keep <- keep &
      records$trajectory_id %in%
        data$interventions$trajectory_id[
          data$interventions$kind %in% facets$kind
        ]
  }
  # A conversation matches when at least one of its exchanges does.
  if (!is.null(facets$provenance)) {
    keep <- keep &
      records$trajectory_id %in%
        data$exchanges$trajectory_id[
          data$exchanges$provenance_class %in% facets$provenance
        ]
  }
  if (!is.null(facets$route)) {
    keep <- keep &
      records$trajectory_id %in%
        data$exchanges$trajectory_id[
          data$exchanges$route_signature %in% facets$route
        ]
  }
  if (!is.null(facets$scanner_origin)) {
    origins <- data$scan_origins[data$findings$scan]
    origins[is.na(origins)] <- "builtin"
    keep <- keep &
      records$trajectory_id %in%
        data$findings$trajectory_id[origins == facets$scanner_origin]
  }
  indices[keep]
}

scans_app_bucket_label <- function(key) {
  hourly <- cohort_bucket_key_unit(key) == "hour"
  time <- as.POSIXct(
    key,
    format = if (hourly) "%Y-%m-%dT%H" else "%Y-%m-%d",
    tz = "UTC"
  )
  format(time, if (hourly) "%b %d %H:00" else "%b %d", tz = "UTC")
}

# Chip labels for the active scope, keyed by what removing the chip clears.
scans_app_scope_labels <- function(
  facets,
  pattern = NULL,
  findings_only = FALSE,
  review = list(),
  min_score = NULL,
  triage_cutoff = NULL
) {
  c(
    if (!is.null(pattern)) {
      c(pattern = paste("Finding:", gsub("_", " ", pattern)))
    },
    if (!is.null(facets$scanner_origin)) {
      c(
        scanner_origin = paste(
          "Scanner:",
          scans_app_origin_labels[[facets$scanner_origin]] %||%
            facets$scanner_origin
        )
      )
    },
    if (isTRUE(findings_only)) c(findings = "With findings"),
    if (
      is.numeric(min_score) &&
        length(min_score) == 1L &&
        is.finite(min_score) &&
        min_score > 0
    ) {
      c(min_score = sprintf("Score \u2265 %.2f", min_score))
    },
    if (
      is.numeric(triage_cutoff) &&
        length(triage_cutoff) == 1L &&
        is.finite(triage_cutoff)
    ) {
      c(triage_cutoff = sprintf("Triage \u2265 %.2f", triage_cutoff))
    },
    if (!is.null(review$state)) {
      c(review = if (review$state == "needs") "Needs review" else "Reviewed")
    },
    if (!is.null(review$label)) {
      c(review_label = paste("Label:", review$label))
    },
    if (isTRUE(facets$tool_failed)) {
      c(
        tool = if (is.null(facets[["tool"]])) {
          "Any tool call failed"
        } else {
          paste(facets[["tool"]], "failed")
        }
      )
    } else if (!is.null(facets[["tool"]])) {
      c(tool = paste("Tool:", facets[["tool"]]))
    },
    if (!is.null(facets$day)) c(day = scans_app_bucket_label(facets$day)),
    if (!is.null(facets$kind)) {
      c(kind = cohort_scan_word("run_intervention", "label", facets$kind))
    },
    if (!is.null(facets$provenance)) {
      c(
        provenance = paste(
          "Provenance:",
          tolower(cohort_provenance_classes[[facets$provenance]])
        )
      )
    },
    if (!is.null(facets$route)) c(route = paste("Route:", facets$route)),
    if (!is.null(facets$user)) c(user = paste("User:", facets$user)),
    if (!is.null(facets$model)) c(model = paste("Model:", facets$model))
  )
}

scans_app_scope_chips_ui <- function(labels) {
  if (!length(labels)) {
    return(NULL)
  }
  htmltools::div(
    class = "scans-app-scope-chips",
    role = "group",
    `aria-label` = "Active filters",
    lapply(names(labels), function(name) {
      htmltools::tags$button(
        type = "button",
        class = "scans-app-chip",
        `data-scans-facet-clear` = name,
        `aria-label` = paste("Remove filter:", labels[[name]]),
        htmltools::tags$span(labels[[name]]),
        htmltools::tags$span(
          class = "scans-app-chip-x",
          `aria-hidden` = "true",
          "\u00d7"
        )
      )
    }),
    if (length(labels) > 1L) {
      htmltools::tags$button(
        type = "button",
        class = "scans-app-chip-clear",
        `data-scans-facet-clear` = "all",
        "Clear all"
      )
    }
  )
}

scans_app_no_label <- "(no label)"
