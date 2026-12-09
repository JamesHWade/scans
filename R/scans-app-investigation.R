scans_app_investigation_max_bytes <- function() {
  getOption("shiny.maxRequestSize", 50 * 1024^2)
}

scans_app_investigation_start <- function() {
  if (!is.null(getOption("shiny.maxRequestSize"))) {
    return(invisible(NULL))
  }
  old <- options(shiny.maxRequestSize = scans_app_investigation_max_bytes())
  shiny::onStop(function() options(old), session = NULL)
}

# A comparison's sides are fixed, so it offers no opening of another
# investigation (`open = FALSE`).
scans_app_investigation_panel <- function(open = TRUE) {
  max_bytes <- scans_app_investigation_max_bytes()
  limit <- if (identical(max_bytes, Inf)) {
    "Unlimited"
  } else {
    paste(format(max_bytes / 1024^2, trim = TRUE), "MiB")
  }
  bslib::accordion_panel(
    "Save or open",
    shiny::actionButton(
      "scans_app_save_investigation",
      "Save visible trajectories",
      class = "btn-sm btn-outline-primary mb-2",
      width = "100%"
    ),
    if (open) {
      shiny::fileInput(
        "scans_app_open_investigation",
        "Open an investigation",
        accept = ".json",
        width = "100%"
      )
    },
    htmltools::tags$small(
      class = "text-body-secondary d-block",
      if (open) {
        paste0(
          "Files include selected retained content. Opening stays in this session. Upload limit: ",
          limit,
          "."
        )
      } else {
        "Files include selected retained content."
      }
    )
  )
}

scans_app_investigation_ui <- function(open = TRUE) {
  htmltools::div(
    class = "scans-app-investigation",
    bslib::accordion(
      open = FALSE,
      class = "scans-app-options-accordion",
      scans_app_investigation_panel(open = open)
    ),
    shiny::uiOutput("scans_app_investigation_status")
  )
}

scans_app_investigation_status_ui <- function(
  saved,
  rescanned,
  uploaded,
  custom = character(),
  rescan = TRUE
) {
  if (is.null(saved)) {
    return(NULL)
  }
  unavailable <- setdiff(
    saved$settings$scans,
    investigation_rerunnable_scans(saved, custom)
  )
  htmltools::div(
    class = "scans-app-investigation-status",
    htmltools::tags$strong(paste("Opened:", saved$manifest$application)),
    htmltools::tags$p(
      if (rescanned) {
        "Showing a new analysis with the installed scanners. Save to create a revision."
      } else if (!rescan) {
        "Showing the saved analysis this comparison reports."
      } else {
        paste0(
          "Showing saved analysis from scans ",
          saved$manifest$package_version,
          ". Change scan settings below, then apply current scanners to reanalyse."
        )
      }
    ),
    if (rescan && length(unavailable)) {
      htmltools::tags$p(
        class = "scans-app-unavailable-scanners",
        paste0(
          "Some saved scanners are unavailable in this installation or session: ",
          paste(unavailable, collapse = ", "),
          if (rescanned) {
            ". They were not rerun, so this analysis has no results for them. "
          } else {
            ". Saved results remain visible; applying current scanners cannot rerun them. "
          },
          "A custom or model-backed scanner must be supplied again through scans_app(scanners = )."
        )
      )
    },
    htmltools::tags$small(paste(
      "Snapshot",
      substr(saved$manifest$snapshot_id, 8, 19)
    )),
    if (rescan && !rescanned) {
      shiny::actionButton(
        "scans_app_rescan_investigation",
        "Apply current scanners",
        width = "100%"
      )
    },
    if (uploaded) {
      shiny::actionButton(
        "scans_app_close_investigation",
        "Return to application",
        width = "100%"
      )
    }
  )
}

scans_app_investigation_save_ui <- function(saved) {
  count <- nrow(trajectory_info(saved$bundle))
  shiny::modalDialog(
    title = "Save investigation",
    htmltools::tags$p(paste0(
      count,
      " selected ",
      if (count == 1L) "trajectory" else "trajectories",
      " with saved findings, assessments, measurements, filters, and scanner settings."
    )),
    htmltools::tags$p(
      "Includes retained text, tool arguments and results, evaluations, metadata, and capture limits. Existing redactions remain; no additional anonymization is performed."
    ),
    htmltools::tags$p(
      "Unselected records and annotation history are excluded. Review the selected evidence before sharing this file."
    ),
    shiny::downloadButton("scans_app_download_investigation", "Download JSON"),
    footer = shiny::modalButton("Close"),
    easyClose = TRUE
  )
}

scans_app_investigation_view <- function(
  input,
  data,
  ids,
  selected,
  pattern,
  annotated,
  annotated_only
) {
  choices <- scans_app_filter_choices(data)
  source <- input$scans_app_source
  if (is.null(source) || identical(source, choices$source_all)) {
    source <- NULL
  }
  status <- input$scans_app_status
  if (is.null(status) || identical(status, choices$status_all)) {
    status <- NULL
  }
  if (
    identical(
      status,
      scans_app_filter_sentinel(data$records$status, "status-unknown")
    )
  ) {
    status <- NA_character_
  }
  list(
    query = input$scans_app_query %||% "",
    source_type = source,
    status = status,
    findings_only = isTRUE(input$scans_app_findings_only),
    annotated_only = annotated_only,
    annotation_ids = intersect(annotated, ids),
    pattern = pattern,
    sort = if (isTRUE(input$scans_app_sort %in% scans_app_sort_choices)) {
      input$scans_app_sort
    } else {
      "newest"
    },
    selected_trajectory_id = if (length(selected) == 1L && selected %in% ids) {
      selected
    } else {
      NULL
    },
    tab = input$scans_app_view %||% "application",
    priority = input$scans_app_priority %||% "elapsed"
  )
}

scans_app_restore_investigation <- function(
  saved,
  data,
  session,
  custom = character()
) {
  view <- saved$view
  choices <- scans_app_filter_choices(data)
  for (name in c(
    "source",
    "status",
    "query",
    "sort",
    "findings_only",
    "annotated_only",
    "scans",
    "repeat_threshold",
    "loop_threshold",
    "priority",
    "view"
  )) {
    shiny::freezeReactiveValue(session$input, paste0("scans_app_", name))
  }
  status <- scans_app_view_status_input(data, view$status)
  bslib::update_toolbar_input_select(
    "scans_app_source",
    choices = choices$source,
    selected = view$source_type %||% choices$source_all,
    session = session
  )
  bslib::update_toolbar_input_select(
    "scans_app_status",
    choices = choices$status,
    selected = status,
    session = session
  )
  bslib::update_toolbar_input_select(
    "scans_app_sort",
    choices = scans_app_browser_sort_choices,
    selected = view$sort,
    session = session
  )
  shiny::updateTextInput(session, "scans_app_query", value = view$query)
  bslib::update_switch(
    "scans_app_findings_only",
    value = view$findings_only,
    session = session
  )
  bslib::update_switch(
    "scans_app_annotated_only",
    value = view$annotated_only,
    session = session
  )
  shiny::updateCheckboxGroupInput(
    session,
    "scans_app_scans",
    selected = investigation_rerunnable_scans(saved, custom)
  )
  shiny::updateNumericInput(
    session,
    "scans_app_repeat_threshold",
    value = saved$settings$repeat_threshold
  )
  shiny::updateNumericInput(
    session,
    "scans_app_loop_threshold",
    value = saved$settings$loop_threshold
  )
  shiny::updateSelectInput(
    session,
    "scans_app_priority",
    selected = view$priority
  )
  bslib::nav_select("scans_app_view", view$tab, session = session)
}

scans_app_investigation_server <- function(
  input,
  output,
  session,
  state,
  investigations
) {
  shiny::observeEvent(
    input$scans_app_open_investigation,
    {
      shiny::req(investigations, !state$fixed_sides)
      file <- input$scans_app_open_investigation
      saved <- tryCatch(
        read_investigation(
          file$datapath,
          max_bytes = scans_app_investigation_max_bytes()
        ),
        error = function(cnd) {
          shiny::showNotification(
            "Could not open this investigation. Check its format, size, and integrity.",
            type = "error",
            session = session
          )
          NULL
        }
      )
      if (!is.null(saved)) {
        state$opened_investigation(saved)
        state$reload_revision(state$reload_revision() + 1L)
        state$revision(state$revision() + 1L)
      }
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$scans_app_close_investigation,
    {
      shiny::req(investigations)
      state$opened_investigation(NULL)
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$scans_app_rescan_investigation,
    {
      shiny::req(investigations, !state$fixed_sides)
      state$rescan_investigation(TRUE)
    },
    ignoreInit = TRUE
  )
  output$scans_app_investigation_status <- shiny::renderUI({
    scans_app_investigation_status_ui(
      state$active()$investigation,
      state$rescan_investigation(),
      !is.null(state$opened_investigation()),
      names(state$custom_scanners),
      rescan = !state$fixed_sides
    )
  })

  shiny::observeEvent(
    input$scans_app_save_investigation,
    {
      shiny::req(investigations)
      current <- state$data()
      entry <- state$active()
      if (
        is.null(current) || is.null(entry$bundle) || !length(state$visible())
      ) {
        shiny::showNotification(
          "Select at least one trajectory before saving.",
          type = "message",
          session = session
        )
        return()
      }
      ids <- current$info$trajectory_id[state$visible()]
      view <- scans_app_investigation_view(
        input,
        current,
        ids,
        state$selected_trajectory_id(),
        state$pattern_filter(),
        current$info$trajectory_id[state$annotated()],
        state$annotated_only()
      )
      previous <- entry$investigation
      source <- if (is.null(previous)) {
        list(read_info = entry$read_info, loaded_at = entry$loaded_at)
      } else {
        previous$manifest$source
      }
      version <- if (!is.null(previous) && !state$rescan_investigation()) {
        previous$manifest$package_version
      } else {
        as.character(utils::packageVersion("scans"))
      }
      saved <- tryCatch(
        investigation_build(
          entry$bundle,
          ids,
          state$application_id(),
          source,
          state$scan_config(),
          view,
          current[c("summaries", "findings", "assessments", "measures")],
          previous = previous,
          package_version = version,
          custom_scans = if (
            !is.null(previous) && !state$rescan_investigation()
          ) {
            investigation_custom_scans(previous)
          } else {
            names(state$custom_scanners)
          },
          model_scans = if (
            !is.null(previous) && !state$rescan_investigation()
          ) {
            investigation_model_scans(previous)
          } else {
            scanner_model_names(state$custom_scanners)
          }
        ),
        error = function(cnd) {
          shiny::showNotification(
            "Could not prepare the snapshot. Its data may use an unsupported type.",
            type = "error",
            session = session
          )
          NULL
        }
      )
      if (is.null(saved)) {
        return()
      }
      state$pending_investigation(saved)
      shiny::showModal(
        scans_app_investigation_save_ui(saved),
        session = session
      )
    },
    ignoreInit = TRUE
  )
  output$scans_app_download_investigation <- shiny::downloadHandler(
    filename = function() {
      paste0(
        "scans-",
        substr(state$pending_investigation()$manifest$revision_id, 8, 19),
        ".json"
      )
    },
    content = function(file) {
      shiny::req(investigations)
      write_investigation(state$pending_investigation(), file, overwrite = TRUE)
    },
    contentType = "application/json"
  )
}
