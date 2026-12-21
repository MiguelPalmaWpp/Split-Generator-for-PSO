# App-wide wiring. Each session gets independent Setup, Channels, Process,
# Export, performance cache, and operation-status state. The modules retain
# their public reactive contracts while global.R owns the worker pool.

server <- function(input, output, session) {
  # Message log times use the analyst's time zone, not the server's.
  observeEvent(input$client_timezone, {
    session$userData$client_timezone <- input$client_timezone
  })
  performance_cache <- new_performance_cache()
  operation_status <- new_operation_status(session)
  # Setup is the owner of uploaded source data and global configuration.
  setup_module <- mod_setup_server(
    "setup",
    performance_cache = performance_cache,
    operation_status = operation_status
  )
  # Channels edits per-channel rules and writes them back to shared state.
  channels_module <- mod_channels_server(
    "channels",
    data        = setup_module$data,
    media_index = setup_module$media_index,
    config      = setup_module$config,
    update_sap  = setup_module$update_sap,
    performance_cache = performance_cache
  )

  observe({
    setup_module$set_qa_channels(
      channels_module$channels(), setup_module$data()$data_signature
    )
  })

  # The toolbar imports metadata in two steps: parse/preview, then apply only
  # after the analyst confirms the proposed channel changes.
  splits_metadata_pending <- reactiveVal(NULL)
  splits_metadata_status  <- reactiveVal("current")

  output$dl_splits_metadata <- downloadHandler(
    filename = function()
      paste0("splits_metadata_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content = function(file) {
      cfg_data <- isolate(channels_module$channels())
      if (!length(cfg_data)) {
        readr::write_csv(data.frame(), file)
        return()
      }
      df <- export_splits_metadata_csv(cfg_data, isolate(setup_module$config()))
      readr::write_csv(df, file, na = "")
      splits_metadata_status("current")
    }
  )

  output$splits_metadata_status <- renderUI({
    status <- splits_metadata_status()
    cls <- switch(status,
                  needs_reprocess = "warn",
                  mismatch = "warn",
                  "ok")
    label <- switch(status,
                    needs_reprocess = "Needs reprocess",
                    mismatch = "Update label mismatch",
                    "Current")
    tags$span(label, class = paste("splits-metadata-badge", cls))
  })

  observeEvent(input$splits_metadata_file, {
    req(input$splits_metadata_file$datapath)
    tryCatch({
      parsed <- channels_module$read_splits_metadata_file(input$splits_metadata_file$datapath)
      preview <- channels_module$preview_splits_metadata_import(parsed)
      # One label in the file: the project takes it. It stays as a mismatch
      # only when the file mixes labels or the period (All) uses no label.
      mismatch <- preview$update_label_mismatch %||% character(0)
      config <- setup_module$config()
      periods <- setup_module$data()$dates_df$Period
      current_dates <- list(start = config$start_report_date, end = config$end_report_date)
      if (is.null(current_dates$start) || is.null(current_dates$end)) current_dates <- NULL
      current_period <- report_period_text(config$period_preset, current_dates)
      # The file's period is applied too. When the file does not say it, or its
      # dates are outside the data, it is chosen here instead of in Setup.
      period <- preview$report_period
      outside <- !is.null(period) && !report_period_in_data(period, periods)
      ask_period <- is.null(period) || outside
      new_period <- if (!ask_period) report_period_text(
        period$preset, report_period_dates(period$preset, periods, period$start, period$end)
      )
      period_changes <- !ask_period && !identical(new_period, current_period)
      uses_label <- ask_period || !identical(period$preset, "all")
      file_label <- if (length(preview$update_labels) == 1L && uses_label) preview$update_labels
      label_change <- if (length(mismatch) == 1L) file_label
      raw <- tryCatch(read_splits_metadata_raw(input$splits_metadata_file$datapath),
                      error = function(e) NULL)
      file_format <- if (is.null(raw)) "current" else splits_metadata_format(raw)
      splits_metadata_pending(list(
        parsed = parsed, preview = preview, label = file_label,
        period = if (!ask_period) period, raw = raw,
        file_name = input$splits_metadata_file$name
      ))
      n_results <- process_module$qa_status()$processed %||% 0L
      if (length(mismatch) && is.null(label_change)) splits_metadata_status("mismatch")

      badge <- function(value, label) {
        tags$span(paste(value, label), class = "splits-metadata-preview-badge")
      }
      showModal(modalDialog(
        title = tagList(icon("database"), " Import Splits Metadata"),
        div(
          class = "splits-metadata-preview",
          div(
            class = "splits-metadata-preview-grid",
            badge(preview$total, "channel configs"),
            badge(preview$breaks, "breaks"),
            badge(preview$renames %||% 0L, "renames"),
            badge(preview$merges, "merges"),
            badge(preview$updated, "will overwrite"),
            badge(preview$imported + preview$rebuilt, "new/imported"),
            badge(preview$skipped, "skipped"),
            if ((preview$inactive %||% 0L) > 0L)
              badge(preview$inactive, "inactive in ModelDetails")
          ),
          if (!is.null(label_change)) {
            div(
              class = "splits-metadata-preview-note",
              "The Update Label will change from ",
              strong(setup_module$update_label_state()$current), " to ", strong(label_change),
              ", the one used in this file."
            )
          } else if (length(mismatch)) {
            div(
              class = "splits-metadata-preview-warning",
              strong("Update label mismatch"),
              tags$p(
                paste0(
                  "This metadata was created with ",
                  paste(mismatch, collapse = ", "),
                  "; current setup is ",
                  setup_module$config()$update_label %||% "(blank)",
                  ". Merges may not reproduce until labels match."
                )
              )
            )
          } else {
            div(
              class = "splits-metadata-preview-note",
              "Import will update channels, breaks, renames and saved merges. It will not process automatically."
            )
          },
          if (!identical(file_format, "current")) {
            div(
              class = "splits-metadata-preview-note",
              strong("This file uses an older format."), " It can be imported as it is. ",
              "To keep using it, download it in the current format",
              if (ask_period) " with the reporting period chosen below", ":",
              div(class = "mt-2", downloadButton(
                "dl_splits_metadata_upgraded", "Download in current format",
                class = "btn-outline-primary btn-sm"
              ))
            )
          },
          if (ask_period) {
            div(
              class = "splits-metadata-preview-warning",
              strong("Choose the reporting period"),
              p(if (outside) {
                paste0("The period of this file, ",
                       report_period_text("custom", period[c("start", "end")]),
                       ", has no weeks in the loaded data.")
              } else "This file does not say which reporting period it used."),
              radioButtons("metadata_period_preset", NULL, inline = TRUE,
                           choices = stats::setNames(names(REPORT_PERIOD_PRESETS),
                                                     REPORT_PERIOD_PRESETS),
                           selected = config$period_preset),
              conditionalPanel(
                "input.metadata_period_preset == 'custom'",
                dateRangeInput("metadata_period_dates", NULL,
                               start = current_dates$start, end = current_dates$end)
              )
            )
          } else {
            div(
              class = "splits-metadata-preview-note",
              if (period_changes) {
                tagList("The reporting period will change from ", strong(current_period),
                        " to ", strong(new_period), ".",
                        if (n_results > 0L) paste0(
                          " ", n_results, " processed channel(s) will need to be reprocessed."))
              } else tagList("The reporting period stays at ", strong(current_period), ".")
            )
          }
        ),
        footer = tagList(
          modalButton("Cancel"),
          actionButton("btn_apply_splits_metadata", "Apply Import", class = "btn-primary")
        ),
        size = "m",
        easyClose = FALSE
      ))
    }, error = function(e) {
      splits_metadata_pending(NULL)
      pso_public_error(e, "metadata.import", "")
      showNotification(paste0("Splits Metadata could not be read: ", conditionMessage(e)),
                       type = "error", duration = 8, origin = "Splits Metadata import")
    })
  }, ignoreInit = TRUE)

  # The period is the file's own, or the one chosen in the import window.
  chosen_metadata_period <- function(pending) {
    if (!is.null(pending$period)) return(pending$period)
    period <- list(preset = input$metadata_period_preset %||% "last52")
    if (identical(period$preset, "custom")) {
      range <- as.Date(input$metadata_period_dates)
      period <- list(preset = "custom", start = range[1], end = range[2])
    }
    period
  }

  output$dl_splits_metadata_upgraded <- downloadHandler(
    filename = function() {
      name <- tools::file_path_sans_ext(splits_metadata_pending()$file_name %||% "splits_metadata")
      paste0(name, "_current.csv")
    },
    content = function(file) {
      pending <- splits_metadata_pending()
      period <- chosen_metadata_period(pending)
      if (identical(period$preset, "custom") &&
          (anyNA(c(period$start, period$end)) || period$end < period$start)) {
        stop("Choose valid start and end dates before downloading.")
      }
      readr::write_csv(upgrade_splits_metadata(pending$raw, period), file, na = "")
      showNotification("Splits Metadata saved in the current format.", type = "message",
                       origin = "Splits Metadata import")
    }
  )

  observeEvent(input$btn_apply_splits_metadata, {
    pending <- splits_metadata_pending()
    req(pending$parsed)
    preview <- pending$preview %||% list()
    tryCatch({
      period <- chosen_metadata_period(pending)
      if (is.null(pending$period)) {
        if (identical(period$preset, "custom")) {
          range <- c(period$start, period$end)
          if (anyNA(range) || range[2] < range[1] ||
              !report_period_in_data(period, setup_module$data()$dates_df$Period)) {
            showNotification("Choose start and end dates that include weeks of the loaded data.",
                             type = "error", origin = "Splits Metadata import")
            return()
          }
        }
      }
      label <- if (!identical(period$preset, "all")) pending$label
      if (!is.null(label)) {
        if (isTRUE(setup_module$update_label_state()$active)) {
          if (!change_update_label(label, period$preset)) return()
        } else {
          # All Period results have no label, so there is nothing to rename.
          setup_module$set_update_label(label, period$preset)
        }
      }
      setup_module$set_report_period(period$preset, period$start, period$end)
      channels_module$apply_splits_metadata_import(pending$parsed)
      removeModal()
      splits_metadata_pending(NULL)
      if (length(preview$update_label_mismatch %||% character(0)) &&
          is.null(label)) {
        splits_metadata_status("mismatch")
      } else {
        splits_metadata_status("needs_reprocess")
      }
      showNotification("Splits Metadata imported. Review channels, then process when ready.",
                       type = "message", duration = 6, origin = "Splits Metadata import")
    }, error = function(e) {
      pso_public_error(e, "metadata.apply", "")
      showNotification(paste0("Splits Metadata could not be applied. No changes were saved. ",
                              conditionMessage(e)),
                       type = "error", duration = 8, origin = "Splits Metadata import")
    })
  }, ignoreInit = TRUE)
  # Process consumes setup data and channel rules, then exposes results.
  process_module <- mod_process_server(
    "process",
    data          = setup_module$data,
    config        = setup_module$config,
    channels      = channels_module$channels,
    update_merges = channels_module$update_merges,
    config_import_event = channels_module$config_import_event,
    performance_cache = performance_cache,
    operation_status = operation_status
  )

  observeEvent(setup_module$restore_requested(), {
    snapshot <- setup_module$restore_requested()
    req(!is.null(snapshot))
    tryCatch({
      operation_status$update(
        "Loading source data", 0.25,
        "Installing the saved input tables and rebuilding the Media Variable Index"
      )
      setup_module$restore_snapshot(snapshot)
      operation_status$update(
        "Restoring channels", 0.55,
        paste("Loading", length(snapshot$channels), "saved channel configurations")
      )
      channels_module$restore_channels(snapshot$channels)
      operation_status$update(
        "Restoring processed results", 0.78,
        paste("Loading", length(snapshot$results), "saved channel results")
      )
      process_module$restore_results(snapshot)
      operation_status$update("Finalizing session", 0.95,
                               "Refreshing Setup validation and session state")
      setup_module$clear_restore_state()
      operation_status$complete(
        paste0("Session restored: ", length(snapshot$channels),
               " channels and ", length(snapshot$results), " saved results loaded."),
        auto_close_ms = 3000L
      )
      showNotification(
        paste0("Session restored: ", length(snapshot$channels),
               " channels and ", length(snapshot$results), " saved results loaded."),
        type = "message", duration = 6
      )
    }, error = function(e) {
      setup_module$clear_restore_state()
      public_error <- pso_public_error(
        e, "session.restore", "The previous session could not be restored."
      )
      operation_status$fail("The previous session could not be restored.", public_error)
      showNotification(public_error, type = "error", duration = 10)
    })
  }, ignoreInit = TRUE)

  observe({
    qa <- process_module$qa_status()
    if (is.null(qa) || !length(channels_module$channels())) return()
    all_current <- (qa$total %||% 0L) > 0L &&
      (qa$processed %||% 0L) >= (qa$total %||% 0L) &&
      (qa$pending %||% 0L) == 0L &&
      (qa$stale %||% 0L) == 0L &&
      (qa$failed %||% 0L) == 0L
    if (isTRUE(all_current)) {
      splits_metadata_status("current")
    }
  })
  # Export reads processed results and builds the downloadable package.
  export_module <- mod_export_server(
    "export",
    results       = process_module$results,
    clean_results = process_module$clean_results,
    data          = setup_module$data,
    config        = setup_module$config,
    channels      = channels_module$channels,
    process_qa    = process_module$qa_status,
    result_versions = process_module$result_versions,
    process_diagnostics = process_module$process_diagnostics,
    performance_cache = performance_cache,
    operation_status = operation_status
  )
  change_update_label <- register_update_label_change(
    input, session, setup_module, channels_module, process_module, export_module
  )
  register_tab_steps(input, output, session, setup_module, channels_module, process_module)
 # --- App ready notification ---
  session$onFlushed(function() {
    showNotification(
      tagList(icon("circle-check"), " App ready"),
      type = "message", duration = 2)
  }, once = TRUE)
 # --- Cleanup on session end ---
  session$onSessionEnded(function() {
    pso_cache_reset(performance_cache)
    gc(verbose = FALSE, full = TRUE)
  })
}
