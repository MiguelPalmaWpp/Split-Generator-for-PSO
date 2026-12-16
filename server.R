# App-wide wiring. Each session gets independent Setup, Channels, Process,
# Export, performance cache, and operation-status state. The modules retain
# their public reactive contracts while global.R owns the worker pool.

server <- function(input, output, session) {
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
      splits_metadata_pending(list(parsed = parsed, preview = preview))
      mismatch <- preview$update_label_mismatch %||% character(0)
      if (length(mismatch)) splits_metadata_status("mismatch")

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
          if (length(mismatch)) {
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
      showNotification(pso_public_error(
        e, "metadata.import", "Splits Metadata could not be read. Check its format and columns."
      ),
                       type = "error", duration = 8)
    })
  }, ignoreInit = TRUE)

  observeEvent(input$btn_apply_splits_metadata, {
    pending <- splits_metadata_pending()
    req(pending$parsed)
    preview <- pending$preview %||% list()
    tryCatch({
      channels_module$apply_splits_metadata_import(pending$parsed)
      removeModal()
      splits_metadata_pending(NULL)
      if (length(preview$update_label_mismatch %||% character(0))) {
        splits_metadata_status("mismatch")
      } else {
        splits_metadata_status("needs_reprocess")
      }
      showNotification("Splits Metadata imported. Review channels, then process when ready.",
                       type = "message", duration = 6)
    }, error = function(e) {
      showNotification(pso_public_error(
        e, "metadata.apply", "Splits Metadata could not be applied. No changes were saved."
      ),
                       type = "error", duration = 8)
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
  mod_export_server(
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
