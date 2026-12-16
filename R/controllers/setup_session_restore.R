# Validate previous-session ZIPs and request a confirmed restore into the app.
register_setup_session_restore <- function(ctx) {
  stopifnot(is.list(ctx), is.environment(ctx$scope))
  evalq({
    restore_inspection <- reactiveVal(NULL)
    archive_data <- reactiveVal(NULL)
    restore_candidate <- reactiveVal(NULL)
    restore_requested <- reactiveVal(NULL)

    observeEvent(input$restore_session_zip$datapath, {
      zip_path <- input$restore_session_zip$datapath
      req(zip_path)
      archive_data(NULL)
      restore_candidate(NULL)
      restore_requested(NULL)
      removeModal()
      if (isTRUE(operation_status$is_busy())) {
        session$sendCustomMessage("resetFileInput", list(id = ns("restore_session_zip")))
        showModal(modalDialog(
          title = "An operation is running",
          p("Wait for the current operation to finish before restoring a session."),
          footer = modalButton("Close"), easyClose = FALSE, size = "m"
        ))
        restore_inspection(list(type = "invalid", message = "Another operation is running."))
        return()
      }

      inspection <- tryCatch(
        inspect_saga_export_zip(zip_path),
        error = function(e) list(
          type = "invalid",
          message = pso_public_error(e, "session.inspect", "The ZIP package could not be inspected.")
        )
      )
      if (identical(inspection$type, "legacy_missing_inputs")) {
        unlink(zip_path)
        session$sendCustomMessage("resetFileInput", list(id = ns("restore_session_zip")))
        inspection <- inspection[c("type", "message")]
        restore_inspection(inspection)
        showModal(modalDialog(
          title = "Legacy format detected",
          div(
            class = "setup-restore-modal-body",
            p("This ZIP contains results but not the source inputs needed to restore the session."),
            strong("Required ZIP structure"),
            pre(class = "setup-restore-zip-example",
                "deep_dives_splits_YYYYMMDD.zip\n|-- Inputs/\n    |-- RAE - original file\n    |-- Analytical - original file\n    |-- VOF - original file\n    |-- ModelDetails - original file"),
            p("Add those four original files inside Inputs/, or place the consolidated SAGA Inputs.RData bundle there instead."),
            p(class = "setup-restore-modal-note",
              "Then save and upload the updated ZIP. The active project remains unchanged.")
          ),
          footer = modalButton("Close"),
          easyClose = FALSE,
          size = "m"
        ))
        return()
      }

      if (inspection$type %in% c("snapshot_v1", "full_session")) {
        snapshot <- inspection$snapshot
        if (snapshot$schema_version >= 2L) {
          inputs <- inspection$inputs
          if (is.null(inputs)) {
            inspection <- list(type = "invalid",
                               message = "The ZIP does not contain readable source tables.")
          } else {
            snapshot$data <- c(snapshot$data, list(
              all_rags = inputs$rae,
              analytical = inputs$analytical,
              vof_data = inputs$vof,
              details_raw = inputs$model_details,
              channels_rois = inputs$rois
            ))
          }
        }
        required_sources <- c("all_rags", "analytical", "vof_data", "details_raw")
        if (inspection$type != "invalid" &&
            (!all(required_sources %in% names(snapshot$data)) ||
             !all(vapply(snapshot$data[required_sources], is.data.frame, logical(1))))) {
          inspection <- list(type = "invalid",
                             message = "The session snapshot is missing one or more source tables.")
        }
        if (inspection$type != "invalid") {
          restore_candidate(snapshot)
          restore_inspection(inspection)
          processed <- intersect(names(snapshot$results), names(snapshot$channels))
          showModal(modalDialog(
            title = "Restore previous session",
            div(
              class = "setup-restore-confirm",
              p("This package contains a complete SAGA session."),
              tags$ul(
                tags$li(paste(format(nrow(snapshot$data$all_rags), big.mark = ","),
                              "RAE source rows")),
                tags$li(paste(length(snapshot$channels), "channel configurations")),
                tags$li(paste(length(processed), "saved processed channel results")),
                tags$li(paste("Snapshot schema", snapshot$schema_version))
              ),
              p(class = "setup-restore-modal-note",
                "Restoring replaces the currently loaded project, including its files, channels, and processing results.")
            ),
            footer = tagList(
              actionButton(ns("restore_session_cancel"), "Cancel",
                           class = "btn-outline-secondary"),
              actionButton(ns("restore_session_confirm"), "Restore session",
                           class = "btn-primary")
            ),
            easyClose = FALSE,
            size = "m"
          ))
          return()
        }
      }

      if (identical(inspection$type, "legacy_results")) {
        loaded <- tryCatch(
          read_saga_archive_tables(zip_path,
                                   inspection = inspection),
          error = function(e) structure(
            list(message = pso_public_error(
              e, "session.read_archive", "The results archive could not be loaded."
            )), class = "saga_archive_error"
          )
        )
        if (inherits(loaded, "saga_archive_error")) {
          inspection <- list(type = "invalid", message = loaded$message)
        } else {
          archive_data(loaded)
        }
      }
      restore_inspection(inspection)
    }, ignoreInit = FALSE)

    observeEvent(input$restore_session_confirm, {
      snapshot <- restore_candidate()
      req(!is.null(snapshot))
      operation_status$start(
        "restore-session", "Restoring previous session",
        c("Preparing session", "Loading source data", "Restoring channels",
          "Restoring processed results", "Finalizing session"),
        total_items = length(snapshot$channels),
        detail = "Replacing the active project after confirmation"
      )
      operation_status$update(
        "Preparing session", 0.05,
        "Validating saved configuration and results"
      )
      restore_requested(snapshot)
      removeModal()
    }, ignoreInit = TRUE)

    observeEvent(input$restore_session_cancel, {
      restore_candidate(NULL)
      restore_inspection(NULL)
      reset_file_input("restore_session_zip")
      removeModal()
    }, ignoreInit = TRUE)

    output$restore_session_preview <- renderUI({
      inspection <- restore_inspection()
      if (is.null(inspection) || inspection$type %in% c("snapshot_v1", "full_session",
                                                        "legacy_missing_inputs")) return(NULL)
      if (identical(inspection$type, "invalid")) {
        return(div(class = "alert alert-danger", inspection$message))
      }
      archive <- archive_data()
      req(!is.null(archive))
      tabs <- lapply(seq_along(archive$tables), function(i) {
        tabPanel(
          title = names(archive$tables)[[i]],
          DT::DTOutput(ns(paste0("archive_table_", i)))
        )
      })
      div(
        class = "setup-restore-preview is-legacy",
        tags$strong("Legacy results archive (read-only)"),
        tags$p("This older ZIP has no saved channel configuration or processed session to restore."),
        tags$p(paste(length(inspection$files), "files loaded;",
                     length(archive$tables), "tables available.")),
        tags$div(class = "legacy-archive-inventory",
                 DT::DTOutput(ns("archive_inventory"))),
        do.call(tabsetPanel, c(list(id = ns("archive_table_tabs")), tabs))
      )
    })

    output$archive_inventory <- DT::renderDT({
      archive <- archive_data()
      req(!is.null(archive))
      DT::datatable(
        archive$inventory, rownames = FALSE, selection = "none", editable = FALSE,
        options = list(dom = "t", paging = FALSE, ordering = FALSE,
                       scrollX = TRUE, autoWidth = TRUE)
      )
    }, server = TRUE)

    observeEvent(archive_data(), {
      archive <- archive_data()
      req(!is.null(archive))
      for (i in seq_along(archive$tables)) {
        local({
          table_index <- i
          output[[paste0("archive_table_", table_index)]] <- DT::renderDT({
            current <- archive_data()
            req(!is.null(current), table_index <= length(current$tables))
            DT::datatable(
              current$tables[[table_index]], rownames = FALSE,
              selection = "none", editable = FALSE,
              options = list(pageLength = 15, lengthChange = TRUE,
                             scrollX = TRUE, autoWidth = TRUE, deferRender = TRUE)
            )
          }, server = TRUE)
        })
      }
    }, ignoreInit = TRUE)

    clear_restore_state <- function() {
      restore_candidate(NULL)
      restore_requested(NULL)
      restore_inspection(NULL)
      archive_data(NULL)
      reset_file_input("restore_session_zip")
      invisible(TRUE)
    }
  }, envir = ctx$scope)
}
