# Load exported ZIP contents into an isolated, read-only Setup browser.
register_setup_session_restore <- function(ctx) {
  stopifnot(is.list(ctx), is.environment(ctx$scope))
  evalq({
    restore_inspection <- reactiveVal(NULL)
    archive_data <- reactiveVal(NULL)

    observeEvent(input$restore_session_zip, {
      req(input$restore_session_zip$datapath)
      archive_data(NULL)
      removeModal()
      inspection <- tryCatch(
        inspect_saga_export_zip(input$restore_session_zip$datapath),
        error = function(e) list(
          type = "invalid",
          message = pso_public_error(e, "session.inspect", "The ZIP package could not be inspected.")
        )
      )
      if (identical(inspection$type, "legacy_missing_inputs")) {
        unlink(input$restore_session_zip$datapath)
        session$sendCustomMessage("resetFileInput", list(id = ns("restore_session_zip")))
        inspection <- inspection[c("type", "message")]
        showModal(modalDialog(
          title = "Legacy format detected",
          div(
            class = "setup-restore-modal-body",
            p("This ZIP contains results but not the source inputs needed to inspect or restore the session."),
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
      }
      if (inspection$type %in% c("legacy_results", "snapshot_v1", "full_session")) {
        loaded <- tryCatch(
          read_saga_archive_tables(input$restore_session_zip$datapath,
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
    }, ignoreInit = TRUE)

    output$restore_session_preview <- renderUI({
      inspection <- restore_inspection()
      if (is.null(inspection)) return(NULL)
      if (identical(inspection$type, "legacy_missing_inputs")) return(NULL)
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
        tags$strong(if (inspection$type %in% c("snapshot_v1", "full_session"))
          "Session archive (read-only)" else "Results archive (read-only)"),
        tags$p("All available content is loaded for viewing. The active project is unchanged."),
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

    list(archive_data = reactive(archive_data()))
  }, envir = ctx$scope)
}
