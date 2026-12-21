# Change the Update Label across Setup, Channels, Process, and Export. Runs in
# the app server because every module holds names that contain the label.
register_update_label_change <- function(input, session, setup_module, channels_module,
                                         process_module, export_module) {
  processed_results <- function() Filter(Negate(is.null), process_module$results())

  # Once there is SAP or processed data, a typed label waits for confirmation.
  observe({
    has_sap <- any(vapply(channels_module$channels(), function(cfg) {
      length(cfg$saved_merges %||% list()) > 0L
    }, logical(1)))
    setup_module$set_label_lock(has_sap || length(processed_results()) > 0L)
  })

  # Returns FALSE, without changing anything, when names cannot be converted.
  # `preset`: the period that will use the label, when an import changes both.
  change_update_label <- function(new, preset = NULL) {
    old <- setup_module$update_label_state()$current
    if (identical(old, new)) {
      setup_module$set_update_label(new, preset)
      return(TRUE)
    }
    if (isTRUE(process_module$qa_status()$batch_running)) {
      showNotification("The Update Label cannot change while channels are being processed.",
                       type = "warning", origin = "Update Label")
      return(FALSE)
    }
    channels <- channels_module$channels()
    results <- processed_results()
    has_names <- length(results) || any(vapply(channels, function(cfg) {
      length(cfg$saved_merges %||% list()) > 0L
    }, logical(1)))
    if (has_names) {
      plan <- plan_update_label_change(channels, results, old, new)
      if (nzchar(plan$problem)) {
        showNotification(paste0("Update Label not changed. ", plan$problem),
                         type = "error", origin = "Update Label")
        return(FALSE)
      }
      # Results that were current stay current: only names change.
      current <- process_module$capture_current()
      process_module$relabel_results(old, new)
      channels_module$relabel_merges(old, new)
      export_module$relabel_flags(old, new)
      setup_module$set_update_label(new, preset)
      process_module$mark_captured_current(current)
      showNotification(
        paste0("Update Label changed from ", old, " to ", new, ": ", plan$n_sap,
               " SAP group(s) and ", plan$n_results, " processed channel(s) renamed."),
        type = "message", origin = "Update Label"
      )
    } else {
      setup_module$set_update_label(new, preset)
    }
    TRUE
  }

  pending_change <- reactive({
    state <- setup_module$update_label_state()
    if (isTRUE(state$pending) && !identical(input$main_tabs %||% "setup", "setup")) state
  })

  observeEvent(pending_change(), {
    state <- pending_change()
    results <- processed_results()
    plan <- plan_update_label_change(channels_module$channels(), results,
                                     state$current, state$typed)
    stale <- length(process_module$qa_status()$stale_names %||% character(0))
    blocked <- nzchar(plan$problem)
    showModal(modalDialog(
      title = tagList(icon("triangle-exclamation"), " The Update Label changed"),
      div(
        class = "update-label-change",
        p("You changed it in Setup from ", strong(state$current), " to ",
          strong(if (nzchar(state$typed)) state$typed else "(blank)"), "."),
        if (blocked) {
          div(class = "alert alert-danger", plan$problem)
        } else {
          tagList(
            p("If you continue, it will be replaced in the whole project:"),
            tags$ul(
              tags$li(strong(plan$n_sap), " SAP group(s) and ", strong(plan$n_results),
                      " processed channel(s) will be renamed. SAP does not need to be redone."),
              tags$li("Splits Metadata and every exported file will use the new label."),
              tags$li("Activity, spend, and weights do not change."),
              tags$li("Files already downloaded keep the old label. Download SAP files ",
                      "again before editing them, and review anything already sent to PSO.")
            ),
            if (!is.null(plan$example)) div(
              class = "update-label-example",
              tags$code(plan$example[[1]]), icon("arrow-down"), tags$code(plan$example[[2]])
            ),
            if (stale > 0L) div(
              class = "alert alert-warning",
              paste0(stale, " channel(s) already need to be reprocessed because dates, data ",
                     "or rules changed. Changing the label does not replace that step.")
            ),
            if (length(plan$unlabeled)) div(
              class = "alert alert-warning",
              p(paste0(length(plan$unlabeled), " SAP name(s) do not end with \"",
                       state$current, "\" and will keep their name:")),
              tags$ul(lapply(utils::head(plan$unlabeled, 5L), tags$li)),
              if (length(plan$unlabeled) > 5L)
                p(paste0("and ", length(plan$unlabeled) - 5L, " more"))
            )
          )
        }
      ),
      footer = tagList(
        if (blocked) actionButton("btn_label_back", "Back to Setup", class = "btn-primary"),
        actionButton("btn_label_keep", paste0("Keep ", state$current),
                     class = "btn-outline-secondary"),
        if (!blocked) actionButton("btn_label_change", paste0("Change to ", state$typed),
                                   class = "btn-primary")
      ),
      size = "l", easyClose = FALSE
    ))
  })

  observeEvent(input$btn_label_change, {
    state <- setup_module$update_label_state()
    removeModal()
    if (isTRUE(state$pending) && !change_update_label(state$typed)) {
      setup_module$set_update_label(state$current)
    }
  })
  observeEvent(input$btn_label_keep, {
    removeModal()
    setup_module$set_update_label(setup_module$update_label_state()$current)
  })
  observeEvent(input$btn_label_back, {
    removeModal()
    bslib::nav_select("main_tabs", "setup", session = session)
  })

  change_update_label
}
