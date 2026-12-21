# "Previous / Next" bar at the bottom of every tab. Going back is always
# allowed; going forward needs the current step to be complete. Runs in the app
# server because each bar needs the state of its module and changes the tab.
tab_next_bar <- function(step) uiOutput(paste0("next_bar_", step))

register_tab_steps <- function(input, output, session, setup_module, channels_module,
                               process_module) {
  steps <- list(
    setup = list(
      title = "Setup", target = "channels", target_title = "Channels",
      state = function() {
        qa <- setup_module$qa_status()
        config <- setup_module$config()
        label <- setup_module$update_label_state()
        start <- config$start_report_date
        end <- config$end_report_date
        if (!identical(config$app_mode, "build")) {
          return(list(missing = "Use Model Build: Model Update and Model Refresh are still in development."))
        }
        list(missing = setup_step_missing(
          files_ready = qa$files_ready,
          missing_files = qa$missing_files,
          validation_status = qa$validation_status,
          media_ready = qa$media_ready,
          qa = setup_module$source_qa(),
          qa_current = setup_module$source_qa_current(),
          period_ready = length(start) == 1L && length(end) == 1L &&
            !is.na(start) && !is.na(end) && start <= end,
          label_problem = if (isTRUE(label$active)) update_label_problem(label$typed) else ""
        ))
      }
    ),
    channels = list(
      title = "Channels", target = "process", target_title = "Process",
      previous = "setup", previous_title = "Setup",
      state = function() {
        status <- channels_module$save_status()
        list(
          missing = channels_step_missing(status$included, status$unsaved),
          # The app cannot know which variables need splits, so it only reminds.
          note = if (length(status$included) && length(status$not_included)) {
            paste0(length(status$not_included), " available variable(s) are not included: ",
                   step_name_list(status$not_included), ".")
          }
        )
      }
    ),
    process = list(
      title = "Process", target = "export", target_title = "Export",
      previous = "channels", previous_title = "Channels",
      state = function() {
        qa <- process_module$qa_status()
        list(missing = process_step_missing(qa$total, qa$pending_names, qa$stale_names,
                                            qa$failed_names, qa$batch_running))
      }
    ),
    export = list(
      title = "Export", previous = "process", previous_title = "Process",
      state = function() list(missing = character(0))
    )
  )

  go_to <- function(tab) {
    bslib::nav_select("main_tabs", tab, session = session)
    session$sendCustomMessage("scrollToTop", list())
  }

  lapply(names(steps), function(id) {
    step <- steps[[id]]
    previous_id <- paste0("btn_previous_", id)
    button_id <- paste0("btn_next_", id)
    state <- reactive(step$state())

    output[[paste0("next_bar_", id)]] <- renderUI({
      current <- state()
      ready <- !length(current$missing)
      previous <- if (!is.null(step$previous)) actionButton(
        previous_id, tagList(icon("arrow-left"), paste0("Previous: ", step$previous_title)),
        class = "btn-outline-secondary tab-previous-button"
      )
      # Export is the last step: it has its own review, so the bar only goes back.
      if (is.null(step$target)) return(div(class = "tab-next-bar is-last", previous))
      button <- actionButton(
        button_id, tagList(paste0("Next: ", step$target_title), icon("arrow-right")),
        class = "btn-primary tab-next-button"
      )
      if (!ready) button <- tagAppendAttributes(button, disabled = "disabled")
      div(
        class = paste("tab-next-bar", if (ready) "is-ready" else "is-missing"),
        role = "status",
        previous,
        icon(if (ready) "circle-check" else "circle-exclamation", class = "tab-next-icon"),
        div(
          class = "tab-next-text",
          tags$strong(if (ready) paste(step$title, "is complete.") else "To continue:"),
          lapply(current$missing, function(item) tags$span(item)),
          if (!is.null(current$note)) tags$small(current$note)
        ),
        button
      )
    })

    observeEvent(input[[button_id]], {
      if (length(state()$missing)) return()
      if (!is.null(step$target)) go_to(step$target)
    }, ignoreInit = TRUE)
    observeEvent(input[[previous_id]], go_to(step$previous), ignoreInit = TRUE)
  })
  invisible(NULL)
}
