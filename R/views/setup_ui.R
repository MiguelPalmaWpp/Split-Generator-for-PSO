# Build independent Setup workflows without changing the module's input IDs.
# Model Update and Model Refresh remain unavailable pending validation.
build_setup_ui <- function(id) {
  ns <- NS(id)
  
  # Reuse one file-card structure across batch/manual Build and Update inputs.
  mk_file_card <- function(num, title, formats, input_ui, kind = NULL) {
    div(class = "file-card",
        div(class = "file-card-header",
            tags$span(num,   class = "file-card-num"),
            tags$span(title, class = "file-card-title")),
        tags$span(formats, class = "file-card-formats"),
        div(class = "mt-auto",
            input_ui,
            if (!is.null(kind)) uiOutput(ns(paste0(kind, "_file_status")))))
  }
  
  tagList(
    div(style = "display:none;", textInput(ns("app_mode"), NULL, "build")),
    navset_tab(
      id = ns("setup_workflow_tab"),
      nav_panel(
        "Model Build", value = "build",
    div(
      class = "setup-flow",

    card(
      class = "setup-files-card setup-files-section", fill = FALSE,
      card_header("Data Files"),
      div(
        class = "setup-file-actions-grid mb-3",
        div(
          class = "setup-base-files-column",
          div(
            class = "batch-file-card-wrap",
            mk_file_card("All", "Base Files", ".csv .zip .RData .xlsx .xls",
                         div(class = "batch-file-input",
                             fileInput(
                               ns("file_base_bundle"),
                               NULL,
                               accept = c(".csv", ".zip", ".RData", ".xlsx", ".xls"),
                               multiple = TRUE,
                               placeholder = "Select files"
                             )))
          ),
          uiOutput(ns("batch_upload_summary"))
        ),
        div(
          class = "file-card setup-session-restore-card",
          div(class = "file-card-header",
              tags$span("ZIP", class = "file-card-num"),
              tags$span("Load Previous Session", class = "file-card-title")),
          tags$span("SAGA export package", class = "file-card-formats"),
          div(class = "setup-session-restore-input",
              fileInput(ns("restore_session_zip"), NULL, accept = ".zip"))
        )
      ),
      layout_columns(
        col_widths = c(4, 4, 4), class = "mb-3",
        mk_file_card("1", "RAE Datafile",    ".csv .zip",
                     fileInput(ns("file_main"),       NULL, accept = c(".csv", ".zip")),
                     kind = "main"),
        mk_file_card("2", "Analytical Dataset", ".RData",
                     fileInput(ns("file_analytical"), NULL, accept = ".RData"),
                     kind = "analytical"),
        mk_file_card("3", "VOF Metadata",       ".csv",
                     fileInput(ns("file_vof"),        NULL, accept = ".csv"),
                     kind = "vof")
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        mk_file_card("4", "ModelDetails",    ".csv",
                     fileInput(ns("file_details"), NULL, accept = ".csv"),
                     kind = "details"),
        mk_file_card("5", "ROIs by Channel", ".csv .xlsx",
                     fileInput(ns("file_rois"),    NULL, accept = c(".csv", ".xlsx")),
                     kind = "rois"),
        div()
      ),
      uiOutput(ns("restore_session_preview"))
    ),

    uiOutput(ns("validation_card")),

    tags$details(
      class = "setup-validation-shell setup-source-qa-section",
      tags$summary(
        class = "setup-source-qa-toggle",
        tags$strong("Source Totals QA"),
        uiOutput(ns("source_qa_collapse_status")),
        tags$span(class = "setup-source-qa-action",
                  tags$span(class = "source-qa-toggle-show", "Show details"),
                  tags$span(class = "source-qa-toggle-hide", "Hide details"))
      ),
      div(class = "setup-source-qa-body",
          uiOutput(ns("source_qa_display")),
          uiOutput(ns("source_qa_filter_audit")),
          div(class = "source-qa-table", DT::DTOutput(ns("source_qa_table"))))
    ),

    card(
      class = "global-params-card setup-global-card",
      card_header("Global Parameters"),
      div(
        class = "setup-global-grid",
        div(
          class = "setup-global-main",
          uiOutput(ns("update_label_ui")),
          uiOutput(ns("update_label_hint")),
        conditionalPanel(
          condition = sprintf("input['%s'] != 'update'", ns("app_mode")),
          div(class = "mb-2",
              tags$label("Reporting Period", class = "form-label"),
              div(class = "ds-pill-group",
                  radioButtons(ns("period_preset"), NULL,
                               choices  = c("Last 52w" = "last52", "Last 13w" = "last13",
                                            "All Period" = "all", "Custom" = "custom"),
                               selected = "last52", inline = TRUE)))
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'update'", ns("app_mode")),
          div(class = "alert alert-info alert-sm p-2 mb-2",
              icon("circle-info"), " ",
              tags$strong("All Period — fixed in Model Update."),
              " All data in RAE Datafile is treated as focus period.",
              " Past data already carries the Before label from processing.")
        ),
          uiOutput(ns("custom_dates_ui")),
          uiOutput(ns("weight_variable_ui"))
        ),
        div(
          class = "setup-global-side",
          div(
            class = "setup-suffix-panel",
            div(class = "setup-panel-title", "Column Suffix Preview"),
            uiOutput(ns("suffix_preview"))
          ),
          div(
            class = "setup-period-panel",
            div(class = "setup-panel-title", "Reporting Period Preview"),
            uiOutput(ns("reporting_period_preview"))
          )
        )
      ),
      div(
        class = "setup-global-footer",
        uiOutput(ns("cross_section_info")),
        uiOutput(ns("validation_alerts"))
      )
    ),
    
    card(
      class = "setup-index-section",
      card_header(
        div(class = "setup-index-heading",
            icon("diagram-project"),
            div(tags$strong("Media Variable Index"),
                tags$span("Connection health across model inputs")))
      ),
      uiOutput(ns("media_index_display"))
    )
        )
      ),
      nav_panel(
        "Model Update", value = "update",
        div(
          class = "setup-workflow-placeholder",
          icon("clock-rotate-left"),
          tags$h2("Model Update is in development"),
          tags$p("This workflow is being prepared and is not available yet.")
        )
      ),
      nav_panel(
        "Model Refresh", value = "refresh",
        div(
          class = "setup-workflow-placeholder",
          icon("arrows-rotate"),
          tags$h2("Model Refresh is in development"),
          tags$p("This workflow is being prepared and is not available yet.")
        )
      )
    )
  )
}
