# Reconcile each modeled channel before enabling downstream workflow tabs.
# Results and cache entries belong to the current Shiny session.
build_source_qa_overview <- function(checks, cross_cols) {
  rows <- lapply(checks, function(check) {
    if (identical(check$status, "ok")) return(NULL)
    if (check$status %in% c("error", "missing_source")) {
      return(data.frame(
        Channel = check$channel, Analytical = NA_real_,
        `Filtered RAE` = NA_real_, Difference = NA_real_,
        `Periods affected` = NA_integer_,
        Diagnosis = if (identical(check$status, "missing_source"))
          check$summary$message else paste0(
            "Validation error: ",
            check$summary$message %||% "Source comparison failed."
          ),
        check.names = FALSE
      ))
    }
    detail <- check$detail
    key_cols <- setdiff(names(detail), c(
      "Period", "ModelTotal", "RAEEffectiveTotal", "Difference", "Status"
    ))
    summary <- detail %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(key_cols))) %>%
      dplyr::summarise(
        Analytical = sum(.data$ModelTotal, na.rm = TRUE),
        `Filtered RAE` = sum(.data$RAEEffectiveTotal, na.rm = TRUE),
        Difference = Analytical - `Filtered RAE`,
        `Periods affected` = dplyr::n_distinct(.data$Period[.data$Status != "OK"]),
        Diagnosis = if (any(.data$Status == "Extra RAE key"))
          "RAE-only key" else "Totals differ",
        .groups = "drop"
      ) %>%
      dplyr::filter(.data[["Periods affected"]] > 0L)
    if (nrow(summary)) summary$Channel <- check$channel
    conflict_count <- check$diagnostics$analytical_conflicting_keys %||% 0L
    conflict <- if (conflict_count > 0L) data.frame(
      Channel = check$channel, Analytical = NA_real_,
      `Filtered RAE` = NA_real_, Difference = NA_real_,
      `Periods affected` = NA_integer_,
      Diagnosis = paste(conflict_count,
                        "Analytical keys contain conflicting repeated values."),
      check.names = FALSE
    ) else NULL
    dplyr::bind_rows(summary, conflict)
  })
  overview <- dplyr::bind_rows(rows)
  if (!nrow(overview)) return(overview)
  key_cols <- setdiff(names(overview), c(
    "Channel", "Analytical", "Filtered RAE", "Difference",
    "Periods affected", "Diagnosis"
  ))
  key_cols <- c(intersect(cross_cols, key_cols), setdiff(key_cols, cross_cols))
  overview[, c("Channel", key_cols, "Analytical", "Filtered RAE",
               "Difference", "Periods affected", "Diagnosis"), drop = FALSE]
}

# Only modeled rows with an explicit non-Linear, non-Log curve enter source QA.
source_qa_eligible_names <- function(details) {
  required <- c("VariableName", "Type", "FunctionForm")
  if (!is.data.frame(details) || !all(required %in% names(details))) {
    return(character(0))
  }
  form <- trimws(as.character(details$FunctionForm))
  eligible <- model_details_type_is_modelled(details$Type) %in% TRUE &
    !is.na(form) & nzchar(form) &
    !grepl("linear|log", form, ignore.case = TRUE)
  unique(normalize_model_details_name(details$VariableName[eligible]))
}

register_setup_source_qa <- function(ctx) {
  stopifnot(is.list(ctx), is.environment(ctx$scope))
  evalq({
    qa_contract <- function(cfg) {
      fields <- c(
        "model_variable", "modeled_analytical_variables", "analytical_varkeys",
        "modeled_role", "model_metric", "modeled_varname_include",
        "varname_include", "varname_match_mode", "source",
        "activity_keyword", "spend_keyword", "min_period", "max_period",
        "varname_exclude", "campaign_exclude", "outlet_exclude",
        "creative_exclude", "geography_exclude", "segment_overrides",
        "useful_longitudinal_filters", "vof_component_rules", "vof_filter_summary"
      )
      cfg[intersect(fields, names(cfg))]
    }

    effective_qa_channels <- reactive({
      mi <- rv$media_index
      if (is.null(mi)) return(list())
      base <- mi$channels %||% list()
      active <- source_qa_eligible_names(rv$details_raw)
      base <- base[normalize_model_details_name(names(base)) %in% active]
      override <- source_qa_channels()
      if (is.null(override) ||
          !identical(override$data_signature, media_index_signature())) return(base)
      edited <- override$channels %||% list()
      for (name in intersect(names(base), names(edited))) base[[name]] <- edited[[name]]
      base
    })

    source_qa_key <- reactive({
      mi <- rv$media_index
      if (is.null(mi) || !required_files_ready()) return(NULL)
      channels <- effective_qa_channels()
      pso_cache_key(
        "setup-source-qa", media_index_signature(),
        lapply(channels, qa_contract),
        rv$cross_cols, rv$schema_metadata
      )
    })

    finish_upload_qa <- function(result) {
      if (!identical(operation_status$current_id(), "setup-upload")) return(invisible(NULL))
      warnings <- c(
        unlist(rv$media_index$warnings %||% character(0), use.names = FALSE),
        if (result$blocked > 0L) paste(result$blocked, "channel(s) have source total differences."),
        if (result$errors > 0L) paste(result$errors, "channel(s) could not be compared."),
        if (result$missing > 0L) paste(result$missing,
                                      "channel(s) have no direct RAE source; this alone does not block processing.")
      )
      operation_status$complete(
        if (result$total == 0L) "No eligible channels require source totals QA."
        else paste(result$passed, "of", result$total,
                   "eligible channels passed source totals QA."),
        warnings = warnings
      )
    }

    observe({
      key <- source_qa_key()
      if (is.null(key)) {
        source_qa_result(NULL)
        source_qa_signature(NULL)
        return()
      }
      if (identical(isolate(source_qa_signature()), key) &&
          !is.null(isolate(source_qa_result()))) return()
      source_qa_result(NULL)
      source_qa_signature(NULL)
      channels <- effective_qa_channels()
      cached <- pso_cache_get(performance_cache, key)
      if (!is.null(cached)) {
        source_qa_result(cached)
        source_qa_signature(key)
        finish_upload_qa(cached)
        return()
      }

      started <- Sys.time()
      available_rae_variables <- unique(trimws(as.character(rv$main_data$VariableName)))
      checks <- lapply(seq_along(channels), function(i) {
        name <- names(channels)[[i]]
        cfg <- channels[[name]]
        began <- Sys.time()
        channel_key <- pso_cache_key(
          "setup-source-qa-channel", media_index_signature(), name,
          qa_contract(cfg), rv$cross_cols, rv$schema_metadata
        )
        check <- pso_cache_get(performance_cache, channel_key)
        if (is.null(check)) {
          check <- tryCatch(
            build_source_totals_check(
              analytical = rv$analytical,
              all_rags = rv$main_data,
              indexed_rags = rv$main_data_indexed,
              available_rae_variables = available_rae_variables,
              cfg = cfg,
              cross_cols = rv$cross_cols %||% "Geography",
              schema_metadata = rv$schema_metadata
            ),
            error = function(e) list(status = "error", summary = list(
              message = conditionMessage(e), keys = 0L, mismatches = 0L
            ), detail = data.frame(), applied_filters = character(0),
            warnings = conditionMessage(e), diagnostics = list())
          )
          check$elapsed_seconds <- as.numeric(difftime(Sys.time(), began, units = "secs"))
          pso_cache_set(performance_cache, channel_key, check)
        }
        check$channel <- name
        if (identical(operation_status$current_id(), "setup-upload")) {
          operation_status$update(
            "Checking source totals", 0.90 + 0.09 * i / length(channels),
            paste(i, "of", length(channels), "modeled channels checked")
          )
        }
        check
      })
      names(checks) <- names(channels)
      detail <- dplyr::bind_rows(lapply(checks, function(check) {
        filters <- paste(check$applied_filters %||% character(0), collapse = " | ")
        if (check$status %in% c("error", "missing_source")) {
          return(data.frame(
            Channel = check$channel,
            Status = if (identical(check$status, "missing_source"))
              "Missing RAE source" else "Error",
            Issue = check$summary$message %||% "Source comparison failed.",
            Filters = filters, stringsAsFactors = FALSE
          ))
        }
        rows <- check$detail
        rows <- rows[rows$Status != "OK", , drop = FALSE]
        conflict <- if ((check$diagnostics$analytical_conflicting_keys %||% 0L) > 0L) {
          data.frame(
            Channel = check$channel, Status = "Analytical conflict",
            Issue = paste(check$diagnostics$analytical_conflicting_keys,
                          "keys have different repeated Analytical values."),
            Filters = filters, stringsAsFactors = FALSE
          )
        } else NULL
        if (!nrow(rows)) return(conflict)
        rows$Channel <- check$channel
        rows$Filters <- filters
        dplyr::bind_rows(rows, conflict)
      }))
      blocked <- sum(vapply(checks, function(x) identical(x$status, "mismatch"), logical(1)))
      errors <- sum(vapply(checks, function(x) identical(x$status, "error"), logical(1)))
      missing <- sum(vapply(checks, function(x) identical(x$status, "missing_source"), logical(1)))
      result <- list(
        status = if (blocked > 0L || errors > 0L) "blocked" else "passed",
        total = length(checks),
        passed = length(checks) - blocked - errors - missing,
        blocked = blocked, errors = errors, missing = missing,
        keys = sum(vapply(checks, function(x) x$summary$keys %||% 0L, numeric(1))),
        mismatches = sum(vapply(checks, function(x) x$summary$mismatches %||% 0L, numeric(1))),
        extra_zero_keys = sum(vapply(checks, function(x)
          x$diagnostics$extra_zero_keys %||% 0L, numeric(1))),
        elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
        checks = checks, detail = detail
      )
      pso_cache_set(performance_cache, key, result)
      source_qa_result(result)
      source_qa_signature(key)
      finish_upload_qa(result)
    })

    output$source_qa_collapse_status <- renderUI({
      if (!required_files_ready()) {
        return(tags$span(class = "setup-source-qa-status is-pending",
                         "Waiting for required files"))
      }
      result <- source_qa_result()
      if (is.null(result) || !identical(source_qa_signature(), source_qa_key())) {
        return(tags$span(class = "setup-source-qa-status is-pending",
                         "Checking source totals"))
      }
      if (identical(result$status, "passed")) {
        return(tags$span(
          class = paste("setup-source-qa-status",
                        if (result$missing > 0L) "is-review" else "is-passed"),
          if (result$total == 0L) "No eligible channels"
          else if (result$missing > 0L)
            paste(result$passed, "verified |", result$missing, "missing RAE")
          else paste(result$passed, "channels verified")
        ))
      }
      tags$span(class = "setup-source-qa-status is-review",
                paste(result$blocked + result$errors, "channels need review"))
    })

    output$source_qa_display <- renderUI({
      if (!required_files_ready()) {
        return(div(class = "source-qa-empty",
                   tags$span("Upload the required files to check source totals.")))
      }
      result <- source_qa_result()
      if (is.null(result) || !identical(source_qa_signature(), source_qa_key())) {
        return(div(class = "source-qa-empty",
                   tags$span("Comparing Analytical and filtered RAE totals...")))
      }
      passed <- identical(result$status, "passed")
      metric <- function(value, label, tone = "") {
        div(class = paste("source-qa-metric", tone),
            tags$strong(value), tags$span(label))
      }
      div(
        class = paste("source-qa-overview",
                      if (passed) "is-passed" else "is-blocked",
                      if (result$missing > 0L) "has-missing-source"),
        div(class = "source-qa-heading",
            div(class = "source-qa-heading-copy",
                div(class = "source-qa-title-row",
                    tags$span(class = "source-qa-status",
                              if (result$total == 0L) "Not applicable"
                              else if (passed && result$missing > 0L) "Partial"
                              else if (passed) "Verified" else "Review required"),
                    tags$strong(if (result$total == 0L) "No source QA required"
                                else if (passed && result$missing > 0L)
                                  "Source QA completed with gaps"
                                else if (passed) "Source totals match"
                                else "Source totals need review")),
                tags$p(if (result$total == 0L)
                  "No IN/FIXED channels have an eligible FunctionForm."
                  else if (passed && result$missing > 0L)
                  "Missing RAE sources were not compared and do not block processing."
                  else if (passed)
                  "Analytical and filtered RAE totals match across modeled channels."
                  else "Channels and Process are paused until these differences are resolved.")),
            tags$span(class = "source-qa-elapsed",
                      paste0("Checked in ", sprintf("%.1f", result$elapsed_seconds), "s"))),
        div(class = "source-qa-metrics",
            metric(result$passed, "Passed", "is-good"),
            metric(result$blocked, "Channels to review", if (result$blocked) "is-review"),
            metric(result$errors, "Validation errors", if (result$errors) "is-error"),
            metric(result$missing, "Missing RAE", if (result$missing) "is-review"),
            metric(format(result$mismatches, big.mark = ","), "Key differences",
                   if (result$mismatches) "is-review"),
            metric(format(result$keys, big.mark = ","), "Keys checked")),
        tags$p(class = "source-qa-note",
               "Scope: IN/FIXED channels with a non-Linear, non-Log FunctionForm."),
        if (result$extra_zero_keys > 0L)
          tags$p(class = "source-qa-note",
                 paste(result$extra_zero_keys,
                       "RAE keys outside Analytical have zero value and do not block.")),
        if (nrow(result$detail)) {
          div(class = "source-qa-toolbar",
              div(class = "source-qa-toolbar-title",
                  uiOutput(ns("source_qa_table_heading"))),
              div(class = "source-qa-toolbar-actions",
                  uiOutput(ns("source_qa_channel_filter")),
                  downloadButton(ns("download_source_qa"), "Download CSV",
                                 class = "source-qa-download", icon = NULL)))
        } else if (!passed) {
          div(class = "source-qa-empty-result",
              "No active IN/FIXED channels were available for this comparison.")
        }
      )
    })

    output$source_qa_table_heading <- renderUI({
      result <- source_qa_result()
      req(result)
      selected <- input$source_qa_channel %||% "all"
      if (identical(selected, "all")) {
        overview <- build_source_qa_overview(result$checks, rv$cross_cols %||% "Geography")
        tagList(tags$strong("Cross-section totals"),
                tags$span(paste(format(nrow(overview), big.mark = ","),
                                "groups to inspect across",
                                result$blocked + result$errors + result$missing,
                                "channels")))
      } else {
        count <- sum(result$detail$Channel == selected, na.rm = TRUE)
        tagList(tags$strong("Period detail"),
                tags$span(paste(format(count, big.mark = ","),
                                "differences in the selected channel")))
      }
    })

    output$source_qa_channel_filter <- renderUI({
      result <- source_qa_result()
      req(result)
      if (!nrow(result$detail)) return(NULL)
      channels <- unique(as.character(result$detail$Channel))
      selected <- isolate(input$source_qa_channel)
      if (is.null(selected) || !selected %in% c("all", channels)) selected <- "all"
      div(class = "source-qa-view-control",
          selectInput(ns("source_qa_channel"),
                      tags$span(class = "sr-only", "QA table view"),
                      choices = c("All channels (cross-section totals)" = "all",
                                  stats::setNames(channels, channels)),
                      selected = selected, width = "100%", selectize = FALSE))
    })

    output$source_qa_filter_audit <- renderUI({
      result <- source_qa_result()
      req(result)
      if (!nrow(result$detail)) return(NULL)
      selected <- input$source_qa_channel %||% "all"
      if (identical(selected, "all") || !selected %in% names(result$checks)) return(NULL)
      check <- result$checks[[selected]]
      filters <- check$applied_filters %||% character(0)
      if (!length(filters)) return(NULL)
      tags$details(class = "source-qa-filter-audit",
                   tags$summary("Applied source filters"),
                   tags$ul(lapply(filters, tags$li)))
    })

    output$source_qa_table <- DT::renderDT({
      result <- source_qa_result()
      req(result, identical(source_qa_signature(), source_qa_key()))
      rows <- result$detail
      if (!nrow(rows)) return(NULL)
      selected <- input$source_qa_channel %||% "all"
      if (identical(selected, "all")) {
        display <- build_source_qa_overview(result$checks,
                                             rv$cross_cols %||% "Geography")
      } else if (selected %in% rows$Channel) {
        rows <- rows[rows$Channel == selected, , drop = FALSE]
        display <- data.frame(Channel = rows$Channel, stringsAsFactors = FALSE)
        technical_cols <- c("Channel", "Period", "ModelTotal", "RAEEffectiveTotal",
                            "Difference", "Status", "Issue", "Filters")
        key_cols <- setdiff(names(rows), technical_cols)
        key_cols <- c(intersect(rv$cross_cols %||% "Geography", key_cols),
                      setdiff(key_cols, rv$cross_cols %||% "Geography"))
        for (key in key_cols) display[[key]] <- rows[[key]]
        if ("Period" %in% names(rows)) display$Period <- rows$Period
        display$Analytical <- rows$ModelTotal %||% rep(NA_real_, nrow(rows))
        display$`Filtered RAE` <- rows$RAEEffectiveTotal %||% rep(NA_real_, nrow(rows))
        display$Difference <- rows$Difference %||% rep(NA_real_, nrow(rows))
        issue <- if ("Issue" %in% names(rows)) rows[["Issue"]] else rep("", nrow(rows))
        issue[is.na(issue)] <- ""
        diagnosis <- as.character(rows$Status)
        diagnosis[diagnosis == "Source/Filter mismatch"] <- "Totals differ"
        diagnosis[diagnosis == "Extra RAE key"] <- "RAE-only key"
        with_issue <- nzchar(issue)
        diagnosis[with_issue] <- paste0(diagnosis[with_issue], ": ", issue[with_issue])
        display$Diagnosis <- diagnosis
      } else {
        return(NULL)
      }
      table <- DT::datatable(
        display, rownames = FALSE, filter = "none", class = "compact stripe hover",
        options = list(pageLength = if (identical(selected, "all")) 15 else 10,
                       lengthChange = FALSE, scrollX = TRUE,
                       autoWidth = FALSE, dom = "tip", order = list())
      )
      table <- DT::formatCurrency(table,
        c("Analytical", "Filtered RAE", "Difference"),
        currency = "", digits = 2, interval = 3, mark = ",")
      DT::formatStyle(table, "Difference", textAlign = "right",
                      color = DT::styleInterval(0, c("#b42318", "#b42318")))
    })

    output$download_source_qa <- downloadHandler(
      filename = function() paste0("source_totals_qa_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
      content = function(file) {
        result <- source_qa_result()
        req(result, identical(source_qa_signature(), source_qa_key()))
        readr::write_csv(result$detail, file, na = "")
      }
    )
  }, envir = ctx$scope)
}
