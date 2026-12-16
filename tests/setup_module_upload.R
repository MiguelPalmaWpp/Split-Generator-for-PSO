# Exercise Setup upload state and Media Index creation through testServer.
# Temporary files keep this test independent of private client datasets.
source("global.R")
on.exit(shutdown_pso_async(), add = TRUE)

setup_html <- as.character(build_setup_ui("setup"))
validation_pos <- regexpr("setup-validation_card", setup_html, fixed = TRUE)[[1L]]
source_qa_pos <- regexpr("setup-source-qa-section", setup_html, fixed = TRUE)[[1L]]
parameters_pos <- regexpr("global-params-card", setup_html, fixed = TRUE)[[1L]]
stopifnot(validation_pos > 0L, validation_pos < source_qa_pos,
          source_qa_pos < parameters_pos)

stopifnot(identical(source_qa_eligible_names(data.frame(
  VariableName = c("Curve A", "Curve B", "Curve C", "Curve D", "Curve E", "Curve F"),
  Type = c("2. IN", "FIXED", "IN", "IN", "IN", "6. NONE (Low)"),
  FunctionForm = c("S-Origin", "S-Shaped", "Linear", "LOG", "", "S-Origin")
)), c("curve a", "curve b")))

run_setup_upload_fixture <- function(mismatch = FALSE, function_form = "S-Origin",
                                     rae_variable_name = "Social Impressions",
                                     verify_source_lifecycle = FALSE) {
  root <- tempfile("setup-module-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  period <- as.Date(c("2024-01-01", "2024-01-08"))
  rae <- data.frame(
    Geography = "US", Product = "Total",
    VariableName = rae_variable_name, Period = period,
    Campaign = "Brand", Outlet = "Total", Creative = "Total",
    VariableValue = c(10, 12)
  )
  model_name <- "Social Impressions_Total_Total_Total_Total"
  analytical <- data.frame(
    Geography = "US", Period = period,
    setNames(list(c(if (mismatch) 11 else 10, 12)), model_name), check.names = FALSE
  )
  vof <- data.frame(
    MainModelVariableName = "Social Impressions --Direct",
    AnalyticalVariableName = model_name,
    MinPeriod = "2024-01-01", MaxPeriod = "2024-01-08",
    Geography = "US", MediaChannel = "Social", Effect = "Direct",
    Metric = "Activity"
  )
  details <- data.frame(
    VariableName = "Social Impressions --Direct", Type = "IN",
    FunctionForm = function_form, Normalization = "", MinMaxAdjustment = ""
  )

  paths <- file.path(root, c("rae.csv", "analytical.RData", "vof.csv", "details.csv"))
  utils::write.csv(rae, paths[[1L]], row.names = FALSE)
  save(analytical, file = paths[[2L]])
  utils::write.csv(vof, paths[[3L]], row.names = FALSE)
  utils::write.csv(details, paths[[4L]], row.names = FALSE)
  upload <- function(path) data.frame(
    name = basename(path), size = file.info(path)$size,
    type = "application/octet-stream", datapath = path
  )

  shiny::testServer(mod_setup_server, args = list(
    performance_cache = new_performance_cache()
  ), {
    session$setInputs(file_main = upload(paths[[1L]]))
    session$setInputs(file_analytical = upload(paths[[2L]]))
    session$setInputs(file_vof = upload(paths[[3L]]))
    session$setInputs(file_details = upload(paths[[4L]]))
    session$flushReact()
    returned <- session$getReturned()
    staged_sources <- returned$data()$source_files
    stopifnot(all(c("main", "analytical", "vof", "details") %in%
                    names(staged_sources)))
    for (kind in names(staged_sources)) {
      stopifnot(file.exists(staged_sources[[kind]]$path),
                identical(unname(tools::md5sum(staged_sources[[kind]]$path)),
                          unname(tools::md5sum(paths[[match(kind, c("main", "analytical", "vof", "details"))]]))))
    }
    qa <- returned$qa_status()
    source_qa <- returned$source_qa()
    index <- returned$media_index()
    eligible <- nzchar(function_form) &&
      !grepl("linear|log", function_form, ignore.case = TRUE)
    missing_rae <- eligible && !identical(rae_variable_name, "Social Impressions")
    blocked <- mismatch && eligible && !missing_rae
    stopifnot(
      qa$files_ready, qa$media_ready,
      identical(source_qa$status, if (blocked) "blocked" else "passed"),
      identical(isTRUE(returned$config()$source_qa_passed), !blocked),
      identical(source_qa$total, if (eligible) 1L else 0L),
      identical(source_qa$missing, if (missing_rae) 1L else 0L),
      identical(nrow(source_qa$detail), if (blocked || missing_rae) 1L else 0L),
      identical(names(index$channels), "Social Impressions --Direct"),
      identical(index$channels[[1L]]$connection_status,
                if (missing_rae) "Missing RAE" else "Matched"),
      index$summary$vof_rows_active == 1L,
      identical(returned$data()$details_raw$Type, "IN")
    )
    if (blocked) {
      stopifnot(!is.null(output$source_qa_display),
                !is.null(output$source_qa_collapse_status),
                !is.null(output$source_qa_channel_filter),
                !is.null(output$source_qa_table))
      session$setInputs(source_qa_channel = "Social Impressions --Direct")
      session$flushReact()
      stopifnot(!is.null(output$source_qa_table))
    }
    if (missing_rae) {
      stopifnot(identical(source_qa$checks[[1L]]$status, "missing_source"),
                identical(source_qa$detail$Status[[1L]], "Missing RAE source"),
                !is.null(output$source_qa_table))
    }
    if (!mismatch && eligible && !missing_rae) {
      edited <- index$channels
      edited[[1L]]$min_period <- max(period) + 365
      returned$set_qa_channels(edited, returned$data()$data_signature)
      session$flushReact()
      stopifnot(identical(returned$source_qa()$status, "blocked"),
                !isTRUE(returned$config()$source_qa_passed))
      returned$set_qa_channels(index$channels, returned$data()$data_signature)
      session$flushReact()
      stopifnot(isTRUE(returned$config()$source_qa_passed))

      if (isTRUE(verify_source_lifecycle)) {
        previous_path <- returned$data()$source_files$main$path
        replacement_path <- file.path(root, "rae-replacement.csv")
        replacement_rae <- rae
        replacement_rae$Geography <- "CA"
        utils::write.csv(replacement_rae, replacement_path, row.names = FALSE)
        session$setInputs(file_main = upload(replacement_path))
        session$flushReact()
        current_path <- returned$data()$source_files$main$path
        stopifnot(file.exists(current_path), !identical(previous_path, current_path),
                  !file.exists(previous_path),
                  identical(unname(tools::md5sum(current_path)),
                            unname(tools::md5sum(replacement_path))),
                  identical(returned$validation_status(), "red"))
      }

      archive_dir <- file.path(root, "legacy-archive")
      dir.create(archive_dir)
      archive_outputs <- c("Analytical Splits Extended.csv", "Side Model Mapping.csv",
                           "Splits Metadata.csv")
      for (archive_output in archive_outputs) {
        utils::write.csv(data.frame(Value = 1),
                         file.path(archive_dir, archive_output), row.names = FALSE)
      }
      archive_zip <- file.path(root, "legacy-results.zip")
      zip::zipr(archive_zip, archive_outputs, root = archive_dir)
      active_signature <- returned$data()$data_signature
      session$setInputs(restore_session_zip = upload(archive_zip))
      session$flushReact()
      stopifnot(identical(returned$data()$data_signature, active_signature),
                identical(names(returned$media_index()$channels),
                          "Social Impressions --Direct"),
                is.null(output$restore_session_preview),
                !file.exists(archive_zip))
      if (isTRUE(verify_source_lifecycle)) {
        session$setInputs(remove_base_file = "main")
        session$flushReact()
        stopifnot(is.null(returned$data()$source_files$main), !file.exists(current_path),
                  returned$qa_status()$required_loaded == 3L,
                  !returned$qa_status()$files_ready,
                  identical(returned$validation_status(), "pending"),
                  !is.null(output$validation_card),
                  !is.null(output$file_comparison))
      }
    }
  })
}

run_setup_upload_fixture(verify_source_lifecycle = TRUE)
run_setup_upload_fixture(mismatch = TRUE)
run_setup_upload_fixture(mismatch = TRUE, function_form = "Linear")
run_setup_upload_fixture(mismatch = TRUE, function_form = "Log")
run_setup_upload_fixture(mismatch = TRUE, function_form = "")
run_setup_upload_fixture(mismatch = TRUE, rae_variable_name = "Search Clicks")
cat("SETUP_MODULE_UPLOAD_OK\n")
