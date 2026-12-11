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

run_setup_upload_fixture <- function(mismatch = FALSE) {
  root <- tempfile("setup-module-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  period <- as.Date(c("2024-01-01", "2024-01-08"))
  rae <- data.frame(
    Geography = "US", Product = "Total",
    VariableName = "Social Impressions", Period = period,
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
    FunctionForm = "", Normalization = "", MinMaxAdjustment = ""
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
    qa <- returned$qa_status()
    source_qa <- returned$source_qa()
    index <- returned$media_index()
    stopifnot(
      qa$files_ready, qa$media_ready,
      identical(source_qa$status, if (mismatch) "blocked" else "passed"),
      identical(isTRUE(returned$config()$source_qa_passed), !mismatch),
      identical(nrow(source_qa$detail), if (mismatch) 1L else 0L),
      identical(names(index$channels), "Social Impressions --Direct"),
      index$summary$vof_rows_active == 1L,
      identical(returned$data()$details_raw$Type, "IN")
    )
    if (mismatch) {
      stopifnot(!is.null(output$source_qa_display),
                !is.null(output$source_qa_collapse_status),
                !is.null(output$source_qa_channel_filter),
                !is.null(output$source_qa_table))
      session$setInputs(source_qa_channel = "Social Impressions --Direct")
      session$flushReact()
      stopifnot(!is.null(output$source_qa_table))
    }
    if (!mismatch) {
      edited <- index$channels
      edited[[1L]]$min_period <- max(period) + 365
      returned$set_qa_channels(edited, returned$data()$data_signature)
      session$flushReact()
      stopifnot(identical(returned$source_qa()$status, "blocked"),
                !isTRUE(returned$config()$source_qa_passed))
      returned$set_qa_channels(index$channels, returned$data()$data_signature)
      session$flushReact()
      stopifnot(isTRUE(returned$config()$source_qa_passed))
    }
  })
}

run_setup_upload_fixture()
run_setup_upload_fixture(mismatch = TRUE)
cat("SETUP_MODULE_UPLOAD_OK\n")
