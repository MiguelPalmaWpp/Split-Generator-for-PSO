# Exercise Channels module state with a small VOF, ModelDetails, and RAE fixture.
# Covers channel availability and the effects of add, import, and remove actions.
source("global.R")
on.exit(shutdown_pso_async(), add = TRUE)

period <- as.Date(c("2024-01-01", "2024-01-08"))
channel_name <- "Social Impressions --Direct"
model_name <- "Social Impressions_Total_Total_Total_Total"
rae <- data.frame(
  Geography = "US", Product = "Total", VariableName = "Social Impressions",
  Period = period, Campaign = "Brand", Outlet = "Total", Creative = "Total",
  VariableValue = c(10, 12)
)
analytical <- data.frame(
  Geography = "US", Period = period,
  setNames(list(c(10, 12)), model_name), check.names = FALSE
)
vof <- data.frame(
  MainModelVariableName = channel_name, AnalyticalVariableName = model_name,
  MinPeriod = "2024-01-01", MaxPeriod = "2024-01-08", Geography = "US",
  MediaChannel = "Social", Effect = "Direct", Metric = "Activity"
)
details <- data.frame(VariableName = channel_name, Type = "IN")
index <- build_media_index(rae, analytical, vof, details, cross_cols = "Geography")
data_bundle <- list(
  all_rags = rae, all_rags_indexed = build_indexed_rae(rae),
  analytical = analytical, vof_data = vof, details_raw = details,
  channels_rois = data.frame(
    MainModelVariableName = rep(channel_name, 2),
    Channel = c("Paid Search", "Pmax"),
    `Sourced VariableName` = c("Search Clicks", "P Max Clicks"),
    ROI = c(10.33884396, 3.8401157),
    check.names = FALSE
  ),
  dates_df = data.frame(Period = period), app_mode = "build"
)

shiny::testServer(mod_channels_server, args = list(
  data = shiny::reactive(data_bundle), media_index = shiny::reactive(index),
  config = shiny::reactive(list(
    start_report_date = min(period), end_report_date = max(period),
    update_label = "Q1"
  )), performance_cache = new_performance_cache()
), {
  session$flushReact()
  returned <- session$getReturned()
  stopifnot(length(returned$channels()) == 0L)

  session$setInputs(ch_mgr_add = channel_name)
  session$flushReact()
  channels <- returned$channels()
  stopifnot(identical(names(channels), channel_name))
  channel_card <- htmltools::renderTags(output$ch_list)$html
  channel_audit <- htmltools::renderTags(output$channel_audit_ui)$html
  stopifnot(grepl("Search Clicks: ROI 10.34", channel_card, fixed = TRUE),
            grepl("P Max Clicks: ROI 3.84", channel_card, fixed = TRUE),
            grepl("Search Clicks", channel_audit, fixed = TRUE),
            grepl("P Max Clicks", channel_audit, fixed = TRUE),
            !grepl("ROI 7.09", paste(channel_card, channel_audit), fixed = TRUE))

  metadata <- export_splits_metadata_csv(channels, list(update_label = "Q1"))
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  utils::write.csv(metadata, path, row.names = FALSE, na = "")
  parsed <- returned$read_splits_metadata_file(path)
  preview <- returned$preview_splits_metadata_import(parsed)
  stopifnot(preview$total == 1L, preview$updated == 1L)
  returned$apply_splits_metadata_import(parsed)
  session$flushReact()
  stopifnot(identical(names(returned$channels()), channel_name))

  restored_channel <- returned$channels()[[channel_name]]
  restored_channel$geo_label <- "Restored Geography Label"
  returned$restore_channels(setNames(list(restored_channel), channel_name))
  session$flushReact()
  stopifnot(identical(returned$channels()[[channel_name]]$geo_label,
                      "Restored Geography Label"))

  # Legacy metadata: MergeName header plus a VariableName rename.
  legacy_cfg <- returned$channels()[[channel_name]]
  legacy_cfg$split_columns <- c("Vendor", "Campaign")
  legacy_cfg$dimension_aliases <- list(list(source = "VariableName", alias = "Vendor"))
  legacy_cfg$saved_merges <- list(list(
    active = TRUE, metric = "activity", new_name = "Old SAP",
    merged = list("Social Impressions_Brand_Q1")
  ))
  legacy_file <- export_splits_metadata_csv(setNames(list(legacy_cfg), channel_name))
  names(legacy_file)[names(legacy_file) == "SAP"] <- "MergeName"
  utils::write.csv(legacy_file, path, row.names = FALSE, na = "")
  returned$apply_splits_metadata_import(returned$read_splits_metadata_file(path))
  session$flushReact()
  imported_cfg <- returned$channels()[[channel_name]]
  stopifnot(identical(imported_cfg$split_columns, c("VariableName", "Campaign")),
            length(imported_cfg$dimension_aliases) == 0L,
            identical(imported_cfg$saved_merges[[1]]$new_name, "Old SAP"))
  returned$restore_channels(setNames(list(legacy_cfg), channel_name))
  session$flushReact()
  stopifnot(identical(returned$channels()[[channel_name]]$split_columns,
                      c("VariableName", "Campaign")))

  # VariableName is fixed: not draggable, always previewed and saved first.
  rv$selected <- channel_name
  session$setInputs(splits_selected = "Campaign")
  session$flushReact()
  editor <- htmltools::renderTags(output$split_dimensions_ui)$html
  stopifnot(!grepl(">VariableName<", gsub("\\s+", "", editor), fixed = TRUE),
            grepl("VariableName + Campaign",
                  htmltools::renderTags(output$split_preview)$html, fixed = TRUE),
            grepl("Social Impressions_Brand",
                  htmltools::renderTags(output$split_preview)$html, fixed = TRUE))
  session$setInputs(btn_save = 1)
  stopifnot(identical(returned$channels()[[channel_name]]$split_columns,
                      c("VariableName", "Campaign")))

  session$setInputs(ch_mgr_remove = channel_name)
  session$flushReact()
  stopifnot(length(returned$channels()) == 0L)
})

cat("CHANNELS_MODULE_STATE_OK\n")
