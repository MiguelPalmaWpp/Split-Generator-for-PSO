# Confirm a full export ZIP is installed into Setup instead of opened as a viewer.
source("global.R")

run_setup_session_restore_test <- function() {
root <- tempfile("setup-restore-")
dir.create(root)
on.exit(unlink(root, recursive = TRUE), add = TRUE)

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
rois <- data.frame(
  MainModelVariableName = channel_name, Channel = "Social",
  `Sourced VariableName` = "Social Impressions", ROI = 1.25,
  check.names = FALSE
)
schema <- build_schema_metadata(analytical, infer_schema(analytical))
media_index <- build_media_index(rae, analytical, vof, details,
                                 channels_rois = rois,
                                 cross_cols = "Geography",
                                 schema_metadata = schema)
channel <- media_index$channels[[channel_name]]
result <- list(
  rag = data.frame(Geography = "US", Period = period, Split_A = c(10, 12)),
  split_manifest = data.frame(Role = "modeled", VariableSplit = "Split_A")
)
inputs <- list(rae = rae, analytical = analytical, vof = vof,
               model_details = details, rois = rois)
snapshot <- build_saga_session_snapshot(
  data = list(all_rags = rae, analytical = analytical, vof_data = vof,
              details_raw = details, schema_metadata = schema,
              cross_cols = "Geography"),
  config = list(period_preset = "all", update_label = "Last52w"),
  channels = setNames(list(channel), channel_name),
  results = setNames(list(result), channel_name),
  clean_results = setNames(list(result), channel_name),
  process_state = list(result_versions = setNames(1L, channel_name),
                       diagnostics = list())
)

package_dir <- file.path(root, "package")
dir.create(package_dir)
for (name in c("Analytical Splits Extended.csv", "Side Model Mapping.csv",
               "Splits Metadata.csv")) {
  utils::write.csv(data.frame(Value = 1), file.path(package_dir, name),
                   row.names = FALSE)
}
input_package <- write_saga_inputs_package(inputs, list(), package_dir)
snapshot_path <- file.path(package_dir, SAGA_SESSION_SNAPSHOT_FILE)
dir.create(dirname(snapshot_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(snapshot, snapshot_path, version = 3)
manifest <- data.frame(
  Artifact = c(SAGA_SESSION_SNAPSHOT_FILE, SAGA_INPUTS_BUNDLE_FILE),
  MD5 = c(unname(tools::md5sum(snapshot_path)), input_package$bundle_md5),
  SchemaVersion = rep(SAGA_PACKAGE_SCHEMA_VERSION, 2L)
)
readr::write_csv(manifest, file.path(package_dir, SAGA_SESSION_MANIFEST_FILE))
zip_path <- file.path(root, "previous-session.zip")
zip::zipr(zip_path, list.files(package_dir, recursive = TRUE),
          root = package_dir, mode = "mirror", include_directories = FALSE)

upload <- data.frame(
  name = basename(zip_path), size = file.info(zip_path)$size,
  type = "application/zip", datapath = zip_path
)
shiny::testServer(mod_setup_server, args = list(
  performance_cache = new_performance_cache()
), {
  returned <- session$getReturned()
  session$setInputs(restore_session_zip = upload)
  session$flushReact()
  stopifnot(is.null(returned$restore_requested()),
            returned$qa_status()$required_loaded == 0L,
            is.null(output$restore_session_preview))

  session$setInputs(restore_session_confirm = 1)
  session$flushReact()
  pending <- returned$restore_requested()
  stopifnot(is.list(pending), identical(names(pending$channels), channel_name),
            identical(pending$data$all_rags, rae),
            identical(pending$data$channels_rois, rois))

  returned$restore_snapshot(pending)
  session$flushReact()
  active <- returned$data()
  stopifnot(isTRUE(all.equal(active$all_rags, rae, check.attributes = FALSE)),
            isTRUE(all.equal(active$analytical, analytical, check.attributes = FALSE)),
            isTRUE(all.equal(active$vof_data, vof, check.attributes = FALSE)),
            isTRUE(all.equal(active$details_raw, details, check.attributes = FALSE)),
            isTRUE(all.equal(active$channels_rois, rois, check.attributes = FALSE)),
            returned$qa_status()$files_ready,
            length(returned$media_index()$channels) == 1L)
})
}

run_setup_session_restore_test()
shutdown_pso_async()
cat("SETUP_SESSION_RESTORE_OK\n")
