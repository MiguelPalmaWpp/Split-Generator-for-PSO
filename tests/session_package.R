# Exercise full-session and legacy ZIP inspection without private project data.
source("R/services/session_package.R")
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

write_test_package <- function(directory, snapshot = NULL, include_outputs = TRUE,
                               inputs = NULL, source_files = list()) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  if (isTRUE(include_outputs)) {
    for (name in c("Analytical Splits Extended.csv", "Side Model Mapping.csv",
                   "Splits Metadata.csv")) {
      writeLines("test", file.path(directory, name))
    }
    writeLines(c("Geography,Period,Spend", "Phoenix,2026-01-05,12"),
               file.path(directory, "Analytical Splits Extended.csv"))
    AnalyticalDataset <- data.frame(Geography = "Phoenix", Spend = 12)
    save(AnalyticalDataset, file = file.path(directory, "Analytical Splits Extended.RData"))
  }
  if (!is.null(snapshot)) {
    is_v1 <- identical(as.integer(snapshot$schema_version), 1L)
    snapshot_name <- if (is_v1) SAGA_LEGACY_SESSION_SNAPSHOT_FILE else
      SAGA_SESSION_SNAPSHOT_FILE
    manifest_name <- if (is_v1) SAGA_LEGACY_SESSION_MANIFEST_FILE else
      SAGA_SESSION_MANIFEST_FILE
    snapshot_path <- file.path(directory, snapshot_name)
    dir.create(dirname(snapshot_path), recursive = TRUE, showWarnings = FALSE)
    saveRDS(snapshot, snapshot_path, version = 3)
    if (!is_v1) {
      input_package <- write_saga_inputs_package(inputs, source_files, directory)
      manifest <- data.frame(
        Artifact = c(SAGA_SESSION_SNAPSHOT_FILE, SAGA_INPUTS_BUNDLE_FILE),
        MD5 = c(unname(tools::md5sum(snapshot_path)), input_package$bundle_md5),
        SchemaVersion = SAGA_PACKAGE_SCHEMA_VERSION
      )
    } else {
      manifest <- data.frame(
        File = SAGA_LEGACY_SESSION_SNAPSHOT_FILE,
        MD5 = unname(tools::md5sum(snapshot_path)),
        SchemaVersion = snapshot$schema_version
      )
    }
    readr::write_csv(manifest, file.path(directory, manifest_name))
  }
  zip_path <- file.path(dirname(directory), paste0(basename(directory), ".zip"))
  zip::zipr(zip_path, list.files(directory, full.names = FALSE, recursive = TRUE),
            root = directory, mode = "mirror", include_directories = FALSE)
  zip_path
}

run_session_package_test <- function() {
  root <- tempfile("session-package-test-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  data <- list(
    all_rags = data.frame(VariableName = "x", Period = as.Date("2026-01-05"),
                          VariableValue = 1),
    analytical = data.frame(Geography = "Phoenix", Period = as.Date("2026-01-05"), x = 1),
    vof_data = data.frame(MainModelVariableName = "Channel"),
    details_raw = data.frame(Type = "IN", VariableName = "x"),
    source_inputs = list(
      rae = data.frame(VariableName = "x", Period = as.Date("2026-01-05"), VariableValue = 1),
      analytical = data.frame(Geography = "Phoenix", Period = as.Date("2026-01-05"), x = 1),
      vof = data.frame(MainModelVariableName = "Channel"),
      model_details = data.frame(Type = "IN", VariableName = "x"),
      rois = NULL
    )
  )
  inputs <- data$source_inputs
  source_dir <- file.path(root, "source-files")
  dir.create(source_dir)
  source_files <- list()
  source_names <- c(main = "source.zip", analytical = "source.RData",
                    vof = "source.csv", details = "source.csv")
  rae_dir <- file.path(source_dir, "rae")
  dir.create(rae_dir)
  writeLines(c("VariableName,Period,VariableValue", "x,2026-01-05,1"),
             file.path(rae_dir, "source.txt"))
  source_path <- file.path(source_dir, source_names[["main"]])
  zip::zipr(source_path, "source.txt", root = rae_dir)
  source_files$main <- list(path = source_path, name = source_names[["main"]])

  source_path <- file.path(source_dir, source_names[["analytical"]])
  AnalyticalDataset <- data.frame(Geography = "Phoenix", Period = "2026-01-05", x = 1)
  save(AnalyticalDataset, file = source_path)
  source_files$analytical <- list(path = source_path,
                                  name = source_names[["analytical"]])

  source_headers <- list(
    vof = "MainModelVariableName,Channel\nChannel,Channel",
    details = "Type,VariableName\nIN,x"
  )
  for (kind in c("vof", "details")) {
    source_path <- file.path(source_dir, source_names[[kind]])
    writeLines(source_headers[[kind]], source_path)
    source_files[[kind]] <- list(path = source_path, name = source_names[[kind]])
  }
  channel <- list(model_variable = "x", split_columns = "Geography")
  result <- list(rag = data.frame(Geography = "Phoenix", Period = as.Date("2026-01-05"),
                                  Split_A = 1),
                 split_manifest = data.frame(Role = "modeled", VariableSplit = "Split_A"))
  snapshot <- build_saga_session_snapshot(
    data, list(period_preset = "all"), list(Channel = channel),
    list(Channel = result), list(Channel = result),
    process_state = list(result_versions = c(Channel = 4L))
  )
  full_dir <- file.path(root, "full")
  full_zip <- write_test_package(full_dir, snapshot, inputs = inputs,
                                 source_files = source_files)
  inspected <- inspect_saga_export_zip(full_zip)
  if (!identical(inspected$type, "full_session")) stop(inspected$message)
  stopifnot(identical(inspected$type, "full_session"),
            identical(inspected$channels, "Channel"),
            identical(inspected$inputs, inputs),
            identical(inspected$snapshot$process_state$result_versions,
                      c(Channel = 4L)),
            identical(read_saga_export_zip(full_zip)$results$Channel, result),
            !any(c("all_rags", "analytical", "vof_data", "details_raw") %in%
                 names(inspected$snapshot$data)))

  with_originals_dir <- file.path(root, "full-with-originals")
  dir.create(with_originals_dir)
  utils::unzip(full_zip, exdir = with_originals_dir)
  originals_dir <- file.path(with_originals_dir, "Inputs")
  original_entries <- c(
    "RAE - source.zip", "Analytical - source.RData",
    "VOF - source.csv", "ModelDetails - source.csv"
  )
  original_paths <- c(source_files$main$path, source_files$analytical$path,
                      source_files$vof$path, source_files$details$path)
  for (i in seq_along(original_entries))
    file.copy(original_paths[[i]], file.path(originals_dir, original_entries[[i]]))
  with_originals_zip <- file.path(root, "full-with-originals.zip")
  zip::zipr(with_originals_zip,
            list.files(with_originals_dir, full.names = FALSE, recursive = TRUE),
            root = with_originals_dir, mode = "mirror", include_directories = FALSE)
  with_originals_inspection <- inspect_saga_export_zip(with_originals_zip)
  with_originals_data <- read_saga_archive_tables(
    with_originals_zip, with_originals_inspection
  )
  stopifnot(
    identical(with_originals_inspection$type, "full_session"),
    sum(with_originals_data$inventory$Status == "Original source") == 4L,
    nrow(with_originals_data$tables[["RAE - source.zip / source.txt"]]) == 1L,
    nrow(with_originals_data$tables[["Analytical - source.RData / AnalyticalDataset"]]) == 1L,
    nrow(with_originals_data$tables[["VOF - source.csv"]]) == 1L,
    nrow(with_originals_data$tables[["ModelDetails - source.csv"]]) == 1L
  )

  partial_originals_dir <- file.path(root, "partial-originals")
  dir.create(partial_originals_dir)
  utils::unzip(full_zip, exdir = partial_originals_dir)
  writeLines("partial", file.path(partial_originals_dir, "Inputs", original_entries[[1]]))
  writeLines("partial", file.path(partial_originals_dir, "Inputs", original_entries[[2]]))
  partial_originals_zip <- file.path(root, "partial-originals.zip")
  zip::zipr(partial_originals_zip,
            list.files(partial_originals_dir, full.names = FALSE, recursive = TRUE),
            root = partial_originals_dir, mode = "mirror", include_directories = FALSE)
  stopifnot(identical(inspect_saga_export_zip(partial_originals_zip)$type, "invalid"))

  legacy_zip <- write_test_package(file.path(root, "legacy"))
  legacy_inspection <- inspect_saga_export_zip(legacy_zip)
  stopifnot(identical(legacy_inspection$type, "legacy_missing_inputs"),
            grepl("Legacy format detected", legacy_inspection$message),
            grepl("Inputs/", legacy_inspection$message),
            is.null(tryCatch(read_saga_archive_tables(legacy_zip, legacy_inspection),
                             error = function(e) NULL)))

  legacy_originals_dir <- file.path(root, "legacy-with-originals")
  dir.create(legacy_originals_dir)
  utils::unzip(legacy_zip, exdir = legacy_originals_dir)
  legacy_inputs_dir <- file.path(legacy_originals_dir, "Inputs")
  dir.create(legacy_inputs_dir)
  for (i in seq_along(original_entries))
    file.copy(original_paths[[i]], file.path(legacy_inputs_dir, original_entries[[i]]))
  legacy_originals_zip <- file.path(root, "legacy-with-originals.zip")
  zip::zipr(legacy_originals_zip,
            list.files(legacy_originals_dir, full.names = FALSE, recursive = TRUE),
            root = legacy_originals_dir, mode = "mirror", include_directories = FALSE)
  legacy_originals_inspection <- inspect_saga_export_zip(legacy_originals_zip)
  legacy_data <- read_saga_archive_tables(legacy_originals_zip,
                                          legacy_originals_inspection)
  stopifnot(identical(legacy_originals_inspection$type, "legacy_results"),
            length(legacy_data$tables) >= 4L,
            nrow(legacy_data$tables[["Analytical Splits Extended.csv"]]) == 1L,
            nrow(legacy_data$tables[["Analytical Splits Extended.RData / AnalyticalDataset"]]) == 1L,
            sum(legacy_data$inventory$Status == "Original source") == 4L,
            nrow(legacy_data$inventory) == length(legacy_data$tables))

  legacy_bundle_dir <- file.path(root, "legacy-with-bundle")
  dir.create(legacy_bundle_dir)
  utils::unzip(legacy_zip, exdir = legacy_bundle_dir)
  legacy_bundle_inputs <- file.path(legacy_bundle_dir, "Inputs")
  dir.create(legacy_bundle_inputs)
  SAGA_Inputs <- inputs
  save(SAGA_Inputs, file = file.path(legacy_bundle_inputs, "SAGA Inputs.RData"))
  legacy_bundle_zip <- file.path(root, "legacy-with-bundle.zip")
  zip::zipr(legacy_bundle_zip,
            list.files(legacy_bundle_dir, full.names = FALSE, recursive = TRUE),
            root = legacy_bundle_dir, mode = "mirror", include_directories = FALSE)
  legacy_bundle_inspection <- inspect_saga_export_zip(legacy_bundle_zip)
  legacy_bundle_data <- read_saga_archive_tables(legacy_bundle_zip,
                                                legacy_bundle_inspection)
  stopifnot(identical(legacy_bundle_inspection$type, "legacy_results"),
            "Inputs/SAGA Inputs.RData / SAGA_Inputs / rae" %in%
              names(legacy_bundle_data$tables))
  full_data <- read_saga_archive_tables(full_zip, inspected)
  input_entries <- inspected$entries[startsWith(inspected$entries, "Inputs/")]
  stopifnot("Inputs/SAGA Inputs.RData / SAGA_Inputs / rae" %in%
              names(full_data$tables),
            "Inputs/SAGA Inputs.RData / SAGA_Inputs / analytical" %in%
              names(full_data$tables),
            "Session snapshot / Processed results / Channel" %in% names(full_data$tables),
            any(full_data$tables[["Inputs/SAGA Inputs.RData / Contents"]]$Input == "rois" &
                  full_data$tables[["Inputs/SAGA Inputs.RData / Contents"]]$Status == "Not loaded"),
            setequal(input_entries, c(SAGA_INPUTS_BUNDLE_FILE,
                                      SAGA_INPUTS_MANIFEST_FILE,
                                      SAGA_SESSION_SNAPSHOT_FILE,
                                      SAGA_SESSION_MANIFEST_FILE)),
            !any(grepl(" - (source|roi-source)", input_entries, ignore.case = TRUE)),
            all(inspected$snapshot$input_manifest$Status[
              inspected$snapshot$input_manifest$InputType != "rois"] == "Bundled"),
            !any(grepl("Replace|Restore", names(full_data$tables), ignore.case = TRUE)))
  package_manifest <- data.frame(
    Artifact = c(SAGA_SESSION_SNAPSHOT_FILE, SAGA_INPUTS_BUNDLE_FILE),
    MD5 = c(unname(tools::md5sum(file.path(full_dir, SAGA_SESSION_SNAPSHOT_FILE))),
            unname(tools::md5sum(file.path(full_dir, SAGA_INPUTS_BUNDLE_FILE)))),
    SchemaVersion = SAGA_PACKAGE_SCHEMA_VERSION
  )
  stopifnot(setequal(package_manifest$Artifact,
                     c(SAGA_SESSION_SNAPSHOT_FILE, SAGA_INPUTS_BUNDLE_FILE)))
  input_with_roi <- inputs
  input_with_roi$rois <- data.frame(MainModelVariableName = "Channel", ROI = 0.5)
  roi_dir <- file.path(root, "with-roi")
  dir.create(roi_dir)
  roi_files <- source_files
  roi_path <- file.path(source_dir, "roi-source.xlsx")
  writeLines("roi original", roi_path)
  roi_files$rois <- list(path = roi_path, name = "roi-source.xlsx")
  roi_package <- write_saga_inputs_package(input_with_roi, roi_files, roi_dir)
  roi_env <- new.env(parent = baseenv())
  load(roi_package$bundle_path, envir = roi_env)
  stopifnot(nrow(roi_env$SAGA_Inputs$rois) == 1L,
            readr::read_csv(roi_package$manifest_path, show_col_types = FALSE)$Status[
              readr::read_csv(roi_package$manifest_path, show_col_types = FALSE)$InputType == "rois"
            ] == "Bundled")

  old_snapshot <- snapshot
  old_snapshot$schema_version <- 1L
  old_snapshot$data <- list(all_rags = data$all_rags, analytical = data$analytical,
                            vof_data = data$vof_data, details_raw = data$details_raw)
  old_zip <- write_test_package(file.path(root, "snapshot-v1"), old_snapshot)
  old_dir <- file.path(root, "snapshot-v1-with-inputs")
  dir.create(old_dir)
  utils::unzip(old_zip, exdir = old_dir)
  old_inputs_dir <- file.path(old_dir, "Inputs")
  dir.create(old_inputs_dir)
  SAGA_Inputs <- inputs
  save(SAGA_Inputs, file = file.path(old_inputs_dir, "SAGA Inputs.RData"))
  old_with_inputs_zip <- file.path(root, "snapshot-v1-with-inputs.zip")
  zip::zipr(old_with_inputs_zip,
            list.files(old_dir, full.names = FALSE, recursive = TRUE),
            root = old_dir, mode = "mirror", include_directories = FALSE)
  blocked_old_inspection <- inspect_saga_export_zip(old_zip)
  stopifnot(identical(blocked_old_inspection$type, "legacy_missing_inputs"))
  old_zip <- old_with_inputs_zip
  old_inspection <- inspect_saga_export_zip(old_zip)
  stopifnot(identical(old_inspection$type, "snapshot_v1"),
            "Session snapshot / all_rags" %in%
              names(read_saga_archive_tables(old_zip, old_inspection)$tables))
  incomplete_zip <- write_test_package(file.path(root, "incomplete"), include_outputs = FALSE)
  stopifnot(identical(inspect_saga_export_zip(incomplete_zip)$type, "invalid"))

  unsupported <- snapshot
  unsupported$schema_version <- 999L
  unsupported_zip <- write_test_package(file.path(root, "unsupported"), unsupported,
                                        inputs = inputs, source_files = source_files)
  stopifnot(identical(inspect_saga_export_zip(unsupported_zip)$type, "invalid"))

  altered_dir <- file.path(root, "altered")
  dir.create(altered_dir)
  for (name in c("Analytical Splits Extended.csv", "Side Model Mapping.csv",
                 "Splits Metadata.csv")) writeLines("test", file.path(altered_dir, name))
  altered_snapshot <- snapshot
  altered_snapshot$schema_version <- 1L
  altered_snapshot$data <- list(all_rags = data$all_rags, analytical = data$analytical,
                                vof_data = data$vof_data, details_raw = data$details_raw)
  saveRDS(altered_snapshot, file.path(altered_dir, SAGA_LEGACY_SESSION_SNAPSHOT_FILE), version = 3)
  readr::write_csv(data.frame(File = SAGA_LEGACY_SESSION_SNAPSHOT_FILE, MD5 = "bad",
                              SchemaVersion = altered_snapshot$schema_version),
                   file.path(altered_dir, SAGA_LEGACY_SESSION_MANIFEST_FILE))
  altered_inputs_dir <- file.path(altered_dir, "Inputs")
  dir.create(altered_inputs_dir)
  SAGA_Inputs <- inputs
  save(SAGA_Inputs, file = file.path(altered_inputs_dir, "SAGA Inputs.RData"))
  altered_zip <- file.path(root, "altered.zip")
  zip::zipr(altered_zip,
            list.files(altered_dir, full.names = FALSE, recursive = TRUE),
            root = altered_dir, mode = "mirror", include_directories = FALSE)
  stopifnot(identical(inspect_saga_export_zip(altered_zip)$type, "invalid"))

  corrupt_zip <- file.path(root, "corrupt.zip")
  writeLines("not a zip archive", corrupt_zip)
  stopifnot(identical(inspect_saga_export_zip(corrupt_zip)$type, "invalid"))
}

run_session_package_test()
cat("SESSION_PACKAGE_OK\n")
