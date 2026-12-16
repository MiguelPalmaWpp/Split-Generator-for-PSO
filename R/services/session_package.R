# Versioned session snapshots and safe inspection of exported ZIP packages.
SAGA_SESSION_SNAPSHOT_SCHEMA <- 2L
SAGA_PACKAGE_SCHEMA_VERSION <- 3L
SAGA_SESSION_SNAPSHOT_FILE <- file.path("Inputs", "SAGA Session Snapshot.rds")
SAGA_SESSION_MANIFEST_FILE <- file.path("Inputs", "SAGA Package Manifest.csv")
SAGA_LEGACY_SESSION_SNAPSHOT_FILE <- "SAGA Session Snapshot.rds"
SAGA_LEGACY_SESSION_MANIFEST_FILE <- "SAGA Package Manifest.csv"
SAGA_INPUTS_BUNDLE_FILE <- file.path("Inputs", "SAGA Inputs.RData")
SAGA_INPUTS_MANIFEST_FILE <- file.path("Inputs", "Inputs Manifest.csv")
SAGA_INPUT_KINDS <- c("rae", "analytical", "vof", "model_details", "rois")
SAGA_SOURCE_KINDS <- c(rae = "main", analytical = "analytical", vof = "vof",
                       model_details = "details", rois = "rois")
SAGA_INPUT_LABELS <- c(rae = "RAE", analytical = "Analytical", vof = "VOF",
                       model_details = "ModelDetails", rois = "ROIs")

build_saga_session_snapshot <- function(data, config, channels, results,
                                        clean_results, process_state = list()) {
  required_data <- c("all_rags", "analytical", "vof_data", "details_raw")
  if (!is.list(data) || !all(required_data %in% names(data)) ||
      any(vapply(data[required_data], is.null, logical(1)))) {
    stop("A complete session snapshot requires RAE, Analytical, VOF and ModelDetails.")
  }
  if (!length(channels) || !length(results)) {
    stop("A complete session snapshot requires channels and processed results.")
  }
  channel_names <- names(channels)
  result_names <- names(results)
  if (is.null(channel_names) || anyNA(channel_names) || any(!nzchar(channel_names)) ||
      anyDuplicated(channel_names) || is.null(result_names) ||
      anyNA(result_names) || any(!nzchar(result_names)) ||
      any(!result_names %in% channel_names)) {
    stop("Session snapshot channel and result names must be valid and consistent.")
  }
  if (!is.list(clean_results) ||
      (length(clean_results) && (is.null(names(clean_results)) ||
       any(!names(clean_results) %in% channel_names)))) {
    stop("Session snapshot clean-result mapping is invalid.")
  }
  list(
    schema_version = SAGA_SESSION_SNAPSHOT_SCHEMA,
    created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    data = data[c("schema_metadata", "cross_cols")],
    config = config,
    channels = channels,
    results = results,
    clean_results = clean_results,
    process_state = process_state
  )
}

# Store normalized source tables in one bundle; source uploads are not copied.
write_saga_inputs_package <- function(inputs, source_files, directory) {
  inputs_dir <- file.path(directory, "Inputs")
  dir.create(inputs_dir, recursive = TRUE, showWarnings = FALSE)
  if (!is.list(inputs)) stop("SAGA Inputs must be supplied as a named list.")
  if (is.null(names(inputs)) || !identical(names(inputs), SAGA_INPUT_KINDS)) {
    stop("SAGA Inputs must contain the five canonical source names.")
  }
  for (kind in setdiff(SAGA_INPUT_KINDS, "rois")) {
    if (!is.data.frame(inputs[[kind]])) {
      stop(paste("The", SAGA_INPUT_LABELS[[kind]], "source table is unavailable."))
    }
  }
  if (!is.null(inputs$rois) && !is.data.frame(inputs$rois)) {
    stop("The ROIs source must be a table or NULL.")
  }

  SAGA_Inputs <- inputs
  bundle_path <- file.path(directory, SAGA_INPUTS_BUNDLE_FILE)
  save(SAGA_Inputs, file = bundle_path, version = 3)
  bundle_md5 <- unname(tools::md5sum(bundle_path))

  manifest <- lapply(SAGA_INPUT_KINDS, function(kind) {
    source <- source_files[[SAGA_SOURCE_KINDS[[kind]]]]
    if (identical(kind, "rois") && is.null(inputs$rois)) {
      return(data.frame(InputType = kind, Status = "Not loaded",
                        OriginalName = "", ArchivePath = "", MD5 = "",
                        stringsAsFactors = FALSE))
    }
    original_name <- if (!is.null(source$name) && length(source$name)) {
      basename(as.character(source$name[[1]]))
    } else ""
    data.frame(
      InputType = kind, Status = "Bundled", OriginalName = original_name,
      ArchivePath = gsub("\\\\", "/", SAGA_INPUTS_BUNDLE_FILE),
      MD5 = bundle_md5, stringsAsFactors = FALSE
    )
  })
  manifest <- do.call(rbind, manifest)
  manifest_path <- file.path(directory, SAGA_INPUTS_MANIFEST_FILE)
  readr::write_csv(manifest, manifest_path, na = "")
  list(
    files = c(bundle_path, manifest_path),
    bundle_path = bundle_path,
    manifest_path = manifest_path,
    bundle_md5 = bundle_md5
  )
}

inspect_saga_export_zip <- function(path) {
  invalid <- function(message) list(type = "invalid", message = message)
  if (is.null(path) || length(path) != 1L || !file.exists(path)) {
    return(invalid("Select an existing SAGA export ZIP."))
  }
  entries <- tryCatch(utils::unzip(path, list = TRUE)$Name, error = function(e) NULL)
  if (is.null(entries) || !length(entries)) return(invalid("The ZIP is corrupt or empty."))
  normalized <- gsub("\\\\", "/", entries)
  unsafe <- grepl("^/|^[A-Za-z]:|(^|/)\\.\\.(/|$)|(^|/)\\./", normalized)
  if (any(unsafe)) return(invalid("The ZIP contains an unsafe file path."))
  if (anyDuplicated(tolower(normalized))) return(invalid("The ZIP contains duplicate file paths."))
  root_entries <- normalized[!grepl("/", normalized, fixed = TRUE)]
  legacy_required <- c("Analytical Splits Extended.csv", "Side Model Mapping.csv",
                       "Splits Metadata.csv")
  missing_outputs <- setdiff(legacy_required, root_entries)
  if (length(missing_outputs)) {
    return(invalid(paste("ZIP is missing required result file(s):",
                         paste(missing_outputs, collapse = ", "))))
  }
  snapshot_pos <- which(normalized %in% c(
    SAGA_LEGACY_SESSION_SNAPSHOT_FILE, SAGA_SESSION_SNAPSHOT_FILE
  ))
  manifest_pos <- which(normalized %in% c(
    SAGA_LEGACY_SESSION_MANIFEST_FILE, SAGA_SESSION_MANIFEST_FILE
  ))
  if (length(snapshot_pos) > 1L || length(manifest_pos) > 1L) {
    return(invalid("The ZIP contains duplicate SAGA package metadata."))
  }
  input_entries <- normalized[startsWith(normalized, "Inputs/")]
  source_entries <- setdiff(input_entries, c(
    SAGA_INPUTS_BUNDLE_FILE, SAGA_INPUTS_MANIFEST_FILE,
    SAGA_SESSION_SNAPSHOT_FILE, SAGA_SESSION_MANIFEST_FILE
  ))
  source_prefix <- sub("^Inputs/([^ ]+) - .+$", "\\1", source_entries)
  required_source_prefixes <- c("RAE", "Analytical", "VOF", "ModelDetails")
  originals_complete <- length(source_entries) > 0L &&
    all(grepl("^Inputs/(RAE|Analytical|VOF|ModelDetails|ROIs) - [^/]+$",
              source_entries)) &&
    !anyDuplicated(source_prefix) &&
    all(required_source_prefixes %in% source_prefix)
  has_inputs_bundle <- SAGA_INPUTS_BUNDLE_FILE %in% normalized
  has_inputs <- has_inputs_bundle || originals_complete
  legacy_without_inputs <- function() {
    list(type = "legacy_missing_inputs",
         message = paste(
           "Legacy format detected.",
           "To browse or restore this package, add an Inputs/ folder to the ZIP",
           "containing the four original source files (RAE, Analytical, VOF, and",
           "ModelDetails) or Inputs/SAGA Inputs.RData."
         ), entries = normalized, files = normalized, channels = character(0),
         schema_version = NA_integer_)
  }
  if (!length(snapshot_pos)) {
    if (!has_inputs) return(legacy_without_inputs())
    if (length(source_entries) && !originals_complete && !has_inputs_bundle) {
      return(legacy_without_inputs())
    }
    return(list(type = "legacy_results", message = "Legacy results package; opens read-only.",
                entries = normalized, files = normalized, channels = character(0),
                schema_version = NA_integer_))
  }
  if (!has_inputs) return(legacy_without_inputs())
  if (!length(manifest_pos)) return(invalid("Session snapshot manifest is missing."))
  inputs <- NULL
  temp_dir <- tempfile("saga_zip_inspect_")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
  utils::unzip(path, files = normalized[c(snapshot_pos, manifest_pos)],
               exdir = temp_dir)
  snapshot_entry <- normalized[[snapshot_pos]]
  manifest_entry <- normalized[[manifest_pos]]
  snapshot_path <- file.path(temp_dir, snapshot_entry)
  manifest_path <- file.path(temp_dir, manifest_entry)
  manifest <- tryCatch(utils::read.csv(manifest_path, stringsAsFactors = FALSE),
                       error = function(e) NULL)
  if (is.null(manifest) || !all(c("MD5", "SchemaVersion") %in% names(manifest))) {
    return(invalid("Package manifest is missing or malformed."))
  }
  schema_values <- unique(suppressWarnings(as.integer(manifest$SchemaVersion)))
  if (length(schema_values) != 1L || is.na(schema_values)) {
    return(invalid("Package manifest schema is missing or inconsistent."))
  }
  if (schema_values == 1L) {
    if (nrow(manifest) != 1L || !"File" %in% names(manifest) ||
        !identical(as.character(manifest$File[[1]]), SAGA_LEGACY_SESSION_SNAPSHOT_FILE) ||
        !identical(snapshot_entry, SAGA_LEGACY_SESSION_SNAPSHOT_FILE)) {
      return(invalid("Version 1 package manifest is malformed."))
    }
    snapshot_hash <- as.character(manifest$MD5[[1]])
  } else if (schema_values == 2L) {
    if (nrow(manifest) != 2L || !"Artifact" %in% names(manifest) ||
        !setequal(as.character(manifest$Artifact),
                  c(SAGA_LEGACY_SESSION_SNAPSHOT_FILE, SAGA_INPUTS_BUNDLE_FILE)) ||
        !identical(snapshot_entry, SAGA_LEGACY_SESSION_SNAPSHOT_FILE) ||
        !identical(manifest_entry, SAGA_LEGACY_SESSION_MANIFEST_FILE)) {
      return(invalid("Version 2 package manifest is malformed."))
    }
    snapshot_hash <- as.character(manifest$MD5[
      match(SAGA_LEGACY_SESSION_SNAPSHOT_FILE, manifest$Artifact)
    ])
  } else if (schema_values == SAGA_PACKAGE_SCHEMA_VERSION) {
    expected_artifacts <- c(SAGA_SESSION_SNAPSHOT_FILE, SAGA_INPUTS_BUNDLE_FILE)
    expected_inputs <- c(SAGA_SESSION_SNAPSHOT_FILE, SAGA_SESSION_MANIFEST_FILE,
                         SAGA_INPUTS_BUNDLE_FILE, SAGA_INPUTS_MANIFEST_FILE)
    input_entries <- normalized[startsWith(normalized, "Inputs/")]
    extra_inputs <- setdiff(input_entries, expected_inputs)
    source_prefixes <- c("RAE", "Analytical", "VOF", "ModelDetails", "ROIs")
    extra_prefix <- sub("^Inputs/([^ ]+) - .+$", "\\1", extra_inputs)
    required_prefixes <- c("RAE", "Analytical", "VOF", "ModelDetails")
    valid_extra_inputs <- !length(extra_inputs) ||
      (all(grepl("^Inputs/(RAE|Analytical|VOF|ModelDetails|ROIs) - [^/]+$", extra_inputs)) &&
       !anyDuplicated(extra_prefix) &&
       all(required_prefixes %in% extra_prefix) &&
       all(extra_prefix %in% source_prefixes))
    if (nrow(manifest) != 2L || !"Artifact" %in% names(manifest) ||
        !setequal(as.character(manifest$Artifact), expected_artifacts) ||
        !identical(snapshot_entry, SAGA_SESSION_SNAPSHOT_FILE) ||
        !identical(manifest_entry, SAGA_SESSION_MANIFEST_FILE) ||
        !all(expected_inputs %in% input_entries) || !valid_extra_inputs) {
      return(invalid("Version 3 package layout or manifest is malformed."))
    }
    snapshot_hash <- as.character(manifest$MD5[
      match(SAGA_SESSION_SNAPSHOT_FILE, manifest$Artifact)
    ])
  } else {
    return(invalid(paste("Unsupported package schema:", schema_values)))
  }
  actual_md5 <- unname(tools::md5sum(snapshot_path))
  manifest_md5 <- tolower(snapshot_hash)
  if (is.na(actual_md5) || is.na(manifest_md5) ||
      !identical(tolower(actual_md5), manifest_md5)) {
    return(invalid("Session snapshot checksum does not match the package manifest."))
  }
  snapshot <- tryCatch(readRDS(snapshot_path), error = function(e) NULL)
  if (!is.list(snapshot) || is.null(snapshot$schema_version)) {
    return(invalid("Session snapshot is unreadable or has no schema version."))
  }
  if (!as.integer(snapshot$schema_version) %in% c(1L, SAGA_SESSION_SNAPSHOT_SCHEMA)) {
    return(invalid(paste("Unsupported session snapshot schema:", snapshot$schema_version)))
  }
  manifest_schema <- suppressWarnings(as.integer(manifest$SchemaVersion[[1]]))
  schema_compatible <- if (identical(schema_values, SAGA_PACKAGE_SCHEMA_VERSION)) {
    identical(as.integer(snapshot$schema_version), SAGA_SESSION_SNAPSHOT_SCHEMA)
  } else {
    manifest_schema == snapshot$schema_version
  }
  if (is.na(manifest_schema) || manifest_schema != schema_values ||
      !isTRUE(schema_compatible)) {
    return(invalid("Package manifest schema does not match the session snapshot."))
  }
  required_data <- c("all_rags", "analytical", "vof_data", "details_raw")
  has_v1_data <- is.list(snapshot$data) && all(required_data %in% names(snapshot$data)) &&
    all(vapply(snapshot$data[required_data], is.data.frame, logical(1)))
  if (!is.list(snapshot$data) ||
      (snapshot$schema_version == 1L && !has_v1_data)) {
    return(invalid("Session snapshot is missing a required source table."))
  }
  if (snapshot$schema_version == 2L) {
    bundle_pos <- which(normalized == SAGA_INPUTS_BUNDLE_FILE)
    inputs_manifest_pos <- which(normalized == SAGA_INPUTS_MANIFEST_FILE)
    if (length(bundle_pos) != 1L || length(inputs_manifest_pos) != 1L) {
      return(invalid(paste("Version 2 package is missing its Inputs bundle or manifest.",
                           "Found entries:", paste(normalized, collapse = ", "))))
    }
    expected_bundle_md5 <- tolower(as.character(manifest$MD5[
      match(SAGA_INPUTS_BUNDLE_FILE, manifest$Artifact)
    ]))
    utils::unzip(path, files = normalized[bundle_pos], exdir = temp_dir)
    bundle_path <- file.path(temp_dir, SAGA_INPUTS_BUNDLE_FILE)
    actual_bundle_md5 <- tolower(unname(tools::md5sum(bundle_path)))
    if (is.na(expected_bundle_md5) || !identical(actual_bundle_md5, expected_bundle_md5)) {
      return(invalid("Inputs RData checksum does not match the package manifest."))
    }
    inputs_env <- new.env(parent = baseenv())
    input_objects <- tryCatch(load(bundle_path, envir = inputs_env), error = function(e) character())
    if (!"SAGA_Inputs" %in% input_objects || !is.list(inputs_env$SAGA_Inputs) ||
        !identical(names(inputs_env$SAGA_Inputs), SAGA_INPUT_KINDS) ||
        !all(vapply(inputs_env$SAGA_Inputs[setdiff(SAGA_INPUT_KINDS, "rois")],
                    is.data.frame, logical(1))) ||
        (!is.null(inputs_env$SAGA_Inputs$rois) &&
         !is.data.frame(inputs_env$SAGA_Inputs$rois))) {
      return(invalid("Inputs RData does not contain the required SAGA_Inputs tables."))
    }
    inputs <- inputs_env$SAGA_Inputs
    utils::unzip(path, files = normalized[inputs_manifest_pos], exdir = temp_dir)
    input_manifest <- tryCatch(utils::read.csv(
      file.path(temp_dir, SAGA_INPUTS_MANIFEST_FILE), stringsAsFactors = FALSE
    ), error = function(e) NULL)
    if (is.null(input_manifest) || !all(c("InputType", "Status", "OriginalName",
                                           "ArchivePath", "MD5") %in% names(input_manifest)) ||
        nrow(input_manifest) != length(SAGA_INPUT_KINDS) ||
        anyDuplicated(as.character(input_manifest$InputType)) ||
        !setequal(as.character(input_manifest$InputType), SAGA_INPUT_KINDS) ||
        any(!as.character(input_manifest$Status) %in%
            if (schema_values == SAGA_PACKAGE_SCHEMA_VERSION) {
              c("Bundled", "Not loaded")
            } else {
              c("Included", "Not loaded")
            })) {
      return(invalid("Inputs manifest is missing or malformed."))
    }
    if (identical(schema_values, SAGA_PACKAGE_SCHEMA_VERSION)) {
      required_rows <- input_manifest$InputType != "rois"
      if (any(input_manifest$Status[required_rows] != "Bundled") ||
          any(input_manifest$ArchivePath[required_rows] != SAGA_INPUTS_BUNDLE_FILE) ||
          any(tolower(input_manifest$MD5[required_rows]) != actual_bundle_md5)) {
        return(invalid("Inputs manifest does not match the bundled source tables."))
      }
      bundled_roi <- input_manifest[input_manifest$InputType == "rois", , drop = FALSE]
      if (nrow(bundled_roi) != 1L ||
          (!identical(bundled_roi$Status[[1]], "Not loaded") &&
           (!identical(bundled_roi$Status[[1]], "Bundled") ||
            !identical(bundled_roi$ArchivePath[[1]], SAGA_INPUTS_BUNDLE_FILE) ||
            !identical(tolower(bundled_roi$MD5[[1]]), actual_bundle_md5)))) {
        return(invalid("ROI manifest entry does not match the bundled source tables."))
      }
      extras <- setdiff(
        normalized[startsWith(normalized, "Inputs/")],
        c(SAGA_SESSION_SNAPSHOT_FILE, SAGA_SESSION_MANIFEST_FILE,
          SAGA_INPUTS_BUNDLE_FILE, SAGA_INPUTS_MANIFEST_FILE)
      )
      prefix_to_type <- c(
        RAE = "rae", Analytical = "analytical", VOF = "vof",
        ModelDetails = "model_details", ROIs = "rois"
      )
      for (entry in extras) {
        prefix <- sub("^Inputs/([^ ]+) - .+$", "\\1", entry)
        input_type <- unname(prefix_to_type[[prefix]])
        original_name <- input_manifest$OriginalName[
          match(input_type, input_manifest$InputType)
        ]
        if (!length(original_name) || is.na(original_name) ||
            (nzchar(original_name) && !identical(
              basename(entry), paste0(prefix, " - ", original_name)
            ))) {
          return(invalid(paste("Original input filename does not match its manifest entry:", entry)))
        }
      }
    }
    for (i in seq_len(nrow(input_manifest))) {
      row <- input_manifest[i, , drop = FALSE]
      included_status <- if (schema_values == SAGA_PACKAGE_SCHEMA_VERSION) "Bundled" else "Included"
      if (row$InputType != "rois" && row$Status != included_status) {
        return(invalid(paste("Required source is marked not loaded:", row$InputType)))
      }
      if (identical(row$Status, "Not loaded")) {
        if (row$InputType != "rois" || nzchar(row$OriginalName) ||
            nzchar(row$ArchivePath) || nzchar(row$MD5)) {
          return(invalid("Inputs manifest contains a path for a source marked not loaded."))
        }
        next
      }
      if (identical(schema_values, SAGA_PACKAGE_SCHEMA_VERSION)) {
        original_name <- as.character(row$OriginalName[[1]])
        if (!is.na(original_name) && nzchar(original_name) &&
            basename(original_name) != original_name) {
          return(invalid("Inputs manifest contains an invalid original filename."))
        }
        next
      }
      if (!nzchar(row$OriginalName) || basename(row$OriginalName) != row$OriginalName) {
        return(invalid("Inputs manifest contains an invalid original filename."))
      }
      source_pos <- which(normalized == row$ArchivePath)
      if (length(source_pos) != 1L || !startsWith(row$ArchivePath, "Inputs/")) {
        return(invalid(paste("Original input file is missing or duplicated:", row$ArchivePath)))
      }
      utils::unzip(path, files = normalized[source_pos], exdir = temp_dir)
      original_path <- file.path(temp_dir, row$ArchivePath)
      source_md5 <- tolower(unname(tools::md5sum(original_path)))
      if (is.na(source_md5) || !identical(source_md5, tolower(row$MD5))) {
        return(invalid(paste("Original input checksum does not match:", row$ArchivePath)))
      }
    }
    if (!all(SAGA_INPUT_KINDS[SAGA_INPUT_KINDS != "rois"] %in%
             input_manifest$InputType[input_manifest$Status %in%
               c("Included", "Bundled")])) {
      return(invalid("The package is missing one or more required original input files."))
    }
    roi_status <- input_manifest$Status[match("rois", input_manifest$InputType)]
    if (identical(roi_status, "Not loaded") != is.null(inputs_env$SAGA_Inputs$rois)) {
      return(invalid("ROI availability differs between the input manifest and RData bundle."))
    }
    snapshot$input_manifest <- input_manifest
  }
  channel_names <- names(snapshot$channels)
  result_names <- names(snapshot$results)
  clean_names <- names(snapshot$clean_results)
  if (!is.list(snapshot$channels) || !length(snapshot$channels) ||
      is.null(channel_names) || anyNA(channel_names) || any(!nzchar(channel_names)) ||
      anyDuplicated(channel_names) ||
      !all(vapply(snapshot$channels, is.list, logical(1))) ||
      !is.list(snapshot$results) ||
      is.null(result_names) || anyNA(result_names) || any(!nzchar(result_names)) ||
      anyDuplicated(result_names) || any(!result_names %in% channel_names) ||
      !is.list(snapshot$clean_results) ||
      (length(snapshot$clean_results) > 0L && is.null(clean_names)) ||
      any(!clean_names %in% channel_names)) {
    return(invalid("Session snapshot has invalid channel or result mappings."))
  }
  if (!is.list(snapshot$config) || !is.list(snapshot$process_state)) {
    return(invalid("Session snapshot configuration is malformed."))
  }
  malformed_result <- vapply(snapshot$results, function(result) {
    !is.null(result) && (!is.list(result) || !is.data.frame(result$rag) ||
      (!is.null(result$split_manifest) && !is.data.frame(result$split_manifest)))
  }, logical(1))
  if (any(malformed_result)) return(invalid("Session snapshot contains malformed processed results."))
  list(type = if (snapshot$schema_version == 1L) "snapshot_v1" else "full_session",
       message = "SAGA package; ready to restore.",
       entries = normalized, files = normalized, channels = channel_names,
       schema_version = snapshot$schema_version, created_at = snapshot$created_at,
       snapshot = snapshot, inputs = inputs)
}

read_saga_export_zip <- function(path, inspection = inspect_saga_export_zip(path)) {
  if (!inspection$type %in% c("snapshot_v1", "full_session")) {
    stop(inspection$message %||% "This ZIP is not a full session package.")
  }
  inspection$snapshot
}

# Read a source upload stored under Inputs/ into one or more read-only tables.
read_saga_original_input <- function(path, entry) {
  prefix <- sub("^Inputs/([^ ]+) - .+$", "\\1", entry)
  label <- basename(entry)
  ext <- tolower(tools::file_ext(entry))
  if (identical(ext, "csv")) {
    table <- data.table::fread(path, data.table = FALSE, showProgress = FALSE,
                               encoding = "UTF-8")
    return(stats::setNames(list(as.data.frame(table)), label))
  }
  if (identical(ext, "rdata")) {
    env <- new.env(parent = baseenv())
    object_names <- load(path, envir = env)
    tables <- lapply(object_names, function(object_name) env[[object_name]])
    is_table <- vapply(tables, is.data.frame, logical(1))
    tables <- tables[is_table]
    if (!length(tables)) stop("RData contains no data-frame tables.", call. = FALSE)
    names(tables) <- paste(label, names(tables), sep = " / ")
    return(tables)
  }
  if (ext %in% c("xlsx", "xls")) {
    sheets <- readxl::excel_sheets(path)
    tables <- lapply(sheets, function(sheet) {
      as.data.frame(readxl::read_excel(path, sheet = sheet))
    })
    names(tables) <- paste(label, sheets, sep = " / ")
    return(tables)
  }
  if (identical(prefix, "RAE") && identical(ext, "zip")) {
    entries <- utils::unzip(path, list = TRUE)$Name
    normalized <- gsub("\\\\", "/", entries)
    unsafe <- grepl("^/|^[A-Za-z]:|(^|/)\\.\\.(/|$)|(^|/)\\./", normalized)
    if (any(unsafe)) stop("RAE ZIP contains an unsafe path.", call. = FALSE)
    candidates <- normalized[grepl("\\.(txt|csv)$", normalized, ignore.case = TRUE)]
    if (!length(candidates)) stop("RAE ZIP contains no TXT or CSV data file.", call. = FALSE)
    temp_dir <- tempfile("saga_rae_input_")
    dir.create(temp_dir)
    on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
    utils::unzip(path, files = candidates, exdir = temp_dir)
    paths <- file.path(temp_dir, candidates)
    tables <- lapply(paths, data.table::fread, data.table = FALSE,
                     showProgress = FALSE, encoding = "UTF-8")
    names(tables) <- paste(label, basename(candidates), sep = " / ")
    return(tables)
  }
  stop(paste("Unsupported original input format for", prefix, "."), call. = FALSE)
}

# Read all tabular content in an export ZIP without installing it in the app session.
read_saga_archive_tables <- function(path,
                                    inspection = inspect_saga_export_zip(path)) {
  if (!inspection$type %in% c("legacy_results", "snapshot_v1", "full_session")) {
    stop("Select a valid SAGA results archive.", call. = FALSE)
  }
  temp_dir <- tempfile("saga_archive_view_")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
  utils::unzip(path, files = inspection$entries, exdir = temp_dir)
  tables <- list()
  inventory <- list()
  add_table <- function(file, name, value, status = "Loaded") {
    tables[[name]] <<- as.data.frame(value)
    inventory[[length(inventory) + 1L]] <<- data.frame(
      File = file, Table = name, Rows = nrow(value), Columns = ncol(value),
      Status = status, stringsAsFactors = FALSE
    )
  }

  for (entry in inspection$entries) {
    if (endsWith(entry, "/")) next
    file_path <- file.path(temp_dir, entry)
    ext <- tolower(tools::file_ext(entry))
    tryCatch({
      if (startsWith(entry, "Inputs/") &&
          !entry %in% c(SAGA_INPUTS_BUNDLE_FILE, SAGA_INPUTS_MANIFEST_FILE,
                        SAGA_SESSION_SNAPSHOT_FILE, SAGA_SESSION_MANIFEST_FILE)) {
        original_tables <- read_saga_original_input(file_path, entry)
        for (table_name in names(original_tables)) {
          add_table(entry, table_name, original_tables[[table_name]], "Original source")
        }
      } else if (identical(ext, "csv")) {
        parsed <- readr::read_csv(file_path, show_col_types = FALSE,
                                  progress = FALSE, name_repair = "unique")
        add_table(entry, entry, parsed)
      } else if (identical(ext, "rdata")) {
        env <- new.env(parent = baseenv())
        object_names <- load(file_path, envir = env)
        overview <- list()
        for (object_name in object_names) {
          object <- env[[object_name]]
          if (identical(object_name, "SAGA_Inputs") && is.list(object)) {
            for (kind in SAGA_INPUT_KINDS) {
              value <- object[[kind]]
              table_name <- paste(entry, object_name, kind, sep = " / ")
              if (is.data.frame(value)) {
                add_table(entry, table_name, value)
                overview[[length(overview) + 1L]] <- data.frame(
                  Input = kind, Status = "Available", Rows = nrow(value),
                  Columns = ncol(value), stringsAsFactors = FALSE
                )
              } else {
                overview[[length(overview) + 1L]] <- data.frame(
                  Input = kind, Status = "Not loaded", Rows = NA_integer_,
                  Columns = NA_integer_, stringsAsFactors = FALSE
                )
              }
            }
          } else if (is.data.frame(object)) {
            add_table(entry, paste(entry, object_name, sep = " / "), object)
          } else {
            overview[[length(overview) + 1L]] <- data.frame(
              Object = object_name, Class = paste(class(object), collapse = ", "),
              stringsAsFactors = FALSE
            )
          }
        }
        if (length(overview)) add_table(entry, paste(entry, "Contents", sep = " / "),
                                        do.call(rbind, overview), "Loaded object summary")
        if (!length(object_names)) add_table(entry, entry,
          data.frame(Status = "No objects in RData", stringsAsFactors = FALSE),
          "Empty RData")
      } else if (identical(ext, "xlsx") || identical(ext, "xls")) {
        sheets <- readxl::excel_sheets(file_path)
        for (sheet in sheets) {
          add_table(entry, paste(entry, sheet, sep = " / "),
                    readxl::read_excel(file_path, sheet = sheet))
        }
      } else {
        add_table(entry, entry, data.frame(
          Status = paste("Preview is unavailable for", ext, "files."),
          stringsAsFactors = FALSE
        ), "Loaded file summary")
      }
    }, error = function(e) {
      add_table(entry, paste(entry, "Read warning", sep = " / "), data.frame(
        Status = "This file could not be read.",
        Detail = conditionMessage(e),
        stringsAsFactors = FALSE
      ), "Read warning")
    })
  }
  if (inspection$type %in% c("snapshot_v1", "full_session")) {
    snapshot <- inspection$snapshot
    snapshot_tables <- if (snapshot$schema_version == 1L) snapshot$data else list()
    for (channel in names(snapshot$results)) {
      result <- snapshot$results[[channel]]
      if (is.data.frame(result$rag)) snapshot_tables[[paste("Processed results", channel, sep = " / ")]] <- result$rag
      if (is.data.frame(result$split_manifest)) snapshot_tables[[paste("Processed split manifest", channel, sep = " / ")]] <- result$split_manifest
    }
    for (channel in names(snapshot$clean_results)) {
      result <- snapshot$clean_results[[channel]]
      if (is.data.frame(result$rag)) snapshot_tables[[paste("Base results", channel, sep = " / ")]] <- result$rag
      if (is.data.frame(result$split_manifest)) snapshot_tables[[paste("Base split manifest", channel, sep = " / ")]] <- result$split_manifest
    }
    snapshot_tables <- snapshot_tables[vapply(snapshot_tables, is.data.frame, logical(1))]
    for (table_name in names(snapshot_tables)) {
      add_table(SAGA_SESSION_SNAPSHOT_FILE, paste("Session snapshot", table_name, sep = " / "),
                snapshot_tables[[table_name]])
    }
    add_table(SAGA_SESSION_SNAPSHOT_FILE, "Session snapshot / Channel configuration", data.frame(
      Channel = names(snapshot$channels),
      ModelVariable = vapply(snapshot$channels, function(x) x$model_variable %||% "", character(1)),
      HasProcessedResult = names(snapshot$channels) %in% names(snapshot$results),
      stringsAsFactors = FALSE
    ))
    snapshot_settings <- function(values, parent = "") {
      if (!length(values)) return(data.frame(Setting = character(), Value = character()))
      rows <- lapply(names(values), function(key) {
        value <- values[[key]]
        path <- if (nzchar(parent)) paste(parent, key, sep = ".") else key
        if (is.list(value) && !is.data.frame(value)) {
          return(snapshot_settings(value, path))
        }
        rendered <- if (is.data.frame(value)) {
          paste0("<", nrow(value), " rows x ", ncol(value), " columns>")
        } else paste(as.character(value), collapse = ", ")
        data.frame(Setting = path, Value = rendered, stringsAsFactors = FALSE)
      })
      do.call(rbind, rows)
    }
    settings_table <- snapshot_settings(snapshot$config)
    if (nrow(settings_table)) add_table(SAGA_SESSION_SNAPSHOT_FILE,
      "Session snapshot / Project configuration", settings_table)
  }
  if (!length(tables)) stop("The archive contains no tables to inspect.", call. = FALSE)
  list(tables = tables, inventory = do.call(rbind, inventory))
}
