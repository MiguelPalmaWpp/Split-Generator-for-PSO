# Bring a Splits Metadata file from an older format to the current one, so the
# metadata of active projects keeps working. Older formats:
#   - "legacy": Type/Name/Splits rows (or BreakInfo in the oldest files);
#   - "no_period": RecordType rows without ReportPeriod, ReportStart, ReportEnd.
# Nothing is recalculated: values are copied, only the layout changes.

# Read the file as written: no trimming of separators, no row merging.
read_splits_metadata_raw <- function(path) {
  df <- tryCatch(
    data.table::fread(path, sep = "auto", data.table = FALSE, check.names = FALSE,
                      colClasses = "character", na.strings = NULL, fill = TRUE,
                      strip.white = FALSE, encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(df) || ncol(df) < 2L) {
    df <- utils::read.csv(path, check.names = FALSE, colClasses = "character",
                          na.strings = character(0), strip.white = FALSE,
                          encoding = "UTF-8")
  }
  names(df) <- trimws(sub("^(\ufeff|<U\\+FEFF>|\u00ef\u00bb\u00bf)", "", names(df)))
  df[] <- lapply(df, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
  df
}

splits_metadata_format <- function(df) {
  if ("RecordType" %in% names(df)) {
    if (all(c("ReportPeriod", "ReportStart", "ReportEnd") %in% names(df))) "current" else "no_period"
  } else if ("Type" %in% names(df)) "legacy" else "unknown"
}

# SAP components: " ||| " between splits; older files used "|" and kept
# "|FirstTimeBreak", "|GeoLabel2" and "|Halo" attached to the split before them.
split_metadata_components <- function(raw) {
  raw <- trimws(as.character(raw %||% ""))
  if (is.na(raw) || !nzchar(raw)) return(character(0))
  if (grepl("\\s\\|\\|\\|\\s", raw, perl = TRUE)) {
    parts <- trimws(strsplit(raw, "\\s\\|\\|\\|\\s", perl = TRUE)[[1]])
    return(parts[nzchar(parts)])
  }
  tokens <- trimws(strsplit(raw, "|", fixed = TRUE)[[1]])
  tokens <- tokens[nzchar(tokens)]
  suffix <- grepl("^[[:alpha:]]+TimeBreak$|^GeoLabel[0-9]+$|^Halo$", tokens, ignore.case = TRUE)
  out <- character(0)
  for (i in seq_along(tokens)) {
    if (suffix[[i]] && length(out)) out[length(out)] <- paste0(out[length(out)], "|", tokens[[i]])
    else out <- c(out, tokens[[i]])
  }
  out
}

legacy_metadata_to_records <- function(df) {
  df <- rename_legacy_sap_column(df)
  get <- function(row, col) if (col %in% names(row)) trimws(row[[col]][[1]]) else ""
  get_raw <- function(row, col) if (col %in% names(row)) row[[col]][[1]] else ""
  new_format <- all(c("Name", "Splits") %in% names(df))
  carried <- c("ModelVariable", "SplitOrder", "ActivityKeyword", "SpendKeyword",
               "ModelMetric", "VarNameInclude", "MinPeriod", "MaxPeriod", "UpdateLabel",
               "TimeBreakLabel", "GeoLabel", "HaloLabel", "BreakDefaultSeparator",
               "BreakMissingPartValue")
  rows <- list()
  add <- function(values) rows[[length(rows) + 1L]] <<- as.data.frame(
    values, check.names = FALSE, stringsAsFactors = FALSE)
  for (i in seq_len(nrow(df))) {
    row <- df[i, , drop = FALSE]
    type <- get(row, "Type")
    base <- list(ConfigVersion = "4", Channel = get(row, "Channel"))
    if (identical(type, "Config")) {
      values <- c(base, RecordType = "Channel")
      for (col in intersect(carried, names(df))) values[[col]] <- get_raw(row, col)
      add(values)
    } else if (identical(type, "Break")) {
      if (new_format && nzchar(get(row, "Name"))) {
        parts <- trimws(strsplit(get(row, "Name"), "|", fixed = TRUE)[[1]])
        info <- strsplit(get_raw(row, "Splits"), "|", fixed = TRUE)[[1]]
      } else {
        info <- strsplit(get_raw(row, "BreakInfo"), "|", fixed = TRUE)[[1]]
        parts <- if (length(info) > 2L) trimws(info[-(1:2)]) else character(0)
      }
      parts <- parts[nzchar(parts)]
      values <- c(base, RecordType = "Break", BreakDimension = get(row, "SplitOrder"),
                  BreakSeparator = if (length(info) && nzchar(info[[1]])) info[[1]] else " - ",
                  BreakPartCount = if (length(info) >= 2L) trimws(info[[2]]) else as.character(length(parts)),
                  BreakMissingPartValue = get(row, "BreakMissingPartValue"))
      for (k in seq_along(parts)) values[[paste0("BreakPart", k)]] <- parts[[k]]
      add(values)
    } else if (identical(type, "Rename")) {
      source <- get(row, "RenameSource"); alias <- get(row, "RenameAlias")
      add(c(base, RecordType = "Rename",
            RenameSource = if (nzchar(source)) source else get(row, "SplitOrder"),
            RenameAlias = if (nzchar(alias)) alias else get(row, "Name")))
    } else if (identical(type, "Merge")) {
      sap <- if (new_format) get(row, "Name") else get(row, "SplitOrder")
      parts <- split_metadata_components(if (new_format) get(row, "Splits") else get(row, "BreakInfo"))
      for (k in seq_along(parts)) {
        add(c(base, RecordType = "SAP", ModelMetric = get(row, "ModelMetric"),
              VariableSplit = parts[[k]], SAP = sap, MergeOrder = as.character(k)))
      }
    } else {
      stop("Splits Metadata has an unsupported Type: ", type, call. = FALSE)
    }
  }
  out <- dplyr::bind_rows(rows)
  out[] <- lapply(out, function(x) { x[is.na(x)] <- ""; x })
  out
}

# `period`: list(preset, start, end), as metadata_report_period() returns it.
upgrade_splits_metadata <- function(df, period) {
  stopifnot(is.list(period), period$preset %in% names(REPORT_PERIOD_PRESETS))
  format <- splits_metadata_format(df)
  if (identical(format, "unknown")) stop("This file is not a Splits Metadata file.", call. = FALSE)
  if (identical(format, "legacy")) df <- legacy_metadata_to_records(df)
  df <- rename_legacy_sap_column(df)
  channel <- df$RecordType == "Channel"
  custom <- identical(period$preset, "custom")
  df$ReportPeriod <- ifelse(channel, period$preset, "")
  df$ReportStart <- ifelse(channel & custom, if (custom) format(as.Date(period$start)) else "", "")
  df$ReportEnd <- ifelse(channel & custom, if (custom) format(as.Date(period$end)) else "", "")
  df$ConfigVersion <- "4"
  parts <- grep("^BreakPart[0-9]+$", names(df), value = TRUE)
  max_parts <- if (length(parts)) max(as.integer(sub("BreakPart", "", parts))) else 0L
  columns <- splits_metadata_columns(max_parts)
  for (col in setdiff(columns, names(df))) df[[col]] <- ""
  df[c(columns, setdiff(names(df), columns))]
}
