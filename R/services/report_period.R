# Reporting period: the preset chosen in Setup, its dates, and how both are
# stored in Splits Metadata so an import can restore them.
REPORT_PERIOD_PRESETS <- c(last52 = "Last 52w", last13 = "Last 13w",
                           all = "All Period", custom = "Custom")

# Presets follow the loaded data; only a custom period has fixed dates.
report_period_dates <- function(preset, periods, start = NULL, end = NULL) {
  if (identical(preset, "custom")) {
    start <- as.Date(start %||% NA)
    end <- as.Date(end %||% NA)
    if (length(start) != 1L || length(end) != 1L || is.na(start) || is.na(end)) return(NULL)
    return(list(start = start, end = end))
  }
  periods <- sort(unique(periods))
  n <- length(periods)
  if (!n) return(NULL)
  weeks <- switch(preset, last52 = 52L, last13 = 13L, n)
  list(start = periods[[max(1L, n - weeks + 1L)]], end = periods[[n]])
}

report_period_text <- function(preset, dates = NULL) {
  label <- unname(REPORT_PERIOD_PRESETS[preset])
  if (is.null(dates)) return(label)
  paste0(label, " (", format(dates$start), " to ", format(dates$end), ")")
}

# Period stored in a metadata file. Older files have no period columns, so it is
# deduced from the default labels. NULL means the file does not tell.
metadata_report_period <- function(config_rows, labels = character(0)) {
  column <- function(name) {
    values <- if (name %in% names(config_rows)) trimws(as.character(config_rows[[name]]))
    unique(values[!is.na(values) & nzchar(values)])
  }
  preset <- column("ReportPeriod")
  if (length(preset) == 1L && preset %in% names(REPORT_PERIOD_PRESETS)) {
    if (!identical(preset, "custom")) return(list(preset = preset))
    as_date <- function(x) {
      if (length(x) == 1L && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) as.Date(x) else as.Date(NA)
    }
    start <- as_date(column("ReportStart"))
    end <- as_date(column("ReportEnd"))
    if (is.na(start) || is.na(end) || end < start) return(NULL)
    return(list(preset = preset, start = start, end = end))
  }
  if (length(preset) || length(labels) != 1L) return(NULL)
  switch(tolower(gsub("[^[:alnum:]]", "", labels)),
         last52w = list(preset = "last52"), last13w = list(preset = "last13"), NULL)
}

# A custom period that has no week in the loaded data cannot be applied.
report_period_in_data <- function(period, periods) {
  if (!identical(period$preset, "custom") || !length(periods)) return(TRUE)
  any(periods >= period$start & periods <= period$end)
}
