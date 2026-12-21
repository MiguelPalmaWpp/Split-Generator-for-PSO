# What each tab still needs before its "Next" button is enabled. Pure functions:
# they return one message per missing item and an empty vector when complete.
# Tabs stay clickable; these rules only drive the buttons.

step_name_list <- function(x, limit = 3L) {
  shown <- paste(utils::head(x, limit), collapse = ", ")
  if (length(x) > limit) paste0(shown, " and ", length(x) - limit, " more") else shown
}

# Errors block Setup. Warnings (missing ROIs, schema notes) do not.
setup_step_missing <- function(files_ready, missing_files = character(0),
                               validation_status = "pending", media_ready = FALSE,
                               qa = NULL, qa_current = FALSE, period_ready = TRUE,
                               label_problem = "") {
  if (!isTRUE(files_ready)) {
    return(if (length(missing_files)) {
      paste0("Load the required files: ", paste(missing_files, collapse = ", "), ".")
    } else "Load the required files.")
  }
  out <- character(0)
  if (!isTRUE(media_ready)) {
    out <- c(out, "Wait for the Media Variable Index, or fix the file errors shown above.")
  } else if (is.null(qa) || !isTRUE(qa_current)) {
    out <- c(out, "Wait until the source totals are checked.")
  } else if (!identical(qa$status, "passed")) {
    n <- (qa$blocked %||% 0L) + (qa$errors %||% 0L)
    out <- c(out, if (n > 0L) {
      paste0("Resolve ", n, " channel(s) with differences in Source Totals QA.")
    } else "Resolve the problems shown in Source Totals QA.")
  }
  if (identical(validation_status, "red")) {
    out <- c(out, "Fix the rows marked in red in File Validation.")
  }
  if (!isTRUE(period_ready)) out <- c(out, "Choose valid start and end dates for the reporting period.")
  if (nzchar(label_problem)) out <- c(out, label_problem)
  out
}

channels_step_missing <- function(included, unsaved = character(0)) {
  if (!length(included)) {
    return("Add the channels that need splits in Import / Manage Channels.")
  }
  if (length(unsaved)) {
    return(paste0("Save the split order of ", length(unsaved), " channel(s): ",
                  step_name_list(unsaved), "."))
  }
  character(0)
}

# SAP is optional, so it is never listed here.
process_step_missing <- function(total, pending = character(0), stale = character(0),
                                 failed = character(0), running = FALSE) {
  if (!isTRUE(total > 0L)) return("Add channels in the Channels tab.")
  if (isTRUE(running)) return("Wait until the channels finish processing.")
  pending <- setdiff(pending, failed)
  stale <- setdiff(stale, failed)
  c(
    if (length(failed)) paste0("Fix and reprocess ", length(failed), " failed channel(s): ",
                               step_name_list(failed), "."),
    if (length(pending)) paste0("Process ", length(pending), " channel(s): ",
                                step_name_list(pending), "."),
    if (length(stale)) paste0("Reprocess ", length(stale), " channel(s) that changed: ",
                              step_name_list(stale), ".")
  )
}
