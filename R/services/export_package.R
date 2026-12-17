# Reject missing, duplicate, empty, or unexpected outputs before ZIP creation.
# Optional files may be absent, but any optional file that was written must
# still exist and be nonempty. The caller decides when composition is required.
align_export_session_state <- function(channels, results, clean_results) {
  valid_names <- function(x) {
    !is.null(names(x)) && length(names(x)) == length(x) &&
      !anyNA(names(x)) && all(nzchar(names(x))) && !anyDuplicated(names(x))
  }
  if (!is.list(channels) || !length(channels) || !valid_names(channels)) {
    return(list(ready = FALSE, reason = "Active channel configurations are updating."))
  }
  if (!is.list(results) || (length(results) && !valid_names(results))) {
    return(list(ready = FALSE, reason = "Processed results are updating."))
  }
  if (!is.list(clean_results) || (length(clean_results) && !valid_names(clean_results))) {
    return(list(ready = FALSE, reason = "Clean processing results are updating."))
  }

  active_names <- names(channels)
  stale_results <- setdiff(names(results), active_names)
  stale_clean <- setdiff(names(clean_results), active_names)
  if (length(stale_results)) {
    message("[pso.export] Ignoring results for inactive channels: ",
            paste(stale_results, collapse = ", "))
  }
  if (length(stale_clean)) {
    message("[pso.export] Ignoring clean results for inactive channels: ",
            paste(stale_clean, collapse = ", "))
  }
  list(
    ready = TRUE,
    results = results[intersect(active_names, names(results))],
    clean_results = clean_results[intersect(active_names, names(clean_results))]
  )
}

validate_export_package <- function(written, required_files, directory,
                                    optional_files = character(0)) {
  root <- normalizePath(directory, winslash = "/", mustWork = TRUE)
  written_paths <- normalizePath(written, winslash = "/", mustWork = FALSE)
  outside <- !startsWith(written_paths, paste0(root, "/"))
  relative <- substring(written_paths, nchar(root) + 2L)
  expected <- unname(as.character(required_files))
  allowed <- c(expected, unname(as.character(optional_files)))
  missing <- setdiff(expected, relative)
  unexpected <- setdiff(relative, allowed)
  duplicate <- unique(relative[duplicated(relative)])
  checked <- unique(c(expected, relative))
  unavailable <- checked[!file.exists(file.path(directory, checked))]
  empty <- relative[file.exists(written) & file.info(written)$size <= 0]
  list(
    ok = !any(outside) && !length(missing) && !length(unexpected) && !length(duplicate) &&
      !length(unavailable) && !length(empty) &&
      length(written) >= length(expected) && length(written) <= length(allowed),
    missing = missing,
    outside = written_paths[outside],
    unexpected = unexpected,
    duplicate = duplicate,
    unavailable = unavailable,
    empty = empty
  )
}
