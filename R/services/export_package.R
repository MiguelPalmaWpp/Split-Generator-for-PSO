# Reject missing, duplicate, empty, or unexpected outputs before ZIP creation.
# Optional files may be absent, but any optional file that was written must
# still exist and be nonempty. The caller decides when composition is required.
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
