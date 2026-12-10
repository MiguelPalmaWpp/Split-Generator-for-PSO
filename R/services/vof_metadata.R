# Validate VOF rows once at intake, retaining legacy columns and semantics.
prepare_vof_metadata <- function(vof, cross_cols = NULL) {
  required <- c("MainModelVariableName", "AnalyticalVariableName", "MinPeriod", "MaxPeriod")
  missing <- setdiff(required, names(vof))
  if (length(missing)) stop("VOF missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  modern <- any(c("VofVariableName", "VofComplement") %in% names(vof)) ||
    any(grepl("Filter$", names(vof)))
  has_cross_section <- any(c("Geography", "Geographies") %in% names(vof)) ||
    any(vapply(sub("Filter$", "", grep("Filter$", names(vof), value = TRUE)),
               function(dim) dim %in% names(vof), logical(1)))
  if ((!modern && !any(c("Geography", "Geographies") %in% names(vof))) ||
      (modern && !has_cross_section))
    stop("VOF missing a cross-sectional dimension.", call. = FALSE)
  media <- if ("Type" %in% names(vof)) {
    !is.na(vof$Type) & toupper(trimws(as.character(vof$Type))) == "MEDIA"
  } else rep(TRUE, nrow(vof))
  excluded <- sum(!media)
  vof <- vof[media, , drop = FALSE]
  if (!nrow(vof)) stop("VOF has no Media rows.", call. = FALSE)

  filter_cols <- grep("Filter$", names(vof), value = TRUE)
  orphan_filters <- filter_cols[!sub("Filter$", "", filter_cols) %in% names(vof)]
  if (length(orphan_filters))
    stop("VOF filter columns have no matching dimension: ",
         paste(orphan_filters, collapse = ", "), call. = FALSE)
  dims <- unique(c(cross_cols %||% character(0), sub("Filter$", "", filter_cols)))
  dims <- dims[dims %in% names(vof) & paste0(dims, "Filter") %in% names(vof)]
  if (modern) {
    for (i in seq_len(nrow(vof))) {
      identity <- unlist(vof[i, required[1:2]], use.names = FALSE)
      if (any(is.na(identity) | !nzchar(trimws(as.character(identity)))))
        stop(sprintf("VOF row %d: Media requires MainModelVariableName and AnalyticalVariableName.",
                     which(media)[i] + 1L), call. = FALSE)
      for (dim in dims) {
        values <- trimws(as.character(vof[[dim]][i] %||% ""))
        rule <- trimws(as.character(vof[[paste0(dim, "Filter")]][i] %||% ""))
        if (is.na(values)) values <- ""
        if (is.na(rule)) rule <- ""
        if (!nzchar(values) && !nzchar(rule)) next
        spec <- parse_vof_filter_spec(values, rule)
        if (is.null(spec))
          stop(sprintf("VOF row %d, %s: invalid filter '%s' for value '%s'.",
                       which(media)[i] + 1L, dim, rule, values), call. = FALSE)
      }
    }
  }
  list(data = vof, modern = modern, excluded_types = excluded, filter_dims = dims)
}

# Split a VOF list without changing the spelling inside quoted values.
vof_filter_values <- function(value) {
  values <- strsplit(as.character(value), ",", fixed = TRUE)[[1]]
  values <- trimws(values)
  values <- sub("^'", "", values)
  values <- sub("'$", "", values)
  values[nzchar(values)]
}

# Semicolon-separated value groups correspond positionally to filter operators.
parse_vof_filter_spec <- function(values, rule) {
  parts <- strsplit(rule, "|", fixed = TRUE)[[1]]
  if (length(parts) != 2L || !parts[1] %in% c("Include", "Exclude")) return(NULL)
  operators <- trimws(strsplit(parts[2], ";", fixed = TRUE)[[1]])
  value_groups <- strsplit(values, ";", fixed = TRUE)[[1]]
  allowed <- c("Exact", "StartsWith", "EndsWith", "Contains")
  if (length(operators) != length(value_groups) ||
      !length(operators) || any(!operators %in% allowed)) return(NULL)
  groups <- lapply(value_groups, vof_filter_values)
  if (any(!lengths(groups))) return(NULL)
  list(action = parts[1], operator = parts[2],
       values = unlist(groups, use.names = FALSE),
       groups = Map(function(operator, values) list(operator = operator, values = values),
                    operators, groups))
}

# Keep row lineage: two Analytical components may have different filters.
build_vof_component_rules <- function(vof_rows, analytical_names, schema_metadata = NULL) {
  dims <- sub("Filter$", "", grep("Filter$", names(vof_rows), value = TRUE))
  dims <- dims[dims %in% names(vof_rows)]
  if (!length(dims)) return(list())
  lookup <- schema_metadata$name_lookup %||% NULL
  out <- list()
  for (i in seq_len(nrow(vof_rows))) {
    analytical <- as.character(vof_rows$AnalyticalVariableName[i])
    if (!analytical %in% analytical_names) next
    row_rules <- list()
    for (dim in dims) {
      filter <- as.character(vof_rows[[paste0(dim, "Filter")]][i])
      if (is.na(filter) || !nzchar(filter)) next
      row_rules[[dim]] <- parse_vof_filter_spec(
        as.character(vof_rows[[dim]][i]), filter)
      if (is.null(row_rules[[dim]]))
        stop("Invalid VOF component filter: ", dim, " = ", filter, call. = FALSE)
    }
    source <- sub("_Total(_Total)*$", "", analytical)
    long <- list()
    if (!is.null(lookup) && "OriginalName" %in% names(lookup)) {
      matched <- lookup[lookup$OriginalName == analytical, , drop = FALSE]
      if (nrow(matched)) {
        if ("VariableName" %in% names(matched)) source <- as.character(matched$VariableName[1])
        long_dims <- schema_metadata$useful_long %||% character(0)
        long <- as.list(matched[1, intersect(long_dims, names(matched)), drop = FALSE])
        long <- Filter(function(value) {
          !is.na(value) && nzchar(trimws(as.character(value))) &&
            tolower(trimws(as.character(value))) != "total"
        }, long)
      }
    }
    out[[length(out) + 1L]] <- list(analytical = analytical, source = source,
                                    longitudinal = long, filters = row_rules)
  }
  out
}

# The RAE fallback has no VOF row; inherit its modeled source's scope.
extend_vof_fallback_rules <- function(rules, source_pairs) {
  if (!length(rules) || is.null(source_pairs) || !nrow(source_pairs) ||
      !all(c("ModeledSourceVariableName", "ForIndicesSourceVariableName") %in%
           names(source_pairs))) return(rules)
  for (i in seq_len(nrow(source_pairs))) {
    modeled <- source_pairs$ModeledSourceVariableName[i]
    targets <- trimws(strsplit(as.character(
      source_pairs$ForIndicesSourceVariableName[i]), "|", fixed = TRUE)[[1]])
    targets <- targets[nzchar(targets)]
    for (rule in rules) {
      if (!identical(tolower(rule$source), tolower(modeled))) next
      for (target in targets) {
        clone <- rule
        clone$source <- target
        clone$analytical <- ""
        rules[[length(rules) + 1L]] <- clone
      }
    }
  }
  rules
}

# Evaluate one dimension with OR within value groups and AND between groups.
vof_filter_matches <- function(actual, spec) {
  groups <- spec$groups %||% list(list(operator = spec$operator,
                                      values = spec$values))
  matches <- rep(TRUE, length(actual))
  for (group in groups) {
    group_matches <- rep(FALSE, length(actual))
    for (value in group$values) {
      one <- switch(group$operator,
        Exact = actual == value,
        StartsWith = startsWith(actual, value),
        EndsWith = endsWith(actual, value),
        Contains = grepl(value, actual, fixed = TRUE))
      group_matches <- group_matches | (one %in% TRUE)
    }
    matches <- matches & group_matches
  }
  if (identical(spec$action, "Include")) matches else !matches
}

# Match each RAE row against the union of its component predicates once.
apply_vof_component_rules <- function(data, rules) {
  if (!length(rules) || !nrow(data)) return(data)
  keep <- rep(FALSE, nrow(data))
  for (rule in rules) {
    hit <- tolower(trimws(as.character(data$VariableName))) ==
      tolower(trimws(rule$source))
    for (dim in names(rule$longitudinal)) {
      if (!dim %in% names(data)) stop("Missing RAE dimension: ", dim, call. = FALSE)
      hit <- hit & as.character(data[[dim]]) == as.character(rule$longitudinal[[dim]])
    }
    for (dim in names(rule$filters)) {
      if (!dim %in% names(data)) stop("Missing RAE dimension: ", dim, call. = FALSE)
      hit <- hit & vof_filter_matches(as.character(data[[dim]]), rule$filters[[dim]])
    }
    keep <- keep | (hit %in% TRUE)
  }
  data[keep, , drop = FALSE]
}
