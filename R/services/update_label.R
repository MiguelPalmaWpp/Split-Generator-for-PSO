# Change the Update Label of a project in progress. The label only appears at
# the end of split names ("_Last52w", "_Before Last52w", plus "|" labels), so
# names are replaced there and nowhere else: a campaign called "Promo Last52w"
# keeps its name. Values are never recalculated.

# "_" and "|" separate the parts of a split name.
update_label_problem <- function(label) {
  label <- trimws(as.character(label %||% ""))
  if (!nzchar(label)) return("The Update Label cannot be blank.")
  if (grepl("[_|]", label)) {
    return("The Update Label cannot contain \"_\" or \"|\": they separate the parts of a split name.")
  }
  ""
}

# `keywords`: metric words that may follow the label in paired names of sums
# whose name does not mention the metric (for example "..._Last52w_Spend").
relabel_split_names <- function(x, old, new, keywords = character(0)) {
  if (!length(x) || !nzchar(old)) return(x)
  quoted <- function(value) paste0("\\Q", value, "\\E")
  keywords <- unique(keywords[!is.na(keywords) & nzchar(keywords)])
  metric <- if (length(keywords)) {
    paste0("(?:_(?:", paste(quoted(keywords), collapse = "|"), "))?")
  } else ""
  pattern <- paste0("_(Before )?", quoted(old), "(", metric, "(?:\\|[^_]*)?)$")
  hit <- !is.na(x) & grepl(pattern, x, perl = TRUE)
  ending <- regmatches(x[hit], regexpr(pattern, x[hit], perl = TRUE))
  start <- substring(x[hit], 1L, nchar(x[hit]) - nchar(ending))
  before <- startsWith(ending, "_Before ")
  rest <- substring(ending, nchar(old) + ifelse(before, 9L, 2L))
  x[hit] <- paste0(start, ifelse(before, "_Before ", "_"), new, rest)
  x
}

cfg_metric_keywords <- function(cfg) {
  c(cfg$activity_keyword %||% "Impressions", cfg$spend_keyword %||% "Spend")
}

# Lists describing SAP groups (saved groups, logs) only hold split names.
relabel_sap_entries <- function(entries, old, new, keywords = character(0)) {
  lapply(entries, function(entry) {
    if (is.character(entry)) return(relabel_split_names(entry, old, new, keywords))
    if (is.list(entry) && !is.data.frame(entry)) {
      return(relabel_sap_entries(entry, old, new, keywords))
    }
    entry
  })
}

# Rename one processed result: wide columns, split tables, and manifest keys.
relabel_result <- function(res, old, new, keywords = character(0)) {
  if (!is.list(res)) return(res)
  rename <- function(x) relabel_split_names(x, old, new, keywords)
  for (field in names(res)) {
    value <- res[[field]]
    if (is.data.frame(value)) {
      if (identical(field, "rag")) names(value) <- rename(names(value))
      for (column in intersect(c("VariableSplit", "PairedVariableSplit"), names(value))) {
        value[[column]] <- rename(as.character(value[[column]]))
      }
      # In sums these internal keys repeat the split name.
      if ("PairKey" %in% names(value)) {
        sums <- startsWith(as.character(value$PairKey), "merge||")
        sums[is.na(sums)] <- FALSE
        for (column in intersect(c("SplitKey", "SplitName"), names(value))) {
          value[[column]][sums] <- rename(value[[column]][sums])
        }
        # Keys are lower case, so "_before " is restored only to match it.
        keys <- sub("_before (?=[^_]*$)", "_Before ", value$PairKey[sums], perl = TRUE)
        value$PairKey[sums] <- tolower(relabel_split_names(
          keys, tolower(old), new, tolower(keywords)
        ))
      }
      res[[field]] <- value
    } else if (identical(field, "config_merge_report")) {
      res[[field]] <- relabel_sap_entries(value, old, new, keywords)
    }
  }
  for (name in intersect(c("merge_status", "sap_state"), names(attributes(res)))) {
    attr(res, name) <- relabel_sap_entries(attr(res, name), old, new, keywords)
  }
  res
}

# Describe a label change before applying it.
plan_update_label_change <- function(channels, results, old, new) {
  out <- list(old = old, new = new, problem = update_label_problem(new),
              n_sap = 0L, n_channels = length(channels), n_results = length(results),
              unlabeled = character(0), example = NULL)
  if (!nzchar(out$problem) && !nzchar(old)) {
    out$problem <- "The current Update Label is blank, so it cannot be located in the split names."
  }
  if (nzchar(out$problem)) return(out)
  for (nm in names(channels)) {
    merges <- channels[[nm]]$saved_merges %||% list()
    if (!length(merges)) next
    keywords <- cfg_metric_keywords(channels[[nm]])
    sap <- vapply(merges, function(m) as.character(m$new_name %||% ""), character(1))
    renamed <- relabel_split_names(sap, old, new, keywords)
    out$n_sap <- out$n_sap + length(sap)
    out$unlabeled <- c(out$unlabeled, sap[sap == renamed])
    if (is.null(out$example) && any(sap != renamed)) {
      i <- which(sap != renamed)[[1]]
      out$example <- c(sap[[i]], renamed[[i]])
    }
    if (anyDuplicated(renamed) > anyDuplicated(sap)) {
      out$problem <- paste0("Two SAP names of ", nm, " would become equal: ",
                            renamed[duplicated(renamed)][[1]])
    }
  }
  for (nm in names(results)) {
    columns <- names(results[[nm]]$rag)
    renamed <- relabel_split_names(columns, old, new, cfg_metric_keywords(channels[[nm]]))
    if (anyDuplicated(renamed)) {
      out$problem <- paste0("Two splits of ", nm, " would have the same name: ",
                            renamed[duplicated(renamed)][[1]])
    }
    if (is.null(out$example) && any(columns != renamed)) {
      i <- which(columns != renamed)[[1]]
      out$example <- c(columns[[i]], renamed[[i]])
    }
  }
  out$unlabeled <- unique(out$unlabeled)
  out
}

# Labels a Splits Metadata file was created with. Older files have no
# UpdateLabel column; it is inferred from "_Before <label>" in SAP names.
metadata_update_labels <- function(config_rows, merge_rows) {
  labels <- character(0)
  if ("UpdateLabel" %in% names(config_rows)) {
    labels <- as.character(config_rows$UpdateLabel)
  } else if (nrow(merge_rows) > 0) {
    text <- paste(c(merge_rows$Name %||% "", merge_rows$Splits %||% ""), collapse = " ")
    labels <- regmatches(text, gregexpr("_Before\\s+[^_|]+", text, ignore.case = TRUE,
                                        perl = TRUE))[[1]]
    labels <- sub("^_Before\\s+", "", labels, ignore.case = TRUE)
  }
  labels <- unique(trimws(labels))
  labels[!is.na(labels) & nzchar(labels)]
}
