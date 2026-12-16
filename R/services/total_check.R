# Total Check reconciles the Analytical model total, effective RAE and processed splits.
# Comparisons use exact Period and cross-sectional keys, plus usable longitudinal
# keys; only modeled-role splits contribute to SplitTotal.

total_check_values_match <- function(left, right, absolute_tolerance = 0.01,
                                     relative_tolerance = 1e-10) {
  left <- suppressWarnings(as.numeric(left))
  right <- suppressWarnings(as.numeric(right))
  scale <- pmax(abs(left), abs(right), 1, na.rm = TRUE)
  abs(left - right) <= pmax(absolute_tolerance, relative_tolerance * scale)
}

# Deduplicate repeated identical Analytical values per key; sum conflicting
# values and report how many keys require duplicate review.
collapse_total_check_source <- function(df, key_cols, value_col, output_col,
                                        tolerance = 0.01) {
  key_cols <- intersect(key_cols, names(df))
  if (is.null(df) || !nrow(df) || !value_col %in% names(df)) {
    # Preserve typed keys when an exact-domain filter leaves no matching rows.
    # The later full join must still report the missing Analytical keys.
    empty <- if (is.null(df)) tibble::tibble() else
      tibble::as_tibble(df[0, key_cols, drop = FALSE])
    empty[[output_col]] <- numeric(0)
    return(list(data = empty, duplicate_keys = 0L,
                conflicting_keys = 0L))
  }
  if (!length(key_cols)) {
    return(list(data = tibble::tibble(), duplicate_keys = 0L,
                conflicting_keys = 0L))
  }
  grouped <- df %>%
    dplyr::select(dplyr::all_of(c(key_cols, value_col))) %>%
    dplyr::rename(.__value = dplyr::all_of(value_col)) %>%
    dplyr::mutate(.__value = suppressWarnings(as.numeric(.__value))) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(key_cols))) %>%
    dplyr::summarise(
      .__rows = dplyr::n(),
      .__distinct = dplyr::n_distinct(.__value[!is.na(.__value)]),
      .__total = {
        values <- .__value[!is.na(.__value)]
        if (!length(values)) {
          0
        } else if ((max(values) - min(values)) <= tolerance) {
          values[[1]]
        } else {
          sum(values, na.rm = TRUE)
        }
      },
      .groups = "drop"
    )
  duplicate_keys <- sum(grouped$.__rows > 1L)
  conflicting_keys <- sum(grouped$.__rows > 1L & grouped$.__distinct > 1L)
  data <- grouped %>%
    dplyr::select(-.__rows, -.__distinct) %>%
    dplyr::rename(!!output_col := .__total)
  list(
    data = data,
    duplicate_keys = duplicate_keys,
    conflicting_keys = conflicting_keys
  )
}

# Keep only RAE keys present in Analytical without fuzzy geography/date joins.
# Return excluded keys separately so the audit can explain discarded rows.
filter_to_analytical_key_domain <- function(data, analytical_keys, key_cols) {
  if (is.null(data) || !is.data.frame(data) || !nrow(data) ||
      is.null(analytical_keys) || !is.data.frame(analytical_keys) ||
      !nrow(analytical_keys) || !length(key_cols)) {
    return(list(data = data, excluded_rows = 0L, excluded_keys = data.frame()))
  }

  missing_cols <- setdiff(key_cols, intersect(names(data), names(analytical_keys)))
  if (length(missing_cols)) {
    stop(
      "Cannot apply the Analytical key domain because these columns are missing: ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  normalize_key <- function(x) {
    if (inherits(x, "Date")) return(format(x, "%Y-%m-%d"))
    value <- trimws(as.character(x))
    value[is.na(x)] <- NA_character_
    tolower(value)
  }

  normalized_names <- paste0(".__analytical_key_", seq_along(key_cols))
  source <- as.data.frame(data)
  domain <- unique(as.data.frame(analytical_keys[, key_cols, drop = FALSE]))
  for (i in seq_along(key_cols)) {
    source[[normalized_names[[i]]]] <- normalize_key(source[[key_cols[[i]]]])
    domain[[normalized_names[[i]]]] <- normalize_key(domain[[key_cols[[i]]]])
  }

  valid_domain <- unique(domain[, normalized_names, drop = FALSE]) %>%
    dplyr::mutate(.__in_analytical_domain = TRUE)
  tagged <- source %>%
    dplyr::left_join(valid_domain, by = normalized_names) %>%
    dplyr::mutate(
      .__in_analytical_domain = tidyr::replace_na(.__in_analytical_domain, FALSE)
    )
  excluded <- tagged[!tagged$.__in_analytical_domain, , drop = FALSE]
  kept <- tagged[tagged$.__in_analytical_domain, , drop = FALSE]

  list(
    data = kept %>%
      dplyr::select(-dplyr::all_of(c(normalized_names, ".__in_analytical_domain"))),
    excluded_rows = nrow(excluded),
    excluded_data = excluded %>%
      dplyr::select(-dplyr::all_of(c(normalized_names, ".__in_analytical_domain"))),
    excluded_keys = excluded %>%
      dplyr::select(dplyr::all_of(key_cols)) %>%
      dplyr::distinct()
  )
}

# Scope Analytical keys to the channel's cross-sectional VOF rules. Values are
# already modeled and must not be transformed or filtered by RAE variable names.
filter_analytical_vof_keys <- function(data, cfg, cross_cols) {
  rules <- cfg$vof_component_rules %||% list()
  modeled_names <- cfg$modeled_analytical_variables %||% character(0)
  rules <- Filter(function(rule) rule$analytical %in% modeled_names, rules)
  if (!length(rules) || !nrow(data)) return(data)
  keep <- rep(FALSE, nrow(data))
  for (rule in rules) {
    hit <- rep(TRUE, nrow(data))
    for (dim in intersect(names(rule$filters), cross_cols)) {
      if (!dim %in% names(data))
        stop("Analytical is missing VOF cross-sectional dimension: ", dim,
             call. = FALSE)
      hit <- hit & vof_filter_matches(as.character(data[[dim]]), rule$filters[[dim]])
    }
    keep <- keep | (hit %in% TRUE)
  }
  data[keep, , drop = FALSE]
}

# Compare exact Analytical keys with filtered RAE and the final modeled splits.
# Prefer cfg$model_variable; a single exact configured candidate is accepted
# when that column is absent. Analytical defines dates and valid key values.
build_canonical_total_check <- function(analytical, all_rags, result = NULL, cfg,
                                        cross_cols,
                                        schema_metadata = NULL,
                                        tolerance = 0.01,
                                        source_only = FALSE) {
  empty_result <- function(status, message, diagnostics = list(),
                           stage_counts = data.frame(),
                           applied_filters = character(0),
                           warnings = character(0)) {
    list(
      status = status,
      summary = list(
        status = status,
        message = message,
        model_variable = cfg$model_variable %||% "",
        modeled_metric = normalize_model_metric(
          cfg$modeled_role %||% cfg$model_metric %||% "activity"
        ),
        min_period = as.Date(NA),
        max_period = as.Date(NA),
        keys = 0L,
        mismatches = 0L,
        comparison_level = ""
      ),
      detail = tibble::tibble(),
      diagnostics = diagnostics,
      stage_counts = stage_counts,
      applied_filters = applied_filters,
      warnings = warnings
    )
  }

  if (is.null(analytical) || !is.data.frame(analytical) ||
      !"Period" %in% names(analytical)) {
    return(empty_result("error", "Analytical is unavailable or is missing Period."))
  }
  model_contract_candidates <- unique(trimws(as.character(c(
    cfg$model_variable %||% character(0),
    cfg$modeled_analytical_variables %||% character(0),
    cfg$analytical_varkeys %||% character(0)
  ))))
  model_contract_candidates <- model_contract_candidates[
    !is.na(model_contract_candidates) & nzchar(model_contract_candidates)
  ]
  exact_model_candidates <- model_contract_candidates[
    model_contract_candidates %in% names(analytical)
  ]
  configured_model <- cfg$model_variable %||% ""
  if (source_only && !configured_model %in% names(analytical)) {
    return(empty_result(
      "error", "The exact modeled variable is missing from Analytical."
    ))
  }
  model_variable <- if (configured_model %in% names(analytical)) {
    configured_model
  } else if (length(exact_model_candidates) == 1L) {
    exact_model_candidates[[1]]
  } else {
    ""
  }
  if (!nzchar(model_variable)) {
    candidate_text <- if (length(exact_model_candidates)) {
      paste(exact_model_candidates, collapse = ", ")
    } else {
      "none"
    }
    return(empty_result(
      "error",
      paste0(
        "The channel does not resolve to one exact Analytical variable. ",
        "Explicit candidates found: ", candidate_text, "."
      ),
      diagnostics = list(model_variable_candidates = exact_model_candidates)
    ))
  }
  cfg$model_variable <- model_variable
  if (!source_only && (is.null(result) || is.null(result$rag))) {
    return(empty_result("error", "The channel has no processed split result."))
  }

  analytical_df <- as.data.frame(analytical)
  analytical_df$Period <- if (inherits(analytical_df$Period, "Date")) {
    analytical_df$Period
  } else {
    parse_period_robust(analytical_df$Period)
  }
  analytical_df$.__model_value <- suppressWarnings(as.numeric(
    as.character(analytical_df[[model_variable]])
  ))
  observed <- !is.na(analytical_df$Period) & !is.na(analytical_df$.__model_value)
  if (!any(observed)) {
    return(empty_result(
      "error",
      "The Analytical modeled variable has no dated numeric observations."
    ))
  }

  observed_periods <- analytical_df$Period[observed]
  min_p <- min(observed_periods)
  max_p <- max(observed_periods)
  cfg_min <- tryCatch(as.Date(cfg$min_period), error = function(e) as.Date(NA))
  cfg_max <- tryCatch(as.Date(cfg$max_period), error = function(e) as.Date(NA))
  if (length(cfg_min) && !is.na(cfg_min)) min_p <- max(min_p, cfg_min)
  if (length(cfg_max) && !is.na(cfg_max)) max_p <- min(max_p, cfg_max)
  if (is.na(min_p) || is.na(max_p) || min_p > max_p) {
    return(empty_result(
      "error",
      "The Analytical observations do not overlap the channel effective date range."
    ))
  }

  analytical_scoped <- analytical_df[
    observed & analytical_df$Period >= min_p & analytical_df$Period <= max_p,
    , drop = FALSE
  ]
  analytical_scoped <- tryCatch(
    filter_analytical_vof_keys(analytical_scoped, cfg, cross_cols),
    error = identity
  )
  if (inherits(analytical_scoped, "error")) {
    return(empty_result("error", conditionMessage(analytical_scoped)))
  }
  if (!nrow(analytical_scoped)) {
    return(empty_result("error", "No Analytical keys match the channel VOF cross-sectional scope."))
  }
  exact_periods <- sort(unique(analytical_scoped$Period))
  available_cross_cols <- intersect(cross_cols, names(analytical_scoped))
  if (length(setdiff(cross_cols, names(analytical_scoped)))) {
    missing_cross <- setdiff(cross_cols, names(analytical_scoped))
    return(empty_result(
      "error",
      paste0("Analytical is missing Total Check key columns: ",
             paste(missing_cross, collapse = ", "), ".")
    ))
  }
  # Cross-sectional dimensions are always part of the reconciliation key.
  # Repeated Analytical totals do not make distinct entities interchangeable.
  replicated_cross_cols <- character(0)
  comparison_cross_cols <- available_cross_cols
  if (source_only) {
    candidates <- intersect(
      schema_metadata$useful_long %||% character(0),
      intersect(names(analytical_scoped), names(all_rags))
    )
    usable <- vapply(candidates, function(dim) {
      values <- trimws(as.character(analytical_scoped[[dim]]))
      if (any(is.na(values) | !nzchar(values) |
              tolower(values) %in% c("total", "all", "none", "n/a"))) {
        return(FALSE)
      }
      grouped <- analytical_scoped %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(c(available_cross_cols, "Period")))) %>%
        dplyr::summarise(.__distinct = dplyr::n_distinct(.data[[dim]]), .groups = "drop")
      any(grouped$.__distinct > 1L)
    }, logical(1))
    comparison_cross_cols <- c(comparison_cross_cols, candidates[usable])
  }
  key_cols <- unique(c(comparison_cross_cols, "Period"))

  model_result <- collapse_total_check_source(
    analytical_scoped, key_cols, ".__model_value", "ModelTotal", tolerance
  )
  model_side <- model_result$data %>% dplyr::mutate(.__model_present = TRUE)
  analytical_key_domain <- model_side[, key_cols, drop = FALSE]

  effective_rae <- filter_effective_channel_rae(
    all_rags = all_rags,
    cfg = cfg,
    min_period = min_p,
    max_period = max_p,
    exact_periods = exact_periods,
    schema_metadata = schema_metadata,
    segment_overrides = cfg$segment_overrides %||% list(),
    role = "modeled"
  )
  rae_warnings <- effective_rae$warnings %||% character(0)
  if (nzchar(effective_rae$failure_stage %||% "")) {
    return(empty_result(
      "error",
      effective_rae$reason %||% "Effective RAE could not be validated.",
      diagnostics = list(
        rae_failure_stage = effective_rae$failure_stage,
        rae_failure_reason = effective_rae$reason %||% ""
      ),
      stage_counts = effective_rae$stage_counts,
      applied_filters = effective_rae$applied_filters,
      warnings = rae_warnings
    ))
  }
  if (model_result$conflicting_keys > 0L) {
    rae_warnings <- c(
      rae_warnings,
      paste(model_result$conflicting_keys,
            "Analytical keys contained different replicated values and were summed.")
    )
  }

  rae_side <- model_side[0, key_cols, drop = FALSE] %>%
    dplyr::mutate(
      RAEEffectiveTotal = numeric(0),
      .__rae_present = logical(0)
    )
  extra_rae_side <- rae_side
  if (!nzchar(effective_rae$failure_stage %||% "")) {
    rae_data <- effective_rae$data
    missing_keys <- setdiff(key_cols, names(rae_data))
    if (length(missing_keys)) {
      return(empty_result(
        "error",
        paste0("RAE is missing Total Check key columns: ",
               paste(missing_keys, collapse = ", "), "."),
        diagnostics = list(failure_stage = "rae_keys"),
        stage_counts = effective_rae$stage_counts,
        applied_filters = effective_rae$applied_filters,
        warnings = rae_warnings
      ))
    }
    domain_result <- filter_to_analytical_key_domain(
      rae_data, analytical_key_domain, key_cols
    )
    if (source_only && is.data.frame(domain_result$excluded_data) &&
        nrow(domain_result$excluded_data)) {
      extra_data <- domain_result$excluded_data
      extra_data$VariableValue <- suppressWarnings(as.numeric(
        as.character(extra_data$VariableValue)
      ))
      extra_data$VariableValue[is.na(extra_data$VariableValue)] <- 0
      extra_rae_side <- data.table::as.data.table(extra_data)[
        , .(RAEEffectiveTotal = sum(VariableValue, na.rm = TRUE)),
        by = key_cols
      ] %>% as.data.frame() %>%
        dplyr::mutate(.__rae_present = TRUE)
    }
    rae_data <- domain_result$data
    effective_rae$stage_counts <- dplyr::bind_rows(
      effective_rae$stage_counts,
      data.frame(Stage = "analytical_keys", Rows = nrow(rae_data))
    )
    effective_rae$applied_filters <- unique(c(
      effective_rae$applied_filters,
      paste0("Exact Analytical key domain: ", paste(key_cols, collapse = " x "))
    ))
    if (domain_result$excluded_rows > 0L) {
      excluded_preview <- apply(
        utils::head(domain_result$excluded_keys, 5L), 1L,
        function(x) paste(x, collapse = " / ")
      )
      rae_warnings <- c(
        rae_warnings,
        paste0(
          format(domain_result$excluded_rows, big.mark = ","),
          " RAE rows outside the exact Analytical key domain were excluded. Extra keys: ",
          paste(excluded_preview, collapse = "; "), "."
        )
      )
    }
    rae_data$VariableValue <- suppressWarnings(as.numeric(as.character(rae_data$VariableValue)))
    rae_data$VariableValue[is.na(rae_data$VariableValue)] <- 0
    rae_source_keys <- key_cols
    rae_by_cross <- data.table::as.data.table(rae_data)[
      , .(.__rae_cross_total = sum(VariableValue, na.rm = TRUE)),
      by = rae_source_keys
    ] %>%
      as.data.frame()
    rae_side <- collapse_total_check_source(
      rae_by_cross,
      key_cols,
      ".__rae_cross_total",
      "RAEEffectiveTotal",
      tolerance
    )$data %>%
      dplyr::mutate(.__rae_present = TRUE)
  }

  if (source_only) {
    source_detail <- dplyr::full_join(
      model_side, dplyr::bind_rows(rae_side, extra_rae_side), by = key_cols
    ) %>%
      dplyr::mutate(
        .__model_present = tidyr::replace_na(.__model_present, FALSE),
        .__rae_present = tidyr::replace_na(.__rae_present, FALSE),
        ModelTotal = tidyr::replace_na(ModelTotal, 0),
        RAEEffectiveTotal = tidyr::replace_na(RAEEffectiveTotal, 0),
        Difference = ModelTotal - RAEEffectiveTotal,
        Status = dplyr::case_when(
          !.__model_present &
            !total_check_values_match(RAEEffectiveTotal, 0, tolerance) ~ "Extra RAE key",
          !total_check_values_match(ModelTotal, RAEEffectiveTotal, tolerance) ~
            "Source/Filter mismatch",
          TRUE ~ "OK"
        )
      ) %>%
      dplyr::arrange(dplyr::across(dplyr::all_of(key_cols)))
    conflicts <- model_result$conflicting_keys
    if (conflicts > 0L) {
      rae_warnings <- c(rae_warnings, paste(conflicts,
        "Analytical keys have conflicting repeated values."))
    }
    mismatch_count <- sum(source_detail$Status != "OK")
    status <- if (mismatch_count > 0L || conflicts > 0L) "mismatch" else "ok"
    return(list(
      status = status,
      summary = list(status = status, model_variable = model_variable,
                     modeled_metric = normalize_model_metric(
                       cfg$modeled_role %||% cfg$model_metric %||% "activity"),
                     min_period = min_p, max_period = max_p,
                     keys = nrow(source_detail), mismatches = mismatch_count,
                     comparison_level = paste(key_cols, collapse = " x ")),
      detail = source_detail %>% dplyr::select(
        dplyr::all_of(key_cols), ModelTotal, RAEEffectiveTotal, Difference, Status
      ),
      diagnostics = list(analytical_duplicate_keys = model_result$duplicate_keys,
                         analytical_conflicting_keys = conflicts,
                         extra_rae_keys = nrow(extra_rae_side),
                         extra_zero_keys = sum(!source_detail$.__model_present &
                                                 source_detail$Status == "OK")),
      stage_counts = effective_rae$stage_counts,
      applied_filters = effective_rae$applied_filters,
      warnings = unique(rae_warnings)
    ))
  }

  manifest <- result$split_manifest %||% tibble::tibble()
  modeled_splits <- if (nrow(manifest) &&
                        all(c("Role", "VariableSplit") %in% names(manifest))) {
    unique(as.character(manifest$VariableSplit[manifest$Role == "modeled"]))
  } else {
    character(0)
  }
  processed <- as.data.frame(result$rag)
  processed$Period <- if (inherits(processed$Period, "Date")) {
    processed$Period
  } else {
    parse_period_robust(processed$Period)
  }
  processed <- processed[processed$Period %in% exact_periods, , drop = FALSE]
  split_cols <- intersect(modeled_splits, names(processed))
  missing_split_cols <- setdiff(modeled_splits, names(processed))
  if (length(missing_split_cols)) {
    rae_warnings <- c(
      rae_warnings,
      paste0("Modeled split columns missing from the processed result: ",
             paste(missing_split_cols, collapse = ", "))
    )
  }
  processed_side <- model_side[0, key_cols, drop = FALSE] %>%
    dplyr::mutate(
      SplitTotal = numeric(0),
      .__split_present = logical(0)
    )
  if (nrow(processed) && length(split_cols) && all(key_cols %in% names(processed))) {
    processed$.__split_total <- rowSums(
      as.data.frame(lapply(processed[split_cols], function(x) {
        value <- suppressWarnings(as.numeric(as.character(x)))
        value[is.na(value)] <- 0
        value
      })),
      na.rm = TRUE
    )
    processed_domain <- filter_to_analytical_key_domain(
      processed, analytical_key_domain, key_cols
    )
    processed <- processed_domain$data
    processed_source_keys <- unique(c(
      intersect(available_cross_cols, names(processed)), "Period"
    ))
    processed_by_cross <- data.table::as.data.table(processed)[
      , .(.__processed_cross_total = sum(.__split_total, na.rm = TRUE)),
      by = processed_source_keys
    ] %>%
      as.data.frame()
    processed_side <- collapse_total_check_source(
      processed_by_cross,
      key_cols,
      ".__processed_cross_total",
      "SplitTotal",
      tolerance
    )$data %>%
      dplyr::mutate(.__split_present = TRUE)
  }

  joined <- model_side %>%
    dplyr::full_join(rae_side, by = key_cols) %>%
    dplyr::full_join(processed_side, by = key_cols) %>%
    dplyr::mutate(
      .__model_present = tidyr::replace_na(.__model_present, FALSE),
      .__rae_present = tidyr::replace_na(.__rae_present, FALSE),
      .__split_present = tidyr::replace_na(.__split_present, FALSE),
      ModelTotal = tidyr::replace_na(ModelTotal, 0),
      RAEEffectiveTotal = tidyr::replace_na(RAEEffectiveTotal, 0),
      SplitTotal = tidyr::replace_na(SplitTotal, 0),
      ModelVsRAEDiff = ModelTotal - RAEEffectiveTotal,
      RAEVsSplitDiff = RAEEffectiveTotal - SplitTotal,
      ModelVsSplitDiff = ModelTotal - SplitTotal,
      .__model_rae_ok = total_check_values_match(ModelTotal, RAEEffectiveTotal, tolerance),
      .__rae_split_ok = total_check_values_match(RAEEffectiveTotal, SplitTotal, tolerance),
      Status = dplyr::case_when(
        !.__model_present ~ "Missing key",
        (!.__rae_present | !.__split_present) &
          (abs(ModelTotal) > tolerance | abs(RAEEffectiveTotal) > tolerance |
             abs(SplitTotal) > tolerance) ~ "Missing key",
        !.__model_rae_ok ~ "Source/Filter mismatch",
        !.__rae_split_ok ~ "Processing mismatch",
        TRUE ~ "OK"
      )
    ) %>%
    dplyr::filter(
      .__model_present |
        abs(RAEEffectiveTotal) > tolerance |
        abs(SplitTotal) > tolerance
    ) %>%
    dplyr::arrange(dplyr::across(dplyr::all_of(key_cols)))

  detail <- joined %>%
    dplyr::select(
      dplyr::all_of(key_cols), ModelTotal, RAEEffectiveTotal, SplitTotal,
      ModelVsRAEDiff, RAEVsSplitDiff, ModelVsSplitDiff, Status
    )
  repeated_value_keys <- 0L
  if (nrow(rae_data) &&
      any(detail$Status == "Source/Filter mismatch") &&
      length(unique(rae_data$VariableName)) == 1L) {
    unique_value_totals <- data.table::as.data.table(rae_data)[
      , .(UniqueValueTotal = sum(unique(VariableValue), na.rm = TRUE)),
      by = key_cols
    ] %>% as.data.frame()
    source_differences <- detail %>%
      dplyr::filter(.data$Status == "Source/Filter mismatch") %>%
      dplyr::left_join(unique_value_totals, by = key_cols)
    repeated_value_keys <- sum(
      !is.na(source_differences$UniqueValueTotal) &
        total_check_values_match(source_differences$ModelTotal,
                                 source_differences$UniqueValueTotal, tolerance),
      na.rm = TRUE
    )
    if (repeated_value_keys > 0L) {
      rae_warnings <- c(
        rae_warnings,
        paste0(
          repeated_value_keys,
          " mismatched Analytical totals equal sums of unique RAE values, while distinct ",
          "source rows share the same value. Check whether Analytical dropped ",
          "repeated values during its construction; Total Check keeps every RAE row."
        )
      )
    }
  }
  key_mismatch_count <- sum(detail$Status != "OK", na.rm = TRUE)
  missing_split_count <- length(missing_split_cols)
  mismatch_count <- key_mismatch_count + missing_split_count
  overall_status <- if (mismatch_count == 0L) "ok" else "mismatch"
  message <- if (identical(overall_status, "ok")) {
    paste(format(nrow(detail), big.mark = ","), "keys match across Analytical, effective RAE and processed splits.")
  } else if (missing_split_count > 0L) {
    paste0(
      missing_split_count, " modeled split column(s) are missing from processed results; ",
      key_mismatch_count, " of ", format(nrow(detail), big.mark = ","),
      " comparison keys differ."
    )
  } else {
    paste(key_mismatch_count, "of", nrow(detail), "keys require review.")
  }

  list(
    status = overall_status,
    summary = list(
      status = overall_status,
      message = message,
      model_variable = model_variable,
      modeled_metric = normalize_model_metric(
        cfg$modeled_role %||% cfg$model_metric %||% "activity"
      ),
      min_period = min_p,
      max_period = max_p,
      keys = nrow(detail),
      mismatches = mismatch_count,
      key_mismatches = key_mismatch_count,
      missing_split_columns = missing_split_count,
      comparison_level = paste(key_cols, collapse = " × "),
      source_mismatches = sum(detail$Status == "Source/Filter mismatch"),
      processing_mismatches = sum(detail$Status == "Processing mismatch"),
      missing_keys = sum(detail$Status == "Missing key")
    ),
    detail = detail,
    diagnostics = list(
      exact_periods = exact_periods,
      modeled_splits = modeled_splits,
      missing_split_columns = missing_split_cols,
      analytical_duplicate_keys = model_result$duplicate_keys,
      analytical_conflicting_keys = model_result$conflicting_keys,
      repeated_value_source_keys = repeated_value_keys,
      comparison_cross_cols = comparison_cross_cols,
      replicated_cross_cols = replicated_cross_cols,
      rae_failure_stage = effective_rae$failure_stage %||% "",
      rae_failure_reason = effective_rae$reason %||% ""
    ),
    stage_counts = effective_rae$stage_counts,
    applied_filters = effective_rae$applied_filters,
    warnings = unique(rae_warnings)
  )
}

# Setup uses the same source reconciliation without requiring processed splits.
# The indexed subset avoids rescanning unrelated VariableName rows per channel.
build_source_totals_check <- function(analytical, all_rags, cfg, cross_cols,
                                      schema_metadata = NULL,
                                      indexed_rags = NULL,
                                      available_rae_variables = NULL,
                                      tolerance = 0.01) {
  source <- all_rags
  configured_model <- cfg$model_variable %||% ""
  if (is.data.frame(analytical) && length(configured_model) == 1L &&
      nzchar(configured_model) &&
      all(c("Period", configured_model) %in% names(analytical)) &&
      is.data.frame(all_rags) && "VariableName" %in% names(all_rags)) {
    available <- available_rae_variables %||%
      unique(trimws(as.character(all_rags$VariableName)))
    role_vars <- resolve_role_rae_variables(available, cfg)$modeled
    if (!length(role_vars)) {
      expected <- cfg$modeled_varname_include %||% character(0)
      if (!length(expected)) expected <- cfg$varname_include %||% character(0)
      expected <- unique(trimws(as.character(expected)))
      expected <- expected[!is.na(expected) & nzchar(expected)]
      message <- paste0(
        "No direct RAE VariableName match for the modeled source",
        if (length(expected)) paste0(": ", paste(expected, collapse = ", ")) else "",
        "."
      )
      return(list(
        status = "missing_source",
        summary = list(status = "missing_source", message = message,
                       model_variable = configured_model,
                       keys = 0L, mismatches = 0L),
        detail = tibble::tibble(),
        diagnostics = list(expected_rae_variables = expected),
        stage_counts = data.frame(), applied_filters = character(0),
        warnings = message
      ))
    }
    role_vars <- expand_analytical_keys_to_variable_names(available, role_vars)
    if (!is.null(indexed_rags)) {
      source <- subset_indexed_rae(indexed_rags, role_vars, "exact")
    }
  }
  build_canonical_total_check(
    analytical = analytical, all_rags = source, cfg = cfg,
    cross_cols = cross_cols, schema_metadata = schema_metadata,
    tolerance = tolerance, source_only = TRUE
  )
}
