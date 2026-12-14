# Setup source QA shares the modeled Analytical/RAE contract with Total Check.
source("global.R")
on.exit(shutdown_pso_async(), add = TRUE)

dates <- as.Date(c("2024-01-01", "2024-01-08"))
analytical <- data.frame(
  Geography = c("Phoenix", "Phoenix Prescott", "Phoenix", "Phoenix Prescott"),
  Period = rep(dates, each = 2L),
  ModelTotal = c(10, 20, 0, 30), check.names = FALSE
)
rae <- data.frame(
  Geography = c("Phoenix", "Phoenix Prescott", "Phoenix", "Phoenix Prescott"),
  Period = rep(dates, each = 2L),
  VariableName = "Impressions", VariableValue = c(10, 20, 0, 30)
)
cfg <- list(
  model_variable = "ModelTotal", modeled_analytical_variables = "ModelTotal",
  modeled_role = "activity", modeled_varname_include = "Impressions",
  varname_include = "Impressions", varname_match_mode = "exact",
  min_period = min(dates), max_period = max(dates),
  segment_overrides = list()
)
check <- function(a = analytical, r = rae, c = cfg, schema = NULL) {
  build_source_totals_check(a, r, c, "Geography", schema,
                            indexed_rags = build_indexed_rae(r))
}

passed <- check()
stopifnot(identical(passed$status, "ok"), nrow(passed$detail) == 4L,
          setequal(passed$detail$Geography, c("Phoenix", "Phoenix Prescott")))

# Zero in Analytical is retained, including when the RAE key is absent.
without_zero <- rae[-3L, ]
stopifnot(identical(check(r = without_zero)$status, "ok"))

# Extra nonzero source keys block; zero-valued extras remain diagnostic only.
extra <- rbind(rae, data.frame(Geography = "Denver", Period = dates[[1]],
                               VariableName = "Impressions", VariableValue = 5))
extra_check <- check(r = extra)
stopifnot(identical(extra_check$status, "mismatch"),
          any(extra_check$detail$Status == "Extra RAE key"))
extra$VariableValue[nrow(extra)] <- 0
stopifnot(identical(check(r = extra)$status, "ok"))

outside_period <- rbind(rae, data.frame(
  Geography = "Phoenix", Period = as.Date("2024-01-15"),
  VariableName = "Impressions", VariableValue = 999
))
stopifnot(identical(check(r = outside_period)$status, "ok"))

vof_rule <- data.frame(
  AnalyticalVariableName = "ModelTotal", Geography = "Phoenix",
  GeographyFilter = "Include|Exact"
)
scoped_cfg <- cfg
scoped_cfg$vof_component_rules <- build_vof_component_rules(
  vof_rule, vof_rule$AnalyticalVariableName
)
scoped_cfg$vof_component_rules[[1L]]$source <- "Impressions"
scoped <- check(c = scoped_cfg)
stopifnot(identical(scoped$status, "ok"),
          identical(unique(scoped$detail$Geography), "Phoenix"))

# Source and processed checks must agree on the modeled source totals.
result <- list(
  rag = data.frame(Geography = analytical$Geography, Period = analytical$Period,
                   ModeledSplit = analytical$ModelTotal),
  split_manifest = data.frame(Role = "modeled", VariableSplit = "ModeledSplit")
)
total <- build_canonical_total_check(analytical, rae, result, cfg, "Geography")
stopifnot(identical(total$status, "ok"),
          identical(passed$detail$ModelTotal, total$detail$ModelTotal),
          identical(passed$detail$RAEEffectiveTotal, total$detail$RAEEffectiveTotal))

bad <- rae
bad$VariableValue[[2]] <- 21
stopifnot(identical(check(r = bad)$status, "mismatch"))

# Repeated identical Analytical rows are replicas; conflicting ones block.
stopifnot(identical(check(a = rbind(analytical, analytical[1L, ]))$status, "ok"))
conflict <- analytical[1L, ]
conflict$ModelTotal <- 11
stopifnot(identical(check(a = rbind(analytical, conflict))$status, "mismatch"))

missing_variable <- cfg
missing_variable$model_variable <- "Absent"
stopifnot(identical(check(c = missing_variable)$status, "error"))

# A useful longitudinal dimension is compared only when Analytical varies by it.
long_a <- data.frame(Geography = "Phoenix", Period = dates[[1]],
                     Product = c("A", "B"), ModelTotal = c(10, 20))
long_r <- data.frame(Geography = "Phoenix", Period = dates[[1]],
                     Product = c("A", "B"), VariableName = "Impressions",
                     VariableValue = c(10, 20))
long_check <- check(a = long_a, r = long_r,
                    schema = list(useful_long = "Product"))
stopifnot(identical(long_check$status, "ok"),
          "Product" %in% names(long_check$detail))

# The overview totals include matching dates and never combine channels.
summary_a <- data.frame(Geography = "Phoenix", Period = dates,
                        ModelTotal = c(10, 20))
summary_rae <- data.frame(Geography = "Phoenix", Period = dates,
                          VariableName = "Impressions", VariableValue = c(11, 20))
summary_check <- check(a = summary_a, r = summary_rae)
summary_check$channel <- "Channel A"
overview <- build_source_qa_overview(list(summary_check), "Geography")
stopifnot(nrow(overview) == 1L, overview$Analytical == 30,
          overview$`Filtered RAE` == 31, overview$`Periods affected` == 1L)

cancel_rae <- summary_rae
cancel_rae$VariableValue <- c(11, 19)
cancel_check <- check(a = summary_a, r = cancel_rae)
cancel_check$channel <- "Channel B"
overview <- build_source_qa_overview(list(summary_check, cancel_check), "Geography")
stopifnot(nrow(overview) == 2L,
          overview$Difference[overview$Channel == "Channel B"] == 0,
          overview$`Periods affected`[overview$Channel == "Channel B"] == 2L)

# A missing modeled source must not borrow another RAE variable with the same metric.
clicks_rae <- rae
clicks_rae$VariableName <- "Search Clicks"
missing_cfg <- cfg
missing_cfg$source <- "fallback"
missing_cfg$varname_match_mode <- "prefix"
missing_cfg$activity_keyword <- "Clicks"
missing_cfg$varname_include <- "Uline CA Competitor Clicks"
missing_cfg$modeled_varname_include <- "Uline CA Competitor Clicks"
stopifnot(length(resolve_role_rae_variables(clicks_rae$VariableName,
                                            missing_cfg)$modeled) == 0L)
missing_source <- check(r = clicks_rae, c = missing_cfg)
stopifnot(identical(missing_source$status, "missing_source"),
          grepl("Uline CA Competitor Clicks", missing_source$summary$message,
                fixed = TRUE),
          nrow(missing_source$detail) == 0L)
missing_source$channel <- "Uline CA Competitor Clicks"
missing_overview <- build_source_qa_overview(list(missing_source), "Geography")
stopifnot(nrow(missing_overview) == 1L,
          is.na(missing_overview$`Filtered RAE`))
missing_effective <- filter_effective_channel_rae(
  clicks_rae, missing_cfg, min_period = min(dates), max_period = max(dates),
  exact_periods = dates, role = "modeled"
)
stopifnot(identical(missing_effective$failure_stage, "variable_name"),
          nrow(missing_effective$data) == 0L)

direct_cfg <- missing_cfg
direct_cfg$varname_include <- "Search Clicks"
direct_cfg$modeled_varname_include <- "Search Clicks"
extra_clicks <- clicks_rae
extra_clicks$VariableName <- "Search Clicks Extra"
extra_clicks$VariableValue <- 999
stopifnot(identical(check(r = rbind(clicks_rae, extra_clicks),
                          c = direct_cfg)$status, "ok"))

cat("SETUP_SOURCE_TOTALS_QA_OK\n")
