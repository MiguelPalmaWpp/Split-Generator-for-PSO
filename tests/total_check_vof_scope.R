# VOF geography rules scope Analytical keys without changing modeled values.
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(tidyr))
suppressPackageStartupMessages(library(data.table))
suppressPackageStartupMessages(library(stringr))
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
source("R/utils/functions.R")
source("R/services/vof_metadata.R")
source("R/utils/processing.R")
source("R/services/total_check.R")

period <- as.Date("2024-01-01")
analytical <- data.frame(
  Geography = c("Phoenix", "Phoenix Prescott"), Period = period,
  A_Total = c(10, 20), B_Total = c(2, 3),
  "Composite --Direct" = c(12, 23), check.names = FALSE
)
vof <- data.frame(
  AnalyticalVariableName = c("A_Total", "B_Total"),
  Geography = "Phoenix", GeographyFilter = "Include|Exact"
)
cfg <- list(
  model_variable = "Composite --Direct",
  modeled_analytical_variables = c("A_Total", "B_Total"),
  analytical_varkeys = c("A_Total", "B_Total"),
  modeled_role = "activity", modeled_varname_include = c("A", "B"),
  varname_include = c("A", "B"), varname_match_mode = "exact",
  vof_component_rules = build_vof_component_rules(vof, vof$AnalyticalVariableName),
  min_period = period, max_period = period
)
rae <- data.frame(
  Geography = rep(analytical$Geography, each = 2L),
  Period = period, VariableName = rep(c("A", "B"), 2L),
  VariableValue = c(10, 2, 20, 3)
)
result <- list(
  rag = data.frame(Geography = analytical$Geography, Period = period,
                   ModeledSplit = c(12, 0)),
  split_manifest = data.frame(Role = "modeled", VariableSplit = "ModeledSplit")
)
check <- build_canonical_total_check(analytical, rae, result, cfg, "Geography")
stopifnot(identical(check$status, "ok"), check$summary$keys == 1L,
          identical(check$detail$Geography, "Phoenix"),
          check$detail$ModelTotal == 12)

vof$Geography <- "Phoenix Prescott"
vof$GeographyFilter <- "Exclude|Exact"
cfg$vof_component_rules <- build_vof_component_rules(vof, vof$AnalyticalVariableName)
check <- build_canonical_total_check(analytical, rae, result, cfg, "Geography")
stopifnot(identical(check$status, "ok"), check$summary$keys == 1L)

mobile <- data.frame(
  Geography = c("Medium - Mobile EWS and UIS", "Medium - Other"),
  Period = period, "Composite --Direct" = c(5, 7), check.names = FALSE
)
mobile_vof <- data.frame(
  AnalyticalVariableName = "A_Total", Geography = " - Mobile EWS and UIS",
  GeographyFilter = "Include|EndsWith"
)
cfg$vof_component_rules <- build_vof_component_rules(
  mobile_vof, mobile_vof$AnalyticalVariableName)
stopifnot(identical(
  filter_analytical_vof_keys(mobile, cfg, "Geography")$Geography,
  "Medium - Mobile EWS and UIS"))

duplicate_cfg <- list(
  model_variable = "Model", modeled_role = "activity",
  modeled_varname_include = "A", varname_include = "A",
  varname_match_mode = "exact", min_period = period, max_period = period
)
duplicate_analytical <- data.frame(Geography = "Phoenix", Period = period,
                                   Model = 10)
duplicate_rae <- data.frame(
  Geography = "Phoenix", Period = period, VariableName = "A",
  Campaign = c("Brand", "Generic"), VariableValue = c(10, 10)
)
duplicate_result <- list(
  rag = data.frame(Geography = "Phoenix", Period = period, ModeledSplit = 20),
  split_manifest = data.frame(Role = "modeled", VariableSplit = "ModeledSplit")
)
duplicate_check <- build_canonical_total_check(
  duplicate_analytical, duplicate_rae, duplicate_result, duplicate_cfg,
  "Geography")
stopifnot(identical(duplicate_check$status, "mismatch"),
          duplicate_check$diagnostics$repeated_value_source_keys == 1L,
          any(grepl("unique RAE values", duplicate_check$warnings, fixed = TRUE)))
cat("TOTAL_CHECK_VOF_SCOPE_OK\n")
