# Process and Total Check must see identical RAE rows for a new VOF channel.
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(stringr))
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
MEDIA_KEYWORD_DICT <- list(
  activity = c("Impressions", "Clicks"), spend = c("Spend", "Cost")
)
source("R/utils/functions.R")
source("R/services/vof_metadata.R")
source("R/utils/processing.R")

vof <- data.frame(
  MainModelVariableName = c("Social Impressions", "Social Impressions"),
  AnalyticalVariableName = c("Social Impressions_Total_Total_Total_Total",
                             "Social Cost_Total_Total_Total_Total"),
  VofVariableName = "Social", VofComplement = "",
  Type = "Media", MinPeriod = "2024-01-01", MaxPeriod = "2024-01-08",
  Geography = c("Phoenix", "Prescott"),
  GeographyFilter = c("Include|Exact", "Exclude|Exact"),
  Metric = c("Impressions", "Spend"), stringsAsFactors = FALSE
)
rules <- build_vof_component_rules(vof, vof$AnalyticalVariableName)
cfg <- list(
  channel_name = "Social Impressions", model_variable = "Social Impressions",
  source = "vof", varname_match_mode = "exact",
  varname_include = c("Social Impressions", "Social Cost"),
  modeled_varname_include = "Social Impressions",
  for_indices_varname_include = "Social Cost",
  modeled_role = "activity", activity_keyword = "Impressions",
  spend_keyword = "Cost", analytical_varkeys = vof$AnalyticalVariableName,
  vof_component_rules = rules
)
rae <- expand.grid(
  VariableName = c("Social Impressions", "Social Cost"),
  Geography = c("Phoenix", "Prescott", "Phoenix Prescott"),
  Period = as.Date("2024-01-01"), stringsAsFactors = FALSE
)
rae$VariableValue <- seq_len(nrow(rae))
all_roles <- filter_effective_channel_rae(rae, cfg, role = "all")
modeled <- filter_effective_channel_rae(rae, cfg, role = "modeled")
stopifnot(
  !nzchar(all_roles$failure_stage), !nzchar(modeled$failure_stage),
  nrow(all_roles$data) == 3L, nrow(modeled$data) == 1L,
  identical(modeled$data$Geography, "Phoenix"),
  any(all_roles$stage_counts$Stage == "vof_components")
)

lookup <- data.frame(
  OriginalName = "Search Clicks_UPS.COM_total_total_total",
  VariableName = "Search Clicks", Product = "UPS.COM",
  Campaign = "total", Outlet = "total", Creative = "total"
)
schema <- list(name_lookup = lookup,
               useful_long = c("Product", "Campaign", "Outlet", "Creative"))
scoped <- data.frame(
  VariableName = c("Search Clicks", "Search Clicks", "Search Clicks", "Other"),
  Product = c("UPS.COM", "UPS.COM", "Other", "UPS.COM"),
  Campaign = c("Brand", "Generic", "Brand", "Brand"),
  Outlet = "Search", Creative = "Text"
)
total_cfg <- list(analytical_varkeys = lookup$OriginalName)
kept <- filter_to_analytical_varkey_combinations(scoped, total_cfg, schema)
stopifnot(identical(kept$Campaign, c("Brand", "Generic")))
vof_total <- data.frame(AnalyticalVariableName = lookup$OriginalName,
                        Geography = "Phoenix", GeographyFilter = "Include|Exact")
component <- build_vof_component_rules(vof_total, lookup$OriginalName, schema)
stopifnot(identical(names(component[[1]]$longitudinal), "Product"))
stopifnot(identical(get_useful_long_values(lookup$OriginalName, lookup, "Product"),
                    "UPS.COM"))
stopifnot(!length(get_useful_long_values(lookup$OriginalName, lookup, "Campaign")))
cat("VOF_FILTER_INTEGRATION_OK\n")
