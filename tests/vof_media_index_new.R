# New VOF rows must become one modeled channel with exact component scope.
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(stringr))
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
MEDIA_KEYWORD_DICT <- list(
  activity = c("Impressions", "Clicks"), spend = c("Spend", "Cost")
)
source("R/utils/functions.R")
source("R/services/vof_metadata.R")
source("R/utils/processing.R")
source("R/services/media_variable_index.R")

single_product <- data.frame(VariableName = c("Search Clicks", "Search Cost"),
                             Product = "UPS.COM")
new_keys <- c("Search Clicks_UPS.COM_total_total_total",
              "Search Cost_UPS.COM_total_total_total")
stopifnot(identical(build_var_key(single_product, new_keys)$type, "with_product"),
          identical(build_var_key(single_product, new_keys)$coverage, 1),
          identical(build_var_key(single_product[, "VariableName", drop = FALSE],
                                  c("Search Clicks_Total_Total_Total",
                                    "Search Cost_Total_Total_Total"))$coverage, 1))

period <- as.Date("2024-01-01")
main_data <- data.frame(
  Geography = c("Phoenix", "Phoenix Prescott", "Phoenix"),
  Product = "Total", VariableName = c("Social Impressions", "Social Impressions", "Ghost"),
  Period = period, Campaign = "Total", Outlet = "Total", Creative = "Total",
  VariableValue = c(10, 20, 99), stringsAsFactors = FALSE
)
analytical <- data.frame(
  Geography = c("Phoenix", "Phoenix Prescott"), Period = period,
  "Social Impressions_Total_Total_Total_Total" = c(10, 0),
  check.names = FALSE
)
vof <- data.frame(
  Type = c("Media", "KPI"),
  MainModelVariableName = c("Social Impressions --Direct", "Ghost"),
  AnalyticalVariableName = c("Social Impressions_Total_Total_Total_Total",
                             "Ghost_Total_Total_Total_Total"),
  VofVariableName = c("Social", "Ghost"), VofComplement = c("Jewlery", ""),
  MinPeriod = "2024-01-01", MaxPeriod = "2024-01-01",
  Geography = c("Phoenix", "Phoenix"),
  GeographyFilter = "Include|Exact", GeographyGroup = c("Phoenix group", ""),
  Metric = "Impressions", stringsAsFactors = FALSE
)
details <- data.frame(
  VariableName = "Social Impressions --Direct", Type = "IN"
)
index <- build_media_index(
  main_data, analytical, vof, details, cross_cols = "Geography"
)
cfg <- index$channels[["Social Impressions --Direct"]]
stopifnot(
  !is.null(cfg), identical(cfg$channel_name, "Social Impressions --Direct"),
  identical(cfg$media_channel, "Social"),
  identical(cfg$sub_channel, "Jewlery"),
  length(cfg$vof_component_rules) == 1L,
  cfg$activity_rows == 1L,
  !"Ghost" %in% names(index$channels)
)

legacy_vof <- vof[1, c("MainModelVariableName", "AnalyticalVariableName",
                       "MinPeriod", "MaxPeriod", "Geography", "Metric")]
legacy_vof$MediaChannel <- "Social"
legacy_vof$SubChannel <- "Jewlery"
legacy_index <- build_media_index(
  main_data, analytical, legacy_vof, details, cross_cols = "Geography"
)
legacy_cfg <- legacy_index$channels[["Social Impressions --Direct"]]
stopifnot(
  identical(names(legacy_index$channels), names(index$channels)),
  identical(legacy_cfg$media_channel, "Social"),
  identical(legacy_cfg$sub_channel, "Jewlery"),
  !length(legacy_cfg$vof_component_rules),
  legacy_cfg$activity_rows == 1L
)
cat("VOF_MEDIA_INDEX_NEW_OK\n")
