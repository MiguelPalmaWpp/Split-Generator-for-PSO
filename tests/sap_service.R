# Check SAP columns, effective granularity, metric labels, and legacy imports.
# VariableSplit remains the technical key even when displayed columns change.
library(dplyr)
library(stringr)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
source("R/utils/functions.R")
source("R/utils/processing.R")
source("R/services/sap.R")

cfg <- list(split_columns = c("VariableName", "Campaign", "Outlet", "Creative"))
res <- list(split_manifest = tibble::tibble(
  Role = c("modeled", "modeled", "for_indices"),
  PeriodScope = c("focus", "focus", "focus"),
  VariableSplit = c("Activity_A", "Activity_B", "Spend_A"),
  Campaign = c("Action", "Action", "Action"),
  Outlet = c("Brand", "Brand", "Brand"),
  Creative = c("Performance", "Unknown", "Performance")
))
df <- tibble::tibble(
  VariableSplit = c("Activity_A", "Activity_B"),
  total_activity = c(20, 5),
  pct_total_activity = c(80, 20),
  max_index = c(0.8, 0.2)
)
sap <- build_splits_aggregation_plan(df, res, cfg, "focus", "activity")
stopifnot(
  identical(names(sap), c("VariableSplit", "Campaign", "Outlet", "Creative",
                          "MergeName", "Total Activity", "Pct Total Activity", "Max Index")),
  identical(sap$Creative, c("Performance", "Unknown")),
  identical(sap$MergeName, c(NA_character_, NA_character_))
)

spend <- build_splits_aggregation_plan(
  transform(df, total_spend = c(200, 50), pct_total_spend = c(80, 20)),
  res, cfg, "focus", "spend"
)
stopifnot("Total Spend" %in% names(spend), "Pct Total Spend" %in% names(spend))

csv_plan <- read_sap_plan_content(
  "VariableSplit,Campaign,MergeName\nActivity_A,Action,Branding"
)
stopifnot(identical(csv_plan$VariableSplit, "Activity_A"))
self_named_plan <- data.frame(
  VariableSplit = c("Brand_Desktop", "Brand_Mobile", "Other"),
  MergeName = c("Brand_Desktop", "Brand_Desktop", "Combined"),
  stringsAsFactors = FALSE
)
stopifnot(identical(
  sap_merge_name_collisions(self_named_plan), "Brand_Desktop"
))
stopifnot(length(sap_merge_name_collisions(data.frame(
  VariableSplit = c("Source_A", "Source_B"),
  MergeName = c("Combined", "Combined")
))) == 0L)
legacy <- read_sap_plan_content("Split,MergeName\nA,Branding")
hydrated <- hydrate_sap_variable_split(
  legacy,
  tibble::tibble(VariableSplit = c("Model_A", "Model_B"))
)
stopifnot(identical(hydrated$VariableSplit, "Model_A"))
halo_plan <- upgrade_halo_sap_plan(
  data.frame(VariableSplit = "Split_Q1", MergeName = "Combined"),
  list(halo_label = "Halo"),
  data.frame(VariableSplit = c("Split_Q1|Halo", "Split_Q2|Halo"))
)
stopifnot(
  identical(halo_plan$VariableSplit, "Split_Q1|Halo"),
  identical(halo_plan$MergeName, "Combined|Halo"),
  identical(build_split_period_suffix("Q3", halo_label = "Halo"), "Q3|Halo"),
  identical(build_split_period_suffix("Q3", halo_label = "Direct"), "Q3")
)
manifest_input <- data.frame(
  VariableName = c("Search Clicks", "Search Cost"),
  SplitName = c("CampaignA", "CampaignA"),
  .__role = c("modeled", "for_indices"),
  .__pair_key = c("pair1", "pair1"), .__split_key = c("split1", "split1"),
  Period = as.Date(c("2024-01-01", "2024-01-01")), Campaign = "CampaignA"
)
MEDIA_KEYWORD_DICT <- list(activity = c("Clicks"), spend = c("Cost"))
halo_manifest <- build_role_split_manifest(
  manifest_input,
  list(split_columns = c("VariableName", "Campaign"), halo_label = "Halo"),
  "Q3", as.Date("2024-01-01"), as.Date("2024-01-01")
)
stopifnot(
  setequal(halo_manifest$Role, c("modeled", "for_indices")),
  all(halo_manifest$VariableSplit == "CampaignA_Q3|Halo"),
  all(halo_manifest$PairStatus == c("Matched", "Counterpart"))
)

cat("SAP_SERVICE_OK\n")
