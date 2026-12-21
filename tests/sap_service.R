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
  VariableName = c("Search Clicks", "Display Clicks", "Search Cost"),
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
  identical(names(sap), c("VariableSplit", "VariableName", "Campaign", "Outlet", "Creative",
                          "SAP", "Total Activity", "Pct Total Activity", "Max Index")),
  identical(sap$VariableName, c("Search Clicks", "Display Clicks")),
  identical(sap$Creative, c("Performance", "Unknown")),
  identical(sap$SAP, c(NA_character_, NA_character_))
)

# VariableName stays in the SAP even when it is not part of the Split Order,
# and when there are no rows to plan.
no_varname <- build_splits_aggregation_plan(
  df, res, list(split_columns = "Campaign"), "focus", "activity"
)
empty_plan <- build_splits_aggregation_plan(df[0, ], res, cfg, "focus", "activity")
stopifnot(
  identical(names(no_varname)[1:4],
            c("VariableSplit", "VariableName", "Campaign", "SAP")),
  identical(no_varname$VariableName, c("Search Clicks", "Display Clicks")),
  "VariableName" %in% names(empty_plan)
)
# Sessions saved before the manifest stored VariableName.
old_manifest <- tibble::tibble(
  Role = "modeled", VariableSplit = c("Base", "Merged"),
  SourceVariableName = c("Search Clicks", "Search Clicks"),
  PairKey = c("search||brand", "merge||merged")
)
stopifnot(identical(split_variable_names(old_manifest, c("Merged", "Base", "Gone")),
                    c("Unknown", "Search Clicks", "Unknown")))

spend <- build_splits_aggregation_plan(
  transform(df, total_spend = c(200, 50), pct_total_spend = c(80, 20)),
  res, cfg, "focus", "spend"
)
stopifnot("Total Spend" %in% names(spend), "Pct Total Spend" %in% names(spend))

csv_plan <- read_sap_plan_content(
  "VariableSplit,Campaign,SAP\nActivity_A,Action,Branding"
)
stopifnot(identical(csv_plan$VariableSplit, "Activity_A"))
# Files created before the MergeName -> SAP rename are still readable.
legacy <- read_sap_plan_content("Split,MergeName\nA,Branding")
stopifnot(identical(names(legacy), c("Split", "SAP")))
both <- read_sap_plan_content(
  "VariableSplit,SAP,MergeName\nA,,Old\nB,New,Old\nC,,"
)
stopifnot(identical(names(both), c("VariableSplit", "SAP")),
          identical(both$SAP, c("Old", "New", NA)))
# VariableName cannot be renamed, including through older configurations.
locked <- drop_variable_name_alias(list(
  split_columns = c("Vendor", "Partner"),
  dimension_aliases = list(list(source = "VariableName", alias = "Vendor"),
                           list(source = "Outlet", alias = "Partner"))
))
stopifnot(identical(locked$split_columns, c("VariableName", "Partner")),
          length(locked$dimension_aliases) == 1L,
          !"Vendor" %in% names(apply_dimension_aliases(
            data.frame(VariableName = "A"),
            list(list(source = "VariableName", alias = "Vendor")))))
full_name <- hydrate_sap_variable_split(
  read_sap_plan_content("Split,SAP\nModel_A,Branding"),
  tibble::tibble(VariableSplit = c("Model_A", "Model_B"))
)
stopifnot(identical(full_name$VariableSplit, "Model_A"))
hydrated <- hydrate_sap_variable_split(
  legacy,
  tibble::tibble(VariableSplit = c("Model_A", "Model_B"))
)
stopifnot(identical(hydrated$VariableSplit, "Model_A"))
halo_plan <- upgrade_halo_sap_plan(
  data.frame(VariableSplit = "Split_Q1", SAP = "Combined"),
  list(halo_label = "Halo"),
  data.frame(VariableSplit = c("Split_Q1|Halo", "Split_Q2|Halo"))
)
stopifnot(
  identical(halo_plan$VariableSplit, "Split_Q1|Halo"),
  identical(halo_plan$SAP, "Combined|Halo"),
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

# Repeated SAP names are the aggregation key, whether new or existing names.
splits <- c("V_A_Q3", "V_B_Q3", "V_C_Q3", "V_D_Q3")
groups_for <- function(sap, rows = seq_along(sap), available = splits) prepare_sap_groups(
  data.frame(VariableSplit = available[rows], SAP = sap), available, splits,
  c(splits, available, "V_A_Before Q3")
)
renamed <- groups_for(c("V_AB_Q3", "V_AB_Q3", "V_C_Q3", "V_D_Q3"))
kept <- groups_for(c("V_A_Q3", "V_A_Q3", "V_C_Q3", "V_D_Q3"))
# V_A_Q3 has a blank SAP: it stays individual, so its name cannot be reused.
blank_target <- groups_for(c("V_A_Q3", "V_A_Q3"), 2:3)
moved_target <- groups_for(c("V_AB_Q3", "V_AB_Q3", "V_A_Q3"), 1:3)
blank_rest <- groups_for(c("V_A_Q3", "V_A_Q3"), 1:2)
stopifnot(
  identical(renamed$groups, list(V_AB_Q3 = splits[1:2])),
  identical(kept$groups, list(V_A_Q3 = splits[1:2])),
  identical(blank_rest$groups, list(V_A_Q3 = splits[1:2])),
  grepl("not part of the sum", blank_target$error, fixed = TRUE),
  grepl("not part of the sum", moved_target$error, fixed = TRUE),
  length(groups_for(splits)$groups) == 0L,
  grepl("same dimensions", groups_for(c("AB", "AB"))$error, fixed = TRUE),
  grepl("same dimensions", groups_for(c("V_A_B_Q3", "V_A_B_Q3"))$error, fixed = TRUE),
  grepl("another period", groups_for("V_A_Before Q3")$error, fixed = TRUE),
  grepl("must be unique", groups_for(c("V_X_Q3", "V_X_Q3"), c(1, 1))$error, fixed = TRUE)
)

# Successive uploads are stored as one group per name, in original splits.
saved <- consolidate_saved_merges(list(
  list(active = TRUE, new_name = "C", merged = list("C", "D")),
  list(active = TRUE, new_name = "AB", merged = list("A", "B")),
  list(active = TRUE, new_name = "C", merged = list("C", "AB"))
))
stopifnot(length(saved) == 1L, identical(saved[[1]]$new_name, "C"),
          identical(unlist(saved[[1]]$merged), c("C", "D", "A", "B")))

cat("SAP_SERVICE_OK\n")
