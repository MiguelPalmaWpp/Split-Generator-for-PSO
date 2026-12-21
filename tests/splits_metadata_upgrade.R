# Older Splits Metadata files are converted to the current format without
# changing what the app reads from them.
options(pso.async.enabled = FALSE)
source("global.R")

cfg <- list(
  model_variable = "Social --p -20240714", split_columns = c("VariableName", "Branding", "Partner"),
  activity_keyword = "Impressions", spend_keyword = "Cost", model_metric = "activity",
  varname_include = c("SOCIAL IMPRESSIONS", "Social Cost"), time_break_label = "FirstTimeBreak",
  min_period = as.Date("2021-09-05"), max_period = as.Date("2024-07-14"),
  dimension_breaks = list(list(column = "Campaign", separator = " - ", n_parts = 3L,
                               names = c("Branding", "Initiative", "Objective"))),
  dimension_aliases = list(list(source = "Outlet", alias = "Partner")),
  saved_merges = list(list(active = TRUE, metric = "activity",
                           new_name = "Social Impressions_A And B_Before Q3|FirstTimeBreak",
                           merged = list("Social Impressions_A_Before Q3|FirstTimeBreak",
                                         "Social Impressions_B_Before Q3|FirstTimeBreak")))
)
current <- export_splits_metadata_csv(list(Social = cfg),
                                      list(update_label = "Q3", period_preset = "last13"))
write_file <- function(df) {
  f <- tempfile(fileext = ".csv"); readr::write_csv(df, f, na = ""); f
}
read_back <- function(df) normalize_splits_metadata_rows(read_splits_metadata_raw(write_file(df)))
key <- c("Channel", "Type", "SplitOrder", "Name", "Splits")

# The reader keeps " - " as the break separator.
raw <- read_splits_metadata_raw(write_file(current))
stopifnot(identical(raw$BreakSeparator[raw$RecordType == "Break"], " - "),
          identical(splits_metadata_format(raw), "current"))

# A file without period columns, like the ones downloaded before this version.
no_period <- current[setdiff(names(current), c("ReportPeriod", "ReportStart", "ReportEnd"))]
raw <- read_splits_metadata_raw(write_file(no_period))
stopifnot(identical(splits_metadata_format(raw), "no_period"))
up <- upgrade_splits_metadata(raw, list(preset = "last13"))
stopifnot(identical(names(up), names(current)),
          identical(read_back(up)[key], read_back(current)[key]),
          identical(up$ReportPeriod, c("last13", "", "", "", "")))
up <- upgrade_splits_metadata(raw, list(preset = "custom", start = as.Date("2024-01-01"),
                                        end = as.Date("2024-06-30")))
stopifnot(identical(metadata_report_period(read_back(up)[1, ], "Q3"),
                    list(preset = "custom", start = as.Date("2024-01-01"),
                         end = as.Date("2024-06-30"))))

# Legacy Type/Name/Splits file, with "|" between SAP components.
legacy <- data.frame(
  Channel = "Social", Type = c("Config", "Break", "Rename", "Merge"),
  SplitOrder = c("VariableName|Branding|Partner", "Campaign", "Outlet", ""),
  Name = c("", "Branding|Initiative|Objective", "Partner",
           "Social Impressions_A And B_Before Q3|FirstTimeBreak"),
  Splits = c("", " - |3", "", paste("Social Impressions_A_Before Q3|FirstTimeBreak",
                                     "Social Impressions_B_Before Q3|FirstTimeBreak", sep = "|")),
  ModelVariable = c("Social --p -20240714", "", "", ""), UpdateLabel = c("Q3", "", "", ""),
  ModelMetric = c("activity", "", "", "activity"), check.names = FALSE
)
raw <- read_splits_metadata_raw(write_file(legacy))
stopifnot(identical(splits_metadata_format(raw), "legacy"))
up <- upgrade_splits_metadata(raw, list(preset = "last13"))
stopifnot(identical(names(up), names(current)),
          identical(up$RecordType, c("Channel", "Break", "Rename", "SAP", "SAP")),
          identical(read_back(up)[key], read_back(current)[key]))

# Oldest layout: break and merge details in BreakInfo.
oldest <- data.frame(Channel = "Social", Type = c("Config", "Break", "Merge"),
                     SplitOrder = c("VariableName|Branding", "Campaign", "Social_AB_Q3"),
                     BreakInfo = c("", " - |2|Branding|Initiative", "Social_A_Q3 ||| Social_B_Q3"))
up <- upgrade_splits_metadata(read_splits_metadata_raw(write_file(oldest)), list(preset = "all"))
stopifnot(identical(up$BreakPart2[[2]], "Initiative"), identical(up$BreakSeparator[[2]], " - "),
          identical(up$VariableSplit[3:4], c("Social_A_Q3", "Social_B_Q3")),
          identical(up$SAP[3:4], c("Social_AB_Q3", "Social_AB_Q3")))

cat("Splits Metadata upgrade: PASS\n")
