# Exercise new row-level VOF rules without loading Shiny or app dependencies.
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
source("R/services/vof_metadata.R")

legacy <- data.frame(
  MainModelVariableName = "Legacy", AnalyticalVariableName = "Media_Total",
  MinPeriod = "2024-01-01", MaxPeriod = "2024-12-31", Geography = "Phoenix",
  MediaChannel = "Media", stringsAsFactors = FALSE
)
stopifnot(!prepare_vof_metadata(legacy)$modern)

modern <- legacy[rep(1L, 2L), , drop = FALSE]
modern$MainModelVariableName <- "Modeled"
modern$AnalyticalVariableName <- c("A_Total", "B_Total")
modern$Type <- c("Media", "Media")
modern$VofVariableName <- c("Report A", "Report B")
modern$VofComplement <- c("Jewlery", "Collection")
modern$Geography <- c("Phoenix", "Phoenix Prescott")
modern$GeographyFilter <- c("Include|Exact", "Exclude|Exact")
modern$GeographyGroup <- c("First", "Second")
modern$Product <- c("Watch", "Jewelry")
modern$ProductFilter <- c("Include|StartsWith", "Exclude|Contains")
checked <- prepare_vof_metadata(modern, c("Geography", "Product"))
stopifnot(checked$modern, nrow(checked$data) == 2L)
rules <- build_vof_component_rules(checked$data, modern$AnalyticalVariableName)
rae <- data.frame(
  VariableName = c("A", "A", "A", "B", "B", "B"),
  Geography = c("Phoenix", "Phoenix Prescott", "Phoenix", "Phoenix", "Phoenix Prescott", "Phoenix"),
  Product = c("Watch 1", "Watch 1", "Jewelry", "Watch", "Watch", "Jewelry"),
  stringsAsFactors = FALSE
)
filtered <- apply_vof_component_rules(rae, rules)
stopifnot(nrow(filtered) == 2L,
          identical(filtered$VariableName, c("A", "B")),
          identical(filtered$Geography, c("Phoenix", "Phoenix")))

modern$GeographyFilter[1] <- "Include|EndsWith"
modern$Geography[1] <- "Prescott"
end_rule <- build_vof_component_rules(modern[1, , drop = FALSE], "A_Total")
stopifnot(nrow(apply_vof_component_rules(rae, end_rule)) == 1L)
modern$GeographyFilter[1] <- "Exclude|StartsWith"
modern$Geography[1] <- "Phoenix Prescott"
start_rule <- build_vof_component_rules(modern[1, , drop = FALSE], "A_Total")
stopifnot(nrow(apply_vof_component_rules(rae, start_rule)) == 1L)

modern$GeographyFilter[1] <- "Include|StartsWith;EndsWith"
modern$Geography[1] <- "'Medium - ', 'Micro - '; ' - Mobile EWS and UIS'"
modern$Product[1] <- ""
modern$ProductFilter[1] <- ""
compound <- prepare_vof_metadata(modern)
compound_rule <- build_vof_component_rules(compound$data[1, , drop = FALSE], "A_Total")
compound_rae <- data.frame(
  VariableName = rep("A", 4),
  Geography = c("Medium - Direct - Mobile EWS and UIS",
                "Micro - Social - Mobile EWS and UIS",
                "Medium - Direct - Other", "Small - Direct - Mobile EWS and UIS")
)
stopifnot(identical(
  apply_vof_component_rules(compound_rae, compound_rule)$Geography,
  compound_rae$Geography[1:2]))
modern$GeographyFilter[1] <- "Exclude|StartsWith;EndsWith"
compound_rule <- build_vof_component_rules(modern[1, , drop = FALSE], "A_Total")
stopifnot(nrow(apply_vof_component_rules(compound_rae, compound_rule)) == 2L)
bad <- modern
bad$GeographyFilter[1] <- "Include|StartsWith;EndsWith;Contains"
stopifnot(inherits(try(prepare_vof_metadata(bad), silent = TRUE), "try-error"))

bad <- modern
bad$GeographyFilter[1] <- "Include|Unknown"
stopifnot(inherits(try(prepare_vof_metadata(bad), silent = TRUE), "try-error"))
bad <- modern
bad$Geography[1] <- ""
stopifnot(inherits(try(prepare_vof_metadata(bad), silent = TRUE), "try-error"))
bad <- modern
bad$AnalyticalVariableName[1] <- ""
stopifnot(inherits(try(prepare_vof_metadata(bad), silent = TRUE), "try-error"))

mixed <- modern
mixed$Type[2] <- "KPI"
stopifnot(nrow(prepare_vof_metadata(mixed)$data) == 1L,
          prepare_vof_metadata(mixed)$excluded_types == 1L)

for (file in c(
  "Data Testing/Cartier Jewelry/261112222254 - VOF Metadata.csv",
  "Data Testing/UPS US/261112222724 - VOF Metadata.csv"
)) {
  if (!file.exists(file)) next
  loaded <- prepare_vof_metadata(read.csv(file, check.names = FALSE))
  stopifnot(loaded$modern, nrow(loaded$data) > 0L)
}
cat("VOF_METADATA_CONTRACT_OK\n")
