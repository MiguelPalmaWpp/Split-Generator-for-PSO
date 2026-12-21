# Verify Analytical Extended includes base splits and final SAP aggregates once.
# Intermediate aggregates should not leak into the exported columns.
library(dplyr)
library(stringr)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
source("R/utils/functions.R")
source("R/services/export_analytical.R")

d <- list(
  analytical = tibble::tibble(
    Geography = c("North", "South"),
    Period = as.Date(c("2026-01-05", "2026-01-12")),
    BP_Year = c(2026L, 2026L),
    Model_Total = c(15, 23),
    `Weight Variable MMM` = c(1, 1)
  ),
  details = tibble::tibble(
    Type = c("IN", "NONE"),
    VariableName = c("Model_Total", "Unused_Model")
  )
)
channels <- list(Social = list(model_variable = "Model_Total"))
results <- list(Social = list(rag = tibble::tibble(
  Geography = c("North", "South"),
  Period = as.Date(c("2026-01-05", "2026-01-12")),
  Merge_AB = c(5, 9),
  Split_C = c(10, 14),
  Paired_Merge_AB = c(50, 90),
  Paired_Split_C = c(100, 140),
  Intermediate_AB = c(4, 8)
)))
export_data <- list(Social = list(
  clean = list(rag = tibble::tibble(
    Geography = c("North", "South"),
    Period = as.Date(c("2026-01-05", "2026-01-12")),
    Split_A = c(2, 3),
    Split_B = c(3, 6),
    Split_C = c(10, 14),
    Paired_A = c(20, 30),
    Paired_B = c(30, 60),
    Paired_C = c(100, 140)
  )),
  pre_act = tibble::tibble(VariableSplit = c("Split_A", "Split_B", "Split_C")),
  final = tibble::tibble(VariableSplit = c("Merge_AB", "Split_C")),
  pre_for_indices = tibble::tibble(
    VariableSplit = c("Paired_A", "Paired_B", "Paired_C")
  ),
  final_for_indices = tibble::tibble(
    VariableSplit = c("Paired_Merge_AB", "Paired_Split_C")
  )
))

out <- build_analytical_extended_data(
  d, results, channels, list(cross_cols = "Geography"),
  export_data = export_data
)
stopifnot(
  all(c(
    "Model_Total", "Split_A", "Split_B", "Split_C", "Merge_AB",
    "Paired_A", "Paired_B", "Paired_C", "Paired_Merge_AB", "Paired_Split_C"
  ) %in% names(out)),
  !"Intermediate_AB" %in% names(out),
  identical(out$Merge_AB, c(5, 9)),
  identical(out$Split_A, c(2, 3)),
  identical(out$Paired_A, c(20, 30)),
  identical(out$Paired_B, c(30, 60)),
  identical(out$Paired_Merge_AB, c(50, 90)),
  identical(out$Paired_Split_C, c(100, 140)),
  nrow(out) == 2L
)

# An aggregate that keeps a component's name replaces it, without a suffix, so
# the column matches Side Model Mapping and Seed For Indices.
collision_cfg <- list(
  model_variable = "Model_Total",
  saved_merges = list(list(
    active = TRUE, new_name = "Split_A", merged = c("Split_A", "Split_B"),
    new_spend_name = "Pair_A", spend_merged = c("Pair_A", "Pair_B")
  ))
)
collision_channels <- list(Social = collision_cfg)
collision_results <- list(Social = list(rag = tibble::tibble(
  Geography = "North", Period = as.Date("2026-01-05"),
  Split_A = 5, Pair_A = 50
)))
collision_export <- list(Social = list(
  clean = list(rag = tibble::tibble(
    Geography = "North", Period = as.Date("2026-01-05"),
    Split_A = 2, Split_B = 3, Pair_A = 20, Pair_B = 30
  )),
  pre_act = tibble::tibble(VariableSplit = c("Split_A", "Split_B")),
  final = tibble::tibble(VariableSplit = "Split_A"),
  pre_for_indices = tibble::tibble(VariableSplit = c("Pair_A", "Pair_B")),
  final_for_indices = tibble::tibble(VariableSplit = "Pair_A")
))
collision_out <- build_analytical_extended_data(
  list(
    analytical = d$analytical[1, , drop = FALSE],
    details = d$details
  ),
  collision_results, collision_channels, list(cross_cols = "Geography"),
  export_data = collision_export
)
stopifnot(
  identical(collision_out$Split_A, 5),
  identical(collision_out$Split_B, 3),
  identical(collision_out$Pair_A, 50),
  identical(collision_out$Pair_B, 30),
  !any(grepl("_Social$", names(collision_out)))
)

cat("EXPORT_ANALYTICAL_SERVICE_OK\n")
