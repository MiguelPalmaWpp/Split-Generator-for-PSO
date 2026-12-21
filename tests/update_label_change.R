# Changing the Update Label renames splits, SAP, and results exactly as if the
# project had been processed with the new label, without recalculating values.
options(pso.async.enabled = FALSE)
source("global.R")

rename <- function(x) relabel_split_names(x, "Last52w", "2026Q3", c("Clicks", "Spend"))
stopifnot(
  identical(rename(c("V_A_Last52w", "V_A_Before Last52w|FirstTimeBreak",
                     "V_Promo_Last52w_Last52w", "V_Promo Last52w", "V_Last52w_B_Last52w|Halo",
                     "V_A_Last52w_Spend|Halo", "V_A_Last52wk", NA)),
            c("V_A_2026Q3", "V_A_Before 2026Q3|FirstTimeBreak",
              "V_Promo_Last52w_2026Q3", "V_Promo Last52w", "V_Last52w_B_2026Q3|Halo",
              "V_A_2026Q3_Spend|Halo", "V_A_Last52wk", NA)),
  identical(relabel_split_names("V_A_Q3 (v.1)", "Q3 (v.1)", "Q4"), "V_A_Q4"),
  nzchar(update_label_problem("")), nzchar(update_label_problem("2026_Q3")),
  nzchar(update_label_problem("2026|Q3")), !nzchar(update_label_problem("2026Q3")),
  identical(metadata_update_labels(data.frame(UpdateLabel = c("Q3", "Q3", "")),
                                   data.frame()), "Q3"),
  identical(metadata_update_labels(data.frame(a = 1), data.frame(
    Name = "V_A_Before Q2|FirstTimeBreak", Splits = "V_B_Before Q2")), "Q2")
)

periods <- as.Date("2025-01-05") + 7 * (0:7)
# The last campaign ends with the old label as ordinary text.
grid <- expand.grid(Period = periods, VariableName = c("Google Clicks", "Google Spend"),
                    Campaign = c("A", "B", "C", "Promo_Last52w"), stringsAsFactors = FALSE)
rae <- transform(grid, Geography = "N", Product = "P", Outlet = "Total", Creative = "Total",
                 VariableValue = match(Campaign, unique(Campaign)) * 10)
analytical <- data.frame(Geography = "N", Period = periods, MV = 100)
sap <- function(label) list(
  list(id = 1L, new_name = paste0("Google Clicks_AB_", label), view = "focus",
       merged = as.list(paste0("Google Clicks_", c("A", "B"), "_", label)),
       spend_merged = as.list(paste0("Google Spend_", c("A", "B"), "_", label)),
       new_spend_name = paste0("Google Spend_AB_", label), active = TRUE, metric = "activity"),
  list(id = 2L, new_name = paste0("Google Clicks_A_Before ", label), view = "nonfocus",
       merged = as.list(paste0("Google Clicks_", c("A", "C"), "_Before ", label)),
       active = TRUE, metric = "activity")
)
cfg <- list(
  channel_name = "CH", model_variable = "MV", modeled_role = "activity",
  model_metric = "activity", activity_keyword = "Clicks", spend_keyword = "Spend",
  varname_include = unique(rae$VariableName), modeled_varname_include = "Google Clicks",
  for_indices_varname_include = "Google Spend", for_indices_role = "spend",
  role_pair_status = "Matched", split_columns = c("VariableName", "Campaign")
)
settings <- function(label, start = periods[5]) list(
  cross_cols = "Geography", start_report_date = start,
  end_report_date = max(periods), update_label = label
)
run <- function(label) {
  channel <- cfg
  channel$saved_merges <- sap(label)
  out <- process_channel_pipeline(build_async_channel_payload(
    "CH", channel, rae, analytical, data.frame(Period = periods), settings(label),
    operation_id = "x", data_signature_value = "", config_signature_value = ""))
  stopifnot(out$ok)
  out
}
plain <- function(res) lapply(res[!vapply(res, is.null, logical(1))], function(x) {
  if (is.data.frame(x)) as.data.frame(x) else x
})
old <- run("Last52w")
fresh <- run("2026Q3")
for (part in c("final", "clean")) {
  renamed <- relabel_result(old[[part]], "Last52w", "2026Q3", c("Clicks", "Spend"))
  stopifnot(isTRUE(all.equal(plain(renamed), plain(fresh[[part]]), check.attributes = FALSE)),
            identical(names(renamed$rag), names(fresh[[part]]$rag)))
}

# Module flow: rename keeps results current; changed dates stay pending.
channels <- reactiveVal(list(CH = cfg))
config <- reactiveVal(settings("Last52w"))
testServer(mod_process_server, args = list(
  data = reactiveVal(list(all_rags = rae, all_rags_indexed = build_indexed_rae(rae),
                          analytical = analytical, dates_df = data.frame(Period = periods),
                          data_signature = data_signature(rae))),
  config = config, channels = channels,
  update_merges = function(nm, merges) {
    current <- isolate(channels()); current[[nm]]$saved_merges <- merges; channels(current)
  }), {
  session$setInputs(channel_select = "CH", period_filter = "focus", btn_one = 1)
  splits <- paste0("Google Clicks_", c("A", "B"), "_Last52w")
  apply_splits_aggregation_plan(data.frame(
    VariableSplit = splits, SAP = "Google Clicks_AB_Last52w"))
  session$flushReact()
  before <- colSums(Filter(is.numeric, results_store$CH$rag))
  module <- session$getReturned()
  stopifnot(length(stale_names()) == 0L, current_total_check("CH")$status == "ok")

  change <- function(old, new, start = periods[5]) {
    captured <- module$capture_current()
    module$relabel_results(old, new)
    state <- channels()
    state$CH$saved_merges <- relabel_sap_entries(state$CH$saved_merges, old, new,
                                                 cfg_metric_keywords(cfg))
    channels(state)
    config(settings(new, start))
    module$mark_captured_current(captured)
    session$flushReact()
  }
  change("Last52w", "2026Q3")
  stopifnot(length(stale_names()) == 0L, current_total_check("CH")$status == "ok",
            "Google Clicks_AB_2026Q3" %in% current_model_data()$VariableSplit,
            !any(grepl("_Last52w$", current_model_data()$VariableSplit) &
                   !grepl("Promo", current_model_data()$VariableSplit)),
            identical(unname(before), unname(colSums(Filter(is.numeric, results_store$CH$rag)))))
  renamed <- results_store$CH$rag
  session$setInputs(btn_undo = 1)
  stopifnot(all(c("Google Clicks_A_2026Q3", "Google Clicks_B_2026Q3") %in%
                  names(results_store$CH$rag)))
  apply_splits_aggregation_plan(data.frame(
    VariableSplit = sub("Last52w", "2026Q3", splits), SAP = "Google Clicks_AB_2026Q3"))
  session$setInputs(btn_one = 2)
  session$flushReact()
  stopifnot(isTRUE(all.equal(renamed[sort(names(renamed))],
                             results_store$CH$rag[sort(names(renamed))],
                             check.attributes = FALSE)))

  # A result that was already pending is renamed but not marked as current.
  config(settings("2026Q3", periods[4]))
  session$flushReact()
  stopifnot(identical(stale_names(), "CH"))
  change("2026Q3", "2026Q4", periods[4])
  stopifnot(identical(stale_names(), "CH"),
            "Google Clicks_AB_2026Q4" %in% names(results_store$CH$rag))
})

plan <- plan_update_label_change(
  list(CH = c(cfg, list(saved_merges = c(sap("Last52w"), list(list(new_name = "V_Custom")))))),
  list(), "Last52w", "2026Q3")
stopifnot(plan$n_sap == 3L, identical(plan$unlabeled, "V_Custom"), !nzchar(plan$problem))

cat("UPDATE_LABEL_CHANGE_OK\n")
