# Reporting period: stored in Splits Metadata, read back, and applied by Setup
# even while its inputs are not on screen.
options(pso.async.enabled = FALSE)
source("global.R")

weeks <- seq(as.Date("2024-01-03"), by = 7, length.out = 60)
channel <- list(A = list(model_variable = "A", split_columns = "VariableName"))
round_trip <- function(config) {
  file <- tempfile(fileext = ".csv")
  readr::write_csv(export_splits_metadata_csv(channel, config), file, na = "")
  rows <- read_channel_config_file(file)
  metadata_report_period(rows[rows$Type == "Config", ], metadata_update_labels(rows, rows[0, ]))
}
stopifnot(
  identical(report_period_dates("last52", weeks), list(start = weeks[[9]], end = weeks[[60]])),
  identical(report_period_dates("last13", weeks)$start, weeks[[48]]),
  identical(report_period_dates("last52", weeks[1:5])$start, weeks[[1]]),
  identical(report_period_dates("all", rev(weeks)), list(start = weeks[[1]], end = weeks[[60]])),
  is.null(report_period_dates("last52", NULL)),
  is.null(report_period_dates("custom", weeks)),
  identical(round_trip(list(update_label = "Q3", period_preset = "custom",
                            start_report_date = weeks[[4]], end_report_date = weeks[[20]])),
            list(preset = "custom", start = weeks[[4]], end = weeks[[20]])),
  identical(round_trip(list(update_label = "Q3", period_preset = "last13",
                            start_report_date = weeks[[48]], end_report_date = weeks[[60]])),
            list(preset = "last13")),
  identical(round_trip(list(update_label = "", period_preset = "all")), list(preset = "all")),
  # Files without period columns
  identical(metadata_report_period(data.frame(a = 1), "Last52w"), list(preset = "last52")),
  identical(metadata_report_period(data.frame(a = 1), "Last 13w"), list(preset = "last13")),
  is.null(metadata_report_period(data.frame(a = 1), "2026Q3")),
  is.null(metadata_report_period(data.frame(a = 1), character(0))),
  is.null(metadata_report_period(data.frame(ReportPeriod = "custom", ReportStart = "1/3/2024",
                                            ReportEnd = "2/3/2024"), "Q3")),
  report_period_in_data(list(preset = "custom", start = weeks[[1]], end = weeks[[2]]), weeks),
  !report_period_in_data(list(preset = "custom", start = weeks[[1]] - 99,
                              end = weeks[[1]] - 9), weeks)
)

shiny::testServer(mod_setup_server, args = list(performance_cache = new_performance_cache()), {
  out <- session$getReturned()
  same <- function(preset, start, end, label) {
    cfg <- out$config()
    stopifnot(identical(cfg$period_preset, preset), cfg$start_report_date == start,
              cfg$end_report_date == end, identical(cfg$update_label, label))
  }
  session$setInputs(app_mode = "build", period_preset = "last52", update_label = "Last52w")
  rv$dates_df <- data.frame(Period = weeks)
  session$flushReact()
  same("last52", weeks[[9]], weeks[[60]], "Last52w")

  out$set_label_lock(TRUE)
  out$set_update_label("Q3", "custom")
  out$set_report_period("custom", weeks[[4]], weeks[[20]])
  same("custom", weeks[[4]], weeks[[20]], "Q3")
  session$flushReact()
  stopifnot(!out$update_label_state()$pending)
  # The browser answers: first the preset, later the dates.
  session$setInputs(period_preset = "custom")
  same("custom", weeks[[4]], weeks[[20]], "Q3")
  session$setInputs(start_report_date = weeks[[4]], end_report_date = weeks[[20]], update_label = "Q3")
  stopifnot(is.null(requested_period()), is.null(requested_label()))
  same("custom", weeks[[4]], weeks[[20]], "Q3")
  # From here the user's own changes rule again.
  session$setInputs(end_report_date = weeks[[30]])
  same("custom", weeks[[4]], weeks[[30]], "Q3")
  session$setInputs(period_preset = "last13")
  same("last13", weeks[[48]], weeks[[60]], "Q3")
})

cat("Report period: PASS\n")
