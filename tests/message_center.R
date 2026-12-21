# Every notification is kept with its origin and time, and exported as a log.
library(shiny)
source("R/utils/message_center.R")
source("R/utils/operation_status.R")

stopifnot(identical(app_message_text("A   B"), "A B"),
          identical(app_message_text(tagList(icon("check"), " A < B & C")), "A < B & C"))

module <- function(id) moduleServer(id, function(input, output, session) {
  apply_splits_aggregation_plan <- function() showNotification("SAP failed", type = "error")
  observeEvent(input$go, {
    showNotification("Check this", type = "warning", duration = NULL)
    showNotification("Check this", type = "warning")
    apply_splits_aggregation_plan()
  })
})
server <- function(input, output, session) {
  status <- new_operation_status(session)
  module("process")
  observeEvent(input$fail, {
    status$start("export-zip", "Export")
    status$fail("ZIP failed")
  })
}
testServer(server, {
  session$userData$client_timezone <- "America/Bogota"
  stopifnot(nrow(app_message_log(session)) == 0L,
            identical(names(app_message_log(session)),
                      c("Time", "TimeZone", "Process", "Type", "Message")))
  session$setInputs(`process-go` = 1)
  session$setInputs(fail = 1)
  log <- app_message_log(session)
  # The immediate repetition is stored once.
  stopifnot(identical(log$Message, c("Check this", "SAP failed", "ZIP failed")),
            identical(log$Type, c("Warning", "Error", "Error")),
            identical(log$Process, c("Process", "Process - SAP", "Export")),
            all(log$TimeZone == "America/Bogota"),
            identical(log$Time[[1]], format(session$userData$app_messages[[1]]$time,
                                            "%Y-%m-%d %H:%M:%S", tz = "America/Bogota")))
})

cat("MESSAGE_CENTER_OK\n")
