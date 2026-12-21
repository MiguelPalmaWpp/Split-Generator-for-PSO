# Central message handling. Every notification of the app goes through
# showNotification() below, which replaces Shiny's version: the message is
# shown in a prominent place, kept in the session history ("Messages" button)
# and written to "Message Log.csv" in the export package.

# Functions whose messages deserve a more precise origin than their tab.
APP_MESSAGE_ORIGINS <- c(
  apply_splits_aggregation_plan = "Process - SAP",
  read_splits_metadata_file = "Splits Metadata import",
  preview_splits_metadata_import = "Splits Metadata import",
  apply_splits_metadata_import = "Splits Metadata import"
)

app_message_text <- function(ui) {
  if (is.null(ui)) return("")
  is_tag <- inherits(ui, c("shiny.tag", "shiny.tag.list", "html"))
  text <- paste(as.character(ui), collapse = " ")
  if (is_tag || is.list(ui)) {
    text <- gsub("<[^>]+>", " ", text)
    for (entity in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""),
                        c("&#39;", "'"), c("&amp;", "&"))) {
      text <- gsub(entity[[1]], entity[[2]], text, fixed = TRUE)
    }
  }
  trimws(gsub("[[:space:]]+", " ", text))
}

# The tab comes from the module namespace; known functions refine it.
app_message_origin <- function(session) {
  callers <- vapply(sys.calls(), function(call) {
    fn <- call[[1]]
    if (is.symbol(fn)) as.character(fn) else if (is.call(fn) && length(fn) == 3L) {
      paste(as.character(fn[[3]]), collapse = "")
    } else ""
  }, character(1))
  known <- intersect(rev(callers), names(APP_MESSAGE_ORIGINS))
  if (length(known)) return(unname(APP_MESSAGE_ORIGINS[[known[[1]]]]))
  module <- sub("-.*$", "", tryCatch(session$ns("x"), error = function(e) ""))
  switch(module, setup = "Setup", channels = "Channels", process = "Process",
         export = "Export", "General")
}

app_message_store <- function(session) {
  if (is.null(session) || !is.environment(session$userData)) return(NULL)
  if (is.null(session$userData$app_messages)) session$userData$app_messages <- list()
  session$userData
}

# Save one message and send it to the browser. `toast = FALSE` only adds it to
# the history (used when another window already shows the same text).
record_app_message <- function(session, text, type = "message", origin = "General",
                               html = NULL, duration = NA_real_, toast = TRUE) {
  store <- app_message_store(session)
  text <- app_message_text(text)
  if (is.null(store) || !nzchar(text)) return(invisible(NULL))
  if (!type %in% c("message", "warning", "error")) type <- "message"
  now <- Sys.time()
  history <- store$app_messages
  last <- if (length(history)) history[[length(history)]] else NULL
  repeated <- !is.null(last) && identical(last$text, text) &&
    as.numeric(difftime(now, last$time, units = "secs")) < 3
  id <- paste0("app-message-", length(history) + !repeated)
  if (!repeated) {
    store$app_messages[[length(history) + 1L]] <- list(
      time = now, origin = origin, type = type, text = text
    )
  }
  tryCatch(session$sendCustomMessage("appMessage", list(
    id = id, time = as.numeric(now) * 1000, origin = origin, type = type,
    text = text, html = html, sticky = is.null(duration),
    toast = isTRUE(toast), record = !repeated
  )), error = function(e) NULL)
  invisible(id)
}

# Same signature as shiny::showNotification(). Display times are decided in
# the browser by type and length, so long messages can always be read; only
# duration = NULL (stay until closed) keeps its meaning. `origin` overrides the
# process name recorded with the message.
showNotification <- function(ui, action = NULL, duration = 5, closeButton = TRUE,
                             id = NULL, type = c("default", "message", "warning", "error"),
                             session = shiny::getDefaultReactiveDomain(),
                             origin = NULL) {
  type <- match.arg(type)
  html <- if (inherits(ui, c("shiny.tag", "shiny.tag.list", "html"))) {
    as.character(ui)
  } else NULL
  record_app_message(session, ui, type, if (is.null(origin)) app_message_origin(session) else origin, html, duration)
}

# Times are written in the analyst's time zone, reported by the browser.
app_message_log <- function(session) {
  store <- app_message_store(session)
  history <- if (is.null(store)) list() else store$app_messages
  zone <- if (is.null(store)) NULL else store$client_timezone
  if (is.null(zone) || !zone %in% OlsonNames()) zone <- Sys.timezone()
  if (is.null(zone) || is.na(zone)) zone <- "UTC"
  field <- function(name) vapply(history, function(x) as.character(x[[name]]), character(1))
  data.frame(
    Time = vapply(history, function(x) format(x$time, "%Y-%m-%d %H:%M:%S", tz = zone),
                  character(1)),
    TimeZone = rep(zone, length(history)),
    Process = field("origin"),
    Type = unname(c(message = "Info", warning = "Warning", error = "Error")[field("type")]),
    Message = field("text"),
    stringsAsFactors = FALSE
  )
}

# Static containers filled by the message center in www/custom.js.
app_messages_button <- function() {
  shiny::tags$button(
    id = "app-messages-open", type = "button",
    class = "btn btn-outline-secondary btn-sm splits-metadata-btn",
    shiny::icon("bell"), "Messages",
    shiny::tags$span(id = "app-messages-count", class = "app-messages-count", hidden = NA)
  )
}

app_messages_ui <- function() {
  tags <- shiny::tags
  shiny::tagList(
    tags$div(id = "app-toasts", class = "app-toasts", `aria-live` = "assertive"),
    tags$div(id = "app-loader", class = "app-loader", role = "status", hidden = NA,
      tags$span(class = "app-loader-spinner"),
      tags$div(class = "app-loader-copy",
        tags$strong(id = "app-loader-title", "Working..."),
        tags$span(id = "app-loader-detail"),
        tags$div(id = "app-loader-track", class = "app-loader-track", hidden = NA,
                 tags$div(id = "app-loader-bar")))),
    tags$div(id = "app-disconnected", class = "app-disconnected", hidden = NA,
      tags$div(class = "app-disconnected-card",
        tags$strong("The app lost its connection"),
        tags$p("It is no longer running. Changes not included in a downloaded ",
               "Splits Metadata or export package were lost."),
        tags$button(type = "button", class = "btn btn-primary",
                    onclick = "window.location.reload();", "Reload app"))),
    tags$div(id = "app-messages-panel", class = "app-messages-panel", hidden = NA,
      tags$div(class = "app-messages-head",
        tags$strong("Messages"),
        tags$select(id = "app-messages-filter", class = "form-select form-select-sm",
          tags$option(value = "all", "All"),
          tags$option(value = "error", "Errors"),
          tags$option(value = "warning", "Warnings"),
          tags$option(value = "message", "Info")),
        tags$button(id = "app-messages-close", type = "button", class = "app-close",
                    `aria-label` = "Close", "\u00d7")),
      tags$div(id = "app-messages-list", class = "app-messages-list"))
  )
}
