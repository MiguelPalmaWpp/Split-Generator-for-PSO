# Rules behind the "Next" buttons: what blocks each tab and what does not.
options(pso.async.enabled = FALSE)
source("global.R")
none <- function(x) stopifnot(length(x) == 0L)
has <- function(x, text) stopifnot(length(x) >= 1L, any(grepl(text, x, fixed = TRUE)))
setup <- function(...) {
  args <- utils::modifyList(list(
    files_ready = TRUE, validation_status = "green", media_ready = TRUE,
    qa = list(status = "passed", blocked = 0L, errors = 0L, missing = 0L), qa_current = TRUE
  ), list(...))
  do.call(setup_step_missing, args)
}

none(setup())
none(setup(validation_status = "yellow"))
none(setup(qa = list(status = "passed", missing = 2L)))
has(setup(files_ready = FALSE, missing_files = c("VOF Metadata", "ModelDetails")),
    "VOF Metadata, ModelDetails")
has(setup(media_ready = FALSE), "Media Variable Index")
has(setup(qa_current = FALSE), "source totals")
has(setup(qa = list(status = "blocked", blocked = 2L, errors = 1L)), "3 channel(s)")
has(setup(validation_status = "red"), "marked in red")
has(setup(period_ready = FALSE), "dates")
has(setup(label_problem = update_label_problem("2026_Q3")), "Update Label")

has(channels_step_missing(character(0)), "Add the channels")
has(channels_step_missing(c("A", "B"), "B"), "1 channel(s): B.")
has(channels_step_missing(letters, letters), "a, b, c and 23 more")
none(channels_step_missing(c("A", "B")))

has(process_step_missing(0L), "Channels tab")
has(process_step_missing(2L, running = TRUE), "Wait")
has(process_step_missing(2L, pending = "A"), "Process 1 channel(s): A.")
has(process_step_missing(2L, stale = "B"), "Reprocess 1 channel(s)")
stopifnot(length(process_step_missing(2L, pending = "A", failed = "A")) == 1L)
none(process_step_missing(2L))

cat("Tab steps: PASS\n")
