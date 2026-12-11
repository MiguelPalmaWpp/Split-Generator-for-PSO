# Optional local-data smoke and timing check; private datasets are not in git.
source("global.R")
on.exit(shutdown_pso_async(), add = TRUE)

cases <- list(
  "Cartier Jewelry" = c(
    main = "RAE Datafile - ST 1.csv",
    analytical = "AnalyticalDataset 7.RData",
    vof = "261112222254 - VOF Metadata.csv",
    details = "ModelDetails 1.csv"
  ),
  "UPS US" = c(
    main = "RAE Datafile.csv",
    analytical = "AnalyticalDataset.RData",
    vof = "261112222724 - VOF Metadata.csv",
    details = "ModelDetails.csv"
  )
)

for (case in names(cases)) {
  paths <- file.path("Data Testing", case, cases[[case]])
  names(paths) <- names(cases[[case]])
  if (!all(file.exists(paths))) next
  upload <- function(path) data.frame(
    name = basename(path), size = file.info(path)$size,
    type = "application/octet-stream", datapath = path
  )
  began <- Sys.time()
  shiny::testServer(mod_setup_server, args = list(
    performance_cache = new_performance_cache()
  ), {
    session$setInputs(file_main = upload(paths[["main"]]))
    session$setInputs(file_analytical = upload(paths[["analytical"]]))
    session$setInputs(file_vof = upload(paths[["vof"]]))
    session$setInputs(file_details = upload(paths[["details"]]))
    session$flushReact()
    returned <- session$getReturned()
    stopifnot(!is.null(returned$media_index()),
              returned$source_qa()$status %in% c("passed", "blocked"))
    qa <- returned$source_qa()
    cat(case, ": ", qa$total, " channels, ", qa$passed, " passed, ",
        qa$blocked, " mismatched, ", qa$errors, " errors; QA ",
        round(qa$elapsed_seconds, 2), "s; total ",
        round(as.numeric(difftime(Sys.time(), began, units = "secs")), 2),
        "s\n", sep = "")
    if (qa$errors) {
      errors <- Filter(function(x) identical(x$status, "error"), qa$checks)
      cat("First errors: ", paste(vapply(utils::head(errors, 3L),
        function(x) paste0(x$channel, ": ", x$summary$message), character(1)),
        collapse = " | "), "\n", sep = "")
    }
    elapsed <- sort(vapply(qa$checks, function(x) x$elapsed_seconds, numeric(1)),
                    decreasing = TRUE)
    cat("Slowest channels: ", paste(names(utils::head(elapsed, 3L)),
                                   round(utils::head(elapsed, 3L), 2),
                                   collapse = " | "), "\n", sep = "")
  })
}
