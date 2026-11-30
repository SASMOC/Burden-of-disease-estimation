# =============================================================================
# watch_bod.R  -  update the dashboard automatically when data changes
# =============================================================================
# Run in a Terminal from the project folder and leave it open:
#     caffeinate -i Rscript watch_bod.R          (full: refits changed Bayesian models)
#     caffeinate -i Rscript watch_bod.R cache    (quick: no Bayesian refitting)
# Stop with Ctrl-C. Every few minutes it runs run_bod.R in a fresh R process,
# which rebuilds only if a file in incoming/ or a listed source has changed.
# A file must be unchanged for one minute first, so half-copied files are skipped.
# =============================================================================
if (!file.exists("run_bod.R")) stop("Start this from the project folder.")
args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args) && args[1] == "cache") "cache" else "update"
every_min <- 5
dir.create("incoming", showWarnings = FALSE)
cat("Watching for new data every", every_min, "minutes (Bayesian mode:", mode, "). Ctrl-C to stop.\n")
repeat {
  inbox <- list.files("incoming", full.names = TRUE)
  settling <- length(inbox) && any(difftime(Sys.time(), file.mtime(inbox), units = "secs") < 60, na.rm = TRUE)
  if (!settling) {
    expr <- sprintf('BOD_BAYES_MODE <- "%s"; source("run_bod.R")', mode)
    out <- suppressWarnings(system2("Rscript", c("-e", shQuote(expr)), stdout = TRUE, stderr = TRUE))
    status <- attr(out, "status")
    if (!is.null(status)) cat(format(Sys.time()), "| run did not complete:\n", paste(tail(out, 8), collapse = "\n"), "\n") else
      if (any(grepl("Update complete", out))) cat(format(Sys.time()), "| dashboard updated\n")
  }
  Sys.sleep(every_min * 60)
}
