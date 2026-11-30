## Shared config -- file paths and output dir used by app.R (+ presentation.R,
## sourced from it) and reviewer_coverage.R. Sourced by both rather than one
## sourcing the other, since reviewer_coverage.R must stay runnable standalone.
CONFIG <- list(
  evidence_file = "evidence-2026-09-02.xlsx",
  scores_file   = "panel-scores-report-2026-09-07.xlsx",
  output_dir    = "outputs",
  report_date   = Sys.Date()
)

dir.create(CONFIG$output_dir, showWarnings = FALSE, recursive = TRUE)
