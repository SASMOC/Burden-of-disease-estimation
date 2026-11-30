# Pre-fit the Bayesian models (fills Surgical_BoD/cache/bayes) without running the rest of the pipeline.
for (f in c("00_config.R", "01_inputs.R", "02_dw_lookup.R", "03_six_methods.R", "04_bayesian.R", "12_package.R"))
  source(file.path("Surgical_BoD", "R", f))
if ("--conditions" %in% commandArgs(trailingOnly = TRUE)) CFG$condition_level <- TRUE
inp <- load_inputs(); dw <- build_dw_lookup(inp); grp <- build_groups(inp, dw)
invisible(run_bayesian(inp, grp)); cat("BAYES FIT DONE\n")
