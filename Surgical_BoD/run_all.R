# =============================================================================
# SURGICAL BURDEN OF DISEASE PIPELINE - run everything
# =============================================================================
# From the condition mapping in exploded_surgeries_per_patient.xlsx
# ('unique_interventions': Condition, ICD-11, Description, Population in need,
# Target population) to national and county burden of disease:
#   cases (target population), deaths, YLD, YLL, DALYs and rates per 100,000
#   for two outcomes - morbidity (cases) and mortality (deaths) - by sex, age,
#   county (location) and year, under seven methods: Unadjusted, M1, M2, M3,
#   M1b, M5 and the Bayesian hierarchical model (INLA BYM2), with triangulation;
#   compared with SHA claims; plus the facility attendance/geography profile.
#
# Run from the project root:
#   Rscript Surgical_BoD/run_all.R                 # full run
#   Rscript Surgical_BoD/run_all.R --no-bayes      # skip the Bayesian model
#   Rscript Surgical_BoD/run_all.R --no-workbook   # do not update the source workbook
#   Rscript Surgical_BoD/run_all.R --rebuild       # rebuild tracker subset from raw cache
#   Rscript Surgical_BoD/run_all.R --workbook-only # recompute, update unique_interventions, skip output files
#   Rscript Surgical_BoD/run_all.R --package       # selected surgical package (Google Sheet,
#                                                  #   human ICD-11 codes) -> Outputs/Surgical_Package_BoD_<date>
#
# Edit Surgical_BoD/inputs/condition_dw_lookup.csv to change the GBD health
# state or duration assigned to a condition, then re-run.
# =============================================================================

# Never connect to XQuartz: some package loaded by the project setup initialises Tk, and when XQuartz quits
# (it does when idle) the whole R process exits ("X connection ... broken"), killing long runs.
Sys.setenv(DISPLAY = "")
t_start <- Sys.time()
args <- commandArgs(trailingOnly = TRUE)
PIPE_DIR <- "Surgical_BoD"
if (!dir.exists(PIPE_DIR)) stop("Run from the project root (folder containing Surgical_BoD/).")

for (f in c("00_config.R", "01_inputs.R", "02_dw_lookup.R", "03_six_methods.R",
            "04_bayesian.R", "05_bod.R", "06_attendance.R", "07_outputs.R",
            "08_update_workbook.R", "09_compare_claims.R", "10_notes.R", "11_claims_cross.R", "12_package.R")) {
  source(file.path(PIPE_DIR, "R", f))
}

log_step("1/8 Inputs")
inp <- load_inputs(rebuild = "--rebuild" %in% args)

log_step("2/8 Disability weights")
dw <- build_dw_lookup(inp)

log_step("3/8 Groups (interventions, specialties, all conditions)")
grp <- build_groups(inp, dw)

log_step("4/8 Six methods (national + county)")
six <- run_six_methods(inp, grp)

log_step("5/8 Bayesian INLA BYM2 (national + county)")
bay <- if (CFG$run_bayes && !("--no-bayes" %in% args)) run_bayesian(inp, grp) else NULL

log_step("6/8 Burden of disease")
claims <- claims_long(inp, grp)
if (nzchar(Sys.getenv("DEBUG_SAVE"))) saveRDS(claims, file.path(CFG$cache_dir, "debug_claims.rds"))
bod <- compute_bod(inp, grp, six, bay, dw, claims)

log_step("7/8 Facility attendance + outputs")
att <- run_attendance(inp, grp)
if (nzchar(Sys.getenv("DEBUG_SAVE"))) arrow::write_parquet(bod$long |> filter(level %in% c("national", "sex")), file.path(CFG$cache_dir, "debug_long_nat.parquet"))
if (!("--workbook-only" %in% args)) {
  cross <- write_cross(inp, grp, six, bay)
  files <- write_outputs(inp, grp, dw, bod, att, cross)
  cmp <- compare_with_claims(inp, grp, bod, att)
}
if (PROFILE == "package") { write_package_validation(); pkg_claims <- write_package_claims(inp, grp, bod) }

if (CFG$update_workbook && !("--no-workbook" %in% args)) {
  log_step("8/8 Update unique_interventions sheet")
  update_source_workbook(inp, bod, att)
}

log_step(sprintf("Done in %.1f min. Outputs in %s",
                 as.numeric(difftime(Sys.time(), t_start, units = "mins")), CFG$out_dir))
