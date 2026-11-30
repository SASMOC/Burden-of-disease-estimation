# =============================================================================
# Burden of disease for the 51 interventions of 'All Surgical Procedures'
# (Google Sheet 1GeHryEuM4T0uXDKMe65xHlccG9cepOJ6; the 51 rows of 'Combined Surgeries'):
# 20 specialized + 31 major surgeries, conditions and ICD-11 codes as entered in the sheet.
# =============================================================================
# Same pipeline as run_all.R (--package profile): six tracker-weighting methods
# (Unadjusted, M1, M2, M3, M1b, M5) + the Bayesian BYM2 model, per intervention and
# per ICD-11 code, by county, year, sex and age; KHIS aggregate is added afterwards
# by Surgical_BoD/gs4_populations.R (overall / in need / target population).
#
# Run from the project root:   Rscript Surgical_BoD/run_gs4.R --package
#                              (add --no-bayes to skip the Bayesian model)
# =============================================================================
Sys.setenv(DISPLAY = "")
t_start <- Sys.time()
args <- commandArgs(trailingOnly = TRUE)
if (!"--package" %in% args) stop("Run with --package (selects the package profile)")
PIPE_DIR <- "Surgical_BoD"
GS4_ID   <- "1GeHryEuM4T0uXDKMe65xHlccG9cepOJ6"
GS4_FILE <- file.path(PIPE_DIR, "cache", "gs4_sheet.xlsx")

for (f in c("00_config.R", "01_inputs.R", "02_dw_lookup.R", "03_six_methods.R",
            "04_bayesian.R", "05_bod.R", "06_attendance.R", "07_outputs.R",
            "08_update_workbook.R", "09_compare_claims.R", "10_notes.R", "11_claims_cross.R", "12_package.R")) {
  source(file.path(PIPE_DIR, "R", f))
}

# own inputs / cache keys / output folder, so the earlier package run is untouched
CFG$tag       <- "_gs4"
CFG$input_dir <- file.path(PIPE_DIR, "inputs_gs4")
CFG$out_dir   <- file.path("Outputs", paste0("Surgical_GS4_BoD_", format(Sys.Date(), "%Y%m%d")))
CFG$update_workbook <- FALSE
# GBD health state for 'osteoarthritis of knee' (no rule matched the sheet wording)
DW_RULES <- bind_rows(tibble(on = "head", pattern = "osteoarthritis of knee", health_state = "Musculoskeletal problems, lower limbs, moderate"), DW_RULES)
dir.create(CFG$out_dir, showWarnings = FALSE, recursive = TRUE)

# ---- first four rows of 'All Surgical Procedures' ---------------------------
tmp <- tempfile(fileext = ".xlsx")
ok <- tryCatch({ download.file(sprintf("https://docs.google.com/spreadsheets/d/%s/export?format=xlsx", GS4_ID),
                               tmp, mode = "wb", quiet = TRUE, method = "libcurl"); length(readxl::excel_sheets(tmp)) > 0 },
               error = function(e) FALSE, warning = function(w) FALSE)
if (ok) file.copy(tmp, GS4_FILE, overwrite = TRUE) else if (!file.exists(GS4_FILE)) stop("Cannot download the Google Sheet")
cat("  Google Sheet:", if (ok) "downloaded" else "cached copy", "\n")

PKG_ROWS_FUN <- function() {
  x <- read_excel(GS4_FILE, sheet = "All Surgical Procedures", col_types = "text", .name_repair = "minimal")
  nm <- str_squish(names(x))
  col <- function(p) x[[which(str_detect(nm, regex(p, TRUE)))[1]]]
  rows <- tibble(intervention = str_squish(col("^intervention name$")), specialty = col("^specialty$"),
                 complexity = col("^complexity$"), condition_human = str_squish(col("^indication")),
                 code_text = col("^icd")) |>
    filter(!is.na(specialty), !is.na(code_text))                           # the 51 interventions with ICD-11 codes
  sp <- bind_rows(lapply(c("Specialized Surgeries", "Major Surgeries"), function(tb)
    read_excel(GS4_FILE, sheet = tb, .name_repair = "minimal") |>
      transmute(intervention = str_squish(intervention_name), sha_surgeries = as.numeric(number_of_surgeries),
                sha_episodes = as.numeric(number_of_patient_episodes), sha_households = as.numeric(number_of_households),
                sha_budget_kes = as.numeric(total_budget_impact_kes)))) |> distinct(intervention, .keep_all = TRUE)
  rows |> left_join(sp, by = "intervention") |> mutate(package_tab = "All Surgical Procedures", no = row_number())
}

log_step("1/8 Inputs")
inp <- load_inputs(rebuild = "--rebuild" %in% args)
log_step("2/8 Disability weights");  dw  <- build_dw_lookup(inp)
log_step("3/8 Groups");              grp <- build_groups(inp, dw)
log_step("4/8 Six methods");         six <- run_six_methods(inp, grp)
log_step("5/8 Bayesian INLA BYM2")
bay <- if (CFG$run_bayes && !("--no-bayes" %in% args)) run_bayesian(inp, grp) else NULL
log_step("6/8 Burden of disease")
claims <- claims_long(inp, grp)
bod <- compute_bod(inp, grp, six, bay, dw, claims)
log_step("7/8 Attendance + outputs")
att <- run_attendance(inp, grp)
cross <- write_cross(inp, grp, six, bay)
files <- write_outputs(inp, grp, dw, bod, att, cross)
cmp <- compare_with_claims(inp, grp, bod, att)
write_package_validation(); pkg_claims <- write_package_claims(inp, grp, bod)
saveRDS(list(map = inp$map, groups = grp$groups, long = bod$long |> filter(level %in% c("national", "year", "sex", "age_group", "age_band", "county", "county_year"))),
        file.path(CFG$out_dir, "gs4_bod_long.rds"))
log_step(sprintf("Done in %.1f min. Outputs in %s", as.numeric(difftime(Sys.time(), t_start, units = "mins")), CFG$out_dir))
