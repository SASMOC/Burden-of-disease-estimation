# =============================================================================
# run_bod.R  -  THE ONE SCRIPT TO RUN
# =============================================================================
#   source("run_bod.R")
#
# 1. New KHIS Tracker extracts: drop them into  incoming/  (.csv, .csv.gz, .rds,
#    .parquet). Raw exports are cleaned with R/03_clean_data.R; files that already
#    have Final_Code are used as they are. Records are de-duplicated on Event
#    (a re-sent record replaces the earlier one).
# 2. Every other source: replace the file at the path listed in SOURCES below.
# 3. The script detects what changed since the last successful run. If nothing
#    changed it just opens the dashboard; otherwise it recomputes every condition
#    (all methods, all metrics) and rebuilds dashboard/index.html.
#
# Settings: set before sourcing if needed
#   BOD_BAYES_MODE <- "update"  refit Bayesian only where inputs changed (default;
#                               a new estimation year changes every input: hours)
#   BOD_BAYES_MODE <- "cache"   no refitting (minutes); stale or missing fits fall
#                               back to the classical consensus at county level
#   BOD_FORCE <- TRUE           rebuild even if nothing changed
# =============================================================================

if (!file.exists("run_bod.R")) stop("Set the working directory to the project folder first.")
if (!exists("BOD_BAYES_MODE")) BOD_BAYES_MODE <- "update"
if (!exists("BOD_FORCE")) BOD_FORCE <- FALSE
options(bod.workers = getOption("bod.workers", 3))     # 8 GB machine: keep low

# only one run at a time (two runs would overwrite each other's caches)
LOCK <- "Cache/run.lock"
if (file.exists(LOCK)) {
  other <- suppressWarnings(as.integer(readLines(LOCK, n = 1, warn = FALSE)))
  if (isTRUE(other != Sys.getpid()) && length(system2("ps", c("-p", other, "-o", "pid="), stdout = TRUE, stderr = FALSE)))
    stop("Another BoD run is in progress (process ", other, "). Wait for it to finish; see Outputs/bod_full_run.log.")
}
writeLines(as.character(Sys.getpid()), LOCK)

SOURCES <- c(
  "SHA claims"                 = "claims data /SHA3.parquet",
  "Service utilisation"        = "Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx",
  "TB notifications (KHIS)"    = "TB_data_khis aggregate.csv",
  "HIV programme"              = "HIV_data/county_hiv_burden.csv",
  "TIBU TB register"           = "DSTB_Register_20260219_No_Patient_Name.xlsx",
  "Triangulation national figures" = "config/triangulation_anchors.csv",
  "Programme aggregate sources" = "config/programme_sources.csv",
  "KHIS aggregates (malaria etc.)" = "khis_aggregates.csv",
  "KHIS county summary (asthma, diabetes, hypertension)" = "diabetes_htn/county-summary-data.csv",
  "KHIS epilepsy aggregate" = "Data for analysis HBTAP/Epilepsy.csv",
  "Raise-only sources list"    = "config/floor_sources.csv",
  "Excluded figures list"      = "config/triangulation_exclusions.csv",
  "SHA renal claims report"    = "claims data /SHA-16_Renal_by_Intervention_County_Year_Gender_Age.xlsx",
  "SHA surgical claims report" = "claims data /SHA-19_Surgical_by_Intervention_County_Year_Gender_Age_data.xlsx",
  "KHIS cancer aggregate"      = "Cancer_types reported_KHIS_aggregate.xls",
  "KNBS deaths by cause"       = "Causes of death in kenya.csv",
  "KNBS completeness"          = "Cache/knbs_county_completeness_2024.rds",
  "Vital statistics deaths"    = "deaths_crvs.rds",
  "IHME GBD estimates"         = "merged_gbd_data.csv",
  "IHME GBD cancers"           = "IHME_GBD_cancer_deaths_Kenya_2021.xlsx",
  "KNBS cause map"             = "config/knbs_cause_map.csv",
  "Official deaths, national"  = "config/knbs_deaths_national.csv",
  "Official deaths by county"  = "config/knbs_registered_deaths_county.csv",
  "KDHS 2022 covariates"       = "SAE/Kenya_Admin_1_cov_template.csv",
  "mini-KDHS 2025-26"          = "khis-vs-mkdhs-comparison/MKDHS_2025-26_appendixB_all_indicators.csv",
  "Facility weights"          = "Data for analysis HBTAP/Burden of Disease Analysis - facilityweights.csv",
  "MOH 718 reporting rate"    = "MOH 718 reporting rate.csv",
  "KNBS projected population" = "config/knbs_population_projection.csv",
  "2019 census"               = "config/census2019_county_age_sex.csv",
  "Disability weights"         = "config/disability_weights.csv",
  "GBD crosswalk"              = "config/gbd2023_causes.csv",
  "Official GBD hierarchy"     = "config/gbd2023_cause_hierarchy_official.csv",
  "Facility register"          = "Geocodes_AllHealthFacilitiesInKenya.xlsx")

MANIFEST <- "Cache/run_manifest.rds"
INBOX <- "incoming"; dir.create(INBOX, showWarnings = FALSE)
man <- if (file.exists(MANIFEST)) readRDS(MANIFEST) else list(files = character(0), sources = character(0))

# file signature = size + modification time (fast even for multi-GB parquet)
sig <- function(p) vapply(p, function(f) if (file.exists(f)) paste(file.size(f), as.numeric(file.mtime(f))) else "missing", "")

inbox <- list.files(INBOX, pattern = "\\.(csv|csv\\.gz|rds|parquet)$", ignore.case = TRUE, full.names = TRUE)
inbox <- inbox[order(file.mtime(inbox))]
inbox_sig <- setNames(sig(inbox), basename(inbox))
new_files <- inbox[!paste(basename(inbox), inbox_sig) %in% paste(names(man$files), man$files)]

src_sig <- setNames(sig(SOURCES), names(SOURCES))
changed <- names(SOURCES)[is.na(man$sources[names(SOURCES)]) | man$sources[names(SOURCES)] != src_sig]
code_files <- c("BoD_integrated_dashboard.R", "R/11_flow_figures.R", "R/12_profile_data.R", "R/13_detail_table.R", "R/14_triangulate_floor.R", "R/15_ihme.R", "R/16_programme_sources.R", "R/17_analyzed_export.R", "R/18_forecast_2035.R", "R/19_burden_workbook.R", "R/22_forecast_intervals.R", "R/23_hiv_on_art.R", "R/25_codem_deaths.R", "R/26_align_methods.R", "PLWHIV-data.csv", "config/icd11_name_overrides.csv", "config/sex_specific_conditions.csv", "R/10_auto_update_bod.R", "dashboard/bod_dashboard_template.html")
code_sig <- setNames(sig(code_files), code_files)
code_changed <- !identical(code_sig, man$code)

cat("---- BoD update check ----\n")
cat("New tracker files   :", if (length(new_files)) paste(basename(new_files), collapse = ", ") else "none", "\n")
cat("Changed sources     :", if (length(changed)) paste(changed, collapse = "; ") else "none", "\n")
if (any(src_sig == "missing")) cat("Not found (skipped) :", paste(names(SOURCES)[src_sig == "missing"], collapse = "; "), "\n")

tryCatch({
if (!BOD_FORCE && !length(new_files) && !length(changed) && !code_changed && file.exists("dashboard/index.html")) {
  cat("Nothing changed. Dashboard is up to date.\n")
  if (interactive()) utils::browseURL("dashboard/index.html")
} else {
  # ---- read, check and clean the new tracker extracts -------------------------
  read_one <- function(f) {
    x <- if (grepl("\\.rds$", f, TRUE)) readRDS(f) else
      if (grepl("\\.parquet$", f, TRUE)) as.data.frame(arrow::read_parquet(f)) else
        as.data.frame(vroom::vroom(f, show_col_types = FALSE))
    if (!"Final_Code" %in% names(x)) {                       # raw KHIS Tracker export
      if (!"M&MCCoD  Reporting Mode" %in% names(x))
        stop(basename(f), " is not a KHIS Tracker M&M extract (no Final_Code and no 'M&MCCoD  Reporting Mode').")
      cat("Cleaning raw extract:", basename(f), "\n")
      if (!exists("clean_mortality_data")) source("R/03_clean_data.R")
      if (!exists("ref_bod")) ref_bod <<- load_reference_data()
      num <- grep("Time interval from onset to death|^M&MCCoD Age$", names(x), value = TRUE)
      num <- num[!grepl("type", num)]                        # file readers may guess these as text
      x[num] <- lapply(x[num], function(v) suppressWarnings(as.numeric(v)))
      x <- clean_mortality_data(x, icd_11_ref = ref_bod$icd_11)
    }
    lean <- c("Event", "Final_Code", "Year", "DateTime", "mode", "county", "keph_level_name")
    need <- if ("Organisation unit code" %in% names(x))
      c("Event", "Final_Code", "Year", "DateTime", "gender", "Age years categorical", "M&MCCoD  Reporting Mode") else lean
    miss <- setdiff(need, names(x))
    if (length(miss)) stop(basename(f), " lacks required columns: ", paste(miss, collapse = ", "))
    cat(sprintf("  %s: %s records, years %s\n", basename(f), format(nrow(x), big.mark = ","),
                paste(range(x$Year, na.rm = TRUE), collapse = "-")))
    x
  }
  new_data <- NULL
  if (length(new_files)) {
    suppressMessages({ library(tidyverse); library(vroom) })
    source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R")
    parts <- lapply(rev(new_files), read_one)                # newest first wins on duplicate Event
    new_data <- dplyr::bind_rows(parts)
    if ("Event" %in% names(new_data)) new_data <- dplyr::distinct(new_data, Event, .keep_all = TRUE)
  }
  if (!file.exists("Cache/bod_store.rds") && is.null(new_data)) new_data <- readRDS("Cache/dfs_df_clean.rds")
  if (!is.null(new_data) && file.exists("Cache/bod_store.rds"))
    file.copy("Cache/bod_store.rds", "Cache/bod_store_previous.rds", overwrite = TRUE)   # one-step undo

  CFG_OVERRIDE <- list(new_data = new_data, workers = getOption("bod.workers"),
                       bayes = if (identical(BOD_BAYES_MODE, "cache")) "cache" else "full")
  source("BoD_integrated_dashboard.R")                       # errors stop here: manifest not updated
  # prepared explorer tables for the Shiny app (Outputs/explorer): the hosted app reads these
  # instead of the whole detailed table, which ran it out of memory
  local({ APP_DIR <- "shiny_app"; source("shiny_app/loader.R", local = TRUE); source("shiny_app/explorer.R", local = TRUE); ex_write_cache() })

  saveRDS(list(files = inbox_sig, sources = setNames(sig(SOURCES), names(SOURCES)),
               code = setNames(sig(code_files), code_files), run = Sys.time()), MANIFEST)
  cat("Update complete. All-condition tables:\n",
      " Outputs/bod_condition_national_all_metrics.csv\n",
      " Outputs/bod_condition_county_all_metrics.parquet\n",
      " Outputs/bod_detail_county_year_age_sex.parquet  (confidential: small cells)\n")
}
}, finally = unlink(LOCK))        # release the lock even if the run fails
