# =============================================================================
# master_cleaning.R — Master entry point
# Source THIS file at the top of any disease-specific analysis script.
# =============================================================================

# Folder containing modular scripts
R_DIR <- "R"

# Source in strict order ------------------------------------------------------
source(file.path(R_DIR, "00_setup.R"))
source(file.path(R_DIR, "01_helpers.R"))
source(file.path(R_DIR, "02_load_data.R"))
source(file.path(R_DIR, "03_clean_data.R"))
source(file.path(R_DIR, "04_load_reference.R"))
source(file.path(R_DIR, "05_bod_methods.R"))

# Caching: skip re-load if dfs_df already exists in the session ---------------
USE_CACHE <- TRUE
CACHE_FILE <- "Cache/dfs_df_clean.rds"

if (!dir.exists("Cache")) dir.create("Cache")

if (USE_CACHE && file.exists(CACHE_FILE)) {
  cat("[master] Loading cached clean dataset...\n")
  dfs_df <- readRDS(CACHE_FILE)
  ref    <- load_reference_data()
} else {
  cat("[master] Building clean dataset from raw...\n")
  ref       <- load_reference_data()
  raw_data  <- load_raw_mm_data()
  dfs_df    <- clean_mortality_data(raw_data, icd_11_ref = ref$icd_11)|>
    mutate(
      duration_days=case_when(
        is.na(duration_a)~coalesce(  duration_b,duration_c,duration_stay_in_hospital),TRUE~duration_a
      ),
      duration_year=duration_days/365.25,
      age_category1=case_when(`Age years`<13~"below 13 years (child)",TRUE~" Above 12 years (Adult)"),
      age_category2=case_when(`Age years`<18~"below 18 years",TRUE~"Adults"),
    )|>
    dplyr::select(-`M&MCCoD  Client Identification Number`,
                  -`MCCOD Surname`,
                  -`MCOOD Other name`
                  )
  
  # saveRDS(dfs_df, CACHE_FILE)
  # cat("[master] Cached to:", CACHE_FILE, "\n")
}

# Expose reference objects to the global environment --------------------------
facilities_df <- ref$facilities_df
icd_11        <- ref$icd_11
population    <- ref$population
moh_718_rate  <- ref$moh_718_rate
weightings    <- ref$weightings
pop_lookup    <- ref$pop_lookup

cat("\n[master] ✅ Cleaning pipeline complete. Objects available:\n")
cat("  - dfs_df          (cleaned M&M dataset)\n")
cat("  - facilities_df   (facility metadata)\n")
cat("  - icd_11          (ICD-11 hierarchy)\n")
cat("  - population      (population + life expectancy)\n")
cat("  - moh_718_rate    (MOH 718 reporting rate)\n")
cat("  - weightings      (facility weighting table)\n")
cat("  - pop_lookup      (standardised population lookup)\n\n")
# saveRDS(
#   dfs_df |> select(-c(`M&MCCoD Client Identification Number`,`MCCOD Surname`,`MCOOD Other name`)),
#   "khis_tracker.rds",
#   compress = "xz"   # better compression than default gzip
# )
# names(  dfs_df)
