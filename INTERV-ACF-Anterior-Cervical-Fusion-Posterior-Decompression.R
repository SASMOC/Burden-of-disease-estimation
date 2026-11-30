# =============================================================================
# CONDITIONS - CERVICAL POPULATION IN NEED AND TARGET POPULATION FOR ANTERIOR CERVICAL FUSION (AO PLATING) / POSTERIOR DECOMPRESSION
# =============================================================================
# Same framework and steps as surgery_spine.R (run separately for this procedure):
#   1. Every supplied code is classified into a clinical group (SPINE_MAP, section 2) with
#        - in-scope fraction ('sp'): share of the code's cases that are in the POPULATION IN NEED
#        - surgical fraction ('su'): share of those with an INDICATION for the procedure
#      each a Beta distribution from a literature-anchored mean and plausible range.
#   2. Burden (cases, deaths, YLL, YLD, DALYs, rates) by EIGHT methods: Unadjusted,
#      M1 Facility, M2 Catchment, M3 Bed capacity, M1b Level 4-6, M5 MOH 718,
#      M6 Bayesian INLA BYM2, M7 Bayesian hierarchical brms - for ALL conditions in the code set,
#      rolled up in a GBD-style hierarchy (sheet Burden_GBD_Hierarchy).
#   3. Full distributions (N_DRAWS per method) propagated into:
#        PART A  OVERALL POPULATION / BURDEN   all codes in the code set (unadjusted records -> adjusted)
#        PART B  POPULATION IN NEED            the in-scope subset (always <= overall)
#        PART C  TARGET POPULATION             the indicated / severe proportion of the population in need
#   4. Cross-checks the target against observed procedures (SHA aggregated utilization) and SHA claims.
# Fractions marked ASSUMPTION are clinical judgements to be confirmed by the clinical reviewers.
# Overall = all spine codes (as surgery_spine.R). SHA: Anterior cervical fusion / posterior decompression 546 (FA82).
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()

required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor",
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork",
  "stringr", "here", "sf", "spdep", "INLA", "brms", "data.table"
)

for (pkg in required_packages) {
  if (!suppressWarnings(require(pkg, character.only = TRUE))) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

options(scipen = 999, digits = 4, stringsAsFactors = FALSE, width = 120,
        dplyr.summarise.inform = FALSE)
set.seed(23)

# CEMA brand palette (project standard for every chart)
colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")

# -----------------------------------------------------------------------------
# 1. SOURCE MASTER CLEANING PIPELINE
# -----------------------------------------------------------------------------

source("master_cleaning.R")
source("R/10_auto_update_bod.R")   # reused helpers: .ckey(), .age_band()

# -----------------------------------------------------------------------------
# 2. CONFIGURATION & CLINICAL CLASSIFICATION (SPINE_MAP)
# -----------------------------------------------------------------------------

INTERVENTION_ID <- "INTERV-ACF-CERVICAL-FUSION"   # TODO: replace with the registered intervention number
YEAR_START <- 2022
YEAR_END   <- 2025
YEARS      <- YEAR_START:YEAR_END
N_DRAWS    <- 1000          # draws per method (full distributions)
MIN_CASES_BAYES  <- 20      # fewer adjusted morbidity cases than this -> family not modelled
MIN_DEATHS_BAYES <- 20      # fewer adjusted deaths than this -> deaths side not modelled
RUN_BRMS   <- TRUE          # M7; set FALSE to skip the (slower) brms hierarchical model

METHODS <- c("Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity",
             "M1b_Level4-6", "M5_MOH718", "M6_INLA_BYM2", "M7_BRMS_HM")
METHOD_LABELS <- c("Unadjusted", "Method 1 (Facility)", "Method 2 (Catchment)",
                   "Method 3 (Bed Capacity)", "Method 1b (Level 4-6)", "Method 5 (MOH 718)",
                   "Method 6 (Bayesian INLA BYM2)", "Method 7 (Bayesian HM, brms)")
names(METHOD_LABELS) <- METHODS


DISEASE_CONFIG <- list(
  label      = "Population in need - overall burden, cervical population in need and target population for anterior cervical fusion (AO plating) / posterior decompression",
  # OVERALL population = every spine code supplied for anterior cervical fusion / posterior decompression (same code set as surgery_spine.R)
  code_pattern = paste0("^(fa8|fa70\\.1|fa70\\.0|8b9|nb52|na22|nd32|",
                        "ka40\\.2|ka45\\.4|na83|nd50|nf2y)"),
  icd11      = "All spine codes: FA70.0, FA70.1, FA80-FA85, FA8Y/Z, 8B90-8B9Z, NA22, NA83, NB52, ND32, ND50, NF2Y, KA40.2, KA45.4",
  rr         = 1.0,
  rr_source  = "No attributable-risk exposure defined (RR = 1, PAF = 0 by construction)",
  year_start = YEAR_START, year_end = YEAR_END,
  dw_source  = paste("GBD 2019 low back pain states used as proxy: moderate 0.054, severe without leg pain 0.272.",
                     "0.272 for nerve-involving degenerative disease, myelopathic conditions and fractures;",
                     "cord-injury weights NOT applied (no cord information in the tracker)")
)

# DEFINITIONS
#   Overall population (Part A burden) = ALL spine codes above.
#   Population in need (Tier 1)        = the CERVICAL share of those codes (sp: lumbar / thoracic / pelvic / non-spinal = 0).
#   Target population (Tier 2 = 3)     = cervical cases with an indication for ACF / posterior decompression (su).
SM <- function(rule, family, group, sp, sp_lo, sp_hi, su, su_lo, su_hi, dw, basis)
  tibble(rule, family, group, sp, sp_lo, sp_hi, su, su_lo, su_hi, dw, basis)

NOT_CERV <- "Outside the cervical procedure (population-in-need fraction 0); retained in the overall burden"
SPINE_MAP <- bind_rows(
  SM("^fa80\\.[13]", "Cervical degenerative disease", "Cervical disc degeneration with prolapse / nerve involvement (FA80.1, FA80.3)",
     1, 1, 1, .26, .15, .40, .272, "Rochester cohort (Radhakrishnan 1994): 26% of cervical radiculopathy had surgery"),
  SM("^fa80\\.[02]", "Cervical degenerative disease", "Cervical disc degeneration without prolapse / nerve involvement (FA80.0, FA80.2)",
     1, 1, 1, .10, .03, .20, .054, "ASSUMPTION - surgery reserved for failed conservative care or progressive myelopathy"),
  SM("^fa80\\.[4-9ab]", "Other spine disease and deformity", "Thoracic / lumbar disc degeneration (FA80.4-FA80.B) - NOT cervical",
     0, 0, 0, 0, 0, 0, .054, NOT_CERV),
  SM("^fa80(\\.[yz])?$", "Cervical degenerative disease", "Intervertebral disc degeneration, level unspecified (FA80, FA80.Y, FA80.Z)",
     .25, .15, .40, .15, .05, .30, .054, "ASSUMPTION - cervical share of unspecified-level disc disease (cervical/lumbar mix)"),
  SM("^fa8[yz]", "Other spine disease and deformity", "Degenerative condition of spine, other / unspecified (FA8Y, FA8Z)",
     .10, .03, .20, .10, .03, .25, .054, "ASSUMPTION - cervical share of non-specific degenerative spine disease"),
  SM("^fa81", "Other spine disease and deformity", "Spondylolysis (FA81) - lumbar",
     0, 0, 0, 0, 0, 0, .054, NOT_CERV),
  SM("^fa82", "Cervical degenerative disease", "Spinal stenosis (FA82) - cervical stenosis / myelopathy share",
     .15, .08, .25, .35, .20, .55, .272, "ASSUMPTION - cervical share of stenosis (lumbar dominates); degenerative cervical myelopathy: moderate-severe disease surgical, mild 26.9% deteriorate to surgery (PMC3786935)"),
  SM("^fa83", "Cervical degenerative disease", "Ossification of spinal ligaments (FA83) - OPLL",
     .60, .40, .80, .40, .20, .60, .272, "OPLL predominantly cervical (East Asian series); symptomatic myelopathy predominantly surgical - ASSUMPTION on proportion"),
  SM("^fa84", "Other spine disease and deformity", "Spondylolisthesis (FA84) - predominantly lumbar",
     .05, .02, .10, .30, .15, .45, .272, "Cervical spondylolisthesis is rare - ASSUMPTION"),
  SM("^fa85", "Other spine disease and deformity", "Spinal endplate defects (FA85)",
     .10, .03, .20, .02, 0, .08, .054, "ASSUMPTION - incidental"),
  SM("^fa70", "Other spine disease and deformity", "Spinal deformity - kyphosis, scoliosis (FA70.0, FA70.1)",
     0, 0, 0, 0, 0, 0, .054, NOT_CERV),
  SM("^8b93\\.7", "Cervical degenerative disease", "Radiculopathy due to neoplastic disease (8B93.7)",
     .20, .10, .35, .30, .15, .50, .272, "ASSUMPTION - decompression for cord compression; oncology pathway competes"),
  SM("^8b93\\.[1-5]", "Cervical degenerative disease", "Radiculopathy - metabolic, radiation, nutritional, toxic (8B93.1-.5)",
     .30, .15, .50, .02, 0, .08, .054, "Cause-directed medical treatment; surgery not indicated"),
  SM("^8b93", "Cervical degenerative disease", "Radiculopathy - compressive / disc / spondylotic / unspecified (8B93, 8B93.0/.6/.8/.Y/.Z)",
     .30, .15, .50, .26, .10, .40, .272, "ASSUMPTION - cervical share of radiculopathy; Rochester 26% surgery for cervical radiculopathy"),
  SM("^8b9[0yz]", "Cervical degenerative disease", "Nerve root or plexus compression / other / unspecified (8B90, 8B9Y, 8B9Z)",
     .12, .05, .25, .15, .05, .30, .054, "Spinal share 46% (8B93 share of 8B91-8B93 in the tracker) x cervical share ~25% - ASSUMPTION"),
  SM("^8b9[1245]", "Other spine disease and deformity", "Brachial / lumbosacral plexus and diabetic radiculoplexus disorders (8B91, 8B92, 8B94, 8B95) - peripheral",
     0, 0, 0, 0, 0, 0, .054, NOT_CERV),
  SM("^na22", "Spine fracture and injury", "Fracture of neck / cervical vertebrae (NA22)",
     1, 1, 1, .35, .20, .50, .272, "ASSUMPTION anchored to AO type B/C (unstable) fractures being surgical; stable fractures collared / halo"),
  SM("^nd50", "Spine fracture and injury", "Fracture of spine, level unspecified (ND50) - cervical share",
     .25, .15, .35, .35, .20, .50, .272, "ASSUMPTION - cervical share of level-unspecified spine fractures; surgical share as NA22"),
  SM("^nd32", "Spine fracture and injury", "Fractures involving multiple body regions (ND32) - cervical spine share",
     .03, .01, .06, .35, .20, .50, .272, "Spinal fractures 4.5%-17% of multi-region trauma, of which cervical roughly a quarter - ASSUMPTION"),
  SM("^nf2y", "Spine fracture and injury", "Other specified injury (NF2Y) - cervical spine share",
     .01, 0, .03, .35, .20, .50, .272, "ASSUMPTION - non-specific code"),
  SM("^nb52", "Spine fracture and injury", "Lumbar spine / pelvic fracture (NB52) - NOT cervical",
     0, 0, 0, 0, 0, 0, .272, NOT_CERV),
  SM("^na83", "Spine fracture and injury", "Thoracic spine injury (NA83) - NOT cervical",
     0, 0, 0, 0, 0, 0, .054, NOT_CERV),
  SM("^ka40\\.2", "Spine fracture and injury", "Birth injury to spine or spinal cord (KA40.2)",
     .50, .30, .70, .03, 0, .10, .272, "ASSUMPTION - cervical cord injury is the commonest birth spinal injury; supportive management"),
  SM("^ka45\\.4", "Spine fracture and injury", "Fracture / dislocation of spine due to birth injury (KA45.4)",
     .40, .20, .60, .10, .02, .25, .272, "ASSUMPTION - rare; most heal with immobilisation")
) |>
  mutate(rule_no = row_number())

classify_spine <- function(code) {
  out <- rep(NA_integer_, length(code))
  for (i in seq_len(nrow(SPINE_MAP))) {
    hit <- is.na(out) & grepl(SPINE_MAP$rule[i], code)
    out[hit] <- i
  }
  out
}

GROUPS <- SPINE_MAP |>
  group_by(family, group) |>
  summarise(sp = first(sp), sp_lo = first(sp_lo), sp_hi = first(sp_hi),
            su = first(su), su_lo = first(su_lo), su_hi = first(su_hi),
            dw = first(dw), basis = first(basis), .groups = "drop") |>
  mutate(gid = row_number())
FAMILIES <- unique(GROUPS$family)
G <- nrow(GROUPS)

LITERATURE <- tibble(
  Topic = c("Cervical radiculopathy", "Degenerative cervical myelopathy", "Cervical fractures", "Local utilization", "Disability weights"),
  Finding = c("Rochester cohort (n=561): 26% had surgery; ~90% asymptomatic or mildly incapacitated at follow-up",
              "Mild CSM: 26.9% deteriorated and had surgery over follow-up; moderate-severe myelopathy generally surgical (decompression +/- fusion)",
              "Stable fractures collared / halo; AO type B/C, canal compromise or neurological deficit operative (anterior plating or posterior fixation)",
              "SHA aggregated utilization (Jul 2025 - Jun 2026) links 'Anterior cervical fusion - AO plating/ posterior decompression' to ICD-11 FA82",
              "GBD 2019 low back pain: moderate 0.054, severe without leg pain 0.272 (proxy)"),
  Source = c("https://pubmed.ncbi.nlm.nih.gov/8186959/ (Radhakrishnan 1994)",
             "https://www.ncbi.nlm.nih.gov/pmc/articles/PMC3786935/",
             "https://www.cns.org/guidelines/browse-guidelines-detail/9-operative-versus-nonoperative-treatment",
             "claims data /Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx",
             "GBD 2019 supplement")
)

OUTPUT_CONFIG <- list(dir = "Outputs", prefix = "anterior cervical fusion and posterior decompression",
                      date_stamp = format(Sys.Date(), "%Y%m%d"))
if (!dir.exists(OUTPUT_CONFIG$dir)) dir.create(OUTPUT_CONFIG$dir, recursive = TRUE)
OUTPUT_FILE <- file.path(OUTPUT_CONFIG$dir,
                         paste0(OUTPUT_CONFIG$prefix, "_", OUTPUT_CONFIG$date_stamp, ".xlsx"))
DRAWS_FILE  <- file.path(OUTPUT_CONFIG$dir,
                         paste0(OUTPUT_CONFIG$prefix, "_draws_", OUTPUT_CONFIG$date_stamp, ".rds"))
PLOT_DIR    <- file.path(OUTPUT_CONFIG$dir, "Plots", "Anterior_Cervical_Fusion")
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

# Tier 3 parameter: share of people WITH an indication who are fit for and accept the operation (ASSUMPTION).
ELIG <- list(mean = 0.75, lo = 0.60, hi = 0.88)
ELIG_NOTE <- "Patients with an indication for cervical decompression / fusion may be unfit or decline (age, comorbidity, fear, cost); 23% of a prospective degenerative-spine cohort declined surgery (29/125)."
ELIG_SRC  <- "https://smj.org.sa/content/24/6/594.full.pdf"

# -----------------------------------------------------------------------------
# 3. HELPER FUNCTIONS
# -----------------------------------------------------------------------------

fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_r <- function(x) formatC(round(x, 2), format = "f", digits = 2)
fmt_p <- function(x) paste0(formatC(round(x, 2), format = "f", digits = 2), "%")
fmt_ci   <- function(est, lo, hi, fmt = fmt_r) paste0(fmt(est), " (", fmt(lo), " - ", fmt(hi), ")")
fmt_ci_n <- function(est, lo, hi) fmt_ci(est, lo, hi, fmt_n)

# Beta(a, b) from a mean and a 95% plausible range (sd = range / 3.92, capped)
beta_draws <- function(m, lo, hi, n) {
  if (m <= 0) return(rep(0, n))
  if (m >= 1) return(rep(1, n))
  v <- min(((hi - lo) / 3.92)^2, 0.95 * m * (1 - m))
  v <- max(v, 1e-6)
  k <- m * (1 - m) / v - 1
  rbeta(n, m * k, (1 - m) * k)
}

# Summary of a vector of draws
dsum <- function(x) {
  q <- quantile(x, c(.025, .05, .25, .5, .75, .95, .975), na.rm = TRUE, names = FALSE)
  c(mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE),
    p2.5 = q[1], p5 = q[2], p25 = q[3], median = q[4], p75 = q[5], p95 = q[6], p97.5 = q[7])
}

# WHO World Standard Population (2000-25), collapsed to the tracker's age groups
WHO_STD <- c("0-4" = 8.86, "5-9" = 8.69, "10-14" = 8.60, "15-19" = 8.47, "20-24" = 8.22,
             "25-29" = 7.93, "30-34" = 7.61, "35-39" = 7.15, "40-44" = 6.59, "45-49" = 6.04,
             "50-54" = 5.37, "55-59" = 4.55, "60-64" = 3.72, "65-69" = 2.96, "70-74" = 2.21,
             "75-79" = 1.52, "80+" = 1.55)
std_age <- function(a) case_when(a %in% c("0 - 1", "1-4") ~ "0-4", TRUE ~ a)

# -----------------------------------------------------------------------------
# 4. POPULATION, LIFE EXPECTANCY AND WEIGHT TABLES
# -----------------------------------------------------------------------------

pop_clean <- population |>
  mutate(
    county = fix_county_names(county),
    age_group = fix_age_groups(recode(age_group, "4-Jan" = "1-4", "9-May" = "5-9", "14-Oct" = "10-14",
                                      "Jan-4" = "1-4", "May-9" = "5-9", "Oct-14" = "10-14"))
  ) |>
  filter(year_le %in% YEARS)

# Population and life expectancy by county x year x age x sex
pop_cell <- pop_clean |>
  group_by(county, Year = year_le, age = age_group, gender = sex) |>
  summarise(pop = sum(population, na.rm = TRUE),
            le = weighted.mean(life_expectancy, population, na.rm = TRUE), .groups = "drop")
pop_year <- pop_cell |> group_by(Year) |> summarise(pop = sum(pop))
AVG_POP  <- mean(pop_year$pop)
le_nat   <- pop_cell |> group_by(Year, gender, age) |> summarise(le_nat = mean(le, na.rm = TRUE), .groups = "drop")

cat("Kenya population (annual mean over", YEAR_START, "-", YEAR_END, "):", fmt_n(AVG_POP), "\n")

W <- as_tibble(weightings)
w_fac <- W |> transmute(key = paste(county, `Keph level`), w = weights_by_facility)
w_cat <- W |> filter(!is.na(weight_by_catchment_pop)) |> transmute(key = paste(county, `Keph level`), w = weight_by_catchment_pop)
w_bed <- W |> filter(!is.na(weght_by_bedcapacity)) |> distinct(county, .keep_all = TRUE) |> transmute(key = county, w = weght_by_bedcapacity)
w_l46 <- W |> filter(!is.na(`weights by_level_4_6`)) |> distinct(county, .keep_all = TRUE) |> transmute(key = county, w = `weights by_level_4_6`)
w_718 <- moh_718_rate |> transmute(key = paste(year, county), w = rate1 / 100)

# -----------------------------------------------------------------------------
# 5. DATA PREPARATION - RECORDS FROM THE DHIS2 M&M TRACKER
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("CONDITIONS - BURDEN OF DISEASE, POPULATION IN NEED, TARGET POPULATION FOR SURGERY\n")
cat(rep("=", 100), "\n\n", sep = "")
cat("[1] Extracting records from DHIS2...\n")

fac <- facilities_df |>
  mutate(keph_level_name = case_when(code == 13939 ~ "Level 6", TRUE ~ keph_level_name)) |>
  transmute(`Organisation unit code` = as.character(code), county = fix_county_names(county), keph_level_name)

spine_raw <- dfs_df |>
  filter(Year >= YEAR_START, Year <= YEAR_END) |>
  mutate(Final_Code = str_to_lower(Final_Code)) |>
  filter(grepl(DISEASE_CONFIG$code_pattern, Final_Code)) |>
  mutate(`Organisation unit code` = as.character(`Organisation unit code`),
         mode = standardise_reporting_mode(`M&MCCoD  Reporting Mode`),
         age = fix_age_groups(`Age years categorical`)) |>
  dplyr::select(-any_of(c("county", "keph_level_name"))) |>
  left_join(fac, by = "Organisation unit code") |>
  mutate(rule_no = classify_spine(Final_Code)) |>
  filter(mode %in% c("Morbidity", "Mortality"), !is.na(county), !is.na(gender), !is.na(age))

unclassified <- spine_raw |> filter(is.na(rule_no))
if (nrow(unclassified) > 0) {
  warning(nrow(unclassified), " records matched the broad ICD pattern but no SPINE_MAP rule: ",
          paste(unique(unclassified$Final_Code), collapse = ", "), " (dropped)")
}
spine_raw <- spine_raw |>
  filter(!is.na(rule_no)) |>
  left_join(SPINE_MAP |> dplyr::select(rule_no, family, group), by = "rule_no") |>
  left_join(GROUPS |> dplyr::select(family, group, gid), by = c("family", "group"))

cat("   Records found (Morbidity + Mortality, ", YEAR_START, "-", YEAR_END, "): ", nrow(spine_raw), "\n", sep = "")

# Record reconciliation: every record for these codes in the tracker -> records analysed
raw_all <- dfs_df |> mutate(Final_Code = str_to_lower(Final_Code)) |> filter(grepl(DISEASE_CONFIG$code_pattern, Final_Code))
rc_win <- raw_all |> filter(Year >= YEAR_START, Year <= YEAR_END) |>
  mutate(`Organisation unit code` = as.character(`Organisation unit code`),
         mode = standardise_reporting_mode(`M&MCCoD  Reporting Mode`), age = fix_age_groups(`Age years categorical`)) |>
  dplyr::select(-any_of(c("county", "keph_level_name"))) |>
  left_join(fac, by = "Organisation unit code")
recon <- tibble(
  Step = c("All tracker records for these codes (all years)",
           paste0("  less: reported outside ", YEAR_START, "-", YEAR_END, " (e.g. part-year 2026)"),
           paste0("Records in ", YEAR_START, "-", YEAR_END),
           "  less: reporting mode not Morbidity / Mortality",
           "  less: missing county, sex or age",
           "  less: code not classified in SPINE_MAP",
           "Records analysed"),
  Records = c(nrow(raw_all), -(nrow(raw_all) - nrow(rc_win)), nrow(rc_win),
              -sum(!(rc_win$mode %in% c("Morbidity", "Mortality"))),
              -sum(rc_win$mode %in% c("Morbidity", "Mortality") & (is.na(rc_win$county) | is.na(rc_win$gender) | is.na(rc_win$age))),
              -(sum(rc_win$mode %in% c("Morbidity", "Mortality") & !is.na(rc_win$county) & !is.na(rc_win$gender) & !is.na(rc_win$age)) - nrow(spine_raw)),
              nrow(spine_raw)))
cat("\n[1a] Record reconciliation:\n"); print(as.data.frame(recon), row.names = FALSE)

cat("\n[2] Records by clinical group and reporting mode:\n")
spine_raw |> count(family, group, mode) |>
  pivot_wider(names_from = mode, values_from = n, values_fill = 0) |> print(n = 60, width = 200)

cat("\n[3] Age distribution:\n");    spine_raw |> count(age) |> print(n = 30)
cat("\n[4] Gender distribution:\n"); spine_raw |> count(gender) |> print()
cat("\n[5] Reporting mode:\n");      spine_raw |> count(mode) |> print()

# -----------------------------------------------------------------------------
# 6. CLASSICAL CASE-ESTIMATION METHODS (Unadjusted, M1, M2, M3, M1b, M5)
# -----------------------------------------------------------------------------

cat("\n[6] Computing the six classical methods...\n")

A <- spine_raw |>
  count(gid, family, county, Year, gender, age, keph_level_name, mode, name = "raw") |>
  left_join(GROUPS |> dplyr::select(gid, group), by = "gid")

weight_for <- function(method, d) {
  m <- function(tab, key) tab$w[match(key, tab$key)]
  switch(method,
    "Unadjusted"     = rep(1, nrow(d)),
    "M1_Facility"    = m(w_fac, paste(d$county, d$keph_level_name)),
    "M2_Catchment"   = m(w_cat, paste(d$county, d$keph_level_name)),
    "M3_BedCapacity" = m(w_bed, d$county),
    "M1b_Level4-6"   = m(w_l46, d$county),
    "M5_MOH718"      = m(w_718, paste(d$Year, d$county)))
}
CLASSICAL <- c("Unadjusted", "M1_Facility", "M2_Catchment", "M3_BedCapacity", "M1b_Level4-6", "M5_MOH718")

# Stratum-level estimates for every classical method (rounded per stratum, as in the disease scripts)
strata <- bind_rows(lapply(CLASSICAL, function(mt) {
  w <- weight_for(mt, A)
  A |> mutate(method = mt, w = w,
              est = round(ifelse(is.na(w) | w == 0, 0, raw / w)))
})) |>
  left_join(pop_cell |> dplyr::select(county, Year, gender, age, pop, le), by = c("county", "Year", "gender", "age")) |>
  left_join(le_nat, by = c("Year", "gender", "age")) |>
  mutate(le = coalesce(le, le_nat),
         yll = ifelse(mode == "Mortality", est * coalesce(le, 0), 0))

na_w <- strata |> filter(method == "M1_Facility", is.na(w)) |> summarise(n = sum(raw))
if (na_w$n > 0) cat("   NOTE: ", na_w$n, " records have no M1 facility weight (counted as 0 in M1, as in the other scripts)\n", sep = "")

# Strata table in the shape used by the existing scripts
spine_complete <- strata |>
  group_by(method, family, group, county, Year, gender, age) |>
  summarise(population = first(pop),
            cases_reported  = sum(raw[mode == "Morbidity"]),
            cases           = sum(est[mode == "Morbidity"]),
            deaths_reported = sum(raw[mode == "Mortality"]),
            deaths          = sum(est[mode == "Mortality"]),
            yll             = sum(yll), .groups = "drop") |>
  left_join(GROUPS |> dplyr::select(family, group, dw, sp, su), by = c("family", "group")) |>
  mutate(yld = cases * dw, dalys = yld + yll, `Intervention No` = INTERVENTION_ID)

# Group x year cases (point) and group totals for the classical methods
grp_year <- strata |>
  group_by(method, gid, Year) |>
  summarise(cases_est = sum(est[mode == "Morbidity"]), cases_raw = sum(raw[mode == "Morbidity"]), .groups = "drop")
grp_tot <- strata |>
  group_by(method, gid) |>
  summarise(deaths_est = sum(est[mode == "Mortality"]), deaths_raw = sum(raw[mode == "Mortality"]),
            yll_est = sum(yll), .groups = "drop")

# -----------------------------------------------------------------------------
# 7. FULL DISTRIBUTIONS - DRAW CONTAINERS
# -----------------------------------------------------------------------------
# DR[[method]] = list(cases = array[G, years, S], deaths = matrix[G, S], yll = matrix[G, S])

cat("\n[7] Building draws for the classical methods (Gamma-Poisson on reported records)...\n")
S <- N_DRAWS
ny <- length(YEARS)
DR <- list()

gp_scale <- function(raw, S) rgamma(S, shape = raw + 0.5, rate = 1) / (raw + 0.5)   # Jeffreys Poisson

for (mt in CLASSICAL) {
  cases <- array(0, dim = c(G, ny, S))
  gy <- grp_year |> filter(method == mt)
  for (i in seq_len(nrow(gy))) {
    if (gy$cases_est[i] > 0)
      cases[gy$gid[i], match(gy$Year[i], YEARS), ] <- gy$cases_est[i] * gp_scale(gy$cases_raw[i], S)
  }
  deaths <- yll <- matrix(0, G, S)
  gt <- grp_tot |> filter(method == mt)
  for (i in seq_len(nrow(gt))) {
    if (gt$deaths_est[i] > 0) {
      sc <- gp_scale(gt$deaths_raw[i], S)
      deaths[gt$gid[i], ] <- gt$deaths_est[i] / ny * sc
      yll[gt$gid[i], ]    <- gt$yll_est[i] / ny * sc
    }
  }
  DR[[mt]] <- list(cases = cases, deaths = deaths, yll = yll)
}

# -----------------------------------------------------------------------------
# 8. BAYESIAN METHODS (M6 INLA BYM2, M7 brms hierarchical) - family level
# -----------------------------------------------------------------------------
# Models are fitted per clinical FAMILY (individual rare groups would not
# converge). Each family's posterior draws are then allocated to its groups in
# proportion to the M1-adjusted share of cases (deaths) in each group - draw by
# draw, so the uncertainty is preserved. Data: M1-adjusted counts (cases /
# facility weight) by county x age band x year on the FULL grid (zero cells
# included), offset log(population). Families with fewer than MIN_CASES_BAYES
# adjusted cases (MIN_DEATHS_BAYES deaths) are not modelled; their draws fall
# back to M1 x Gamma-Poisson and are flagged in 'Bayesian_Model_Status'.

cat("\n[8] Preparing the Bayesian inputs...\n")

shp <- sf::st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE) |>
  mutate(ck = .ckey(NAME_1), idx = row_number())
BOD_ADJ_FILE <- "Cache/county_gadm41.adj"
spdep::nb2INLA(BOD_ADJ_FILE, spdep::poly2nb(shp))

popcell_b <- pop_clean |>
  mutate(age_band = .age_band(age_group), ck = .ckey(county)) |>
  filter(!is.na(age_band)) |>
  group_by(ck, Year = year_le, age_band) |>
  summarise(le = weighted.mean(life_expectancy, population, na.rm = TRUE),
            population = sum(population, na.rm = TRUE), .groups = "drop")
miss_ck <- setdiff(unique(popcell_b$ck), shp$ck)
if (length(miss_ck)) warning("Counties in population but not in the shapefile: ", paste(miss_ck, collapse = ", "))

grid <- expand_grid(ck = shp$ck, Year = YEARS, age_band = sort(unique(popcell_b$age_band))) |>
  left_join(sf::st_drop_geometry(shp)[, c("ck", "idx")], by = "ck") |>
  left_join(popcell_b, by = c("ck", "Year", "age_band")) |>
  filter(!is.na(population), population > 0) |>
  mutate(year_factor = factor(Year, levels = YEARS), age_band = factor(age_band),
         ck_f = factor(ck, levels = shp$ck), log_pop = log(population))

rec_w <- spine_raw |>
  mutate(ck = .ckey(county), age_band = .age_band(age)) |>
  left_join(W |> transmute(county, keph_level_name = `Keph level`, w_fac = weights_by_facility),
            by = c("county", "keph_level_name")) |>
  mutate(w_case = safe_div(1, w_fac)) |>
  filter(!is.na(age_band), ck %in% shp$ck)

fam_dat <- function(fam, side) {
  r <- rec_w |> filter(family == fam, mode == side) |>
    group_by(ck, Year, age_band) |> summarise(y = round(sum(w_case)), .groups = "drop") |>
    mutate(Year = as.integer(Year), age_band = factor(age_band, levels = levels(grid$age_band)))
  grid |> mutate(Year = as.integer(Year)) |>
    left_join(r, by = c("ck", "Year", "age_band")) |>
    mutate(y = replace_na(y, 0))
}

# ---- M6: INLA BYM2 ------------------------------------------------------------
inla_family <- function(fam, side, min_total) {
  dat <- fam_dat(fam, side)
  if (sum(dat$y) < min_total) return(NULL)
  fml <- y ~ age_band + year_factor +
    f(idx, model = "bym2", graph = BOD_ADJ_FILE, scale.model = TRUE,
      hyper = list(prec = list(prior = "pc.prec", param = c(0.76, 0.01)),
                   phi  = list(prior = "pc",      param = c(0.5, 0.5))))
  fit <- tryCatch(
    INLA::inla(fml, family = "nbinomial", data = dat, offset = log_pop,
               control.fixed = list(mean = 0, prec = 1e-4, mean.intercept = 0, prec.intercept = 1e-4),
               control.predictor = list(compute = TRUE, link = 1),
               control.compute = list(config = TRUE), num.threads = "1:1", verbose = FALSE),
    error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  smp <- INLA::inla.posterior.sample(S, fit, selection = list(Predictor = 0), num.threads = "1:1")
  mat <- vapply(smp, function(s) exp(s$latent[, 1]), numeric(nrow(dat)))
  list(dat = dat, mat = mat)
}

# ---- M7: brms hierarchical (county, county-by-year random effects) -------------------
BRMS_BASE <- NULL
brms_family <- function(fam, side, min_total) {
  dat <- fam_dat(fam, side)
  if (sum(dat$y) < min_total) return(NULL)
  # offset centres the intercept prior on the family's crude rate
  dat$off <- dat$log_pop + log((sum(dat$y) + 1) / sum(dat$population))
  fit <- tryCatch({
    if (is.null(BRMS_BASE)) {
      f0 <- brms::brm(
        y ~ offset(off) + age_band + year_factor + (1 | ck_f) + (1 | ck_f:year_factor),
        data = dat, family = brms::negbinomial(),
        prior = c(brms::prior(normal(0, 1.5), class = "Intercept"),
                  brms::prior(normal(0, 1), class = "b"),
                  brms::prior(student_t(3, 0, 1), class = "sd")),
        chains = 4, iter = 1500, warmup = 750, cores = 4, seed = 23,
        control = list(adapt_delta = 0.95), silent = 2, refresh = 0)
      BRMS_BASE <<- f0
      f0
    } else {
      update(BRMS_BASE, newdata = dat, recompile = FALSE, chains = 4, iter = 1500, warmup = 750,
             cores = 4, seed = 23, silent = 2, refresh = 0)
    }
  }, error = function(e) { message("[M7] ", fam, " ", side, ": ", conditionMessage(e)); NULL })
  if (is.null(fit)) return(NULL)
  mat <- t(brms::posterior_epred(fit, newdata = dat, ndraws = S))
  list(dat = dat, mat = mat)
}

# Family fit -> family-level draws: cases [years x S]; deaths [S] and yll [S]
fit_draws <- function(fit, side) {
  if (is.null(fit)) return(NULL)
  obs <- sum(fit$dat$y)
  tot <- colSums(fit$mat) / ny
  # reject diverged fits: non-finite or implausibly far above the observed adjusted count
  if (!all(is.finite(tot)) || quantile(tot, 0.975) > 50 * max(obs / ny, 1)) return(NULL)
  if (side == "Morbidity") {
    yr <- rowsum(fit$mat, fit$dat$Year)           # years x S
    list(cases = yr[as.character(YEARS), , drop = FALSE])
  } else {
    list(deaths = colSums(fit$mat) / ny, yll = colSums(fit$mat * coalesce(fit$dat$le, 0)) / ny)
  }
}

# M1-based allocation shares of each group within its family
m1_cases_g  <- grp_year |> filter(method == "M1_Facility") |> group_by(gid) |> summarise(v = sum(cases_est))
m1_deaths_g <- grp_tot  |> filter(method == "M1_Facility") |> dplyr::select(gid, v = deaths_est)
share_tab <- function(tab) {
  GROUPS |> left_join(tab, by = "gid") |> mutate(v = coalesce(v, 0)) |>
    group_by(family) |> mutate(share = safe_div(v, sum(v))) |> ungroup()
}
sh_c <- share_tab(m1_cases_g); sh_d <- share_tab(m1_deaths_g)

bayes_status <- list()
build_bayes <- function(method_name, fit_fun) {
  cases <- array(0, dim = c(G, ny, S)); deaths <- yll <- matrix(0, G, S)
  for (fam in FAMILIES) {
    gids <- GROUPS$gid[GROUPS$family == fam]
    fc <- fit_draws(fit_fun(fam, "Morbidity", MIN_CASES_BAYES), "Morbidity")
    fd <- fit_draws(fit_fun(fam, "Mortality", MIN_DEATHS_BAYES), "Mortality")
    bayes_status[[paste(method_name, fam)]] <<- tibble(
      method = method_name, family = fam,
      cases_basis  = ifelse(is.null(fc), "Fallback: M1 x Gamma-Poisson (not modelled)", "Modelled"),
      deaths_basis = ifelse(is.null(fd), "Fallback: M1 x Gamma-Poisson (not modelled)", "Modelled"))
    for (g in gids) {
      if (!is.null(fc)) cases[g, , ] <- fc$cases * sh_c$share[sh_c$gid == g]
      else              cases[g, , ] <- DR[["M1_Facility"]]$cases[g, , ]
      if (!is.null(fd)) {
        deaths[g, ] <- fd$deaths * sh_d$share[sh_d$gid == g]
        yll[g, ]    <- fd$yll    * sh_d$share[sh_d$gid == g]
      } else {
        deaths[g, ] <- DR[["M1_Facility"]]$deaths[g, ]
        yll[g, ]    <- DR[["M1_Facility"]]$yll[g, ]
      }
    }
    cat("   ", method_name, "|", fam, "| cases:", ifelse(is.null(fc), "fallback", "modelled"),
        "| deaths:", ifelse(is.null(fd), "fallback", "modelled"), "\n")
  }
  list(cases = cases, deaths = deaths, yll = yll)
}

cat("\n[8a] M6 - INLA BYM2 (negative binomial, county spatial random effect)...\n")
DR[["M6_INLA_BYM2"]] <- build_bayes("M6_INLA_BYM2", inla_family)

if (RUN_BRMS) {
  cat("\n[8b] M7 - brms hierarchical model (county + county-by-year random effects)...\n")
  DR[["M7_BRMS_HM"]] <- tryCatch(build_bayes("M7_BRMS_HM", brms_family),
                                 error = function(e) { message("M7 failed: ", conditionMessage(e)); NULL })
  if (is.null(DR[["M7_BRMS_HM"]])) METHODS <- setdiff(METHODS, "M7_BRMS_HM")
} else METHODS <- setdiff(METHODS, "M7_BRMS_HM")
bayes_status <- bind_rows(bayes_status)
METHOD_LABELS <- METHOD_LABELS[METHODS]

# -----------------------------------------------------------------------------
# 9. METRICS FROM DRAWS: burden, population in need, target population
# -----------------------------------------------------------------------------

cat("\n[9] Propagating draws to all metrics, population in need and surgical target...\n")

# Common fraction draws (identical across methods so methods are comparable)
FR_SP <- t(sapply(seq_len(G), function(g) beta_draws(GROUPS$sp[g], GROUPS$sp_lo[g], GROUPS$sp_hi[g], S)))
FR_SU <- t(sapply(seq_len(G), function(g) beta_draws(GROUPS$su[g], GROUPS$su_lo[g], GROUPS$su_hi[g], S)))
FR_EL <- matrix(rep(beta_draws(ELIG$mean, ELIG$lo, ELIG$hi, S), each = G), nrow = G)   # one eligibility draw per sample, shared by all groups
DW    <- GROUPS$dw

# Per-method draw matrices [G x S], annual averages
method_draws <- lapply(setNames(METHODS, METHODS), function(mt) {
  d <- DR[[mt]]
  cases <- apply(d$cases, c(1, 3), sum) / ny          # annual mean cases [G x S]
  spinal <- cases * FR_SP                             # TIER 1: population in need (truly in-scope cases)
  needs  <- spinal * FR_SU                            # TIER 2: population Indicated for anterior cervical fusion / posterior decompression (surgical indication)
  target <- needs * FR_EL                             # TIER 3: target population for surgery (fit and accepting)
  list(cases = cases, deaths = d$deaths, yll = d$yll, yld = cases * DW,
       spinal = spinal, needs = needs, target = target, nonsurgical = spinal - needs)
})

agg <- function(m, idx = NULL) if (is.null(idx)) colSums(m) else colSums(m[idx, , drop = FALSE])

metric_draws <- function(md, idx = NULL) {
  cases <- agg(md$cases, idx); deaths <- agg(md$deaths, idx); yll <- agg(md$yll, idx)
  yld <- agg(md$yld, idx); dalys <- yld + yll
  spinal <- agg(md$spinal, idx); needs <- agg(md$needs, idx); target <- agg(md$target, idx); nons <- agg(md$nonsurgical, idx)
  list(
    cases = cases, deaths = deaths, YLL = yll, YLD = yld, DALYs = dalys,
    `Prevalence per 100k` = cases / AVG_POP * 1e5,
    `Mortality per 100k` = deaths / AVG_POP * 1e5,
    `DALY rate per 100k` = dalys / AVG_POP * 1e5,
    `CFR (%)` = ifelse(cases + deaths > 0, deaths / (cases + deaths) * 100, 0),
    `Tier 1: Population in need (cervical spine)` = spinal,
    `Tier 2: Indicated for anterior cervical fusion / posterior decompression` = needs,
    `Tier 3: Target population for surgery` = target,
    `Non-surgical (conservative) population` = nons,
    `Share of population in need needing surgery (%)` = ifelse(spinal > 0, needs / spinal * 100, 0),
    `Share of those in need who are the target (%)` = ifelse(needs > 0, target / needs * 100, 0),
    `Tier 1 per 100k` = spinal / AVG_POP * 1e5,
    `Tier 2 per 100k` = needs / AVG_POP * 1e5,
    `Tier 3 per 100k` = target / AVG_POP * 1e5)
}

# Distribution table: method x scope (ALL, family, group) x metric
scopes <- c(list(ALL = NULL),
            setNames(lapply(FAMILIES, function(fm) which(GROUPS$family == fm)), paste0("Family: ", FAMILIES)),
            setNames(lapply(seq_len(G), function(g) g), paste0("Group: ", GROUPS$group)))

dist_tab <- bind_rows(lapply(METHODS, function(mt) {
  bind_rows(lapply(names(scopes), function(sc) {
    md <- metric_draws(method_draws[[mt]], scopes[[sc]])
    bind_rows(lapply(names(md), function(m) {
      as_tibble_row(dsum(md[[m]])) |> mutate(Method = METHOD_LABELS[[mt]], Scope = sc, Metric = m, .before = 1)
    }))
  }))
}))

overall_draws <- lapply(setNames(METHODS, METHODS), function(mt) metric_draws(method_draws[[mt]]))

# =============================================================================
# PART A - BURDEN OF DISEASE OF ALL LISTED CONDITIONS (every code supplied)
# =============================================================================
# Cases, deaths, YLL, YLD, DALYs and rates for ALL reported codes, before any
# attribution to anterior cervical fusion / posterior decompression. Population in need and target population are
# derived afterwards (Parts B and C) and written to their own tabs.
ci_of <- function(o, x, fmt = fmt_n) { s <- dsum(o[[x]]); fmt_ci(s["mean"], s["p2.5"], s["p97.5"], fmt) }

burden_tab <- bind_rows(lapply(METHODS, function(mt) {
  o <- overall_draws[[mt]]
  tibble(Method = METHOD_LABELS[[mt]],
         `Cases/yr (95% interval)` = ci_of(o, "cases"), `Deaths/yr` = ci_of(o, "deaths"),
         YLL = ci_of(o, "YLL"), YLD = ci_of(o, "YLD"), DALYs = ci_of(o, "DALYs"),
         `Prevalence per 100k` = ci_of(o, "Prevalence per 100k", fmt_r),
         `Mortality per 100k` = ci_of(o, "Mortality per 100k", fmt_r),
         `DALY rate per 100k` = ci_of(o, "DALY rate per 100k", fmt_r),
         CFR = ci_of(o, "CFR (%)", fmt_p), PAF = "0.00% (RR = 1)")
}))
cat("\n=== PART A: Burden of disease, all listed conditions ===\n")
print(burden_tab |> dplyr::select(1, 2, 3, 5, 6, 7), width = 250)

# Burden by clinical group
burden_group <- bind_rows(lapply(METHODS, function(mt) {
  md <- method_draws[[mt]]
  bind_rows(lapply(seq_len(G), function(g) {
    ci <- function(x) fmt_ci_n(mean(x), quantile(x, .025), quantile(x, .975))
    yld <- md$yld[g, ]; yll <- md$yll[g, ]
    tibble(Method = METHOD_LABELS[[mt]], Family = GROUPS$family[g], Group = GROUPS$group[g],
           `Cases/yr` = ci(md$cases[g, ]), `Deaths/yr` = ci(md$deaths[g, ]),
           YLL = ci(yll), YLD = ci(yld), DALYs = ci(yld + yll),
           `Disability weight` = GROUPS$dw[g])
  }))
}))

# Annual cases by method and year
burden_annual <- bind_rows(lapply(METHODS, function(mt) {
  cy <- DR[[mt]]$cases
  bind_rows(lapply(seq_len(ny), function(y) {
    cs <- colSums(cy[, y, ])
    tibble(Method = METHOD_LABELS[[mt]], Year = YEARS[y], Population = pop_year$pop[pop_year$Year == YEARS[y]],
           Cases = fmt_ci_n(mean(cs), quantile(cs, .025), quantile(cs, .975)),
           `Prevalence per 100k` = mean(cs) / pop_year$pop[pop_year$Year == YEARS[y]] * 1e5)
  }))
}))

# Age-standardised rates (WHO standard), point estimates from the stratum tables
pop_age <- pop_cell |> mutate(a = std_age(age)) |> group_by(a) |> summarise(p = sum(pop) / ny, .groups = "drop")
asr_one <- function(df, col) {
  d <- df |> mutate(a = std_age(age)) |> group_by(a) |> summarise(x = sum(.data[[col]]) / ny, .groups = "drop") |>
    inner_join(pop_age, by = "a") |> filter(a %in% names(WHO_STD)) |>
    mutate(w = WHO_STD[a] / sum(WHO_STD[a]))
  sum(d$x / d$p * 1e5 * d$w)
}
asr_summary <- bind_rows(lapply(CLASSICAL, function(mt) {
  d <- spine_complete |> filter(method == mt)
  tibble(Method = METHOD_LABELS[[mt]], `ASR Prevalence (WHO std, per 100k)` = asr_one(d, "cases"),
         `ASR Mortality (WHO std, per 100k)` = asr_one(d, "deaths"))
}))

# County burden (Method 1)
county_pop <- pop_cell |> filter(Year == max(YEARS)) |> group_by(county) |> summarise(Population = sum(pop))
county_burden <- spine_complete |> filter(method == "M1_Facility") |>
  group_by(county) |>
  summarise(`Cases/yr` = sum(cases) / ny, `Deaths/yr` = sum(deaths) / ny, YLL = sum(yll) / ny, YLD = sum(yld) / ny,
            DALYs = sum(dalys) / ny, .groups = "drop") |>
  left_join(county_pop, by = "county") |>
  mutate(`DALY rate per 100k` = safe_div(DALYs, Population) * 1e5) |>
  arrange(desc(DALYs)) |> mutate(`Intervention No` = INTERVENTION_ID)

# -----------------------------------------------------------------------------
# GBD-STYLE HIERARCHICAL CLASSIFICATION OF THE BURDEN (all conditions)
# -----------------------------------------------------------------------------
# Every reported code is placed in the ICD-11 hierarchy (icd_11 table: Level1 = broad GBD-type group
# [communicable / non-communicable / injuries], then chapter, block, category ... to the code) and the
# burden is rolled up from code to level 1, as IHME does for causes. Group draws (all 8 methods) are shared
# out to the codes inside each group by the reported-record share (cases by Morbidity records, deaths and
# YLL by Mortality records), so every node carries the full uncertainty of its method.
ic_h <- as.data.frame(icd_11) |> mutate(ck = str_to_lower(Code)) |> distinct(ck, .keep_all = TRUE)
code_set <- spine_raw |> count(Final_Code, gid, mode) |>
  pivot_wider(names_from = mode, values_from = n, values_fill = 0)
for (m in c("Morbidity", "Mortality")) if (!m %in% names(code_set)) code_set[[m]] <- 0
code_set <- code_set |> group_by(Final_Code, gid) |> summarise(Morbidity = sum(Morbidity), Mortality = sum(Mortality), .groups = "drop")
hier_match <- function(cd) {
  for (k in unique(c(cd, sub("\\..*$", "", cd), substr(cd, 1, 4)))) {
    i <- match(k, ic_h$ck); if (!is.na(i)) return(i)
  }
  NA_integer_
}
code_set$hi <- vapply(code_set$Final_Code, hier_match, integer(1))
lvl <- paste0("Level", 1:6)
code_set <- bind_cols(code_set, ic_h[code_set$hi, lvl]) |>
  mutate(across(all_of(lvl), ~ ifelse(is.na(.x), "(unspecified)", .x)))
nC <- nrow(code_set)
# share of each group's cases (deaths) carried by each code
sh_case <- ave(code_set$Morbidity, code_set$gid, FUN = function(v) if (sum(v) > 0) v / sum(v) else rep(0, length(v)))
sh_dth  <- ave(code_set$Mortality, code_set$gid, FUN = function(v) if (sum(v) > 0) v / sum(v) else rep(0, length(v)))
CSc <- CSd <- matrix(0, nC, G); CSc[cbind(seq_len(nC), code_set$gid)] <- sh_case; CSd[cbind(seq_len(nC), code_set$gid)] <- sh_dth
# nodes: levels 1..5 of the hierarchy plus the code itself
node_tab <- bind_rows(lapply(1:5, function(k) {
  code_set |> transmute(row = row_number(), Level = paste0("Level ", k),
                        Node = do.call(paste, c(across(all_of(lvl[1:k])), sep = " > ")))
})) |> bind_rows(code_set |> transmute(row = row_number(), Level = "Code", Node = paste0(Final_Code, " | ", Level6)))
node_key <- node_tab |> distinct(Level, Node) |> mutate(nid = row_number())
node_tab <- node_tab |> left_join(node_key, by = c("Level", "Node"))
Nmat <- matrix(0, nrow(node_key), nC); Nmat[cbind(node_tab$nid, node_tab$row)] <- 1
hier_burden <- bind_rows(lapply(METHODS, function(mt) {
  md <- method_draws[[mt]]
  cs <- Nmat %*% (CSc %*% md$cases);  ds <- Nmat %*% (CSd %*% md$deaths)
  yl <- Nmat %*% (CSd %*% md$yll);    yd <- Nmat %*% (CSc %*% md$yld)
  da <- yl + yd
  ci <- function(M, i) { x <- M[i, ]; fmt_ci_n(mean(x), quantile(x, .025), quantile(x, .975)) }
  tibble(Method = METHOD_LABELS[[mt]], Level = node_key$Level, Node = node_key$Node,
         `Cases/yr` = vapply(seq_len(nrow(node_key)), function(i) ci(cs, i), ""),
         `Deaths/yr` = vapply(seq_len(nrow(node_key)), function(i) ci(ds, i), ""),
         YLL = vapply(seq_len(nrow(node_key)), function(i) ci(yl, i), ""),
         YLD = vapply(seq_len(nrow(node_key)), function(i) ci(yd, i), ""),
         DALYs = vapply(seq_len(nrow(node_key)), function(i) ci(da, i), ""),
         `Share of total DALYs (%)` = round(rowMeans(da) / sum(rowMeans(da[node_key$Level == "Level 1", , drop = FALSE])) * 100, 2),
         `Share of total cases (%)` = round(rowMeans(cs) / sum(rowMeans(cs[node_key$Level == "Level 1", , drop = FALSE])) * 100, 2))
})) |> mutate(Level = factor(Level, levels = c(paste0("Level ", 1:5), "Code"))) |> arrange(Method, Level, desc(`Share of total cases (%)`))
cat("\n=== GBD-style hierarchy, Level 1-2 (first method) ===\n")
print(hier_burden |> filter(Method == METHOD_LABELS[[1]], Level %in% c("Level 1", "Level 2")) |> dplyr::select(Level, Node, `Cases/yr`, DALYs), width = 250)

# =============================================================================
# PART B - POPULATION IN NEED (population in need -> Indicated for anterior cervical fusion / posterior decompression)
# =============================================================================
need_tab <- bind_rows(lapply(METHODS, function(mt) {
  o <- overall_draws[[mt]]
  tibble(Method = METHOD_LABELS[[mt]],
         `Reported-code cases/yr` = ci_of(o, "cases"),
         `Population in need/yr (in-scope cases)` = ci_of(o, "Tier 1: Population in need (cervical spine)"),
         `Indicated for anterior cervical fusion / posterior decompression/yr` = ci_of(o, "Tier 2: Indicated for anterior cervical fusion / posterior decompression"),
         `Managed non-surgically/yr` = ci_of(o, "Non-surgical (conservative) population"),
         `% of population in need needing surgery` = ci_of(o, "Share of population in need needing surgery (%)", fmt_p),
         `Indicated for anterior cervical fusion / posterior decompression per 100k` = ci_of(o, "Tier 2 per 100k", fmt_r))
}))
need_group <- bind_rows(lapply(METHODS, function(mt) {
  md <- method_draws[[mt]]
  bind_rows(lapply(seq_len(G), function(g) {
    ci <- function(x) fmt_ci_n(mean(x), quantile(x, .025), quantile(x, .975))
    tibble(Method = METHOD_LABELS[[mt]], Family = GROUPS$family[g], Group = GROUPS$group[g],
           `In-scope fraction` = GROUPS$sp[g], `Surgical-indication fraction` = GROUPS$su[g],
           `Reported-code cases/yr` = ci(md$cases[g, ]), `Population in need/yr` = ci(md$spinal[g, ]),
           `Indicated for anterior cervical fusion / posterior decompression/yr` = ci(md$needs[g, ]), `Managed non-surgically/yr` = ci(md$nonsurgical[g, ]))
  }))
}))
need_annual <- bind_rows(lapply(METHODS, function(mt) {
  cy <- DR[[mt]]$cases
  bind_rows(lapply(seq_len(ny), function(y) {
    t1 <- colSums(cy[, y, ] * FR_SP); nd <- colSums(cy[, y, ] * FR_SP * FR_SU)
    tibble(Method = METHOD_LABELS[[mt]], Year = YEARS[y],
           `Population in need` = fmt_ci_n(mean(t1), quantile(t1, .025), quantile(t1, .975)),
           `Indicated for anterior cervical fusion / posterior decompression` = fmt_ci_n(mean(nd), quantile(nd, .025), quantile(nd, .975)))
  }))
}))
county_need <- spine_complete |> filter(method == "M1_Facility") |>
  group_by(county) |>
  summarise(`Population in need/yr (expected)` = sum(cases * sp) / ny,
            `Indicated for anterior cervical fusion / posterior decompression/yr (expected)` = sum(cases * sp * su) / ny, .groups = "drop") |>
  left_join(county_pop, by = "county") |>
  mutate(`Indicated for anterior cervical fusion / posterior decompression per 100k` = safe_div(`Indicated for anterior cervical fusion / posterior decompression/yr (expected)`, Population) * 1e5) |>
  arrange(desc(`Indicated for anterior cervical fusion / posterior decompression/yr (expected)`))

# =============================================================================
# PART C - TARGET POPULATION FOR SURGERY (in need x fit for and accepting surgery)
# =============================================================================
target_tab <- bind_rows(lapply(METHODS, function(mt) {
  o <- overall_draws[[mt]]
  tibble(Method = METHOD_LABELS[[mt]],
         `Indicated for anterior cervical fusion / posterior decompression/yr` = ci_of(o, "Tier 2: Indicated for anterior cervical fusion / posterior decompression"),
         `Target population for surgery/yr` = ci_of(o, "Tier 3: Target population for surgery"),
         `% of those in need who are the target` = ci_of(o, "Share of those in need who are the target (%)", fmt_p),
         `Target per 100k` = ci_of(o, "Tier 3 per 100k", fmt_r))
}))
target_group <- bind_rows(lapply(METHODS, function(mt) {
  md <- method_draws[[mt]]
  bind_rows(lapply(seq_len(G), function(g) {
    ci <- function(x) fmt_ci_n(mean(x), quantile(x, .025), quantile(x, .975))
    tibble(Method = METHOD_LABELS[[mt]], Family = GROUPS$family[g], Group = GROUPS$group[g],
           `Indicated for anterior cervical fusion / posterior decompression/yr` = ci(md$needs[g, ]), `Target population for surgery/yr` = ci(md$target[g, ]),
           target_mean = mean(md$target[g, ]))
  }))
}))
target_annual <- bind_rows(lapply(METHODS, function(mt) {
  cy <- DR[[mt]]$cases
  bind_rows(lapply(seq_len(ny), function(y) {
    nd <- colSums(cy[, y, ] * FR_SP * FR_SU); sg <- nd_el <- colSums(cy[, y, ] * FR_SP * FR_SU * FR_EL)
    tibble(Method = METHOD_LABELS[[mt]], Year = YEARS[y],
           `Indicated for anterior cervical fusion / posterior decompression` = fmt_ci_n(mean(nd), quantile(nd, .025), quantile(nd, .975)),
           `Target population for surgery` = fmt_ci_n(mean(sg), quantile(sg, .025), quantile(sg, .975)),
           target_mean = mean(sg))
  }))
}))
county_target <- county_need |>
  mutate(`Target for surgery/yr (expected)` = `Indicated for anterior cervical fusion / posterior decompression/yr (expected)` * ELIG$mean,
         `Target per 100k` = safe_div(`Target for surgery/yr (expected)`, Population) * 1e5) |>
  dplyr::select(county, Population, `Target for surgery/yr (expected)`, `Target per 100k`) |>
  arrange(desc(`Target for surgery/yr (expected)`))
annual_tab <- target_annual   # used by the plots

# Three-tier overview: how the numbers narrow from all reported codes to the surgical target.
# Unadjusted = floor (tracker records only); central = median of the adjusted methods (M1-M7).
ADJ <- setdiff(METHODS, "Unadjusted")
tier_names <- c("cases", "Tier 1: Population in need (cervical spine)", "Tier 2: Indicated for anterior cervical fusion / posterior decompression",
                "Tier 3: Target population for surgery")
tier_labels <- c("A. Burden: all reported codes (cases)", "B1. Population in need (cervical spine)",
                 "B2. Indicated for anterior cervical fusion / posterior decompression", "C. Target population for surgery")
three_tier <- bind_rows(lapply(seq_along(tier_names), function(i) {
  tn <- tier_names[i]
  mm <- sapply(METHODS, function(m) mean(overall_draws[[m]][[tn]]))
  lo <- sapply(METHODS, function(m) quantile(overall_draws[[m]][[tn]], .025))
  hi <- sapply(METHODS, function(m) quantile(overall_draws[[m]][[tn]], .975))
  names(lo) <- names(hi) <- METHODS
  tibble(Tier = tier_labels[i],
         `Unadjusted (floor), total over period` = fmt_n(mm["Unadjusted"] * ny),
         `Central, total over period` = fmt_n(median(mm[ADJ]) * ny),
         `Unadjusted (floor)` = fmt_n(mm["Unadjusted"]),
         `Central: median of adjusted methods` = fmt_n(median(mm[ADJ])),
         `Range of adjusted-method means` = paste(fmt_n(min(mm[ADJ])), "-", fmt_n(max(mm[ADJ]))),
         `Widest 95% interval across methods` = paste(fmt_n(min(lo[ADJ])), "-", fmt_n(max(hi[ADJ]))),
         `Per 100,000` = fmt_r(median(mm[ADJ]) / AVG_POP * 1e5),
         `Bayesian M6 mean (95% CrI)` = fmt_ci_n(mm["M6_INLA_BYM2"], lo["M6_INLA_BYM2"], hi["M6_INLA_BYM2"]))
}))


# -----------------------------------------------------------------------------
# 10. TRIANGULATION: SHA CLAIMS AND OBSERVED PROCEDURE UTILIZATION
# -----------------------------------------------------------------------------

cat("\n[10] Triangulating against SHA claims and observed anterior cervical fusion / posterior decompression utilization...\n")

PREFIX_FAMILY <- tribble(
  ~cond, ~family,
  "fa80", "Cervical degenerative disease", "fa82", "Cervical degenerative disease",
  "fa83", "Cervical degenerative disease", "8b93", "Cervical degenerative disease",
  "na22", "Spine fracture and injury", "nd50", "Spine fracture and injury",
  "fa81", "Other spine disease and deformity", "fa84", "Other spine disease and deformity",
  "fa85", "Other spine disease and deformity", "fa70", "Other spine disease and deformity",
  "nb52", "Spine fracture and injury")

claims_tab <- tryCatch(readRDS("Cache/claims_by_condition.rds")$tab, error = function(e) NULL)
util_path <- "claims data /Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx"
SURGERY_REGEX <- "anterior cervical fusion"
util_raw <- tryCatch({
  u <- readxl::read_excel(util_path); names(u) <- c("icd", "intervention", "patients", "encounters"); u
}, error = function(e) NULL)

observed_surgery <- NULL
if (!is.null(util_raw)) {
  observed_surgery <- util_raw |>
    filter(str_detect(str_to_lower(intervention), SURGERY_REGEX)) |>
    arrange(desc(patients))
  cat("   Observed anterior cervical fusion / posterior decompression interventions (Jul 2025 - Jun 2026): ", nrow(observed_surgery),
      " rows; patients max ", fmt_n(max(observed_surgery$patients)), ", sum ", fmt_n(sum(observed_surgery$patients)), "\n", sep = "")
}

claims_family <- NULL
if (!is.null(claims_tab)) {
  claims_family <- PREFIX_FAMILY |>
    left_join(claims_tab |> dplyr::select(cond, claims_patients_annual), by = "cond") |>
    group_by(family) |> summarise(`SHA claims patients/yr (lower bound)` = sum(claims_patients_annual, na.rm = TRUE), .groups = "drop")
}

fam_mean <- function(mt, what) {
  md <- method_draws[[mt]]
  sapply(FAMILIES, function(fm) mean(colSums(md[[what]][GROUPS$family == fm, , drop = FALSE])))
}
triangulation <- tibble(Family = FAMILIES,
                        `Population in need/yr (M1)` = fam_mean("M1_Facility", "spinal"),
                        `Indicated for anterior cervical fusion / posterior decompression/yr (M1)` = fam_mean("M1_Facility", "needs"),
                        `Target for surgery/yr (M1)` = fam_mean("M1_Facility", "target"),
                        `Target for surgery/yr (M6 INLA)` = fam_mean("M6_INLA_BYM2", "target"))
if ("M7_BRMS_HM" %in% METHODS) triangulation$`Target for surgery/yr (M7 brms)` <- fam_mean("M7_BRMS_HM", "target")
if (!is.null(claims_family)) triangulation <- triangulation |> left_join(claims_family, by = c("Family" = "family"))

surgery_check <- NULL
if (!is.null(observed_surgery) && nrow(observed_surgery) > 0) {
  obs_lo <- max(observed_surgery$patients); obs_hi <- sum(observed_surgery$patients)
  tmean <- sapply(METHODS, function(m) mean(overall_draws[[m]]$`Tier 3: Target population for surgery`))
  surgery_check <- tibble(
    Method = unname(METHOD_LABELS[METHODS]),
    `Target population for surgery/yr (mean)` = unname(tmean),
    `Observed anterior cervical fusion / posterior decompression patients (largest single procedure)` = obs_lo,
    `Observed anterior cervical fusion / posterior decompression patients (sum, may double count)` = obs_hi,
    `Implied unmet need (target - sum of observed)` = pmax(unname(tmean) - obs_hi, 0),
    `Observed as % of target (upper bound)` = obs_hi / unname(tmean) * 100,
    Plausibility = ifelse(unname(tmean) < obs_lo, "CHECK: modelled target is below procedures already delivered - tracker under-captures this condition", "OK"))
  cat("\n=== Surgical target vs observed anterior cervical fusion / posterior decompression ===\n"); print(surgery_check, width = 250)
}

# -----------------------------------------------------------------------------
# 11. PLOTS (CEMA palette)
# -----------------------------------------------------------------------------

cat("\n[11] Plots...\n")
theme_cema <- theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold"), legend.position = "top")
ml <- unname(METHOD_LABELS)
pal <- rep(colors_cema, length.out = length(ml)); names(pal) <- ml

dens <- bind_rows(lapply(METHODS, function(mt) tibble(Method = METHOD_LABELS[[mt]], x = overall_draws[[mt]]$`Tier 3: Target population for surgery`)))
p_dens <- ggplot(dens, aes(x, fill = Method, colour = Method)) +
  geom_density(alpha = 0.25, linewidth = 0.8) +
  scale_fill_manual(values = pal) + scale_colour_manual(values = pal) +
  scale_x_continuous(labels = comma) +
  labs(title = "Full distribution of the annual target population for anterior cervical fusion / posterior decompression",
       subtitle = paste0("Kenya ", YEAR_START, "-", YEAR_END, ", ", N_DRAWS, " draws per method (burden x in-scope fraction x surgical fraction x fit-and-accepting fraction)"),
       x = "Target population for surgery (patients per year)", y = "Density") + theme_cema
ggsave(file.path(PLOT_DIR, "Target_Population_Distribution_by_Method.png"), p_dens, width = 12, height = 7, dpi = 300, bg = "white")

fam_plot <- bind_rows(lapply(FAMILIES, function(fm) {
  md <- method_draws[["M1_Facility"]]; idx <- GROUPS$family == fm
  tg <- mean(colSums(md$target[idx, , drop = FALSE])); nd <- mean(colSums(md$needs[idx, , drop = FALSE]))
  tibble(Family = fm,
         Pathway = factor(c("3. Target population for surgery", "Indicated for anterior cervical fusion / posterior decompression but unfit / declines", "Non-surgical (conservative)"),
                          levels = c("Non-surgical (conservative)", "Indicated for anterior cervical fusion / posterior decompression but unfit / declines", "3. Target population for surgery")),
         n = c(tg, nd - tg, mean(colSums(md$nonsurgical[idx, , drop = FALSE]))))
})) |> mutate(Family = fct_reorder(Family, n, .fun = sum))
p_path <- ggplot(fam_plot, aes(Family, n, fill = Pathway)) + geom_col() + coord_flip() +
  scale_fill_manual(values = colors_cema[c(1, 4, 2)]) + scale_y_continuous(labels = comma) +
  labs(title = "Population in need by pathway: conservative, Indicated for anterior cervical fusion / posterior decompression, target population (Method 1)",
       x = NULL, y = "Patients per year") + theme_cema
ggsave(file.path(PLOT_DIR, "Pathway_Split_by_Family.png"), p_path, width = 12, height = 7, dpi = 300, bg = "white")

p_meth <- annual_tab |> ggplot(aes(Year, target_mean, colour = Method)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = pal) + scale_y_continuous(labels = comma) +
  labs(title = "Annual target population for anterior cervical fusion / posterior decompression by method", x = NULL, y = "Patients") + theme_cema
ggsave(file.path(PLOT_DIR, "Target_Population_by_Year_and_Method.png"), p_meth, width = 12, height = 7, dpi = 300, bg = "white")

# -----------------------------------------------------------------------------
# 12. EXPORT TO EXCEL AND DRAWS
# -----------------------------------------------------------------------------

cat("\n[12] Exporting...\n")

wb <- createWorkbook()
header_style <- createStyle(fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
                            halign = "center", valign = "center", border = "Bottom", borderColour = "#FFFFFF",
                            fontSize = 11, fontName = "Calibri", wrapText = TRUE)
write_sheet <- function(wb, sheet_name, data_df) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet = sheet_name, x = as.data.frame(data_df), startRow = 1,
                 tableStyle = "TableStyleMedium2", headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

IN <- function(d) mutate(d, `Intervention No` = INTERVENTION_ID)
# ---- PART A: burden of disease, all listed conditions ----------------------------------
write_sheet(wb, "Burden_Summary_by_Method", IN(burden_tab))
write_sheet(wb, "Burden_by_Group", IN(burden_group))
write_sheet(wb, "Burden_Annual", IN(burden_annual))
write_sheet(wb, "ASR_Summary", IN(asr_summary))
write_sheet(wb, "County_Burden", county_burden)
write_sheet(wb, "Burden_GBD_Hierarchy", IN(hier_burden |> mutate(Level = as.character(Level))))
write_sheet(wb, "Record_Reconciliation", recon)
write_sheet(wb, "Records_Complete", spine_complete |> filter(method == "M1_Facility"))
write_sheet(wb, "Records_Complete_AllMethods", spine_complete)
write_sheet(wb, "ICD_Category_Summary", spine_raw |> count(family, group, Year, mode) |>
              pivot_wider(names_from = mode, values_from = n, values_fill = 0) |> IN())
# ---- PART B: population in need ----------------------------------------------------------
write_sheet(wb, "Population_in_Need", IN(need_tab))
write_sheet(wb, "Need_by_Group", IN(need_group))
write_sheet(wb, "Need_Annual", IN(need_annual))
write_sheet(wb, "Need_by_County", IN(county_need))
# ---- PART C: target population for surgery -----------------------------------------------
write_sheet(wb, "Target_Population", IN(target_tab))
write_sheet(wb, "Target_by_Group", IN(target_group |> dplyr::select(-target_mean)))
write_sheet(wb, "Target_Annual", IN(target_annual |> dplyr::select(-target_mean)))
write_sheet(wb, "Target_by_County", IN(county_target))
if (!is.null(surgery_check)) write_sheet(wb, "Target_vs_Observed_Surgery", surgery_check)
write_sheet(wb, "Triangulation_Claims", triangulation)
# ---- Overview, distributions and evidence ---------------------------------------------------
write_sheet(wb, "Three_Tier_Overview", IN(three_tier))
write_sheet(wb, "Distributions_All_Metrics", dist_tab |> mutate(across(where(is.numeric), ~ round(.x, 3))))
write_sheet(wb, "Surgical_Fraction_Evidence", GROUPS |>
              transmute(Family = family, Group = group, `In-scope fraction` = sp, `In-scope 95% range` = paste(sp_lo, "-", sp_hi),
                        `Surgical fraction` = su, `Surgical 95% range` = paste(su_lo, "-", su_hi),
                        `Disability weight` = dw, Basis = basis))
write_sheet(wb, "Literature_Sources", LITERATURE |> bind_rows(tibble(
  Topic = "Fit for and accepting the procedure (Tier 3)",
  Finding = paste0(ELIG_NOTE, " Central fraction ", ELIG$mean, " (", ELIG$lo, "-", ELIG$hi, ") is an ASSUMPTION"),
  Source = ELIG_SRC)))
if (!is.null(observed_surgery)) write_sheet(wb, "Observed_Procedure", observed_surgery)
write_sheet(wb, "Bayesian_Model_Status", bayes_status)

# Overall draws for the surgical target (all methods, one column per method)
draws_wide <- as_tibble(lapply(overall_draws, function(o) o$`Tier 3: Target population for surgery`))
names(draws_wide) <- unname(METHOD_LABELS[names(draws_wide)])
write_sheet(wb, "Draws_Surgical_Target", draws_wide |> mutate(draw = row_number(), .before = 1))

metadata <- tibble(
  Parameter = c("Disease", "ICD-11 codes", "Intervention", "Methods applied", "Draws per method",
                "Case adjustment (M1-M5, M1b)", "Bayesian M6", "Bayesian M7", "Classical uncertainty",
                "In-scope / surgical fractions", "Tier 1 / Tier 2", "Tier 3 target population for surgery",
                "Disability weights", "YLD", "YLL", "DALYs", "Rates", "Age standardisation", "PAF",
                "Data source", "Triangulation", "Time period", "Date generated", "R version"),
  Value = c(DISEASE_CONFIG$label, DISEASE_CONFIG$icd11, INTERVENTION_ID,
            paste(METHOD_LABELS[METHODS], collapse = "; "), as.character(N_DRAWS),
            "Reported tracker records divided by the method's weight (facility, catchment, bed capacity, level 4-6 reporting rate, MOH 718 reporting rate), rounded per stratum",
            "INLA negative binomial, age band + year fixed effects, BYM2 county spatial effect (PC priors 0.76/0.01 and 0.5/0.5), offset log(population), M1-adjusted counts on the full county x age band x year grid; fitted per clinical family; 1000 posterior samples",
            if ("M7_BRMS_HM" %in% METHODS) "brms negative binomial: age band + year fixed effects, county and county-by-year random effects, offset log(population) with intercept prior centred on the family's crude rate; 4 chains x 750 post-warmup draws, 1000 sampled" else "Not run",
            "Gamma(raw + 0.5) draws on reported records, scaled by each stratum's adjustment factor (Jeffreys Poisson); deaths and YLL share the same scale draw",
            "Beta distributions built from a literature-anchored mean and 95% plausible range per clinical group; the SAME draws are used for every method",
            "Tier 1 = cases x in-scope fraction (share of the code that is in the population in need). Tier 2 = Tier 1 x surgical-indication fraction (clinical indication, not current operative practice)",
            paste0("Tier 3 = Tier 2 x fraction fit for and accepting surgery (Beta mean ", ELIG$mean, ", range ", ELIG$lo, "-", ELIG$hi, ")"),
            DISEASE_CONFIG$dw_source,
            "Cases x disability weight of the group", "Deaths x life expectancy of county-sex-age-year stratum (CEMA population/life-expectancy table)",
            "YLL + YLD", paste("Per 100,000 of the mean annual Kenya population:", fmt_n(AVG_POP)),
            "Direct, WHO World Standard Population 2000-25", DISEASE_CONFIG$rr_source,
            "DHIS2 M&M Tracker (no KHIS aggregate series exists for these codes)",
            "SHA claims (Cache/claims_by_condition.rds, lower bound) and SHA aggregated utilization of anterior cervical fusion / posterior decompression interventions Jul 2025-Jun 2026",
            paste(YEAR_START, "-", YEAR_END), format(Sys.Date(), "%d %B %Y"), as.character(getRversion())))
write_sheet(wb, "Metadata", metadata)
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\nExcel saved:\n  ", normalizePath(OUTPUT_FILE), "\n")

# Full draws (every method x metric x group) for downstream use
saveRDS(list(methods = METHODS, labels = METHOD_LABELS, groups = GROUPS, years = YEARS,
             fractions = list(spinal = FR_SP, surgical = FR_SU, eligible = FR_EL), draws = method_draws,
             avg_pop = AVG_POP, generated = Sys.time()), DRAWS_FILE)
cat("Draws saved:\n  ", normalizePath(DRAWS_FILE), "\n")

# -----------------------------------------------------------------------------
# 13. CONSOLE SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("anterior cervical fusion / posterior decompression - FINAL SUMMARY (", YEAR_START, "-", YEAR_END, ")\n", sep = "")
cat(rep("=", 100), "\n\n", sep = "")
cat("Records:", nrow(spine_raw), "| Population:", fmt_n(AVG_POP), "\n\n")
cat("\nPART B - population in need:\n"); print(need_tab, width = 250)
cat("\nPART C - target population for surgery:\n"); print(target_tab, width = 250)
cat("\nThree-tier summary (central = median of the adjusted methods):\n"); print(three_tier, width = 250)
cat("\nANALYSIS COMPLETE -", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")

if (interactive()) {
  View(burden_tab); View(need_tab); View(target_tab); View(three_tier); View(triangulation)
}


## Distribution in the country


# =============================================================================
# END OF ANALYSIS - anterior cervical fusion / posterior decompression BURDEN OF DISEASE
# =============================================================================
