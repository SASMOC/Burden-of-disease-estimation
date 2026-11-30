# =============================================================================
# SPINAL FUSION WITH IMPLANTS (II / III / IV LEVEL) - BURDEN OF DISEASE, POPULATION IN NEED,
# TARGET POPULATION, CALIBRATED TO SHA FUSION UTILIZATION
# Built from surgery_spine.R. Differences: code set = the ICD-11 codes listed in the target-population
# sheet PLUS the codes of the conditions it names (stenosis, spondylolisthesis, fractures, radiculopathy);
# the surgical fraction is the share needing INSTRUMENTED FUSION; the target is reconciled with observed
# SHA fusion patients (II + III + IV level packages are mutually exclusive, so their sum is the floor)
# and then split into II / III / IV level with the SHA-19 claim shares (section 10c).
# ---- original header -------------------------------------------------------
# =============================================================================
# The ICD-11 codes supplied for spinal surgery are conditions that CAN reach the
# spine service, but they do not all need an operation (many are managed
# conservatively, some are not spinal at all - e.g. pelvic fractures, brachial
# plexus). This script therefore:
#
#   1. Classifies every code into a clinical group (SPINE_MAP, section 2) with
#        - spinal fraction : share of the code's cases that are truly spinal
#        - surgical fraction: share of spinal cases with a SURGICAL INDICATION
#      each carried as a Beta distribution built from a literature-anchored mean
#      and plausible range (sources in the 'Literature_Sources' sheet).
#   2. Estimates the burden (cases, deaths, YLL, YLD, DALYs, rates) with EIGHT
#      methods: Unadjusted, M1 Facility, M2 Catchment, M3 Bed capacity,
#      M1b Level 4-6, M5 MOH 718, M6 Bayesian spatial hierarchical (INLA BYM2,
#      negative binomial) and M7 Bayesian hierarchical (brms, county and
#      county-by-year random effects, negative binomial).
#   3. Carries FULL DISTRIBUTIONS (N_DRAWS draws) for every method and metric:
#        Bayesian methods  : posterior draws
#        Classical methods : Gamma-Poisson draws on the reported records, scaled
#                            by the method's own adjustment factor
#      and propagates them, together with the Beta draws for the spinal and
#      surgical fractions, into:
#        POPULATION IN NEED   = spinal cases (everyone needing spine care)
#        TARGET POPULATION    = spinal cases with a surgical indication
#        NON-SURGICAL         = the remainder (conservative pathway)
#   4. Cross-checks the surgical target against observed spine-surgery
#      utilization (SHA aggregated utilization) and SHA claims.
#
# Surgical fractions describe CLINICAL INDICATION, not what is currently
# performed in Kenya (operative rates in sub-Saharan Africa are limited by
# access and implant cost, so they are deliberately not used as the fraction).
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

INTERVENTION_ID <- "INTERV-SPINAL-FUSION-III-IV"   # TODO: replace with the registered intervention number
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

# The sheet lists the ICD-11 codes below for IV level (first nine) and III level (all twelve), but the CONDITIONS
# it names also include spinal stenosis (FA82), spondylolisthesis (FA84), cervical fracture (NA22), lumbar
# fracture (NB52.0) and radiculopathy (8B93), whose codes are missing from the list. Using only the listed codes
# leaves ~90 tracker records in 2022-25, so the code set here is the listed codes PLUS the codes of the named conditions.
DISEASE_CONFIG <- list(
  label      = "Spinal fusion with implants (II-IV level) - population in need and target population",
  code_pattern = paste0("^(fa70\\.[01]|fa80|fa81|fa82|fa84|na22|nb52\\.0|8b93(\\.[068yz])?$|",
                        "nc30\\.[03]|fb00\\.0|ld20\\.2|fc01\\.70)"),
  icd11      = paste0("Listed: NC30.0, NC30.3, FA80.4, FA80.3, FA81.0, FA80.2, FA80.0, FA70.1, FA70.0 (+ FB00.0, LD20.2, FC01.70 for III level). ",
                      "Added for the named conditions: FA80 (all), FA81, FA82, FA84, NA22, NB52.0, 8B93"),
  rr         = 1.0,
  rr_source  = "No attributable-risk exposure defined (RR = 1, PAF = 0 by construction)",
  year_start = YEAR_START, year_end = YEAR_END,
  dw_source  = paste("GBD 2019 low back pain states: moderate 0.054, severe without leg pain 0.272",
                     "(GBD 2019 supplement). 0.272 is used as the proxy for nerve-involving",
                     "degenerative disease and spinal fractures; spinal-cord-lesion weights are NOT",
                     "applied (no cord-injury information in the tracker)")
)

# Each row: first matching regex (on lower-case Final_Code) wins.
#  sp = spinal fraction; su = share of spinal cases needing SPINAL FUSION WITH IMPLANTS
#  = P(surgical indication) x P(instrumented fusion | surgery), each (mean, lo, hi); bounds multiplied (conservative).
SM <- function(rule, family, group, sp, sp_lo, sp_hi, su, su_lo, su_hi, dw, basis)
  tibble(rule, family, group, sp, sp_lo, sp_hi, su, su_lo, su_hi, dw, basis)
FU <- function(rule, family, group, sg, fu, dw, basis, sp = c(1, 1, 1)) {   # sg, fu = c(mean, lo, hi)
  SM(rule, family, group, sp[1], sp[2], sp[3], sg[1] * fu[1], sg[2] * fu[2], sg[3] * fu[3], dw, basis)
}

SPINE_MAP <- bind_rows(
  FU("^fa70\\.1", "Spinal deformity", "Scoliosis (FA70.1)", c(.15, .05, .30), c(.95, .90, 1),
     .054, "Surgery after observation 13-28% and after bracing 1-43% (systematic reviews); corrective surgery is instrumented fusion"),
  FU("^fa70\\.0", "Spinal deformity", "Kyphosis (FA70.0)", c(.10, .03, .25), c(.80, .60, .95),
     .054, "ASSUMPTION - Scheuermann / postural kyphosis largely non-operative; operated cases are usually instrumented"),
  FU("^fa80\\.3", "Degenerative disc and spine", "Cervical disc degeneration with nerve involvement (FA80.3)", c(.26, .15, .40), c(.60, .40, .80),
     .272, "Rochester cohort (Radhakrishnan 1994): 26% of cervical radiculopathy had surgery; fusion share ASSUMPTION (anterior fusion usual)"),
  FU("^fa80\\.[02]", "Degenerative disc and spine", "Cervical disc degeneration without nerve involvement (FA80.0, FA80.2)", c(.10, .03, .20), c(.50, .30, .70),
     .054, "ASSUMPTION - surgery reserved for failed conservative care or progressive myelopathy"),
  FU("^fa80\\.[4-7]", "Degenerative disc and spine", "Thoracic disc degeneration (FA80.4-FA80.7)", c(.10, .05, .20), c(.50, .30, .70),
     .054, "ASSUMPTION - thoracic disc surgery uncommon; extrapolated from lumbar / cervical series"),
  FU("^fa80", "Degenerative disc and spine", "Lumbar and unspecified disc degeneration (FA80.1, FA80.8-FA80.B, FA80, FA80.Y/Z)", c(.15, .05, .35), c(.35, .20, .50),
     .272, "Sciatica: <5% (150-case series) to 30-39% (SPORT crossover, Sciatica trial) have surgery; fusion in a minority of lumbar disc operations (ASSUMPTION)"),
  FU("^fa81\\.0", "Spondylolysis, listhesis and stenosis", "Spondylolysis with slippage (FA81.0)", c(.25, .10, .40), c(.80, .60, .95),
     .272, "ASSUMPTION - slippage progresses to listhesis; surgery is fusion for instability / persistent radiculopathy"),
  FU("^fa81", "Spondylolysis, listhesis and stenosis", "Spondylolysis without slippage / unspecified (FA81, FA81.1, FA81.Z)", c(.05, .01, .15), c(.60, .40, .80),
     .054, "ASSUMPTION - mostly conservative (activity modification, bracing, physiotherapy)"),
  FU("^fa82", "Spondylolysis, listhesis and stenosis", "Spinal stenosis (FA82)", c(.30, .15, .45), c(.40, .25, .55),
     .272, "SPORT: ~40% of non-surgical arm crossed to surgery at 1 year; fusion accompanies decompression in about 40% of stenosis surgery (ASSUMPTION)"),
  FU("^fa84", "Spondylolysis, listhesis and stenosis", "Spondylolisthesis (FA84)", c(.30, .15, .45), c(.85, .70, .95),
     .272, "SPORT degenerative spondylolisthesis: 43-57% crossover to surgery; fusion is the standard operation (ASSUMPTION on share)"),
  FU("^na22", "Spinal fracture", "Fracture of neck / cervical vertebrae (NA22)", c(.35, .20, .50), c(.60, .40, .80),
     .272, "ASSUMPTION anchored to AO type B/C (unstable) fractures being surgical; stable fractures collared / halo"),
  FU("^nb52\\.0", "Spinal fracture", "Fracture of lumbar vertebra (NB52.0)", c(.30, .15, .50), c(.60, .40, .80),
     .272, "Thoracolumbar: stable fractures often non-operative; AO B/C, deficit or canal compromise operative, usually with instrumentation (CNS guideline, Cochrane CD005079)"),
  FU("^nc30\\.[03]", "Spinal fracture", "Spinal fracture codes supplied in the sheet (NC30.0, NC30.3)", c(.30, .15, .50), c(.60, .40, .80),
     .272, "Codes taken from the supplied list (ICD-11 title not verified); treated as spinal fracture"),
  FU("^8b93", "Radiculopathy", "Radiculopathy - compressive, disc or spondylotic (8B93, 8B93.0/.6/.8/.Y/.Z)", c(.20, .10, .35), c(.15, .05, .30),
     .272, "Cervical radiculopathy 26% (Rochester); lumbar sciatica <5-39%; most operations are discectomy / decompression, not fusion"),
  FU("^(fb00\\.0|ld20\\.2|fc01\\.70)", "Other listed codes (III level only)", "FB00.0, LD20.2, FC01.70 (listed for III level)", c(.15, .03, .35), c(.60, .30, .85),
     .054, "Codes taken from the supplied list (ICD-11 titles not verified); ASSUMPTION - mixed congenital / deformity codes, instrumented when operated")
) |>
  mutate(rule_no = row_number())

# Tier 3 parameter: share of people WITH a fusion indication who are fit for and accept the operation.
# Evidence: 23% of a prospective stenosis cohort declined surgery (29/125). Central 0.75, range 0.60-0.88 (ASSUMPTION).
ELIG <- list(mean = 0.75, lo = 0.60, hi = 0.88)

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

# Literature behind the surgical fractions (written to the workbook)
LITERATURE <- tibble(
  Topic = c("Lumbar disc herniation / sciatica", "Lumbar disc herniation / sciatica", "Lumbar disc herniation / sciatica",
            "Cervical radiculopathy", "Cervical myelopathy", "Lumbar stenosis / degenerative spondylolisthesis",
            "Scoliosis", "Thoracolumbar fractures", "Spine trauma in Africa", "Spinal fracture frequency in trauma",
            "Disability weights"),
  Finding = c("150-case natural-history series: ~80% conservative, ~15% pain-block, <5% microdiscectomy",
              "Lille cohort (n=405): 34.8% surgery within 1 year of hospitalisation; Sciatica trial 39% and SPORT 30% of non-operative arm had surgery",
              "Most disc protrusions resolve spontaneously; only a small proportion need decompression",
              "Rochester cohort (n=561): 26% had surgery; ~90% asymptomatic or mildly incapacitated at follow-up",
              "Mild CSM: 26.9% deteriorated and had surgery over follow-up; severe myelopathy benefits more from surgery; evidence for mild-moderate disease insufficient",
              "SPORT: ~40% crossover to surgery at 1 year (stenosis); 43-57% for degenerative spondylolisthesis",
              "Surgery rates 13-28% after observation and 1-43% after bracing (pooled difference not significant)",
              "Stable fractures often non-operative; surgery for AO B/C, major canal compromise, kyphosis or neurological deficit; evidence conflicting for neurologically intact burst fractures",
              "Operative rates in sub-Saharan Africa are low because of access and implant cost - NOT used as the clinical-need fraction",
              "Spinal fracture in 4.5% of Iranian trauma admissions; spinal cord injury ~17% in a small Mexican polytrauma series",
              "GBD 2019 low back pain: mild 0.020, moderate 0.054, severe without leg pain 0.272 (0.182-0.373), severe with leg pain 0.325"),
  Source = c("https://www.scielo.br/j/coluna/a/DbJtCWCVnDVJyvzqwjnTpCq/?lang=en",
             "https://hal.univ-lille.fr/hal-04419301/document ; https://jss.amegroups.org/article/view/5872/html",
             "https://pubmed.ncbi.nlm.nih.gov/1440010/",
             "https://pubmed.ncbi.nlm.nih.gov/8186959/ (Radhakrishnan 1994, Rochester)",
             "https://www.ncbi.nlm.nih.gov/pmc/articles/PMC3786935/",
             "https://www.urmc.rochester.edu/MediaLibraries/URMCMedia/SOAR/documents/Weinstein-J-N-et-al-lumbar-degenerative-spondylolisthesis-SPORT.pdf",
             "https://www.thieme-connect.de/products/ejournals/abstract/10.1055/s-0030-1267102",
             "https://www.cns.org/guidelines/browse-guidelines-detail/9-operative-versus-nonoperative-treatment ; https://cochranelibrary.com/cdsr/doi/10.1002/14651858.CD005079",
             "https://www.ijssurgery.com/content/ijss/18/2/186.full.pdf",
             "https://www.ncbi.nlm.nih.gov/pmc/articles/PMC11420553/",
             "https://pmc.ncbi.nlm.nih.gov/articles/PMC9477009 ; GBD 2019 supplement")
)

OUTPUT_CONFIG <- list(dir = "Outputs", prefix = "spinal fusion with implants III and IV level listed ICD11",
                      date_stamp = format(Sys.Date(), "%Y%m%d"))
if (!dir.exists(OUTPUT_CONFIG$dir)) dir.create(OUTPUT_CONFIG$dir, recursive = TRUE)
OUTPUT_FILE <- file.path(OUTPUT_CONFIG$dir,
                         paste0(OUTPUT_CONFIG$prefix, "_", OUTPUT_CONFIG$date_stamp, ".xlsx"))
DRAWS_FILE  <- file.path(OUTPUT_CONFIG$dir,
                         paste0(OUTPUT_CONFIG$prefix, "_draws_", OUTPUT_CONFIG$date_stamp, ".rds"))
PLOT_DIR    <- file.path(OUTPUT_CONFIG$dir, "Plots", "Spinal_Fusion_Levels")
dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)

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
# 5. DATA PREPARATION - SPINE RECORDS FROM THE DHIS2 M&M TRACKER
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("SPINE CONDITIONS - BURDEN OF DISEASE, POPULATION IN NEED, TARGET POPULATION FOR SURGERY\n")
cat(rep("=", 100), "\n\n", sep = "")
cat("[1] Extracting spine records from DHIS2...\n")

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
    group_by(family) |> mutate(share = v / pmax(sum(v), 1e-12)) |> ungroup()   # NB safe_div() is scalar-only on its denominator here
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
  spinal <- cases * FR_SP                             # TIER 1: spine conditions (truly spinal cases)
  needs  <- spinal * FR_SU                            # TIER 2: population in need of surgery (surgical indication)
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
    `Tier 1: Spine conditions (spinal cases)` = spinal,
    `Tier 2: Population in need of surgery` = needs,
    `Tier 3: Target population for surgery` = target,
    `Non-surgical (conservative) population` = nons,
    `Share of spine conditions needing surgery (%)` = ifelse(spinal > 0, needs / spinal * 100, 0),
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
# PART A - BURDEN OF DISEASE OF ALL LISTED SPINE CONDITIONS (every code supplied)
# =============================================================================
# Cases, deaths, YLL, YLD, DALYs and rates for ALL reported codes, before any
# attribution to spinal surgery. Population in need and target population are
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

# =============================================================================
# PART B - POPULATION IN NEED (spine conditions -> in need of surgery)
# =============================================================================
need_tab <- bind_rows(lapply(METHODS, function(mt) {
  o <- overall_draws[[mt]]
  tibble(Method = METHOD_LABELS[[mt]],
         `Reported-code cases/yr` = ci_of(o, "cases"),
         `Spine conditions/yr (spinal cases)` = ci_of(o, "Tier 1: Spine conditions (spinal cases)"),
         `In need of surgery/yr` = ci_of(o, "Tier 2: Population in need of surgery"),
         `Managed non-surgically/yr` = ci_of(o, "Non-surgical (conservative) population"),
         `% of spine conditions needing surgery` = ci_of(o, "Share of spine conditions needing surgery (%)", fmt_p),
         `In need of surgery per 100k` = ci_of(o, "Tier 2 per 100k", fmt_r))
}))
need_group <- bind_rows(lapply(METHODS, function(mt) {
  md <- method_draws[[mt]]
  bind_rows(lapply(seq_len(G), function(g) {
    ci <- function(x) fmt_ci_n(mean(x), quantile(x, .025), quantile(x, .975))
    tibble(Method = METHOD_LABELS[[mt]], Family = GROUPS$family[g], Group = GROUPS$group[g],
           `Spinal fraction` = GROUPS$sp[g], `Surgical-indication fraction` = GROUPS$su[g],
           `Reported-code cases/yr` = ci(md$cases[g, ]), `Spine conditions/yr` = ci(md$spinal[g, ]),
           `In need of surgery/yr` = ci(md$needs[g, ]), `Managed non-surgically/yr` = ci(md$nonsurgical[g, ]))
  }))
}))
need_annual <- bind_rows(lapply(METHODS, function(mt) {
  cy <- DR[[mt]]$cases
  bind_rows(lapply(seq_len(ny), function(y) {
    t1 <- colSums(cy[, y, ] * FR_SP); nd <- colSums(cy[, y, ] * FR_SP * FR_SU)
    tibble(Method = METHOD_LABELS[[mt]], Year = YEARS[y],
           `Spine conditions` = fmt_ci_n(mean(t1), quantile(t1, .025), quantile(t1, .975)),
           `In need of surgery` = fmt_ci_n(mean(nd), quantile(nd, .025), quantile(nd, .975)))
  }))
}))
county_need <- spine_complete |> filter(method == "M1_Facility") |>
  group_by(county) |>
  summarise(`Spine conditions/yr (expected)` = sum(cases * sp) / ny,
            `In need of surgery/yr (expected)` = sum(cases * sp * su) / ny, .groups = "drop") |>
  left_join(county_pop, by = "county") |>
  mutate(`In need of surgery per 100k` = safe_div(`In need of surgery/yr (expected)`, Population) * 1e5) |>
  arrange(desc(`In need of surgery/yr (expected)`))

# =============================================================================
# PART C - TARGET POPULATION FOR SURGERY (in need x fit for and accepting surgery)
# =============================================================================
target_tab <- bind_rows(lapply(METHODS, function(mt) {
  o <- overall_draws[[mt]]
  tibble(Method = METHOD_LABELS[[mt]],
         `In need of surgery/yr` = ci_of(o, "Tier 2: Population in need of surgery"),
         `Target population for surgery/yr` = ci_of(o, "Tier 3: Target population for surgery"),
         `% of those in need who are the target` = ci_of(o, "Share of those in need who are the target (%)", fmt_p),
         `Target per 100k` = ci_of(o, "Tier 3 per 100k", fmt_r))
}))
target_group <- bind_rows(lapply(METHODS, function(mt) {
  md <- method_draws[[mt]]
  bind_rows(lapply(seq_len(G), function(g) {
    ci <- function(x) fmt_ci_n(mean(x), quantile(x, .025), quantile(x, .975))
    tibble(Method = METHOD_LABELS[[mt]], Family = GROUPS$family[g], Group = GROUPS$group[g],
           `In need of surgery/yr` = ci(md$needs[g, ]), `Target population for surgery/yr` = ci(md$target[g, ]),
           target_mean = mean(md$target[g, ]))
  }))
}))
target_annual <- bind_rows(lapply(METHODS, function(mt) {
  cy <- DR[[mt]]$cases
  bind_rows(lapply(seq_len(ny), function(y) {
    nd <- colSums(cy[, y, ] * FR_SP * FR_SU); sg <- nd_el <- colSums(cy[, y, ] * FR_SP * FR_SU * FR_EL)
    tibble(Method = METHOD_LABELS[[mt]], Year = YEARS[y],
           `In need of surgery` = fmt_ci_n(mean(nd), quantile(nd, .025), quantile(nd, .975)),
           `Target population for surgery` = fmt_ci_n(mean(sg), quantile(sg, .025), quantile(sg, .975)),
           target_mean = mean(sg))
  }))
}))
county_target <- county_need |>
  mutate(`Target for surgery/yr (expected)` = `In need of surgery/yr (expected)` * ELIG$mean,
         `Target per 100k` = safe_div(`Target for surgery/yr (expected)`, Population) * 1e5) |>
  dplyr::select(county, Population, `Target for surgery/yr (expected)`, `Target per 100k`) |>
  arrange(desc(`Target for surgery/yr (expected)`))
annual_tab <- target_annual   # used by the plots

# Three-tier overview: how the numbers narrow from all reported codes to the surgical target.
# Unadjusted = floor (tracker records only); central = median of the adjusted methods (M1-M7).
ADJ <- setdiff(METHODS, "Unadjusted")
tier_names <- c("cases", "Tier 1: Spine conditions (spinal cases)", "Tier 2: Population in need of surgery",
                "Tier 3: Target population for surgery")
tier_labels <- c("A. Burden: all reported codes (cases)", "B1. Spine conditions (spinal cases)",
                 "B2. Population in need of surgery", "C. Target population for surgery")
three_tier <- bind_rows(lapply(seq_along(tier_names), function(i) {
  tn <- tier_names[i]
  mm <- sapply(METHODS, function(m) mean(overall_draws[[m]][[tn]]))
  lo <- sapply(METHODS, function(m) unname(quantile(overall_draws[[m]][[tn]], .025)))
  hi <- sapply(METHODS, function(m) unname(quantile(overall_draws[[m]][[tn]], .975)))
  tibble(Tier = tier_labels[i],
         `Unadjusted (floor)` = fmt_n(mm["Unadjusted"]),
         `Central: median of adjusted methods` = fmt_n(median(mm[ADJ])),
         `Range of adjusted-method means` = paste(fmt_n(min(mm[ADJ])), "-", fmt_n(max(mm[ADJ]))),
         `Widest 95% interval across methods` = paste(fmt_n(min(lo[ADJ])), "-", fmt_n(max(hi[ADJ]))),
         `Per 100,000` = fmt_r(median(mm[ADJ]) / AVG_POP * 1e5),
         `Bayesian M6 mean (95% CrI)` = fmt_ci_n(mm["M6_INLA_BYM2"], lo["M6_INLA_BYM2"], hi["M6_INLA_BYM2"]))
}))


# -----------------------------------------------------------------------------
# 10. TRIANGULATION: SHA CLAIMS AND OBSERVED SPINE-SURGERY UTILIZATION
# -----------------------------------------------------------------------------

cat("\n[10] Triangulating against SHA claims and observed spine-surgery utilization...\n")

PREFIX_FAMILY <- tribble(
  ~cond, ~family,
  "fa80", "Degenerative disc and spine", "fa81", "Spondylolysis, listhesis and stenosis", "fa82", "Spondylolysis, listhesis and stenosis",
  "fa84", "Spondylolysis, listhesis and stenosis", "fa70", "Spinal deformity", "8b93", "Radiculopathy",
  "na22", "Spinal fracture", "nb52", "Spinal fracture", "nc30", "Spinal fracture")

claims_tab <- tryCatch(readRDS("Cache/claims_by_condition.rds")$tab, error = function(e) NULL)
util_path <- "claims data /Aggregated_utilization_data_Jul2025-Jun2026-services.xlsx"
SURGERY_REGEX <- "^spinal fusions with implants (ii|iii|iv) level"   # mutually exclusive level packages
util_raw <- tryCatch({
  u <- readxl::read_excel(util_path); names(u) <- c("icd", "intervention", "patients", "encounters"); u
}, error = function(e) NULL)

observed_surgery <- NULL
if (!is.null(util_raw)) {
  observed_surgery <- util_raw |>
    filter(str_detect(str_to_lower(intervention), SURGERY_REGEX)) |>
    arrange(desc(patients))
  cat("   Observed spine-surgery interventions (Jul 2025 - Jun 2026): ", nrow(observed_surgery),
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
                        `Spine conditions/yr (M1)` = fam_mean("M1_Facility", "spinal"),
                        `In need of surgery/yr (M1)` = fam_mean("M1_Facility", "needs"),
                        `Target for surgery/yr (M1)` = fam_mean("M1_Facility", "target"),
                        `Target for surgery/yr (M6 INLA)` = fam_mean("M6_INLA_BYM2", "target"))
if ("M7_BRMS_HM" %in% METHODS) triangulation$`Target for surgery/yr (M7 brms)` <- fam_mean("M7_BRMS_HM", "target")
if (!is.null(claims_family)) triangulation <- triangulation |> left_join(claims_family, by = c("Family" = "family"))

surgery_check <- NULL
if (!is.null(observed_surgery) && nrow(observed_surgery) > 0) {
  obs_hi <- sum(observed_surgery$patients); obs_lo <- obs_hi * 0.95   # II/III/IV packages are different operations; 5% allowance for repeat fusion
  tmean <- sapply(METHODS, function(m) mean(overall_draws[[m]]$`Tier 3: Target population for surgery`))
  surgery_check <- tibble(
    Method = unname(METHOD_LABELS[METHODS]),
    `Target population for surgery/yr (mean)` = unname(tmean),
    `Observed fusion patients (lower: 95% of sum)` = obs_lo,
    `Observed fusion patients (II+III+IV level, sum)` = obs_hi,
    `Implied unmet need (target - sum of observed)` = pmax(unname(tmean) - obs_hi, 0),
    `Observed as % of target (upper bound)` = obs_hi / unname(tmean) * 100)
  cat("\n=== Surgical target vs observed spine surgery ===\n"); print(surgery_check, width = 250)
}

# ---- 10b. Reconciliation with observed surgery -------------------------------------------------
# The M&M tracker is an inpatient morbidity/mortality system and under-captures elective spine disease, so
# a tracker-based need can fall BELOW the number of patients actually operated on. People already operated
# on had a surgical indication, so observed surgery is a hard floor on the target population. Each draw of the
# floor is uniform between the largest single procedure (all other procedures are the same patients) and the
# sum of procedures (no patient has two); the reconciled target is max(model draw, floor draw) and the
# reconciled need is max(model need, reconciled target / fit-and-accepting fraction).
recon_tab <- NULL
if (!is.null(observed_surgery) && nrow(observed_surgery) > 0) {
  set.seed(24)
  floor_draw <- runif(S, obs_lo, obs_hi)
  for (m in METHODS) {
    o <- overall_draws[[m]]
    tr <- pmax(o$`Tier 3: Target population for surgery`, floor_draw)
    overall_draws[[m]]$`Tier 3 reconciled` <- tr
    overall_draws[[m]]$`Tier 2 reconciled` <- pmax(o$`Tier 2: Population in need of surgery`, tr / FR_EL[1, ])
    overall_draws[[m]]$`Floor binding` <- as.numeric(floor_draw > o$`Tier 3: Target population for surgery`)
  }
  recon_tab <- bind_rows(lapply(METHODS, function(m) {
    o <- overall_draws[[m]]
    tibble(Method = METHOD_LABELS[[m]],
           `In need of surgery/yr (tracker model)` = ci_of(o, "Tier 2: Population in need of surgery"),
           `In need of surgery/yr (reconciled)` = ci_of(o, "Tier 2 reconciled"),
           `Target population/yr (tracker model)` = ci_of(o, "Tier 3: Target population for surgery"),
           `Target population/yr (reconciled)` = ci_of(o, "Tier 3 reconciled"),
           `Reconciled target per 100k` = ci_of(o, "Tier 3 reconciled", fmt_r) |> (\(x) x)(),
           `% of draws where observed surgery exceeds the model` = fmt_p(mean(o$`Floor binding`) * 100))
  }))
  recon_tab$`Reconciled target per 100k` <- sapply(METHODS, function(m) {
    x <- overall_draws[[m]]$`Tier 3 reconciled` / AVG_POP * 1e5; fmt_ci(mean(x), quantile(x, .025), quantile(x, .975), fmt_r) })
  cat("\n=== Reconciled with observed spine surgery (floor ", fmt_n(obs_lo), " - ", fmt_n(obs_hi), " patients/yr) ===\n", sep = "")
  print(recon_tab |> dplyr::select(Method, 3, 5, 7), width = 250)
  for (k in c("Tier 2 reconciled", "Tier 3 reconciled")) {
    mm <- sapply(METHODS, function(m) mean(overall_draws[[m]][[k]]))
    lo <- sapply(METHODS, function(m) unname(quantile(overall_draws[[m]][[k]], .025)))
    hi <- sapply(METHODS, function(m) unname(quantile(overall_draws[[m]][[k]], .975)))
    three_tier <- bind_rows(three_tier, tibble(
      Tier = ifelse(k == "Tier 2 reconciled", "B2*. In need of surgery - reconciled with observed surgery",
                    "C*. Target population for surgery - reconciled with observed surgery"),
      `Unadjusted (floor)` = fmt_n(mm["Unadjusted"]),
      `Central: median of adjusted methods` = fmt_n(median(mm[ADJ])),
      `Range of adjusted-method means` = paste(fmt_n(min(mm[ADJ])), "-", fmt_n(max(mm[ADJ]))),
      `Widest 95% interval across methods` = paste(fmt_n(min(lo[ADJ])), "-", fmt_n(max(hi[ADJ]))),
      `Per 100,000` = fmt_r(median(mm[ADJ]) / AVG_POP * 1e5),
      `Bayesian M6 mean (95% CrI)` = fmt_ci_n(mm["M6_INLA_BYM2"], lo["M6_INLA_BYM2"], hi["M6_INLA_BYM2"])))
  }
}


# ---- 10c. Split of the pooled fusion target into II / III / IV level ---------------------------
# The tracker cannot identify the number of levels fused, so the pooled fusion population is split with the
# SHA-19 claim shares (Oct 2024 - Sep 2026). Shares are drawn from a Dirichlet(claims + 0.5) so the split carries uncertainty.
cat("\n[10c] Splitting the pooled fusion target into II / III / IV level...\n")
LEVEL_CLAIMS <- c("II level" = 336, "III level" = 1517, "IV level" = 1898)        # SHA-19 summary (fallback)
LEVEL_PKG    <- c("II level" = "SHA-19-295", "III level" = "SHA-19-296", "IV level" = "SHA-19-297")
lv <- tryCatch({
  s <- suppressMessages(readxl::read_excel("claims data /SHA-19_Surgical_by_Intervention_County_Year_Gender_Age_data.xlsx",
                                           sheet = "Summary", col_names = FALSE, skip = 3))
  names(s) <- as.character(unlist(s[1, ])); s <- s[-1, ]
  v <- suppressWarnings(as.numeric(s$Claims[match(LEVEL_PKG, s$`Intervention code`)]))
  if (anyNA(v)) stop("package missing"); setNames(v, names(LEVEL_PKG))
}, error = function(e) LEVEL_CLAIMS)
gm <- sapply(lv, function(a) rgamma(S, a + 0.5)); LV_SHARE <- gm / rowSums(gm)    # S x 3 Dirichlet draws
cat("   SHA-19 claim shares: ", paste(names(lv), round(lv / sum(lv) * 100, 1), "%", collapse = "; "), "\n", sep = "")
level_tab <- bind_rows(lapply(METHODS, function(m) {
  o <- overall_draws[[m]]
  bind_rows(lapply(names(lv), function(l) {
    ci3 <- function(x) fmt_ci_n(mean(x), quantile(x, .025), quantile(x, .975))
    tibble(Method = METHOD_LABELS[[m]], Level = l, `SHA-19 share (%)` = round(lv[[l]] / sum(lv) * 100, 1),
           `In need of fusion/yr (computed BoD)` = ci3(o$`Tier 2: Population in need of surgery` * LV_SHARE[, l]),
           `Target/yr (computed BoD - HEADLINE)` = ci3(o$`Tier 3: Target population for surgery` * LV_SHARE[, l]),
           target_mean = mean(o$`Tier 3: Target population for surgery` * LV_SHARE[, l]),
           `SHA cross-check: target if floored at observed fusion (not headline)` = if (!is.null(o$`Tier 3 reconciled`)) ci3(o$`Tier 3 reconciled` * LV_SHARE[, l]) else NA_character_,
           target_rec_mean = if (!is.null(o$`Tier 3 reconciled`)) mean(o$`Tier 3 reconciled` * LV_SHARE[, l]) else NA_real_)
  }))
}))
lvl_obs <- tibble(Level = names(lv), `SHA-19 claims (Oct24-Sep26)` = unname(lv),
                  `SHA-19 claims per year` = round(unname(lv) * 12 / 23, 0),
                  `SHA utilization patients (Jul25-Jun26)` = sapply(names(lv), function(l) {
                    z <- observed_surgery$patients[grepl(paste0("implants ", tolower(l)), tolower(observed_surgery$intervention))]
                    if (length(z)) sum(z) else NA_real_ }))
headline_tab <- level_tab |> filter(Method != "Unadjusted") |> group_by(Level) |>
  summarise(`Computed target/yr - central (median of adjusted methods)` = round(median(target_mean)),
            `Range of adjusted-method means` = paste(round(min(target_mean)), "-", round(max(target_mean))), .groups = "drop") |>
  left_join(level_tab |> filter(Method == "Unadjusted") |> transmute(Level, `Unadjusted (tracker floor)/yr` = round(target_mean)), by = "Level") |>
  left_join(lvl_obs |> transmute(Level, `SHA-19 claims/yr (cross-check)` = `SHA-19 claims per year`,
                                 `SHA utilization patients/yr (cross-check)` = `SHA utilization patients (Jul25-Jun26)`), by = "Level") |>
  mutate(`Computed target as % of SHA claims/yr` = round(`Computed target/yr - central (median of adjusted methods)` / `SHA-19 claims/yr (cross-check)` * 100, 1))
cat("\n=== HEADLINE: computed target by level (SHA = cross-check only) ===\n"); print(headline_tab, width = 250)
cat("\n=== SHA cross-check: target if floored at observed fusion (not headline) ===\n")
print(level_tab |> filter(Method != "Unadjusted") |> group_by(Level) |>
        summarise(`median reconciled target/yr` = round(median(target_rec_mean, na.rm = TRUE))), width = 200)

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
  labs(title = "Full distribution of the annual target population for spinal surgery",
       subtitle = paste0("Kenya ", YEAR_START, "-", YEAR_END, ", ", N_DRAWS, " draws per method (burden x spinal fraction x surgical fraction x fit-and-accepting fraction)"),
       x = "Target population for surgery (patients per year)", y = "Density") + theme_cema
ggsave(file.path(PLOT_DIR, "Target_Population_Distribution_by_Method.png"), p_dens, width = 12, height = 7, dpi = 300, bg = "white")

fam_plot <- bind_rows(lapply(FAMILIES, function(fm) {
  md <- method_draws[["M1_Facility"]]; idx <- GROUPS$family == fm
  tg <- mean(colSums(md$target[idx, , drop = FALSE])); nd <- mean(colSums(md$needs[idx, , drop = FALSE]))
  tibble(Family = fm,
         Pathway = factor(c("3. Target population for surgery", "In need of surgery but unfit / declines", "Non-surgical (conservative)"),
                          levels = c("Non-surgical (conservative)", "In need of surgery but unfit / declines", "3. Target population for surgery")),
         n = c(tg, nd - tg, mean(colSums(md$nonsurgical[idx, , drop = FALSE]))))
})) |> mutate(Family = fct_reorder(Family, n, .fun = sum))
p_path <- ggplot(fam_plot, aes(Family, n, fill = Pathway)) + geom_col() + coord_flip() +
  scale_fill_manual(values = colors_cema[c(1, 4, 2)]) + scale_y_continuous(labels = comma) +
  labs(title = "Spine conditions by pathway: conservative, in need of surgery, target population (Method 1)",
       x = NULL, y = "Patients per year") + theme_cema
ggsave(file.path(PLOT_DIR, "Pathway_Split_by_Family.png"), p_path, width = 12, height = 7, dpi = 300, bg = "white")

p_meth <- annual_tab |> ggplot(aes(Year, target_mean, colour = Method)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = pal) + scale_y_continuous(labels = comma) +
  labs(title = "Annual target population for spinal surgery by method", x = NULL, y = "Patients") + theme_cema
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
write_sheet(wb, "Spine_Complete", spine_complete |> filter(method == "M1_Facility"))
write_sheet(wb, "Spine_Complete_AllMethods", spine_complete)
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
if (!is.null(recon_tab)) write_sheet(wb, "Target_Reconciled", IN(recon_tab))
if (!is.null(surgery_check)) write_sheet(wb, "Target_vs_Observed_Surgery", surgery_check)
write_sheet(wb, "Triangulation_Claims", triangulation)
write_sheet(wb, "Headline_by_Level", IN(headline_tab))
write_sheet(wb, "Fusion_by_Level", IN(level_tab |> dplyr::select(-target_rec_mean, -target_mean)))
write_sheet(wb, "Fusion_Level_Observed_SHA", lvl_obs)
# ---- Overview, distributions and evidence ---------------------------------------------------
write_sheet(wb, "Three_Tier_Overview", IN(three_tier))
write_sheet(wb, "Distributions_All_Metrics", dist_tab |> mutate(across(where(is.numeric), ~ round(.x, 3))))
write_sheet(wb, "Surgical_Fraction_Evidence", GROUPS |>
              transmute(Family = family, Group = group, `Spinal fraction` = sp, `Spinal 95% range` = paste(sp_lo, "-", sp_hi),
                        `Surgical fraction` = su, `Surgical 95% range` = paste(su_lo, "-", su_hi),
                        `Disability weight` = dw, Basis = basis))
write_sheet(wb, "Literature_Sources", LITERATURE |> bind_rows(tibble(
  Topic = "Fit for and accepting surgery (Tier 3)",
  Finding = paste0("29/125 (23%) of a prospective stenosis cohort declined surgery; fear, age and comorbidity are the main reasons. Central fraction ",
                   ELIG$mean, " (", ELIG$lo, "-", ELIG$hi, ") is an ASSUMPTION"),
  Source = "https://smj.org.sa/content/24/6/594.full.pdf ; https://surgicalneurologyint.com/api/articles/by-slug/unnecessary-spinal-surgery-a-prospective-1-year-study-of-one-surgeons-experience")))
if (!is.null(observed_surgery)) write_sheet(wb, "Observed_Fusion_SHA", observed_surgery)
write_sheet(wb, "Bayesian_Model_Status", bayes_status)

# Overall draws for the surgical target (all methods, one column per method)
draws_wide <- as_tibble(lapply(overall_draws, function(o) o$`Tier 3: Target population for surgery`))
names(draws_wide) <- unname(METHOD_LABELS[names(draws_wide)])
write_sheet(wb, "Draws_Surgical_Target", draws_wide |> mutate(draw = row_number(), .before = 1))

metadata <- tibble(
  Parameter = c("Disease", "ICD-11 codes", "Intervention", "Methods applied", "Draws per method",
                "Case adjustment (M1-M5, M1b)", "Bayesian M6", "Bayesian M7", "Classical uncertainty",
                "Spinal / surgical fractions", "Tier 1 / Tier 2", "Tier 3 target population for surgery",
                "Disability weights", "YLD", "YLL", "DALYs", "Rates", "Age standardisation", "PAF",
                "Data source", "Triangulation", "Time period", "Date generated", "R version"),
  Value = c(DISEASE_CONFIG$label, DISEASE_CONFIG$icd11, INTERVENTION_ID,
            paste(METHOD_LABELS[METHODS], collapse = "; "), as.character(N_DRAWS),
            "Reported tracker records divided by the method's weight (facility, catchment, bed capacity, level 4-6 reporting rate, MOH 718 reporting rate), rounded per stratum",
            "INLA negative binomial, age band + year fixed effects, BYM2 county spatial effect (PC priors 0.76/0.01 and 0.5/0.5), offset log(population), M1-adjusted counts on the full county x age band x year grid; fitted per clinical family; 1000 posterior samples",
            if ("M7_BRMS_HM" %in% METHODS) "brms negative binomial: age band + year fixed effects, county and county-by-year random effects, offset log(population) with intercept prior centred on the family's crude rate; 4 chains x 750 post-warmup draws, 1000 sampled" else "Not run",
            "Gamma(raw + 0.5) draws on reported records, scaled by each stratum's adjustment factor (Jeffreys Poisson); deaths and YLL share the same scale draw",
            "Beta distributions built from a literature-anchored mean and 95% plausible range per clinical group; the SAME draws are used for every method",
            "Tier 1 = cases x spinal fraction (excludes non-spinal codes such as pelvic fractures and plexus disorders). Tier 2 = Tier 1 x surgical-indication fraction (clinical indication, not current operative practice)",
            paste0("Tier 3 = Tier 2 x fraction fit for and accepting surgery (Beta mean ", ELIG$mean, ", range ", ELIG$lo, "-", ELIG$hi, ")"),
            DISEASE_CONFIG$dw_source,
            "Cases x disability weight of the group", "Deaths x life expectancy of county-sex-age-year stratum (CEMA population/life-expectancy table)",
            "YLL + YLD", paste("Per 100,000 of the mean annual Kenya population:", fmt_n(AVG_POP)),
            "Direct, WHO World Standard Population 2000-25", DISEASE_CONFIG$rr_source,
            "DHIS2 M&M Tracker (no KHIS aggregate series exists for these codes)",
            "SHA claims (Cache/claims_by_condition.rds, lower bound) and SHA aggregated utilization of spine-surgery interventions Jul 2025-Jun 2026",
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
cat("SPINAL FUSION - FINAL SUMMARY (", YEAR_START, "-", YEAR_END, ")\n", sep = "")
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
# END OF ANALYSIS - SPINAL FUSION BURDEN OF DISEASE
# =============================================================================
