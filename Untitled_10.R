# =============================================================================
# analyses/lb70_preterm.R — LB70 (Preterm Birth) Burden of Disease
# -----------------------------------------------------------------------------
# Disease       : Disorders related to length of gestation & fetal growth
# ICD-11 Code   : LB70
# Disability Wt : 0.079 (GBD 2019 — preterm birth complications)
# Methods       : M1  Facility weighting
#                 M2  Catchment population
#                 M3  Bed capacity
#                 M1b Level 4-6 reporting rate
#                 M5  MOH 718 inpatient reporting rate
# Data Source   : DHIS2 M&M Tracker only (NO KHIS Aggregate)
# =============================================================================

# -----------------------------------------------------------------------------
# Source the entire cleaning pipeline + reference data with ONE call
# -----------------------------------------------------------------------------
source("master_cleaning.R")

# Now we have: dfs_df, population, weightings, moh_718_rate, pop_lookup,
#              facilities_df, icd_11, and all helper functions
# (safe_div, fix_county_names, fix_age_groups, aggregate_by_strata,
#  check_no_inf_nan, STRATA_KEYS, POP_KEYS).

# =============================================================================
# SECTION 1: DISEASE-SPECIFIC CONSTANTS
# =============================================================================

DISEASE_CODE  <- c("lb70.0")
DISEASE_LABEL <- "Preterm Birth & Disorders of Gestation/Fetal Growth"
DW_LB70       <- 0.079
OUTPUT_DIR  <- "Outputs"
OUTPUT_FILE <- file.path(
  OUTPUT_DIR,
  paste0("LB70_Preterm_Birth_BoD_", format(Sys.Date(), "%Y%m%d"), ".xlsx")
)

if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)

# =============================================================================
# SECTION 2: JACKKNIFE & BOOTSTRAP HELPER FUNCTIONS
# =============================================================================

#' Jackknife confidence intervals
jackknife_ci <- function(data_vector, statistic = "mean", alpha = 0.05, 
                         na.rm = TRUE) {
  if (na.rm) data_vector <- data_vector[!is.na(data_vector)]
  n <- length(data_vector)
  
  if (n < 2) return(c(NA, NA, NA, NA))
  
  # Original estimate
  if (statistic == "mean") {
    theta_hat <- mean(data_vector)
  } else if (statistic == "median") {
    theta_hat <- median(data_vector)
  } else if (statistic == "sd") {
    theta_hat <- sd(data_vector)
  } else if (statistic == "sum") {
    theta_hat <- sum(data_vector)
  } else {
    stop("Statistic not supported. Use 'mean', 'median', 'sd', or 'sum'.")
  }
  
  # Jackknife leave-one-out estimates
  theta_jack <- numeric(n)
  for (i in 1:n) {
    jack_sample <- data_vector[-i]
    if (statistic == "mean") {
      theta_jack[i] <- mean(jack_sample)
    } else if (statistic == "median") {
      theta_jack[i] <- median(jack_sample)
    } else if (statistic == "sd") {
      theta_jack[i] <- sd(jack_sample)
    } else if (statistic == "sum") {
      theta_jack[i] <- sum(jack_sample)
    }
  }
  
  theta_jack_mean <- mean(theta_jack)
  bias <- (n - 1) * (theta_jack_mean - theta_hat)
  theta_bc <- theta_hat - bias
  se_jack <- sqrt(((n - 1) / n) * sum((theta_jack - theta_jack_mean)^2))
  
  t_critical <- qt(1 - alpha/2, df = n - 1)
  ci_lower <- theta_bc - t_critical * se_jack
  ci_upper <- theta_bc + t_critical * se_jack
  
  return(c(
    estimate = theta_hat,
    bias_corrected = theta_bc,
    se = se_jack,
    ci_lower = ci_lower,
    ci_upper = ci_upper
  ))
}

#' Bootstrap confidence intervals (Percentile & BCa)
bootstrap_ci <- function(data_vector, statistic = "mean", 
                         n_bootstrap = 1000, alpha = 0.05,
                         na.rm = TRUE, method = "percentile") {
  
  if (na.rm) data_vector <- data_vector[!is.na(data_vector)]
  n <- length(data_vector)
  
  if (n < 2) return(c(NA, NA, NA, NA))
  
  # Original estimate
  if (statistic == "mean") {
    theta_hat <- mean(data_vector)
  } else if (statistic == "median") {
    theta_hat <- median(data_vector)
  } else if (statistic == "sd") {
    theta_hat <- sd(data_vector)
  } else if (statistic == "sum") {
    theta_hat <- sum(data_vector)
  } else if (statistic == "q25") {
    theta_hat <- quantile(data_vector, 0.25)
  } else if (statistic == "q75") {
    theta_hat <- quantile(data_vector, 0.75)
  } else {
    stop("Statistic not supported.")
  }
  
  # Bootstrap replicates
  boot_stats <- numeric(n_bootstrap)
  set.seed(12345)
  
  for (b in 1:n_bootstrap) {
    boot_sample <- sample(data_vector, size = n, replace = TRUE)
    
    if (statistic == "mean") {
      boot_stats[b] <- mean(boot_sample)
    } else if (statistic == "median") {
      boot_stats[b] <- median(boot_sample)
    } else if (statistic == "sd") {
      boot_stats[b] <- sd(boot_sample)
    } else if (statistic == "sum") {
      boot_stats[b] <- sum(boot_sample)
    } else if (statistic == "q25") {
      boot_stats[b] <- quantile(boot_sample, 0.25)
    } else if (statistic == "q75") {
      boot_stats[b] <- quantile(boot_sample, 0.75)
    }
  }
  
  se_boot <- sd(boot_stats, na.rm = TRUE)
  
  if (method == "percentile") {
    ci_lower <- quantile(boot_stats, probs = alpha/2, na.rm = TRUE)
    ci_upper <- quantile(boot_stats, probs = 1 - alpha/2, na.rm = TRUE)
  } else if (method == "bca") {
    # BCa (Bias-Corrected and Accelerated)
    z0 <- qnorm(sum(boot_stats < theta_hat) / n_bootstrap)
    
    # Jackknife for acceleration constant
    jack_stats <- numeric(n)
    for (i in 1:n) {
      jack_sample <- data_vector[-i]
      if (statistic == "mean") {
        jack_stats[i] <- mean(jack_sample)
      } else if (statistic == "median") {
        jack_stats[i] <- median(jack_sample)
      } else if (statistic == "sd") {
        jack_stats[i] <- sd(jack_sample)
      } else if (statistic == "sum") {
        jack_stats[i] <- sum(jack_sample)
      }
    }
    jack_mean <- mean(jack_stats)
    a <- sum((jack_mean - jack_stats)^3) / (6 * (sum((jack_mean - jack_stats)^2))^(3/2))
    
    alpha1 <- pnorm(z0 + (z0 + qnorm(alpha/2)) / (1 - a * (z0 + qnorm(alpha/2))))
    alpha2 <- pnorm(z0 + (z0 + qnorm(1 - alpha/2)) / (1 - a * (z0 + qnorm(1 - alpha/2))))
    
    ci_lower <- quantile(boot_stats, probs = alpha1, na.rm = TRUE)
    ci_upper <- quantile(boot_stats, probs = alpha2, na.rm = TRUE)
  } else {
    ci_lower <- theta_hat - qnorm(1 - alpha/2) * se_boot
    ci_upper <- theta_hat + qnorm(1 - alpha/2) * se_boot
  }
  
  return(c(
    estimate = theta_hat,
    se = se_boot,
    ci_lower = as.numeric(ci_lower),
    ci_upper = as.numeric(ci_upper)
  ))
}

# =============================================================================
# SECTION 3: FILTER LB70 RECORDS
# =============================================================================

cat("\n[lb70] Filtering LB70 records from cleaned dataset...\n")

lb70 <- dfs_df |>
  filter(grepl(DISEASE_CODE, Final_Code, ignore.case = TRUE)) |>
  mutate(`Organisation unit code` = as.character(`Organisation unit code`)) |>
  left_join(facilities_df, by = c("Organisation unit code" = "code")) |>
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county                  = fix_county_names(county)
  ) |>
  filter(`Age years` < 11)

cat("[lb70] Records found:", nrow(lb70), "\n")

# =============================================================================
# SECTION 4: AGGREGATE TO STRATA
# =============================================================================

lb70_strata <- aggregate_by_strata(lb70)

cat("[lb70] Strata rows:", nrow(lb70_strata), "\n")

# =============================================================================
# SECTION 5: METHOD 1 — Facility-Level Weighting
# =============================================================================

cat("[lb70] Method 1 — facility weighting...\n")

mtd1 <- lb70_strata |>
  left_join(
    weightings |> dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) |>
  mutate(
    cases_weighted = round(safe_div(cases, weights_by_facility), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS)

# =============================================================================
# SECTION 6: METHOD 2 — Catchment Population Weighting
# =============================================================================

cat("[lb70] Method 2 — catchment population...\n")

mtd2 <- lb70_strata |>
  left_join(
    weightings |>
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) |>
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) |>
  mutate(
    cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS)

# =============================================================================
# SECTION 7: METHOD 3 — Bed Capacity Weighting
# =============================================================================

cat("[lb70] Method 3 — bed capacity...\n")

mtd3 <- lb70_strata |>
  left_join(
    weightings |>
      dplyr::select(county, weght_by_bedcapacity) |>
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) |>
  mutate(
    cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS)

# =============================================================================
# SECTION 8: METHOD 1b — Level 4-6 Reporting Rate
# =============================================================================

cat("[lb70] Method 1b — Level 4-6 facilities...\n")

mtd1b <- lb70_strata |>
  left_join(
    weightings |>
      dplyr::select(county, `weights by_level_4_6`) |>
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) |>
  mutate(
    cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS) |>
  rename(level4_level6_method = estimated_cases_total)

# =============================================================================
# SECTION 9: METHOD 5 — MOH 718 Reporting Rate
# =============================================================================

cat("[lb70] Method 5 — MOH 718 reporting rate...\n")

mtd5 <- lb70_strata |>
  left_join(moh_718_rate, by = c("Year" = "year", "county")) |>
  mutate(
    cases_weighted = round(safe_div(cases, rate1 / 100), 0)
  ) |>
  group_by(county, gender, `Age years categorical`, Year,
           `M&MCCoD  Reporting Mode`) |>
  summarise(
    cases_total           = sum(cases,         na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(pop_lookup, by = POP_KEYS) |>
  rename(MOH_718_reporting_rate = estimated_cases_total)

# =============================================================================
# SECTION 10: COMBINE ALL METHODS
# =============================================================================

cat("[lb70] Combining all methods...\n")

comb_data <- mtd1 |>
  left_join(
    mtd2 |> dplyr::select(-cases_total, -pop) |>
      rename(mtd2 = estimated_cases_total),
    by = STRATA_KEYS
  ) |>
  left_join(
    mtd3 |> dplyr::select(-cases_total, -pop) |>
      rename(mtd3 = estimated_cases_total),
    by = STRATA_KEYS
  ) |>
  left_join(
    mtd1b |> dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  ) |>
  left_join(
    mtd5 |> dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  )

message("\n=== LB70 Annual Case Totals by Method ===")
comb_data |>
  group_by(Year) |>
  reframe(
    unadjusted = sum(cases_total,             na.rm = TRUE),
    method1    = sum(estimated_cases_total,   na.rm = TRUE),
    method2    = sum(mtd2,                    na.rm = TRUE),
    method3    = sum(mtd3,                    na.rm = TRUE),
    method1b   = sum(level4_level6_method,    na.rm = TRUE),
    moh_718    = sum(MOH_718_reporting_rate,  na.rm = TRUE)
  ) |>
  print()

# =============================================================================
# SECTION 11: MORBIDITY — PREVALENCE & YLD
# =============================================================================

cat("[lb70] Computing prevalence and YLD...\n")

comb_data1 <- comb_data |>
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") |>
  group_by(county, Year, gender, `Age years categorical`) |>
  summarise(
    pop_total     = sum(pop,                   na.rm = TRUE),
    case          = sum(cases_total,           na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2,                  na.rm = TRUE),
    method3_cases = sum(mtd3,                  na.rm = TRUE),
    method_1b     = sum(level4_level6_method,  na.rm = TRUE),
    moh718_cases  = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    # Prevalence per 100,000
    prevalence_lb70     = round(safe_div(case,          pop_total) * 1e5, 3),
    prevalence_method1  = round(safe_div(method1_cases, pop_total) * 1e5, 3),
    prevalence_method2  = round(safe_div(method2_cases, pop_total) * 1e5, 3),
    prevalence_method3  = round(safe_div(method3_cases, pop_total) * 1e5, 3),
    prevalence_method1b = round(safe_div(method_1b,     pop_total) * 1e5, 3),
    prevalence_moh718   = round(safe_div(moh718_cases,  pop_total) * 1e5, 3),
    
    # YLD = prevalence × disability weight (DW = 0.079)
    yld_lb70        = prevalence_lb70     * DW_LB70,
    yld_mtd1        = prevalence_method1  * DW_LB70,
    yld_mtd1_b      = prevalence_method1b * DW_LB70,
    yld_mtd2        = prevalence_method2  * DW_LB70,
    yld_mtd3        = prevalence_method3  * DW_LB70,
    yld_mtd5_moh718 = prevalence_moh718   * DW_LB70
  )

# =============================================================================
# SECTION 12: MORTALITY — YLL
# =============================================================================

cat("[lb70] Computing YLL...\n")

comb_data2 <- comb_data |>
  filter(`M&MCCoD  Reporting Mode` == "Mortality") |>
  group_by(county, Year, gender, `Age years categorical`) |>
  summarise(
    deaths          = sum(cases_total,            na.rm = TRUE),
    method1_deaths  = sum(estimated_cases_total,  na.rm = TRUE),
    method2_deaths  = sum(mtd2,                   na.rm = TRUE),
    method3_deaths  = sum(mtd3,                   na.rm = TRUE),
    method_level4_6 = sum(level4_level6_method,   na.rm = TRUE),
    moh718_deaths   = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(
    population,
    by = c("county",
           "gender"                = "sex",
           "Age years categorical" = "age_group",
           "Year"                  = "year_le")
  ) |>
  mutate(
    yll          = deaths          * life_expectancy,
    yll_method1  = method1_deaths  * life_expectancy,
    yll_method1b = method_level4_6 * life_expectancy,
    yll_method2  = method2_deaths  * life_expectancy,
    yll_method3  = method3_deaths  * life_expectancy,
    yll_method5  = moh718_deaths   * life_expectancy
  )

# =============================================================================
# SECTION 13: BUILD lb70_df — DALYs
# =============================================================================

cat("[lb70] Building lb70_df with DALYs...\n")

lb70_df <- comb_data1 |>
  left_join(
    comb_data2,
    by = c("county", "Year", "gender", "Age years categorical")
  ) |>
  mutate(
    across(
      c(yll, yll_method1, yll_method1b, yll_method2, yll_method3, yll_method5,
        yld_lb70, yld_mtd1, yld_mtd1_b, yld_mtd2, yld_mtd3, yld_mtd5_moh718),
      ~ replace_na(.x, 0)
    ),
    
    DALYs_unadjusted = yll          + yld_lb70,
    DALYs_mtd1       = yll_method1  + yld_mtd1,
    DALYs_mtd1b      = yll_method1b + yld_mtd1_b,
    DALYs_mtd2       = yll_method2  + yld_mtd2,
    DALYs_mtd3       = yll_method3  + yld_mtd3,
    DALYs_mtd5       = yll_method5  + yld_mtd5_moh718
  ) |>
  filter(Year != 2026)

check_no_inf_nan(lb70_df, label = "lb70_df")
message("[lb70] lb70_df rows: ", nrow(lb70_df))

# =============================================================================
# SECTION 14: NATIONAL SUMMARY
# =============================================================================

cat("[lb70] Building national summary...\n")

national_summary_lb70 <- lb70_df |>
  filter(!is.na(gender), !is.na(`Age years categorical`)) |>
  group_by(Year, gender, `Age years categorical`) |>
  summarise(
    population_total      = sum(pop_total,         na.rm = TRUE),
    cases_unadjusted      = sum(case,              na.rm = TRUE),
    method1_cases         = sum(method1_cases,     na.rm = TRUE),
    method2_cases         = sum(method2_cases,     na.rm = TRUE),
    method3_cases         = sum(method3_cases,     na.rm = TRUE),
    method1b_cases        = sum(method_1b,         na.rm = TRUE),
    moh718_cases          = sum(moh718_cases,      na.rm = TRUE),
    
    prevalence_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prevalence_method1    = round(safe_div(method1_cases,    population_total) * 1e5, 3),
    prevalence_method2    = round(safe_div(method2_cases,    population_total) * 1e5, 3),
    prevalence_method3    = round(safe_div(method3_cases,    population_total) * 1e5, 3),
    prevalence_method1b   = round(safe_div(method1b_cases,   population_total) * 1e5, 3),
    prevalence_moh718     = round(safe_div(moh718_cases,     population_total) * 1e5, 3),
    
    yld_unadjusted = sum(yld_lb70,        na.rm = TRUE),
    yld_method1    = sum(yld_mtd1,        na.rm = TRUE),
    yld_method1b   = sum(yld_mtd1_b,      na.rm = TRUE),
    yld_method2    = sum(yld_mtd2,        na.rm = TRUE),
    yld_method3    = sum(yld_mtd3,        na.rm = TRUE),
    yld_moh718     = sum(yld_mtd5_moh718, na.rm = TRUE),
    
    deaths_unadjusted = sum(deaths,           na.rm = TRUE),
    method1_deaths    = sum(method1_deaths,   na.rm = TRUE),
    method2_deaths    = sum(method2_deaths,   na.rm = TRUE),
    method3_deaths    = sum(method3_deaths,   na.rm = TRUE),
    method1b_deaths   = sum(method_level4_6,  na.rm = TRUE),
    moh718_deaths     = sum(moh718_deaths,    na.rm = TRUE),
    
    yll_unadjusted = sum(yll,          na.rm = TRUE),
    yll_method1    = sum(yll_method1,  na.rm = TRUE),
    yll_method1b   = sum(yll_method1b, na.rm = TRUE),
    yll_method2    = sum(yll_method2,  na.rm = TRUE),
    yll_method3    = sum(yll_method3,  na.rm = TRUE),
    yll_moh718     = sum(yll_method5,  na.rm = TRUE),
    
    DALYs_unadjusted = sum(DALYs_unadjusted, na.rm = TRUE),
    DALYs_method1    = sum(DALYs_mtd1,       na.rm = TRUE),
    DALYs_method1b   = sum(DALYs_mtd1b,      na.rm = TRUE),
    DALYs_method2    = sum(DALYs_mtd2,       na.rm = TRUE),
    DALYs_method3    = sum(DALYs_mtd3,       na.rm = TRUE),
    DALYs_moh718     = sum(DALYs_mtd5,       na.rm = TRUE),
    
    .groups = "drop"
  )

check_no_inf_nan(national_summary_lb70, label = "national_summary_lb70")

# =============================================================================
# SECTION 15: ANNUAL TOTALS (QUICK VIEW)
# =============================================================================

annual_totals <- national_summary_lb70 |>
  group_by(Year) |>
  reframe(
    population        = sum(population_total),
    cases_unadjusted  = sum(cases_unadjusted),
    deaths_unadjusted = sum(deaths_unadjusted),
    DALYs_unadjusted  = round(sum(DALYs_unadjusted), 2),
    DALYs_method1     = round(sum(DALYs_method1),    2),
    DALYs_method1b    = round(sum(DALYs_method1b),   2),
    DALYs_method2     = round(sum(DALYs_method2),    2),
    DALYs_method3     = round(sum(DALYs_method3),    2),
    DALYs_moh718      = round(sum(DALYs_moh718),     2)
  )

message("\n=== LB70 Annual Totals ===")
print(annual_totals)

# =============================================================================
# SECTION 16: COMPREHENSIVE STATISTICS WITH JACKKNIFE & BOOTSTRAP
# =============================================================================

message("\n=== Computing robust confidence intervals for LB70 ===")

# List of metrics to analyze
metrics <- list(
  population   = list(var = lb70_df$pop_total,           name = "Population"),
  cases        = list(var = lb70_df$case,                name = "Cases (Unadjusted)"),
  deaths       = list(var = lb70_df$deaths,              name = "Deaths (Unadjusted)"),
  dalys_unadj  = list(var = lb70_df$DALYs_unadjusted,    name = "DALYs (Unadjusted)"),
  dalys_mtd1   = list(var = lb70_df$DALYs_mtd1,          name = "DALYs (Method 1)"),
  dalys_mtd1b  = list(var = lb70_df$DALYs_mtd1b,         name = "DALYs (Method 1b)"),
  dalys_mtd2   = list(var = lb70_df$DALYs_mtd2,          name = "DALYs (Method 2)"),
  dalys_mtd3   = list(var = lb70_df$DALYs_mtd3,          name = "DALYs (Method 3)"),
  dalys_mtd5   = list(var = lb70_df$DALYs_mtd5,          name = "DALYs (Method 5)"),
  prevalence   = list(var = lb70_df$prevalence_lb70,     name = "Prevalence (per 100k)"),
  yld          = list(var = lb70_df$yld_lb70,            name = "YLD (Unadjusted)"),
  yll          = list(var = lb70_df$yll,                 name = "YLL (Unadjusted)")
)

# Initialize results data frame
ci_results <- data.frame()

for (metric in names(metrics)) {
  data_vec <- metrics[[metric]]$var
  metric_name <- metrics[[metric]]$name
  
  data_clean <- data_vec[is.finite(data_vec) & !is.na(data_vec)]
  
  if (length(data_clean) < 3) {
    message("  Skipping ", metric_name, " - insufficient data")
    next
  }
  
  # Jackknife estimates
  jack_mean <- jackknife_ci(data_clean, statistic = "mean")
  jack_median <- jackknife_ci(data_clean, statistic = "median")
  
  # Bootstrap BCa (recommended)
  boot_bca <- bootstrap_ci(data_clean, statistic = "mean",
                           n_bootstrap = 1000, method = "bca")
  
  result_row <- data.frame(
    Metric = metric_name,
    N = length(data_clean),
    Mean = round(mean(data_clean), 3),
    SD = round(sd(data_clean), 3),
    Median = round(median(data_clean), 3),
    Q1 = round(quantile(data_clean, 0.25), 3),
    Q3 = round(quantile(data_clean, 0.75), 3),
    Min = round(min(data_clean), 3),
    Max = round(max(data_clean), 3),
    JK_CI_Lower = round(jack_mean[4], 3),
    JK_CI_Upper = round(jack_mean[5], 3),
    Boot_BCa_CI_Lower = round(boot_bca[3], 3),
    Boot_BCa_CI_Upper = round(boot_bca[4], 3),
    CI_Method = "Bootstrap BCa (recommended)"
  )
  
  ci_results <- rbind(ci_results, result_row)
}

message("\n=== LB70 Jackknife & Bootstrap Confidence Intervals ===")
print(ci_results)

# =============================================================================
# SECTION 17: SINGLE-ROW SUMMARY WITH BEST CIs
# =============================================================================

avg_summary_row <- ci_results |>
  dplyr::select(
    Metric,
    N,
    Mean,
    SD,
    Median,
    Q1,
    Q3,
    Min,
    Max,
    `95% CI Lower (BCa)` = Boot_BCa_CI_Lower,
    `95% CI Upper (BCa)` = Boot_BCa_CI_Upper,
    `JK CI Lower` = JK_CI_Lower,
    `JK CI Upper` = JK_CI_Upper
  ) |>
  mutate(
    `IQR (Q1-Q3)` = paste0(Q1, " - ", Q3),
    `CI Method` = "Bootstrap BCa (1000 reps)",
    `DW Used` = DW_LB70
  )

message("\n=== LB70 Final Summary with Robust CIs (Single Row Format) ===")
print(avg_summary_row)

# =============================================================================
# SECTION 18: METHOD COMPARISON WITH ROBUST CIs
# =============================================================================

dalys_methods <- list(
  Unadjusted = lb70_df$DALYs_unadjusted,
  Method1    = lb70_df$DALYs_mtd1,
  Method1b   = lb70_df$DALYs_mtd1b,
  Method2    = lb70_df$DALYs_mtd2,
  Method3    = lb70_df$DALYs_mtd3,
  Method5    = lb70_df$DALYs_mtd5
)

method_comparison <- data.frame()

for (method_name in names(dalys_methods)) {
  data_vec <- dalys_methods[[method_name]]
  data_clean <- data_vec[is.finite(data_vec) & !is.na(data_vec)]
  
  if (length(data_clean) < 3) next
  
  boot_bca <- bootstrap_ci(data_clean, statistic = "mean",
                           n_bootstrap = 1000, method = "bca")
  
  result <- data.frame(
    Method = method_name,
    Mean = round(mean(data_clean), 2),
    SD = round(sd(data_clean), 2),
    Median = round(median(data_clean), 2),
    `95% CI Lower` = round(boot_bca[3], 2),
    `95% CI Upper` = round(boot_bca[4], 2),
    `CI Width` = round(boot_bca[4] - boot_bca[3], 2),
    N = length(data_clean)
  )
  
  method_comparison <- rbind(method_comparison, result)
}

total_dalys <- sum(method_comparison$Mean, na.rm = TRUE)
method_comparison <- method_comparison |>
  mutate(`% of Total` = round(Mean / total_dalys * 100, 1))

message("\n=== LB70 Method Comparison with Bootstrap BCa CIs ===")
print(method_comparison)

# =============================================================================
# SECTION 19: PLOT DATA (for visualization)
# =============================================================================

plot_summary <- lb70_df |>
  dplyr::select(
    Year,
    county,
    gender,
    `Age years categorical`,
    DALYs_unadjusted,
    DALYs_mtd1,
    DALYs_mtd1b,
    DALYs_mtd2,
    DALYs_mtd3,
    DALYs_mtd5
  ) |>
  pivot_longer(
    cols = starts_with("DALYs_"),
    names_to = "Method",
    values_to = "DALYs"
  ) |>
  mutate(
    Method = case_when(
      Method == "DALYs_unadjusted" ~ "Unadjusted",
      Method == "DALYs_mtd1"       ~ "Method 1",
      Method == "DALYs_mtd1b"      ~ "Method 1b",
      Method == "DALYs_mtd2"       ~ "Method 2",
      Method == "DALYs_mtd3"       ~ "Method 3",
      Method == "DALYs_mtd5"       ~ "Method 5"
    )
  ) |>
  filter(is.finite(DALYs) & !is.na(DALYs))

message("\n=== LB70 Plot data prepared (", nrow(plot_summary), " rows) ===")

# =============================================================================
# SECTION 20: EXPORT TO EXCEL
# =============================================================================

cat("\n[lb70] Exporting to Excel...\n")

wb <- createWorkbook()

# --- Shared styles -----------------------------------------------------------
header_style <- createStyle(
  fgFill         = "#1A3C5E",
  fontColour     = "#FFFFFF",
  textDecoration = "bold",
  halign         = "center",
  valign         = "center",
  border         = "Bottom",
  borderColour   = "#FFFFFF",
  fontSize       = 11,
  fontName       = "Calibri",
  wrapText       = TRUE
)

num_style <- createStyle(
  numFmt = "0.000", halign = "center",
  fontName = "Calibri", fontSize = 10
)

int_style <- createStyle(
  numFmt = "#,##0", halign = "center",
  fontName = "Calibri", fontSize = 10
)

# Helper: write a formatted sheet
write_sheet <- function(wb, sheet_name, data_df) {
  
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  
  writeDataTable(
    wb          = wb,
    sheet       = sheet_name,
    x           = data_df,
    startRow    = 1,
    startCol    = 1,
    tableStyle  = "TableStyleMedium2",
    headerStyle = header_style,
    withFilter  = TRUE,
    bandedRows  = TRUE
  )
  
  num_cols <- grep(
    "prevalence|yld|yll|DALYs|life_expectancy|rate",
    names(data_df), ignore.case = TRUE
  )
  int_cols <- grep(
    "case|death|method|population|pop_total",
    names(data_df), ignore.case = TRUE
  )
  
  n_rows <- nrow(data_df)
  
  if (length(num_cols) > 0) {
    addStyle(wb, sheet = sheet_name, style = num_style,
             rows = seq_len(n_rows) + 1, cols = num_cols, gridExpand = TRUE)
  }
  if (length(int_cols) > 0) {
    addStyle(wb, sheet = sheet_name, style = int_style,
             rows = seq_len(n_rows) + 1, cols = int_cols, gridExpand = TRUE)
  }
  
  setColWidths(wb, sheet = sheet_name,
               cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet = sheet_name, firstRow = TRUE)
  
  invisible(wb)
}

# --- Sheets ------------------------------------------------------------------
write_sheet(wb, "LB70 BoD (County)", lb70_df)
write_sheet(wb, "National Summary",   national_summary_lb70)
write_sheet(wb, "Annual Totals",      annual_totals)

# --- NEW: Average Summary with Robust CIs ---
write_sheet(wb, "Avg Summary w CI", avg_summary_row)

# --- NEW: Method Comparison ---
write_sheet(wb, "Method Comparison", method_comparison)

# --- NEW: Full CI Results ---
write_sheet(wb, "Full CI Results", ci_results)

# --- NEW: Plot Data ---
write_sheet(wb, "Plot Data", plot_summary)

# --- Metadata sheet ----------------------------------------------------------
addWorksheet(wb, sheetName = "Metadata", gridLines = FALSE)

metadata <- data.frame(
  Item = c(
    "Disease",
    "ICD-11 Code",
    "Analysis Type",
    "Disability Weight",
    "DW Source",
    "Methods Applied",
    "Data Source",
    "CI Method",
    "Bootstrap Repetitions",
    "YLD Formula",
    "YLL Formula",
    "DALYs Formula",
    "Date Generated",
    "R Version",
    "Notes"
  ),
  Details = c(
    DISEASE_LABEL,
    toupper(DISEASE_CODE),
    "Burden of Disease — Cases, Prevalence, YLD, YLL, DALYs",
    as.character(DW_LB70),
    "GBD 2019 — Preterm birth complications",
    paste(
      "M0 : Unadjusted tracker |",
      "M1 : Facility weighting (KEPH level) |",
      "M2 : Catchment population weighting |",
      "M3 : Bed capacity weighting |",
      "M1b: Level 4-6 reporting rate |",
      "M5 : MOH 718 inpatient reporting rate"
    ),
    "DHIS2 M&M Tracker only (No KHIS Aggregate used)",
    "Bootstrap BCa (Bias-Corrected & Accelerated)",
    "1,000",
    "Prevalence (per 100,000) × Disability Weight (0.079)",
    "Deaths × Remaining Life Expectancy (KNBS life tables)",
    "YLL + YLD",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    "Inf/NaN replaced with 0 via safe_div(). Year 2026 excluded. NA gender/age excluded from national summary."
  ),
  stringsAsFactors = FALSE
)

writeDataTable(
  wb          = wb,
  sheet       = "Metadata",
  x           = metadata,
  startRow    = 1,
  tableStyle  = "TableStyleLight1",
  withFilter  = FALSE,
  headerStyle = header_style
)

setColWidths(wb, sheet = "Metadata", cols = 1:2, widths = c(28, 95))
freezePane(wb, sheet = "Metadata", firstRow = TRUE)

# --- Save workbook -----------------------------------------------------------
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)

message("\n[lb70] ✅ File saved successfully:\n  ", normalizePath(OUTPUT_FILE))

# =============================================================================
# SECTION 21: CONSOLE SUMMARY
# =============================================================================

cat("\n", rep("=", 80), "\n", sep = "")
cat("LB70 PRETERM BIRTH - BURDEN OF DISEASE SUMMARY\n")
cat(rep("=", 80), "\n\n", sep = "")

cat("📊 DATA OVERVIEW:\n")
cat("  Disease              :", DISEASE_LABEL, "\n")
cat("  ICD-11 Code          :", toupper(DISEASE_CODE), "\n")
cat("  Disability Weight    :", DW_LB70, "\n")
cat("  Total rows           :", nrow(lb70_df), "\n")
cat("  Unique counties      :", n_distinct(lb70_df$county), "\n")
cat("  Years covered        :", 
    paste(sort(unique(lb70_df$Year)), collapse = ", "), "\n")
cat("  Age groups           :", 
    n_distinct(lb70_df$`Age years categorical`), "\n\n")

cat("🔬 CONFIDENCE INTERVAL METHODS:\n")
cat("  • Jackknife: Leave-one-out resampling\n")
cat("  • Bootstrap BCa: Bias-corrected & accelerated (RECOMMENDED)\n\n")

cat("📈 KEY RESULTS (BCa Bootstrap 95% CI):\n")
for (i in 1:min(10, nrow(avg_summary_row))) {
  cat("  ", avg_summary_row$Metric[i], ":\n", sep = "")
  cat("    Mean =", avg_summary_row$Mean[i], 
      " (95% CI: ", avg_summary_row$`95% CI Lower (BCa)`[i], 
      " - ", avg_summary_row$`95% CI Upper (BCa)`[i], ")\n", sep = "")
  cat("    Median =", avg_summary_row$Median[i], 
      " (IQR: ", avg_summary_row$`IQR (Q1-Q3)`[i], ")\n", sep = "")
}

cat("\n📁 OUTPUT FILES:\n")
cat("  Excel workbook:", normalizePath(OUTPUT_FILE), "\n")
cat("  Tabs included: LB70 BoD (County), National Summary, Annual Totals,\n")
cat("                 Avg Summary w CI, Method Comparison, Full CI Results,\n")
cat("                 Plot Data, Metadata\n")

cat("\n✅ Analysis complete!\n")
cat(rep("=", 80), "\n", sep = "")

# =============================================================================
# SECTION 22: OPTIONAL — INTERACTIVE VIEW
# =============================================================================

if (interactive()) {
  View(lb70_df)
  View(national_summary_lb70)
  View(annual_totals)
  View(avg_summary_row)
  View(method_comparison)
}

# =============================================================================
# END OF SCRIPT — analyses/lb70_preterm.R
# =============================================================================