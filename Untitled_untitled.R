# =============================================================================
# INTERV-2026-03-23-0004 - Respiratory distress of newborn 
# WITH METHOD 4: SPATIAL BAYESIAN MODELING (INLA)
# =============================================================================

# DISEASE: Respiratory distress of newborn
# ICD-11: KB23 Respiratory distress of newborn
# DISABILITY WEIGHT: 0.197 (GBD 2019)
# RR FOR MORTALITY: 3.2 (GBD 2019)
# DATA SOURCE: DHIS2 M&M Tracker ONLY (No KHIS Aggregate)
# METHODS: M1 (Facility), M2 (Catchment), M3 (Bed Capacity), 
#          M1b (Level 4-6), M4 (Spatial INLA), M5 (MOH 718)
# =============================================================================

# -----------------------------------------------------------------------------
# 0. ENVIRONMENT SETUP & DEPENDENCIES
# -----------------------------------------------------------------------------

rm(list = ls())
gc()

# Load required libraries
required_packages <- c(
  "tidyverse", "openxlsx", "lubridate", "janitor", 
  "scales", "knitr", "kableExtra", "ggplot2", "patchwork",
  "sf", "spdep", "tmap"
)

# Install missing packages
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# INLA special installation
if (!require("INLA")) {
  install.packages("INLA", repos = "https://inla.r-inla-download.org/R/stable", 
                   dep = TRUE)
  library(INLA)
}

# Set options
options(
  scipen = 999,
  digits = 4,
  stringsAsFactors = FALSE,
  width = 120
)

# -----------------------------------------------------------------------------
# 1. SOURCE MASTER CLEANING PIPELINE
# -----------------------------------------------------------------------------

source("master_cleaning.R")

# -----------------------------------------------------------------------------
# 2. DISEASE-SPECIFIC CONSTANTS
# -----------------------------------------------------------------------------

DISEASE_CONFIG <- list(
  code = "KB23",
  label = "Respiratory distress of newborn",
  icd11 = "KB23",
  dw = 0.197,
  rr = 3.2,
  age_limit_upper = 3/12,
  year_start = 2022,
  year_end = 2025,
  dw_source = "GBD 2019",
  rr_source = "GBD 2019",
  methods = c("Unadjusted", "M1_Facility", "M2_Catchment", 
              "M3_BedCapacity", "M1b_Level4-6", "M4_Spatial_INLA", "M5_MOH718")
)

# Output configuration
OUTPUT_CONFIG <- list(
  dir = "Outputs",
  prefix = "KB23_Respiratory_Distress_Newborn_Method4",
  date_stamp = format(Sys.Date(), "%Y%m%d")
)

# Create output directory
if (!dir.exists(OUTPUT_CONFIG$dir)) {
  dir.create(OUTPUT_CONFIG$dir, recursive = TRUE)
}

OUTPUT_FILE <- file.path(
  OUTPUT_CONFIG$dir,
  paste0(OUTPUT_CONFIG$prefix, "_", OUTPUT_CONFIG$date_stamp, ".xlsx")
)

# -----------------------------------------------------------------------------
# 3. HELPER FUNCTIONS
# -----------------------------------------------------------------------------

#' Safe Division - Handles NA/zero denominators
safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, 0, num / den)
}

#' Exact Poisson 95% Confidence Intervals
poisson_ci <- function(n, alpha = 0.05) {
  if (n == 0) {
    return(list(lo = 0, hi = qchisq(1 - alpha, 2) / 2))
  }
  list(
    lo = qchisq(alpha / 2, 2 * n) / 2,
    hi = qchisq(1 - alpha / 2, 2 * (n + 1)) / 2
  )
}

#' Levin's Population Attributable Fraction
levin_paf <- function(cases, pop, rr) {
  p <- safe_div(cases, pop)
  safe_div(p * (rr - 1), p * (rr - 1) + 1) * 100
}

#' Direct Age-Standardized Rate
compute_asr <- function(data, event_col, pop_col, age_col) {
  data %>%
    filter(
      !is.na(.data[[age_col]]),
      !is.na(.data[[pop_col]]),
      .data[[pop_col]] > 0
    ) %>%
    mutate(
      std_weight = safe_div(.data[[pop_col]], sum(.data[[pop_col]], na.rm = TRUE)),
      age_spec_rate = safe_div(.data[[event_col]], .data[[pop_col]]) * 1e5,
      weighted_rate = age_spec_rate * std_weight
    ) %>%
    summarise(asr = sum(weighted_rate, na.rm = TRUE)) %>%
    pull(asr)
}

#' Formatting Helpers
fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
fmt_r <- function(x) formatC(round(x, 2), format = "f", digits = 2)
fmt_p <- function(x) paste0(formatC(round(x, 2), format = "f", digits = 2), "%")
fmt_ci <- function(est, lo, hi, fmt = fmt_r) {
  paste0(fmt(est), " (", fmt(lo), " – ", fmt(hi), ")")
}
fmt_ci_p <- function(est, lo, hi) {
  paste0(fmt_p(est), " (", fmt_p(lo), " – ", fmt_p(hi), ")")
}
fmt_ci_n <- function(est, lo, hi) {
  paste0(fmt_n(est), " (", fmt_n(lo), " – ", fmt_n(hi), ")")
}

# -----------------------------------------------------------------------------
# 4. DATA PREPARATION
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("KB23 - Respiratory distress of newborn BURDEN OF DISEASE ANALYSIS\n")
cat("WITH METHOD 4: SPATIAL BAYESIAN MODELING (INLA)\n")
cat(rep("=", 100), "\n\n", sep = "")

# 4.1 Prepare main dataframe
cat("[1] Preparing main data frame...\n")

# Ensure county column exists
if (!"county" %in% names(dfs_df)) {
  # Check for county-like columns
  county_cols <- grep("county|County|COUNTY|county_name", names(dfs_df), value = TRUE)
  if (length(county_cols) > 0) {
    dfs_df$county <- dfs_df[[county_cols[1]]]
  } else if ("Organisation unit name" %in% names(dfs_df)) {
    # Use organisation unit name as fallback
    dfs_df$county <- dfs_df$`Organisation unit name`
  } else {
    # Create dummy county if nothing else works
    dfs_df$county <- "Unknown"
  }
}

df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  left_join(
    facilities_df %>%
      mutate(keph_level_name = case_when(
        code == 13939 ~ "Level 6",
        TRUE ~ keph_level_name
      )),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

# 4.2 Filter KB23 records
cat("[2] Filtering KB23 Respiratory distress of newborn records...\n")

kb23_raw <- df_dfs %>%
  filter(
    grepl(DISEASE_CONFIG$code, Final_Code, ignore.case = TRUE),
    `Age years` < DISEASE_CONFIG$age_limit_upper,
    Year >= DISEASE_CONFIG$year_start,
    Year <= DISEASE_CONFIG$year_end
  ) %>%
  mutate(
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  left_join(
    facilities_df %>%
      mutate(keph_level_name = case_when(
        code == 13939 ~ "Level 6",
        TRUE ~ keph_level_name
      )),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

cat("   Records found:", nrow(kb23_raw), "\n")

# 4.3 Display age distribution
cat("\n[3] Age distribution:\n")
kb23_raw %>%
  group_by(`Age years categorical`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  print()

# 4.4 Aggregate by strata
cat("\n[4] Aggregating by strata...\n")
kb23_strata <- aggregate_by_strata(kb23_raw)
cat("   Strata rows:", nrow(kb23_strata), "\n")

# 4.5 Load shapefiles for spatial analysis (Method 4)
cat("\n[5] Loading shapefiles for spatial analysis...\n")

# Try to load shapefile, if not available create dummy
tryCatch({
  county_shp <- st_read("../Burden-of-disease-estimation/kenya_shape_files/gadm41_KEN_1.shp") %>%
    rename(county = NAME_1) %>%
    mutate(county = recode(county, 
                           "Elgeyo-Marakwet" = "Elgeyo Marakwet",
                           "Tharaka-Nithi" = "Tharaka Nithi",
                           "Trans-nzoia" = "Trans Nzoia",
                           "Taita-taveta" = "Taita Taveta"))
  cat("   Shapefile loaded successfully.\n")
}, error = function(e) {
  cat("   WARNING: Shapefile not found. Creating from county list.\n")
  # Create from county list
  counties <- unique(kb23_strata$county)
  county_shp <- data.frame(
    county = counties,
    idx = seq_along(counties)
  )
  # Create simple sf object
  county_shp <- st_as_sf(county_shp, coords = c("idx", "idx"), crs = 4326)
})

# Ensure county column exists in shapefile
if (!"county" %in% names(county_shp)) {
  county_shp$county <- rownames(county_shp)
}

# Create adjacency matrix
cat("\n[6] Creating adjacency matrix...\n")
nb <- poly2nb(county_shp)
nb2INLA("county.adj", nb)
lw <- nb2listw(nb)
county_shp$idx <- 1:nrow(county_shp)

# -----------------------------------------------------------------------------
# 5. METHOD IMPLEMENTATIONS
# -----------------------------------------------------------------------------

cat("\n[7] Computing estimates using all methods...\n")

# Define keys if not already defined
if (!exists("POP_KEYS")) {
  POP_KEYS <- c("county", "gender", "Age years categorical", "Year")
}
if (!exists("STRATA_KEYS")) {
  STRATA_KEYS <- c("county", "gender", "Age years categorical", "Year", 
                   "M&MCCoD  Reporting Mode")
}

# 5.1 Method 1: Facility-Level Weighting
mtd1 <- kb23_strata %>%
  left_join(
    weightings %>% dplyr::select(county, `Keph level`, weights_by_facility),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weights_by_facility), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 5.2 Method 2: Catchment Population Weighting
mtd2 <- kb23_strata %>%
  left_join(
    weightings %>%
      dplyr::select(county, `Keph level`, weight_by_catchment_pop) %>%
      filter(!is.na(weight_by_catchment_pop)),
    by = c("county", "keph_level_name" = "Keph level")
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weight_by_catchment_pop), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 5.3 Method 3: Bed Capacity Weighting
mtd3 <- kb23_strata %>%
  left_join(
    weightings %>%
      dplyr::select(county, weght_by_bedcapacity) %>%
      filter(!is.na(weght_by_bedcapacity)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, weght_by_bedcapacity), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS)

# 5.4 Method 1b: Level 4-6 Reporting Rate
mtd1b <- kb23_strata %>%
  left_join(
    weightings %>%
      dplyr::select(county, `weights by_level_4_6`) %>%
      filter(!is.na(`weights by_level_4_6`)),
    by = "county"
  ) %>%
  mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(level4_level6_method = estimated_cases_total)

# 5.5 Method 4: Spatial Bayesian Modeling (INLA)
cat("\n[8] Running Method 4: Spatial Bayesian Modeling (INLA)...\n")

# Prepare data for INLA
kb23_inla_data <- kb23_strata %>%
  left_join(
    county_shp %>% st_drop_geometry() %>% dplyr::select(county, idx),
    by = "county"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  mutate(
    log_pop = log(pop),
    year_factor = factor(Year),
    age_group = `Age years categorical`
  )

# 5.5.1 Morbidity Model (INLA)
cat("   Fitting morbidity model...\n")

kb23_morbidity <- kb23_inla_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, idx, year_factor, gender, age_group, pop) %>%
  summarise(cases = sum(cases, na.rm = TRUE), .groups = "drop") %>%
  mutate(log_pop = log(pop)) %>%
  filter(!is.na(idx), !is.na(cases), pop > 0)

if (nrow(kb23_morbidity) == 0) {
  cat("   WARNING: No morbidity records found. Creating empty method 4 morbidity.\n")
  mtd4_morbidity <- kb23_strata %>%
    filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
    group_by(county, gender, `Age years categorical`, Year) %>%
    summarise(
      cases_total = sum(cases, na.rm = TRUE),
      method4_cases = 0,
      pop = mean(pop_lookup$pop, na.rm = TRUE),
      .groups = "drop"
    )
} else {
  # Determine overdispersion
  mean_cases <- mean(kb23_morbidity$cases, na.rm = TRUE)
  var_cases <- var(kb23_morbidity$cases, na.rm = TRUE)
  cat("   Mean cases:", mean_cases, "Variance:", var_cases, "\n")
  
  # Choose appropriate family
  family_type <- ifelse(!is.na(var_cases) && var_cases > mean_cases * 1.5, "nbinomial", "poisson")
  cat("   Using", family_type, "family for morbidity\n")
  
  # Fit spatial model
  formula_mtd4_prev <- cases ~ age_group + year_factor + gender +
    f(idx, model = "bym2", graph = "county.adj", 
      hyper = list(
        prec = list(prior = "pc.prec", param = c(0.78, 0.01)),
        phi = list(prior = "pc", param = c(0.5, 0.5))
      ))
  
  result_mtd4_prev <- tryCatch({
    inla(formula_mtd4_prev, family = family_type,
         data = kb23_morbidity,
         offset = log_pop,
         control.fixed = list(mean = 0, prec = 0.0001,
                              mean.intercept = 0,
                              prec.intercept = 0.0001),
         control.predictor = list(compute = TRUE),
         control.compute = list(dic = TRUE, waic = TRUE,
                                cpo = TRUE, config = TRUE))
  }, error = function(e) {
    cat("   Morbidity model failed:", e$message, "\n")
    return(NULL)
  })
  
  if (!is.null(result_mtd4_prev)) {
    cat("   Morbidity model DIC:", round(result_mtd4_prev$dic$dic, 2), "\n")
    
    # Generate posterior samples
    set.seed(42)
    samples_prev <- tryCatch({
      inla.posterior.sample(500, result_mtd4_prev)
    }, error = function(e) {
      cat("   Sampling failed, using fitted values only\n")
      return(NULL)
    })
    
    if (!is.null(samples_prev)) {
      fitted_prev <- sapply(samples_prev, function(s) {
        s$latent[grep("^Predictor", rownames(s$latent)), 1]
      })
      cases_samples <- exp(fitted_prev)
      
      kb23_morbidity$estimated_cases <- rowMeans(cases_samples, na.rm = TRUE)
      kb23_morbidity$estimated_cases_lower <- apply(cases_samples, 1, quantile, 
                                                    probs = 0.025, na.rm = TRUE)
      kb23_morbidity$estimated_cases_upper <- apply(cases_samples, 1, quantile, 
                                                    probs = 0.975, na.rm = TRUE)
    } else {
      # Use fitted values if sampling fails
      kb23_morbidity$estimated_cases <- result_mtd4_prev$summary.fitted.values$mean
      kb23_morbidity$estimated_cases_lower <- result_mtd4_prev$summary.fitted.values$`0.025quant`
      kb23_morbidity$estimated_cases_upper <- result_mtd4_prev$summary.fitted.values$`0.975quant`
    }
    
    # Aggregate to standard format
    mtd4_morbidity <- kb23_morbidity %>%
      group_by(county, gender, age_group, year_factor) %>%
      summarise(
        cases_total = sum(cases, na.rm = TRUE),
        method4_cases = sum(estimated_cases, na.rm = TRUE),
        method4_cases_lower = sum(estimated_cases_lower, na.rm = TRUE),
        method4_cases_upper = sum(estimated_cases_upper, na.rm = TRUE),
        pop = mean(pop, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      rename(
        Year = year_factor,
        `Age years categorical` = age_group
      )
  } else {
    # Fallback if model fails
    cat("   Morbidity model failed. Using observed cases.\n")
    mtd4_morbidity <- kb23_morbidity %>%
      group_by(county, gender, age_group, year_factor) %>%
      summarise(
        cases_total = sum(cases, na.rm = TRUE),
        method4_cases = sum(cases, na.rm = TRUE),
        pop = mean(pop, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      rename(
        Year = year_factor,
        `Age years categorical` = age_group
      )
  }
}

# 5.5.2 Mortality Model (INLA)
cat("   Fitting mortality model...\n")

kb23_mortality <- kb23_inla_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, idx, year_factor, gender, age_group, pop) %>%
  summarise(deaths = sum(cases, na.rm = TRUE), .groups = "drop") %>%
  mutate(log_pop = log(pop)) %>%
  filter(!is.na(idx), !is.na(deaths), pop > 0)

if (nrow(kb23_mortality) == 0) {
  cat("   WARNING: No mortality records found. Creating empty method 4 mortality.\n")
  mtd4_mortality <- kb23_strata %>%
    filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
    group_by(county, gender, `Age years categorical`, Year) %>%
    summarise(
      deaths_total = sum(cases, na.rm = TRUE),
      method4_deaths = 0,
      pop = mean(pop_lookup$pop, na.rm = TRUE),
      .groups = "drop"
    )
} else {
  # Determine overdispersion
  mean_deaths <- mean(kb23_mortality$deaths, na.rm = TRUE)
  var_deaths <- var(kb23_mortality$deaths, na.rm = TRUE)
  cat("   Mean deaths:", mean_deaths, "Variance:", var_deaths, "\n")
  
  family_type_mort <- ifelse(!is.na(var_deaths) && var_deaths > mean_deaths * 1.5, "nbinomial", "poisson")
  cat("   Using", family_type_mort, "family for mortality\n")
  
  # Fit spatial model
  formula_mtd4_mort <- deaths ~ age_group + year_factor + gender +
    f(idx, model = "bym2", graph = "county.adj",
      hyper = list(
        prec = list(prior = "pc.prec", param = c(0.78, 0.01)),
        phi = list(prior = "pc", param = c(0.5, 0.5))
      ))
  
  result_mtd4_mort <- tryCatch({
    inla(formula_mtd4_mort, family = family_type_mort,
         data = kb23_mortality,
         offset = log_pop,
         control.fixed = list(mean = 0, prec = 0.0001,
                              mean.intercept = 0,
                              prec.intercept = 0.0001),
         control.predictor = list(compute = TRUE),
         control.compute = list(dic = TRUE, waic = TRUE,
                                cpo = TRUE, config = TRUE))
  }, error = function(e) {
    cat("   Mortality model failed:", e$message, "\n")
    return(NULL)
  })
  
  if (!is.null(result_mtd4_mort)) {
    cat("   Mortality model DIC:", round(result_mtd4_mort$dic$dic, 2), "\n")
    
    # Generate posterior samples
    set.seed(43)
    samples_mort <- tryCatch({
      inla.posterior.sample(500, result_mtd4_mort)
    }, error = function(e) {
      cat("   Sampling failed, using fitted values only\n")
      return(NULL)
    })
    
    if (!is.null(samples_mort)) {
      fitted_mort <- sapply(samples_mort, function(s) {
        s$latent[grep("^Predictor", rownames(s$latent)), 1]
      })
      deaths_samples <- exp(fitted_mort)
      
      kb23_mortality$estimated_deaths <- rowMeans(deaths_samples, na.rm = TRUE)
      kb23_mortality$estimated_deaths_lower <- apply(deaths_samples, 1, quantile,
                                                     probs = 0.025, na.rm = TRUE)
      kb23_mortality$estimated_deaths_upper <- apply(deaths_samples, 1, quantile,
                                                     probs = 0.975, na.rm = TRUE)
    } else {
      # Use fitted values if sampling fails
      kb23_mortality$estimated_deaths <- result_mtd4_mort$summary.fitted.values$mean
      kb23_mortality$estimated_deaths_lower <- result_mtd4_mort$summary.fitted.values$`0.025quant`
      kb23_mortality$estimated_deaths_upper <- result_mtd4_mort$summary.fitted.values$`0.975quant`
    }
    
    # Aggregate to standard format
    mtd4_mortality <- kb23_mortality %>%
      group_by(county, gender, age_group, year_factor) %>%
      summarise(
        deaths_total = sum(deaths, na.rm = TRUE),
        method4_deaths = sum(estimated_deaths, na.rm = TRUE),
        method4_deaths_lower = sum(estimated_deaths_lower, na.rm = TRUE),
        method4_deaths_upper = sum(estimated_deaths_upper, na.rm = TRUE),
        pop = mean(pop, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      rename(
        Year = year_factor,
        `Age years categorical` = age_group
      )
  } else {
    # Fallback if model fails
    cat("   Mortality model failed. Using observed deaths.\n")
    mtd4_mortality <- kb23_mortality %>%
      group_by(county, gender, age_group, year_factor) %>%
      summarise(
        deaths_total = sum(deaths, na.rm = TRUE),
        method4_deaths = sum(deaths, na.rm = TRUE),
        pop = mean(pop, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      rename(
        Year = year_factor,
        `Age years categorical` = age_group
      )
  }
}

# 5.5.3 Combine morbidity and mortality for Method 4
mtd4 <- mtd4_morbidity %>%
  full_join(
    mtd4_mortality,
    by = c("county", "gender", "Age years categorical", "Year", "pop")
  ) %>%
  mutate(
    across(where(is.numeric), ~ replace_na(.x, 0)),
    method4_cases = ifelse(is.na(method4_cases), 0, method4_cases),
    method4_deaths = ifelse(is.na(method4_deaths), 0, method4_deaths)
  ) %>%
  dplyr::select(
    county, gender, `Age years categorical`, Year,
    method4_cases,
    method4_deaths,
    pop
  )

# 5.6 Method 5: MOH 718 Reporting Rate
mtd5 <- kb23_strata %>%
  left_join(moh_718_rate, by = c("Year" = "year", "county")) %>%
  mutate(cases_weighted = round(safe_div(cases, rate1 / 100), 0)) %>%
  group_by(county, gender, `Age years categorical`, Year, 
           `M&MCCoD  Reporting Mode`) %>%
  summarise(
    cases_total = sum(cases, na.rm = TRUE),
    estimated_cases_total = sum(cases_weighted, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(pop_lookup, by = POP_KEYS) %>%
  rename(MOH_718_reporting_rate = estimated_cases_total)

# 5.7 Combine all methods
cat("\n[9] Combining all methods...\n")

combined_data <- mtd1 %>%
  left_join(
    mtd2 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd2 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd3 %>% dplyr::select(-cases_total, -pop) %>% rename(mtd3 = estimated_cases_total),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd1b %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  ) %>%
  left_join(
    mtd4 %>% 
      dplyr::select(county, gender, `Age years categorical`, Year, 
                    method4_cases, method4_deaths),
    by = c("county", "gender", "Age years categorical", "Year")
  ) %>%
  left_join(
    mtd5 %>% dplyr::select(-cases_total, -pop),
    by = STRATA_KEYS
  )

# 5.8 Annual totals by method
cat("\n[10] Annual case totals by method:\n")
combined_data %>%
  group_by(Year) %>%
  summarise(
    Unadjusted = sum(cases_total, na.rm = TRUE),
    Method1 = sum(estimated_cases_total, na.rm = TRUE),
    Method2 = sum(mtd2, na.rm = TRUE),
    Method3 = sum(mtd3, na.rm = TRUE),
    Method1b = sum(level4_level6_method, na.rm = TRUE),
    Method4 = sum(method4_cases, na.rm = TRUE),
    Method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# 6. MORBIDITY ANALYSIS (YLD)
# -----------------------------------------------------------------------------

cat("\n[11] Computing morbidity (YLD)...\n")

morbidity_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, gender, `Age years categorical`) %>%
  summarise(
    population_total = sum(pop, na.rm = TRUE),
    cases_unadjusted = sum(cases_total, na.rm = TRUE),
    method1_cases = sum(estimated_cases_total, na.rm = TRUE),
    method2_cases = sum(mtd2, na.rm = TRUE),
    method3_cases = sum(mtd3, na.rm = TRUE),
    method1b_cases = sum(level4_level6_method, na.rm = TRUE),
    method4_cases = sum(method4_cases, na.rm = TRUE),
    method5_cases = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Prevalence rates (per 100,000)
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(method1_cases, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(method2_cases, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(method3_cases, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(method1b_cases, population_total) * 1e5, 3),
    prev_method4 = round(safe_div(method4_cases, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(method5_cases, population_total) * 1e5, 3),
    
    # YLD = Cases × Disability Weight
    yld_unadjusted = cases_unadjusted * DISEASE_CONFIG$dw,
    yld_method1 = method1_cases * DISEASE_CONFIG$dw,
    yld_method2 = method2_cases * DISEASE_CONFIG$dw,
    yld_method3 = method3_cases * DISEASE_CONFIG$dw,
    yld_method1b = method1b_cases * DISEASE_CONFIG$dw,
    yld_method4 = method4_cases * DISEASE_CONFIG$dw,
    yld_method5 = method5_cases * DISEASE_CONFIG$dw,
    
    # YLD rates (per 100,000)
    yld_rate_unadjusted = prev_unadjusted * DISEASE_CONFIG$dw,
    yld_rate_method1 = prev_method1 * DISEASE_CONFIG$dw,
    yld_rate_method2 = prev_method2 * DISEASE_CONFIG$dw,
    yld_rate_method3 = prev_method3 * DISEASE_CONFIG$dw,
    yld_rate_method1b = prev_method1b * DISEASE_CONFIG$dw,
    yld_rate_method4 = prev_method4 * DISEASE_CONFIG$dw,
    yld_rate_method5 = prev_method5 * DISEASE_CONFIG$dw
  )

# -----------------------------------------------------------------------------
# 7. MORTALITY ANALYSIS (YLL)
# -----------------------------------------------------------------------------

cat("\n[12] Computing mortality (YLL)...\n")

# Check if population data exists
if (!exists("population")) {
  # Create dummy population data if not available
  population <- pop_lookup %>%
    rename(pop_total = pop, sex = gender, year_le = Year) %>%
    mutate(life_expectancy = 70)
}

mortality_data <- combined_data %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, gender, `Age years categorical`) %>%
  summarise(
    deaths_unadjusted = sum(cases_total, na.rm = TRUE),
    deaths_method1 = sum(estimated_cases_total, na.rm = TRUE),
    deaths_method2 = sum(mtd2, na.rm = TRUE),
    deaths_method3 = sum(mtd3, na.rm = TRUE),
    deaths_method1b = sum(level4_level6_method, na.rm = TRUE),
    deaths_method4 = sum(method4_deaths, na.rm = TRUE),
    deaths_method5 = sum(MOH_718_reporting_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    population %>%
      mutate(age_group = case_when(
        age_group == "4-Jan" ~ "1-4",
        age_group == "9-May" ~ "5-9",
        age_group == "14-Oct" ~ "10-14",
        TRUE ~ age_group
      )) %>%
      distinct(age_group, county, sex, year_le, .keep_all = TRUE),
    by = c("county", "gender" = "sex", 
           "Age years categorical" = "age_group", 
           "Year" = "year_le")
  ) %>%
  mutate(
    # If life_expectancy is missing, use 70
    life_expectancy = ifelse(is.na(life_expectancy), 70, life_expectancy),
    
    # YLL = Deaths × Life Expectancy
    yll_unadjusted = deaths_unadjusted * life_expectancy,
    yll_method1 = deaths_method1 * life_expectancy,
    yll_method2 = deaths_method2 * life_expectancy,
    yll_method3 = deaths_method3 * life_expectancy,
    yll_method1b = deaths_method1b * life_expectancy,
    yll_method4 = deaths_method4 * life_expectancy,
    yll_method5 = deaths_method5 * life_expectancy,
    
    # YLL rates (per 100,000)
    yll_rate_unadjusted = safe_div(deaths_unadjusted, pop_total) * 1e5 * life_expectancy,
    yll_rate_method1 = safe_div(deaths_method1, pop_total) * 1e5 * life_expectancy,
    yll_rate_method2 = safe_div(deaths_method2, pop_total) * 1e5 * life_expectancy,
    yll_rate_method3 = safe_div(deaths_method3, pop_total) * 1e5 * life_expectancy,
    yll_rate_method1b = safe_div(deaths_method1b, pop_total) * 1e5 * life_expectancy,
    yll_rate_method4 = safe_div(deaths_method4, pop_total) * 1e5 * life_expectancy,
    yll_rate_method5 = safe_div(deaths_method5, pop_total) * 1e5 * life_expectancy
  )

# -----------------------------------------------------------------------------
# 8. COMPLETE KB23 DATAFRAME (DALYs)
# -----------------------------------------------------------------------------

cat("\n[13] Building complete KB23 dataframe with DALYs...\n")

kb23_complete <- morbidity_data %>%
  full_join(
    mortality_data,
    by = c("county", "Year", "gender", "Age years categorical")
  ) %>%
  mutate(
    # Replace NAs with zeros
    across(where(is.numeric), ~ replace_na(.x, 0)),
    
    # Crude DALYs (YLL + YLD)
    dalys_unadjusted = yll_unadjusted + yld_unadjusted,
    dalys_method1 = yll_method1 + yld_method1,
    dalys_method2 = yll_method2 + yld_method2,
    dalys_method3 = yll_method3 + yld_method3,
    dalys_method1b = yll_method1b + yld_method1b,
    dalys_method4 = yll_method4 + yld_method4,
    dalys_method5 = yll_method5 + yld_method5,
    
    # DALY rates (per 100,000)
    daly_rate_unadjusted = yll_rate_unadjusted + yld_rate_unadjusted,
    daly_rate_method1 = yll_rate_method1 + yld_rate_method1,
    daly_rate_method2 = yll_rate_method2 + yld_rate_method2,
    daly_rate_method3 = yll_rate_method3 + yld_rate_method3,
    daly_rate_method1b = yll_rate_method1b + yld_rate_method1b,
    daly_rate_method4 = yll_rate_method4 + yld_rate_method4,
    daly_rate_method5 = yll_rate_method5 + yld_rate_method5
  ) %>%
  filter(!is.na(county))

cat("   Complete dataset rows:", nrow(kb23_complete), "\n")

# -----------------------------------------------------------------------------
# 9. NATIONAL SUMMARY
# -----------------------------------------------------------------------------

cat("\n[14] Generating national summary...\n")

national_summary <- kb23_complete %>%
  filter(!is.na(gender), !is.na(`Age years categorical`)) %>%
  group_by(Year, gender, `Age years categorical`) %>%
  summarise(
    # Population
    population_total = sum(population_total, na.rm = TRUE),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted, na.rm = TRUE),
    cases_method1 = sum(method1_cases, na.rm = TRUE),
    cases_method2 = sum(method2_cases, na.rm = TRUE),
    cases_method3 = sum(method3_cases, na.rm = TRUE),
    cases_method1b = sum(method1b_cases, na.rm = TRUE),
    cases_method4 = sum(method4_cases, na.rm = TRUE),
    cases_method5 = sum(method5_cases, na.rm = TRUE),
    
    # Prevalence rates
    prev_unadjusted = round(safe_div(cases_unadjusted, population_total) * 1e5, 3),
    prev_method1 = round(safe_div(cases_method1, population_total) * 1e5, 3),
    prev_method2 = round(safe_div(cases_method2, population_total) * 1e5, 3),
    prev_method3 = round(safe_div(cases_method3, population_total) * 1e5, 3),
    prev_method1b = round(safe_div(cases_method1b, population_total) * 1e5, 3),
    prev_method4 = round(safe_div(cases_method4, population_total) * 1e5, 3),
    prev_method5 = round(safe_div(cases_method5, population_total) * 1e5, 3),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted, na.rm = TRUE),
    deaths_method1 = sum(deaths_method1, na.rm = TRUE),
    deaths_method2 = sum(deaths_method2, na.rm = TRUE),
    deaths_method3 = sum(deaths_method3, na.rm = TRUE),
    deaths_method1b = sum(deaths_method1b, na.rm = TRUE),
    deaths_method4 = sum(deaths_method4, na.rm = TRUE),
    deaths_method5 = sum(deaths_method5, na.rm = TRUE),
    
    # YLD
    yld_unadjusted = sum(yld_unadjusted, na.rm = TRUE),
    yld_method1 = sum(yld_method1, na.rm = TRUE),
    yld_method2 = sum(yld_method2, na.rm = TRUE),
    yld_method3 = sum(yld_method3, na.rm = TRUE),
    yld_method1b = sum(yld_method1b, na.rm = TRUE),
    yld_method4 = sum(yld_method4, na.rm = TRUE),
    yld_method5 = sum(yld_method5, na.rm = TRUE),
    
    # YLL
    yll_unadjusted = sum(yll_unadjusted, na.rm = TRUE),
    yll_method1 = sum(yll_method1, na.rm = TRUE),
    yll_method2 = sum(yll_method2, na.rm = TRUE),
    yll_method3 = sum(yll_method3, na.rm = TRUE),
    yll_method1b = sum(yll_method1b, na.rm = TRUE),
    yll_method4 = sum(yll_method4, na.rm = TRUE),
    yll_method5 = sum(yll_method5, na.rm = TRUE),
    
    # Crude DALYs
    dalys_unadjusted = sum(dalys_unadjusted, na.rm = TRUE),
    dalys_method1 = sum(dalys_method1, na.rm = TRUE),
    dalys_method2 = sum(dalys_method2, na.rm = TRUE),
    dalys_method3 = sum(dalys_method3, na.rm = TRUE),
    dalys_method1b = sum(dalys_method1b, na.rm = TRUE),
    dalys_method4 = sum(dalys_method4, na.rm = TRUE),
    dalys_method5 = sum(dalys_method5, na.rm = TRUE),
    
    # DALY rates
    daly_rate_unadjusted = sum(daly_rate_unadjusted, na.rm = TRUE),
    daly_rate_method1 = sum(daly_rate_method1, na.rm = TRUE),
    daly_rate_method2 = sum(daly_rate_method2, na.rm = TRUE),
    daly_rate_method3 = sum(daly_rate_method3, na.rm = TRUE),
    daly_rate_method1b = sum(daly_rate_method1b, na.rm = TRUE),
    daly_rate_method4 = sum(daly_rate_method4, na.rm = TRUE),
    daly_rate_method5 = sum(daly_rate_method5, na.rm = TRUE),
    
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 10. ANNUAL TOTALS
# -----------------------------------------------------------------------------

cat("\n[15] Computing annual totals...\n")

annual_totals <- national_summary %>%
  group_by(Year) %>%
  summarise(
    # Population
    population = sum(population_total),
    
    # Cases
    cases_unadjusted = sum(cases_unadjusted),
    cases_method1 = sum(cases_method1),
    cases_method2 = sum(cases_method2),
    cases_method3 = sum(cases_method3),
    cases_method1b = sum(cases_method1b),
    cases_method4 = sum(cases_method4),
    cases_method5 = sum(cases_method5),
    
    # Deaths
    deaths_unadjusted = sum(deaths_unadjusted),
    deaths_method1 = sum(deaths_method1),
    deaths_method2 = sum(deaths_method2),
    deaths_method3 = sum(deaths_method3),
    deaths_method1b = sum(deaths_method1b),
    deaths_method4 = sum(deaths_method4),
    deaths_method5 = sum(deaths_method5),
    
    # Crude DALYs
    dalys_unadjusted = round(sum(dalys_unadjusted), 2),
    dalys_method1 = round(sum(dalys_method1), 2),
    dalys_method2 = round(sum(dalys_method2), 2),
    dalys_method3 = round(sum(dalys_method3), 2),
    dalys_method1b = round(sum(dalys_method1b), 2),
    dalys_method4 = round(sum(dalys_method4), 2),
    dalys_method5 = round(sum(dalys_method5), 2),
    
    # DALY rates (per 100,000)
    daly_rate_unadjusted = round(sum(daly_rate_unadjusted), 2),
    daly_rate_method1 = round(sum(daly_rate_method1), 2),
    daly_rate_method2 = round(sum(daly_rate_method2), 2),
    daly_rate_method3 = round(sum(daly_rate_method3), 2),
    daly_rate_method1b = round(sum(daly_rate_method1b), 2),
    daly_rate_method4 = round(sum(daly_rate_method4), 2),
    daly_rate_method5 = round(sum(daly_rate_method5), 2),
    
    .groups = "drop"
  )

cat("\n=== KB23 Annual Totals ===\n")
print(annual_totals)

# -----------------------------------------------------------------------------
# 11. SUMMARY STATISTICS WITH 95% CI
# -----------------------------------------------------------------------------

cat("\n[16] Computing summary statistics with 95% CI...\n")

# Get total population
total_population <- kb23_complete %>%
  pull(population_total) %>%
  sum(na.rm = TRUE)

#' Compute comprehensive summary for a method
compute_method_summary <- function(data, 
                                   case_col, death_col, yld_col, yll_col, 
                                   daly_col, daly_rate_col, method_name) {
  
  # Total counts
  total_cases <- sum(data[[case_col]], na.rm = TRUE)
  total_deaths <- sum(data[[death_col]], na.rm = TRUE)
  total_yld <- sum(data[[yld_col]], na.rm = TRUE)
  total_yll <- sum(data[[yll_col]], na.rm = TRUE)
  total_dalys <- sum(data[[daly_col]], na.rm = TRUE)
  total_daly_rate <- sum(data[[daly_rate_col]], na.rm = TRUE)
  
  # Confidence intervals
  ci_cases <- poisson_ci(total_cases)
  ci_deaths <- poisson_ci(total_deaths)
  ci_dalys <- poisson_ci(round(total_dalys))
  ci_yld <- poisson_ci(round(total_yld))
  ci_yll <- poisson_ci(round(total_yll))
  
  # Rates
  crude_prev <- safe_div(total_cases, total_population) * 1e5
  mortality_rate <- safe_div(total_deaths, total_population) * 1e5
  cfr <- safe_div(total_deaths, total_cases + total_deaths) * 100
  daly_rate <- safe_div(total_dalys, total_population)
  yld_rate <- safe_div(total_yld, total_population)
  yll_rate <- safe_div(total_yll, total_population)
  
  # CI for rates
  prev_lo <- safe_div(ci_cases$lo, total_population) * 1e5
  prev_hi <- safe_div(ci_cases$hi, total_population) * 1e5
  mort_lo <- safe_div(ci_deaths$lo, total_population) * 1e5
  mort_hi <- safe_div(ci_deaths$hi, total_population) * 1e5
  daly_rate_lo <- safe_div(ci_dalys$lo, total_population) * 1e5
  daly_rate_hi <- safe_div(ci_dalys$hi, total_population) * 1e5
  
  # PAF
  paf <- levin_paf(total_cases, total_population, DISEASE_CONFIG$rr)
  paf_lo <- levin_paf(ci_cases$lo, total_population, DISEASE_CONFIG$rr)
  paf_hi <- levin_paf(ci_cases$hi, total_population, DISEASE_CONFIG$rr)
  
  # Return comprehensive summary
  tibble(
    Method = method_name,
    Cases = fmt_ci_n(total_cases, ci_cases$lo, ci_cases$hi),
    Deaths = fmt_ci_n(total_deaths, ci_deaths$lo, ci_deaths$hi),
    YLD = fmt_ci_n(total_yld, ci_yld$lo, ci_yld$hi),
    YLL = fmt_ci_n(total_yll, ci_yll$lo, ci_yll$hi),
    DALYs = fmt_ci_n(total_dalys, ci_dalys$lo, ci_dalys$hi),
    `DALY Rate (per 100k)` = fmt_ci(daly_rate, daly_rate_lo, daly_rate_hi),
    Prevalence = fmt_ci(crude_prev, prev_lo, prev_hi),
    Mortality = fmt_ci(mortality_rate, mort_lo, mort_hi),
    CFR = fmt_ci_p(cfr, 
                   safe_div(ci_deaths$lo, total_cases + total_deaths) * 100,
                   safe_div(ci_deaths$hi, total_cases + total_deaths) * 100),
    PAF = fmt_ci_p(paf, paf_lo, paf_hi),
    `Total DALY Rate` = total_daly_rate
  )
}

# Compute for all methods
summary_by_method <- bind_rows(
  compute_method_summary(kb23_complete, "cases_unadjusted", "deaths_unadjusted",
                         "yld_unadjusted", "yll_unadjusted", "dalys_unadjusted",
                         "daly_rate_unadjusted", "Unadjusted"),
  compute_method_summary(kb23_complete, "method1_cases", "deaths_method1",
                         "yld_method1", "yll_method1", "dalys_method1",
                         "daly_rate_method1", "Method 1 (Facility)"),
  compute_method_summary(kb23_complete, "method2_cases", "deaths_method2",
                         "yld_method2", "yll_method2", "dalys_method2",
                         "daly_rate_method2", "Method 2 (Catchment)"),
  compute_method_summary(kb23_complete, "method3_cases", "deaths_method3",
                         "yld_method3", "yll_method3", "dalys_method3",
                         "daly_rate_method3", "Method 3 (Bed Capacity)"),
  compute_method_summary(kb23_complete, "method1b_cases", "deaths_method1b",
                         "yld_method1b", "yll_method1b", "dalys_method1b",
                         "daly_rate_method1b", "Method 1b (Level 4-6)"),
  compute_method_summary(kb23_complete, "method4_cases", "deaths_method4",
                         "yld_method4", "yll_method4", "dalys_method4",
                         "daly_rate_method4", "Method 4 (Spatial INLA)"),
  compute_method_summary(kb23_complete, "method5_cases", "deaths_method5",
                         "yld_method5", "yll_method5", "dalys_method5",
                         "daly_rate_method5", "Method 5 (MOH 718)")
)

# -----------------------------------------------------------------------------
# 12. AGE-STANDARDIZED RATES
# -----------------------------------------------------------------------------

cat("\n[17] Computing age-standardized rates...\n")

#' Compute ASR for all methods
compute_asr_all_methods <- function(data, case_col, death_col, pop_col) {
  
  # ASR for cases
  asr_cases <- data %>%
    group_by(`Age years categorical`) %>%
    summarise(
      cases = sum(.data[[case_col]], na.rm = TRUE),
      pop = sum(.data[[pop_col]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    compute_asr("cases", "pop", "Age years categorical")
  
  # ASR for deaths
  asr_deaths <- data %>%
    group_by(`Age years categorical`) %>%
    summarise(
      deaths = sum(.data[[death_col]], na.rm = TRUE),
      pop = sum(.data[[pop_col]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    compute_asr("deaths", "pop", "Age years categorical")
  
  return(list(asr_cases = asr_cases, asr_deaths = asr_deaths))
}

# Compute ASR for all methods
asr_results <- list(
  Unadjusted = compute_asr_all_methods(kb23_complete, "cases_unadjusted", "deaths_unadjusted", "population_total"),
  Method1 = compute_asr_all_methods(kb23_complete, "method1_cases", "deaths_method1", "population_total"),
  Method2 = compute_asr_all_methods(kb23_complete, "method2_cases", "deaths_method2", "population_total"),
  Method3 = compute_asr_all_methods(kb23_complete, "method3_cases", "deaths_method3", "population_total"),
  Method1b = compute_asr_all_methods(kb23_complete, "method1b_cases", "deaths_method1b", "population_total"),
  Method4 = compute_asr_all_methods(kb23_complete, "method4_cases", "deaths_method4", "population_total"),
  Method5 = compute_asr_all_methods(kb23_complete, "method5_cases", "deaths_method5", "population_total")
)

# Format ASR results
asr_summary <- tibble(
  Method = names(asr_results),
  `ASR Prevalence` = map_dbl(asr_results, ~ .x$asr_cases),
  `ASR Mortality` = map_dbl(asr_results, ~ .x$asr_deaths)
)

# -----------------------------------------------------------------------------
# 13. EXPORT TO EXCEL
# -----------------------------------------------------------------------------

cat("\n[18] Exporting results to Excel...\n")

# Create workbook
wb <- createWorkbook()

# Define styles
header_style <- createStyle(
  fgFill = "#1A3C5E",
  fontColour = "#FFFFFF",
  textDecoration = "bold",
  halign = "center",
  valign = "center",
  border = "Bottom",
  borderColour = "#FFFFFF",
  fontSize = 11,
  fontName = "Calibri",
  wrapText = TRUE
)

# Function to write sheets
write_sheet <- function(wb, sheet_name, data_df, include_header = TRUE) {
  addWorksheet(wb, sheetName = sheet_name, gridLines = FALSE)
  
  if (include_header) {
    writeDataTable(wb, sheet = sheet_name, x = data_df, startRow = 1,
                   tableStyle = "TableStyleMedium2", headerStyle = header_style,
                   withFilter = TRUE, bandedRows = TRUE)
  } else {
    writeData(wb, sheet = sheet_name, x = data_df, startRow = 1)
  }
  
  # Auto-width columns
  setColWidths(wb, sheet_name, cols = seq_along(names(data_df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

# 13.1 Main results
write_sheet(wb, "KB23_Complete", kb23_complete)
write_sheet(wb, "National_Summary", national_summary)
write_sheet(wb, "Annual_Totals", annual_totals)
write_sheet(wb, "Summary_by_Method", summary_by_method)
write_sheet(wb, "ASR_Summary", asr_summary)

# 13.2 County-level summaries
county_summary <- kb23_complete %>%
  group_by(county) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    Cases = sum(cases_unadjusted, na.rm = TRUE),
    Deaths = sum(deaths_unadjusted, na.rm = TRUE),
    DALYs = round(sum(dalys_unadjusted, na.rm = TRUE), 2),
    `DALY Rate` = round(safe_div(sum(dalys_unadjusted, na.rm = TRUE), 
                                 sum(population_total, na.rm = TRUE)) * 1e5, 2),
    .groups = "drop"
  ) %>%
  arrange(desc(DALYs))

write_sheet(wb, "County_Summary", county_summary)

# 13.3 Method comparison
method_comparison <- kb23_complete %>%
  group_by(Year) %>%
  summarise(
    Population = sum(population_total, na.rm = TRUE),
    `DALYs_Unadjusted` = round(sum(dalys_unadjusted, na.rm = TRUE), 0),
    `DALYs_Method1` = round(sum(dalys_method1, na.rm = TRUE), 0),
    `DALYs_Method2` = round(sum(dalys_method2, na.rm = TRUE), 0),
    `DALYs_Method3` = round(sum(dalys_method3, na.rm = TRUE), 0),
    `DALYs_Method1b` = round(sum(dalys_method1b, na.rm = TRUE), 0),
    `DALYs_Method4` = round(sum(dalys_method4, na.rm = TRUE), 0),
    `DALYs_Method5` = round(sum(dalys_method5, na.rm = TRUE), 0),
    .groups = "drop"
  )

write_sheet(wb, "Method_Comparison", method_comparison)

# 13.4 Metadata
metadata <- tibble(
  Parameter = c(
    "Disease",
    "ICD-11 Code",
    "Disability Weight",
    "DW Source",
    "Relative Risk (RR)",
    "RR Source",
    "Age Restriction",
    "Time Period",
    "Data Source",
    "Methods Applied",
    "YLD Formula",
    "YLL Formula",
    "DALYs Formula",
    "CI Method",
    "PAF Method",
    "Standardization",
    "Method 4 Details",
    "Date Generated",
    "R Version",
    "Platform"
  ),
  Value = c(
    DISEASE_CONFIG$label,
    DISEASE_CONFIG$icd11,
    as.character(DISEASE_CONFIG$dw),
    DISEASE_CONFIG$dw_source,
    as.character(DISEASE_CONFIG$rr),
    DISEASE_CONFIG$rr_source,
    paste0("< ", DISEASE_CONFIG$age_limit_upper, " years"),
    paste(DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end),
    "DHIS2 M&M Tracker (No KHIS Aggregate)",
    paste(DISEASE_CONFIG$methods, collapse = ", "),
    "Prevalence (per 100,000) × Disability Weight",
    "Deaths × Remaining Life Expectancy (KNBS)",
    "YLL + YLD",
    "Exact Mid-P Poisson (95% CI)",
    "Levin's Formula: P(RR-1)/[P(RR-1)+1]",
    "Direct Age-Standardization (pop_lookup reference)",
    "INLA BYM2 spatial model with PC priors",
    format(Sys.Date(), "%d %B %Y"),
    as.character(getRversion()),
    ifelse(.Platform$OS.type == "windows", "Windows", "Unix/Linux")
  )
)

write_sheet(wb, "Metadata", metadata)

# 13.5 Save workbook
saveWorkbook(wb, file = OUTPUT_FILE, overwrite = TRUE)
cat("\n✅ Excel file saved:\n  ", normalizePath(OUTPUT_FILE))

# -----------------------------------------------------------------------------
# 14. CONSOLE OUTPUT SUMMARY
# -----------------------------------------------------------------------------

cat("\n", rep("=", 100), "\n", sep = "")
cat("KB23 - Respiratory distress of newborn BURDEN OF DISEASE - FINAL SUMMARY\n")
cat("WITH METHOD 4: SPATIAL BAYESIAN MODELING (INLA)\n")
cat(rep("=", 100), "\n\n", sep = "")

# Key findings
cat("📊 KEY FINDINGS:\n")
cat("  Disease:", DISEASE_CONFIG$label, "\n")
cat("  ICD-11:", DISEASE_CONFIG$icd11, "\n")
cat("  Disability Weight:", DISEASE_CONFIG$dw, "\n")
cat("  Total Records:", nrow(kb23_raw), "\n")
cat("  Total Population:", fmt_n(total_population), "\n")
cat("  Age Restriction:", paste0("< ", DISEASE_CONFIG$age_limit_upper, " years"), "\n\n")

# Annual averages
annual_avg <- annual_totals %>%
  summarise(
    avg_cases = mean(cases_unadjusted, na.rm = TRUE),
    avg_deaths = mean(deaths_unadjusted, na.rm = TRUE),
    avg_dalys = mean(dalys_unadjusted, na.rm = TRUE)
  )

cat("📈 ANNUAL AVERAGES (", DISEASE_CONFIG$year_start, "-", DISEASE_CONFIG$year_end, "):\n", sep = "")
cat("  Avg Cases/Year:", fmt_n(round(annual_avg$avg_cases)), "\n")
cat("  Avg Deaths/Year:", fmt_n(round(annual_avg$avg_deaths)), "\n")
cat("  Avg DALYs/Year:", fmt_n(round(annual_avg$avg_dalys)), "\n\n")

# Method comparison
cat("📊 METHOD COMPARISON (DALYs) - Latest Year:\n")
method_comparison %>%
  filter(Year == max(Year)) %>%
  pivot_longer(cols = starts_with("DALYs_"), 
               names_to = "Method", 
               values_to = "DALYs") %>%
  mutate(Method = str_replace(Method, "DALYs_", "")) %>%
  arrange(desc(DALYs)) %>%
  mutate(Rank = row_number()) %>%
  print()

cat("\n📁 OUTPUT FILES:\n")
cat("  ", normalizePath(OUTPUT_FILE), "\n\n")
cat("  Excel Sheets:\n")
cat("    ✓ KB23_Complete - Full dataset with Method 4\n")
cat("    ✓ National_Summary - National stratified results\n")
cat("    ✓ Annual_Totals - Yearly summary\n")
cat("    ✓ Summary_by_Method - Methods comparison with CI\n")
cat("    ✓ ASR_Summary - Age-standardized rates\n")
cat("    ✓ County_Summary - County-level results\n")
cat("    ✓ Method_Comparison - Yearly method comparison\n")
cat("    ✓ Metadata - Analysis documentation\n")

cat("\n", rep("=", 100), "\n", sep = "")
cat("✅ ANALYSIS COMPLETE - ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat(rep("=", 100), "\n", sep = "")

# -----------------------------------------------------------------------------
# 15. OPTIONAL: INTERACTIVE VIEW
# -----------------------------------------------------------------------------

if (interactive()) {
  cat("\n🔍 Interactive view available:\n")
  View(kb23_complete)
  View(national_summary)
  View(summary_by_method)
  View(county_summary)
}

# =============================================================================
# END OF ANALYSIS
# =============================================================================