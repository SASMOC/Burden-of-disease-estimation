################################################################################
# KIDNEY TRANSPLANTATION DATA ANALYSIS PIPELINE
# Complete Code for Systematic Review Data Integration and Pooled Analysis
# With Column Organization into Clinical, Cost, GHE, and BoD Categories
# Author: Data Analysis Team
# Date: 2026-06-25
################################################################################

# ==============================================================================
# SECTION 1: LIBRARY LOADING AND DATA IMPORT
# ==============================================================================

# Load required libraries
library(dplyr)
library(tidyr)
library(meta)
library(metafor)
library(ggplot2)
library(stringr)
library(reshape2)
library(gridExtra)
library(forestplot)
library(rmeta)
library(vroom)

# Data import
data <- suppressMessages(
  suppressWarnings(
    vroom(
      "../Burden-of-disease-estimation/Literature data extracted/extraction_project_30_new_template - extraction_project_30_new_template.csv"
    )
  )
)

# Check data dimensions
cat("\n=== DATA LOADED ===\n")
cat(paste("Rows:", dim(data)[1], "\n"))
cat(paste("Columns:", dim(data)[2], "\n"))

# ==============================================================================
# SECTION 2: ENHANCED DATA CLEANING FUNCTIONS
# ==============================================================================

# Function to clean numeric columns
clean_numeric <- function(x) {
  if(is.null(x)) return(NA)
  x <- as.character(x)
  x <- gsub("not_available", NA, x)
  x <- gsub("not_applicable", NA, x)
  x <- gsub("NA", NA, x)
  x <- gsub("", NA, x)
  x <- gsub("[^0-9.]", "", x)
  return(as.numeric(x))
}

# Function to split 95% CI strings into lower and upper bounds
split_ci <- function(ci_string) {
  if(is.null(ci_string)) return(data.frame(lower = NA, upper = NA))
  if(is.na(ci_string)) return(data.frame(lower = NA, upper = NA))
  if(ci_string == "not_available") return(data.frame(lower = NA, upper = NA))
  if(ci_string == "NA") return(data.frame(lower = NA, upper = NA))
  if(ci_string == "") return(data.frame(lower = NA, upper = NA))
  
  ci_string <- as.character(ci_string)
  
  # Try different patterns
  # Pattern 1: "lower - upper" or "lower–upper"
  if(grepl("[-–]", ci_string)) {
    parts <- strsplit(ci_string, "[-–]")[[1]]
    if(length(parts) == 2) {
      lower <- clean_numeric(trimws(parts[1]))
      upper <- clean_numeric(trimws(parts[2]))
      if(!is.na(lower) && !is.na(upper)) {
        return(data.frame(lower = lower, upper = upper))
      }
    }
  }
  
  # Pattern 2: "lower, upper" or "lower , upper"
  if(grepl(",", ci_string)) {
    parts <- strsplit(ci_string, ",")[[1]]
    if(length(parts) == 2) {
      lower <- clean_numeric(trimws(parts[1]))
      upper <- clean_numeric(trimws(parts[2]))
      if(!is.na(lower) && !is.na(upper)) {
        return(data.frame(lower = lower, upper = upper))
      }
    }
  }
  
  # Pattern 3: "(lower - upper)" or "(lower–upper)"
  if(grepl("\\(.*[-–].*\\)", ci_string)) {
    ci_clean <- gsub("\\(|\\)", "", ci_string)
    parts <- strsplit(ci_clean, "[-–]")[[1]]
    if(length(parts) == 2) {
      lower <- clean_numeric(trimws(parts[1]))
      upper <- clean_numeric(trimws(parts[2]))
      if(!is.na(lower) && !is.na(upper)) {
        return(data.frame(lower = lower, upper = upper))
      }
    }
  }
  
  # Pattern 4: "lower to upper"
  if(grepl("to", ci_string, ignore.case = TRUE)) {
    parts <- strsplit(ci_string, "to")[[1]]
    if(length(parts) == 2) {
      lower <- clean_numeric(trimws(parts[1]))
      upper <- clean_numeric(trimws(parts[2]))
      if(!is.na(lower) && !is.na(upper)) {
        return(data.frame(lower = lower, upper = upper))
      }
    }
  }
  
  # Pattern 5: "lower - upper" with spaces
  if(grepl("\\s-\\s", ci_string)) {
    parts <- strsplit(ci_string, "\\s-\\s")[[1]]
    if(length(parts) == 2) {
      lower <- clean_numeric(trimws(parts[1]))
      upper <- clean_numeric(trimws(parts[2]))
      if(!is.na(lower) && !is.na(upper)) {
        return(data.frame(lower = lower, upper = upper))
      }
    }
  }
  
  # Pattern 6: Single value (maybe just one bound)
  single_val <- clean_numeric(ci_string)
  if(!is.na(single_val)) {
    return(data.frame(lower = single_val, upper = single_val))
  }
  
  return(data.frame(lower = NA, upper = NA))
}

# Function to extract gender data
extract_gender <- function(male_col, female_col, sample_size_col) {
  males <- clean_numeric(male_col)
  females <- clean_numeric(female_col)
  n <- clean_numeric(sample_size_col)
  
  result <- data.frame(
    males = NA,
    females = NA,
    male_percent = NA,
    female_percent = NA,
    gender_available = FALSE
  )
  
  if(!is.na(males) && !is.na(n) && n > 0) {
    result$males <- males
    result$male_percent <- round(males / n * 100, 1)
    result$gender_available <- TRUE
  }
  
  if(!is.na(females) && !is.na(n) && n > 0) {
    result$females <- females
    result$female_percent <- round(females / n * 100, 1)
    result$gender_available <- TRUE
  }
  
  # If only one gender is available, calculate the other
  if(!is.na(result$males) && is.na(result$females) && !is.na(n)) {
    result$females <- n - result$males
    result$female_percent <- round(result$females / n * 100, 1)
  }
  
  if(!is.na(result$females) && is.na(result$males) && !is.na(n)) {
    result$males <- n - result$females
    result$male_percent <- round(result$males / n * 100, 1)
  }
  
  return(result)
}

# Function to identify African countries
is_african <- function(country) {
  african_countries <- c("Nigeria", "Tanzania", "Cameroon", "South Africa", 
                         "Morocco", "Kenya", "Egypt", "Ghana", "Ethiopia", 
                         "Uganda", "Rwanda", "Burundi", "Sudan", "Algeria",
                         "Tunisia", "Senegal", "Mali", "Zambia", "Zimbabwe",
                         "Botswana", "Namibia", "Mozambique", "Angola",
                         "Congo", "DRC", "Ivory Coast", "Benin", "Togo")
  return(country %in% african_countries)
}

# ==============================================================================
# SECTION 3: COLUMN ORGANIZATION INTO FOUR CATEGORIES
# ==============================================================================

cat("\n=== COLUMN ORGANIZATION ===\n")

# Define column categories
clinical_columns <- c(
  # Study identification
  "document", "title", "first_author", "journal_name", "publication_year", "doi",
  "country.region", "region", "stratum_dimension", "stratum",
  
  # Clinical outcomes
  "type_of_survival_outcome", "survival_rate", "survival_rate_95._ci",
  "survival_rate_95._ci_lower", "survival_rate_95._ci_upper",
  "response_rate", "response_rate_95._ci", "response_rate_95._ci_lower", "response_rate_95._ci_upper",
  "remission_rate", "remission_rate_95._ci", "remission_rate_95._ci_lower", "remission_rate_95._ci_upper",
  "hospitalization_rate", "progression.free_rate",
  "odds_ratio", "odds_ratio_95._ci", "odds_ratio_95._ci_lower", "odds_ratio_95._ci_upper",
  "relative_risk", "relative_risk_95._ci", "relative_risk_95._ci_lower", "relative_risk_95._ci_upper",
  "risk_difference", "risk_difference_95._ci", "risk_difference_95._ci_lower", "risk_difference_95._ci_upper",
  "hazard_ratio", "hazard_ratio_ci", "hazard_ratio_ci_lower", "hazard_ratio_ci_upper",
  
  # Study design and population
  "study_design", "population", "sample_size",
  
  # Demographics
  "age", "mean_age", "age_standard_deviation", "median_age", 
  "interquartile_range_.iqr.", "age_range", "age_categories", "age_unit",
  "no._males", "no._females",
  
  # Complications and adverse events
  "total_adverse_event", "serious_adverse_events_.sae.", "severity_of_adverse_events",
  "drug_toxicity", "treatment_adherance_rate", "treatment_completion_rate", "patient_satisfaction",
  
  # Disease and comorbidities
  "disease", "comorbidity",
  
  # Outcome measures
  "outcome_measure_.qaly._daly.lyd_etc.",
  
  # Utility
  "utility_weight", "utility_weight_95._ci.ui", "utility_weight_95._ci.ui_lower", "utility_weight_95._ci.ui_upper",
  
  # Disability
  "disability_weight", "disability_weight_95._ci.ui", "disability_weight_95._ci.ui_lower", "disability_weight_95._ci.ui_upper",
  
  # Life expectancy
  "life_expectancy"
)

cost_columns <- c(
  # Intervention costs
  "intervention_name", "cost_of_intervention", "cost_of_intervention_lower", 
  "cost_of_intervention_upper", "cost_of_intervention_sd",
  
  # Comparator costs
  "comparator_name", "cost_of_comparator", "cost_of_comparator_lower", 
  "cost_of_comparator_upper", "cost_of_comparator_sd",
  
  # Effects
  "effect_of_intervention", "effect_of_intervention_lower", 
  "effect_of_intervention_upper", "effect_of_intervention_sd",
  "effect_of_comparator", "effect_of_comparator_lower", 
  "effect_of_comparator_upper", "effect_of_comparator_sd",
  
  # Cost-effectiveness
  "incremental_cost.effectiveness_ration_.icer.",
  "primary_cost_driver",
  
  # Currency and perspective
  "currency", "currency_year", "perspective", "dominance",
  
  # Time horizon and discounting
  "time_horizon", "discount_rate", "threshold_refrenced"
)

ghe_columns <- c(
  # Health expenditure and financial protection
  "catastrophic_health_expenditure",  # Note: May need to be added from appraisal criteria
  "financial_protection",             # Note: May need to be added from appraisal criteria
  "out_of_pocket_costs",              # Note: May need to be added from appraisal criteria
  
  # Access and equity
  "access_to_healthcare",             # Note: May need to be added from appraisal criteria
  "equity",                           # Note: May need to be added from appraisal criteria
  
  # Implementation
  "feasibility_of_implementation",    # Note: May need to be added from appraisal criteria
  "budgetary_impact",                 # Note: May need to be added from appraisal criteria
  
  # Population at risk
  "population_at_risk", "population_at_risk_description"
)

bod_columns <- c(
  # Disease burden measures
  "dalys", "dalys_rate", "daly_95._ci.ui", "daly_95._ci.ui_lower", "daly_95._ci.ui_upper",
  "qalys", "qaly_95._ci.ui", "qaly_95._ci.ui_lower", "qaly_95._ci.ui_upper",
  
  # Mortality
  "case_fatality_rate", "case_fatality_rate_95._ci", 
  "case_fatality_rate_95._ci_lower", "case_fatality_rate_95._ci_upper",
  "mortality", "mortality_rate", "mortality_rate_description",
  "mortality_rate_95._ci", "mortality_rate_95._ci_lower", "mortality_rate_95._ci_upper",
  
  # Morbidity
  "morbidity", "morbidity_rate", "morbidity_rate_description",
  "morbidity_rate_95._ci", "morbidity_rate_95._ci_lower", "morbidity_rate_95._ci_upper",
  
  # YLL and YLD
  "yll", "yll_95_._ci", "yll_95_._ci_lower", "yll_95_._ci_upper", "yll_description",
  "yld", "yld_95._ci.ui", "yld_95._ci.ui_lower", "yld_95._ci.ui_upper", "yld_description",
  
  # Incidence
  "crude_incidence_rate", "crude_incidence_rate_description",
  "crude_incidence_rate_95._ci", "crude_incidence_rate_95._ci_lower", "crude_incidence_rate_95._ci_upper",
  "age.standardized_incidence_rate", "age.standardized_incidence_rate_95._ci",
  "age.standardized_incidence_rate_95._ci_lower", "age.standardized_incidence_rate_95._ci_upper",
  "age.standardized_incidence_rate_description",
  
  # Prevalence
  "prevalence", "prevalence_description", "prevalence_95._ci",
  "prevalence_95._ci_lower", "prevalence_95._ci_upper",
  
  # Seroprevalence
  "seroprevalence", "seroprevalence_95.ci", "seroprevalence_95.ci_lower", "seroprevalence_95.ci_upper",
  
  # Population attributable fraction
  "population_attributable_fraction_.paf.", "population_attributable_fraction_95._ci",
  "population_attributable_fraction_95._ci_lower", "population_attributable_fraction_95._ci_upper"
)

# Identify columns not yet categorized
all_columns <- names(data)
categorized_columns <- c(clinical_columns, cost_columns, ghe_columns, bod_columns)
uncategorized_columns <- setdiff(all_columns, categorized_columns)

cat("\nColumn Organization Summary:\n")
cat(paste("Clinical columns:", length(clinical_columns), "\n"))
cat(paste("Cost columns:", length(cost_columns), "\n"))
cat(paste("GHE columns:", length(ghe_columns), "\n"))
cat(paste("BoD columns:", length(bod_columns), "\n"))
cat(paste("Uncategorized columns:", length(uncategorized_columns), "\n"))

if(length(uncategorized_columns) > 0) {
  cat("\nUncategorized columns:\n")
  print(uncategorized_columns)
}

# ==============================================================================
# SECTION 4: ENHANCED DATA CLEANING WITH CI SPLITTING
# ==============================================================================

cat("\n=== ENHANCED DATA CLEANING ===\n")

# Apply CI splitting to all relevant columns
ci_columns <- c(
  "survival_rate_95._ci",
  "hazard_ratio_ci",
  "response_rate_95._ci",
  "remission_rate_95._ci",
  "odds_ratio_95._ci",
  "relative_risk_95._ci",
  "risk_difference_95._ci",
  "daly_95._ci.ui",
  "qaly_95._ci.ui",
  "case_fatality_rate_95._ci",
  "morbidity_rate_95._ci",
  "mortality_rate_95._ci",
  "disability_weight_95._ci.ui",
  "utility_weight_95._ci.ui",
  "prevalence_95._ci",
  "crude_incidence_rate_95._ci",
  "age.standardized_incidence_rate_95._ci",
  "seroprevalence_95.ci"
)

# Initialize list for split CI data
ci_split_results <- list()

# Process each CI column
for(col_name in ci_columns) {
  if(col_name %in% names(data)) {
    cat(paste("Processing:", col_name, "\n"))
    
    # Apply split_ci function to each value
    ci_results <- lapply(data[[col_name]], function(x) {
      split_ci(x)
    })
    
    # Extract lower and upper bounds
    lower_vals <- sapply(ci_results, function(x) x$lower)
    upper_vals <- sapply(ci_results, function(x) x$upper)
    
    # Create new column names
    lower_col <- paste0(col_name, "_lower")
    upper_col <- paste0(col_name, "_upper")
    
    # Add to data
    data[[lower_col]] <- lower_vals
    data[[upper_col]] <- upper_vals
    
    ci_split_results[[col_name]] <- list(lower = lower_col, upper = upper_col)
  }
}

cat("\n=== CI SPLITTING COMPLETE ===\n")
cat(paste("Processed", length(ci_split_results), "CI columns\n"))

# ==============================================================================
# SECTION 5: MAIN DATA CLEANING
# ==============================================================================

cat("\n=== MAIN DATA CLEANING ===\n")

# Clean all numeric columns
data_clean <- data %>%
  mutate(
    # ---- CLINICAL: SURVIVAL ----
    survival_rate_num = clean_numeric(survival_rate),
    survival_rate_ci_lower = clean_numeric(survival_rate_95._ci_lower),
    survival_rate_ci_upper = clean_numeric(survival_rate_95._ci_upper),
    
    # ---- CLINICAL: SAMPLE SIZE ----
    sample_size_num = clean_numeric(sample_size),
    
    # ---- CLINICAL: GENDER ----
    males_num = clean_numeric(no._males),
    females_num = clean_numeric(no._females),
    
    # ---- CLINICAL: AGE ----
    mean_age_num = clean_numeric(mean_age),
    median_age_num = clean_numeric(median_age),
    age_sd_num = clean_numeric(age_standard_deviation),
    
    # ---- CLINICAL: EFFECT MEASURES ----
    hazard_ratio_num = clean_numeric(hazard_ratio),
    hazard_ratio_ci_lower = clean_numeric(hazard_ratio_ci_lower),
    hazard_ratio_ci_upper = clean_numeric(hazard_ratio_ci_upper),
    
    odds_ratio_num = clean_numeric(odds_ratio),
    odds_ratio_ci_lower = clean_numeric(odds_ratio_95._ci_lower),
    odds_ratio_ci_upper = clean_numeric(odds_ratio_95._ci_upper),
    
    relative_risk_num = clean_numeric(relative_risk),
    relative_risk_ci_lower = clean_numeric(relative_risk_95._ci_lower),
    relative_risk_ci_upper = clean_numeric(relative_risk_95._ci_upper),
    
    risk_difference_num = clean_numeric(risk_difference),
    risk_difference_ci_lower = clean_numeric(risk_difference_95._ci_lower),
    risk_difference_ci_upper = clean_numeric(risk_difference_95._ci_upper),
    
    # ---- CLINICAL: COMPLICATIONS ----
    complication_rate = clean_numeric(total_adverse_event),
    
    # ---- CLINICAL: UTILITY ----
    utility_weight_num = clean_numeric(utility_weight),
    utility_weight_ci_lower = clean_numeric(utility_weight_95._ci.ui_lower),
    utility_weight_ci_upper = clean_numeric(utility_weight_95._ci.ui_upper),
    
    disability_weight_num = clean_numeric(disability_weight),
    disability_weight_ci_lower = clean_numeric(disability_weight_95._ci.ui_lower),
    disability_weight_ci_upper = clean_numeric(disability_weight_95._ci.ui_upper),
    
    # ---- COST: INTERVENTION ----
    cost_value = clean_numeric(cost_of_intervention),
    cost_lower = clean_numeric(cost_of_intervention_lower),
    cost_upper = clean_numeric(cost_of_intervention_upper),
    cost_sd = clean_numeric(cost_of_intervention_sd),
    
    # ---- COST: COMPARATOR ----
    comp_cost_value = clean_numeric(cost_of_comparator),
    comp_cost_lower = clean_numeric(cost_of_comparator_lower),
    comp_cost_upper = clean_numeric(cost_of_comparator_upper),
    comp_cost_sd = clean_numeric(cost_of_comparator_sd),
    
    # ---- COST: EFFECTS ----
    effect_intervention = clean_numeric(effect_of_intervention),
    effect_intervention_lower = clean_numeric(effect_of_intervention_lower),
    effect_intervention_upper = clean_numeric(effect_of_intervention_upper),
    effect_intervention_sd = clean_numeric(effect_of_intervention_sd),
    
    effect_comparator = clean_numeric(effect_of_comparator),
    effect_comparator_lower = clean_numeric(effect_of_comparator_lower),
    effect_comparator_upper = clean_numeric(effect_of_comparator_upper),
    effect_comparator_sd = clean_numeric(effect_of_comparator_sd),
    
    # ---- BOD: MORTALITY ----
    mortality_rate_num = clean_numeric(mortality_rate),
    mortality_rate_ci_lower = clean_numeric(mortality_rate_95._ci_lower),
    mortality_rate_ci_upper = clean_numeric(mortality_rate_95._ci_upper),
    
    # ---- BOD: MORBIDITY ----
    morbidity_rate_num = clean_numeric(morbidity_rate),
    morbidity_rate_ci_lower = clean_numeric(morbidity_rate_95._ci_lower),
    morbidity_rate_ci_upper = clean_numeric(morbidity_rate_95._ci_upper),
    
    # ---- BOD: COMORBIDITY ----
    comorbidity_rate = clean_numeric(comorbidity_num),
    
    # ---- BOD: PREVALENCE ----
    prevalence_num = clean_numeric(prevalence),
    prevalence_ci_lower = clean_numeric(prevalence_95._ci_lower),
    prevalence_ci_upper = clean_numeric(prevalence_95._ci_upper),
    
    # ---- BOD: INCIDENCE ----
    incidence_num = clean_numeric(crude_incidence_rate),
    incidence_ci_lower = clean_numeric(crude_incidence_rate_95._ci_lower),
    incidence_ci_upper = clean_numeric(crude_incidence_rate_95._ci_upper),
    
    incidence_std_num = clean_numeric(age.standardized_incidence_rate),
    incidence_std_ci_lower = clean_numeric(age.standardized_incidence_rate_95._ci_lower),
    incidence_std_ci_upper = clean_numeric(age.standardized_incidence_rate_95._ci_upper),
    
    # ---- BOD: YLL/YLD ----
    yll_num = clean_numeric(yll),
    yld_num = clean_numeric(yld),
    
    # ---- BOD: DALYs ----
    dalys_num = clean_numeric(dalys),
    dalys_rate_num = clean_numeric(dalys_rate),
    dalys_ci_lower = clean_numeric(daly_95._ci.ui_lower),
    dalys_ci_upper = clean_numeric(daly_95._ci.ui_upper),
    
    # ---- BOD: QALYs ----
    qalys_num = clean_numeric(qalys),
    qalys_ci_lower = clean_numeric(qaly_95._ci.ui_lower),
    qalys_ci_upper = clean_numeric(qaly_95._ci.ui_upper)
  )

# ---- Calculate Gender Percentages ----
data_clean <- data_clean %>%
  rowwise() %>%
  mutate(
    males_percent = ifelse(!is.na(males_num) & !is.na(sample_size_num) & sample_size_num > 0,
                           round(males_num / sample_size_num * 100, 1), NA),
    females_percent = ifelse(!is.na(females_num) & !is.na(sample_size_num) & sample_size_num > 0,
                             round(females_num / sample_size_num * 100, 1), NA),
    males_percent = ifelse(is.na(males_percent) & !is.na(females_percent), 
                           100 - females_percent, males_percent),
    females_percent = ifelse(is.na(females_percent) & !is.na(males_percent), 
                             100 - males_percent, females_percent)
  ) %>%
  ungroup()

cat("\n=== DATA CLEANING COMPLETE ===\n")
cat(paste("Total rows:", nrow(data_clean), "\n"))
cat(paste("Total columns:", ncol(data_clean), "\n"))

# ==============================================================================
# SECTION 6: ORGANIZE DATA INTO FOUR CATEGORIES
# ==============================================================================

cat("\n=== ORGANIZING DATA INTO FOUR CATEGORIES ===\n")

# Create four data frames for each category
clinical_data <- data_clean %>% select(any_of(clinical_columns))
cost_data <- data_clean %>% select(any_of(cost_columns))
ghe_data <- data_clean %>% select(any_of(ghe_columns))
bod_data <- data_clean %>% select(any_of(bod_columns))

# Add cleaned numeric columns to respective categories
clinical_data <- clinical_data %>%
  mutate(
    survival_rate_num = data_clean$survival_rate_num,
    survival_rate_ci_lower = data_clean$survival_rate_ci_lower,
    survival_rate_ci_upper = data_clean$survival_rate_ci_upper,
    sample_size_num = data_clean$sample_size_num,
    males_num = data_clean$males_num,
    females_num = data_clean$females_num,
    males_percent = data_clean$males_percent,
    females_percent = data_clean$females_percent,
    mean_age_num = data_clean$mean_age_num,
    median_age_num = data_clean$median_age_num,
    age_sd_num = data_clean$age_sd_num,
    hazard_ratio_num = data_clean$hazard_ratio_num,
    hazard_ratio_ci_lower = data_clean$hazard_ratio_ci_lower,
    hazard_ratio_ci_upper = data_clean$hazard_ratio_ci_upper,
    odds_ratio_num = data_clean$odds_ratio_num,
    odds_ratio_ci_lower = data_clean$odds_ratio_ci_lower,
    odds_ratio_ci_upper = data_clean$odds_ratio_ci_upper,
    complication_rate = data_clean$complication_rate,
    utility_weight_num = data_clean$utility_weight_num,
    disability_weight_num = data_clean$disability_weight_num
  )

cost_data <- cost_data %>%
  mutate(
    cost_value = data_clean$cost_value,
    cost_lower = data_clean$cost_lower,
    cost_upper = data_clean$cost_upper,
    cost_sd = data_clean$cost_sd,
    comp_cost_value = data_clean$comp_cost_value,
    comp_cost_lower = data_clean$comp_cost_lower,
    comp_cost_upper = data_clean$comp_cost_upper,
    comp_cost_sd = data_clean$comp_cost_sd,
    effect_intervention = data_clean$effect_intervention,
    effect_intervention_lower = data_clean$effect_intervention_lower,
    effect_intervention_upper = data_clean$effect_intervention_upper,
    effect_intervention_sd = data_clean$effect_intervention_sd,
    effect_comparator = data_clean$effect_comparator,
    effect_comparator_lower = data_clean$effect_comparator_lower,
    effect_comparator_upper = data_clean$effect_comparator_upper,
    effect_comparator_sd = data_clean$effect_comparator_sd
  )

bod_data <- bod_data %>%
  mutate(
    mortality_rate_num = data_clean$mortality_rate_num,
    mortality_rate_ci_lower = data_clean$mortality_rate_ci_lower,
    mortality_rate_ci_upper = data_clean$mortality_rate_ci_upper,
    morbidity_rate_num = data_clean$morbidity_rate_num,
    morbidity_rate_ci_lower = data_clean$morbidity_rate_ci_lower,
    morbidity_rate_ci_upper = data_clean$morbidity_rate_ci_upper,
    comorbidity_rate = data_clean$comorbidity_rate,
    prevalence_num = data_clean$prevalence_num,
    prevalence_ci_lower = data_clean$prevalence_ci_lower,
    prevalence_ci_upper = data_clean$prevalence_ci_upper,
    incidence_num = data_clean$incidence_num,
    incidence_ci_lower = data_clean$incidence_ci_lower,
    incidence_ci_upper = data_clean$incidence_ci_upper,
    incidence_std_num = data_clean$incidence_std_num,
    incidence_std_ci_lower = data_clean$incidence_std_ci_lower,
    incidence_std_ci_upper = data_clean$incidence_std_ci_upper,
    yll_num = data_clean$yll_num,
    yld_num = data_clean$yld_num,
    dalys_num = data_clean$dalys_num,
    dalys_rate_num = data_clean$dalys_rate_num,
    dalys_ci_lower = data_clean$dalys_ci_lower,
    dalys_ci_upper = data_clean$dalys_ci_upper,
    qalys_num = data_clean$qalys_num,
    qalys_ci_lower = data_clean$qalys_ci_lower,
    qalys_ci_upper = data_clean$qalys_ci_upper
  )

cat("\nData organization complete!\n")
cat(paste("Clinical data:", ncol(clinical_data), "columns\n"))
cat(paste("Cost data:", ncol(cost_data), "columns\n"))
cat(paste("GHE data:", ncol(ghe_data), "columns\n"))
cat(paste("BoD data:", ncol(bod_data), "columns\n"))

# ==============================================================================
# SECTION 7: AFRICAN STUDIES FILTERING
# ==============================================================================

cat("\n=== FILTERING AFRICAN STUDIES ===\n")

# Filter all four categories for African studies
clinical_africa <- clinical_data %>% filter(is_african(country.region))
cost_africa <- cost_data %>% filter(is_african(country.region))
ghe_africa <- ghe_data %>% filter(is_african(country.region))
bod_africa <- bod_data %>% filter(is_african(country.region))

cat(paste("Clinical (Africa):", nrow(clinical_africa), "rows\n"))
cat(paste("Cost (Africa):", nrow(cost_africa), "rows\n"))
cat(paste("GHE (Africa):", nrow(ghe_africa), "rows\n"))
cat(paste("BoD (Africa):", nrow(bod_africa), "rows\n"))

# ==============================================================================
# SECTION 8: SUMMARY STATISTICS BY CATEGORY
# ==============================================================================

cat("\n=== SUMMARY STATISTICS ===\n")

# Clinical summary
cat("\n--- CLINICAL SUMMARY ---\n")
clinical_summary <- clinical_africa %>%
  summarise(
    total_studies = n_distinct(doi),
    total_patients = sum(sample_size_num, na.rm = TRUE),
    mean_survival_1yr = mean(survival_rate_num[grepl("1-year", stratum)], na.rm = TRUE),
    mean_age = mean(mean_age_num, na.rm = TRUE),
    mean_male_percent = mean(males_percent, na.rm = TRUE)
  )
print(clinical_summary)

# Cost summary
cat("\n--- COST SUMMARY ---\n")
cost_summary <- cost_africa %>%
  filter(!is.na(cost_value)) %>%
  summarise(
    total_cost_entries = n(),
    mean_cost = mean(cost_value, na.rm = TRUE),
    median_cost = median(cost_value, na.rm = TRUE),
    min_cost = min(cost_value, na.rm = TRUE),
    max_cost = max(cost_value, na.rm = TRUE)
  )
print(cost_summary)

# BoD summary
cat("\n--- BURDEN OF DISEASE SUMMARY ---\n")
bod_summary <- bod_africa %>%
  summarise(
    mortality_entries = sum(!is.na(mortality_rate_num)),
    morbidity_entries = sum(!is.na(morbidity_rate_num)),
    prevalence_entries = sum(!is.na(prevalence_num)),
    incidence_entries = sum(!is.na(incidence_num)),
    daly_entries = sum(!is.na(dalys_num))
  )
print(bod_summary)

# ==============================================================================
# SECTION 9: EXPORT ORGANIZED DATA
# ==============================================================================

cat("\n=== EXPORTING ORGANIZED DATA ===\n")

# Create output directory
output_dir <- "output"
if(!dir.exists(output_dir)) {
  dir.create(output_dir)
}

# Export all four categories
write.csv(clinical_africa, file.path(output_dir, "clinical_data_africa.csv"), row.names = FALSE)
write.csv(cost_africa, file.path(output_dir, "cost_data_africa.csv"), row.names = FALSE)
write.csv(ghe_africa, file.path(output_dir, "ghe_data_africa.csv"), row.names = FALSE)
write.csv(bod_africa, file.path(output_dir, "bod_data_africa.csv"), row.names = FALSE)

# Export full cleaned data
write.csv(data_clean, file.path(output_dir, "data_clean_full.csv"), row.names = FALSE)

cat("All data exported to:", output_dir, "\n")

# ==============================================================================
# SECTION 10: SUMMARY REPORT
# ==============================================================================

cat("\n")
cat("================================================================================\n")
cat("KIDNEY TRANSPLANTATION SYSTEMATIC REVIEW - DATA ORGANIZATION SUMMARY\n")
cat("================================================================================\n")
cat("\n")

cat("DATA OVERVIEW:\n")
cat("--------------\n")
cat(paste("  Total studies in dataset:", n_distinct(data$doi), "\n"))
cat(paste("  Total rows in dataset:", nrow(data), "\n"))
cat(paste("  Total columns in dataset:", ncol(data), "\n"))
cat("\n")

cat("COLUMN ORGANIZATION:\n")
cat("-------------------\n")
cat(paste("  Clinical columns:", ncol(clinical_data), "\n"))
cat(paste("  Cost columns:", ncol(cost_data), "\n"))
cat(paste("  GHE columns:", ncol(ghe_data), "\n"))
cat(paste("  BoD columns:", ncol(bod_data), "\n"))
cat("\n")

cat("AFRICAN STUDIES:\n")
cat("----------------\n")
cat(paste("  Clinical records:", nrow(clinical_africa), "\n"))
cat(paste("  Cost records:", nrow(cost_africa), "\n"))
cat(paste("  GHE records:", nrow(ghe_africa), "\n"))
cat(paste("  BoD records:", nrow(bod_africa), "\n"))
cat("\n")

cat("COUNTRIES REPRESENTED:\n")
cat("---------------------\n")
cat(paste("  ", paste(unique(clinical_africa$country.region), collapse = ", "), "\n"))
cat("\n")

cat("================================================================================\n")
cat("PIPELINE COMPLETED SUCCESSFULLY\n")
cat("================================================================================\n")