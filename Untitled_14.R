
# ==============================================================================
# COMPLETE KIDNEY TRANSPLANTATION DATA ANALYSIS PIPELINE - FULLY FIXED
# With Proper Column Handling for Hierarchical Geographic Prioritization
# ==============================================================================

# ==============================================================================
# SECTION 1: LIBRARY LOADING AND DATA IMPORT
# ==============================================================================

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
library(openxlsx)
library(tibble)
library(forcats)

cat("\n")
cat("================================================================================\n")
cat("           KIDNEY TRANSPLANTATION DATA ANALYSIS PIPELINE\n")
cat("================================================================================\n")
cat("\n")

# Data import with vroom
cat("\n=== DATA LOADING WITH VROOM ===\n")
data <- suppressMessages(
  suppressWarnings(
    vroom(
      "../Burden-of-disease-estimation/Literature data extracted/extraction_project_30_new_template - extraction_project_30_new_template.csv",
      delim = ",",
      col_types = cols(.default = col_character())
    )
  )
)

# Convert to data.frame
data <- as.data.frame(data)

# Add intervention identifiers
data <- data |>
  mutate(
    intervention_id = "INTERV-NRFH-2026-04-0009",
    intervention_name = "Transplant services"
  )

cat(paste("Rows:", dim(data)[1], "\n"))
cat(paste("Columns:", dim(data)[2], "\n"))

# ==============================================================================
# SECTION 2: DATA CLEANING FUNCTIONS
# ==============================================================================

replace_na_strings <- function(x) {
  if(is.null(x)) return(NA)
  x <- as.character(x)
  na_patterns <- c("not_available", "not applicable", "not_applicable", 
                   "NA", "N/A", "n/a", "", " ", "NULL", "null",
                   "not_avaliable", "Not available")
  for(pattern in na_patterns) {
    x[trimws(x) == pattern] <- NA
  }
  return(x)
}

clean_numeric <- function(x) {
  if(is.null(x)) return(NA)
  x <- replace_na_strings(x)
  x <- as.character(x)
  x <- gsub("[^0-9.-]", "", x)
  return(as.numeric(x))
}

# ==============================================================================
# SECTION 3: APPLY NA HANDLING
# ==============================================================================

cat("\n=== APPLYING NA HANDLING ===\n")
for(col_name in names(data)) {
  data[[col_name]] <- replace_na_strings(data[[col_name]])
}
cat("NA handling applied to all columns\n")

# ==============================================================================
# SECTION 4: FIX COLUMN NAMES
# ==============================================================================

cat("\n=== FIXING COLUMN NAMES ===\n")
colnames(data) <- gsub("\\.", "_", colnames(data))
colnames(data) <- gsub(" ", "_", colnames(data))
colnames(data) <- gsub("\\(", "", colnames(data))
colnames(data) <- gsub("\\)", "", colnames(data))
colnames(data) <- gsub("__", "_", colnames(data))

# ==============================================================================
# SECTION 5: CREATE STUDY SUMMARY
# ==============================================================================

cat("\n=== CREATING STUDY SUMMARY ===\n")

# Create main analysis dataframe
analysis_data <- data.frame(
  study_id = data$document,
  first_author = data$first_author,
  publication_year = clean_numeric(data$publication_year),
  country = data$`country/region`,
  region = data$region,
  study_design = data$study_design,
  disease = data$disease,
  sample_size = clean_numeric(data$sample_size),
  mean_age = clean_numeric(data$mean_age),
  male_percentage = NA,
  survival_rate_1yr = NA,
  survival_rate_3yr = NA,
  survival_rate_5yr = NA,
  graft_survival_1yr = NA,
  graft_survival_3yr = NA,
  graft_survival_5yr = NA,
  cost_intervention = clean_numeric(data$cost_of_intervention),
  cost_comparator = clean_numeric(data$cost_of_comparator),
  currency = data$currency,
  currency_year = clean_numeric(data$currency_year),
  stringsAsFactors = FALSE
)

# Calculate male percentage
analysis_data$male_percentage <- (clean_numeric(data$no_males) / clean_numeric(data$sample_size)) * 100

# Extract survival rates from stratum dimension
for(i in 1:nrow(data)) {
  stratum <- tolower(data$stratum[i])
  survival_val <- clean_numeric(data$survival_rate[i])
  
  if(!is.na(survival_val)) {
    if(grepl("1-year|1 year|1yr", stratum) || grepl("1-year", data$stratum_dimension[i])) {
      analysis_data$survival_rate_1yr[i] <- survival_val
    } else if(grepl("3-year|3 year|3yr", stratum) || grepl("3-year", data$stratum_dimension[i])) {
      analysis_data$survival_rate_3yr[i] <- survival_val
    } else if(grepl("5-year|5 year|5yr", stratum) || grepl("5-year", data$stratum_dimension[i])) {
      analysis_data$survival_rate_5yr[i] <- survival_val
    }
  }
  
  # Graft survival
  if(grepl("graft", tolower(data$type_of_survival_outcome[i])) && !is.na(survival_val)) {
    if(grepl("1-year|1 year|1yr", stratum) || grepl("1-year", data$stratum_dimension[i])) {
      analysis_data$graft_survival_1yr[i] <- survival_val
    } else if(grepl("3-year|3 year|3yr", stratum) || grepl("3-year", data$stratum_dimension[i])) {
      analysis_data$graft_survival_3yr[i] <- survival_val
    } else if(grepl("5-year|5 year|5yr", stratum) || grepl("5-year", data$stratum_dimension[i])) {
      analysis_data$graft_survival_5yr[i] <- survival_val
    }
  }
}

# Create aggregated summary by study
study_summary <- analysis_data %>%
  group_by(study_id, first_author, publication_year, country, region) %>%
  summarise(
    sample_size = max(sample_size, na.rm = TRUE),
    mean_age = max(mean_age, na.rm = TRUE),
    male_percentage = max(male_percentage, na.rm = TRUE),
    survival_1yr = max(survival_rate_1yr, na.rm = TRUE),
    survival_3yr = max(survival_rate_3yr, na.rm = TRUE),
    survival_5yr = max(survival_rate_5yr, na.rm = TRUE),
    graft_survival_1yr = max(graft_survival_1yr, na.rm = TRUE),
    graft_survival_3yr = max(graft_survival_3yr, na.rm = TRUE),
    graft_survival_5yr = max(graft_survival_5yr, na.rm = TRUE),
    cost_intervention = max(cost_intervention, na.rm = TRUE),
    cost_comparator = max(cost_comparator, na.rm = TRUE),
    currency = first(currency),
    currency_year = max(currency_year, na.rm = TRUE),
    .groups = 'drop'
  )

# Fix infinite values
study_summary <- study_summary %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.), NA, .)))

# ==============================================================================
# SECTION 6: ADD GEOGRAPHIC CLASSIFICATION - FIXED
# ==============================================================================

cat("\n=== ADDING GEOGRAPHIC CLASSIFICATION ===\n")

# Create classification data frame
country_classification <- data.frame(
  country = c(
    "Nigeria", "Tanzania", "India", "South Africa", "Cameroon", 
    "Morocco", "Pakistan", "China", "Iran", "Bolivia", 
    "Sweden", "United States", "United States of America", "USA"
  ),
  region = c(
    "West Africa", "East Africa", "South Asia", "Southern Africa", "Central Africa",
    "North Africa", "South Asia", "East Asia", "Middle East", "South America",
    "Europe", "North America", "North America", "North America"
  ),
  subregion = c(
    "Sub-Saharan Africa", "Sub-Saharan Africa", "LMIC", "Sub-Saharan Africa", "Sub-Saharan Africa",
    "Africa", "LMIC", "LMIC", "LMIC", "LMIC",
    "High Income", "High Income", "High Income", "High Income"
  ),
  continent = c(
    "Africa", "Africa", "Asia", "Africa", "Africa",
    "Africa", "Asia", "Asia", "Asia", "South America",
    "Europe", "North America", "North America", "North America"
  ),
  income_group = c(
    "LMIC", "LMIC", "LMIC", "UMIC", "LMIC",
    "LMIC", "LMIC", "UMIC", "UMIC", "LMIC",
    "HIC", "HIC", "HIC", "HIC"
  ),
  stringsAsFactors = FALSE
)

# Add classification to study_summary
study_summary <- study_summary %>%
  left_join(country_classification, by = "country")

# Display available countries
cat("\nCountries in dataset:\n")
print(unique(study_summary$country))

cat("\nRegions after classification:\n")
print(unique(study_summary$region))

# ==============================================================================
# SECTION 7: FIXED HIERARCHICAL META-ANALYSIS FUNCTION
# ==============================================================================

cat("\n=== RUNNING HIERARCHICAL META-ANALYSIS ===\n")

hierarchical_pooling_fixed <- function(data, outcome_col, outcome_name, 
                                       sample_size_col = "sample_size") {
  
  cat(sprintf("\nAnalyzing: %s\n", outcome_name))
  
  # Clean the data - ensure numeric and within valid range
  valid_data <- data %>%
    filter(!is.na(!!sym(outcome_col)) & 
             !!sym(outcome_col) > 0 & 
             !!sym(outcome_col) <= 100) %>%
    mutate(
      n = ifelse(!is.na(!!sym(sample_size_col)) & !!sym(sample_size_col) > 0, 
                 !!sym(sample_size_col), 100),
      event = round((!!sym(outcome_col) / 100) * n),
      event = ifelse(event > n, n, event),
      event = ifelse(event < 0, 0, event)
    )
  
  if(nrow(valid_data) < 2) {
    cat(sprintf("  Insufficient data for %s (n=%d studies)\n", outcome_name, nrow(valid_data)))
    return(NULL)
  }
  
  cat(sprintf("  Total studies available: %d\n", nrow(valid_data)))
  cat(sprintf("  Countries: %s\n", paste(unique(valid_data$country), collapse = ", ")))
  
  results <- list()
  
  # Check what columns exist
  has_country <- "country" %in% names(valid_data)
  has_region <- "region" %in% names(valid_data)
  has_subregion <- "subregion" %in% names(valid_data)
  has_continent <- "continent" %in% names(valid_data)
  has_income <- "income_group" %in% names(valid_data)
  
  cat(sprintf("  Available columns: country=%s, region=%s, subregion=%s, continent=%s, income=%s\n",
              has_country, has_region, has_subregion, has_continent, has_income))
  
  # 1. Kenya-specific
  if(has_country) {
    kenya_data <- valid_data %>% filter(country == "Kenya")
    if(nrow(kenya_data) >= 2) {
      cat(sprintf("  Kenya: %d studies\n", nrow(kenya_data)))
      tryCatch({
        meta_obj <- metaprop(
          event = event,
          n = n,
          data = kenya_data,
          studlab = first_author,
          method = "GLMM",
          sm = "PLOGIT",
          fixed = TRUE,
          random = TRUE
        )
        results$kenya <- list(
          level = "Kenya",
          n_studies = meta_obj$k,
          pooled_estimate = plogis(meta_obj$TE.random) * 100,
          ci_lower = plogis(meta_obj$lower.random) * 100,
          ci_upper = plogis(meta_obj$upper.random) * 100,
          i2 = meta_obj$I2,
          p_value = meta_obj$pval.random,
          studies = paste(kenya_data$first_author, collapse = ", "),
          method = "Random Effects",
          note = "Direct Kenya-specific evidence"
        )
      }, error = function(e) {
        cat(sprintf("    Error in Kenya meta-analysis: %s\n", e$message))
        NULL
      })
    }
  }
  
  # 2. East Africa
  if((is.null(results$kenya) || results$kenya$n_studies < 2) && has_region) {
    east_africa_data <- valid_data %>% filter(region == "East Africa")
    if(nrow(east_africa_data) >= 2) {
      cat(sprintf("  East Africa: %d studies\n", nrow(east_africa_data)))
      tryCatch({
        meta_obj <- metaprop(
          event = event,
          n = n,
          data = east_africa_data,
          studlab = first_author,
          method = "GLMM",
          sm = "PLOGIT",
          fixed = TRUE,
          random = TRUE
        )
        results$east_africa <- list(
          level = "East Africa",
          n_studies = meta_obj$k,
          pooled_estimate = plogis(meta_obj$TE.random) * 100,
          ci_lower = plogis(meta_obj$lower.random) * 100,
          ci_upper = plogis(meta_obj$upper.random) * 100,
          i2 = meta_obj$I2,
          p_value = meta_obj$pval.random,
          studies = paste(east_africa_data$first_author, collapse = ", "),
          method = "Random Effects",
          note = "East Africa regional evidence"
        )
      }, error = function(e) {
        cat(sprintf("    Error in East Africa meta-analysis: %s\n", e$message))
        NULL
      })
    }
  }
  
  # 3. Sub-Saharan Africa
  if(is.null(results$kenya) && is.null(results$east_africa) && has_subregion) {
    ssa_data <- valid_data %>% filter(subregion == "Sub-Saharan Africa")
    if(nrow(ssa_data) >= 2) {
      cat(sprintf("  Sub-Saharan Africa: %d studies\n", nrow(ssa_data)))
      tryCatch({
        meta_obj <- metaprop(
          event = event,
          n = n,
          data = ssa_data,
          studlab = first_author,
          method = "GLMM",
          sm = "PLOGIT",
          fixed = TRUE,
          random = TRUE
        )
        results$ssa <- list(
          level = "Sub-Saharan Africa",
          n_studies = meta_obj$k,
          pooled_estimate = plogis(meta_obj$TE.random) * 100,
          ci_lower = plogis(meta_obj$lower.random) * 100,
          ci_upper = plogis(meta_obj$upper.random) * 100,
          i2 = meta_obj$I2,
          p_value = meta_obj$pval.random,
          studies = paste(ssa_data$first_author, collapse = ", "),
          method = "Random Effects",
          note = "Sub-Saharan Africa evidence"
        )
      }, error = function(e) {
        cat(sprintf("    Error in SSA meta-analysis: %s\n", e$message))
        NULL
      })
    }
  }
  
  # 4. Africa
  if(is.null(results$kenya) && is.null(results$east_africa) && 
     is.null(results$ssa) && has_continent) {
    africa_data <- valid_data %>% filter(continent == "Africa")
    if(nrow(africa_data) >= 2) {
      cat(sprintf("  Africa: %d studies\n", nrow(africa_data)))
      tryCatch({
        meta_obj <- metaprop(
          event = event,
          n = n,
          data = africa_data,
          studlab = first_author,
          method = "GLMM",
          sm = "PLOGIT",
          fixed = TRUE,
          random = TRUE
        )
        results$africa <- list(
          level = "Africa",
          n_studies = meta_obj$k,
          pooled_estimate = plogis(meta_obj$TE.random) * 100,
          ci_lower = plogis(meta_obj$lower.random) * 100,
          ci_upper = plogis(meta_obj$upper.random) * 100,
          i2 = meta_obj$I2,
          p_value = meta_obj$pval.random,
          studies = paste(africa_data$first_author, collapse = ", "),
          method = "Random Effects",
          note = "Continental Africa evidence"
        )
      }, error = function(e) {
        cat(sprintf("    Error in Africa meta-analysis: %s\n", e$message))
        NULL
      })
    }
  }
  
  # 5. LMICs
  if(is.null(results$kenya) && is.null(results$east_africa) && 
     is.null(results$ssa) && is.null(results$africa) && has_income) {
    lmic_data <- valid_data %>% filter(income_group %in% c("LMIC", "LIC"))
    if(nrow(lmic_data) >= 2) {
      cat(sprintf("  LMICs: %d studies\n", nrow(lmic_data)))
      tryCatch({
        meta_obj <- metaprop(
          event = event,
          n = n,
          data = lmic_data,
          studlab = first_author,
          method = "GLMM",
          sm = "PLOGIT",
          fixed = TRUE,
          random = TRUE
        )
        results$lmic <- list(
          level = "LMICs",
          n_studies = meta_obj$k,
          pooled_estimate = plogis(meta_obj$TE.random) * 100,
          ci_lower = plogis(meta_obj$lower.random) * 100,
          ci_upper = plogis(meta_obj$upper.random) * 100,
          i2 = meta_obj$I2,
          p_value = meta_obj$pval.random,
          studies = paste(lmic_data$first_author, collapse = ", "),
          method = "Random Effects",
          note = "LMIC evidence"
        )
      }, error = function(e) {
        cat(sprintf("    Error in LMIC meta-analysis: %s\n", e$message))
        NULL
      })
    }
  }
  
  # 6. Overall (fallback) - THIS IS THE KEY FIX
  if(is.null(results$kenya) && is.null(results$east_africa) && 
     is.null(results$ssa) && is.null(results$africa) && 
     is.null(results$lmic)) {
    if(nrow(valid_data) >= 2) {
      cat(sprintf("  Overall: %d studies (fallback)\n", nrow(valid_data)))
      tryCatch({
        meta_obj <- metaprop(
          event = event,
          n = n,
          data = valid_data,
          studlab = first_author,
          method = "GLMM",
          sm = "PLOGIT",
          fixed = TRUE,
          random = TRUE
        )
        results$overall <- list(
          level = "Overall",
          n_studies = meta_obj$k,
          pooled_estimate = plogis(meta_obj$TE.random) * 100,
          ci_lower = plogis(meta_obj$lower.random) * 100,
          ci_upper = plogis(meta_obj$upper.random) * 100,
          i2 = meta_obj$I2,
          p_value = meta_obj$pval.random,
          studies = paste(valid_data$first_author, collapse = ", "),
          method = "Random Effects",
          note = "Overall evidence from all studies"
        )
      }, error = function(e) {
        cat(sprintf("    Error in Overall meta-analysis: %s\n", e$message))
        NULL
      })
    }
  }
  
  return(list(
    pooled_results = results,
    raw_data = valid_data,
    outcome = outcome_name
  ))
}

# ==============================================================================
# SECTION 8: RUN META-ANALYSIS
# ==============================================================================

outcomes <- list(
  "survival_1yr" = "1-Year Patient Survival",
  "survival_3yr" = "3-Year Patient Survival",
  "survival_5yr" = "5-Year Patient Survival",
  "graft_survival_1yr" = "1-Year Graft Survival",
  "graft_survival_3yr" = "3-Year Graft Survival",
  "graft_survival_5yr" = "5-Year Graft Survival"
)

all_meta_results <- list()

for(outcome_name in names(outcomes)) {
  result <- hierarchical_pooling_fixed(
    data = study_summary,
    outcome_col = outcome_name,
    outcome_name = outcomes[[outcome_name]]
  )
  
  if(!is.null(result)) {
    all_meta_results[[outcome_name]] <- result
  }
}

# ==============================================================================
# SECTION 9: CREATE RESULTS TABLES
# ==============================================================================

cat("\n=== CREATING RESULTS TABLES ===\n")

pooled_summary <- data.frame(
  Outcome = character(),
  Priority_Level = character(),
  Pooled_Estimate = numeric(),
  CI_Lower = numeric(),
  CI_Upper = numeric(),
  I2 = numeric(),
  P_Value = numeric(),
  N_Studies = integer(),
  Studies = character(),
  Note = character(),
  stringsAsFactors = FALSE
)

for(outcome_name in names(all_meta_results)) {
  result <- all_meta_results[[outcome_name]]
  
  if(length(result$pooled_results) > 0) {
    priority_levels <- c("kenya", "east_africa", "ssa", "africa", "lmic", "overall")
    
    for(level in priority_levels) {
      if(level %in% names(result$pooled_results)) {
        res <- result$pooled_results[[level]]
        if(!is.null(res)) {
          pooled_summary <- rbind(pooled_summary, data.frame(
            Outcome = result$outcome,
            Priority_Level = res$level,
            Pooled_Estimate = round(res$pooled_estimate, 1),
            CI_Lower = round(res$ci_lower, 1),
            CI_Upper = round(res$ci_upper, 1),
            I2 = round(res$i2, 1),
            P_Value = round(res$p_value, 4),
            N_Studies = res$n_studies,
            Studies = res$studies,
            Note = ifelse(is.null(res$note), "", res$note),
            stringsAsFactors = FALSE
          ))
          break
        }
      }
    }
  }
}

# ==============================================================================
# SECTION 10: EXCEL OUTPUT
# ==============================================================================

cat("\n=== CREATING EXCEL OUTPUT ===\n")

wb_final <- createWorkbook()

header_style <- createStyle(
  fontSize = 12, fontColour = "#FFFFFF", fgFill = "#2C3E50",
  halign = "center", valign = "center", textDecoration = "bold", wrapText = TRUE
)

body_style <- createStyle(
  fontSize = 10, halign = "left", valign = "center", wrapText = TRUE
)

# 1. Pooled Estimates
addWorksheet(wb_final, "1. Pooled Estimates")
writeData(wb_final, "1. Pooled Estimates", pooled_summary, headerStyle = header_style)
addStyle(wb_final, "1. Pooled Estimates", body_style, 
         rows = 2:(nrow(pooled_summary)+1), cols = 1:ncol(pooled_summary), gridExpand = TRUE)
setColWidths(wb_final, "1. Pooled Estimates", cols = 1:ncol(pooled_summary), widths = "auto")

# 2. Study Summary
addWorksheet(wb_final, "2. Study Summary")
writeData(wb_final, "2. Study Summary", study_summary, headerStyle = header_style)
addStyle(wb_final, "2. Study Summary", body_style, 
         rows = 2:(nrow(study_summary)+1), cols = 1:ncol(study_summary), gridExpand = TRUE)
setColWidths(wb_final, "2. Study Summary", cols = 1:ncol(study_summary), widths = "auto")

# 3. All Pooled Results
all_pooled_results <- data.frame()

for(outcome_name in names(all_meta_results)) {
  result <- all_meta_results[[outcome_name]]
  if(length(result$pooled_results) > 0) {
    for(level_name in names(result$pooled_results)) {
      res <- result$pooled_results[[level_name]]
      if(!is.null(res)) {
        all_pooled_results <- rbind(all_pooled_results, data.frame(
          Outcome = result$outcome,
          Level = res$level,
          Pooled_Estimate = round(res$pooled_estimate, 1),
          CI_Lower = round(res$ci_lower, 1),
          CI_Upper = round(res$ci_upper, 1),
          I2 = round(res$i2, 1),
          N_Studies = res$n_studies,
          Note = ifelse(is.null(res$note), "", res$note),
          stringsAsFactors = FALSE
        ))
      }
    }
  }
}

addWorksheet(wb_final, "3. All Pooled Results")
writeData(wb_final, "3. All Pooled Results", all_pooled_results, headerStyle = header_style)
addStyle(wb_final, "3. All Pooled Results", body_style, 
         rows = 2:(nrow(all_pooled_results)+1), cols = 1:ncol(all_pooled_results), gridExpand = TRUE)
setColWidths(wb_final, "3. All Pooled Results", cols = 1:ncol(all_pooled_results), widths = "auto")

# 4. Hierarchy Summary
hierarchy_summary <- data.frame(
  Priority = 1:6,
  Level = c("Kenya", "East Africa", "Sub-Saharan Africa", "Africa", "LMICs", "Overall"),
  Description = c(
    "Direct Kenya-specific evidence (preferred)",
    "Regional evidence from East African countries",
    "Sub-Saharan African evidence",
    "African continent evidence",
    "LMIC evidence (global south)",
    "Overall evidence (fallback)"
  ),
  stringsAsFactors = FALSE
)

hierarchy_summary$Status <- c(
  ifelse(any(study_summary$country == "Kenya" & !is.na(study_summary$survival_1yr)), "Available", "Insufficient"),
  ifelse(any(study_summary$region == "East Africa" & !is.na(study_summary$survival_1yr)), "Available", "Insufficient"),
  ifelse(any(study_summary$subregion == "Sub-Saharan Africa" & !is.na(study_summary$survival_1yr)), "Available", "Insufficient"),
  ifelse(any(study_summary$continent == "Africa" & !is.na(study_summary$survival_1yr)), "Available", "Insufficient"),
  ifelse(any(study_summary$income_group %in% c("LMIC", "LIC") & !is.na(study_summary$survival_1yr)), "Available", "Insufficient"),
  "Available"
)

addWorksheet(wb_final, "4. Hierarchy Summary")
writeData(wb_final, "4. Hierarchy Summary", hierarchy_summary, headerStyle = header_style)
addStyle(wb_final, "4. Hierarchy Summary", body_style, 
         rows = 2:(nrow(hierarchy_summary)+1), cols = 1:ncol(hierarchy_summary), gridExpand = TRUE)
setColWidths(wb_final, "4. Hierarchy Summary", cols = 1:ncol(hierarchy_summary), widths = "auto")

# Save workbook
saveWorkbook(wb_final, "Kidney_Transplant_Hierarchical_Analysis_Complete.xlsx", overwrite = TRUE)
cat("\n✓ Workbook saved: Kidney_Transplant_Hierarchical_Analysis_Complete.xlsx\n")

# ==============================================================================
# SECTION 11: FINAL SUMMARY
# ==============================================================================

cat("\n")
cat("================================================================================\n")
cat("                     FINAL SUMMARY REPORT\n")
cat("================================================================================\n")
cat("\n")

cat("POOLED ESTIMATES (RECOMMENDED FOR KENYA):\n")
cat("--------------------------------------------------------------------------------\n")
if(nrow(pooled_summary) > 0) {
  for(i in 1:nrow(pooled_summary)) {
    cat(sprintf("\n%s:\n", pooled_summary$Outcome[i]))
    cat(sprintf("  Level: %s\n", pooled_summary$Priority_Level[i]))
    cat(sprintf("  Estimate: %.1f%% (95%% CI: %.1f%% - %.1f%%)\n",
                pooled_summary$Pooled_Estimate[i],
                pooled_summary$CI_Lower[i],
                pooled_summary$CI_Upper[i]))
    cat(sprintf("  Studies: %d, I²: %.1f%%\n",
                pooled_summary$N_Studies[i],
                pooled_summary$I2[i]))
    if(pooled_summary$Note[i] != "") {
      cat(sprintf("  Note: %s\n", pooled_summary$Note[i]))
    }
  }
}
cat("\n")

cat("================================================================================\n")
cat("✅ ANALYSIS COMPLETE!\n")
cat("================================================================================\n")

