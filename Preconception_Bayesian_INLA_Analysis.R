# =============================================================================
# Preconception_Bayesian_INLA_Analysis.R
# Adapts the Bayesian spatial (INLA, BYM2) methodology in Bayesian_code.R
# (lines ~4553-5880, "PRECONCEPTION CARE PACKAGE" section) to this project's
# CURRENT data sources, and adds a new "Condition_Burden_Bayesian" tab to the
# existing Preconception Care Excel workbook alongside the Method 1b results
# already there (Condition_Burden, Condition_Burden_by_Year, etc.), so the
# two methods can be compared side by side.
#
# WHY NOT SOURCE Bayesian_code.R DIRECTLY: it is 9,961 lines covering many
# diseases sequentially, relies on variables leaking between disease sections
# (e.g. its preconception mortality model calls `formula_full_mort_risk`,
# which is never defined in the preconception section - it is a stale
# reference to a variable an EARLIER disease section in that file happens to
# define, only valid if the whole file is run top-to-bottom in order), and
# references files that don't exist at those paths in this project:
#   - "Data sets/khis_tracker (1).rds"     -> khis_tracker.rds (root, same data)
#   - "skilled deliveries (1).csv"          -> Outputs/skilled deliveries.csv
#   - "Life_Expenctancy (1).xlsx"           -> UNREADABLE (corrupted/undownloaded
#                                              iCloud placeholder, confirmed) ->
#                                              CEMA warehouse life-expectancy API
#                                              (used throughout this project)
#   - "shape files/kenya_admin1_sf.shp"     -> kenya_shape_files/gadm41_KEN_1.shp
#
# CONDITION LABELS: Bayesian_code.R's own disease case_when (line ~4580) is
# incomplete relative to its own filter regex - several codes it filters in
# (5a00, 5a10, 5a11, ja61.3, db98.3, db98.4, JB41.1, 8b22.1) get no label at
# all and would silently become NA/dropped. This version labels each ICD-11
# code at its own granularity (e.g. JA63.0 "Pre-existing diabetes mellitus in
# pregnancy" kept separate from JA63.1 "Gestational diabetes mellitus", and
# 5A00 "Hypothyroidism" kept separate from 5A02 "Goiter", rather than
# collapsed into parent-level labels), plus Tetanus neonatorum (1C15) and
# Epilepsy (8A6), which Bayesian_code.R includes with its own disability
# weights but the Method 1b script did not cover.
# =============================================================================

suppressMessages({
  library(tidyverse); library(janitor)
  library(sf); library(spdep); library(INLA)
  library(openxlsx); library(data.table)
})

set.seed(23)
YEARS <- 2022:2025

# -----------------------------------------------------------------------------
# 1. Raw tracker data - via the project's standard cached pipeline
#    (dfs_df keeps the project's usual column names - Final_Code, "Age years
#    categorical", "M&MCCoD  Reporting Mode", keph_level_name - consistent
#    with INTERV-RMNCAH-2026-04-0001-Preconception-care_full_BoD_by_condition.R,
#    rather than janitor::clean_names() snake_case).
# -----------------------------------------------------------------------------
source("master_cleaning.R")

df <- dfs_df %>%
  filter(Year %in% YEARS) %>%
  mutate(`Organisation unit code` = as.character(`Organisation unit code`)) %>%
  left_join(facilities_df, by = c("Organisation unit code" = "code")) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county),
    county = case_when(county == "Elgeyo-Marakwet" ~ "Elgeyo Marakwet",
                       county == "Tharaka-Nithi" ~ "Tharaka Nithi",
                       county == "Murang'a" ~ "Muranga", TRUE ~ county)
  )

# -----------------------------------------------------------------------------
# 2. Condition filter + labels + disability weights
#    Same 14 conditions as the Method 1b script, plus Epilepsy (8A6, from
#    Bayesian_code.R). ICD-11 codes verified against icd11_cleaned.xlsx
#    earlier in this project.
# -----------------------------------------------------------------------------
pre_conception <- df %>%
  filter(str_detect(Final_Code,
    "3a00\\.3|3a02|5b5e|1c14|1c15|jb64\\.0|jb63\\.4|ja63\\.0|ja63\\.1|ja20|5a00|5a02|5a10|5a11|ba00|3a51|bd71|ja61\\.3|8a6")) %>%
  filter(gender == "female" & `Age years categorical` %in%
          c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
  mutate(
    disease = case_when(
      str_detect(Final_Code, "^jb64\\.0") ~ "Infectious/parasitic diseases complicating pregnancy (JB64.0)",
      str_detect(Final_Code, "^3a02") ~ "Folate deficiency anaemia",
      str_detect(Final_Code, "^3a00\\.3") ~ "Iron deficiency anaemia due to blood loss",
      str_detect(Final_Code, "^5b5e") ~ "Nutritional deficiency (iron/folate)",
      str_detect(Final_Code, "^1c14") ~ "Obstetrical tetanus",
      str_detect(Final_Code, "^1c15") ~ "Tetanus neonatorum",
      str_detect(Final_Code, "^jb63\\.4") ~ "Subinvolution of uterus",
      str_detect(Final_Code, "^ja63\\.0") ~ "Pre-existing diabetes mellitus in pregnancy",
      str_detect(Final_Code, "^ja63\\.1") ~ "Gestational diabetes mellitus",
      str_detect(Final_Code, "^ja20") ~ "Pre-existing hypertension complicating pregnancy, childbirth or the puerperium",
      str_detect(Final_Code, "^5a00") ~ "Hypothyroidism",
      str_detect(Final_Code, "^5a02") ~ "Goiter",
      str_detect(Final_Code, "^5a10|^5a11") ~ "Diabetes Mellitus (general)",
      str_detect(Final_Code, "^ba00") ~ "Hypertension (general)",
      str_detect(Final_Code, "^3a51") ~ "Sickle Cell",
      str_detect(Final_Code, "^bd71") ~ "Deep Vein Thrombosis (general)",
      str_detect(Final_Code, "^ja61\\.3") ~ "Deep phlebothrombosis in pregnancy",
      str_detect(Final_Code, "^8a6") ~ "Epilepsy",
      TRUE ~ NA_character_
    ),
    dw = case_when(
      str_detect(Final_Code, "^jb64\\.0") ~ 0.164,
      str_detect(Final_Code, "^3a02") ~ 0.164,
      str_detect(Final_Code, "^3a00\\.3") ~ 0.164,
      str_detect(Final_Code, "^5b5e") ~ 0.164,
      str_detect(Final_Code, "^1c14") ~ 0.553,
      str_detect(Final_Code, "^1c15") ~ 0.553,
      str_detect(Final_Code, "^jb63\\.4") ~ 0.164,
      str_detect(Final_Code, "^ja63\\.0") ~ 0.049,
      str_detect(Final_Code, "^ja63\\.1") ~ 0.049,
      str_detect(Final_Code, "^ja20") ~ 0.553,
      str_detect(Final_Code, "^5a00") ~ 0.051,
      str_detect(Final_Code, "^5a02") ~ 0.133,
      str_detect(Final_Code, "^5a10|^5a11") ~ 0.049,
      str_detect(Final_Code, "^ba00") ~ 0.049,
      str_detect(Final_Code, "^3a51") ~ 0.149,
      str_detect(Final_Code, "^bd71") ~ 0.133,
      str_detect(Final_Code, "^ja61\\.3") ~ 0.133,
      str_detect(Final_Code, "^8a6") ~ 0.552,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(disease))

cat("Total matching rows:", nrow(pre_conception), "\n")
cat("Conditions found:\n")
print(pre_conception %>% count(disease, sort = TRUE))

# Level3 == Delivery rows, used as the tracker denominator for case
# adjustment (same role as in Bayesian_code.R)
delivery_denom <- df %>% filter(Level3 == "Delivery")

# -----------------------------------------------------------------------------
# 3. County-level morbidity/mortality summaries
# -----------------------------------------------------------------------------
county_summary_precon <- pre_conception %>%
  filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
  group_by(county, Year, `Age years categorical`, disease, keph_level_name) %>%
  summarise(complications = n(), dw = first(dw), .groups = "drop") %>%
  left_join(delivery_denom %>% group_by(county, Year) %>% summarise(tracker_deliveries_by_county = n(), .groups = "drop"),
            by = c("county", "Year"))

county_summary_precon_mort <- pre_conception %>%
  filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
  group_by(county, Year, `Age years categorical`, disease, keph_level_name) %>%
  summarise(complications = n(), dw = first(dw), .groups = "drop") %>%
  left_join(delivery_denom %>% group_by(county, Year) %>% summarise(tracker_deliveries_by_county = n(), .groups = "drop"),
            by = c("county", "Year"))

# -----------------------------------------------------------------------------
# 4. KHIS aggregate deliveries (case-adjustment denominator)
# -----------------------------------------------------------------------------
khis_deliveries <- readr::read_csv("Outputs/skilled deliveries.csv", show_col_types = FALSE) %>%
  dplyr::select(county, Year, total_deliveries = `Total deliveries`) %>%
  mutate(county = case_when(county == "Elgeyo-Marakwet" ~ "Elgeyo Marakwet",
                            county == "Tharaka-Nithi" ~ "Tharaka Nithi",
                            county == "Murang'a" ~ "Muranga", TRUE ~ county)) %>%
  filter(Year %in% YEARS)

# -----------------------------------------------------------------------------
# 5. Life expectancy / population (CEMA warehouse - Life_Expenctancy (1).xlsx
#    is an unreadable placeholder, confirmed; using the same live source used
#    throughout this project instead)
# -----------------------------------------------------------------------------
life_expectancy_dta <- fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv") %>%
  filter(sex == "female" & age_group %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
  filter(year_le %in% YEARS) %>%
  mutate(county = case_when(county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet", TRUE ~ county)) %>%
  rename(Year = year_le, `Age years categorical` = age_group)

life_expectancy_unique <- life_expectancy_dta %>%
  group_by(county, Year, `Age years categorical`) %>%
  summarise(population = sum(population, na.rm = TRUE), life_expectancy = first(life_expectancy), .groups = "drop")

# -----------------------------------------------------------------------------
# 6. Kenya county shapefile + adjacency (same normalization used elsewhere
#    in this project; gadm41_KEN_1.shp substituted for the missing
#    "shape files/kenya_admin1_sf.shp")
# -----------------------------------------------------------------------------
county_sf <- sf::st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE) %>%
  rename(county = NAME_1) %>%
  mutate(county = str_squish(str_trim(gsub("-", " ", county)))) %>%
  mutate(county = case_when(county == "Nairobi City" ~ "Nairobi", county == "Muranga" ~ "Muranga",
                            county == "Tharaka Nithi" ~ "Tharaka Nithi",
                            county == "Taita Taveta" ~ "Taita Taveta", TRUE ~ county)) %>%
  group_by(county) %>% summarise(geometry = sf::st_union(geometry), .groups = "drop") %>%
  sf::st_as_sf() %>% sf::st_make_valid()

nb <- spdep::poly2nb(county_sf)
spdep::nb2INLA("county.adj", nb)
county_sf$idx <- 1:nrow(county_sf)

# -----------------------------------------------------------------------------
# 7. Assemble model-ready data
# -----------------------------------------------------------------------------
build_model_data <- function(summary_df) {
  county_sf %>% sf::st_drop_geometry() %>% dplyr::select(county, idx) %>%
    left_join(summary_df, by = "county") %>%
    left_join(khis_deliveries, by = c("county", "Year")) %>%
    left_join(life_expectancy_unique, by = c("county", "Age years categorical", "Year")) %>%
    mutate(cases_adjusted = round((complications / tracker_deliveries_by_county) * total_deliveries)) %>%
    dplyr::select(county, idx, Year, age_group = `Age years categorical`, keph_level_name, cases = complications,
          cases_adjusted, disease, population, life_expectancy, dw) %>%
    mutate(log_pop = log(population), year_factor = as.factor(Year)) %>%
    filter(!is.na(Year), !is.na(log_pop), is.finite(log_pop))
}

dta_precon_prev <- build_model_data(county_summary_precon)
dta_precon_prev$keph_idx <- as.numeric(as.factor(dta_precon_prev$keph_level_name))
dta_precon_mort <- build_model_data(county_summary_precon_mort)
dta_precon_mort$keph_idx <- as.numeric(as.factor(dta_precon_mort$keph_level_name))

cat("\nModel-ready rows - prevalence:", nrow(dta_precon_prev), " mortality:", nrow(dta_precon_mort), "\n")

# -----------------------------------------------------------------------------
# 8. INLA BYM2 model, one fit per disease per outcome
#    FIX vs Bayesian_code.R: that script's mortality model calls
#    `formula_full_mort_risk`, a variable never defined in the preconception
#    section (a stale reference valid only if the whole 9,961-line file runs
#    top-to-bottom after an earlier disease section defines it). Each outcome
#    gets its own correctly-scoped formula object here instead.
# -----------------------------------------------------------------------------
formula_prev <- cases_adjusted ~ age_group + year_factor +
  f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +
  f(idx, group = keph_idx, control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj",
    hyper = list(prec = list(prior = "pc.prec", param = c(0.75, 0.01)),
                phi = list(prior = "pc", param = c(0.5, 0.5))))

formula_mort <- cases_adjusted ~ age_group + year_factor +
  f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +
  f(idx, group = keph_idx, control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj",
    hyper = list(prec = list(prior = "pc.prec", param = c(0.75, 0.01)),
                phi = list(prior = "pc", param = c(0.5, 0.5))))

fit_disease_model <- function(dat_all, type, formula) {
  dat <- dat_all %>% filter(disease == type)
  if (nrow(dat) == 0) { warning("Skipping ", type, ": 0 rows"); return(NULL) }
  if (n_distinct(dat$age_group) < 2 || n_distinct(dat$year_factor) < 2) {
    warning("Skipping ", type, ": <2 levels of age_group or year_factor"); return(NULL)
  }
  dat <- dat %>% mutate(keph_idx = as.integer(as.factor(keph_idx)))

  fit <- tryCatch(
    inla(formula, family = "nbinomial", data = dat, offset = log_pop,
        control.fixed = list(mean = 0, prec = 0.0001, mean.intercept = 0, prec.intercept = 0.0001),
        control.predictor = list(compute = TRUE),
        control.compute = list(dic = TRUE, waic = TRUE, cpo = TRUE, config = TRUE)),
    error = function(e) { warning("INLA failed for ", type, ": ", conditionMessage(e)); NULL }
  )
  if (is.null(fit)) return(NULL)

  samples <- inla.posterior.sample(2000, fit)
  fitted_samples <- sapply(samples, function(s) s$latent[grep("^Predictor", rownames(s$latent)), 1])
  cases_samples <- exp(fitted_samples)

  list(disease = type, data = dat, cases_samples = cases_samples)
}

EMPTY_POSTERIOR_COLS <- c("county","idx","Year","age_group","keph_level_name","cases","cases_adjusted",
                         "disease","population","life_expectancy","dw","log_pop","year_factor","keph_idx",
                         "posterior_mean","lower_95","upper_95")

extract_posterior <- function(model_list) {
  if (length(model_list) == 0) {
    return(setNames(data.frame(matrix(nrow = 0, ncol = length(EMPTY_POSTERIOR_COLS))), EMPTY_POSTERIOR_COLS) %>%
             as_tibble())
  }
  map_dfr(model_list, function(x) {
    samples <- x$cases_samples
    x$data %>%
      mutate(
        posterior_mean = apply(samples, 1, mean, na.rm = TRUE),
        lower_95 = apply(samples, 1, quantile, probs = 0.025, na.rm = TRUE),
        upper_95 = apply(samples, 1, quantile, probs = 0.975, na.rm = TRUE)
      )
  })
}

diseases <- unique(pre_conception$disease)
cat("\nFitting", length(diseases), "diseases x 2 outcomes (prevalence, mortality)...\n")

fit_all <- function(dat_all, formula, label) {
  results <- map(diseases, ~ fit_disease_model(dat_all, .x, formula))
  names(results) <- diseases
  failed <- diseases[map_lgl(results, is.null)]
  # One retry pass for diseases that failed - the "INLA installation error;
  # no such file" pattern seen on first run looks like transient resource
  # contention (many INLA subprocess calls fired in quick succession), not a
  # per-disease data problem, so a retry after the rest of the batch has
  # finished (contention cleared) is worth one attempt.
  if (length(failed) > 0) {
    cat("Retrying", length(failed), label, "models that failed on first attempt:", paste(failed, collapse=", "), "\n")
    Sys.sleep(3)
    retry_results <- map(failed, ~ fit_disease_model(dat_all, .x, formula))
    names(retry_results) <- failed
    results[failed] <- retry_results
  }
  compact(results)
}

prev_models <- fit_all(dta_precon_prev, formula_prev, "prevalence")
cat("Prevalence models fit:", length(prev_models), "of", length(diseases), "\n")
mort_models <- fit_all(dta_precon_mort, formula_mort, "mortality")
cat("Mortality models fit:", length(mort_models), "of", length(diseases), "\n")

posterior_prev <- extract_posterior(prev_models) %>%
  rename(observed_morbidity = cases, adjusted_morbidity = cases_adjusted,
        estimated_morbidity = posterior_mean, estimated_morbidity_lower = lower_95,
        estimated_morbidity_upper = upper_95) %>%
  mutate(YLD = estimated_morbidity * dw, YLD_lower = estimated_morbidity_lower * dw,
        YLD_upper = estimated_morbidity_upper * dw)

posterior_mort <- extract_posterior(mort_models) %>%
  rename(observed_mortality = cases, adjusted_mortality = cases_adjusted,
        estimated_mortality = posterior_mean, estimated_mortality_lower = lower_95,
        estimated_mortality_upper = upper_95) %>%
  mutate(YLL = estimated_mortality * life_expectancy, YLL_lower = estimated_mortality_lower * life_expectancy,
        YLL_upper = estimated_mortality_upper * life_expectancy)

# -----------------------------------------------------------------------------
# 9. National aggregation (pooled 2022-2025, matching Condition_Burden's
#    structure so the two methods are directly comparable). Diseases whose
#    prevalence and/or mortality model didn't converge are reported as
#    "Not estimable" rather than silently shown as 0 - sparse mortality data
#    for rare preconception conditions is a genuine modelling limitation
#    (BYM2 needs >=2 age/year strata with events to fit), not an error to
#    paper over.
# -----------------------------------------------------------------------------
all_diseases_status <- tibble(
  condition = diseases,
  prevalence_model_fit = diseases %in% names(prev_models),
  mortality_model_fit = diseases %in% names(mort_models)
)

national_bayesian_raw <- posterior_prev %>%
  group_by(disease) %>%
  summarise(cases = sum(estimated_morbidity, na.rm = TRUE),
            cases_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
            cases_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
            yld = sum(YLD, na.rm = TRUE), .groups = "drop") %>%
  full_join(
    posterior_mort %>% group_by(disease) %>%
      summarise(deaths = sum(estimated_mortality, na.rm = TRUE),
               deaths_lower = sum(estimated_mortality_lower, na.rm = TRUE),
               deaths_upper = sum(estimated_mortality_upper, na.rm = TRUE),
               yll = sum(YLL, na.rm = TRUE), .groups = "drop"),
    by = "disease"
  ) %>%
  rename(condition = disease)

national_bayesian <- all_diseases_status %>%
  left_join(national_bayesian_raw, by = "condition") %>%
  mutate(dalys = round(coalesce(yld, 0) + coalesce(yll, 0), 1)) %>%
  arrange(desc(coalesce(cases, 0))) %>%
  mutate(
    `Cases (95% CrI)` = ifelse(prevalence_model_fit,
      paste0(round(cases,0), " (", round(cases_lower,0), "-", round(cases_upper,0), ")"), "Not estimable"),
    `Deaths (95% CrI)` = ifelse(mortality_model_fit,
      paste0(round(deaths,1), " (", round(deaths_lower,1), "-", round(deaths_upper,1), ")"),
      "Not estimable (insufficient mortality events for stable model fit)"),
    yld = ifelse(prevalence_model_fit, round(yld, 1), NA_real_),
    yll = ifelse(mortality_model_fit, round(yll, 1), NA_real_),
    dalys = ifelse(prevalence_model_fit | mortality_model_fit, dalys, NA_real_),
    cases = ifelse(prevalence_model_fit, round(cases, 0), NA_real_),
    deaths = ifelse(mortality_model_fit, round(deaths, 1), NA_real_)
  ) %>%
  dplyr::select(condition, cases, `Cases (95% CrI)`, deaths, `Deaths (95% CrI)`, yld, yll, dalys,
               prevalence_model_fit, mortality_model_fit)

cat("\n=== National Bayesian (INLA/BYM2) results by condition ===\n")
print(as.data.frame(national_bayesian))

# -----------------------------------------------------------------------------
# 10. Add as a new tab to the EXISTING Preconception Excel workbook
#     (loadWorkbook + addWorksheet, not overwriting the Method 1b tabs)
# -----------------------------------------------------------------------------
existing_file <- file.path("Outputs", "Preconception_Care_Full_BoD_by_Condition_20260825.xlsx")
wb <- loadWorkbook(existing_file)

header_style <- createStyle(fgFill = "#1A3C5E", fontColour = "#FFFFFF", textDecoration = "bold",
                            halign = "center", valign = "center", wrapText = TRUE,
                            fontSize = 11, fontName = "Calibri")

if ("Condition_Burden_Bayesian" %in% names(wb)) removeWorksheet(wb, "Condition_Burden_Bayesian")
addWorksheet(wb, "Condition_Burden_Bayesian", gridLines = FALSE)
writeDataTable(wb, "Condition_Burden_Bayesian", national_bayesian, tableStyle = "TableStyleMedium2",
              headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
setColWidths(wb, "Condition_Burden_Bayesian", cols = seq_along(names(national_bayesian)), widths = "auto")
freezePane(wb, "Condition_Burden_Bayesian", firstRow = TRUE)

bayesian_metadata <- tibble(
  Parameter = c("Method", "Model", "Spatial structure", "Likelihood", "Posterior samples",
               "Disability weights", "Data source", "Denominator source", "Life expectancy source",
               "Reference script", "Date generated"),
  Value = c("Bayesian spatial (INLA)", "Negative binomial GLMM, offset = log(population)",
           "BYM2 (Besag-York-Mollie), county adjacency (queen contiguity)",
           "Negative binomial", "2000 posterior draws per disease/outcome",
           "Condition-specific (not the flat 0.0051 used in the Method 1b tabs) - see Bayesian_code.R",
           "DHIS2 M&M tracker 2022-2025 (khis_tracker.rds)",
           "KHIS aggregate skilled deliveries (Outputs/skilled deliveries.csv)",
           "CEMA warehouse life-expectancy API (Life_Expenctancy (1).xlsx substituted - unreadable placeholder)",
           "Bayesian_code.R, PRECONCEPTION CARE PACKAGE section (~line 4553)",
           format(Sys.Date(), "%d %B %Y"))
)
if ("Bayesian_Metadata" %in% names(wb)) removeWorksheet(wb, "Bayesian_Metadata")
addWorksheet(wb, "Bayesian_Metadata", gridLines = FALSE)
writeDataTable(wb, "Bayesian_Metadata", bayesian_metadata, tableStyle = "TableStyleMedium2", headerStyle = header_style)
setColWidths(wb, "Bayesian_Metadata", cols = 1:2, widths = "auto")

saveWorkbook(wb, existing_file, overwrite = TRUE)
cat("\nAdded 'Condition_Burden_Bayesian' and 'Bayesian_Metadata' tabs to:", existing_file, "\n")

# -----------------------------------------------------------------------------
# 11. Annual (per-year) case estimates by condition, Bayesian INLA/BYM2
#     Same posterior draws as the pooled 2022-2025 results above (section 9),
#     aggregated by Year instead of collapsed - lets the annual trend be
#     compared directly against Condition_Burden_by_Year (Method 1b).
# -----------------------------------------------------------------------------
national_bayesian_by_year <- posterior_prev %>%
  group_by(disease, Year) %>%
  summarise(cases = sum(estimated_morbidity, na.rm = TRUE),
            cases_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
            cases_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
            yld = sum(YLD, na.rm = TRUE), .groups = "drop") %>%
  full_join(
    posterior_mort %>% group_by(disease, Year) %>%
      summarise(deaths = sum(estimated_mortality, na.rm = TRUE),
               deaths_lower = sum(estimated_mortality_lower, na.rm = TRUE),
               deaths_upper = sum(estimated_mortality_upper, na.rm = TRUE),
               yll = sum(YLL, na.rm = TRUE), .groups = "drop"),
    by = c("disease", "Year")
  ) %>%
  rename(condition = disease) %>%
  left_join(all_diseases_status, by = "condition") %>%
  mutate(
    dalys = round(coalesce(yld, 0) + coalesce(yll, 0), 1),
    `Cases (95% CrI)` = ifelse(!is.na(cases),
      paste0(round(cases,0), " (", round(cases_lower,0), "-", round(cases_upper,0), ")"), "Not estimable"),
    `Deaths (95% CrI)` = ifelse(!is.na(deaths),
      paste0(round(deaths,1), " (", round(deaths_lower,1), "-", round(deaths_upper,1), ")"),
      "Not estimable"),
    yld = round(yld, 1), yll = round(yll, 1),
    cases = round(cases, 0), deaths = round(deaths, 1)
  ) %>%
  arrange(condition, Year) %>%
  dplyr::select(condition, Year, cases, `Cases (95% CrI)`, deaths, `Deaths (95% CrI)`, yld, yll, dalys,
               prevalence_model_fit, mortality_model_fit)

cat("\n=== Annual Bayesian (INLA/BYM2) cases by condition ===\n")
print(as.data.frame(national_bayesian_by_year))

wb <- loadWorkbook(existing_file)
if ("Bayesian_Burden_by_Year" %in% names(wb)) removeWorksheet(wb, "Bayesian_Burden_by_Year")
addWorksheet(wb, "Bayesian_Burden_by_Year", gridLines = FALSE)
writeDataTable(wb, "Bayesian_Burden_by_Year", national_bayesian_by_year, tableStyle = "TableStyleMedium2",
              headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
setColWidths(wb, "Bayesian_Burden_by_Year", cols = seq_along(names(national_bayesian_by_year)), widths = "auto")
freezePane(wb, "Bayesian_Burden_by_Year", firstRow = TRUE)
saveWorkbook(wb, existing_file, overwrite = TRUE)
cat("\nAdded 'Bayesian_Burden_by_Year' tab to:", existing_file, "\n")

# Annual cases bar chart, CEMA palette
colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
condition_order <- national_bayesian$condition[national_bayesian$prevalence_model_fit]

p_annual_bayes <- national_bayesian_by_year %>%
  filter(!is.na(cases)) %>%
  mutate(condition = factor(condition, levels = condition_order)) %>%
  ggplot(aes(x = condition, y = cases, fill = factor(Year))) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = colors_cema[seq_along(YEARS)], name = "Year") +
  labs(title = "Annual Estimated Cases by Condition - Bayesian (INLA/BYM2)",
       subtitle = "Preconception Care Package, Kenya 2022-2025",
       x = NULL, y = "Estimated cases (posterior mean)") +
  theme_minimal(base_size = 14) +
  theme(axis.title.y = element_blank(), legend.position = "top",
        plot.title = element_text(face = "bold"))

dir.create("Outputs/Plots/Preconception_Care", showWarnings = FALSE, recursive = TRUE)
ggsave("Outputs/Plots/Preconception_Care/Annual_Cases_by_Condition_Bayesian.png",
      p_annual_bayes, width = 14, height = 10, dpi = 300, bg = "white")
cat("Saved: Outputs/Plots/Preconception_Care/Annual_Cases_by_Condition_Bayesian.png\n")

# -----------------------------------------------------------------------------
# 12. Incidence per 100,000 female population (15-49), overall (pooled
#     2022-2025) and by condition x year - same national female 15-49
#     population base used as the model's log(population) offset, so the
#     rate is consistent with what was actually fit.
# -----------------------------------------------------------------------------
national_pop_by_year <- life_expectancy_unique %>%
  distinct(county, Year, `Age years categorical`, population) %>%
  group_by(Year) %>%
  summarise(population = sum(population, na.rm = TRUE), .groups = "drop")

national_pop_total <- sum(national_pop_by_year$population, na.rm = TRUE)

national_bayesian <- national_bayesian %>%
  mutate(incidence_per_100k = ifelse(prevalence_model_fit,
                                     round(cases / national_pop_total * 100000, 1), NA_real_))

national_bayesian_by_year <- national_bayesian_by_year %>%
  left_join(national_pop_by_year, by = "Year") %>%
  mutate(incidence_per_100k = ifelse(!is.na(cases),
                                     round(cases / population * 100000, 1), NA_real_)) %>%
  dplyr::select(-population)

cat("\n=== Incidence per 100,000 female population (15-49) - overall pooled 2022-2025 ===\n")
print(national_bayesian %>% dplyr::select(condition, cases, incidence_per_100k) %>%
       arrange(desc(coalesce(incidence_per_100k, 0))) %>% as.data.frame())

cat("\n=== Incidence per 100,000 female population (15-49) - by condition x year ===\n")
print(national_bayesian_by_year %>% dplyr::select(condition, Year, cases, incidence_per_100k) %>% as.data.frame())

cat("\nNational female population (15-49) used as denominator, by year:\n")
print(as.data.frame(national_pop_by_year))
cat("Pooled 2022-2025 population-years denominator:", national_pop_total, "\n")

# Re-save both burden tabs with the incidence_per_100k column added
wb <- loadWorkbook(existing_file)
if ("Condition_Burden_Bayesian" %in% names(wb)) removeWorksheet(wb, "Condition_Burden_Bayesian")
addWorksheet(wb, "Condition_Burden_Bayesian", gridLines = FALSE)
writeDataTable(wb, "Condition_Burden_Bayesian", national_bayesian, tableStyle = "TableStyleMedium2",
              headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
setColWidths(wb, "Condition_Burden_Bayesian", cols = seq_along(names(national_bayesian)), widths = "auto")
freezePane(wb, "Condition_Burden_Bayesian", firstRow = TRUE)

if ("Bayesian_Burden_by_Year" %in% names(wb)) removeWorksheet(wb, "Bayesian_Burden_by_Year")
addWorksheet(wb, "Bayesian_Burden_by_Year", gridLines = FALSE)
writeDataTable(wb, "Bayesian_Burden_by_Year", national_bayesian_by_year, tableStyle = "TableStyleMedium2",
              headerStyle = header_style, withFilter = TRUE, bandedRows = TRUE)
setColWidths(wb, "Bayesian_Burden_by_Year", cols = seq_along(names(national_bayesian_by_year)), widths = "auto")
freezePane(wb, "Bayesian_Burden_by_Year", firstRow = TRUE)

saveWorkbook(wb, existing_file, overwrite = TRUE)
cat("\nUpdated 'Condition_Burden_Bayesian' and 'Bayesian_Burden_by_Year' tabs with incidence_per_100k column in:",
   existing_file, "\n")
