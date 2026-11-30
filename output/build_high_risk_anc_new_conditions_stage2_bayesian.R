# =============================================================================
# Stage 2: Bayesian BYM2 INLA model for the 9 new conditions, replicating the
# exact methodology already used for High-Risk Antenatal Mothers in
# Bayesian_code.R (~line 3193), generalized to run per new condition.
# =============================================================================

setwd(".")

suppressMessages({
  library(dplyr); library(stringr); library(tidyr); library(purrr)
  library(openxlsx); library(janitor); library(sf); library(spdep); library(INLA)
})

stage1 <- readRDS("output/_wip_high_risk_anc_new_conditions_stage1.rds")
condition_summary <- stage1$condition_summary
anc_new <- stage1$anc_new

# -----------------------------------------------------------------------------
# 1. County adjacency (fix: old path was "shape files/kenya_admin1_sf.shp",
#    which no longer exists; current file is kenya_shape_files/gadm41_KEN_1.shp)
# -----------------------------------------------------------------------------

county_sf <- st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE) %>%
  rename(county = NAME_1) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet", "Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county)) %>%
  mutate(county = str_remove(county, " County"))

nb <- poly2nb(county_sf)
nb2INLA("output/county.adj", nb)
county_sf$idx <- 1:nrow(county_sf)

# -----------------------------------------------------------------------------
# 2. Population / life expectancy (reuse `population` from master_cleaning.R,
#    restricted to female, reproductive age, 2022-2025 — same denominator
#    logic as the existing High-Risk Antenatal Bayesian model)
# -----------------------------------------------------------------------------

life_expectancy_unique <- population %>%
  filter(year_le %in% c(2022, 2023, 2024, 2025), sex == "female",
         age_group %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
  mutate(county = str_remove(as.character(county), " County"),
         county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet", "Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county)) %>%
  group_by(county, year = year_le, age_group) %>%
  summarise(population_n = sum(population, na.rm = TRUE),
            life_expectancy = first(life_expectancy), .groups = "drop")

# KHIS aggregate high-risk-ANC total by county/year, used to rescale tracker
# counts to population level (same "cases_adjusted" logic as the existing
# Bayesian model, using the tracker's own overall high-risk denominator as the
# rescaling base since a per-condition KHIS aggregate line item doesn't exist
# for these general-disease conditions).
tracker_base_by_county_year <- anc_new %>%
  distinct(county, Year) %>%
  filter(!is.na(county))

# -----------------------------------------------------------------------------
# 3. Build per-condition county/year/age_group case tables (morbidity + mortality)
# -----------------------------------------------------------------------------

anc_new_clean <- anc_new %>%
  filter(!is.na(disease), !is.na(county)) %>%
  mutate(age_group = as.character(`Age years categorical`),
         age_group = case_when(
           `Age years` < 20 ~ "15-19", `Age years` < 25 ~ "20-24", `Age years` < 30 ~ "25-29",
           `Age years` < 35 ~ "30-34", `Age years` < 40 ~ "35-39", `Age years` < 45 ~ "40-44",
           TRUE ~ "45-49"
         ),
         keph_level_code = case_when(
           str_detect(keph_level_name, "6") ~ 6, str_detect(keph_level_name, "5") ~ 5,
           str_detect(keph_level_name, "4") ~ 4, TRUE ~ NA_real_
         )) %>%
  filter(keph_level_code %in% c(4, 5, 6))

fit_bym2_condition <- function(disease_name, reporting_mode) {
  dat0 <- anc_new_clean %>%
    filter(disease == disease_name, `M&MCCoD  Reporting Mode` == reporting_mode) %>%
    group_by(county, Year, age_group, keph_level_code) %>%
    summarise(cases = n(), .groups = "drop") %>%
    left_join(county_sf %>% st_drop_geometry() %>% dplyr::select(county, idx), by = "county") %>%
    left_join(life_expectancy_unique, by = c("county", "Year" = "year", "age_group")) %>%
    filter(!is.na(idx), !is.na(population_n), population_n > 0) %>%
    mutate(log_pop = log(population_n), year_factor = as.factor(Year))

  dat0$keph_idx <- as.integer(as.factor(dat0$keph_level_code))

  if (nrow(dat0) < 8 || n_distinct(dat0$age_group) < 2 || n_distinct(dat0$year_factor) < 2 || n_distinct(dat0$keph_idx) < 1) {
    cat("  [SKIP]", disease_name, "-", reporting_mode, "- insufficient data (", nrow(dat0), "rows )\n")
    return(NULL)
  }

  formula_bym2 <- cases ~ age_group + year_factor +
    f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +
    f(idx, group = keph_idx, control.group = list(model = "iid"),
      model = "bym2", graph = "output/county.adj",
      hyper = list(prec = list(prior = "pc.prec", param = c(0.75, 0.01)),
                   phi = list(prior = "pc", param = c(0.5, 0.5))))

  fit <- tryCatch(
    inla(formula_bym2, family = "nbinomial", data = dat0, offset = log_pop,
         control.fixed = list(mean = 0, prec = 0.0001, mean.intercept = 0, prec.intercept = 0.0001),
         control.predictor = list(compute = TRUE),
         control.compute = list(dic = TRUE, waic = TRUE, cpo = TRUE, config = TRUE)),
    error = function(e) { cat("  [ERROR]", disease_name, "-", reporting_mode, ":", conditionMessage(e), "\n"); NULL }
  )
  if (is.null(fit)) return(NULL)

  samples <- inla.posterior.sample(1000, fit)
  fitted_samples <- sapply(samples, function(s) s$latent[grep("^Predictor", rownames(s$latent)), 1])
  cases_samples <- exp(fitted_samples)

  dat0 %>% mutate(
    posterior_mean = apply(cases_samples, 1, mean, na.rm = TRUE),
    lower_95 = apply(cases_samples, 1, quantile, probs = 0.025, na.rm = TRUE),
    upper_95 = apply(cases_samples, 1, quantile, probs = 0.975, na.rm = TRUE)
  )
}

cat("\n[STAGE 2] Fitting BYM2 INLA models for", nrow(condition_summary), "conditions x 2 (morbidity, mortality)...\n")

bayesian_results <- list()
for (d in condition_summary$disease) {
  cat("\n--- ", d, " ---\n")
  morb <- fit_bym2_condition(d, "Morbidity")
  mort <- fit_bym2_condition(d, "Mortality")
  bayesian_results[[d]] <- list(morbidity = morb, mortality = mort)
}

saveRDS(bayesian_results, "output/_wip_high_risk_anc_new_conditions_bayesian.rds")
cat("\n[STAGE 2 COMPLETE] Bayesian results saved.\n")
