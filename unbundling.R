
library(dplyr)
library(stringr)
library(janitor)
library(tidyr)
library(flextable)
library(binom)
library(ggplot2)
library(sf)
library(patchwork)
df<- readRDS(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Data sets/khis_tracker (1).rds")) %>%
  janitor::clean_names()  %>% filter(year %in% c(2022,2023,2024,2025)) %>%
  mutate(age_group = case_when(age_years<1 ~ '0-1',
                               age_years>=1 & age_years<5 ~'1-4',
                               age_years>4 & age_years<10 ~ '5-9',
                               age_years>9 & age_years<15 ~ '10-14',
                               age_years>14 & age_years<20 ~ '15-19',
                               age_years>19 & age_years<25 ~ '20-24',
                               age_years>24 & age_years<30 ~ '25-29',
                               age_years>29 & age_years<35 ~ '30-34',
                               age_years>34 & age_years<40 ~ '35-39',
                               age_years>39 & age_years<45 ~ '40-44',
                               age_years>44 & age_years<50 ~ '45-49',
                               age_years>49 & age_years<55 ~ '50-54',
                               age_years>54 & age_years<60 ~ '55-59',
                               age_years>59 & age_years<65 ~ '60-64',
                               age_years>64 & age_years<70 ~ '65-69',
                               age_years>69 & age_years<75 ~ '70-74',
                               age_years>74 & age_years<80 ~ '75-79',
                               age_years>64 ~ '80+')) %>%
  mutate(gender = ifelse(gender %in% NA, 'Unknown', gender)) %>%
  mutate(county = ifelse(organisation_unit_name == "Brimaxa Hospital Limited", "Busia", county),
         county = ifelse(organisation_unit_name == "Tenri", "Embu", county),
         county = ifelse(organisation_unit_name =="Maisha Medical Clinic (Mbita)", "Homa Bay", county),
         organisation_unit_code = ifelse(organisation_unit_name =="Tenri", 2512, organisation_unit_code),
         organisation_unit_code = ifelse(organisation_unit_name =="Maisha Medical Clinic (Mbita)", 22273, organisation_unit_code),
         keph_level_name = ifelse(organisation_unit_name =="Tenri", "Level 2", keph_level_name),
         keph_level_name = ifelse(organisation_unit_name =="Maisha Medical Clinic (Mbita)", "Level 2", keph_level_name),
         
         keph_level_name = ifelse(organisation_unit_name =="Brimaxa Hospital Limited", "Level 4", keph_level_name),
         
         county = ifelse(organisation_unit_name =="Esikoma Community Hospital", "Busia", county),
         organisation_unit_code = ifelse(organisation_unit_name =="Esikoma Community Hospital", 30602, organisation_unit_code),
         keph_level_name = ifelse(organisation_unit_name =="Esikoma Community Hospital", "Level 3", keph_level_name)) %>%
  filter(!gender %in% c("intersex","Unknown"), !age_group %in% NA) %>%
  mutate(keph_level_code = case_when(keph_level_name == "Level 2" ~ 2, 
                                     keph_level_name == "Level 3" ~ 3,
                                     keph_level_name == "Level 4" ~ 4, 
                                     keph_level_name == "Level 5" ~ 5,
                                     keph_level_name == "Level 6" ~ 6,
                                     TRUE ~ NA_real_))



# KHI deliveries
deliveries<- readxl::read_excel(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/data_level6.xls")) %>% janitor::clean_names() %>%
  select(total_deliveries, rate, year = periodname) %>% filter(year %in%  c(2022,2023,2024,2025)) %>%
  mutate(khis_adju = round(total_deliveries/(rate/100))) %>% group_by(year) %>% summarise(khis_adjusted = sum(khis_adju))

# tracker deliveries
deliver_tracker<- df %>% filter(str_detect(final_code, 'jb2'))  %>%
  mutate(delivery_type = case_when(str_detect(final_code, "jb20")~ "Single Sponteneous Delivery",
                                   str_detect(final_code, "jb22")~ "Delivery by Caeserian Section",
                                   str_detect(final_code, "jb23")~ "Other assisted single delivery",
                                   str_detect(final_code, "jb21") ~ "Single delivery foreceps or vacuum extraction",
                                   str_detect(final_code, "jb24") ~ " Multiple delivery")) %>%
  filter(gender %in% "female") %>% filter(year %in% c(2022,2023,2024,2025)) %>%
  filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>%
  mutate(year_factor = as.factor(year), delivery_type = level4) %>% filter(keph_level_code == 6)


# life expectancy
life_expectancy_dta<- readxl::read_excel(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Life_Expenctancy (1).xlsx")) %>%
  filter(year %in% c(2022,2023,2024,2025)) %>%
  distinct(county, gender, age_group, year, .keep_all = T) %>%
  mutate(age_group = trimws(age_group), age_group = as.character(age_group)) %>% filter(gender == 'female') %>%
  filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>%  filter(gender %in% "female")

# reading shape files
county <- st_read(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/shape files/kenya_admin1_sf.shp")) %>% rename(county = NAME_1) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga"))

deliver_tracker_1<- deliver_tracker %>% mutate(county = as.character(county)) %>%
  select(county, final_code, year, year_factor, age_group, delivery_type, m_mc_co_d_reporting_mode, delivery_type) %>%
  mutate(year = as.numeric(year)) 

# create adjacency
library(spdep)
library(INLA)
library(tmap)

nb <- poly2nb(county)
nb2INLA("county.adj", nb)
lw <- nb2listw(nb)
county$idx <- 1:nrow(county)

# clean data
#dta_clean_del<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(deliver_tracker_1, by = "county")
dta_clean_level6<- deliver_tracker_1 %>% left_join(county %>% st_drop_geometry() %>% select(county, idx) , by = "county")

county_delivery_unique <- dta_clean_level6 %>% group_by(year) %>% summarise(county_delivery_by_year = n(), .groups = "drop")

life_expectancy_unique <- life_expectancy_dta %>%  group_by(year, age_group) %>%
  summarise(population = sum(population), .groups = "drop")

dta_prev_level6<-  dta_clean_level6  %>% filter(m_mc_co_d_reporting_mode == "Morbidity") %>%
  group_by(year, year_factor, age_group, delivery_type) %>%
  summarise(tracker_deliveries = n(), .groups = "drop") %>% 
  left_join(deliveries %>% mutate(year = as.double(year)), deliveries_unique, by = c("year")) %>%
  left_join(county_delivery_unique, by = c("year")) %>% 
  left_join(life_expectancy_unique, by = c("age_group","year")) %>% 
  mutate(adjusted_deliveries = round((tracker_deliveries / county_delivery_by_year) * khis_adjusted)) %>% 
  select(year, year_factor, age_group, adjusted_deliveries,delivery_type,county_delivery_by_year,
         population, tracker_deliveries, khis_adjusted) %>% mutate(log_pop = log(population)) %>% 
  mutate(mf = khis_adjusted/county_delivery_by_year)


dta_prev_level6_mort<-  dta_clean_level6  %>% filter(m_mc_co_d_reporting_mode == "Mortality") %>%
  group_by(year, year_factor, age_group, delivery_type) %>%
  summarise(tracker_deliveries = n(), .groups = "drop") %>% 
  left_join(deliveries %>% mutate(year = as.double(year)), deliveries_unique, by = c("year")) %>%
  left_join(county_delivery_unique, by = c("year")) %>% 
  left_join(life_expectancy_unique, by = c("age_group","year")) %>% 
  mutate(adjusted_deliveries = round((tracker_deliveries / county_delivery_by_year) * khis_adjusted)) %>% 
  select(year, year_factor, age_group, adjusted_deliveries,delivery_type,
         population, tracker_deliveries, khis_adjusted) %>% mutate(log_pop = log(population))


library(INLA)
library(dplyr)
library(purrr)

# Delivery categories
delivery_types <- unique(dta_prev_level6$delivery_type)

# Model formula
formula_full_prev_level6 <- adjusted_deliveries ~  age_group + year_factor


# Fit model + posterior sampling for each delivery type
level6_models <- map(
  delivery_types,
  function(type) {
    
    # Filter one delivery category
    dat <- dta_prev_level6 %>%
      filter(delivery_type == type)
    
    # Fit INLA model
    fit <- inla(
      formula_full_prev_level6,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Name each model
names(level6_models) <- delivery_types

# EXTRACTING POSTERIO ESTIMATES
posterior_results_level6 <- map_dfr(
  level6_models,
  function(x) {
    
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$delivery_type,
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)

posterior_results_level6_1<- posterior_results_level6 %>% 
  rename(observed_deliveries = tracker_deliveries, estimated_deliveries = posterior_mean, estimated_deliveries_lower = lower_95,
         estimated_deliveries_upper = upper_95)

posterior_results_level6_1 %>% group_by(delivery_type) %>% summarise(v = sum(estimated_deliveries))


# Moratlity delivery level
delivery_types <- unique(dta_prev_level6_mort$delivery_type)

# Model formula
formula_full_mort_level6 <- adjusted_deliveries ~  age_group + year_factor


# Fit model + posterior sampling for each delivery type
level6_models_mort <- map(
  delivery_types,
  function(type) {
    
    # Filter one delivery category
    dat <- dta_prev_level6_mort %>%
      filter(delivery_type == type)
    
    # Fit INLA model
    fit <- inla(
      formula_full_mort_level6,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Name each model
names(level6_models_mort) <- delivery_types

# EXTRACTING POSTERIO ESTIMATES
posterior_results_level6_mort <- map_dfr(
  level6_models_mort,
  function(x) {
    
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$delivery_type,
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)

posterior_results_level6_mort_1<- posterior_results_level6_mort %>% 
  rename(observed_deliveries = tracker_deliveries, estimated_deliveries = posterior_mean, estimated_deliveries_lower = lower_95,
         estimated_deliveries_upper = upper_95)
posterior_results_level6_mort_1 %>% group_by(delivery_type) %>% summarise(v = sum(estimated_deliveries))


# Join the aggregated prevalence and mortality dataframes seamlessly
results_level6_final <- posterior_results_level6_1 %>% select(-c(log_pop)) %>% 
  full_join(posterior_results_level6_mort_1 %>% 
              rename(observed_mortality = observed_deliveries, adjusted_mortality = adjusted_deliveries,
                     estimated_mortality = estimated_deliveries, 
                     estimated_mortality_lower = estimated_deliveries_lower, 
                     estimated_mortality_upper = estimated_deliveries_upper) %>%
              select(-c(log_pop)), 
            by = c("year", "age_group", "year_factor")) %>%
  mutate(
        across(c(observed_deliveries, adjusted_deliveries, estimated_deliveries, estimated_deliveries_lower, estimated_deliveries_upper,
             observed_mortality, adjusted_mortality, estimated_mortality, estimated_mortality_lower, estimated_mortality_upper), 
           ~ replace_na(., 0))) %>%
  mutate(population = coalesce(population.x, population.y),
         delivery_type = coalesce(delivery_type.x, delivery_type.y)) %>%
  select(-c(population.x, population.y, delivery_type.x, delivery_type.y))


intervention_idd<- tibble(intervention_id = c("INTERV-NRFH-2026-04-0006"),intervention_name = c("Maternity - Delivery Tariffs (Level 6)"))
results_level6_final_1 <- results_level6_final %>%  cross_join(intervention_idd) %>% relocate(intervention_id, intervention_name)


complete_level6 = results_level6_final_1 %>% 
  select(intervention_id,intervention_name, year, age_group, population,
         delivery_type, 
         observed_deliveries, adjusted_deliveries,
         estimated_deliveries, 
         estimated_deliveries_lower,
         estimated_deliveries_upper,
         
         observed_mortality,
         estimated_mortality,estimated_mortality_lower, estimated_mortality_upper
         
  ) %>% 
  mutate(estimated_deliveries = round(estimated_deliveries, 0),
         estimated_deliveries_lower = round(estimated_deliveries_lower, 0),
         estimated_deliveries_upper = round(estimated_deliveries_upper, 0),
         
         estimated_mortality = round(estimated_mortality, 0),
         estimated_mortality_lower = round(estimated_mortality_lower, 0),
         estimated_mortality_upper = round(estimated_mortality_upper, 0),
         
         `estimated_deliveries (95% CI)` = paste0(
           estimated_deliveries, " (",
           estimated_deliveries_lower, "–",
           estimated_deliveries_upper, ")"),
         
         `estimated_mortality (95% CI)` = paste0(
           estimated_mortality, " (",
           estimated_mortality_lower, "–",
           estimated_mortality_upper, ")")) #%>%  #select(-c(estimated_deliveries, estimated_deliveries_lower, estimated_deliveries_upper,
#estimated_mortality, estimated_mortality_lower, estimated_mortality_upper))

level6_by_county <- results_level6_final_1 %>% 
  group_by(intervention_id, intervention_name, year, delivery_type) %>% 
  summarise(
    population = first(population), 
    observed_deliveries = sum(observed_deliveries, na.rm = TRUE), 
    adjusted_deliveries = sum(adjusted_deliveries, na.rm = TRUE),
    
    estimated_deliveries = round(sum(estimated_deliveries, na.rm = TRUE), 0),
    estimated_deliveries_lower = round(sum(estimated_deliveries_lower, na.rm = TRUE), 0),
    estimated_deliveries_upper = round(sum(estimated_deliveries_upper, na.rm = TRUE), 0),
    
    estimated_mortality = round(sum(estimated_mortality, na.rm = TRUE), 0),
    estimated_mortality_lower = round(sum(estimated_mortality_lower, na.rm = TRUE), 0),
    estimated_mortality_upper = round(sum(estimated_mortality_upper, na.rm = TRUE), 0),
    
    estimated_delivery_per_100K = round(estimated_deliveries / population * 100000, 0),
    estimated_delivery_lower_per_100K = round(estimated_deliveries_lower / population * 100000, 0),
    estimated_delivery_upper_per_100K = round(estimated_deliveries_upper / population * 100000, 0),
    
    estimated_mortality_per_100K = round(estimated_mortality / population * 100000, 0),
    estimated_mortality_lower_per_100K = round(estimated_mortality_lower / population * 100000, 0),
    estimated_mortality_upper_per_100K = round(estimated_mortality_upper / population * 100000, 0),
    .groups = "drop"
  ) %>%
  mutate(
    `estimated_deliveries (95% CI)` = paste0(
      estimated_deliveries, " (",
      estimated_deliveries_lower, "–",
      estimated_deliveries_upper, ")"
    ),
    
    `estimated_delivery_per_100K (95% CI)` = paste0(
      estimated_delivery_per_100K, " (",
      estimated_delivery_lower_per_100K, "–",
      estimated_delivery_upper_per_100K, ")"
    ),
    
    `estimated_mortality (95% CI)` = paste0(
      estimated_mortality, " (",
      estimated_mortality_lower, "–",
      estimated_mortality_upper, ")"
    ),
    
    `estimated_mortality_per_100K (95% CI)` = paste0(
      estimated_mortality_per_100K, " (",
      estimated_mortality_lower_per_100K, "–",
      estimated_mortality_upper_per_100K, ")"
    ),
    
  ) %>% select(-c(estimated_deliveries, estimated_deliveries_lower, estimated_deliveries_upper,
                  estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
                  estimated_delivery_per_100K, estimated_delivery_lower_per_100K, estimated_mortality_upper,
                  estimated_delivery_upper_per_100K))



level6_annual <- results_level6_final_1 %>% 
  group_by(intervention_id, intervention_name,year, delivery_type ) %>% 
  summarise(
    population = sum(population), 
    observed_deliveries = sum(observed_deliveries, na.rm = TRUE), 
    adjusted_deliveries = sum(adjusted_deliveries, na.rm = TRUE),
    
    estimated_deliveries = round(sum(estimated_deliveries, na.rm = TRUE), 0),
    estimated_deliveries_lower = round(sum(estimated_deliveries_lower, na.rm = TRUE), 0),
    estimated_deliveries_upper = round(sum(estimated_deliveries_upper, na.rm = TRUE), 0),
    
    estimated_mortality = round(sum(estimated_mortality, na.rm = TRUE), 0),
    estimated_mortality_lower = round(sum(estimated_mortality_lower, na.rm = TRUE), 0),
    estimated_mortality_upper = round(sum(estimated_mortality_upper, na.rm = TRUE), 0),
    
    estimated_delivery_per_100K = round(estimated_deliveries / population * 100000, 0),
    estimated_delivery_lower_per_100K = round(estimated_deliveries_lower / population * 100000, 0),
    estimated_delivery_upper_per_100K = round(estimated_deliveries_upper / population * 100000, 0),
    
    estimated_mortality_per_100K = round(estimated_mortality / population * 100000, 0),
    estimated_mortality_lower_per_100K = round(estimated_mortality_lower / population * 100000, 0),
    estimated_mortality_upper_per_100K = round(estimated_mortality_upper / population * 100000, 0),
    .groups = "drop"
  ) %>%
  mutate(
    `estimated_deliveries (95% CI)` = paste0(
      estimated_deliveries, " (",
      estimated_deliveries_lower, "–",
      estimated_deliveries_upper, ")"
    ),
    
    `estimated_delivery_per_100K (95% CI)` = paste0(
      estimated_delivery_per_100K, " (",
      estimated_delivery_lower_per_100K, "–",
      estimated_delivery_upper_per_100K, ")"
    ),
    
    `estimated_mortality (95% CI)` = paste0(
      estimated_mortality, " (",
      estimated_mortality_lower, "–",
      estimated_mortality_upper, ")"
    ),
    
    `estimated_mortality_per_100K (95% CI)` = paste0(
      estimated_mortality_per_100K, " (",
      estimated_mortality_lower_per_100K, "–",
      estimated_mortality_upper_per_100K, ")"
    ),
    
  ) %>% select(-c(estimated_deliveries, estimated_deliveries_lower, estimated_deliveries_upper,
                  estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
                  estimated_delivery_per_100K, estimated_delivery_lower_per_100K, estimated_mortality_upper,
                  estimated_delivery_upper_per_100K))

total_annual_level <- results_level6_final_1 %>% group_by(intervention_id, intervention_name,year ) %>% 
  summarise(
    population = sum(population), 
    observed_deliveries = sum(observed_deliveries, na.rm = TRUE), 
    adjusted_deliveries = sum(adjusted_deliveries, na.rm = TRUE),
    
    estimated_deliveries = round(sum(estimated_deliveries, na.rm = TRUE), 0),
    estimated_deliveries_lower = round(sum(estimated_deliveries_lower, na.rm = TRUE), 0),
    estimated_deliveries_upper = round(sum(estimated_deliveries_upper, na.rm = TRUE), 0),
    
    estimated_mortality = round(sum(estimated_mortality, na.rm = TRUE), 0),
    estimated_mortality_lower = round(sum(estimated_mortality_lower, na.rm = TRUE), 0),
    estimated_mortality_upper = round(sum(estimated_mortality_upper, na.rm = TRUE), 0),
    
    estimated_delivery_per_100K = round(estimated_deliveries / population * 100000, 0),
    estimated_delivery_lower_per_100K = round(estimated_deliveries_lower / population * 100000, 0),
    estimated_delivery_upper_per_100K = round(estimated_deliveries_upper / population * 100000, 0),
    
    estimated_mortality_per_100K = round(estimated_mortality / population * 100000, 0),
    estimated_mortality_lower_per_100K = round(estimated_mortality_lower / population * 100000, 0),
    estimated_mortality_upper_per_100K = round(estimated_mortality_upper / population * 100000, 0),
    .groups = "drop"
  ) %>%
  mutate(
    `estimated_deliveries (95% CI)` = paste0(
      estimated_deliveries, " (",
      estimated_deliveries_lower, "–",
      estimated_deliveries_upper, ")"
    ),
    
    `estimated_delivery_per_100K (95% CI)` = paste0(
      estimated_delivery_per_100K, " (",
      estimated_delivery_lower_per_100K, "–",
      estimated_delivery_upper_per_100K, ")"
    ),
    
    `estimated_mortality (95% CI)` = paste0(
      estimated_mortality, " (",
      estimated_mortality_lower, "–",
      estimated_mortality_upper, ")"
    ),
    
    `estimated_mortality_per_100K (95% CI)` = paste0(
      estimated_mortality_per_100K, " (",
      estimated_mortality_lower_per_100K, "–",
      estimated_mortality_upper_per_100K, ")"
    ),
    
  ) %>% select(-c(estimated_deliveries, estimated_deliveries_lower, estimated_deliveries_upper,
                  estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
                  estimated_delivery_per_100K, estimated_delivery_lower_per_100K, estimated_mortality_upper,
                  estimated_delivery_upper_per_100K))


overall2 <- results_level6_final_1 %>% group_by(intervention_id, intervention_name, delivery_type) %>% 
  summarise(
    population = sum(population)/4, 
    observed_deliveries = sum(observed_deliveries, na.rm = TRUE)/4, 
    adjusted_deliveries = sum(adjusted_deliveries, na.rm = TRUE)/4,
    
    estimated_deliveries = round(sum(estimated_deliveries, na.rm = TRUE), 0)/4,
    estimated_deliveries_lower = round(sum(estimated_deliveries_lower, na.rm = TRUE), 0)/4,
    estimated_deliveries_upper = round(sum(estimated_deliveries_upper, na.rm = TRUE), 0)/4,
    
    estimated_mortality = round(sum(estimated_mortality, na.rm = TRUE), 0)/4,
    estimated_mortality_lower = round(sum(estimated_mortality_lower, na.rm = TRUE), 0)/4,
    estimated_mortality_upper = round(sum(estimated_mortality_upper, na.rm = TRUE), 0)/4,
    
    estimated_delivery_per_100K = round(estimated_deliveries / population * 100000, 0),
    estimated_delivery_lower_per_100K = round(estimated_deliveries_lower / population * 100000, 0),
    estimated_delivery_upper_per_100K = round(estimated_deliveries_upper / population * 100000, 0),
    
    estimated_mortality_per_100K = round(estimated_mortality / population * 100000, 0),
    estimated_mortality_lower_per_100K = round(estimated_mortality_lower / population * 100000, 0),
    estimated_mortality_upper_per_100K = round(estimated_mortality_upper / population * 100000, 0),
    .groups = "drop"
  ) %>%
  mutate(
    `estimated_deliveries (95% CI)` = paste0(
      estimated_deliveries, " (",
      estimated_deliveries_lower, "–",
      estimated_deliveries_upper, ")"
    ),
    
    `estimated_delivery_per_100K (95% CI)` = paste0(
      estimated_delivery_per_100K, " (",
      estimated_delivery_lower_per_100K, "–",
      estimated_delivery_upper_per_100K, ")"
    ),
    
    `estimated_mortality (95% CI)` = paste0(
      estimated_mortality, " (",
      estimated_mortality_lower, "–",
      estimated_mortality_upper, ")"
    ),
    
    `estimated_mortality_per_100K (95% CI)` = paste0(
      estimated_mortality_per_100K, " (",
      estimated_mortality_lower_per_100K, "–",
      estimated_mortality_upper_per_100K, ")"
    ),
    
  ) %>% select(-c(estimated_deliveries, estimated_deliveries_lower, estimated_deliveries_upper,
                  estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
                  estimated_delivery_per_100K, estimated_delivery_lower_per_100K, estimated_mortality_upper,
                  estimated_delivery_upper_per_100K))


# Make sure you are using complete_deliveries, not complete
export_list_unbundling <- list(
  "Complete Summary" = as.data.frame(complete_level6),
  "County Summary"   = as.data.frame(level6_by_county),
  "Annual Summary"   = as.data.frame(level6_annual),
  "Total Annual Summary" = as.data.frame(total_annual_level),
  "Overall" = overall2)

openxlsx::write.xlsx(
  export_list_unbundling, 
  file = file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-NRFH-2026-04-0006_delivery_level6_ bayesian.xlsx"), 
  overwrite = TRUE,
  asTable = TRUE,                  
  tableStyle = "TableStyleMedium2", 
  colWidths = "auto"               
)
openxlsx::openXL(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-NRFH-2026-04-0006_delivery_level6_ bayesian.xlsx"))

###############################################################
## UNBUNDLING
###############################################################
# KHI deliveries
deliveries<- read.csv(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/skilled deliveries (1).csv")) %>% janitor::clean_names() %>% 
  select(county, year, total_skilled_deliveries, skilled_deliveries_missed_opportunities) %>%
  mutate(total_deliveries = case_when(skilled_deliveries_missed_opportunities>=0~total_skilled_deliveries+skilled_deliveries_missed_opportunities, 
                                      TRUE~total_skilled_deliveries)) %>% 
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga")) %>%
  filter(year %in% c(2022,2023,2024,2025))


# tracker deliveries
deliver_tracker<- df %>% filter(str_detect(final_code, 'jb03|jb05|jb06|ja43'))  %>%
  mutate(dw = case_when(str_detect(final_code, "jb03")~ 0.133,
                                   str_detect(final_code, "jb05")~ 0.540,
                                   str_detect(final_code, "jb06")~ 0.540,
                                   str_detect(final_code, "ja43") ~ 0.540)) %>% 
  mutate(disease = case_when(str_detect(final_code, "jb03")~ "Prolonged first stage of labour",
                                   str_detect(final_code, "jb05")~ "Obstructed labour due to maternal pelvic abnormality",
                                   str_detect(final_code, "jb06")~ "Obstructed labour due to other causes",
                                   str_detect(final_code, "ja43") ~ "Postpartum haemorrhage")) %>%
  filter(gender %in% "female") %>% filter(year %in% c(2022,2023,2024,2025)) %>%
  filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>%
  mutate(year_factor = as.factor(year)) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga"))

# count summary 
county_summary_unb<- deliver_tracker %>% group_by(county, year, year_factor, age_group, disease, keph_level_code) %>% 
  filter(m_mc_co_d_reporting_mode == "Morbidity") %>%
  summarise(unbundle = n(), dw = first(dw)) %>% 
  left_join(df %>% filter(str_detect(final_code, 'jb2')) %>%
              filter(gender %in% "female") %>% filter(year %in% c(2022,2023,2024,2025)) %>%
              filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>%
              mutate(year_factor = as.factor(year)) %>%
              mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga")) %>%
              group_by(county, year, year_factor) %>%
              summarise(deliveries_total = n()), by = c("county", "year", "year_factor")) %>% mutate(prop = unbundle/deliveries_total)

county_summary_unb_mort<- deliver_tracker %>% group_by(county, year, year_factor, age_group, disease, keph_level_code) %>% 
  filter(m_mc_co_d_reporting_mode == "Mortality") %>%
  summarise(unbundle = n(), dw = first(dw)) %>% 
  left_join(df %>% filter(str_detect(final_code, 'jb2')) %>%
              filter(gender %in% "female") %>% filter(year %in% c(2022,2023,2024,2025)) %>%
              filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>%
              mutate(year_factor = as.factor(year)) %>%
              mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga")) %>%
              group_by(county, year, year_factor) %>%
              summarise(deliveries_total = n()), by = c("county", "year","year_factor")) %>% mutate(prop = unbundle/deliveries_total)

# life expectancy
life_expectancy_dta<- readxl::read_excel(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Life_Expenctancy (1).xlsx")) %>%
  filter(year %in% c(2022,2023,2024,2025)) %>%
  distinct(county, gender, age_group, year, .keep_all = T) %>%
  mutate(age_group = trimws(age_group), age_group = as.character(age_group)) %>% filter(gender == 'female') %>%
  filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>%
  filter(gender %in% "female") %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga"))

# reading shape files
county <- st_read(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/shape files/kenya_admin1_sf.shp")) %>% rename(county = NAME_1) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga"))

# create adjacency
library(spdep)
library(INLA)
library(tmap)

nb <- poly2nb(county)
nb2INLA("county.adj", nb)
lw <- nb2listw(nb)
county$idx <- 1:nrow(county)

# clean data
dta_clean_unb<- county_summary_unb %>% left_join(county %>% st_drop_geometry() %>% select(county, idx) , by = "county")
dta_clean_unb_mort<- county_summary_unb_mort %>% left_join(county %>% st_drop_geometry() %>% select(county, idx) , by = "county")

life_expectancy_unique <- life_expectancy_dta %>%  group_by(year, age_group, county) %>%
  summarise(population = first(population),, life_expectancy = life_expectancy, .groups = "drop")

# prevalence data
dta_prev_unb<-  dta_clean_unb %>% 
  left_join(deliveries %>% mutate(year = as.double(year)), by = c("year", "county")) %>%
  left_join(life_expectancy_unique, by = c("age_group","year", "county")) %>% 
  mutate(cases_adjusted = round((unbundle / deliveries_total) * total_deliveries)) %>% 
  select(year, year_factor, age_group, cases_adjusted,disease,keph_level_code,county, idx,
         population, cases = unbundle, life_expectancy, dw) %>% 
  mutate(log_pop = log(population))

dta_prev_unb$keph_idx<- as.numeric(as.factor(dta_prev_unb$keph_level_code))


# mortality data
dta_mort_unb<-  dta_clean_unb_mort %>%
  left_join(deliveries %>% mutate(year = as.double(year)), by = c("year", "county")) %>%
  left_join(life_expectancy_unique, by = c("age_group","year", "county")) %>% 
  mutate(adjusted_mortality = round((unbundle / deliveries_total) * total_deliveries)) %>% 
  select(year, year_factor, age_group, adjusted_mortality,disease,keph_level_code,county, idx,
         population, deaths = unbundle, life_expectancy, dw) %>% 
  mutate(log_pop = log(population))
dta_mort_unb$keph_idx<- as.numeric(as.factor(dta_mort_unb$keph_level_code))


# Delivery categories
delivery_types <- unique(dta_prev_unb$disease)

# Model formula
formula_full_prev_unb <- cases_adjusted ~ age_group + year_factor +
  f(keph_level_code, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +
  f(idx,model = "bym2", graph = "county.adj", 
    group = keph_idx, control.group = list(model = "iid"), # interaction term,
    hyper = list(
      prec = list(prior = "pc.prec",param = c(0.76, 0.01)), phi = list(prior = "pc", param = c(0.5, 0.5))))


# Fit model + posterior sampling for each delivery type
library(purrr)

set.seed(23)
unb_models <- map(
  delivery_types,
  function(type) {
    
    # 1. Filter and drop unused factor levels
    dat <- dta_prev_unb %>%
      filter(disease == type) %>%
      droplevels()
    
    # 2. Check minimum sample size threshold (e.g., N < 10 is too risky for complex INLA models)
    if (nrow(dat) < 5) {
      message("Skipping ", type, ": Sample size too small (N = ", nrow(dat), ").")
      return(NULL)
    }
    
    # 3. Check that all predictors in the formula have at least 2 levels in this subset
    predictor_vars <- setdiff(all.vars(formula_full_prev_unb), all.vars(formula_full_prev_unb)[1])
    available_preds <- intersect(predictor_vars, names(dat))
    
    has_valid_levels <- all(sapply(dat[available_preds], function(col) {
      if (is.factor(col) || is.character(col)) {
        return(n_distinct(col) >= 2)
      }
      return(TRUE)
    }))
    
    if (!has_valid_levels) {
      message("Skipping ", type, ": One or more predictors have fewer than 2 levels in this subset.")
      return(NULL)
    }
    
    message("Fitting INLA model for: ", type, " (N = ", nrow(dat), ")")
    
    tryCatch({
      fit <- inla(
        formula_full_prev_unb,
        family = "nbinomial",
        data = dat,
        offset = log_pop,
        control.fixed = list(
          mean = 0,
          prec = 0.0001,
          mean.intercept = 0,
          prec.intercept = 0.0001
        ),
        control.predictor = list(compute = TRUE),
        control.compute = list(
          dic = TRUE,
          waic = TRUE,
          cpo = TRUE,
          config = TRUE
        )
      )
      
      samples <- inla.posterior.sample(5000, fit)
      
      fitted_samples <- sapply(
        samples,
        function(s) {
          s$latent[grep("^Predictor", rownames(s$latent)), 1]
        }
      )
      
      cases_samples <- exp(fitted_samples)
      
      if ("dw" %in% names(dat)) {
        dw_vec <- dat$dw
      } else {
        dw_vec <- rep(1, nrow(dat))
      }
      
      weighted_cases_samples <- sweep(cases_samples, MARGIN = 1, dw_vec, `*`)
      
      list(
        delivery_type = type,
        data = dat,
        model = fit,
        posterior_samples = samples,
        fitted_samples = fitted_samples,
        cases_samples = cases_samples,
        weighted_cases_samples = weighted_cases_samples
      )
      
    }, error = function(e) {
      message("INLA failed for ", type, ": ", e$message)
      NULL
    })
  }
)


# Name each model
names(unb_models) <- delivery_types

# EXTRACTING POSTERIO ESTIMATES
posterior_results_unb <- map_dfr(
  unb_models,
  function(x) {
    # Skip if the model failed or was skipped
    if (is.null(x)) return(NULL) 
    
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      ungroup() %>%  # <-- Removes any pre-existing group structure
      mutate(
        type = x$disease,
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)
posterior_results_unb_1<- posterior_results_unb %>% 
  rename(observed_morbidity = cases, adjusted_morbidity = cases_adjusted, 
         estimated_morbidity = posterior_mean,
         estimated_morbidity_lower = lower_95,
         estimated_morbidity_upper = upper_95) %>%
  mutate(YLD = estimated_morbidity*dw, YLD_lower = estimated_morbidity_lower*dw,
         YLD_upper = estimated_morbidity_upper*dw)
  
posterior_results_unb_1 %>% group_by(disease) %>% summarise(v = sum(estimated_morbidity))


delivery_types <- unique(dta_mort_unb$disease)

# Corrected Model Formula
formula_full_mort_unb <- adjusted_mortality ~ age_group + year_factor +   
  f(keph_idx, model = "iid", 
    hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, model = "bym2", graph = "county.adj", 
    hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )

set.seed(24)
unb_models_mort <- map(
  delivery_types,
  function(type) {
    
    # 1. Filter using the correct column 'disease' and ungroup
    dat <- dta_mort_unb %>%
      filter(disease == type) %>%
      ungroup() %>%
      droplevels()
    
    # 2. Check minimum sample size threshold
    if (nrow(dat) < 5) {
      message("Skipping ", type, ": Sample size too small (N = ", nrow(dat), ").")
      return(NULL)
    }
    
    message("Fitting INLA mortality model for: ", type, " (N = ", nrow(dat), ")")
    
    tryCatch({
      # 3. Fit INLA model
      fit <- inla(
        formula_full_mort_unb,
        family = "nbinomial",
        data = dat,
        offset = log_pop,
        control.fixed = list(
          mean = 0,
          prec = 0.0001,
          mean.intercept = 0,
          prec.intercept = 0.0001
        ),
        control.predictor = list(compute = TRUE),
        control.compute = list(
          dic = TRUE,
          waic = TRUE,
          cpo = TRUE,
          config = TRUE
        )
      )
      
      # 4. Posterior sampling
      samples <- inla.posterior.sample(5000, fit)
      
      # 5. Extract posterior samples of fitted predictor
      fitted_samples <- sapply(
        samples,
        function(s) {
          s$latent[grep("^Predictor", rownames(s$latent)), 1]
        }
      )
      
      # Convert from log scale to count scale
      cases_samples <- exp(fitted_samples)
      
      list(
        disease = type,
        data = dat,
        model = fit,
        posterior_samples = samples,
        fitted_samples = fitted_samples,
        cases_samples = cases_samples
      )
      
    }, error = function(e) {
      message("INLA failed for ", type, ": ", e$message)
      NULL
    })
  }
)

# Name each model element safely
names(unb_models_mort) <- delivery_types

posterior_results_mort_unb <- map_dfr(
  unb_models_mort,
  function(x) {
    
    # Skip if this model fit failed and returned NULL
    if (is.null(x)) {
      return(NULL)
    }
    
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      ungroup() %>%  # Ensure data is ungrouped to avoid size mismatch errors
      mutate(
        type = x$disease, # Matches what was stored in the model list
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)
Hposterior_results_mort_unb_1<- posterior_results_mort_unb %>% 
  rename(observed_mortality = deaths, estimated_mortality = posterior_mean, estimated_mortality_lower = lower_95,
         estimated_mortality_upper = upper_95) %>%
  mutate(YLL = estimated_mortality*life_expectancy, YLL_lower = estimated_mortality_lower*life_expectancy,
         YLL_upper = estimated_mortality_upper*life_expectancy)


# Join the aggregated prevalence and mortality dataframes seamlessly
results_unb_final <- posterior_results_unb_1 %>% 
  select(-c(keph_level_code, keph_idx, log_pop)) %>% 
  full_join(posterior_results_mort_unb_1 %>% 
              select(-c(keph_level_code, keph_idx, log_pop)), 
            by = c("idx", "county", "year", "age_group", "year_factor")) %>%
  inner_join(county %>% select(county, idx), by = c("county","idx") )%>% 
  mutate(
    
    # Replace any leftover NAs from unmatched full join rows with 0
    across(c(observed_morbidity, adjusted_morbidity, estimated_morbidity, estimated_morbidity_lower, estimated_morbidity_upper,
             observed_mortality, adjusted_mortality, estimated_mortality, estimated_mortality_lower, estimated_mortality_upper), 
           ~ replace_na(., 0))) %>%
  mutate(population = coalesce(population.x, population.y),
         disease = coalesce(disease.x, disease.y),
         life_expectancy = coalesce(life_expectancy.x, life_expectancy.y)) %>%
  select(-c(population.x, population.y, disease.x, disease.y, life_expectancy.x, life_expectancy.y))


intervention_idd<- tibble(intervention_id = c("INTERV-RMNCAH-2026-04-0005"),intervention_name = "Delivery Tariff Revision and Unbundling of Labour Monitoring from Delivery")
results_unb_final_1 <- results_unb_final %>%  cross_join(intervention_idd) %>% relocate(intervention_id, intervention_name)

county_unb<- results_unb_final_1 %>%
  rename(morbidity_estimated = estimated_morbidity,
         morbidity_estimated_lower = estimated_morbidity_lower,
         morbidity_estimated_upper = estimated_morbidity_upper,
         
         mortality_estimated = estimated_mortality,
         mortality_estimated_lower = estimated_mortality_lower,
         mortality_estimated_upper = estimated_mortality_upper,
         
         YLD_estimated = YLD,
         YLD_estimated_lower = YLD_lower,
         YLD_estimated_upper = YLD_upper,
         
         YLL_estimated = YLL,
         YLL_estimated_lower = YLL_lower,
         YLL_estimated_upper = YLL_upper
         
  ) %>%
  
  mutate(estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
         estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
         estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
         
         estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
         estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
         estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
         
         YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
         YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
         YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
         
         
         YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
         YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
         YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
         
         
         DALYs_estimated = YLL_estimated + YLD_estimated,
         DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
         DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
         
         
         DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
         DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
         DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0),
         
         cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100) %>%
  
  # --- REARRANGE ALL 72 UNIQUE VARIABLES INTO LOGICAL GROUPS ---
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, year, age_group, population, life_expectancy,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper) %>%
  
  mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


overall_county_summary_unb<-results_unb_final_1 %>%
  group_by(intervention_id, intervention_name,county, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))




# By all groups
national_unb_dta<- results_unb_final_1 %>%
  group_by(intervention_id, intervention_name,year, age_group, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K  = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K  = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name, year, age_group, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


# national by year
national_unb_by_year<- results_unb_final_1 %>%
  group_by(intervention_id, intervention_name,year, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name, year, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


# National Summary from 2022 to 2025
overall_summary_unb<- results_unb_final_1 %>% 
  group_by(intervention_id, intervention_name, disease) %>%
  summarise(
    population = sum(population, na.rm = TRUE) / 4,
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE) / 4,
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE) / 4,
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE) / 4,
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE) / 4,
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE) / 4,
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE) / 4,
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE) / 4,
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE) / 4,
    
    cfr_estimated = (mortality_estimated / morbidity_estimated) * 100,
    
    YLL_estimated       = sum(YLL, na.rm = TRUE) / 4,
    YLL_estimated_lower = sum(YLL_lower, na.rm = TRUE) / 4,
    YLL_estimated_upper = sum(YLL_upper, na.rm = TRUE) / 4,
    
    YLD_estimated       = sum(YLD, na.rm = TRUE) / 4,
    YLD_estimated_lower = sum(YLD_lower, na.rm = TRUE) / 4,
    YLD_estimated_upper = sum(YLD_upper, na.rm = TRUE) / 4,
    
    DALYs_estimated       = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>%
  mutate(
    estimated_prevalence_per_100K         = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K        = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K        = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    YLL_estimated_per_100K        = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K        = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)
  ) %>%
  select(
    intervention_id, intervention_name, population,disease,
    observed_morbidity, 
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    observed_mortality, 
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    cfr_estimated,
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>%
  mutate(
    `morbidity_estimated (95% CI)` = paste0(
      round(morbidity_estimated, 2), " (",
      round(morbidity_estimated_lower, 2), "–",
      round(morbidity_estimated_upper, 2), ")"
    ),
    `mortality_estimated (95% CI)` = paste0(
      round(mortality_estimated, 2), " (",
      round(mortality_estimated_lower, 2), "–",
      round(mortality_estimated_upper, 2), ")"
    ),
    `estimated_prevalence_per_100K (95% CI)` = paste0(
      round(estimated_prevalence_per_100K, 2), " (",
      round(estimated_prevalence_per_100K_lower, 2), "–",
      round(estimated_prevalence_per_100K_upper, 2), ")"
    ),
    `estimated_mortality_per_100K (95% CI)` = paste0(
      round(estimated_mortality_per_100K, 2), " (",
      round(estimated_mortality_per_100K_lower, 2), "–",
      round(estimated_mortality_per_100K_upper, 2), ")"
    ),
    `YLD_estimated (95% CI)` = paste0(
      round(YLD_estimated, 2), " (",
      round(YLD_estimated_lower, 2), "–",
      round(YLD_estimated_upper, 2), ")"
    ),
    `YLD_estimated_per_100K (95% CI)` = paste0(
      round(YLD_estimated_per_100K, 2), " (",
      round(YLD_estimated_per_100K_lower, 2), "–",
      round(YLD_estimated_per_100K_upper, 2), ")"
    ),
    `YLL_estimated (95% CI)` = paste0(
      round(YLL_estimated, 2), " (",
      round(YLL_estimated_lower, 2), "–",
      round(YLL_estimated_upper, 2), ")"
    ),
    `YLL_estimated_per_100K (95% CI)` = paste0(
      round(YLL_estimated_per_100K, 2), " (",
      round(YLL_estimated_per_100K_lower, 2), "–",
      round(YLL_estimated_per_100K_upper, 2), ")"
    ),
    `DALYs_estimated (95% CI)` = paste0(
      round(DALYs_estimated, 2), " (",
      round(DALYs_estimated_lower, 2), "–",
      round(DALYs_estimated_upper, 2), ")"
    ),
    `DALYs_estimated_per_100K (95% CI)` = paste0(
      round(DALYs_estimated_per_100K, 2), " (",
      round(DALYs_estimated_per_100K_lower, 2), "–",
      round(DALYs_estimated_per_100K_upper, 2), ")"
    )
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))




# Make sure you are using complete_deliveries, not complete
export_list_unbundling <- list(
  "Complete Summary" = as.data.frame(county_unb),
  "County Summary"   = as.data.frame(overall_county_summary_unb),
  "Annual Summary"   = as.data.frame(national_unb_by_year),
  #"Total Annual Summary" = as.data.frame(overall_summary_unb),
  "Overall" = overall_summary_unb)

openxlsx::write.xlsx(
  export_list_unbundling, 
  file = file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-RMNCAH-2026-04-0005_unbundling_ bayesian.xlsx"), 
  overwrite = TRUE,
  asTable = TRUE,                  
  tableStyle = "TableStyleMedium2", 
  colWidths = "auto"               
)
openxlsx::openXL(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-RMNCAH-2026-04-0005_unbundling_ bayesian.xlsx"))



# MATERNAL COMPLICATIONS DATA 
# INTERV-RMNCAH-2026-04-0006 : Maternal Complication Management - Blood Transfusion, PPH, Pre-eclampsia/Eclampsia, Sepsis
df1<- df %>% filter(year %in% c(2022,2023,2024,2025)) %>%  
  dplyr::select(county, keph_level_code, year, age_years, final_code, m_mc_co_d_reporting_mode,
                gender,age_group, level1, level2, level3, level4, level5,level6) %>%  
  mutate(year_factor = factor(as.numeric(year))) %>% mutate(county = str_remove(county, " County")) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga")) %>%
  mutate(county = str_remove(county, " County"))

maternal_complications<- df1 %>% 
  filter(year %in% c(2022,2023,2024,2025))  %>% filter(str_detect(final_code, "ja43|ja24|ja25|jb40.0")) %>%
  mutate(dw = case_when(str_detect(final_code,'ja43') ~ 0.324,
                        str_detect(final_code, 'ja24') ~ 0.051,
                        str_detect(final_code, 'ja25') ~ 0.553,
                        str_detect(final_code, 'jb40.0') ~ 0.324)) %>% 
    mutate(disease = case_when(str_detect(final_code, "ja43")~ "Postpartum haemorrhage",
                                   str_detect(final_code, "ja24")~ "Pre-eclampsia",
                                   str_detect(final_code, "ja25")~ "Eclampsia",
                                   str_detect(final_code, "jb40.0") ~ "Puerperal Sepsis")) %>%
  filter(gender %in% "female" & between(age_years, 15, 49)) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga"))

# count summary 
county_summary_complic<- maternal_complications %>% group_by(county, year, age_group, disease, keph_level_code) %>% 
  filter(m_mc_co_d_reporting_mode == "Morbidity") %>%
  summarise(complications = n(), dw = first(dw)) %>% 
  left_join(df1 %>% filter(level3=="Delivery" | str_detect(final_code, "ja43|ja24|ja25|jb40.0")) %>%
              group_by(county, year) %>% summarise(tracker_deliveries_by_county = n())) 

county_summary_complic_mort<- maternal_complications %>% group_by(county, year, age_group, disease, keph_level_code) %>% 
  filter(m_mc_co_d_reporting_mode == "Mortality") %>%
  summarise(complications = n(), dw = first(dw)) %>% 
  left_join(df1 %>% filter(level3=="Delivery" | str_detect(final_code, "ja43|ja24|ja25|jb40.0")) %>%
              group_by(county, year) %>% summarise(tracker_deliveries_by_county = n()))

              

# KHIS aggregate data
khis_deliveries<- read.csv(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/skilled deliveries (1).csv")) %>% 
  janitor::clean_names() %>% select(county, year, total_deliveries) %>% mutate(county = str_remove(county, " County")) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga")) %>%
  mutate(county = str_remove(county, " County"))


# life expectancy
life_expectancy_dta<- readxl::read_excel(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Life_Expenctancy (1).xlsx")) %>%
  filter(year %in% c(2022,2023,2024,2025)) %>%  distinct(county, gender, age_group, year, .keep_all = T) %>%
  mutate(age_group = trimws(age_group), age_group = as.character(age_group)) %>%
  filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>% 
  filter(gender == 'female') %>% mutate(county = str_remove(county, " County")) %>%
  mutate(county = recode(county, "Murang'a" = "Muranga"))

# reading shape files
county <- st_read(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/shape files/kenya_admin1_sf.shp")) %>% rename(county = NAME_1) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga")) %>%
  mutate(county = str_remove(county, " County"))

# create adjacency
library(spdep)
library(INLA)
library(tmap)

nb <- poly2nb(county)
nb2INLA("county.adj", nb)
lw <- nb2listw(nb)
county$idx <- 1:nrow(county)

# clean data
dta_clean_compli_prev<- county %>% st_drop_geometry() %>% select(county, idx)  %>% 
  left_join(county_summary_complic, by = "county")

dta_clean_compli_prev_mort<- county %>% st_drop_geometry() %>% select(county, idx)  %>% 
  left_join(county_summary_complic_mort, by = "county")


life_expectancy_unique <- life_expectancy_dta %>%  group_by(county, year, age_group) %>%
  summarise(population = first(population), life_expectancy = first(life_expectancy), .groups = "drop")

dta_compli_prev<-  dta_clean_compli_prev %>% 
  left_join(khis_deliveries, by = c("county","year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
  mutate(cases_adjusted = round((complications / tracker_deliveries_by_county) * total_deliveries)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted,disease,
         population, life_expectancy, dw) %>% 
  mutate(log_pop = log(population)) %>% 
  mutate(year_factor = as.factor(year))

dta_compli_prev$keph_idx<- as.numeric(as.factor(dta_compli_prev$keph_level_code))

dta_compli_mort<-  dta_clean_compli_prev_mort %>% 
  left_join(khis_deliveries, by = c("county","year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
  mutate(cases_adjusted = round((complications / tracker_deliveries_by_county) * total_deliveries)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted, disease,
         population, life_expectancy, dw) %>% 
  mutate(log_pop = log(population))  %>%
  mutate(year_factor = as.factor(year))
dta_compli_mort$keph_idx<- as.numeric(as.factor(dta_compli_mort$keph_level_code))


# fitting the prevalence by complication type
delivery_types <- unique(dta_compli_prev$disease)

# Model formula
formula_full_prev_comp<- cases_adjusted ~ age_group + year_factor +
  f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +
  f(idx,group = keph_idx, control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", hyper = list(
      prec = list(prior = "pc.prec",param = c(0.75, 0.01)), phi = list(prior = "pc", param = c(0.5, 0.5)))) 


set.seed(23)

# Fit model + posterior sampling for each delivery type
comp_models <- map(
  delivery_types,
  function(type) {
    
    # Filter one delivery category
    dat <- dta_compli_prev %>%
      filter(disease == type)
    
    # Fit INLA model
    fit <- inla(
      formula_full_prev_comp,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    # Multiply cases samples by the disability weight (dw) for each row
    # sweep() multiplies row-wise: MARGIN = 1 specifies rows, dat$dw is the vector

    list(
      delivery_type = type,
      data = dat,
      model = fit,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples_dw = cases_samples
      
    )
  }
)

# Name each model
names(comp_models) <- delivery_types

# EXTRACTING POSTERIO ESTIMATES
posterior_results_comp <- map_dfr(
  comp_models,
  function(x) {
    
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$disease,
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)

posterior_results_comp_1<- posterior_results_comp %>%  
  rename(observed_morbidity = cases, adjusted_morbidity  = cases_adjusted, estimated_morbidity = posterior_mean, 
         estimated_morbidity_lower = lower_95, estimated_morbidity_upper = upper_95) %>%
  mutate(YLD = estimated_morbidity*dw, YLD_lower = estimated_morbidity_lower*dw, YLD_upper = estimated_morbidity_upper*dw)


# estimating mortality
delivery_types <- unique(dta_compli_mort$disease)

# Corrected Model Formula
formula_full_mort_comp <- cases_adjusted ~ age_group + year_factor +   
  f(keph_idx, model = "iid", 
    hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, group = keph_idx, 
    control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", 
    hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )

set.seed(24)
comp_models_mort <- map(
  delivery_types,
  function(type) {
    
    # Filter one category and remove rows with missing year or log_pop
    dat <- dta_compli_mort %>% 
      filter(!is.na(year), disease == type)
    
    # Check if data is empty and skip if necessary
    if (nrow(dat) == 0) {
      warning(paste("Skipping category:", type, "because it contains 0 rows."))
      return(NULL)
    }
    
    # Fit INLA model (ensure you are using formula_full_mort_comp here)
    fit <- inla(
      formula_full_mort_comp,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    # Multiply by life expectancy if needed (using sweep like before)
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Remove any NULL elements resulting from empty categories
comp_models_mort <- compact(comp_models_mort)

# EXTRACTING POSTERIO ESTIMATES
posterior_results_mort_comp <- map_dfr(
  comp_models_mort,
  function(x) {
    
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$disease,
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)

posterior_results_comp_mort_1<- posterior_results_mort_comp %>% 
  rename(observed_mortality = cases, adjusted_mortality = cases_adjusted, 
         estimated_mortality = posterior_mean, 
         estimated_mortality_lower = lower_95,
         estimated_mortality_upper = upper_95) %>%
  mutate(YLL = estimated_mortality*life_expectancy, YLL_lower = estimated_mortality_lower*life_expectancy,
         YLL_upper = estimated_mortality_upper*life_expectancy)

# Join the aggregated prevalence and mortality dataframes seamlessly
results_comp_final <- posterior_results_comp_1  %>% select(-c(keph_level_code, dw, idx, keph_idx, log_pop)) %>%
  full_join(posterior_results_comp_mort_1 %>% select(-c(keph_level_code, keph_idx, dw, idx, log_pop)),
            by = c("county", "year", "year_factor", "age_group")) %>%
  mutate(
    
    # Replace any leftover NAs from unmatched full join rows with 0
    across(c(observed_morbidity, adjusted_morbidity, estimated_morbidity, estimated_morbidity_lower, estimated_morbidity_upper,
             observed_mortality, adjusted_mortality, estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
             YLD, YLD_lower, YLD_upper, YLL, YLL_lower, YLL_upper), 
           ~ replace_na(., 0))) %>%
  mutate(population = coalesce(population.x, population.y),
         life_expectancy = coalesce(life_expectancy.x, life_expectancy.y),
         disease = coalesce(disease.x, disease.y)) %>%
  select(-c(population.x, population.y, life_expectancy.x, life_expectancy.y, disease.x, disease.y))


intervention_idd<- tibble(intervention_id = "INTERV-RMNCAH-2026-04-0006", intervention_name = "Maternal Complication Management – Blood Transfusion, PPH, Pre-eclampsia/Eclampsia, Sepsis")

results_comp_final_1 <- results_comp_final %>%  cross_join(intervention_idd) %>% relocate(intervention_id, intervention_name)


# summaries
# county by all groups
county_comp<- results_comp_final_1 %>%
  rename(morbidity_estimated = estimated_morbidity,
         morbidity_estimated_lower = estimated_morbidity_lower,
         morbidity_estimated_upper = estimated_morbidity_upper,
         
         mortality_estimated = estimated_mortality,
         mortality_estimated_lower = estimated_mortality_lower,
         mortality_estimated_upper = estimated_mortality_upper,
         
         YLD_estimated = YLD,
         YLD_estimated_lower = YLD_lower,
         YLD_estimated_upper = YLD_upper,
         
         YLL_estimated = YLL,
         YLL_estimated_lower = YLL_lower,
         YLL_estimated_upper = YLL_upper
         
  ) %>%
  
  mutate(estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
         estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
         estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
         
         estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
         estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
         estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
         
         YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
         YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
         YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
         
         
         YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
         YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
         YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
         
         
         DALYs_estimated = YLL_estimated + YLD_estimated,
         DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
         DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
         
         
         DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
         DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
         DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0),
         
         cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100) %>%
  
  # --- REARRANGE ALL 72 UNIQUE VARIABLES INTO LOGICAL GROUPS ---
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, year, age_group, population, life_expectancy,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper) %>%
  
  mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


overall_county_summary_comp<-results_comp_final_1 %>%
  group_by(intervention_id, intervention_name,county, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))




# By all groups
national_comp_dta<- results_comp_final_1 %>%
  group_by(intervention_id, intervention_name,year, age_group, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K  = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K  = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name, year, age_group, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


# national by year
national_comp_by_year<- results_comp_final_1 %>%
  group_by(intervention_id, intervention_name,year, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name, year, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


# National Summary from 2022 to 2025
overall_summary_comp<- results_comp_final_1 %>% 
  group_by(intervention_id, intervention_name, disease) %>%
  summarise(
    population = sum(population, na.rm = TRUE) / 4,
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE) / 4,
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE) / 4,
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE) / 4,
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE) / 4,
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE) / 4,
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE) / 4,
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE) / 4,
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE) / 4,
    
    cfr_estimated = (mortality_estimated / morbidity_estimated) * 100,
    
    YLL_estimated       = sum(YLL, na.rm = TRUE) / 4,
    YLL_estimated_lower = sum(YLL_lower, na.rm = TRUE) / 4,
    YLL_estimated_upper = sum(YLL_upper, na.rm = TRUE) / 4,
    
    YLD_estimated       = sum(YLD, na.rm = TRUE) / 4,
    YLD_estimated_lower = sum(YLD_lower, na.rm = TRUE) / 4,
    YLD_estimated_upper = sum(YLD_upper, na.rm = TRUE) / 4,
    
    DALYs_estimated       = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>%
  mutate(
    estimated_prevalence_per_100K         = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K        = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K        = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    YLL_estimated_per_100K        = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K        = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)
  ) %>%
  select(
    intervention_id, intervention_name, population,disease,
    observed_morbidity, 
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    observed_mortality, 
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    cfr_estimated,
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>%
  mutate(
    `morbidity_estimated (95% CI)` = paste0(
      round(morbidity_estimated, 2), " (",
      round(morbidity_estimated_lower, 2), "–",
      round(morbidity_estimated_upper, 2), ")"
    ),
    `mortality_estimated (95% CI)` = paste0(
      round(mortality_estimated, 2), " (",
      round(mortality_estimated_lower, 2), "–",
      round(mortality_estimated_upper, 2), ")"
    ),
    `estimated_prevalence_per_100K (95% CI)` = paste0(
      round(estimated_prevalence_per_100K, 2), " (",
      round(estimated_prevalence_per_100K_lower, 2), "–",
      round(estimated_prevalence_per_100K_upper, 2), ")"
    ),
    `estimated_mortality_per_100K (95% CI)` = paste0(
      round(estimated_mortality_per_100K, 2), " (",
      round(estimated_mortality_per_100K_lower, 2), "–",
      round(estimated_mortality_per_100K_upper, 2), ")"
    ),
    `YLD_estimated (95% CI)` = paste0(
      round(YLD_estimated, 2), " (",
      round(YLD_estimated_lower, 2), "–",
      round(YLD_estimated_upper, 2), ")"
    ),
    `YLD_estimated_per_100K (95% CI)` = paste0(
      round(YLD_estimated_per_100K, 2), " (",
      round(YLD_estimated_per_100K_lower, 2), "–",
      round(YLD_estimated_per_100K_upper, 2), ")"
    ),
    `YLL_estimated (95% CI)` = paste0(
      round(YLL_estimated, 2), " (",
      round(YLL_estimated_lower, 2), "–",
      round(YLL_estimated_upper, 2), ")"
    ),
    `YLL_estimated_per_100K (95% CI)` = paste0(
      round(YLL_estimated_per_100K, 2), " (",
      round(YLL_estimated_per_100K_lower, 2), "–",
      round(YLL_estimated_per_100K_upper, 2), ")"
    ),
    `DALYs_estimated (95% CI)` = paste0(
      round(DALYs_estimated, 2), " (",
      round(DALYs_estimated_lower, 2), "–",
      round(DALYs_estimated_upper, 2), ")"
    ),
    `DALYs_estimated_per_100K (95% CI)` = paste0(
      round(DALYs_estimated_per_100K, 2), " (",
      round(DALYs_estimated_per_100K_lower, 2), "–",
      round(DALYs_estimated_per_100K_upper, 2), ")"
    )
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



metadata_comp_params <- data.frame(
  Metric_Parameter = c(
    "Metadata Schema Version",
    "Primary Data Source",
    "Analysis Time Scope",
    "Matternal Complications Prevalence Model",
    "Matternal Complications Mortality Model",
    "Matternal Complications Prev Prior (U)",
    "Matternal ComplicationsMort Prior (U)",
    "Spatial Mixing Parameter (phi)",
    "Disability Weight (DW)"
  ),
  Configured_Setting = c(
    "9.0",
    "KHIS Tracker (Kenya Health Information System)",
    "2022 - 2025",
    "Negative Binomial (INLA: nbinomial)",
    "Negative Binomial (INLA: nbinomial)",
    "0.74 (95 % CI 0.61, 0.93)",                           # Empirical U calculated from your prevalence data
    "1.07 (95 % CI 0.89, 1.34)",                           # Empirical U calculated from your mortality data
    "c(0.5, 0.5)",                    # Configured setting for mixing parameter phi
    "DW"                           # Specific DW used for Matternal Complications YLD
  ),
  Analytical_Context = c(
    "Current production configuration version mapping standard spatial cohorts.",
    "Direct administrative facility-level tracking data framework.",
    "Annual historic evaluation blocks.",
    "Applied to overdispersed case counts where variance > mean.",
    "Applied to overdispersed mortality counts where variance > mean.",
    "Empirical PC prior threshold derived from unstructured variance models (sd_log_smr_comp).",
    "Empirical PC prior threshold derived from unstructured baseline deaths (sd_log_smr_comp_mort).",
    "Penalized Complexity (PC) prior for the BYM2 mixing parameter, assigning a 50% probability that the spatial random effect explains more than 50% of the field variance.",
    "Standard global weight anchor utilized to compute Years Lived with Disability (YLD) for meningitis interventions."
  )
)

data_dictionary_comp <- data.frame(
  Output_Field_Name = c(
    "county", "year", "age_group", "gender", "cases", "estimated_cases", 
    "estimated_prevalence_rate_per_100000", "mortality", "estimated_mortality", 
    "estimated_mortality_rate_per_100000", "YLD", "YLL", "DALYs", "Matternal Complications Codes"
  ),
  
  Data_Type = c(
    "Character", "Numeric", "Character", "Character", "Numeric", "Numeric", 
    "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Regex Match"
  ),
  
  Operational_Logic = c(
    "Kenya Administrative Level 1 names, harmonized to shapefile boundaries.",
    "Calendar year of primary patient interaction entry.",
    "5-year cohort bins generated from age_years using custom breaks.",
    "Patient demographic classification filtered to standard biological strata.",
    "Summed raw count of records indicating explicit interventions from Morbidity mode.",
    "Posterior mean of predicted cases generated from 5,000 INLA model simulations.",
    "Calculated prevalence rate per 100,000 utilizing aggregated population anchors.",
    "Summed raw count of reported clinical facility mortalities.",
    "Posterior mean of predicted deaths generated from 5,000 INLA model simulations.",
    "Calculated mortality rate per 100,000 utilizing aggregated population anchors.",
    "Years Lived with Disability total burden count.",
    "Years of Life Lost computed endpoint based on life expectancy anchors.",
    "Disability-estimated Life Years total burden count (YLD + YLL).",
    "ICD11 / procedural tracking codes mapping to knee and hip replacement filter criteria."
  ),
  
  Code_Alignment = c(
    "Recoded: 'Brimaxa Hospital Limited' -> 'Busia', 'Tenri' -> 'Embu'.",
    "Filtered range: 2022, 2023, 2024, 2025",
    "Intervals: 0-1, 1-4, 5-9 ... up to 80+",
    "Excluded: 'intersex', 'Unknown'",
    "Direct n() grouping from Morbidity reporting mode.",
    "exp(Linear Predictor) integration via inla.posterior.sample()",
    "(estimated_cases / population) * 100000",
    "Direct n() grouping from Mortality reporting mode.",
    "exp(Linear Predictor) integration via inla.posterior.sample()",
    "(estimated_mortality / population) * 100000",
    "Calculated sum: cases * 0.194",
    "Calculated sum: mort_samples_risk * life_expectancy",
    "Calculated sum: YLD + YLL",
    "ja43|ja24|ja25|jb40"
  )
)
# Bundle sheets together using your generated data frames
export_list_comp <- list(
  "Model Parameters"   = metadata_comp_params,
  "Descriptions" = data_dictionary_comp,
  "Complete_maternal_complications" = county_comp,
  "National_maternal_complications" = national_comp_dta,
  "Annual_maternal_complications" = national_comp_by_year,
  "Overall Summary" = overall_summary_comp)


# Write out to targeted Meningitis Excel File Pathway
openxlsx::write.xlsx(
  export_list_comp, 
  file = file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-RMNCAH-2026-04-0006_maternal_complications bayesian_1.xlsx"), 
  overwrite = TRUE,
  asTable = TRUE,                  
  tableStyle = "TableStyleMedium2", 
  colWidths = "auto")

# Execute pipeline confirmation launch
openxlsx::openXL(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-RMNCAH-2026-04-0006_maternal_complications bayesian_1.xlsx"))


#################################################################################
## High-Risk Antenatal Mothers - Level 4 - 6 Facilities Package
################################################################################
df1<- df %>% filter(year %in% c(2022,2023,2024,2025)) %>%  
  dplyr::select(county, keph_level_code, year, age_years, final_code, m_mc_co_d_reporting_mode,
                gender,age_group, level1, level2, level3, level4, level5,level6) %>%   mutate(year_factor = factor(as.numeric(year))) %>%
  mutate(county = str_remove(county, " County")) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county)) 


maternal_risk <- df1 %>% 
  filter(level3 == "Delivery" | str_detect(final_code, "ka00\\.y|jb44\\.3|ja20\\.1|ja20\\.3|ja63|ja23|ja24|ja21|ja8b|ka02\\.0|ja8a\\.2|ja8c|jb08\\.3|ja89\\.3|ga15\\.6|ja61\\.3")) %>%
  filter(year %in% c(2022, 2023, 2024, 2025)) %>% 
  mutate(
    dw = case_when(
      str_detect(final_code, 'ka00\\.y') ~ 0.049,
      str_detect(final_code, "jb44\\.3") ~ 0.049,
      str_detect(final_code, "ja20\\.1") ~ 0.133,
      str_detect(final_code, "ja20\\.3") ~ 0.133,  # <-- Added missing comma here!
      str_detect(final_code, 'ja63')    ~ 0.049,
      str_detect(final_code, 'ja21')    ~ 0.176,
      str_detect(final_code, 'ja24')    ~ 0.176,
      str_detect(final_code, 'ja23')    ~ 0.058,
      str_detect(final_code, 'ja8b')    ~ 0.051,
      str_detect(final_code, 'ja8a\\.2') ~ 0.655,
      str_detect(final_code, 'ja8c')    ~ 0.655,
      str_detect(final_code, 'jb08\\.3') ~ 0.324,
      str_detect(final_code, 'ja89\\.3') ~ 0.114,
      str_detect(final_code, 'ka02\\.0') ~ 0.051,
      str_detect(final_code, "ja61\\.3") ~ 0.133,
      str_detect(final_code, "ga15\\.6") ~ 0.051,
      TRUE ~ NA_real_                     # Added safe fallback
    ),
    disease = case_when(
      str_detect(final_code, "ka00\\.y")          ~ "Congenital maternal heart disease affecting fetus or newborne",
      str_detect(final_code, "jb44\\.3")          ~ "Cardiomyopathy in the puerperium",
      str_detect(final_code, "ja20\\.1|ja20\\.3")  ~ "Pre-existing hypertensive heart disease complicating pregnancy, childbirth or the puerperium",
      str_detect(final_code, "ja63")              ~ "Diabetes mellitus in pregnancy",
      str_detect(final_code, "ja23")              ~ "Gestational hypertension",
      str_detect(final_code, "ja24")              ~ "Pre-eclampsia",
      str_detect(final_code, "ja21")              ~ "Pre-eclampsia superimposed on chronic hypertension",
      str_detect(final_code, "ja8b")              ~ "Maternal care related to placenta praevia or low lying placenta",
      str_detect(final_code, "ka02\\.0")          ~ "Fetus or newborn affected by placenta praevia",
      str_detect(final_code, "ja8a\\.2")          ~ "Morbidly adherent placenta",
      str_detect(final_code, "ja8c")              ~ "Maternal care related to premature separation of placenta",
      str_detect(final_code, "jb08\\.3")          ~ "Labour or delivery complicated by vasa praevia",
      str_detect(final_code, "ja89\\.3")          ~ "Preterm premature rupture of membranes",
      str_detect(final_code, "ja61\\.3")          ~ "Deep phlebothrombosis in pregnancy",
      TRUE ~ NA_character_                        # Added safe fallback
    )
  ) %>% 
  filter(gender %in% "female" & between(age_years, 15, 49))

# count summary 
county_summary_highrisk<- maternal_risk %>% group_by(county, year, age_group, disease, keph_level_code) %>% 
  filter(m_mc_co_d_reporting_mode == "Morbidity") %>%
  summarise(complications = n(), dw = first(dw)) %>% 
  left_join(df1 %>% filter(level3=="Delivery" | str_detect(final_code, "ka00.y|jb44.3|ja20.1|ja20.3|ja63|ja23|ja24|ja21|ja8b|ka02.0|ja8a.2|ja8c|jb08.3|ja89.3|ga15.6|ja61.3")) %>%
              group_by(county, year) %>% summarise(tracker_deliveries_by_county = n())) 

county_summary_highrisk_mort<- maternal_risk %>% group_by(county, year, age_group, disease, keph_level_code) %>% 
  filter(m_mc_co_d_reporting_mode == "Mortality") %>%
  summarise(complications = n(), dw = first(dw)) %>% 
  left_join(df1 %>% filter(level3=="Delivery" | str_detect(final_code, "ka00.y|jb44.3|ja20.1|ja20.3|ja63|ja23|ja24|ja21|ja8b|ka02.0|ja8a.2|ja8c|jb08.3|ja89.3|ga15.6|ja61.3")) %>%
              group_by(county, year) %>% summarise(tracker_deliveries_by_county = n()))


# KHIS aggregate data
khis_deliveries<- read.csv(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/skilled deliveries (1).csv")) %>% 
  janitor::clean_names() %>% select(county, year, total_deliveries) %>% mutate(county = str_remove(county, " County")) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county)) %>% 
  filter(year %in% c(2022,2023,2024,2025)) 

# life expectancy
life_expectancy_dta<- readxl::read_excel(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Life_Expenctancy (1).xlsx")) %>%
  filter(year %in% c(2022,2023,2024,2025)) %>%  distinct(county, gender, age_group, year, .keep_all = T) %>%
  mutate(age_group = trimws(age_group), age_group = as.character(age_group)) %>%
  filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>% 
  filter(gender == 'female') %>% mutate(county = str_remove(county, " County")) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county))


# reading shape files
county <- st_read(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/shape files/kenya_admin1_sf.shp")) %>% rename(county = NAME_1) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county)) %>% 
  mutate(county = str_remove(county, " County"))

maternal_risk_1<- maternal_risk %>% mutate(county = as.character(county)) %>%
  select(county, final_code, year, year_factor, gender, age_group, keph_level_code, disease) %>%  mutate(year = as.numeric(year))

# create adjacency
library(spdep)
library(INLA)
library(tmap)
library(purrr)

nb <- poly2nb(county)
nb2INLA("county.adj", nb)
lw <- nb2listw(nb)
county$idx <- 1:nrow(county)

# clean data
dta_clean_highrisk_prev<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_highrisk, by = "county")
dta_clean_compli_prev_mort<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_highrisk_mort, by = "county")


life_expectancy_unique <- life_expectancy_dta %>%  group_by(county, year, age_group) %>%
  summarise(population = first(population), life_expectancy = first(life_expectancy), .groups = "drop")

dta_highrisk_prev<-  dta_clean_highrisk_prev %>% 
  left_join(khis_deliveries, by = c("county","year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
  mutate(cases_adjusted = round((complications / tracker_deliveries_by_county) * total_deliveries)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted,disease,
         population, life_expectancy, dw) %>% mutate(log_pop = log(population)) %>% mutate(year_factor = as.factor(year)) %>%
  filter(!year %in% NA) %>% filter(keph_level_code %in% c(4,5,6))

dta_highrisk_prev$keph_idx<- as.numeric(as.factor(dta_highrisk_prev$keph_level_code)) 

dta_highrisk_mort<-  dta_clean_compli_prev_mort %>% 
  left_join(khis_deliveries, by = c("county","year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
  mutate(cases_adjusted = round((complications / tracker_deliveries_by_county) * total_deliveries)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted, disease,
         population, life_expectancy, dw) %>% 
  mutate(log_pop = log(population))  %>%  mutate(year_factor = as.factor(year)) %>% 
  filter(keph_level_code %in% c(4,5,6))
dta_highrisk_mort$keph_idx<- as.numeric(as.factor(dta_highrisk_mort$keph_level_code))


## Running the models
delivery_types <- unique(dta_highrisk_prev$disease)

# Model formula
formula_full_prev_risk<- cases_adjusted ~ age_group + year_factor +
  f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +
  f(idx,group = keph_idx, control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", hyper = list(
      prec = list(prior = "pc.prec",param = c(0.75, 0.01)), phi = list(prior = "pc", param = c(0.5, 0.5)))) 


## Corrected Model Formula (single + signs)
formula_full_prev_risk <- cases_adjusted ~ age_group + year_factor +   
  f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, group = keph_idx, control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )


set.seed(23)
risk_models_prev <- map(
  delivery_types,
  function(type) {
    
    # Filter one category and remove rows with missing year or log_pop
    dat <- dta_highrisk_prev %>% 
      filter(!is.na(year), disease == type)
    
    # Check if data is empty and skip if necessary
    if (nrow(dat) == 0) {
      warning(paste("Skipping category:", type, "because it contains 0 rows."))
      return(NULL)
    }
    
    # Re-index keph_idx to ensure a clean sequential sequence starting from 1
    # This resolves the group index alignment warnings in INLA
    dat <- dat %>%
      mutate(keph_idx = as.integer(as.factor(keph_idx)))
    
    # Fit INLA model
    fit <- inla(
      formula_full_prev_risk,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Remove any NULL elements
risk_models_prev <- compact(risk_models_prev)

# EXTRACTING POSTERIO ESTIMATES
posterior_results_risk <- map_dfr(
  risk_models_prev,
  function(x) {
    
    # Use cases_samples_dw (or whatever you named the matrix in your list)
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$delivery_type, # Fixed from x$disease
        
        posterior_mean = apply(
          samples,
          1,
          mean,
          na.rm = TRUE # Added na.rm
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025,
          na.rm = TRUE # Added na.rm
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975,
          na.rm = TRUE # Added na.rm
        )
      )
  }
)

posterior_results_risk_1<- posterior_results_risk %>%  
  rename(observed_morbidity = cases, adjusted_morbidity  = cases_adjusted, estimated_morbidity = posterior_mean, 
         estimated_morbidity_lower = lower_95, estimated_morbidity_upper = upper_95) %>%
  mutate(YLD = estimated_morbidity*dw, YLD_lower = estimated_morbidity_lower*dw, YLD_upper = estimated_morbidity_upper*dw)


# estimating mortality
delivery_types <- unique(dta_highrisk_mort$disease)

# Corrected Model Formula
formula_full_mort_risk <- cases_adjusted ~ age_group + year_factor +   
  f(keph_idx, model = "iid", 
    hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, group = keph_idx, 
    control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", 
    hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )

set.seed(24)
risk_models_mort <- map(
  delivery_types,
  function(type) {
    
    # Filter one category and remove rows with missing year or log_pop
    dat <- dta_highrisk_mort %>% 
      filter(!is.na(year), disease == type)
    
    # Check if data is empty and skip if necessary
    if (nrow(dat) == 0) {
      warning(paste("Skipping category:", type, "because it contains 0 rows."))
      return(NULL)
    }
    
    # Re-index keph_idx to ensure a clean sequential sequence starting from 1
    dat <- dat %>%
      mutate(keph_idx = as.integer(as.factor(keph_idx)))
    
    # Check if age_group or year_factor have fewer than 2 levels in this subset
    if (n_distinct(dat$age_group) < 2 || n_distinct(dat$year_factor) < 2) {
      warning(paste("Skipping category:", type, "because age_group or year_factor has < 2 levels."))
      return(NULL)
    }
    
    # Fit INLA model
    fit <- inla(
      formula_full_mort_risk,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Remove any NULL elements
#risk_models_mort <- compact(risk_models_mort)

risk_models_mort <- risk_models_mort %>% 
  discard(is.null)


# EXTRACTING POSTERIO ESTIMATES
posterior_results_mort_risk <- map_dfr(
  risk_models_mort,
  function(x) {
    
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$disease,
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)

posterior_results_risk_mort_1<- posterior_results_mort_risk %>% 
  rename(observed_mortality = cases, adjusted_mortality = cases_adjusted, 
         estimated_mortality = posterior_mean, 
         estimated_mortality_lower = lower_95,
         estimated_mortality_upper = upper_95) %>%
  mutate(YLL = estimated_mortality*life_expectancy, YLL_lower = estimated_mortality_lower*life_expectancy,
         YLL_upper = estimated_mortality_upper*life_expectancy)


# Join the data
results_risk_final <- posterior_results_risk_1  %>% select(-c(keph_level_code, dw, idx, keph_idx, log_pop)) %>%
  full_join(posterior_results_risk_mort_1 %>% select(-c(keph_level_code, keph_idx, dw, idx, log_pop)),
            by = c("county", "year", "year_factor", "age_group")) %>%
  mutate(
    
    # Replace any leftover NAs from unmatched full join rows with 0
    across(c(observed_morbidity, adjusted_morbidity, estimated_morbidity, estimated_morbidity_lower, estimated_morbidity_upper,
             observed_mortality, adjusted_mortality, estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
             YLD, YLD_lower, YLD_upper, YLL, YLL_lower, YLL_upper), 
           ~ replace_na(., 0))) %>%
  mutate(population = coalesce(population.x, population.y),
         life_expectancy = coalesce(life_expectancy.x, life_expectancy.y),
         disease = coalesce(disease.x, disease.y)) %>%
  select(-c(population.x, population.y, life_expectancy.x, life_expectancy.y, disease.x, disease.y))


intervention_idd<- tibble(intervention_id = "INTERV-2026-03-23-0005", intervention_name = "High-Risk Antenatal Mothers - Level 6 Facilities Package")

results_risk_final_1 <- results_risk_final %>%  cross_join(intervention_idd) %>% relocate(intervention_id, intervention_name)

# 

# county by all groups
county_risk<- results_risk_final_1 %>%
  rename(morbidity_estimated = estimated_morbidity,
         morbidity_estimated_lower = estimated_morbidity_lower,
         morbidity_estimated_upper = estimated_morbidity_upper,
         
         mortality_estimated = estimated_mortality,
         mortality_estimated_lower = estimated_mortality_lower,
         mortality_estimated_upper = estimated_mortality_upper,
         
         YLD_estimated = YLD,
         YLD_estimated_lower = YLD_lower,
         YLD_estimated_upper = YLD_upper,
         
         YLL_estimated = YLL,
         YLL_estimated_lower = YLL_lower,
         YLL_estimated_upper = YLL_upper
         
  ) %>%
  
  mutate(estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
         estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
         estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
         
         estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
         estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
         estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
         
         YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
         YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
         YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
         
         
         YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
         YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
         YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
         
         
         DALYs_estimated = YLL_estimated + YLD_estimated,
         DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
         DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
         
         
         DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
         DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
         DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0),
         
         cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100
  ) %>%
  
  # --- REARRANGE ALL 72 UNIQUE VARIABLES INTO LOGICAL GROUPS ---
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, year, age_group, population, life_expectancy,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper) %>%
  
  mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


overall_county_summary_risk<-results_risk_final_1 %>%
  group_by(intervention_id, intervention_name,county, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# By all groups
national_risk_dta<- results_risk_final_1 %>%
  group_by(intervention_id, intervention_name,year, age_group, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K  = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K  = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name, year, age_group, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# national by year
national_risk_by_year<- results_risk_final_1 %>%
  group_by(intervention_id, intervention_name,year, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name, year, population, disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


# National Summary from 2022 to 2025
overall_summary_risk<- results_risk_final_1 %>% 
  group_by(intervention_id, intervention_name, disease) %>%
  summarise(
    population = sum(population, na.rm = TRUE) / 4,
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE) / 4,
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE) / 4,
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE) / 4,
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE) / 4,
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE) / 4,
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE) / 4,
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE) / 4,
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE) / 4,
    
    cfr_estimated = (mortality_estimated / morbidity_estimated) * 100,
    
    YLL_estimated       = sum(YLL, na.rm = TRUE) / 4,
    YLL_estimated_lower = sum(YLL_lower, na.rm = TRUE) / 4,
    YLL_estimated_upper = sum(YLL_upper, na.rm = TRUE) / 4,
    
    YLD_estimated       = sum(YLD, na.rm = TRUE) / 4,
    YLD_estimated_lower = sum(YLD_lower, na.rm = TRUE) / 4,
    YLD_estimated_upper = sum(YLD_upper, na.rm = TRUE) / 4,
    
    DALYs_estimated       = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>%
  mutate(
    estimated_prevalence_per_100K         = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K        = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K        = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    YLL_estimated_per_100K        = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K        = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)
  ) %>%
  select(
    intervention_id, intervention_name, population,disease,
    observed_morbidity, 
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    observed_mortality, 
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    cfr_estimated,
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>%
  mutate(
    `morbidity_estimated (95% CI)` = paste0(
      round(morbidity_estimated, 2), " (",
      round(morbidity_estimated_lower, 2), "–",
      round(morbidity_estimated_upper, 2), ")"
    ),
    `mortality_estimated (95% CI)` = paste0(
      round(mortality_estimated, 2), " (",
      round(mortality_estimated_lower, 2), "–",
      round(mortality_estimated_upper, 2), ")"
    ),
    `estimated_prevalence_per_100K (95% CI)` = paste0(
      round(estimated_prevalence_per_100K, 2), " (",
      round(estimated_prevalence_per_100K_lower, 2), "–",
      round(estimated_prevalence_per_100K_upper, 2), ")"
    ),
    `estimated_mortality_per_100K (95% CI)` = paste0(
      round(estimated_mortality_per_100K, 2), " (",
      round(estimated_mortality_per_100K_lower, 2), "–",
      round(estimated_mortality_per_100K_upper, 2), ")"
    ),
    `YLD_estimated (95% CI)` = paste0(
      round(YLD_estimated, 2), " (",
      round(YLD_estimated_lower, 2), "–",
      round(YLD_estimated_upper, 2), ")"
    ),
    `YLD_estimated_per_100K (95% CI)` = paste0(
      round(YLD_estimated_per_100K, 2), " (",
      round(YLD_estimated_per_100K_lower, 2), "–",
      round(YLD_estimated_per_100K_upper, 2), ")"
    ),
    `YLL_estimated (95% CI)` = paste0(
      round(YLL_estimated, 2), " (",
      round(YLL_estimated_lower, 2), "–",
      round(YLL_estimated_upper, 2), ")"
    ),
    `YLL_estimated_per_100K (95% CI)` = paste0(
      round(YLL_estimated_per_100K, 2), " (",
      round(YLL_estimated_per_100K_lower, 2), "–",
      round(YLL_estimated_per_100K_upper, 2), ")"
    ),
    `DALYs_estimated (95% CI)` = paste0(
      round(DALYs_estimated, 2), " (",
      round(DALYs_estimated_lower, 2), "–",
      round(DALYs_estimated_upper, 2), ")"
    ),
    `DALYs_estimated_per_100K (95% CI)` = paste0(
      round(DALYs_estimated_per_100K, 2), " (",
      round(DALYs_estimated_per_100K_lower, 2), "–",
      round(DALYs_estimated_per_100K_upper, 2), ")"
    )
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


metadata_risk_params <- data.frame(
  Metric_Parameter = c(
    "Metadata Schema Version",
    "Primary Data Source",
    "Analysis Time Scope",
    "High Risk Antenatal Prevalence Model",
    "High Risk Antenatal  Mortality Model",
    "High Risk Antenatal Prev Prior (U)",
    "High Risk Antenatal  Mort Prior (U)",
    "Spatial Mixing Parameter (phi)",
    "Disability Weight (DW)"
  ),
  Configured_Setting = c(
    "9.0",
    "KHIS Tracker (Kenya Health Information System)",
    "2022 - 2025",
    "Negative Binomial (INLA: nbinomial)",
    "Negative Binomial (INLA: nbinomial)",
    "0.60 (95 % CI 0.50, 0.75)",                           # Empirical U calculated from your prevalence data
    "1.17 (95 % CI 0.97, 1.47)",                           # Empirical U calculated from your mortality data
    "c(0.5, 0.5)",                    # Configured setting for mixing parameter phi
    "DW"                           # Specific DW used for High Risk Antenatal  YLD
  ),
  Analytical_Context = c(
    "Current production configuration version mapping standard spatial cohorts.",
    "Direct administrative facility-level tracking data framework.",
    "Annual historic evaluation blocks.",
    "Applied to overdispersed case counts where variance > mean.",
    "Applied to overdispersed mortality counts where variance > mean.",
    "Empirical PC prior threshold derived from unstructured variance models (sd_log_smr_risk).",
    "Empirical PC prior threshold derived from unstructured baseline deaths (sd_log_smr_risk_mort).",
    "Penalized Complexity (PC) prior for the BYM2 mixing parameter, assigning a 50% probability that the spatial random effect explains more than 50% of the field variance.",
    "Standard global weight anchor utilized to compute Years Lived with Disability (YLD) for meningitis interventions."
  )
)

data_dictionary_risk <- data.frame(
  Output_Field_Name = c(
    "county", "year", "age_group", "gender", "cases", "estimated_cases", 
    "estimated_prevalence_rate_per_100000", "mortality", "estimated_mortality", 
    "estimated_mortality_rate_per_100000", "YLD", "YLL", "DALYs", "High Risk Antenatal  Codes"
  ),
  
  Data_Type = c(
    "Character", "Numeric", "Character", "Character", "Numeric", "Numeric", 
    "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Regex Match"
  ),
  
  Operational_Logic = c(
    "Kenya Administrative Level 1 names, harmonized to shapefile boundaries.",
    "Calendar year of primary patient interaction entry.",
    "5-year cohort bins generated from age_years using custom breaks.",
    "Patient demographic classification filtered to standard biological strata.",
    "Summed raw count of records indicating explicit interventions from Morbidity mode.",
    "Posterior mean of predicted cases generated from 5,000 INLA model simulations.",
    "Calculated prevalence rate per 100,000 utilizing aggregated population anchors.",
    "Summed raw count of reported clinical facility mortalities.",
    "Posterior mean of predicted deaths generated from 5,000 INLA model simulations.",
    "Calculated mortality rate per 100,000 utilizing aggregated population anchors.",
    "Years Lived with Disability total burden count.",
    "Years of Life Lost computed endpoint based on life expectancy anchors.",
    "Disability-estimated Life Years total burden count (YLD + YLL).",
    "ICD11 / procedural tracking codes mapping to knee and hip replacement filter criteria."
  ),
  
  Code_Alignment = c(
    "Recoded: 'Brimaxa Hospital Limited' -> 'Busia', 'Tenri' -> 'Embu'.",
    "Filtered range: 2022, 2023, 2024, 2025",
    "Intervals: 0-1, 1-4, 5-9 ... up to 80+",
    "Excluded: 'intersex', 'Unknown'",
    "Direct n() grouping from Morbidity reporting mode.",
    "exp(Linear Predictor) integration via inla.posterior.sample()",
    "(estimated_cases / population) * 100000",
    "Direct n() grouping from Mortality reporting mode.",
    "exp(Linear Predictor) integration via inla.posterior.sample()",
    "(estimated_mortality / population) * 100000",
    "Calculated sum: cases * 0.194",
    "Calculated sum: mort_samples_risk * life_expectancy",
    "Calculated sum: YLD + YLL",
    "ka00.y|jb44.3|ja20.1|ja20.3|ja63|ja23|ja24|ja21|ja8b|ka02.0|ja8a.2|ja8c|jb08.3|ja89.3|ga15.6|ja61.3"
  )
)
# Bundle sheets together using your generated data frames
export_list_risk <- list(
  "Model Parameters"   = metadata_risk_params,
  "Descriptions" = data_dictionary_risk,
  "Complete_High_Risk" = county_risk,
  "National_High_Risk" = national_risk_dta,
  "Annual_High_Risk" = national_risk_by_year,
  "Overall Summary" = overall_summary_risk)


# Write out to targeted Meningitis Excel File Pathway
openxlsx::write.xlsx(
  export_list_risk, 
  file = file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-2026-03-23-0005_high_risk_antenatal_bayesian_1.xlsx"), 
  overwrite = TRUE,
  asTable = TRUE,                  
  tableStyle = "TableStyleMedium2", 
  colWidths = "auto")

# Execute pipeline confirmation launch
openxlsx::openXL(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-2026-03-23-0005_high_risk_antenatal_bayesian_1.xlsx"))




#######################################################################################
## PRECONCEPTION CARE PACKAGE
######################################################################################


df1<- df %>% filter(year %in% c(2022,2023,2024,2025)) %>%  
  dplyr::select(county, keph_level_code, year, age_years, final_code, m_mc_co_d_reporting_mode,
                gender,age_group, level1, level2, level3, level4, level5,level6) %>%   mutate(year_factor = factor(as.numeric(year))) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county))


pre_conception<- df1 %>% 
  filter(level3=="Delivery" |str_detect(final_code, "3a00.3|3a02|5b5e|1c14|ja63.0|ja63.1|ja20|5a00|5a02|5a10|5a11|ba0|3a51|5a1|3a51|bd71|ja61.3|db98.3|db98.4|JB41.1|8b22.1|bd71|8a6")) %>%
  filter(year %in% c(2022,2023,2024,2025))  %>%
  mutate(dw = case_when(str_detect(final_code, 'jb64.0|3a00.3|3a02|5b5e') ~ 0.164,
                        str_detect(final_code,'1c14') ~ 0.553,
                        str_detect(final_code, 'ja63.0|ja63.1') ~ 0.049,
                        str_detect(final_code, 'ja20') ~ 0.553,
                        str_detect(final_code, '5a00') ~ 0.051,
                        str_detect(final_code, '5a02') ~ 0.133,
                        str_detect(final_code, '3a51') ~ 0.149,
                        str_detect(final_code, '5a1') ~ 0.049,
                        str_detect(final_code, 'bd71') ~ 0.133,
                        str_detect(final_code, 'ja41.1') ~ 0.133,
                        str_detect(final_code, "8a6")~0.552)) %>% 
  
  filter(gender %in% "female" & between(age_years, 15, 49)) %>%
  mutate(disease = case_when(str_detect(final_code, "3a00.3")~ "Acquired iron deficiency anaemia due to increased requirement",
                             str_detect(final_code, "jb64.0")~ "Anaemia complicating pregnancy, childbirth or the puerperium",
                             str_detect(final_code, "3a02")~ "Folate deficiency anaemia",
                             str_detect(final_code, "5b5e") ~ "Folate deficiency",
                             str_detect(final_code, "1c14") ~ "Obstetrical tetanus",
                             str_detect(final_code, "1c15") ~ "Tetanus neonatorum", # cross cutting
                             str_detect(final_code, "jb63.4") ~ "Viral hepatitis complicating pregnancy, childbirth or the puerperium",
                             str_detect(final_code, "ja63.0") ~ "Pre-existing type 1 diabetes mellitus in pregnancy",
                             str_detect(final_code, "ja63.1") ~ "Pre-existing type 2 diabetes mellitus in pregnancy",
                             str_detect(final_code, "ja20") ~ "(Pre-existing hypertension complicating pregnancy, childbirth or the puerperium",
                             str_detect(final_code, "5a02") ~ "Thyroid Disease",
                             str_detect(final_code, "ba0") ~ "Hyepertension",
                             str_detect(final_code, "3a51") ~ "Sickle Cell",
                             str_detect(final_code, "bd71") ~ "Deep vein thrombosis",
                             str_detect(final_code, "8a6")~"Epilepsy")) 
  
  # count summary 
  county_summary_precon<- pre_conception %>% group_by(county, year, age_group, disease, keph_level_code) %>% 
    filter(m_mc_co_d_reporting_mode == "Morbidity") %>%
    summarise(complications = n(), dw = first(dw)) %>% 
    left_join(df1 %>% filter(level3=="Delivery" | str_detect(final_code, "3a00.3|3a02|5b5e|1c14|ja63.0|ja63.1|ja20|5a00|5a02|5a10|5a11|ba0|3a51|5a1|3a51|bd71|ja61.3|db98.3|db98.4|JB41.1|8b22.1|bd71|8a6")) %>%
                group_by(county, year) %>% summarise(tracker_deliveries_by_county = n())) 
  
  county_summary_precon_mort<- pre_conception %>% group_by(county, year, age_group, disease, keph_level_code) %>% 
    filter(m_mc_co_d_reporting_mode == "Mortality") %>%
    summarise(complications = n(), dw = first(dw)) %>% 
    left_join(df1 %>% filter(level3=="Delivery" | str_detect(final_code, "3a00.3|3a02|5b5e|1c14|ja63.0|ja63.1|ja20|5a00|5a02|5a10|5a11|ba0|3a51|5a1|3a51|bd71|ja61.3|db98.3|db98.4|JB41.1|8b22.1|bd71|8a6")) %>%
                group_by(county, year) %>% summarise(tracker_deliveries_by_county = n()))
  
  
  # KHIS aggregate data
  khis_deliveries<- read.csv(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/skilled deliveries (1).csv")) %>% 
    janitor::clean_names() %>% select(county, year, total_deliveries) %>% mutate(county = str_remove(county, " County")) %>%
    mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
           county = ifelse(county == "Murang'a", "Muranga", county)) %>% 
    filter(year %in% c(2022,2023,2024,2025)) 
  
  # life expectancy
  life_expectancy_dta<- readxl::read_excel(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Life_Expenctancy (1).xlsx")) %>%
    filter(year %in% c(2022,2023,2024,2025)) %>%  distinct(county, gender, age_group, year, .keep_all = T) %>%
    mutate(age_group = trimws(age_group), age_group = as.character(age_group)) %>%
    filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>% 
    filter(gender == 'female') %>% mutate(county = str_remove(county, " County")) %>%
    mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
           county = ifelse(county == "Murang'a", "Muranga", county))
  
  
  # reading shape files
  county <- st_read(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/shape files/kenya_admin1_sf.shp")) %>% rename(county = NAME_1) %>%
    mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
           county = ifelse(county == "Murang'a", "Muranga", county)) %>% 
    mutate(county = str_remove(county, " County"))
  
  # create adjacency
  library(spdep)
  library(INLA)
  library(tmap)
  
  nb <- poly2nb(county)
  nb2INLA("county.adj", nb)
  lw <- nb2listw(nb)
  county$idx <- 1:nrow(county)
  
  # clean data
  dta_clean_precon_prev<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_precon, by = "county")
  dta_clean_precon_prev_mort<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_precon_mort, by = "county")
  
  
  life_expectancy_unique <- life_expectancy_dta %>%  group_by(county, year, age_group) %>%
    summarise(population = first(population), life_expectancy = first(life_expectancy), .groups = "drop")
  
  dta_precon_prev<-  dta_clean_precon_prev %>% 
    left_join(khis_deliveries, by = c("county","year")) %>%
    left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
    mutate(cases_adjusted = round((complications / tracker_deliveries_by_county) * total_deliveries)) %>% 
    select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted,disease,
           population, life_expectancy, dw) %>% mutate(log_pop = log(population)) %>% mutate(year_factor = as.factor(year)) %>%
    filter(!year %in% NA)
  
  dta_precon_prev$keph_idx<- as.numeric(as.factor(dta_precon_prev$keph_level_code)) 
  
  dta_precon_mort<-  dta_clean_precon_prev_mort %>% 
    left_join(khis_deliveries, by = c("county","year")) %>%
    left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
    mutate(cases_adjusted = round((complications / tracker_deliveries_by_county) * total_deliveries)) %>% 
    select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted, disease,
           population, life_expectancy, dw) %>% 
    mutate(log_pop = log(population))  %>%  mutate(year_factor = as.factor(year)) %>% filter(!year %in% NA)
  dta_precon_mort$keph_idx<- as.numeric(as.factor(dta_precon_mort$keph_level_code))
  
  
  ## Running the models
  delivery_types <- unique(dta_precon_prev$disease)
  
  # Model formula
  formula_full_prev_risk <- cases_adjusted ~ age_group + year_factor +   
    f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
    f(idx, group = keph_idx, control.group = list(model = "iid"),
      model = "bym2", graph = "county.adj", hyper = list(
        prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
        phi = list(prior = "pc", param = c(0.5, 0.5))
      )
    )
  
  set.seed(23)
  precon_models_prev <- map(
    delivery_types,
    function(type) {
      
      # Filter one category and remove rows with missing year or log_pop
      dat <- dta_precon_prev %>% 
        filter(!is.na(year), disease == type)
      
      # Check if data is empty and skip if necessary
      if (nrow(dat) == 0) {
        warning(paste("Skipping category:", type, "because it contains 0 rows."))
        return(NULL)
      }
      
      # Re-index keph_idx to ensure a clean sequential sequence starting from 1
      # This resolves the group index alignment warnings in INLA
      dat <- dat %>%
        mutate(keph_idx = as.integer(as.factor(keph_idx)))
      
      # Fit INLA model
      fit <- inla(
        formula_full_prev_risk,
        family = "nbinomial",
        data = dat,
        offset = log_pop,
        
        control.fixed = list(
          mean = 0,
          prec = 0.0001,
          mean.intercept = 0,
          prec.intercept = 0.0001
        ),
        
        control.predictor = list(
          compute = TRUE
        ),
        
        control.compute = list(
          dic = TRUE,
          waic = TRUE,
          cpo = TRUE,
          config = TRUE
        )
      )
      
      # Posterior sampling
      samples <- inla.posterior.sample(
        5000,
        fit
      )
      
      # Extract posterior samples of fitted predictor
      fitted_samples <- sapply(
        samples,
        function(s) {
          s$latent[
            grep("^Predictor", rownames(s$latent)),
            1
          ]
        }
      )
      
      # Convert from log scale to count scale
      cases_samples <- exp(fitted_samples)
      
      list(
        delivery_type = type,
        data = dat,
        model = fit,
        posterior_samples = samples,
        fitted_samples = fitted_samples,
        cases_samples = cases_samples
      )
    }
  )
  
  # Remove any NULL elements
  precon_models_prev <- compact(precon_models_prev)
  
  # EXTRACTING POSTERIO ESTIMATES
  posterior_results_precon <- map_dfr(
    precon_models_prev,
    function(x) {
      
      # Use cases_samples_dw (or whatever you named the matrix in your list)
      samples <- x$cases_samples
      dat <- x$data
      
      dat %>%
        mutate(
          delivery_type = x$delivery_type, # Fixed from x$disease
          
          posterior_mean = apply(
            samples,
            1,
            mean,
            na.rm = TRUE # Added na.rm
          ),
          
          lower_95 = apply(
            samples,
            1,
            quantile,
            probs = 0.025,
            na.rm = TRUE # Added na.rm
          ),
          
          upper_95 = apply(
            samples,
            1,
            quantile,
            probs = 0.975,
            na.rm = TRUE # Added na.rm
          )
        )
    }
  )
  
  posterior_results_precon_1<- posterior_results_precon %>%  
    rename(observed_morbidity = cases, adjusted_morbidity  = cases_adjusted, estimated_morbidity = posterior_mean, 
           estimated_morbidity_lower = lower_95, estimated_morbidity_upper = upper_95) %>%
    mutate(YLD = estimated_morbidity*dw, YLD_lower = estimated_morbidity_lower*dw, YLD_upper = estimated_morbidity_upper*dw)
  
  
  # estimating mortality
  delivery_types <- unique(dta_precon_mort$disease)
  
  # Corrected Model Formula
  formula_full_mort_precon <- cases_adjusted ~ age_group + year_factor +   
    f(keph_idx, model = "iid", 
      hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
    f(idx, group = keph_idx, 
      control.group = list(model = "iid"),
      model = "bym2", graph = "county.adj", 
      hyper = list(
        prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
        phi = list(prior = "pc", param = c(0.5, 0.5))
      )
    )
  
  set.seed(24)
  precon_models_mort <- map(
    delivery_types,
    function(type) {
      
      # Filter one category and remove rows with missing year or log_pop
      dat <- dta_precon_mort %>% 
        filter(!is.na(year), disease == type)
      
      # Check if data is empty and skip if necessary
      if (nrow(dat) == 0) {
        warning(paste("Skipping category:", type, "because it contains 0 rows."))
        return(NULL)
      }
      
      # Re-index keph_idx to ensure a clean sequential sequence starting from 1
      dat <- dat %>%
        mutate(keph_idx = as.integer(as.factor(keph_idx)))
      
      # Check if age_group or year_factor have fewer than 2 levels in this subset
      if (n_distinct(dat$age_group) < 2 || n_distinct(dat$year_factor) < 2) {
        warning(paste("Skipping category:", type, "because age_group or year_factor has < 2 levels."))
        return(NULL)
      }
      
      # Fit INLA model
      fit <- inla(
        formula_full_mort_risk,
        family = "nbinomial",
        data = dat,
        offset = log_pop,
        
        control.fixed = list(
          mean = 0,
          prec = 0.0001,
          mean.intercept = 0,
          prec.intercept = 0.0001
        ),
        
        control.predictor = list(
          compute = TRUE
        ),
        
        control.compute = list(
          dic = TRUE,
          waic = TRUE,
          cpo = TRUE,
          config = TRUE
        )
      )
      
      # Posterior sampling
      samples <- inla.posterior.sample(
        5000,
        fit
      )
      
      # Extract posterior samples of fitted predictor
      fitted_samples <- sapply(
        samples,
        function(s) {
          s$latent[
            grep("^Predictor", rownames(s$latent)),
            1
          ]
        }
      )
      
      # Convert from log scale to count scale
      cases_samples <- exp(fitted_samples)
      
      list(
        delivery_type = type,
        data = dat,
        model = fit,
        posterior_samples = samples,
        fitted_samples = fitted_samples,
        cases_samples = cases_samples
      )
    }
  )
  
  # Remove any NULL elements
  precon_models_mort <- compact(precon_models_mort)
  
  # EXTRACTING POSTERIO ESTIMATES
  posterior_results_mort_precon <- map_dfr(
    precon_models_mort,
    function(x) {
      
      samples <- x$cases_samples
      dat <- x$data
      
      dat %>%
        mutate(
          delivery_type = x$disease,
          
          posterior_mean = apply(
            samples,
            1,
            mean
          ),
          
          lower_95 = apply(
            samples,
            1,
            quantile,
            probs = 0.025
          ),
          
          upper_95 = apply(
            samples,
            1,
            quantile,
            probs = 0.975
          )
        )
    }
  )
  
  posterior_results_precon_mort_1<- posterior_results_mort_precon %>% 
    rename(observed_mortality = cases, adjusted_mortality = cases_adjusted, 
           estimated_mortality = posterior_mean, 
           estimated_mortality_lower = lower_95,
           estimated_mortality_upper = upper_95) %>%
    mutate(YLL = estimated_mortality*life_expectancy, YLL_lower = estimated_mortality_lower*life_expectancy,
           YLL_upper = estimated_mortality_upper*life_expectancy)
  
  
  # Join the data
    results_precon_final <- posterior_results_precon_1  %>% select(-c(keph_level_code, dw, idx, keph_idx, log_pop)) %>%
    full_join(posterior_results_precon_mort_1 %>% select(-c(keph_level_code, keph_idx, dw, idx, log_pop)),
              by = c("county", "year", "year_factor", "age_group")) %>%
    mutate(
      
      # Replace any leftover NAs from unmatched full join rows with 0
      across(c(observed_morbidity, adjusted_morbidity, estimated_morbidity, estimated_morbidity_lower, estimated_morbidity_upper,
               observed_mortality, adjusted_mortality, estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
               YLD, YLD_lower, YLD_upper, YLL, YLL_lower, YLL_upper), 
             ~ replace_na(., 0))) %>%
    mutate(population = coalesce(population.x, population.y),
           life_expectancy = coalesce(life_expectancy.x, life_expectancy.y),
           disease = coalesce(disease.x, disease.y)) %>%
    select(-c(population.x, population.y, life_expectancy.x, life_expectancy.y, disease.x, disease.y))
  
  
intervention_idd<- tibble(intervention_id = "INTERV-RMNCAH-2026-04-0001", intervention_name = "Preconception Care Package")
  
results_precon_final_1 <- results_precon_final %>%  cross_join(intervention_idd) %>% relocate(intervention_id, intervention_name)


county_precon<- results_precon_final_1 %>%
  rename(morbidity_estimated = estimated_morbidity,
         morbidity_estimated_lower = estimated_morbidity_lower,
         morbidity_estimated_upper = estimated_morbidity_upper,
         
         mortality_estimated = estimated_mortality,
         mortality_estimated_lower = estimated_mortality_lower,
         mortality_estimated_upper = estimated_mortality_upper,
         
         YLD_estimated = YLD,
         YLD_estimated_lower = YLD_lower,
         YLD_estimated_upper = YLD_upper,
         
         YLL_estimated = YLL,
         YLL_estimated_lower = YLL_lower,
         YLL_estimated_upper = YLL_upper
         
  ) %>%
  
  mutate(estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
         estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
         estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
         
         estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
         estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
         estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
         
         YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
         YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
         YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
         
         
         YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
         YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
         YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
         
         
         DALYs_estimated = YLL_estimated + YLD_estimated,
         DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
         DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
         
         
         DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
         DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
         DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0),
         
         cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100
  ) %>%
  
  # --- REARRANGE ALL 72 UNIQUE VARIABLES INTO LOGICAL GROUPS ---
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, year, age_group, population, life_expectancy,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper) %>%
  
  mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


overall_county_summary_precon<-results_precon_final_1 %>%
  group_by(intervention_id, intervention_name,county, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# By all groups
national_precon_dta<- results_precon_final_1 %>%
  group_by(intervention_id, intervention_name,year, age_group, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K  = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K  = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name, year, age_group, population,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# national by year
national_precon_by_year<- results_precon_final_1 %>%
  group_by(intervention_id, intervention_name,year, disease) %>% 
  summarise(
    
    # Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = T),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE), # Fixed naming bug
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    # Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name, year, population, disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


# National Summary from 2022 to 2025
overall_summary_precon<- results_precon_final_1 %>% 
  group_by(intervention_id, intervention_name, disease) %>%
  summarise(
    population = sum(population, na.rm = TRUE) / 4,
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE) / 4,
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE) / 4,
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE) / 4,
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE) / 4,
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE) / 4,
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE) / 4,
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE) / 4,
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE) / 4,
    
    cfr_estimated = (mortality_estimated / morbidity_estimated) * 100,
    
    YLL_estimated       = sum(YLL, na.rm = TRUE) / 4,
    YLL_estimated_lower = sum(YLL_lower, na.rm = TRUE) / 4,
    YLL_estimated_upper = sum(YLL_upper, na.rm = TRUE) / 4,
    
    YLD_estimated       = sum(YLD, na.rm = TRUE) / 4,
    YLD_estimated_lower = sum(YLD_lower, na.rm = TRUE) / 4,
    YLD_estimated_upper = sum(YLD_upper, na.rm = TRUE) / 4,
    
    DALYs_estimated       = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>%
  mutate(
    estimated_prevalence_per_100K         = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K        = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K        = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    YLL_estimated_per_100K        = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K        = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)
  ) %>%
  select(
    intervention_id, intervention_name, population,disease,
    observed_morbidity, 
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    observed_mortality, 
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    cfr_estimated,
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>%
  mutate(
    `morbidity_estimated (95% CI)` = paste0(
      round(morbidity_estimated, 2), " (",
      round(morbidity_estimated_lower, 2), "–",
      round(morbidity_estimated_upper, 2), ")"
    ),
    `mortality_estimated (95% CI)` = paste0(
      round(mortality_estimated, 2), " (",
      round(mortality_estimated_lower, 2), "–",
      round(mortality_estimated_upper, 2), ")"
    ),
    `estimated_prevalence_per_100K (95% CI)` = paste0(
      round(estimated_prevalence_per_100K, 2), " (",
      round(estimated_prevalence_per_100K_lower, 2), "–",
      round(estimated_prevalence_per_100K_upper, 2), ")"
    ),
    `estimated_mortality_per_100K (95% CI)` = paste0(
      round(estimated_mortality_per_100K, 2), " (",
      round(estimated_mortality_per_100K_lower, 2), "–",
      round(estimated_mortality_per_100K_upper, 2), ")"
    ),
    `YLD_estimated (95% CI)` = paste0(
      round(YLD_estimated, 2), " (",
      round(YLD_estimated_lower, 2), "–",
      round(YLD_estimated_upper, 2), ")"
    ),
    `YLD_estimated_per_100K (95% CI)` = paste0(
      round(YLD_estimated_per_100K, 2), " (",
      round(YLD_estimated_per_100K_lower, 2), "–",
      round(YLD_estimated_per_100K_upper, 2), ")"
    ),
    `YLL_estimated (95% CI)` = paste0(
      round(YLL_estimated, 2), " (",
      round(YLL_estimated_lower, 2), "–",
      round(YLL_estimated_upper, 2), ")"
    ),
    `YLL_estimated_per_100K (95% CI)` = paste0(
      round(YLL_estimated_per_100K, 2), " (",
      round(YLL_estimated_per_100K_lower, 2), "–",
      round(YLL_estimated_per_100K_upper, 2), ")"
    ),
    `DALYs_estimated (95% CI)` = paste0(
      round(DALYs_estimated, 2), " (",
      round(DALYs_estimated_lower, 2), "–",
      round(DALYs_estimated_upper, 2), ")"
    ),
    `DALYs_estimated_per_100K (95% CI)` = paste0(
      round(DALYs_estimated_per_100K, 2), " (",
      round(DALYs_estimated_per_100K_lower, 2), "–",
      round(DALYs_estimated_per_100K_upper, 2), ")"
    )
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))

metadata_precon_params <- data.frame(
  Metric_Parameter = c(
    "Metadata Schema Version",
    "Primary Data Source",
    "Analysis Time Scope",
    "Preconception Prevalence Model",
    "Preconception Mortality Model",
    "Preconception Prev Prior (U)",
    "Preconception Mort Prior (U)",
    "Spatial Mixing Parameter (phi)",
    "Disability Weight (DW)"
  ),
  Configured_Setting = c(
    "9.0",
    "KHIS Tracker (Kenya Health Information System)",
    "2022 - 2025",
    "Negative Binomial (INLA: nbinomial)",
    "Negative Binomial (INLA: nbinomial)",
    "0.87 (95 % CI 0.72, 1.09)",                           # Empirical U calculated from your prevalence data
    "1.02 (95 % CI 0.85, 1.28)",                           # Empirical U calculated from your mortality data
    "c(0.5, 0.5)",                    # Configured setting for mixing parameter phi
    "DW"                           # Specific DW used for preconception YLD
  ),
  Analytical_Context = c(
    "Current production configuration version mapping standard spatial cohorts.",
    "Direct administrative facility-level tracking data framework.",
    "Annual historic evaluation blocks.",
    "Applied to overdispersed case counts where variance > mean.",
    "Applied to overdispersed mortality counts where variance > mean.",
    "Empirical PC prior threshold derived from unstructured variance models (sd_log_smr_precon).",
    "Empirical PC prior threshold derived from unstructured baseline deaths (sd_log_smr_precon_mort).",
    "Penalized Complexity (PC) prior for the BYM2 mixing parameter, assigning a 50% probability that the spatial random effect explains more than 50% of the field variance.",
    "Standard global weight anchor utilized to compute Years Lived with Disability (YLD) for meningitis interventions."
  )
)

data_dictionary_precon <- data.frame(
  Output_Field_Name = c(
    "county", "year", "age_group", "gender", "cases", "estimated_cases", 
    "estimated_prevalence_rate_per_100000", "mortality", "estimated_mortality", 
    "estimated_mortality_rate_per_100000", "YLD", "YLL", "DALYs", "Preconception Codes"
  ),
  
  Data_Type = c(
    "Character", "Numeric", "Character", "Character", "Numeric", "Numeric", 
    "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Regex Match"
  ),
  
  Operational_Logic = c(
    "Kenya Administrative Level 1 names, harmonized to shapefile boundaries.",
    "Calendar year of primary patient interaction entry.",
    "5-year cohort bins generated from age_years using custom breaks.",
    "Patient demographic classification filtered to standard biological strata.",
    "Summed raw count of records indicating explicit interventions from Morbidity mode.",
    "Posterior mean of predicted cases generated from 5,000 INLA model simulations.",
    "Calculated prevalence rate per 100,000 utilizing aggregated population anchors.",
    "Summed raw count of reported clinical facility mortalities.",
    "Posterior mean of predicted deaths generated from 5,000 INLA model simulations.",
    "Calculated mortality rate per 100,000 utilizing aggregated population anchors.",
    "Years Lived with Disability total burden count.",
    "Years of Life Lost computed endpoint based on life expectancy anchors.",
    "Disability-estimated Life Years total burden count (YLD + YLL).",
    "ICD11 / procedural tracking codes mapping to knee and hip replacement filter criteria."
  ),
  
  Code_Alignment = c(
    "Recoded: 'Brimaxa Hospital Limited' -> 'Busia', 'Tenri' -> 'Embu'.",
    "Filtered range: 2022, 2023, 2024, 2025",
    "Intervals: 0-1, 1-4, 5-9 ... up to 80+",
    "Excluded: 'intersex', 'Unknown'",
    "Direct n() grouping from Morbidity reporting mode.",
    "exp(Linear Predictor) integration via inla.posterior.sample()",
    "(estimated_cases / population) * 100000",
    "Direct n() grouping from Mortality reporting mode.",
    "exp(Linear Predictor) integration via inla.posterior.sample()",
    "(estimated_mortality / population) * 100000",
    "Calculated sum: cases * 0.194",
    "Calculated sum: mort_samples_risk * life_expectancy",
    "Calculated sum: YLD + YLL",
    "jb64.0|3a00.3|3a02|5b5e|1c14|1c15|jb63.4|ja63.0|ja63.1|ja20|5a00|5a02"
  )
)
# Bundle sheets together using your generated data frames
export_list_precon <- list(
  "Model Parameters"   = metadata_precon_params,
  "Descriptions" = data_dictionary_precon,
  "Complete_Preconception" = county_precon,
  "National_Preconception" = national_precon_dta,
  "Annual_Preconception" = national_precon_by_year,
  "Overall Summary" = overall_summary_precon)


# Write out to targeted Meningitis Excel File Pathway
openxlsx::write.xlsx(
  export_list_precon, 
  file = file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-RMNCAH-2026-04-0001_preconception bayesian_1.xlsx"), 
  overwrite = TRUE,
  asTable = TRUE,                  
  tableStyle = "TableStyleMedium2", 
  colWidths = "auto"               
)

# Execute pipeline confirmation launch
openxlsx::openXL(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-RMNCAH-2026-04-0001_preconception bayesian_1.xlsx"))


  
  
###################################################################################
## ANTI D SERUM 
##################################################################################
df1<- df %>% filter(year %in% c(2022,2023,2024,2025)) %>%  
  dplyr::select(county, keph_level_code, year, age_years, final_code, m_mc_co_d_reporting_mode,
                gender,age_group, level1, level2, level3, level4, level5,level6) %>%   mutate(year_factor = factor(as.numeric(year))) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county))


# 
serum <- df1 %>% 
  filter(level3 == "Delivery" | str_detect(final_code, "ja61|ja61\\.3|ja61\\.2|ja61\\.5|ja61\\.z|ja86\\.0")) %>%
  filter(year %in% c(2022, 2023, 2024, 2025)) %>% 
  mutate(
    dw = case_when(
      str_detect(final_code, 'ja61\\.3') ~ 0.133,
      str_detect(final_code, 'ja61\\.2') ~ 0.133,
      str_detect(final_code, 'ja61\\.5') ~ 0.210,
      str_detect(final_code, 'ja61\\.z') ~ 0.133,
      str_detect(final_code, 'ja86\\.0') ~ 0.0001,
      str_detect(final_code, 'ja61')    ~ 0.133,  # Broadest match placed last
      TRUE ~ NA_real_
    ),
    disease = case_when(
      str_detect(final_code, "ja61\\.3") ~ "Deep phlebothrombosis in pregnancy",
      str_detect(final_code, "ja61\\.2") ~ "Superficial thrombophlebitis in pregnancy",
      str_detect(final_code, "ja61\\.5") ~ "Cerebral venous thrombosis in pregnancy",
      str_detect(final_code, "ja61\\.z") ~ "Venous complications in pregnancy, unspecified",
      str_detect(final_code, "ja86\\.0") ~ "Maternal care for red cell antibodies",
      str_detect(final_code, "ja61")    ~ "Venous complications in pregnancy", # Broadest match placed last
      TRUE ~ NA_character_
    )
  ) %>% 
  filter(gender %in% "female" & between(age_years, 15, 49))


# count summary 
county_summary_serum<- serum %>% group_by(county, year, age_group, disease, keph_level_code) %>% 
  filter(m_mc_co_d_reporting_mode == "Morbidity") %>%
  summarise(complications = n(), dw = first(dw)) %>% 
  left_join(df1 %>% filter(level3=="Delivery" | str_detect(final_code, "ja61|ja61.3|ja61.2|ja61.5|ja61.z")) %>%
              group_by(county, year) %>% summarise(tracker_deliveries_by_county = n())) %>% 
  filter(!disease %in% NA)

county_summary_serum_mort<- serum %>% group_by(county, year, age_group, disease, keph_level_code) %>% 
  filter(m_mc_co_d_reporting_mode == "Mortality") %>%
  summarise(complications = n(), dw = first(dw)) %>% 
  left_join(df1 %>% filter(level3=="Delivery" | str_detect(final_code, "ja61|ja61.3|ja61.2|ja61.5|ja61.z")) %>%
              group_by(county, year) %>% summarise(tracker_deliveries_by_county = n())) %>%
  filter(!disease %in% NA)


# KHIS aggregate data
khis_deliveries<- read.csv(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/skilled deliveries (1).csv")) %>% 
  janitor::clean_names() %>% select(county, year, total_deliveries) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county))

# life expectancy
life_expectancy_dta<- readxl::read_excel(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Life_Expenctancy (1).xlsx")) %>%
  filter(year %in% c(2022,2023,2024,2025)) %>%  distinct(county, gender, age_group, year, .keep_all = T) %>%
  mutate(age_group = trimws(age_group), age_group = as.character(age_group)) %>%
  filter(age_group %in% c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")) %>% 
  filter(gender == 'female') %>% 
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county))

# reading shape files
county <- st_read(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/shape files/kenya_admin1_sf.shp")) %>% rename(county = NAME_1) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga"))


# create adjacency
library(spdep)
library(INLA)
library(tmap)

nb <- poly2nb(county)
nb2INLA("county.adj", nb)
lw <- nb2listw(nb)
county$idx <- 1:nrow(county)


life_expectancy_unique <- life_expectancy_dta %>%  group_by(county, year, age_group, gender) %>%
  summarise(population = first(population),life_expectancy = first(life_expectancy), .groups = "drop")

# clean data
dta_clean_d_serum_prev<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_serum, by = "county")
dta_clean_d_serum_prev_mort<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_serum_mort, by = "county")


life_expectancy_unique <- life_expectancy_dta %>%  group_by(county, year, age_group) %>%
  summarise(population = first(population), life_expectancy = first(life_expectancy), .groups = "drop")

dta_d_serum_prev<-  dta_clean_d_serum_prev %>% 
  left_join(khis_deliveries, by = c("county","year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
  mutate(cases_adjusted = round((complications / tracker_deliveries_by_county) * total_deliveries)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted,disease,
         population, life_expectancy, dw) %>% mutate(log_pop = log(population)) %>% mutate(year_factor = as.factor(year)) %>%
  filter(!year %in% NA)

dta_d_serum_prev$keph_idx<- as.numeric(as.factor(dta_d_serum_prev$keph_level_code)) 

dta_d_serum_mort<-  dta_clean_d_serum_prev_mort %>% 
  left_join(khis_deliveries, by = c("county","year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
  mutate(cases_adjusted = round((complications / tracker_deliveries_by_county) * total_deliveries)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted, disease,
         population, life_expectancy, dw) %>% 
  mutate(log_pop = log(population))  %>%  mutate(year_factor = as.factor(year)) %>% filter(!year %in% NA)
dta_d_serum_mort$keph_idx<- as.numeric(as.factor(dta_d_serum_mort$keph_level_code))


## Running the models
delivery_types <- unique(dta_d_serum_prev$disease)

# Model formula
formula_full_prev_risk<- cases_adjusted ~ age_group + year_factor +
  f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +
  f(idx,group = keph_idx, control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", hyper = list(
      prec = list(prior = "pc.prec",param = c(0.75, 0.01)), phi = list(prior = "pc", param = c(0.5, 0.5)))) 

library(INLA)
library(dplyr)
library(purrr)

## Corrected Model Formula (single + signs)
formula_full_prev_d_serum <- cases_adjusted ~ age_group + year_factor +   
  f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, group = keph_idx, control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )

set.seed(23)

d_serum_models <- map(
  delivery_types,
  function(type) {
    
    # Filter one category and remove rows with missing year or log_pop
    dat <- dta_d_serum_prev %>% 
      filter(!is.na(year), disease == type)
    
    # Check if data is empty and skip if necessary
    if (nrow(dat) == 0) {
      warning(paste("Skipping category:", type, "because it contains 0 rows."))
      return(NULL)
    }
    
    # Re-index keph_idx to ensure a clean sequential sequence starting from 1
    # This resolves the group index alignment warnings in INLA
    dat <- dat %>%
      mutate(keph_idx = as.integer(as.factor(keph_idx)))
    
    # Fit INLA model
    fit <- inla(
      formula_full_prev_d_serum,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Remove any NULL elements
d_serum_models <- compact(d_serum_models)

# EXTRACTING POSTERIO ESTIMATES
posterior_results_d_serum <- map_dfr(
  d_serum_models,
  function(x) {
    
    # Use cases_samples_dw (or whatever you named the matrix in your list)
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$delivery_type, # Fixed from x$disease
        
        posterior_mean = apply(
          samples,
          1,
          mean,
          na.rm = TRUE # Added na.rm
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025,
          na.rm = TRUE # Added na.rm
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975,
          na.rm = TRUE # Added na.rm
        )
      )
  }
)

posterior_results_d_serum_1<- posterior_results_d_serum %>%  
  rename(observed_morbidity = cases, adjusted_morbidity  = cases_adjusted, estimated_morbidity = posterior_mean, 
         estimated_morbidity_lower = lower_95, estimated_morbidity_upper = upper_95) %>%
  mutate(YLD = estimated_morbidity*dw, YLD_lower = estimated_morbidity_lower*dw, YLD_upper = estimated_morbidity_upper*dw)


# estimating mortality
delivery_types <- unique(dta_d_serum_mort$disease)

# Corrected Model Formula
formula_full_mort_d_serum <- cases_adjusted ~ age_group + year_factor +   
  f(keph_idx, model = "iid", 
    hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, group = keph_idx, 
    control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", 
    hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )

set.seed(24)
d_serum_models_mort <- map(
  delivery_types,
  function(type) {
    
    # Filter one category and remove rows with missing year or log_pop
    dat <- dta_d_serum_mort %>% 
      filter(!is.na(year), disease == type)
    
    # Check if data is empty and skip if necessary
    if (nrow(dat) == 0) {
      warning(paste("Skipping category:", type, "because it contains 0 rows."))
      return(NULL)
    }
    
    # Re-index keph_idx to ensure a clean sequential sequence starting from 1
    dat <- dat %>%
      mutate(keph_idx = as.integer(as.factor(keph_idx)))
    
    # Check if age_group or year_factor have fewer than 2 levels in this subset
    if (n_distinct(dat$age_group) < 2 || n_distinct(dat$year_factor) < 2) {
      warning(paste("Skipping category:", type, "because age_group or year_factor has < 2 levels."))
      return(NULL)
    }
    
    # Fit INLA model
    fit <- inla(
      formula_full_mort_d_serum,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Remove any NULL elements
d_serum_models_mort <- compact(d_serum_models_mort)

# EXTRACTING POSTERIO ESTIMATES
posterior_results_mort_d_serum <- map_dfr(
  d_serum_models_mort,
  function(x) {
    
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$disease,
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)

 posterior_results_d_serum_mort_1<- posterior_results_mort_d_serum %>% 
  rename(observed_mortality = cases, adjusted_mortality = cases_adjusted, 
          estimated_mortality = posterior_mean, 
          estimated_mortality_lower = lower_95,
          estimated_mortality_upper = upper_95) %>%
   mutate(YLL = estimated_mortality*life_expectancy, YLL_lower = estimated_mortality_lower*life_expectancy,
          YLL_upper = estimated_mortality_upper*life_expectancy)


# Join the data

# Join the aggregated prevalence and mortality dataframes seamlessly
results_d_serum_final <- posterior_results_d_serum_1  %>% select(-c(keph_level_code, dw, idx, keph_idx, log_pop)) %>%
  full_join(posterior_results_d_serum_mort_1 %>% select(-c(keph_level_code, keph_idx, dw, idx, log_pop)),
            by = c("county", "year", "year_factor", "age_group")) %>%
  mutate(
    
    # Replace any leftover NAs from unmatched full join rows with 0
    across(c(observed_morbidity, adjusted_morbidity, estimated_morbidity, estimated_morbidity_lower, estimated_morbidity_upper,
             #observed_mortality, adjusted_mortality, estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
             YLD, YLD_lower, YLD_upper), 
           ~ replace_na(., 0))) %>%
   mutate(population = coalesce(population.x, population.y),
         life_expectancy = coalesce(life_expectancy.x, life_expectancy.y),
          disease = coalesce(disease.x, disease.y)) %>%
   select(-c(population.x, population.y, life_expectancy.x, life_expectancy.y, disease.x, disease.y))

intervention_idd<- tibble(intervention_id = "INTERV-2026-03-30-0005", intervention_name = "Anti-D Serum and Blood Thinner for Expectant Women")
results_d_serum_final_1 <- results_d_serum_final %>%  cross_join(intervention_idd) %>% relocate(intervention_id, intervention_name)

# GIVE RESULTS FOR 

county_serum<- results_d_serum_final_1 %>%
  rename(morbidity_estimated = estimated_morbidity,
         morbidity_estimated_lower = estimated_morbidity_lower,
         morbidity_estimated_upper = estimated_morbidity_upper,
         
          mortality_estimated = estimated_mortality,
          mortality_estimated_lower = estimated_mortality_lower,
          mortality_estimated_upper = estimated_mortality_upper,
          
         YLD_estimated = YLD,
         YLD_estimated_lower = YLD_lower,
         YLD_estimated_upper = YLD_upper,
         
          YLL_estimated = YLL,
          YLL_estimated_lower = YLL_lower,
          YLL_estimated_upper = YLL_upper
         
  ) %>%
  
  mutate(estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
         estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
         estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
         
          estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
          estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
          estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
          
         YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
         YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
         YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
         
         
          YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
          YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
          YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
          
          
          DALYs_estimated = YLL_estimated + YLD_estimated,
          DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
          DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
          
         
          DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
          DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
          DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0),
          
          cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100
  ) %>%
  
  # --- REARRANGE ALL 72 UNIQUE VARIABLES INTO LOGICAL GROUPS ---
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, year, age_group, population, life_expectancy,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
     mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
     estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    #
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
     YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
     YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
     
     # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
     DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
     DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
     
  ) %>%
  mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
   `mortality_estimated (95% CI)` = paste0(
     round(mortality_estimated, 3), " (",
     round(mortality_estimated_lower, 3), "–",
     round(mortality_estimated_upper, 3), ")"
   ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
   `mortality_estimated (95% CI)` = paste0(
     round(mortality_estimated, 2), " (",
     round(mortality_estimated_lower, 2), "–",
     round(mortality_estimated_upper, 2), ")"
   ),
  
   `estimated_mortality_per_100K (95% CI)` = paste0(
     round(estimated_mortality_per_100K, 2), " (",
     round(estimated_mortality_per_100K_lower, 2), "–",
     round(estimated_mortality_per_100K_upper, 2), ")"
   ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
   `YLL_estimated (95% CI)` = paste0(
     round(YLL_estimated, 2), " (",
     round(YLL_estimated_lower, 2), "–",
     round(YLL_estimated_upper, 2), ")"
   ),
   
   `YLL_estimated_per_100K (95% CI)` = paste0(
     round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
     round(YLL_estimated_per_100K_upper, 2), ")"
   ),
   
   `DALYs_estimated (95% CI)` = paste0(
     round(DALYs_estimated, 2), " (",
     round(DALYs_estimated_lower, 2), "–",
     round(DALYs_estimated_upper, 2), ")"
   ),
   
   `DALYs_estimated_per_100K (95% CI)` = paste0(
     round(DALYs_estimated_per_100K, 2), " (",
     round(DALYs_estimated_per_100K_lower, 2), "–",
     round(DALYs_estimated_per_100K_upper, 2), ")"
   ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                    YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ))


overall_county_summary_serum<-results_d_serum_final_1 %>%
  group_by(intervention_id, intervention_name,county, disease) %>% 
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE),  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
  
  
  YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),

DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, population,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# By all groups

national_serum_dta<- results_d_serum_final_1 %>%
  group_by(intervention_id, intervention_name,year, age_group, disease) %>% 
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE),  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name, population, age_group, year,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))




# national by year
national_serum_by_year<- results_d_serum_final_1 %>%
  group_by(intervention_id, intervention_name,year, disease) %>% 
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE),  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name, population, year,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# National Summary from 2022 to 2025
overall_summary_serum<- results_d_serum_final_1 %>% 
  group_by(intervention_id, intervention_name, disease) %>%
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE)/4,
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE)/4,
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE)/4,
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE)/4,
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE)/4,
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE)/4,
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE)/4,
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE)/4,
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE)/4,
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE)/4,  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE)/4,
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100/4,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE)/4,
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE)/4,
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE)/4,
    
    YLD_estimated        = sum(YLD, na.rm = TRUE)/4,
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE)/4,
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE)/4,
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name, population,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


# Make sure you are using complete_deliveries, not complete
export_list_serum <- list(
  "Complete Summary" = as.data.frame(county_serum),
  "County Summary"   = as.data.frame(overall_county_summary_serum),
  "Annual Summary"   = as.data.frame(national_serum_by_year),
  "Overall" = as.data.frame(overall_summary_serum))

openxlsx::write.xlsx(
  export_list_serum, 
  file = file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-2026-03-30-0005_anti_D_serum_bayesian_1.xlsx"), 
  overwrite = TRUE,
  asTable = TRUE,                  
  tableStyle = "TableStyleMedium2", 
  colWidths = "auto"               
)
openxlsx::openXL(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-2026-03-30-0005_anti_D_serum_bayesian_1.xlsx"))



#######################################################################
## SURFACTANT 
#####################################################################

df1<- df %>% filter(year %in% c(2022,2023,2024,2025)) %>%  
  dplyr::select(county, keph_level_code, year, age_years, hours_of_stay, final_code, m_mc_co_d_reporting_mode,
                gender,age_group, level1, level2, level3, level4, level5,level6) %>%  
  mutate(year_factor = factor(as.numeric(year))) %>%
  mutate(county = ifelse(county == "Murang'a", "Muranga", county)) 


preterm_newborns <- df1 %>% 
  filter(str_detect(final_code, "ka21|kb23")) %>%
  filter(year %in% c(2022, 2023, 2024, 2025)) %>%
  mutate(
    dw = case_when(
      str_detect(final_code, "kb23\\.00") ~ 0.049,
      str_detect(final_code, "kb23\\.02") ~ 0.049,
      str_detect(final_code, "kb23\\.0y") ~ 0.133,
      str_detect(final_code, "kb23\\.0z") ~ 0.210,
      str_detect(final_code, "kb23\\.1")  ~ 0.133,
      str_detect(final_code, "kb23\\.0")  ~ 0.133, # Broadest match last
      TRUE ~ NA_real_
    ),
    disease = case_when(
      str_detect(final_code, "kb23\\.00") ~ "Respiratory distress syndrome of the newborn, altered by maternal corticosteroid therapy",
      str_detect(final_code, "kb23\\.02") ~ "Respiratory distress syndrome of the newborn, altered by maternal corticosteroid therapy or pulmonary surfactant replacement therapy",
      str_detect(final_code, "kb23\\.0y") ~ "Other specified respiratory distress syndrome of newborn",
      str_detect(final_code, "kb23\\.0z") ~ "Respiratory distress syndrome of newborn, unspecified",
      str_detect(final_code, "kb23\\.1")  ~ "Respiratory distress syndrome of the newborn, altered by pulmonary surfactant replacement therapy",
      str_detect(final_code, "kb23\\.0")  ~ "Respiratory distress syndrome of newborn",
      str_detect(final_code, "kb21")     ~ "Preterm",
      TRUE ~ NA_character_
    ),
    county = ifelse(county == "Murang'a", "Muranga", county)
  )


# count summary 
county_summary_surf<- preterm_newborns %>% filter(str_detect(final_code, "kb23")) %>% filter(m_mc_co_d_reporting_mode == "Morbidity") %>% 
  group_by(county, year, gender, disease, keph_level_code) %>% 
  summarise(complications = n(), dw = first(dw)) %>% 
  left_join(preterm_newborns %>% filter(str_detect(final_code, "ka21|kb23")) %>%
              group_by(county, year) %>% summarise(preterms = n())) %>% mutate(age_group = "0-1")

county_summary_surf_mort<- preterm_newborns %>% filter(str_detect(final_code, "kb23")) %>% filter(m_mc_co_d_reporting_mode == "Mortality") %>% 
  group_by(county, year, gender, disease, keph_level_code) %>% 
  summarise(complications = n(), dw = first(dw)) %>% 
  left_join(preterm_newborns %>% filter(str_detect(final_code, "ka21|kb23")) %>%
              group_by(county, year) %>% summarise(preterms = n())) %>% mutate(age_group = "0-1")

khis_deliveries<- read.csv(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/skilled deliveries (1).csv")) %>% 
  janitor::clean_names() %>% select(county, year, total_deliveries) %>% mutate(county = str_remove(county, " County")) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga")) %>%
  mutate(county = str_remove(county, " County")) %>% filter(year %in% c(2022,2023,2024,2025))

# KHIS aggregate data
khis_preterm<- read.csv(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/preterm-births-total-deliveries.csv")) %>% 
  janitor::clean_names() %>% rename(county = organisationunitname, preterm_babies = moh_711_pre_term_babies, 
                                rate = moh_711_integrated_summary_report_reproductive_child_health_medical_rehabilitation_services_rev_2020_reporting_rate) %>% 
  select(county, year = periodid, preterm_babies, rate) %>% 
  mutate(county = str_remove(county, " County"), rate = rate/100,khis_preterm_adjusted = round(preterm_babies/rate,0)) %>%
  filter(year %in% c(2022,2023,2024,2025)) %>%  mutate(county = ifelse(county == "Murang'a", "Muranga", county)) 

# life expectancy
life_expectancy_dta<- readxl::read_excel(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Life_Expenctancy (1).xlsx")) %>%
  filter(year %in% c(2022,2023,2024,2025)) %>%  distinct(county, gender, age_group, year, .keep_all = T) %>%
  mutate(age_group = trimws(age_group), age_group = as.character(age_group)) %>%
  filter(age_group %in% c("0-1")) %>% 
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county))

# reading shape files
county <- st_read(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/shape files/kenya_admin1_sf.shp")) %>% rename(county = NAME_1) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga"))


# create adjacency
library(spdep)
library(INLA)
library(tmap)

nb <- poly2nb(county)
nb2INLA("county.adj", nb)
lw <- nb2listw(nb)
county$idx <- 1:nrow(county)


life_expectancy_unique <- life_expectancy_dta %>%  group_by(county, year, age_group, gender) %>%
  summarise(population = first(population),life_expectancy = first(life_expectancy), .groups = "drop")

# clean data
dta_clean_d_surf_prev<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_surf, by = "county")
dta_clean_d_surf_prev_mort<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_surf_mort, by = "county")

dta_surf_prev<-  dta_clean_d_surf_prev %>% 
  left_join(khis_preterm, by = c("county","year")) %>%
  left_join(khis_deliveries, by = c("county", "year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year","gender")) %>%
  mutate(cases_adjusted = round((complications / preterms) * khis_preterm_adjusted)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted,disease,
         population, life_expectancy, dw, total_deliveries, gender) %>% mutate(log_pop = log(population)) %>% mutate(year_factor = as.factor(year)) %>%
  filter(!year %in% NA & !disease %in% NA) 

dta_surf_prev$keph_idx<- as.numeric(as.factor(dta_surf_prev$keph_level_code)) 

dta_surf_mort<-  dta_clean_d_surf_prev_mort %>% 
  left_join(khis_preterm, by = c("county","year")) %>%
  left_join(khis_deliveries, by = c("county", "year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year", "gender")) %>%
  mutate(cases_adjusted = round((complications / preterms) * khis_preterm_adjusted)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = complications, cases_adjusted,disease,
         population, life_expectancy, dw, total_deliveries, gender) %>% mutate(log_pop = log(total_deliveries)) %>% 
  mutate(year_factor = as.factor(year)) %>%
  filter(!year %in% NA & !disease %in% NA) 
dta_surf_mort$keph_idx<- as.numeric(as.factor(dta_surf_mort$keph_level_code))


## Running the models
delivery_types <- unique(dta_surf_prev$disease)


library(INLA)
library(dplyr)
library(purrr)

## Corrected Model Formula (single + signs)
formula_full_prev_surf <- cases_adjusted ~ gender + year_factor +   
  f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, group = keph_idx, control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )

set.seed(23)
surf_models <- map(
  delivery_types,
  function(type) {
    
    # Filter one category and remove rows with missing year
    dat <- dta_surf_prev %>% 
      filter(!is.na(year), disease == type)
    
    # Check if data is empty and skip if necessary
    if (nrow(dat) == 0) {
      warning(paste("Skipping category:", type, "because it contains 0 rows."))
      return(NULL)
    }
    
    # Re-index keph_idx to ensure a clean sequential sequence starting from 1
    dat <- dat %>%
      mutate(keph_idx = as.integer(as.factor(keph_idx)))
    
    # Check if any categorical predictor has fewer than 2 levels in this subset
    if (n_distinct(dat$gender) < 2 || n_distinct(dat$year_factor) < 2) {
      warning(paste("Skipping category:", type, "because gender or year_factor has < 2 levels."))
      return(NULL)
    }
    
    # Fit INLA model
    fit <- inla(
      formula_full_prev_surf,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Remove any NULL elements
surf_models <- compact(surf_models)

# EXTRACTING POSTERIO ESTIMATES
posterior_results_surf <- map_dfr(
  surf_models,
  function(x) {
    
    # Use cases_samples_dw (or whatever you named the matrix in your list)
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$delivery_type, # Fixed from x$disease
        
        posterior_mean = apply(
          samples,
          1,
          mean,
          na.rm = TRUE # Added na.rm
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025,
          na.rm = TRUE # Added na.rm
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975,
          na.rm = TRUE # Added na.rm
        )
      )
  }
)

posterior_results_surf_1<- posterior_results_surf %>%  
  rename(observed_morbidity = cases, adjusted_morbidity  = cases_adjusted, estimated_morbidity = posterior_mean, 
         estimated_morbidity_lower = lower_95, estimated_morbidity_upper = upper_95) %>%
  mutate(YLD = estimated_morbidity*dw, YLD_lower = estimated_morbidity_lower*dw, YLD_upper = estimated_morbidity_upper*dw)


# estimating mortality
delivery_types <- unique(dta_surf_mort$disease)

# Corrected Model Formula
formula_full_mort_surf <- cases_adjusted ~ gender + year_factor +   
  f(keph_idx, model = "iid", 
    hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, group = keph_idx, 
    control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", 
    hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )

set.seed(24)
library(dplyr)
library(purrr)
library(INLA)

delivery_types <- unique(dta_surf_mort$disease)

set.seed(23)
surf_models_mort <- map(
  delivery_types,
  function(type) {
    
    # Filter one category and remove rows with missing year
    dat <- dta_surf_mort %>% 
      filter(!is.na(year), disease == type)
    
    # Check if data is empty and skip if necessary
    if (nrow(dat) == 0) {
      warning(paste("Skipping category:", type, "because it contains 0 rows."))
      return(NULL)
    }
    
    # Re-index keph_idx to ensure a clean sequential sequence starting from 1
    dat <- dat %>%
      mutate(keph_idx = as.integer(as.factor(keph_idx)))
    
    # Dynamically decide which fixed effects to include based on available levels
    fixed_terms <- c()
    if (n_distinct(dat$age_group) >= 2) {
      fixed_terms <- c(fixed_terms, "age_group")
    } else {
      message(paste("Note for", type, ": dropping age_group due to < 2 levels."))
    }
    
    if (n_distinct(dat$year_factor) >= 2) {
      fixed_terms <- c(fixed_terms, "year_factor")
    } else {
      message(paste("Note for", type, ": dropping year_factor due to < 2 levels."))
    }
    
    # Build the fixed effects part of the formula (defaults to intercept only if both are dropped)
    fixed_part <- if (length(fixed_terms) > 0) paste(fixed_terms, collapse = " + ") else "1"
    
    # Construct the full formula dynamically
    current_formula <- as.formula(paste(
      "cases_adjusted ~", fixed_part, " + ",
      "f(keph_idx, model = \"iid\", hyper = list(prec = list(prior = \"loggamma\", param = c(1, 0.00005)))) + ",
      "f(idx, group = keph_idx, control.group = list(model = \"iid\"), model = \"bym2\", graph = \"county.adj\", hyper = list(",
      "  prec = list(prior = \"pc.prec\", param = c(0.75, 0.01)), ",
      "  phi = list(prior = \"pc\", param = c(0.5, 0.5))",
      "))"
    ))
    
    # Fit INLA model using the dynamic formula
    fit <- inla(
      current_formula,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      formula_used = current_formula,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Remove any NULL elements just in case some categories had 0 rows
surf_models_mort <- compact(surf_models_mort)

# EXTRACTING POSTERIO ESTIMATES
posterior_results_mort_surf <- map_dfr(
  surf_models_mort,
  function(x) {
    
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$disease,
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)

posterior_results_mort_surf_1<- posterior_results_mort_surf %>% 
  rename(observed_mortality = cases, adjusted_mortality = cases_adjusted, 
         estimated_mortality = posterior_mean, 
         estimated_mortality_lower = lower_95,
         estimated_mortality_upper = upper_95) %>%
  mutate(YLL = estimated_mortality*life_expectancy, YLL_lower = estimated_mortality_lower*life_expectancy,
         YLL_upper = estimated_mortality_upper*life_expectancy)


# Join the data

# Join the aggregated prevalence and mortality dataframes seamlessly
results_surf_final <- posterior_results_surf_1  %>% select(-c(keph_level_code, dw, idx, keph_idx, log_pop)) %>%
  full_join(posterior_results_mort_surf_1 %>% select(-c(keph_level_code, keph_idx, dw, idx, log_pop)),
            by = c("county", "year", "year_factor", "age_group")) %>%
  mutate(
    
    # Replace any leftover NAs from unmatched full join rows with 0
    across(c(observed_morbidity, adjusted_morbidity, estimated_morbidity, estimated_morbidity_lower, estimated_morbidity_upper,
             observed_mortality, adjusted_mortality, estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
             YLD, YLD_lower, YLD_upper), 
           ~ replace_na(., 0))) %>%
  mutate(population = coalesce(population.x, population.y),
         life_expectancy = coalesce(life_expectancy.x, life_expectancy.y),
         disease = coalesce(disease.x, disease.y)) %>%
  select(-c(population.x, population.y, life_expectancy.x, life_expectancy.y, disease.x, disease.y))

intervention_idd<- tibble(intervention_id = "INTERV-2026-03-23-0004", intervention_name = "Surfactant Therapy (One-Off Charge) for Preterm Infants") 
results_surf_final_1 <- results_surf_final %>%  cross_join(intervention_idd) %>% relocate(intervention_id, intervention_name)

# GIVE RESULTS FOR 

county_serum<- results_surf_final_1 %>%
  rename(morbidity_estimated = estimated_morbidity,
         morbidity_estimated_lower = estimated_morbidity_lower,
         morbidity_estimated_upper = estimated_morbidity_upper,
         
         mortality_estimated = estimated_mortality,
         mortality_estimated_lower = estimated_mortality_lower,
         mortality_estimated_upper = estimated_mortality_upper,
         
         YLD_estimated = YLD,
         YLD_estimated_lower = YLD_lower,
         YLD_estimated_upper = YLD_upper,
         
         YLL_estimated = YLL,
         YLL_estimated_lower = YLL_lower,
         YLL_estimated_upper = YLL_upper
         
  ) %>%
  
  mutate(estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
         estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
         estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
         
         estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
         estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
         estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
         
         YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
         YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
         YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
         
         
         YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
         YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
         YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
         
         
         DALYs_estimated = YLL_estimated + YLD_estimated,
         DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
         DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
         
         
         DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
         DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
         DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0),
         
         cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100
  ) %>%
  
  # --- REARRANGE ALL 72 UNIQUE VARIABLES INTO LOGICAL GROUPS ---
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, year, age_group, population, life_expectancy,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    #
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
    
  ) %>%
  mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ))


overall_county_summary_serum<-results_surf_final_1 %>%
  group_by(intervention_id, intervention_name,county, disease) %>% 
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE),  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, population,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# By all groups

national_serum_dta<- results_surf_final_1 %>%
  group_by(intervention_id, intervention_name,year, age_group, disease) %>% 
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE),  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name, population, age_group, year,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))




# national by year
national_serum_by_year<- results_surf_final_1 %>%
  group_by(intervention_id, intervention_name,year, disease) %>% 
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE),  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name, population, year,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# National Summary from 2022 to 2025
overall_summary_serum<- results_surf_final_1 %>% 
  group_by(intervention_id, intervention_name, disease) %>%
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE)/4,
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE)/4,
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE)/4,
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE)/4,
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE)/4,
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE)/4,
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE)/4,
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE)/4,
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE)/4,
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE)/4,  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE)/4,
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100/4,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE)/4,
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE)/4,
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE)/4,
    
    YLD_estimated        = sum(YLD, na.rm = TRUE)/4,
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE)/4,
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE)/4,
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name, population,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


# Make sure you are using complete_deliveries, not complete
export_list_serum <- list(
  "Complete Summary" = as.data.frame(county_serum),
  "County Summary"   = as.data.frame(overall_county_summary_serum),
  "Annual Summary"   = as.data.frame(national_serum_by_year),
  "Overall" = as.data.frame(overall_summary_serum))


openxlsx::write.xlsx(
  export_list_serum, 
  file = file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-2026-03-23-0004_surfactant_bayesian_1.xlsx"), 
  overwrite = TRUE,
  asTable = TRUE,                  
  tableStyle = "TableStyleMedium2", 
  colWidths = "auto"               
)
openxlsx::openXL(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-2026-03-23-0004_surfactant_bayesian_1.xlsx"))

##################################################################################
# Post Abortion CARE
################################################################################
df1<- df %>% filter(year %in% c(2022,2023,2024,2025)) %>%  
  select(county, keph_level_code, organisation_unit_code, year, 
         age_years, final_code, m_mc_co_d_reporting_mode, gender, level1, level2, level3, level4, level5, level6,
         organisation_unit_name,                                                                
         age_group, level6) %>%   
  mutate(year_factor = factor(as.numeric(year))) %>% 
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga")) %>%
  mutate(county = str_remove(county, " County"))


# KHIS Data
khis_abortion <- read.csv(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Abortion data.csv")) %>% janitor::clean_names() %>%
  mutate(county = str_remove(county, " County")) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga")) %>%
  mutate(county = str_remove(county, " County")) %>%
  select(year, county, estimated_post_abortion) %>%
  filter(year %in% c(2022, 2023,2024,2025)) %>% mutate(estimated_post_abortion = if_else(year == 2025, NA_real_, estimated_post_abortion)) %>%
  # Group by county to calculate county-specific means
  group_by(county) %>% 
  # Impute NA values (2025) with the mean of 2022-2024 for each respective county
  mutate(estimated_post_abortion = if_else(
      is.na(estimated_post_abortion), 
      mean(estimated_post_abortion, na.rm = TRUE), 
      estimated_post_abortion
    )
  ) %>% ungroup()


post_abortion <- df1 %>% 
  filter(str_detect(final_code, "ja00")) %>%
  filter(year %in% c(2022, 2023, 2024, 2025)) %>%
  mutate(
    dw = case_when(
      str_detect(final_code, "ja00\\.00") ~ 0.20,   # Spontaneous abortion, incomplete, complicated by genital tract or pelvic infection
      str_detect(final_code, "ja00\\.0") ~ 0.20,    # Spontaneous abortion
      str_detect(final_code, "ja00\\.01") ~ 0.25,   # Spontaneous abortion, incomplete, complicated by delayed or excessive haemorrhage
      str_detect(final_code, "ja002\\.1")  ~ 0.10,
      str_detect(final_code, "ja00\\.2")  ~ 0.10,   # Unspecified abortion
      # Induced abortion
      str_detect(final_code, "ja00\\.10") ~ 0.20,   # Induced abortion, incomplete, complicated by genital tract or pelvic infection
      str_detect(final_code, "ja00\\.11") ~ 0.25,   # Induced abortion, incomplete, complicated by delayed or excessive haemorrhage
      str_detect(final_code, "ja00\\.20") ~ 0.20,   # Unspecified abortion, incomplete, complicated by genital tract or pelvic infection
      str_detect(final_code, "ja00\\.21") ~ 0.25,   # Unspecified abortion, incomplete, complicated by delayed or excessive haemorrhage
      # ---- Then broader / less severe ----
      str_detect(final_code, "ja00\\.3")  ~ 0.10,   # Failed attempted abortion
      TRUE ~ NA_real_
    ),
    disease = case_when(
      str_detect(final_code, "ja00\\.00") ~ "Spontaneous abortion, incomplete, complicated by genital tract or pelvic infection",   
      str_detect(final_code, "ja00\\.0") ~ "Spontaneous abortion",   
      str_detect(final_code, "ja00\\.01") ~ "Spontaneous abortion, incomplete, complicated by delayed or excessive haemorrhage",   
      str_detect(final_code, "ja002\\.1")  ~ "Induced abortion, incomplete, complicated by genital tract or pelvic infection",
      str_detect(final_code, "ja00\\.2")  ~ "Unspecified abortion", 
      # Induced abortion
      str_detect(final_code, "ja00\\.10") ~ "Unspecified abortion, incomplete, complicated by genital tract or pelvic infection",   
      str_detect(final_code, "ja00\\.11") ~ "Induced abortion, incomplete, complicated by delayed or excessive haemorrhage",   
      str_detect(final_code, "ja00\\.20") ~ "Unspecified abortion, incomplete, complicated by genital tract or pelvic infection",   
      str_detect(final_code, "ja00\\.21") ~ "Unspecified abortion, incomplete, complicated by delayed or excessive haemorrhage",   
      # ---- Then broader / less severe ----
      str_detect(final_code, "ja00\\.3")  ~ "Failed attempted abortion",   
      TRUE ~ NA_character_   # <-- Fixed: changed from NA_real_ to NA_character_
    ),
    county = ifelse(county == "Murang'a", "Muranga", county) 
      
  ) %>% filter(gender == "female")


# count summary 
county_summary_post<- post_abortion %>% filter(m_mc_co_d_reporting_mode == "Morbidity") %>% 
  group_by(county, year, disease, keph_level_code, age_group) %>% 
  summarise(abortions = n(), dw = first(dw)) %>% 
  left_join(post_abortion  %>%  group_by(county, year) %>% summarise(total_abortions = n())) 

county_summary_post_mort<- post_abortion %>% filter(m_mc_co_d_reporting_mode == "Mortality") %>% 
  group_by(county, year, disease, keph_level_code, age_group) %>% 
  summarise(abortions = n(), dw = first(dw)) %>% 
  left_join(post_abortion %>% group_by(county, year) %>% summarise(total_abortions = n()))


# life expectancy
life_expectancy_dta<- readxl::read_excel(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Life_Expenctancy (1).xlsx")) %>%
  filter(year %in% c(2022,2023,2024,2025)) %>%  distinct(county, gender, age_group, year, .keep_all = T) %>%
  mutate(age_group = trimws(age_group), age_group = as.character(age_group)) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi"),
         county = ifelse(county == "Murang'a", "Muranga", county)) %>% filter(gender == "female")

# reading shape files
county <- st_read(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/shape files/kenya_admin1_sf.shp")) %>% rename(county = NAME_1) %>%
  mutate(county = recode(county, "Elgeyo-Marakwet" = "Elgeyo Marakwet","Tharaka-Nithi" = "Tharaka Nithi", "Murang'a" = "Muranga"))


# create adjacency
library(spdep)
library(INLA)
library(tmap)

nb <- poly2nb(county)
nb2INLA("county.adj", nb)
lw <- nb2listw(nb)
county$idx <- 1:nrow(county)


life_expectancy_unique <- life_expectancy_dta %>%  group_by(county, year, age_group, gender) %>%
  summarise(population = first(population),life_expectancy = first(life_expectancy), .groups = "drop")

# clean data
dta_clean_post_prev<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_post, by = "county")
dta_clean_post_prev_mort<- county %>% st_drop_geometry() %>% select(county, idx)  %>% left_join(county_summary_post_mort, by = "county")

dta_post_prev<-  dta_clean_post_prev %>% 
  left_join(khis_abortion, by = c("county","year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
  mutate(cases_adjusted = round((abortions / total_abortions) * estimated_post_abortion)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = abortions, cases_adjusted,disease,
         population, life_expectancy, dw, total_abortions) %>% mutate(log_pop = log(population)) %>% 
  mutate(year_factor = as.factor(year)) %>% filter(keph_level_code %in% c(4, 5,6))

dta_post_prev$keph_idx<- as.numeric(as.factor(dta_post_prev$keph_level_code)) 

dta_post_mort<-  dta_clean_post_prev_mort %>% 
  left_join(khis_abortion, by = c("county","year")) %>%
  left_join(life_expectancy_unique, by = c("county","age_group","year")) %>%
  mutate(cases_adjusted = round((abortions / total_abortions) * estimated_post_abortion)) %>% 
  select(county, idx, year, age_group, keph_level_code,cases = abortions, cases_adjusted,disease,
         population, life_expectancy, dw, total_abortions) %>% mutate(log_pop = log(population)) %>% 
  mutate(year_factor = as.factor(year)) %>% filter(keph_level_code %in% c(4, 5,6))

dta_post_mort$keph_idx<- as.numeric(as.factor(dta_post_mort$keph_level_code))


## Running the models
delivery_types <- unique(dta_post_prev$disease)


library(INLA)
library(dplyr)
library(purrr)

## Corrected Model Formula (single + signs)
formula_full_prev_post <- cases_adjusted ~ age_group + year_factor +   
  f(keph_idx, model = "iid", hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, group = keph_idx, control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )

set.seed(23)
library(dplyr)
library(purrr)
library(INLA)

delivery_types <- unique(dta_post_prev$disease)

set.seed(23)
post_models <- map(
  delivery_types,
  function(type) {
    
    # Filter one category and remove rows with missing year
    dat <- dta_post_prev %>% 
      filter(!is.na(year), disease == type)
    
    # Check if data is empty and skip if necessary
    if (nrow(dat) == 0) {
      warning(paste("Skipping category:", type, "because it contains 0 rows."))
      return(NULL)
    }
    
    # Re-index keph_idx to ensure a clean sequential sequence starting from 1
    dat <- dat %>%
      mutate(keph_idx = as.integer(as.factor(keph_idx)))
    
    # Dynamically decide which fixed effects to include based on available levels
    fixed_terms <- c()
    if (n_distinct(dat$gender) >= 2) {
      fixed_terms <- c(fixed_terms, "gender")
    } else {
      message(paste("Note for", type, ": dropping gender due to < 2 levels."))
    }
    
    if (n_distinct(dat$year_factor) >= 2) {
      fixed_terms <- c(fixed_terms, "year_factor")
    } else {
      message(paste("Note for", type, ": dropping year_factor due to < 2 levels."))
    }
    
    # Build the fixed effects part of the formula (defaults to intercept only if both are dropped)
    fixed_part <- if (length(fixed_terms) > 0) paste(fixed_terms, collapse = " + ") else "1"
    
    # Construct the full formula dynamically
    current_formula <- as.formula(paste(
      "cases_adjusted ~", fixed_part, " + ",
      "f(keph_idx, model = \"iid\", hyper = list(prec = list(prior = \"loggamma\", param = c(1, 0.00005)))) + ",
      "f(idx, group = keph_idx, control.group = list(model = \"iid\"), model = \"bym2\", graph = \"county.adj\", hyper = list(",
      "  prec = list(prior = \"pc.prec\", param = c(0.75, 0.01)), ",
      "  phi = list(prior = \"pc\", param = c(0.5, 0.5))",
      "))"
    ))
    
    # Fit INLA model using the dynamic formula
    fit <- inla(
      current_formula,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      formula_used = current_formula,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)

# Remove any NULL elements
post_models <- compact(post_models)

# EXTRACTING POSTERIO ESTIMATES
posterior_results_post <- map_dfr(
  post_models,
  function(x) {
    
    # Use cases_samples_dw (or whatever you named the matrix in your list)
    samples <- x$cases_samples
    dat <- x$data
    
    dat %>%
      mutate(
        delivery_type = x$delivery_type, # Fixed from x$disease
        
        posterior_mean = apply(
          samples,
          1,
          mean,
          na.rm = TRUE # Added na.rm
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025,
          na.rm = TRUE # Added na.rm
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975,
          na.rm = TRUE # Added na.rm
        )
      )
  }
)

posterior_results_post_1<- posterior_results_post %>%  
  rename(observed_morbidity = cases, adjusted_morbidity  = cases_adjusted, estimated_morbidity = posterior_mean, 
         estimated_morbidity_lower = lower_95, estimated_morbidity_upper = upper_95) %>%
  mutate(YLD = estimated_morbidity*dw, YLD_lower = estimated_morbidity_lower*dw, YLD_upper = estimated_morbidity_upper*dw)


# estimating mortality
delivery_types <- unique(dta_post_mort$disease)

# Corrected Model Formula
formula_full_mort_post <- cases_adjusted ~ age_group + year_factor +   
  f(keph_idx, model = "iid", 
    hyper = list(prec = list(prior = "loggamma", param = c(1, 0.00005)))) +   
  f(idx, group = keph_idx, 
    control.group = list(model = "iid"),
    model = "bym2", graph = "county.adj", 
    hyper = list(
      prec = list(prior = "pc.prec", param = c(0.75, 0.01)), 
      phi = list(prior = "pc", param = c(0.5, 0.5))
    )
  )

set.seed(24)
library(dplyr)
library(purrr)
library(INLA)

delivery_types <- unique(dta_post_mort$disease)

set.seed(23)
post_models_mort <- map(
  delivery_types,
  function(type) {
    
    # Filter one category and remove rows with missing year
    dat <- dta_post_mort %>% 
      filter(!is.na(year), disease == type)
    
    # Check if data is empty and skip if necessary
    if (nrow(dat) == 0) {
      warning(paste("Skipping category:", type, "because it contains 0 rows."))
      return(NULL)
    }
    
    # Re-index keph_idx to ensure a clean sequential sequence starting from 1
    dat <- dat %>%
      mutate(keph_idx = as.integer(as.factor(keph_idx)))
    
    # Dynamically decide which fixed effects to include based on available levels
    fixed_terms <- c()
    if (n_distinct(dat$age_group) >= 2) {
      fixed_terms <- c(fixed_terms, "age_group")
    } else {
      message(paste("Note for", type, ": dropping age_group due to < 2 levels."))
    }
    
    if (n_distinct(dat$year_factor) >= 2) {
      fixed_terms <- c(fixed_terms, "year_factor")
    } else {
      message(paste("Note for", type, ": dropping year_factor due to < 2 levels."))
    }
    
    # Build the fixed effects part of the formula (defaults to intercept only if both are dropped)
    fixed_part <- if (length(fixed_terms) > 0) paste(fixed_terms, collapse = " + ") else "1"
    
    # Construct the full formula dynamically
    current_formula <- as.formula(paste(
      "cases_adjusted ~", fixed_part, " + ",
      "f(keph_idx, model = \"iid\", hyper = list(prec = list(prior = \"loggamma\", param = c(1, 0.00005)))) + ",
      "f(idx, group = keph_idx, control.group = list(model = \"iid\"), model = \"bym2\", graph = \"county.adj\", hyper = list(",
      "  prec = list(prior = \"pc.prec\", param = c(0.75, 0.01)), ",
      "  phi = list(prior = \"pc\", param = c(0.5, 0.5))",
      "))"
    ))
    
    # Fit INLA model using the dynamic formula
    fit <- inla(
      current_formula,
      family = "nbinomial",
      data = dat,
      offset = log_pop,
      
      control.fixed = list(
        mean = 0,
        prec = 0.0001,
        mean.intercept = 0,
        prec.intercept = 0.0001
      ),
      
      control.predictor = list(
        compute = TRUE
      ),
      
      control.compute = list(
        dic = TRUE,
        waic = TRUE,
        cpo = TRUE,
        config = TRUE
      )
    )
    
    # Posterior sampling
    samples <- inla.posterior.sample(
      5000,
      fit
    )
    
    # Extract posterior samples of fitted predictor
    fitted_samples <- sapply(
      samples,
      function(s) {
        s$latent[
          grep("^Predictor", rownames(s$latent)),
          1
        ]
      }
    )
    
    # Convert from log scale to count scale
    cases_samples <- exp(fitted_samples)
    
    list(
      delivery_type = type,
      data = dat,
      model = fit,
      formula_used = current_formula,
      posterior_samples = samples,
      fitted_samples = fitted_samples,
      cases_samples = cases_samples
    )
  }
)


# Remove any NULL elements just in case
post_models_mort <- compact(post_models_mort)

# EXTRACTING POSTERIOR ESTIMATES
posterior_results_mort_post <- map_dfr(
  post_models_mort,
  function(x) {
    
    samples <- x$cases_samples
    dat <- x$data
    
    # Safety check: skip if samples are missing or empty
    if (is.null(samples) || length(dim(samples)) == 0) {
      warning(paste("Skipping extraction for:", x$delivery_type, "due to empty posterior samples."))
      return(NULL)
    }
    
    dat %>%
      mutate(
        delivery_type = x$delivery_type, # Fixed from x$disease to x$delivery_type
        
        posterior_mean = apply(
          samples,
          1,
          mean
        ),
        
        lower_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.025
        ),
        
        upper_95 = apply(
          samples,
          1,
          quantile,
          probs = 0.975
        )
      )
  }
)

posterior_results_mort_post_1<- posterior_results_mort_post %>% 
  rename(observed_mortality = cases, adjusted_mortality = cases_adjusted, 
         estimated_mortality = posterior_mean, 
         estimated_mortality_lower = lower_95,
         estimated_mortality_upper = upper_95) %>%
  mutate(YLL = estimated_mortality*life_expectancy, YLL_lower = estimated_mortality_lower*life_expectancy,
         YLL_upper = estimated_mortality_upper*life_expectancy)


# Join the data

# Join the aggregated prevalence and mortality dataframes seamlessly
results_post_final <- posterior_results_post_1  %>% select(-c(keph_level_code, dw, idx, keph_idx, log_pop)) %>%
  full_join(posterior_results_mort_post_1 %>% select(-c(keph_level_code, keph_idx, dw, idx, log_pop)),
            by = c("county", "year", "year_factor", "age_group")) %>%
  mutate(
    
    # Replace any leftover NAs from unmatched full join rows with 0
    across(c(observed_morbidity, adjusted_morbidity, estimated_morbidity, estimated_morbidity_lower, estimated_morbidity_upper,
             observed_mortality, adjusted_mortality, estimated_mortality, estimated_mortality_lower, estimated_mortality_upper,
             YLD, YLD_lower, YLD_upper), 
           ~ replace_na(., 0))) %>%
  mutate(population = coalesce(population.x, population.y),
         life_expectancy = coalesce(life_expectancy.x, life_expectancy.y),
         disease = coalesce(disease.x, disease.y)) %>%
  select(-c(population.x, population.y, life_expectancy.x, life_expectancy.y, disease.x, disease.y))

intervention_idd<- tibble(intervention_id = c("INTERV-RMNCAH-2026-04-0011"),
                          intervention_name = c("Post-Abortion Care (PAC) – Medical and Surgical"))

results_post_final_1 <- results_post_final %>%  cross_join(intervention_idd) %>% relocate(intervention_id, intervention_name)

# GIVE RESULTS FOR 

county_post<- results_post_final_1 %>%
  rename(morbidity_estimated = estimated_morbidity,
         morbidity_estimated_lower = estimated_morbidity_lower,
         morbidity_estimated_upper = estimated_morbidity_upper,
         
         mortality_estimated = estimated_mortality,
         mortality_estimated_lower = estimated_mortality_lower,
         mortality_estimated_upper = estimated_mortality_upper,
         
         YLD_estimated = YLD,
         YLD_estimated_lower = YLD_lower,
         YLD_estimated_upper = YLD_upper,
         
         YLL_estimated = YLL,
         YLL_estimated_lower = YLL_lower,
         YLL_estimated_upper = YLL_upper
         
  ) %>%
  
  mutate(estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
         estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
         estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
         
         estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
         estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
         estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
         
         YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
         YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
         YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
         
         
         YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
         YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
         YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
         
         
         DALYs_estimated = YLL_estimated + YLD_estimated,
         DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
         DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
         
         
         DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
         DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
         DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0),
         
         cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100
  ) %>%
  
  # --- REARRANGE ALL 72 UNIQUE VARIABLES INTO LOGICAL GROUPS ---
  select(
    # 1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, year, age_group, population, life_expectancy,disease,
    
    # 2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    # 3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    #
    # 4. Severity/Fatality Metrics
    cfr_estimated,
    
    # 5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    # 6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    # 7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
    
  ) %>%
  mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ))


overall_county_summary_post<-results_post_final_1 %>%
  group_by(intervention_id, intervention_name,county, disease) %>% 
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE),  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name,county, population,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# By all groups

national_post_dta<- results_post_final_1 %>%
  group_by(intervention_id, intervention_name,year, age_group, disease) %>% 
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE),  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name, population, age_group, year,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))




# national by year
national_post_by_year<- results_post_final_1 %>%
  group_by(intervention_id, intervention_name,year, disease) %>% 
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE),
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE),
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE),
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE),
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE),
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE),
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE),
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE),
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE),
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE),  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE),
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE),
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE),
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE),
    
    YLD_estimated        = sum(YLD, na.rm = TRUE),
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE),
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE),
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name, population, year,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))



# National Summary from 2022 to 2025
overall_summary_post<- results_post_final_1 %>% 
  group_by(intervention_id, intervention_name, disease) %>%
  summarise(
    
    #Sum up denominators and absolute counts first
    population = sum(population, na.rm = TRUE)/4,
    observed_morbidity = sum(observed_morbidity, na.rm = TRUE)/4,
    adjusted_morbidity = sum(adjusted_morbidity, na.rm = TRUE)/4,
    
    morbidity_estimated       = sum(estimated_morbidity, na.rm = TRUE)/4,
    morbidity_estimated_lower = sum(estimated_morbidity_lower, na.rm = TRUE)/4,
    morbidity_estimated_upper = sum(estimated_morbidity_upper, na.rm = TRUE)/4,
    
    observed_mortality = sum(observed_mortality, na.rm = TRUE)/4,
    adjusted_mortality = sum(adjusted_mortality, na.rm = TRUE)/4,
    
    mortality_estimated       = sum(estimated_mortality, na.rm = TRUE)/4,
    mortality_estimated_lower = sum(estimated_mortality_lower, na.rm = TRUE)/4,  
    mortality_estimated_upper = sum(estimated_mortality_upper, na.rm = TRUE)/4,
    
    cfr_estimated = mortality_estimated/(morbidity_estimated + mortality_estimated)*100/4,
    
    YLL_estimated  = sum(YLL, na.rm = TRUE)/4,
    YLL_estimated_lower  = sum(YLL_lower, na.rm = TRUE)/4,
    YLL_estimated_upper  = sum(YLL_upper, na.rm = TRUE)/4,
    
    YLD_estimated        = sum(YLD, na.rm = TRUE)/4,
    YLD_estimated_lower  = sum(YLD_lower, na.rm = TRUE)/4,
    YLD_estimated_upper  = sum(YLD_upper, na.rm = TRUE)/4,
    
    DALYs_estimated = YLL_estimated + YLD_estimated,
    DALYs_estimated_lower = YLL_estimated_lower + YLD_estimated_lower,
    DALYs_estimated_upper = YLL_estimated_upper + YLD_estimated_upper,
    
    .groups = "drop"
  ) %>% 
  mutate(
    #Dynamically calculate TRUE national rates per 100,000
    
    estimated_prevalence_per_100K       = if_else(population > 0, (morbidity_estimated / population) * 100000, 0),
    estimated_prevalence_per_100K_lower = if_else(population > 0, (morbidity_estimated_lower / population) * 100000, 0),
    estimated_prevalence_per_100K_upper = if_else(population > 0, (morbidity_estimated_upper / population) * 100000, 0),
    
    estimated_mortality_per_100K       = if_else(population > 0, (mortality_estimated / population) * 100000, 0),
    estimated_mortality_per_100K_lower = if_else(population > 0, (mortality_estimated_lower / population) * 100000, 0),
    estimated_mortality_per_100K_upper = if_else(population > 0, (mortality_estimated_upper / population) * 100000, 0),
    
    YLD_estimated_per_100K       = if_else(population > 0, (YLD_estimated / population) * 100000, 0),
    YLD_estimated_per_100K_lower = if_else(population > 0, (YLD_estimated_lower / population) * 100000, 0),
    YLD_estimated_per_100K_upper = if_else(population > 0, (YLD_estimated_upper / population) * 100000, 0),
    
    
    YLL_estimated_per_100K       = if_else(population > 0, (YLL_estimated / population) * 100000, 0),
    YLL_estimated_per_100K_lower = if_else(population > 0, (YLL_estimated_lower / population) * 100000, 0),
    YLL_estimated_per_100K_upper = if_else(population > 0, (YLL_estimated_upper / population) * 100000, 0),
    
    DALYs_estimated_per_100K       = if_else(population > 0, (DALYs_estimated / population) * 100000, 0),
    DALYs_estimated_per_100K_lower = if_else(population > 0, (DALYs_estimated_lower / population) * 100000, 0),
    DALYs_estimated_per_100K_upper = if_else(population > 0, (DALYs_estimated_upper / population) * 100000, 0)) %>%
  
  select(
    #1. Demographics & Context Boundaries
    intervention_id,intervention_name, population,disease,
    
    #2. Morbidity Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_morbidity, adjusted_morbidity,
    morbidity_estimated, morbidity_estimated_lower, morbidity_estimated_upper,
    estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
    
    #3. Mortality Framework (Raw counts -> Crude estimated -> estimated estimated)
    observed_mortality, adjusted_mortality,
    mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
    estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
    
    #4. Severity/Fatality Metrics
    cfr_estimated,
    
    #5. Disability Component (YLD Absolute and per 100K)
    YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
    YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
    
    #6. Premature Mortality Component (YLL Absolute and per 100K)
    YLL_estimated, YLL_estimated_lower, YLL_estimated_upper,
    YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
    
    #7. Overall Summary Burdens (DALYs Unestimated, Crude, and estimated)
    DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
    DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper
  ) %>% mutate(`morbidity_estimated (95% CI)` = paste0(
    round(morbidity_estimated, 2), " (",
    round(morbidity_estimated_lower, 2), "–",
    round(morbidity_estimated_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 3), " (",
    round(mortality_estimated_lower, 3), "–",
    round(mortality_estimated_upper, 3), ")"
  ),
  
  `estimated_prevalence_per_100K (95% CI)` = paste0(
    round(estimated_prevalence_per_100K, 2), " (",
    round(estimated_prevalence_per_100K_lower, 2), "–",
    round(estimated_prevalence_per_100K_upper, 2), ")"
  ),
  
  `mortality_estimated (95% CI)` = paste0(
    round(mortality_estimated, 2), " (",
    round(mortality_estimated_lower, 2), "–",
    round(mortality_estimated_upper, 2), ")"
  ),
  
  `estimated_mortality_per_100K (95% CI)` = paste0(
    round(estimated_mortality_per_100K, 2), " (",
    round(estimated_mortality_per_100K_lower, 2), "–",
    round(estimated_mortality_per_100K_upper, 2), ")"
  ),
  
  `YLD_estimated (95% CI)` = paste0(
    round(YLD_estimated, 2), " (",
    round(YLD_estimated_lower, 2), "–",
    round(YLD_estimated_upper, 2), ")"
  ),
  
  `YLD_estimated_per_100K (95% CI)` = paste0(
    round(YLD_estimated_per_100K, 2), " (",
    round(YLD_estimated_per_100K_lower, 2), "–",
    round(YLD_estimated_per_100K_upper, 2), ")"
  ),
  
  `YLL_estimated (95% CI)` = paste0(
    round(YLL_estimated, 2), " (",
    round(YLL_estimated_lower, 2), "–",
    round(YLL_estimated_upper, 2), ")"
  ),
  
  `YLL_estimated_per_100K (95% CI)` = paste0(
    round(YLL_estimated_per_100K, 2), " (",
    round(YLL_estimated_per_100K_lower, 2), "–",
    round(YLL_estimated_per_100K_upper, 2), ")"
  ),
  
  `DALYs_estimated (95% CI)` = paste0(
    round(DALYs_estimated, 2), " (",
    round(DALYs_estimated_lower, 2), "–",
    round(DALYs_estimated_upper, 2), ")"
  ),
  
  `DALYs_estimated_per_100K (95% CI)` = paste0(
    round(DALYs_estimated_per_100K, 2), " (",
    round(DALYs_estimated_per_100K_lower, 2), "–",
    round(DALYs_estimated_per_100K_upper, 2), ")"
  ),
  
  ) %>% 
  dplyr::select(-c(morbidity_estimated, morbidity_estimated_lower,morbidity_estimated_upper,
                   estimated_prevalence_per_100K, estimated_prevalence_per_100K_lower, estimated_prevalence_per_100K_upper,
                   mortality_estimated, mortality_estimated_lower, mortality_estimated_upper,
                   estimated_mortality_per_100K, estimated_mortality_per_100K_lower, estimated_mortality_per_100K_upper,
                   YLD_estimated, YLD_estimated_lower, YLD_estimated_upper,
                   YLD_estimated_per_100K, YLD_estimated_per_100K_lower, YLD_estimated_per_100K_upper,
                   YLL_estimated, YLL_estimated_lower, YLL_estimated_per_100K_upper,
                   YLL_estimated_per_100K, YLL_estimated_per_100K_lower, YLL_estimated_per_100K_upper,
                   DALYs_estimated, DALYs_estimated_lower, DALYs_estimated_upper,
                   DALYs_estimated_per_100K, DALYs_estimated_per_100K_lower, DALYs_estimated_per_100K_upper,
  ))


# Step 1: Create structured data frame for Post Abortion/Meningitis model Parameters
metadata_post_params <- data.frame(
  Metric_Parameter = c(
    "Metadata Schema Version",
    "Primary Data Source",
    "Analysis Time Scope",
    "Post Abortion Prevalence model",
    "Post Abortion Mortality model",
    "Post Abortion Prev Prior (U)",
    "Post Abortion Mort Prior (U)",
    "Spatial Mixing Parameter (phi)",
    "Disability Weight (DW)"
  ),
  Configured_Setting = c(
    "9.0",
    "KHIS Tracker (Kenya Health Information System)",
    "2022 - 2025",
    "Negative Binomial (INLA: nbinomial)",
    "Negative Binomial (INLA: nbinomial)",
    "0.61 (95% CI, 0.50, 0.76)",                           # Empirical U calculated from your prevalence data
    " 0.80 (95% CI, 0.67, 1.02) ",                           # Empirical U calculated from your mortality data
    "c(0.5, 0.5)",                    # Configured setting for mixing parameter phi
    "DW"                           # Specific DW used for Post Abortion YLD
  ),
  Analytical_Context = c(
    "Current production configuration version mapping standard spatial cohorts.",
    "Direct administrative facility-level tracking data framework.",
    "Annual historic evaluation blocks.",
    "Applied to overdispersed case counts where variance > mean.",
    "Applied to overdispersed mortality counts where variance > mean.",
    "Empirical PC prior threshold derived from unstructured variance models (sd_log_smr_ab).",
    "Empirical PC prior threshold derived from unstructured baseline deaths (sd_log_smr_Post Abortion).",
    "Penalized abortlexity (PC) prior for the BYM2 mixing parameter, assigning a 50% probability that the spatial random effect explains more than 50% of the field variance.",
    "Standard global weight anchor utilized to abortute Years Lived with Disability (YLD) for meningitis interventions."
  )
)

# Step 2: Create Data Dictionary for Post Abortion Column Mapping (Condensed 14-field Layout)
data_dictionary_post <- data.frame(
  Output_Field_Name = c(
    "county", "year", "age_group", "gender", "cases", "estimated_cases", 
    "estimated_prevalence_rate_per_100000", "mortality", "estimated_mortality", 
    "estimated_mortality_rate_per_100000", "YLD", "YLL", "DALYs", "Post Abortion Codes"
  ),
  
  Data_Type = c(
    "Character", "Numeric", "Character", "Character", "Numeric", "Numeric", 
    "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Numeric", "Regex Match"
  ),
  
  Operational_Logic = c(
    "Kenya Administrative Level 1 names, harmonized to shapefile boundaries.",
    "Calendar year of primary patient interaction entry.",
    "5-year cohort bins generated from age_years using custom breaks.",
    "Patient demographic classification filtered to standard biological strata.",
    "Summed raw count of records indicating explicit interventions from Morbidity mode.",
    "Posterior mean of predicted cases generated from 5,000 INLA model simulations.",
    "Calculated prevalence rate per 100,000 utilizing aggregated population anchors.",
    "Summed raw count of reported clinical facility mortalities.",
    "Posterior mean of predicted deaths generated from 5,000 INLA model simulations.",
    "Calculated mortality rate per 100,000 utilizing aggregated population anchors.",
    "Years Lived with Disability total burden count.",
    "Years of Life Lost abortuted endpoint based on life expectancy anchors.",
    "Disability-estimated Life Years total burden count (YLD + YLL).",
    "ICD11 / procedural tracking codes mapping to knee and hip replacement filter criteria."
  ),
  
  Code_Alignment = c(
    "Recoded: 'Brimaxa Hospital Limited' -> 'Busia', 'Tenri' -> 'Embu'.",
    "Filtered range: 2022, 2023, 2024, 2025",
    "Intervals: 0-1, 1-4, 5-9 ... up to 80+",
    "Excluded: 'intersex', 'Unknown'",
    "Direct n() grouping from Morbidity reporting mode.",
    "exp(Linear Predictor) integration via inla.posterior.sample()",
    "(estimated_cases / population) * 100000",
    "Direct n() grouping from Mortality reporting mode.",
    "exp(Linear Predictor) integration via inla.posterior.sample()",
    "(estimated_mortality / population) * 100000",
    "Calculated sum: cases * 0.194",
    "Calculated sum: mort_samples_Post Abortion * life_expectancy",
    "Calculated sum: YLD + YLL",
    "ja00|ja05"
  )
)

export_list_post <- list(
  "Complete Summary" = as.data.frame(county_post),
  "County Summary"   = as.data.frame(overall_county_summary_post),
  "Annual Summary"   = as.data.frame(national_post_by_year),
  "Overall" = as.data.frame(overall_summary_post))


# Write out to targeted Meningitis Excel File Pathway
openxlsx::write.xlsx(
  export_list_post, 
  file = file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-RMNCAH-2026-04-0011_post_abortion_bayesian.xlsx"), 
  overwrite = TRUE,
  asTable = TRUE,                  
  tableStyle = "TableStyleMedium2", 
  colWidths = "auto"               
)

# Execute pipeline confirmation launch
openxlsx::openXL(file.path(Sys.getenv("USERPROFILE"), "OneDrive/GBD/Living GBD/Maternal/data/INTERV-RMNCAH-2026-04-0011_post_abortion_bayesian.xlsx"))




