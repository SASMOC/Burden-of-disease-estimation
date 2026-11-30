# ==============================================================================
# SPATIAL-TEMPORAL BAYESIAN HIERARCHICAL MODEL FOR DISEASE MAPPING IN KENYA
# ==============================================================================

# 1. INSTALL AND LOAD REQUIRED PACKAGES ----------------------------------------
# Un-comment the lines below if you need to install these packages first.
# install.packages(c("tidyverse", "sf", "spdep", "brms", "tidybayes", "ggplot2"))
# install.packages("cmdstanr", repos = "https://r-universe.dev")
# cmdstanr::install_cmdstan() # Recommended for fast spatial computations

library(sf)
library(spdep)
library(brms)
library(tidyverse)
library(tidybayes)
library(ggplot2)

# Set seeds and options for reproducibility and speed
set.seed(42)
options(mc.cores = parallel::detectCores()) 

# 2. LOAD YOUR ACTUAL DATA AND SHAPEFILE ---------------------------------------
# [REPLACE THE PATHS BELOW WITH YOUR ACTUAL FILE PATHS]

# Load Kenya's 47 counties shapefile
# Ensure the column containing county names is clean (e.g., "Nairobi", "Mombasa")
kenya_shp <- st_read("kenya_shape_files/gadm41_KEN_1.shp") %>%
  rename(county = NAME_1) # Match the case/name exactly

# Load your facility disease case data
# facility_data <- read_csv("path_to_your_data/disease_data.csv")


# 3. CREATE SPATIAL WEIGHTS MATRIX FROM SHAPEFILE ------------------------------
# Arrange shapefile alphabetically to match data structures cleanly
kenya_shp <- kenya_shp %>% arrange(CC_1)

# Find contiguous neighbors (counties that share a border)
nb <- poly2nb(kenya_shp, row.names = kenya_shp$county)

# Convert neighbors list to a binary adjacency matrix for the CAR prior
spatial_weights <- nb2mat(nb, style = "B", zero.policy = TRUE)


# 4. DATA COMPILATION & STRATIFICATION (SIMULATED FOR DEMONSTRATION) -----------
# This section simulates what your actual aggregated data should look like.
# Each row represents a specific Demographic + Facility type profile per county/year.

counties_list <- kenya_shp$county
years_list <- c("2022", "2023", "2024", "2025")
genders_list <- c("Male", "Female")
age_groups <- c("0-1", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", 
                "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", 
                "70-74", "75-79", "80+")
keph_levels <- c("Level 2", "Level 3", "Level 4", "Level 5", "Level 6")
ownership_types <- c("Public", "Private", "NGO", "FBO")

# Building the baseline framework grid
analysis_data <- expand_grid(
  county = counties_list,
  year = years_list,
  gender = genders_list,
  age_cat = age_groups,
  keph_level = keph_levels,
  ownership = ownership_types
) %>%
  # Filter down to simulate only having data from your ~871 subset facilities
  sample_frac(0.15) %>% 
  mutate(
    # Convert structural variables to factors
    county = factor(county, levels = counties_list),
    year = as.numeric(year),
    age_cat = factor(age_cat, levels = age_groups),
    gender = factor(gender),
    keph_level = factor(keph_level),
    ownership = factor(ownership),
    
    # Add dummy population projections (Replace with your actual projections)
    population_projection = round(runif(n(), 500, 25000)),
    
    # Simulate realistic disease counts based on structural rules
    # (e.g., higher in Level 4/5 facilities, higher in specific age bands)
    base_rate = 0.002, 
    cases = rpois(n(), lambda = base_rate * population_projection)
  )


# 5. DEFINE AND FIT THE BAYESIAN HIERARCHICAL SPATIAL MODEL --------------------

# Specify the structural layout formula
disease_spatial_formula <- bf(
  cases ~ 
    # Global population-level demographic & facility adjustments
    gender + keph_level + ownership + 
    
    # Group-level variations (Hierarchies)
    (1 | age_cat) +                     # Non-linear 5-year age groupings
    (1 | year) +                        # National annual temporal trend
    (1 + year | county) +               # Local county-specific trajectories
    
    # Spatial CAR Term to smooth risks across neighboring county borders
    car(spatial_weights, gr = county),   
  
  # Population size exposure offset to translate counts to incidence rates
  offset(log(population_projection)), 
  
  family = negbinomial() # Flexible handling of overdispersed disease data
)

# Fit the model via Stan
fit_disease_spatial <- brm(
  formula = disease_spatial_formula,
  data = analysis_data,
  data2 = list(spatial_weights = spatial_weights), # Explicitly hand over spatial matrix
  chains = 4,
  cores = 4,         
  iter = 3500,       
  warmup = 1500,
  control = list(
    adapt_delta = 0.98,
    max_treedepth = 15
  ),
  seed = 42,
  backend = "cmdstanr" # Highly efficient engine for matrix/spatial code
)

# View convergence diagnostics, Rhat values, and model estimates
summary(fit_disease_spatial)


# 6. POSTERIOR PREDICTION & SPATIAL MAPPING -----------------------------------

# Generate a standardized prediction grid to plot clean county risk levels 
# (e.g., Expected performance by 2025 for a uniform demographic baseline)
mapping_grid <- analysis_data %>% 
  data_grid(county, year = 2025, age_cat = "20-24", gender = "Female", 
            keph_level = "Level 4", ownership = "Public", population_projection = 100000)

# Extract expected disease rates per 100,000 population from model draws
model_predictions <- add_epred_draws(mapping_grid, fit_disease_spatial) %>%
  median_qi(.epred) # Compiles the median estimates and credible intervals

# Merge the predictions back into the spatial map dataframe
finalized_map_df <- kenya_shp %>%
  left_join(model_predictions, by = "county")

# Generate the finalized thematic plot map
ggplot(data = finalized_map_df) +
  geom_sf(aes(fill = .epred), color = "white", size = 0.2) +
  scale_fill_viridis_c(
    name = "Adjusted Rate\n(per 100k)",
    option = "plasma"
  ) +
  theme_minimal() +
  labs(
    title = "Spatially Smoothed Disease Incidence Profiling (Kenya, 2025)",
    subtitle = "Adjusted for 5-Year Age Bands, Sex, KEPH Level, and Sector Ownership",
    caption = "Modelled via Spatial CAR Bayesian Framework (871 Facility Sample)"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 14)
  )

