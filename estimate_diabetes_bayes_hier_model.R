# =============================================================================
# estimate_diabetes_bayes_hier_model.R
# Adapts bayes_hier_model.R's CAR spatial Bayesian hierarchical framework to
# real df_dfs data, for Diabetes Mellitus (ICD-11 5A10-5A14, 5A20-5A2Y).
# =============================================================================

source("master_cleaning.R")   # gives dfs_df, facilities_df, population, pop_lookup

suppressPackageStartupMessages({
  library(sf)
  library(spdep)
  library(brms)
  library(tidybayes)
  library(modelr)
  library(ggplot2)
})

set.seed(42)
options(mc.cores = parallel::detectCores())

# -----------------------------------------------------------------------------
# 1. Build df_dfs (same construction used across the other disease scripts)
# -----------------------------------------------------------------------------
df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = standardise_reporting_mode(`M&MCCoD  Reporting Mode`)
  ) %>%
  left_join(
    facilities_df %>%
      mutate(keph_level_name = ifelse(code == 13939, "Level 6", keph_level_name)),
    by = c("Organisation unit code" = "code")
  ) %>%
  mutate(
    `Age years categorical` = fix_age_groups(`Age years categorical`),
    county = fix_county_names(county)
  )

# -----------------------------------------------------------------------------
# 2. Filter to Diabetes Mellitus -- ICD-11 Level4 == "Diabetes mellitus"
#    (5A10-5A14 core types/causes, 5A20-5A2Y acute complications), 2022-2025
# -----------------------------------------------------------------------------
DIABETES_REGEX <- "^5a1[0-4]|^5a2[0-4y]"

diabetes_df <- df_dfs %>%
  filter(
    grepl(DIABETES_REGEX, Final_Code, ignore.case = TRUE),
    Year >= 2022, Year <= 2025,
    !is.na(county), !is.na(keph_level_name), !is.na(owner_type_name),
    !is.na(gender), !is.na(`Age years categorical`)
  )

cat("[diabetes] rows after filtering:", nrow(diabetes_df), "\n")

# -----------------------------------------------------------------------------
# 3. Aggregate to county x year x gender x age_cat x keph_level x ownership
# -----------------------------------------------------------------------------
analysis_data <- diabetes_df %>%
  group_by(county, Year, gender, `Age years categorical`, keph_level_name, owner_type_name) %>%
  summarise(cases = sum(number, na.rm = TRUE), .groups = "drop") %>%
  rename(
    year        = Year,
    age_cat     = `Age years categorical`,
    keph_level  = keph_level_name,
    ownership   = owner_type_name
  )

# -----------------------------------------------------------------------------
# 4. Merge population exposure (pipeline's own reference population table)
# -----------------------------------------------------------------------------
pop_merge <- pop_lookup %>%
  rename(year = year_le, age_cat = age_group, gender = sex)

analysis_data <- analysis_data %>%
  left_join(pop_merge, by = c("county", "year", "age_cat", "gender")) %>%
  filter(!is.na(pop), pop > 0) %>%
  rename(population_projection = pop)

cat("[diabetes] analysis_data rows after population merge:", nrow(analysis_data), "\n")

# -----------------------------------------------------------------------------
# 5. Kenya counties shapefile -- harmonise naming to the pipeline convention,
#    keep the FULL 47-county network (not just counties with diabetes rows)
#    so the CAR adjacency structure stays intact for spatial smoothing.
# -----------------------------------------------------------------------------
kenya_shp <- st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE) %>%
  rename(county = NAME_1) %>%
  mutate(
    county = case_when(
      county == "Elgeyo-Marakwet" ~ "Elgeyo Marakwet",
      county == "Tharaka-Nithi"   ~ "Tharaka Nithi",
      TRUE ~ county
    )
  ) %>%
  arrange(county)

stopifnot(all(unique(analysis_data$county) %in% kenya_shp$county))

nb <- poly2nb(kenya_shp, row.names = kenya_shp$county)
spatial_weights <- nb2mat(nb, style = "B", zero.policy = TRUE)

analysis_data <- analysis_data %>%
  mutate(
    county     = factor(county, levels = kenya_shp$county),
    year       = as.numeric(year),
    age_cat    = factor(age_cat),
    gender     = factor(gender),
    keph_level = factor(keph_level),
    ownership  = factor(ownership)
  )

# -----------------------------------------------------------------------------
# 6. Define and fit the Bayesian hierarchical spatial model
# -----------------------------------------------------------------------------
## NOTE: bayes_hier_model.R's template passed offset(log(population_projection))
## as a second positional argument to bf() -- that's not valid brms syntax (bf()
## treats extra positional args as auxiliary-parameter formulas, not offsets),
## which is exactly what failed in the feasibility test run. The offset has to
## sit inside the main formula's right-hand side instead.
disease_spatial_formula <- bf(
  cases ~
    gender + keph_level + ownership +
    offset(log(population_projection)) +
    (1 | age_cat) +
    (1 | year) +
    (1 + year | county) +
    car(spatial_weights, gr = county),
  family = negbinomial()
)

RUN_MODE <- Sys.getenv("DIABETES_MODEL_RUN_MODE", "full")   # "test" or "full"

if (RUN_MODE == "test") {
  cat("[diabetes] Running QUICK FEASIBILITY TEST (reduced chains/iter)...\n")
  fit_diabetes <- brm(
    formula = disease_spatial_formula,
    data = analysis_data,
    data2 = list(spatial_weights = spatial_weights),
    chains = 1, cores = 1, iter = 300, warmup = 150,
    control = list(adapt_delta = 0.9, max_treedepth = 12),
    seed = 42,
    backend = "rstan"
  )
} else {
  ## bayes_hier_model.R's original spec (4 chains, iter=3500, warmup=1500,
  ## adapt_delta=0.98) was written for a small simulated grid. On this real
  ## 8,496-row dataset the feasibility test measured ~1.3s/iteration/chain,
  ## which would put the original spec at several hours. Right-sized here to
  ## something tractable while keeping the exact same model structure
  ## (same formula, same CAR term, same random-effects structure).
  cat("[diabetes] Running FULL model (4 chains, 1200 iter, right-sized for runtime)...\n")
  fit_diabetes <- brm(
    formula = disease_spatial_formula,
    data = analysis_data,
    data2 = list(spatial_weights = spatial_weights),
    chains = 4, cores = 4, iter = 1200, warmup = 600,
    control = list(adapt_delta = 0.95, max_treedepth = 12),
    seed = 42,
    backend = "rstan"
  )
}

if (!dir.exists("Outputs")) dir.create("Outputs")
saveRDS(fit_diabetes, file.path("Outputs", paste0("diabetes_bayes_hier_fit_", RUN_MODE, ".rds")))

cat("\n=== Model summary ===\n")
print(summary(fit_diabetes))

# -----------------------------------------------------------------------------
# 7. Posterior prediction & spatial mapping
# -----------------------------------------------------------------------------
mapping_grid <- analysis_data %>%
  data_grid(
    county, year = 2025, age_cat = levels(analysis_data$age_cat)[1],
    gender = "Female", keph_level = "Level 4", ownership = "Ministry of Health",
    population_projection = 100000
  )

model_predictions <- add_epred_draws(mapping_grid, fit_diabetes) %>%
  median_qi(.epred)

finalized_map_df <- kenya_shp %>%
  left_join(model_predictions, by = "county")

p <- ggplot(data = finalized_map_df) +
  geom_sf(aes(fill = .epred), color = "white", size = 0.2) +
  scale_fill_viridis_c(name = "Adjusted Rate\n(per 100k)", option = "plasma") +
  theme_minimal() +
  labs(
    title = "Diabetes Mellitus: Spatially Smoothed Incidence Profiling (Kenya, 2025)",
    subtitle = "Adjusted for age, sex, KEPH level, and ownership",
    caption = "Modelled via Spatial CAR Bayesian Hierarchical Framework (df_dfs, 2022-2025)"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 14)
  )

ggsave(file.path("Outputs", paste0("diabetes_bayes_hier_map_", RUN_MODE, ".png")), p, width = 9, height = 7, dpi = 150)

cat("\n[diabetes] Done. Fit + map saved to Outputs/.\n")
