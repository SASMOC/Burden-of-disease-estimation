# =============================================================================
# diabetes_bayes_hier_predict_map.R
# Post-processing only: loads the already-fitted diabetes CAR hierarchical
# model (from estimate_diabetes_bayes_hier_model.R) and produces posterior
# predictions + a spatial map. Split out because the mapping_grid step in the
# original run used the wrong factor-level case ("Female" instead of the
# fitted model's actual "female"), which failed after the (expensive) MCMC
# sampling had already completed and been saved.
# =============================================================================

this_file_dir <- (function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_flag <- "--file="
  match <- grep(file_flag, args)
  if (length(match) > 0) {
    file_path <- gsub("~+~", " ", sub(file_flag, "", args[match]), fixed = TRUE)
    return(dirname(normalizePath(file_path)))
  }
  getwd()
})()
setwd(this_file_dir)

suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
  library(brms)
  library(tidybayes)
  library(modelr)
  library(ggplot2)
})

fit_diabetes <- readRDS("Outputs/diabetes_bayes_hier_fit_full.rds")
analysis_data <- fit_diabetes$data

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

# Use the fitted model's OWN factor levels rather than hardcoding spellings
# (this is exactly what broke the first attempt -- "Female" vs "female").
mapping_grid <- analysis_data %>%
  data_grid(
    county,
    year = 2025,
    age_cat = "40-44",
    gender = "female",
    keph_level = "Level 4",
    ownership = "Ministry of Health",
    population_projection = 100000
  )

model_predictions <- add_epred_draws(mapping_grid, fit_diabetes) %>%
  median_qi(.epred)

finalized_map_df <- kenya_shp %>%
  left_join(model_predictions, by = "county")

cat("Counties with a prediction:", sum(!is.na(finalized_map_df$.epred)), "of", nrow(finalized_map_df), "\n")

p <- ggplot(data = finalized_map_df) +
  geom_sf(aes(fill = .epred), color = "white", size = 0.2) +
  scale_fill_viridis_c(name = "Adjusted Rate\n(per 100k)", option = "plasma") +
  theme_minimal() +
  labs(
    title = "Diabetes Mellitus: Spatially Smoothed Incidence Profiling (Kenya, 2025)",
    subtitle = "Adjusted for age (40-44), sex (female), KEPH Level 4, Ministry of Health ownership",
    caption = "Modelled via Spatial CAR Bayesian Hierarchical Framework (df_dfs, 2022-2025)"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 14)
  )

ggsave("Outputs/diabetes_bayes_hier_map_full.png", p, width = 9, height = 7, dpi = 150)

write.csv(
  finalized_map_df %>% st_drop_geometry() %>% select(county, .epred, .lower, .upper) %>% arrange(desc(.epred)),
  "Outputs/diabetes_bayes_hier_county_predictions.csv",
  row.names = FALSE
)

cat("Done. Map + predictions written to Outputs/.\n")
