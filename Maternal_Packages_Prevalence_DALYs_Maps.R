# =============================================================================
# Prevalence & DALYs choropleth maps + county bar charts, for all 5 maternal
# packages worked on this session. Follows the existing project convention
# (see INTERV-RMNCAH-2026-04-0001-Preconception-care.R's plot_disease_year())
# for the bar+map side-by-side layout and Kenya county shapefile, but:
#   - uses a CEMA-blue sequential ramp for the choropleth fill instead of
#     viridis/plasma, per the standing "use colors_cema, not defaults" rule
#     (sequential = one hue light->dark, derived from the CEMA blue swatch)
#   - covers both Prevalence AND DALYs (the original only had prevalence)
#   - covers all 5 packages in one run, saved as
#     Outputs/Plots/<Package>/02_Prevalence_DALYs_Maps.png, matching the
#     pre-existing per-package folder naming convention
#   - overall (2022-2025 combined) only, not per-year - the per-year loop
#     pattern is documented below for extension if needed
#
# Method 1b (Level 4-6 weighted) for Delivery/Maternal Complications/Anti-D
# & Blood Thinner/Preconception (this project's tracker-only conditions);
# reuses the already-computed KHIS-triangulated county figures for PAC
# (Outputs/Post_Abortion_Care_20260812.xlsx, County_Summary sheet).
# =============================================================================

suppressMessages({
  library(tidyverse); library(sf); library(patchwork); library(scales); library(readxl)
})

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
cema_seq_ramp <- colorRampPalette(c("#eaf6fc", colors_cema[1], colors_cema[3]))  # white -> CEMA blue -> CEMA navy

DISEASE_CONFIG <- list(year_start = 2022, year_end = 2025, dw = 0.051)
safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)

source("master_cleaning.R")

# -----------------------------------------------------------------------------
# County-level population + life expectancy (reproductive-age women)
# -----------------------------------------------------------------------------
life_expectancy <- data.table::fread("https://warehouse.cema.africa/api/v2/dataset/life-expenctancy/CKmbjJIQYe0?fmt=csv") %>%
  filter(sex == "female" & age_group %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
  mutate(county = case_when(county == "Elgeyo-\n Marakwet" ~ "Elgeyo Marakwet", TRUE ~ county))

county_pop <- life_expectancy %>%
  group_by(county, year_le, age_group) %>%
  summarise(pop = sum(population, na.rm = TRUE), life_expectancy = first(life_expectancy), .groups = "drop")

county_pop_total <- county_pop %>%
  group_by(county) %>%
  summarise(population_total = sum(pop, na.rm = TRUE), .groups = "drop")

# -----------------------------------------------------------------------------
# Kenya county shapefile (reusing the project's existing alias mapping)
# -----------------------------------------------------------------------------
ken_shp <- sf::st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE) %>%
  mutate(county = str_squish(str_trim(gsub("-", " ", NAME_1))))

county_alias <- c(
  "Nairobi City"    = "Nairobi",
  "Muranga"         = "Murang'a",
  "Tharaka Nithi"   = "Tharaka-Nithi",
  "Taita Taveta"    = "Taita-Taveta",
  "Elgeyo Marakwet" = "Elgeyo Marakwet"
)
ken_shp_norm <- ken_shp %>%
  mutate(county = recode(county, !!!county_alias)) %>%
  group_by(county) %>%
  summarise(geometry = sf::st_union(geometry), .groups = "drop") %>%
  sf::st_as_sf() %>%
  sf::st_make_valid()

# -----------------------------------------------------------------------------
# Raw tracker data - one pass, all 4 tracker-based packages
# -----------------------------------------------------------------------------
df_dfs <- dfs_df %>%
  mutate(
    number = 1,
    `Organisation unit code` = as.character(`Organisation unit code`),
    `M&MCCoD  Reporting Mode` = case_when(
      `M&MCCoD  Reporting Mode` %in% c("Mortality", "Bid", "Unknown") ~ "Mortality",
      TRUE ~ `M&MCCoD  Reporting Mode`
    )
  ) %>%
  left_join(facilities_df, by = c("Organisation unit code" = "code")) %>%
  mutate(`Age years categorical` = fix_age_groups(`Age years categorical`), county = fix_county_names(county))

LEVEL6_FACILITY_CODES <- c("13023", "24979", "13076", "13939", "25045", "15204")

#' County-level Method 1b cases+deaths -> Prevalence & DALYs, for one filtered raw df
county_burden <- function(raw_df, dw = DISEASE_CONFIG$dw) {
  strata <- raw_df %>%
    group_by(county, Year, `Age years categorical`, `M&MCCoD  Reporting Mode`) %>%
    summarise(cases = sum(number), .groups = "drop") %>%
    left_join(weightings %>% dplyr::select(county, `weights by_level_4_6`) %>% filter(!is.na(`weights by_level_4_6`)),
              by = "county") %>%
    mutate(cases_weighted = round(safe_div(cases, `weights by_level_4_6`), 0))

  morbidity <- strata %>% filter(`M&MCCoD  Reporting Mode` == "Morbidity") %>%
    group_by(county) %>% summarise(cases = sum(cases_weighted, na.rm = TRUE), .groups = "drop")
  mortality <- strata %>% filter(`M&MCCoD  Reporting Mode` == "Mortality") %>%
    group_by(county) %>% summarise(deaths = sum(cases_weighted, na.rm = TRUE), .groups = "drop")

  # county-level life expectancy (population-weighted across reproductive age groups)
  county_le <- county_pop %>% group_by(county) %>%
    summarise(life_expectancy = weighted.mean(life_expectancy, w = pop, na.rm = TRUE), .groups = "drop")

  full_join(morbidity, mortality, by = "county") %>%
    mutate(across(where(is.numeric), ~ replace_na(.x, 0))) %>%
    left_join(county_pop_total, by = "county") %>%
    left_join(county_le, by = "county") %>%
    mutate(
      prevalence = round(safe_div(cases, population_total) * 1e5, 2),
      yld = cases * dw,
      yll = deaths * life_expectancy,
      dalys = round(yld + yll, 0),
      daly_rate = round(safe_div(dalys, population_total) * 1e5, 2)
    ) %>%
    filter(!is.na(county))
}

# -----------------------------------------------------------------------------
# Bar + map combo, one metric at a time
# -----------------------------------------------------------------------------
#' NOTE: title/subtitle live on the BAR chart itself (not via a nested
#' plot_annotation()) - patchwork drops plot_annotation() from an inner
#' patch when that patch is combined into a bigger outer patchwork (via `/`
#' or `+`), which silently ate every per-row title in the first render.
plot_bar_map <- function(df, value_col, value_label, title, subtitle) {
  value_sym <- sym(value_col)
  bar_df <- df %>% mutate(county = fct_reorder(county, !!value_sym))

  p_bar <- ggplot(bar_df, aes(x = county, y = !!value_sym)) +
    geom_col(fill = colors_cema[1], width = 0.7) +
    coord_flip() +
    labs(x = NULL, y = value_label, title = title, subtitle = subtitle) +
    theme_minimal(base_size = 15) +
    theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
          axis.text.y = element_text(size = 13),
          axis.text.x = element_text(size = 12),
          axis.title.x = element_text(size = 14),
          plot.title = element_text(face = "bold", size = 20),
          plot.subtitle = element_text(size = 14, color = "grey40"))

  overlay <- ken_shp_norm %>% left_join(df, by = "county")

  p_map <- ggplot(overlay) +
    geom_sf(aes(fill = !!value_sym), color = "white", linewidth = 0.3) +
    scale_fill_gradientn(colors = cema_seq_ramp(20), na.value = "grey90", name = value_label,
                         labels = comma) +
    theme_void(base_size = 15) +
    theme(legend.title = element_text(size = 14), legend.text = element_text(size = 13),
          legend.key.size = unit(0.9, "cm"))

  p_bar + p_map + plot_layout(widths = c(0.42, 0.58))
}

save_prev_dalys_map <- function(prev_df, dalys_df, package_dir, package_title, caption_source) {
  dir.create(package_dir, showWarnings = FALSE, recursive = TRUE)
  n_counties <- sum(!is.na(prev_df$prevalence) & prev_df$prevalence > 0)
  county_note <- if (n_counties < 47) {
    paste0(" Data present for ", n_counties, " of 47 counties; grey = no recorded cases.")
  } else ""
  p_prev <- plot_bar_map(prev_df, "prevalence", "Prevalence per 100k",
                          paste0(package_title, " - Prevalence by county"),
                          paste0("Method 1b / KHIS-triangulated, 2022-2025.", county_note))
  p_dalys <- plot_bar_map(dalys_df, "dalys", "DALYs",
                           paste0(package_title, " - DALYs by county"),
                           paste0("Method 1b / KHIS-triangulated, 2022-2025.", county_note))
  combined <- (p_prev / p_dalys) +
    plot_annotation(
      caption = caption_source,
      theme = theme(plot.caption = element_text(size = 13, color = "grey50", hjust = 0))
    )
  out <- file.path(package_dir, "02_Prevalence_DALYs_Maps.png")
  ggsave(out, combined, width = 16, height = 19, dpi = 300)
  cat("Saved:", out, "\n")
}

# =============================================================================
# 1. Maternal Delivery Level 6
# =============================================================================
raw_delivery <- df_dfs %>%
  filter(Level3 == "Delivery") %>%
  filter(`Organisation unit code` %in% LEVEL6_FACILITY_CODES) %>%
  filter(gender == "female") %>%
  filter(`Age years categorical` %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end)
cb_delivery <- county_burden(raw_delivery)
save_prev_dalys_map(cb_delivery, cb_delivery, "Outputs/Plots/Maternal_Delivery_Level6",
                     "Maternity - Delivery Tariffs (Level 6)",
                     "Source: DHIS2 M&M tracker, Level 6 facilities only. INTERV-NRFH-2026-04-0006.")

# =============================================================================
# 2. Maternal Complications (RMNCAH-0006): ja24, ja25, ja43, jb40.0
# =============================================================================
raw_complications <- df_dfs %>%
  filter(grepl("ja43|ja24|ja25|jb40.0", Final_Code, ignore.case = TRUE)) %>%
  filter(gender == "female") %>%
  filter(`Age years categorical` %in% c("15-19","20-24","25-29","30-34","35-39","40-44","45-49")) %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end)
cb_complications <- county_burden(raw_complications)
save_prev_dalys_map(cb_complications, cb_complications, "Outputs/Plots/Maternal_Conditions",
                     "Maternal Complication Management",
                     "Source: DHIS2 M&M tracker. INTERV-RMNCAH-2026-04-0006.")

# =============================================================================
# 3. Anti-D Serum & Blood Thinner
# =============================================================================
raw_antid <- df_dfs %>%
  filter(grepl("ja86.0|ka84|ja61.3|jb41.1|jb42.2|ne80.2", Final_Code, ignore.case = TRUE)) %>%
  filter(between(`Age years`, 15, 49) & gender == "female") %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end)
cb_antid <- county_burden(raw_antid)
save_prev_dalys_map(cb_antid, cb_antid, "Outputs/Plots/Anti-D_Serum",
                     "Anti-D Serum & Blood Thinner for Expectant Women",
                     "Source: DHIS2 M&M tracker. INTERV-2026-03-30-0005.")
save_prev_dalys_map(cb_antid, cb_antid, "Outputs/Plots/Blood_Thinner",
                     "Anti-D Serum & Blood Thinner for Expectant Women",
                     "Source: DHIS2 M&M tracker. INTERV-2026-03-30-0005.")

# =============================================================================
# 4. Preconception Care Package
# =============================================================================
raw_preconception <- df_dfs %>%
  filter(grepl("jb64\\.0|3a00\\.3|3a02|5b5e|1c14|1c15|jb63\\.4|ja63\\.0|ja63\\.1|ja20|5a00|5a02|5a10|5a11|ba00|3a51|bd71|ja61\\.3",
               Final_Code, ignore.case = TRUE)) %>%
  filter(between(`Age years`, 15, 49) & gender == "female") %>%
  filter(Year >= DISEASE_CONFIG$year_start, Year <= DISEASE_CONFIG$year_end)
cb_preconception <- county_burden(raw_preconception)
save_prev_dalys_map(cb_preconception, cb_preconception, "Outputs/Plots/Preconception_Care",
                     "Preconception Care Package",
                     "Source: DHIS2 M&M tracker. INTERV-RMNCAH-2026-04-0001.")

# =============================================================================
# 5. Post-Abortion Care (PAC) - reuse already-computed county figures
# =============================================================================
pac_county <- read_excel("Outputs/Post_Abortion_Care_20260812.xlsx", sheet = "County_Summary") %>%
  group_by(county) %>%
  summarise(cases = sum(Cases, na.rm = TRUE), dalys = sum(DALYs, na.rm = TRUE),
            population_total = sum(population_total, na.rm = TRUE) / n_distinct(Year), .groups = "drop") %>%
  mutate(prevalence = round(safe_div(cases, population_total) * 1e5, 2))
save_prev_dalys_map(pac_county, pac_county, "Outputs/Plots/Post_Abortion_Care",
                     "Post-Abortion Care (PAC) - Medical and Surgical",
                     "Source: DHIS2 M&M tracker + KHIS aggregate. INTERV-RMNCAH-2026-04-0011.")

cat("\nAll Prevalence/DALYs maps generated.\n")
