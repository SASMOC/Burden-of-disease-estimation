# =============================================================================
# Cases + DALYs choropleth maps + county bar chart, for the 6 Mental-category
# interventions with valid, correctly-identified source data (see chat: 3 of
# the 4 files literally named "Electroconvulsive Therapy_*.xlsx" actually
# contain Naltrexone / unrelated Maternal data - a stale-variable bug in that
# script - so ECT has NO valid output anywhere in this project and is
# excluded here rather than guessed at).
#
# METRIC CHOICE: absolute Cases/Visits and DALYs, NOT per-100k rates. The
# population_total columns in the LAI1/LAI2 files (e.g. 39, 118, 325 for a
# whole county) and the Outpatient Mental Health Benefit file (72.6M for
# Nairobi alone - 15x Kenya's actual population) are not usable denominators.
# Rather than compute rates against broken populations, this uses absolute
# counts throughout, consistent with the CEMA-blue bar+map pattern used for
# Maternal and Renal.
# =============================================================================

suppressMessages({ library(tidyverse); library(sf); library(patchwork); library(scales); library(readxl) })

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
cema_seq_ramp <- colorRampPalette(c("#eaf6fc", colors_cema[1], colors_cema[3]))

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

plot_bar_map <- function(df, value_col, value_label, title, subtitle) {
  value_sym <- sym(value_col)
  bar_df <- df %>% filter(!!value_sym > 0) %>% arrange(desc(!!value_sym)) %>% slice_head(n = 20) %>%
    mutate(county = fct_reorder(county, !!value_sym))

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
    scale_fill_gradientn(colors = cema_seq_ramp(20), na.value = "grey90", name = value_label, labels = comma) +
    theme_void(base_size = 15) +
    theme(legend.title = element_text(size = 14), legend.text = element_text(size = 13),
          legend.key.size = unit(0.9, "cm"))

  p_bar + p_map + plot_layout(widths = c(0.42, 0.58))
}

save_cases_dalys_map <- function(df, package_dir, package_title, caption_source, cases_label = "Cases") {
  dir.create(package_dir, showWarnings = FALSE, recursive = TRUE)
  n_counties <- sum(!is.na(df$cases) & df$cases > 0)
  county_note <- paste0(" ", n_counties, " of 47 counties with recorded ", tolower(cases_label), ".")
  p_cases <- plot_bar_map(df, "cases", cases_label,
                          paste0(package_title, " - ", cases_label, " by county"),
                          paste0("2022-2025.", county_note))
  p_dalys <- plot_bar_map(df, "dalys", "DALYs",
                           paste0(package_title, " - DALYs by county"),
                           paste0("2022-2025.", county_note))
  combined <- (p_cases / p_dalys) +
    plot_annotation(caption = caption_source,
                     theme = theme(plot.caption = element_text(size = 13, color = "grey50", hjust = 0)))
  out <- file.path(package_dir, "02_Cases_DALYs_Maps.png")
  ggsave(out, combined, width = 16, height = 19, dpi = 300)
  cat("Saved:", out, "\n")
}

# -----------------------------------------------------------------------------
# 1. Children with Neurodevelopmental Disorders | INTERV-2025-12-11-0015
# -----------------------------------------------------------------------------
d1 <- read_excel("Outputs/Neurodevelopmental_20260818.xlsx", sheet = "County_Summary") %>%
  group_by(county) %>% summarise(cases = sum(Cases, na.rm = TRUE), dalys = sum(DALYs, na.rm = TRUE), .groups = "drop")
save_cases_dalys_map(d1, "Outputs/Plots/Neurodevelopmental_Disorders",
                     "Children with Neurodevelopmental Disorders - Functional Abilities",
                     "Source: DHIS2 M&M tracker. INTERV-2025-12-11-0015.")

# -----------------------------------------------------------------------------
# 2. Rehabilitation Package for Drug and Substance Abuse (DSA) | INTERV-2026-03-25-0015
# -----------------------------------------------------------------------------
d2 <- read_excel("Outputs/Rehabilitation_DSA_20260818.xlsx", sheet = "County_Summary") %>%
  group_by(county) %>% summarise(cases = sum(Cases, na.rm = TRUE), dalys = sum(DALYs, na.rm = TRUE), .groups = "drop")
save_cases_dalys_map(d2, "Outputs/Plots/Rehabilitation_DSA",
                     "Rehabilitation Package for Drug and Substance Abuse (DSA)",
                     "Source: DHIS2 M&M tracker. INTERV-2026-03-25-0015.")

# -----------------------------------------------------------------------------
# 3. Naltrexone Implants | INTERV-2026-03-25-0014
# -----------------------------------------------------------------------------
d3 <- read_excel("Outputs/Naltrexone Implants_20260818.xlsx", sheet = "County_Summary") %>%
  group_by(county) %>% summarise(cases = sum(Cases, na.rm = TRUE), dalys = sum(DALYs, na.rm = TRUE), .groups = "drop")
save_cases_dalys_map(d3, "Outputs/Plots/Naltrexone_Implants",
                     "Naltrexone Implants",
                     "Source: DHIS2 M&M tracker. INTERV-2026-03-25-0014.")

# -----------------------------------------------------------------------------
# 4. Outpatient LAI - 1st Generation Monthly Antipsychotic | INTERV-2026-03-25-0012
# -----------------------------------------------------------------------------
d4 <- read_excel("Outputs/Schizophrenia_20260818.xlsx", sheet = "County_Summary") %>%
  group_by(county) %>% summarise(cases = sum(Cases, na.rm = TRUE), dalys = sum(DALYs, na.rm = TRUE), .groups = "drop")
save_cases_dalys_map(d4, "Outputs/Plots/LAI_1st_Generation_Antipsychotic",
                     "Outpatient LAI - 1st Generation Monthly Antipsychotic",
                     "Source: DHIS2 M&M tracker. INTERV-2026-03-25-0012.")

# -----------------------------------------------------------------------------
# 5. Outpatient LAI - 2nd Generation Monthly Antipsychotic | INTERV-2026-03-25-0013
# -----------------------------------------------------------------------------
d5 <- read_excel("Outputs/INTERV-2026-03-25-0013-Schizophrenia_20260805.xlsx", sheet = "County_Summary") %>%
  group_by(county) %>% summarise(cases = sum(Cases, na.rm = TRUE), dalys = sum(DALYs, na.rm = TRUE), .groups = "drop")
save_cases_dalys_map(d5, "Outputs/Plots/LAI_2nd_Generation_Antipsychotic",
                     "Outpatient LAI - 2nd Generation Monthly Antipsychotic",
                     "Source: DHIS2 M&M tracker. INTERV-2026-03-25-0013.")

# -----------------------------------------------------------------------------
# 6. Outpatient Mental Health Benefit | INTERV-SHA-2026-04-0011
# -----------------------------------------------------------------------------
d6 <- read_excel("Outputs/INTERV-SHA-2026-04-0011_Outpatient_Mental_Health_Benefit_20260823.xlsx",
                  sheet = "Combined_County_Overall") %>%
  group_by(county) %>% summarise(cases = sum(Visits, na.rm = TRUE), dalys = sum(DALYs, na.rm = TRUE), .groups = "drop")
save_cases_dalys_map(d6, "Outputs/Plots/Outpatient_Mental_Health_Benefit",
                     "Outpatient Mental Health Benefit",
                     "Source: DHIS2 M&M tracker. INTERV-SHA-2026-04-0011.",
                     cases_label = "Visits")

cat("\nAll 6 Mental package maps generated (ECT excluded - no valid source data).\n")
