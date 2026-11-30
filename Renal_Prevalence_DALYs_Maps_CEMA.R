# =============================================================================
# Regenerate AKI/CKD Prevalence & DALYs maps in CEMA brand colors (the existing
# Outputs/Plots/AKI/ and .../CKD/02_Prevalence_DALYs_Maps.png use a viridis/
# plasma palette, not colors_cema) with the bar+map combo layout used for the
# maternal packages. Reuses the already-computed county-level data from
# Outputs/AKI_CKD_Master_Consolidated_Report_20260813.xlsx (County_All sheet)
# rather than re-deriving from the raw tracker - that data is already validated
# and current, no need to recompute it.
# =============================================================================

suppressMessages({ library(tidyverse); library(sf); library(patchwork); library(scales); library(readxl) })

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
cema_seq_ramp <- colorRampPalette(c("#eaf6fc", colors_cema[1], colors_cema[3]))

safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)

# -----------------------------------------------------------------------------
# Kenya county shapefile (same normalization as the maternal maps script)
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
# County-level data by disease (reusing the validated master report)
# -----------------------------------------------------------------------------
county_all <- read_excel("Outputs/AKI_CKD_Master_Consolidated_Report_20260813.xlsx", sheet = "County_All")

by_disease <- county_all %>%
  group_by(Disease, county) %>%
  summarise(
    population = max(Population, na.rm = TRUE),  # same county pop repeated per intervention row
    cases = sum(Cases, na.rm = TRUE),
    dalys = sum(DALYs, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(prevalence = round(safe_div(cases, population) * 1e5, 2))

# -----------------------------------------------------------------------------
# Bar + map combo (same pattern as Maternal_Packages_Prevalence_DALYs_Maps.R -
# title/subtitle live on the bar chart, not a nested plot_annotation(), which
# patchwork drops when combined into an outer patchwork)
# -----------------------------------------------------------------------------
plot_bar_map <- function(df, value_col, value_label, title, subtitle) {
  value_sym <- sym(value_col)
  bar_df <- df %>% arrange(desc(!!value_sym)) %>% slice_head(n = 20) %>%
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

save_prev_dalys_map <- function(df, package_dir, package_title, caption_source) {
  dir.create(package_dir, showWarnings = FALSE, recursive = TRUE)
  n_counties <- sum(!is.na(df$prevalence) & df$prevalence > 0)
  county_note <- paste0(" Top 20 counties shown on bars; map covers all with data (", n_counties, " of 47).")
  p_prev <- plot_bar_map(df, "prevalence", "Prevalence per 100k",
                          paste0(package_title, " - Prevalence by county"),
                          paste0("Method 1b, 2022-2025.", county_note))
  p_dalys <- plot_bar_map(df, "dalys", "DALYs",
                           paste0(package_title, " - DALYs by county"),
                           paste0("Method 1b, 2022-2025.", county_note))
  combined <- (p_prev / p_dalys) +
    plot_annotation(caption = caption_source,
                     theme = theme(plot.caption = element_text(size = 13, color = "grey50", hjust = 0)))
  out <- file.path(package_dir, "02_Prevalence_DALYs_Maps.png")
  ggsave(out, combined, width = 16, height = 19, dpi = 300)
  cat("Saved:", out, "\n")
}

save_prev_dalys_map(
  by_disease %>% filter(Disease == "Acute Kidney Injury"),
  "Outputs/Plots/AKI", "Acute Kidney Injury (AKI) Benefit Package",
  "Source: DHIS2 M&M tracker + KHIS aggregate. INTERV-2026-03-04-0001."
)
save_prev_dalys_map(
  by_disease %>% filter(Disease == "Chronic Kidney Disease"),
  "Outputs/Plots/CKD", "Chronic Kidney Disease (dialysis, transplant, management)",
  "Source: DHIS2 M&M tracker + KHIS aggregate. INTERV-2025-11-04-0008/2025-11-05-0002/2025-12-15-0001/NRFH-2026-04-0007/0008/0009/SHA-2026-04-0006."
)

cat("\nRenal maps regenerated in CEMA colors.\n")
