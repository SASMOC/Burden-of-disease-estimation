# =============================================================================
# Prevalence & DALYs maps PER INDIVIDUAL RENAL INTERVENTION (all 8 codes),
# not just the 2 disease-level groupings (AKI/CKD) done previously. Reuses
# the same validated County_All data and CEMA-colored bar+map pattern as
# Renal_Prevalence_DALYs_Maps_CEMA.R.
# =============================================================================

suppressMessages({ library(tidyverse); library(sf); library(patchwork); library(scales); library(readxl) })

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
cema_seq_ramp <- colorRampPalette(c("#eaf6fc", colors_cema[1], colors_cema[3]))
safe_div <- function(num, den) ifelse(is.na(den) | den == 0, 0, num / den)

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

county_all <- read_excel("Outputs/AKI_CKD_Master_Consolidated_Report_20260813.xlsx", sheet = "County_All") %>%
  filter(!is.na(county))

by_intervention <- county_all %>%
  group_by(`Intervention No`, Package, county) %>%
  summarise(population = max(Population, na.rm = TRUE), cases = sum(Cases, na.rm = TRUE),
            dalys = sum(DALYs, na.rm = TRUE), .groups = "drop") %>%
  mutate(prevalence = round(safe_div(cases, population) * 1e5, 2))

plot_bar_map <- function(df, value_col, value_label, title, subtitle) {
  value_sym <- sym(value_col)
  bar_df <- df %>% filter(!!value_sym > 0) %>% arrange(desc(!!value_sym)) %>% slice_head(n = 20) %>%
    mutate(county = fct_reorder(county, !!value_sym))

  if (nrow(bar_df) == 0) {
    p_bar <- ggplot() + theme_void() +
      labs(title = title, subtitle = paste0(subtitle, " No county-level records.")) +
      theme(plot.title = element_text(face = "bold", size = 20),
            plot.subtitle = element_text(size = 14, color = "grey40"))
  } else {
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
  }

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
  county_note <- paste0(" ", n_counties, " of 47 counties with recorded cases.")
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

# Folder name per intervention code (short, filesystem-safe)
intervention_dirs <- c(
  "INTERV-2026-03-04-0001"  = "Outputs/Plots/Renal_By_Intervention/AKI_Benefit_Package",
  "INTERV-2025-12-15-0001"  = "Outputs/Plots/Renal_By_Intervention/CKD_SHA_Input_Update",
  "INTERV-NRFH-2026-04-0007" = "Outputs/Plots/Renal_By_Intervention/Haemodialysis_Tariff",
  "INTERV-NRFH-2026-04-0008" = "Outputs/Plots/Renal_By_Intervention/Peritoneal_Dialysis",
  "INTERV-2025-11-05-0002"  = "Outputs/Plots/Renal_By_Intervention/Dialysis_Sessions_Increase",
  "INTERV-NRFH-2026-04-0009" = "Outputs/Plots/Renal_By_Intervention/Transplant_Services",
  "INTERV-2025-11-04-0008"  = "Outputs/Plots/Renal_By_Intervention/Immunosuppressant_Drug_Allocation",
  "INTERV-SHA-2026-04-0006" = "Outputs/Plots/Renal_By_Intervention/Post_Transplant_Scope"
)

# Package name per code, for ALL 8 known interventions (not just the ones
# with tracker data) - lets the no-data placeholder name itself correctly
# instead of a hardcoded string, in case a different intervention is the one
# with zero records in a future run.
intervention_names <- c(
  "INTERV-2026-03-04-0001"   = "Acute Kidney Injury (AKI) Benefit Package",
  "INTERV-2025-12-15-0001"   = "Updating SHA Input in Chronic Kidney Disease Treatments and Management",
  "INTERV-NRFH-2026-04-0007" = "Renal - Haemodialysis Tariff",
  "INTERV-NRFH-2026-04-0008" = "Renal - Peritoneal Dialysis (PD)",
  "INTERV-2025-11-05-0002"   = "Increase Number of Covered Dialysis Sessions to Three Per Week and Provide Medication",
  "INTERV-NRFH-2026-04-0009" = "Transplant Services",
  "INTERV-2025-11-04-0008"   = "Drug Allocation: Immunosuppressants for Renal Transplant Patients",
  "INTERV-SHA-2026-04-0006"  = "Post-Kidney Transplant Scope"
)

interventions <- by_intervention %>% distinct(`Intervention No`, Package)

#' No-data placeholder: same bar+map layout, but the "bar" side is replaced
#' with an explanatory text panel and the map is drawn all-grey. Used for
#' interventions with zero matching tracker records rather than silently
#' omitting them - "all interventions" means all interventions, including
#' the ones with nothing to show.
save_no_data_map <- function(package_dir, package_title, code, reason) {
  dir.create(package_dir, showWarnings = FALSE, recursive = TRUE)
  p_map <- ggplot(ken_shp_norm) + geom_sf(fill = "grey90", color = "white", linewidth = 0.3) +
    theme_void(base_size = 15)
  p_text <- ggplot() + theme_void() +
    labs(title = paste0(package_title, " (", code, ")"), subtitle = reason) +
    theme(plot.title = element_text(face = "bold", size = 20),
          plot.subtitle = element_text(size = 14, color = "grey40"))
  combined <- (p_text + p_map + plot_layout(widths = c(0.42, 0.58))) +
    plot_annotation(caption = paste0("Source: DHIS2 M&M tracker + KHIS aggregate. ", code, "."),
                     theme = theme(plot.caption = element_text(size = 13, color = "grey50", hjust = 0)))
  out <- file.path(package_dir, "02_Prevalence_DALYs_Maps.png")
  ggsave(out, combined, width = 16, height = 9.5, dpi = 300)
  cat("Saved (no-data placeholder):", out, "\n")
}

for (i in seq_len(nrow(interventions))) {
  code <- interventions$`Intervention No`[i]
  pkg  <- interventions$Package[i]
  dir  <- intervention_dirs[[code]]
  if (is.null(dir)) { cat("SKIP (no folder mapped):", code, "\n"); next }
  df_i <- by_intervention %>% filter(`Intervention No` == code)
  save_prev_dalys_map(df_i, dir, paste0(pkg, " (", code, ")"),
                       paste0("Source: DHIS2 M&M tracker + KHIS aggregate. ", code, "."))
}

# Interventions present in Intervention_Overview/County_All's Package listing
# but with zero matching tracker rows (filtered out by the !is.na(county)
# step above) still get a folder + image, generated explicitly here.
covered_codes <- interventions$`Intervention No`
missing_codes <- setdiff(names(intervention_dirs), covered_codes)
for (code in missing_codes) {
  save_no_data_map(
    intervention_dirs[[code]],
    intervention_names[[code]],
    code,
    "No modality-specific records identified in the DHIS2 M&M tracker for\nthis cascade subset (2022-2025). Zero cases, zero DALYs nationally."
  )
}

cat("\nAll per-intervention Renal maps generated (", nrow(interventions), "with data +",
    length(missing_codes), "no-data placeholder).\n")
