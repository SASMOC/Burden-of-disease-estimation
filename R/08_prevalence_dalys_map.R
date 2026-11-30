# =============================================================================
# 08_prevalence_dalys_map.R
# Shared helper: Prevalence + DALYs choropleth map + county bar chart, in CEMA
# brand colors. Appended (via source() + one call) to the end of each
# per-intervention run_*.R script (run_AKI_*.R, run_CKD_*.R) - those scripts
# already compute results$county (county, Population, Cases, Deaths, DALYs)
# via run_burden_analysis() and call generate_plots() for 4 other charts, but
# none of them produce a prevalence/DALYs map. This fills that gap without
# touching the existing per-script code.
# =============================================================================

suppressMessages({ library(dplyr); library(ggplot2); library(sf); library(patchwork); library(scales); library(forcats) })

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
cema_seq_ramp <- colorRampPalette(c("#eaf6fc", colors_cema[1], colors_cema[3]))

.load_ken_shp_norm <- function() {
  ken_shp <- sf::st_read("kenya_shape_files/gadm41_KEN_1.shp", quiet = TRUE) %>%
    dplyr::mutate(county = stringr::str_squish(stringr::str_trim(gsub("-", " ", NAME_1))))
  county_alias <- c(
    "Nairobi City"    = "Nairobi",
    "Muranga"         = "Murang'a",
    "Tharaka Nithi"   = "Tharaka-Nithi",
    "Taita Taveta"    = "Taita-Taveta",
    "Elgeyo Marakwet" = "Elgeyo Marakwet"
  )
  ken_shp %>%
    dplyr::mutate(county = dplyr::recode(county, !!!county_alias)) %>%
    dplyr::group_by(county) %>%
    dplyr::summarise(geometry = sf::st_union(geometry), .groups = "drop") %>%
    sf::st_as_sf() %>%
    sf::st_make_valid()
}

.plot_bar_map <- function(df, value_col, value_label, title, subtitle, ken_shp_norm) {
  value_sym <- rlang::sym(value_col)
  bar_df <- df %>% dplyr::filter(!!value_sym > 0) %>% dplyr::arrange(dplyr::desc(!!value_sym)) %>%
    dplyr::slice_head(n = 20) %>% dplyr::mutate(county = forcats::fct_reorder(county, !!value_sym))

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

  overlay <- ken_shp_norm %>% dplyr::left_join(df, by = "county")
  p_map <- ggplot(overlay) +
    geom_sf(aes(fill = !!value_sym), color = "white", linewidth = 0.3) +
    scale_fill_gradientn(colors = cema_seq_ramp(20), na.value = "grey90", name = value_label, labels = scales::comma) +
    theme_void(base_size = 15) +
    theme(legend.title = element_text(size = 14), legend.text = element_text(size = 13),
          legend.key.size = unit(0.9, "cm"))

  p_bar + p_map + patchwork::plot_layout(widths = c(0.42, 0.58))
}

#' Save the Prevalence + DALYs map for one intervention's results$county
#'
#' @param results the list returned by run_burden_analysis() - must have $county
#'   with columns county, Population, Cases, DALYs (as produced by every
#'   run_AKI_*.R / run_CKD_*.R script in this project)
#' @param out_dir the intervention's Plots/ directory (same as generate_plots())
#' @param package_title human-readable intervention/package name for the title
#' @param intervention_id e.g. "INTERV-2025-12-15-0001", for the caption
save_prevalence_dalys_map <- function(results, out_dir, package_title, intervention_id) {
  county_df <- results$county %>%
    dplyr::mutate(prevalence = round(ifelse(is.na(Population) | Population == 0, 0,
                                            Cases / Population * 1e5), 2)) %>%
    dplyr::rename(dalys = DALYs)

  ken_shp_norm <- .load_ken_shp_norm()
  n_counties <- sum(!is.na(county_df$prevalence) & county_df$prevalence > 0)
  county_note <- paste0(" ", n_counties, " of 47 counties with recorded cases.")

  p_prev <- .plot_bar_map(county_df, "prevalence", "Prevalence per 100k",
                           paste0(package_title, " - Prevalence by county"),
                           paste0("2022-2025.", county_note), ken_shp_norm)
  p_dalys <- .plot_bar_map(county_df, "dalys", "DALYs",
                            paste0(package_title, " - DALYs by county"),
                            paste0("2022-2025.", county_note), ken_shp_norm)

  combined <- (p_prev / p_dalys) +
    patchwork::plot_annotation(
      caption = paste0("Source: DHIS2 M&M tracker. ", intervention_id, "."),
      theme = theme(plot.caption = element_text(size = 13, color = "grey50", hjust = 0))
    )
  out <- file.path(out_dir, "4_Prevalence_DALYs_Map.png")
  ggsave(out, combined, width = 16, height = 19, dpi = 300)
  cat("Saved:", out, "\n")
  invisible(out)
}
