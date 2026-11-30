# =============================================================================
# 09_intervention_ppt.R
# Reusable generator for a data-only evidence PowerPoint per intervention:
# Title -> Context & Methodology -> Burden of Disease Summary -> Demographics
# -> Geographic Distribution (map) -> Condition Distribution (optional) ->
# Data Sources. Deliberately does NOT include clinical-effectiveness, tariff-
# gap, budget-impact, or patient-case slides from the Anti-D template - those
# require literature/tariff research not sourced from the DHIS2 tracker.
#
# All narrative text is written in third person, per standing instruction.
# Slides are ordered to walk a reviewer through the argument top-to-bottom,
# per standing instruction.
# =============================================================================

suppressMessages({ library(officer); library(flextable); library(magrittr) })

CEMA_BLUE <- "#084887"
CEMA_ACCENT <- "#27aae1"

#' Build one intervention's data-only evidence deck
#'
#' @param output_path where to save the .pptx
#' @param intervention_name,intervention_code
#' @param context_text third-person paragraph: what the intervention is/covers
#' @param methodology_text third-person paragraph: estimation method used
#' @param summary_table data.frame with columns Metric, Value (e.g. Cases,
#'   Deaths, DALYs, with 95% CI baked into the Value string where available)
#' @param demographics_text third-person paragraph on age/sex distribution
#' @param map_image_path path to the Prevalence/DALYs map PNG (or NULL to skip)
#' @param distribution_image_path path to a condition-distribution PNG (or
#'   NULL to skip)
#' @param data_source_text third-person paragraph describing data sources
build_intervention_ppt <- function(output_path, intervention_name, intervention_code,
                                   context_text, methodology_text, summary_table,
                                   demographics_text, map_image_path = NULL,
                                   distribution_image_path = NULL, data_source_text) {

  doc <- read_pptx()

  title_style <- fp_text(font.size = 28, bold = TRUE, color = CEMA_BLUE)
  subtitle_style <- fp_text(font.size = 16, color = "grey40")
  body_style <- fp_text(font.size = 14, color = "black")

  # ---- Slide 1: Title ----
  doc <- add_slide(doc, layout = "Title Slide", master = "Office Theme")
  doc <- ph_with(doc, value = fpar(ftext(intervention_name, title_style)),
                 location = ph_location_type(type = "ctrTitle"))
  doc <- ph_with(doc, value = fpar(ftext(intervention_code, subtitle_style)),
                 location = ph_location_type(type = "subTitle"))

  # ---- Slide 2: Context & Methodology ----
  doc <- add_slide(doc, layout = "Title and Content", master = "Office Theme")
  doc <- ph_with(doc, value = "Context & Methodology", location = ph_location_type(type = "title"))
  doc <- ph_with(doc,
    value = block_list(
      fpar(ftext("Context", fp_text(font.size = 16, bold = TRUE))),
      fpar(ftext(context_text, body_style)),
      fpar(ftext("", body_style)),
      fpar(ftext("Methodology", fp_text(font.size = 16, bold = TRUE))),
      fpar(ftext(methodology_text, body_style))
    ),
    location = ph_location_type(type = "body")
  )

  # ---- Slide 3: Burden of Disease Summary ----
  doc <- add_slide(doc, layout = "Title Only", master = "Office Theme")
  doc <- ph_with(doc, value = "Burden of Disease Summary", location = ph_location_type(type = "title"))
  ft <- flextable(summary_table) %>%
    theme_vanilla() %>%
    bg(part = "header", bg = CEMA_BLUE) %>%
    color(part = "header", color = "white") %>%
    fontsize(size = 13, part = "all") %>%
    autofit()
  doc <- ph_with(doc, value = ft, location = ph_location(left = 0.6, top = 1.6, width = 9, height = 4.5))

  # ---- Slide 4: Demographics ----
  doc <- add_slide(doc, layout = "Title and Content", master = "Office Theme")
  doc <- ph_with(doc, value = "Demographics", location = ph_location_type(type = "title"))
  doc <- ph_with(doc, value = fpar(ftext(demographics_text, body_style)),
                 location = ph_location_type(type = "body"))

  # ---- Slide 5: Geographic Distribution ----
  if (!is.null(map_image_path) && file.exists(map_image_path)) {
    doc <- add_slide(doc, layout = "Title Only", master = "Office Theme")
    doc <- ph_with(doc, value = "Geographic Distribution - Prevalence & DALYs by County",
                   location = ph_location_type(type = "title"))
    doc <- ph_with(doc, value = external_img(map_image_path, width = 5.8, height = 6.9),
                   location = ph_location(left = 2.1, top = 1.2))
  }

  # ---- Slide 6: Condition/Category Distribution (optional) ----
  if (!is.null(distribution_image_path) && file.exists(distribution_image_path)) {
    doc <- add_slide(doc, layout = "Title Only", master = "Office Theme")
    doc <- ph_with(doc, value = "Distribution by Condition/Category",
                   location = ph_location_type(type = "title"))
    doc <- ph_with(doc, value = external_img(distribution_image_path, width = 8.8, height = 4.9),
                   location = ph_location(left = 0.6, top = 1.9))
  }

  # ---- Slide 7: Data Sources ----
  doc <- add_slide(doc, layout = "Title and Content", master = "Office Theme")
  doc <- ph_with(doc, value = "Data Sources", location = ph_location_type(type = "title"))
  doc <- ph_with(doc, value = fpar(ftext(data_source_text, body_style)),
                 location = ph_location_type(type = "body"))

  print(doc, target = output_path)
  cat("Saved:", output_path, "\n")
  invisible(output_path)
}

# Standard data-source paragraph, reused verbatim across interventions since
# the underlying pipeline is the same for all of them.
STANDARD_DATA_SOURCE_TEXT <- paste(
  "Case and death counts are drawn from the DHIS2 Mortality & Morbidity (M&M)",
  "tracker for 2022-2025, covering records reported directly by health facilities.",
  "Where indicated, tracker counts are adjusted using Method 1b (Level 4-6",
  "facility reporting-rate weighting) or triangulated against KHIS aggregate",
  "register data (MOH 711) to account for incomplete facility reporting.",
  "Population denominators and life expectancy come from the CEMA warehouse",
  "life-expectancy dataset, stratified by county, year, and age group for",
  "women of reproductive age (15-49 years). Disability weights are drawn from",
  "the Global Burden of Disease (GBD) 2019 study."
)
