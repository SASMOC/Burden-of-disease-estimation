# =============================================================================
# package_disease_intervention_summary.R
# Totals and distributions of interventions vs. diseases/conditions for five
# HTA packages: Renal, Mental Health Wellness, Maternal and Child Health,
# Surgical, and Optical Care.
#
# Sources:
#  - Outputs/disease_worked_on_currently.xlsx (Disease_ICD_List sheet), a
#    local snapshot of the "final_template" Google Sheet extracted by
#    R/extract_disease_by_package.R. Covers Renal, Mental Health, Maternal
#    Healthcare, and Surgical packages. Re-run that script first if a fresher
#    snapshot is available/needed (requires network access to Google Sheets).
#  - Outputs/Optical_Care_Burden_of_Disease_20260817.xlsx (ICD_Category_Summary
#    + Metadata sheets), since Optical Care is not yet in the sheet above.
# =============================================================================

library(dplyr)
library(tidyr)
library(readxl)
library(ggplot2)
library(forcats)

colors_cema <- c(
  "#27aae1",
  "#fe7501",
  "#084887",
  "#efca08",
  "#497048",
  "#006d77"
)

dir.create("Outputs/Plots/Package_Summary", showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------
# 1. Renal / Mental Health / Maternal / Surgical, from the sheet extract
# -----------------------------------------------------------------------
disease_list_path <- "Outputs/disease_worked_on_currently.xlsx"
dl <- read_excel(disease_list_path, sheet = "Disease_ICD_List")

package_rename <- c(
  "Renal package"                = "Renal Package",
  "Mental Health"                = "Mental Health Wellness Package",
  "Maternal Healthcare Package"  = "Maternal and Child Health Package",
  "Surgical package"             = "Surgical Package"
)

dl_targets <- dl |>
  filter(package %in% names(package_rename)) |>
  mutate(package = recode(package, !!!package_rename))

per_intervention_sheet <- dl_targets |>
  group_by(package, intervention) |>
  summarise(n_diseases = n_distinct(coalesce(icd11_code, disease_condition)), .groups = "drop")

package_totals_sheet <- dl_targets |>
  group_by(package) |>
  summarise(
    n_interventions   = n_distinct(intervention),
    n_diseases_unique = n_distinct(coalesce(icd11_code, disease_condition)),
    .groups = "drop"
  )

# -----------------------------------------------------------------------
# 2. Optical Care Package, from its own Burden-of-Disease workbook
#    (ICD categories act as the diseases/conditions list; the package
#    currently has a single intervention)
# -----------------------------------------------------------------------
optical_path <- "Outputs/Optical_Care_Burden_of_Disease_20260817.xlsx"
optical_icd  <- read_excel(optical_path, sheet = "ICD_Category_Summary")

optical_conditions <- optical_icd |>
  distinct(icd_category) |>
  mutate(icd_category = trimws(icd_category))

optical_intervention_no <- optical_icd |>
  distinct(`Intervention No`) |>
  pull(`Intervention No`)

per_intervention_optical <- tibble(
  package     = "Optical Care Package",
  intervention = "Optical Care - Level 6 Facilities Package",
  n_diseases  = n_distinct(optical_conditions$icd_category)
)

package_totals_optical <- tibble(
  package           = "Optical Care Package",
  n_interventions   = 1L,
  n_diseases_unique = n_distinct(optical_conditions$icd_category)
)

# -----------------------------------------------------------------------
# 3. Combine
# -----------------------------------------------------------------------
package_order <- c(
  "Renal Package",
  "Mental Health Wellness Package",
  "Maternal and Child Health Package",
  "Surgical Package",
  "Optical Care Package"
)

per_intervention <- bind_rows(per_intervention_sheet, per_intervention_optical) |>
  mutate(package = factor(package, levels = package_order))

package_totals <- bind_rows(package_totals_sheet, package_totals_optical) |>
  mutate(package = factor(package, levels = package_order)) |>
  arrange(package)

print(package_totals)

write.csv(package_totals, "Outputs/package_disease_intervention_totals.csv", row.names = FALSE)
write.csv(per_intervention, "Outputs/package_disease_by_intervention.csv", row.names = FALSE)

# -----------------------------------------------------------------------
# 4. Visualization 1 — total interventions vs. unique diseases/conditions
#    per package (paired bars)
# -----------------------------------------------------------------------
totals_long <- package_totals |>
  pivot_longer(
    cols = c(n_interventions, n_diseases_unique),
    names_to = "metric",
    values_to = "count"
  ) |>
  mutate(metric = recode(metric,
    n_interventions   = "Interventions",
    n_diseases_unique = "Diseases/Conditions"
  ))

p1 <- ggplot(totals_long, aes(x = package, y = count, fill = metric)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = count),
            position = position_dodge(width = 0.7), vjust = -0.4, size = 3.6) +
  scale_fill_manual(values = colors_cema[c(1, 2)]) +
  labs(
    title = "Interventions vs. unique diseases/conditions by package",
    x = NULL, y = "Count", fill = NULL,
    caption = "Renal/Mental Health/Maternal/Surgical: Outputs/disease_worked_on_currently.xlsx (snapshot 2026-08-10).\nOptical Care: Outputs/Optical_Care_Burden_of_Disease_20260817.xlsx (ICD_Category_Summary)."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1),
    plot.caption = element_text(size = 7, color = "gray40", hjust = 0),
    legend.position = "top"
  )

ggsave("Outputs/Plots/Package_Summary/1_Totals_by_Package.png", p1, width = 9, height = 6, dpi = 300)

# -----------------------------------------------------------------------
# 5. Visualization 2 — distribution of diseases/conditions per
#    intervention, within each package (stacked bars: one segment per
#    intervention, height = its disease/condition count)
# -----------------------------------------------------------------------
per_intervention_plot <- per_intervention |>
  mutate(intervention = fct_reorder(intervention, n_diseases))

pal_extended <- colorRampPalette(colors_cema)(n_distinct(per_intervention_plot$intervention))

p2 <- ggplot(per_intervention_plot,
             aes(x = package, y = n_diseases, fill = intervention)) +
  geom_col(width = 0.6, color = "white", linewidth = 0.2) +
  scale_fill_manual(values = pal_extended, guide = "none") +
  labs(
    title = "Distribution of diseases/conditions across interventions, by package",
    subtitle = "Each segment is one intervention; segment height = its distinct disease/condition count",
    x = NULL, y = "Diseases/Conditions"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave("Outputs/Plots/Package_Summary/2_Disease_Distribution_Stacked.png", p2, width = 9, height = 6, dpi = 300)

# -----------------------------------------------------------------------
# 6. Visualization 3 — spread of diseases/conditions per intervention
#    (jittered points + boxplot, shows how concentrated/skewed each
#    package's interventions are)
# -----------------------------------------------------------------------
p3 <- ggplot(per_intervention, aes(x = package, y = n_diseases, fill = package)) +
  geom_boxplot(width = 0.5, alpha = 0.5, outlier.shape = NA) +
  geom_jitter(width = 0.12, size = 2.4, aes(color = package), show.legend = FALSE) +
  scale_fill_manual(values = colors_cema, guide = "none") +
  scale_color_manual(values = colors_cema) +
  labs(
    title = "Spread of diseases/conditions per intervention, by package",
    x = NULL, y = "Diseases/conditions per intervention"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave("Outputs/Plots/Package_Summary/3_Disease_Spread_Boxplot.png", p3, width = 9, height = 6, dpi = 300)

message("[package_disease_intervention_summary] Done. Plots in Outputs/Plots/Package_Summary/, ",
        "tables in Outputs/package_disease_intervention_totals.csv and Outputs/package_disease_by_intervention.csv")
