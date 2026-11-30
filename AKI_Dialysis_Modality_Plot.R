# =============================================================================
# AKI_Dialysis_Modality_Plot.R
# Acute Kidney Disease (KHIS/SHA claims, Jul 2025 - Jun 2026):
# treatment-modality breakdown by age group, and modality/age composition.
# =============================================================================

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
library(pacman)
suppressMessages(suppressWarnings(
  p_load(dplyr, ggplot2, scales, patchwork, here)
))

colors_mine <- c(
  "#27aae1",
  "#fe7501",
  "#084887",
  "#efca08",
  "#497048",
  "#006d77"
)

out_dir <- here::here("Outputs")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

ggsave_safe <- function(filename, plot, width = 12, height = 8, dpi = 300) {
  fp <- file.path(out_dir, filename)
  tryCatch({
    ggsave(fp, plot = plot, width = width, height = height, dpi = dpi, bg = "white")
    message("Saved: ", fp)
  }, error = function(e) message("ggsave failed for ", filename, ": ", conditionMessage(e)))
}

# -----------------------------------------------------------------------------
# 1. Raw table (KHIS tracker total + SHA claims modality/age breakdown)
# -----------------------------------------------------------------------------
aki_tbl <- tribble(
  ~category,                                  ~modality,            ~age_group,        ~annual, ~quarterly,
  "Acute Kidney Disease (Total, KHIS)",        "Total",              "All ages",         46505,     11626,
  "Acute Haemodialysis - Child (<=12 years)",   "Haemodialysis",      "Child (<=12 yrs)",   3865,       966,
  "Acute Haemodialysis - Adult (>12 years)",   "Haemodialysis",      "Adult (>12 yrs)",  42371,     10593,
  "Acute Peritoneal Dialysis - Child",         "Peritoneal Dialysis","Child (<=12 yrs)",     17,         4,
  "Acute Peritoneal Dialysis - Adult",         "Peritoneal Dialysis","Adult (>12 yrs)",    201,        50
)

modality_breakdown <- aki_tbl %>% filter(modality != "Total")

# -----------------------------------------------------------------------------
# 2. Modality x age-group bar chart (SHA claims data, Jul 2025-Jun 2026)
#    Free y-scales per facet: Haemodialysis dwarfs Peritoneal Dialysis in
#    absolute terms, so each modality is shown on its own readable scale.
# -----------------------------------------------------------------------------
p_bars <- ggplot(modality_breakdown,
                  aes(x = age_group, y = annual, fill = age_group)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = comma(annual)), vjust = -0.4, size = 3.6, fontface = "bold") +
  facet_wrap(~modality, scales = "free_y") +
  scale_fill_manual(values = colors_mine[c(1, 2)]) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "Acute Kidney Disease: Annual Patients by Dialysis Modality and Age",
    subtitle = "SHA claims data, July 2025 - June 2026",
    x = NULL, y = "Annual patients",
    fill = "Age group"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    strip.text = element_text(face = "bold", size = 11),
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

# -----------------------------------------------------------------------------
# 3. Modality composition donut (share of all SHA claims patients)
# -----------------------------------------------------------------------------
modality_comp <- tibble(
  modality = c("Haemodialysis", "Peritoneal Dialysis", "Renal Transplant"),
  pct = c(99.12, 0.46, 0.11)
) %>%
  mutate(
    modality = factor(modality, levels = modality),
    ymax = cumsum(pct),
    ymin = lag(ymax, default = 0),
    label_pos = (ymax + ymin) / 2,
    label = paste0(modality, "\n", pct, "%")
  )

p_donut <- ggplot(modality_comp, aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = modality)) +
  geom_rect(color = "white") +
  coord_polar(theta = "y") +
  xlim(c(1.5, 4)) +
  scale_fill_manual(values = colors_mine[c(1, 2, 3)]) +
  labs(title = "Treatment Modality Share (SHA claims)", fill = NULL) +
  geom_text(
    data = modality_comp %>% filter(pct >= 1),
    aes(x = 3.5, y = label_pos, label = label),
    inherit.aes = FALSE, size = 3.6, fontface = "bold", color = "white"
  ) +
  theme_void(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "bottom"
  )

# -----------------------------------------------------------------------------
# 4. Age composition donut (KHIS tracker: <=12 vs >12 years)
# -----------------------------------------------------------------------------
age_comp <- tibble(
  age_group = c("<=12 years", ">12 years"),
  pct = c(8.08, 91.92)
) %>%
  mutate(
    age_group = factor(age_group, levels = age_group),
    ymax = cumsum(pct),
    ymin = lag(ymax, default = 0),
    label_pos = (ymax + ymin) / 2,
    label = paste0(age_group, "\n", pct, "%")
  )

p_age_donut <- ggplot(age_comp, aes(ymax = ymax, ymin = ymin, xmax = 4, xmin = 3, fill = age_group)) +
  geom_rect(color = "white") +
  coord_polar(theta = "y") +
  xlim(c(1.5, 4)) +
  scale_fill_manual(values = colors_mine[c(4, 5)]) +
  labs(title = "Age Composition (KHIS tracker)", fill = NULL) +
  geom_text(aes(x = 3.5, y = label_pos, label = label),
            inherit.aes = FALSE, size = 3.6, fontface = "bold", color = "white") +
  theme_void(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "bottom"
  )

# -----------------------------------------------------------------------------
# 5. Combine into one panel
# -----------------------------------------------------------------------------
combined <- p_bars / (p_donut | p_age_donut) +
  plot_layout(heights = c(1.1, 1)) +
  plot_annotation(
    caption = "Source: KHIS tracker and SHA claims data (modality/age composition), Jul 2025 - Jun 2026.\n Kidney Disease figures are not segregated into CKD vs AKI(disease)."
  )

ggsave_safe("AKI_Dialysis_Modality_Panel.png", combined, width = 13, height = 11)
ggsave_safe("AKI_Dialysis_Modality_Bars.png", p_bars, width = 12, height = 7)

print(combined)

