# =============================================================================
# Distribution plots for all Maternal-category packages computed this session.
# Reads the already-saved Excel outputs (no need to re-source master_cleaning.R
# / reload the cached tracker dataset) and produces one condition-distribution
# bar chart per package, saved into the existing Outputs/Plots/<Package>/
# folders (as Distribution.png, alongside the existing 01/02 plots there).
#
# Uses the project's CEMA brand palette (colors_cema) per standing instruction,
# not ggplot defaults.
# =============================================================================

suppressMessages({ library(tidyverse); library(readxl); library(scales) })

colors_cema <- c(
  "#27aae1",
  "#fe7501",
  "#084887",
  "#efca08",
  "#497048",
  "#006d77"
)

theme_cema <- function() {
  # NOTE: these charts use coord_flip(). Verified empirically (not assumed):
  # ggplot2 swaps which theme element controls which VISUAL position when
  # coord_flip() is active - axis.title.y is what blanks the category axis
  # (rendered on the left after flip), axis.title.x is what carries the
  # metric-axis label (e.g. "Cases", rendered at the bottom after flip).
  theme_minimal(base_size = 12) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(color = "grey90", linewidth = 0.3),
      axis.title.y = element_blank(),
      axis.title.x = element_text(color = "grey30", size = 10),
      plot.title = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(color = "grey40", size = 10),
      plot.caption = element_text(color = "grey50", size = 8, hjust = 0)
    )
}

#' One horizontal bar chart: category distribution for one package
#' @param df data frame with columns `label` (category) and `value` (metric to plot)
#' @param accent one hex color from colors_cema for this package's bars
#' @param title,subtitle,caption chart text
#' @param y_label axis label for the value axis (e.g. "Cases")
#' @param value_fmt formatting function for the direct labels (e.g. comma, percent)
plot_distribution <- function(df, accent, title, subtitle, caption, y_label = "Cases", value_fmt = scales::comma) {
  df <- df %>% arrange(value) %>% mutate(label = factor(label, levels = label))
  ggplot(df, aes(x = label, y = value)) +
    geom_col(fill = accent, width = 0.65) +
    geom_text(aes(label = value_fmt(value)), hjust = -0.1, size = 3.2, color = "grey20") +
    coord_flip(clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18)), labels = value_fmt) +
    labs(title = title, subtitle = subtitle, caption = caption, y = y_label) +
    theme_cema()
}

save_plot <- function(plot_obj, package_dir, height = 5) {
  dir.create(package_dir, showWarnings = FALSE, recursive = TRUE)
  out <- file.path(package_dir, "Distribution.png")
  ggsave(out, plot_obj, width = 9, height = height, dpi = 300)
  cat("Saved:", out, "\n")
}

# -----------------------------------------------------------------------------
# 1. Maternal Delivery Level 6 - by delivery group (Method 1b)
# -----------------------------------------------------------------------------
d1 <- read_excel("Outputs/Delivery_Type_Categories_Level6_20260824.xlsx", sheet = "Delivery_Group_Summary")
p1 <- plot_distribution(
  df = d1 %>% transmute(label = delivery_group, value = cases),
  accent = colors_cema[1],
  title = "Maternity - Delivery Tariffs (Level 6)",
  subtitle = "Cases by delivery group, Method 1b (Level 4-6 weighted), 2022-2025",
  caption = "Source: DHIS2 M&M tracker, Level 6 facilities only. INTERV-NRFH-2026-04-0006."
)
save_plot(p1, "Outputs/Plots/Maternal_Delivery_Level6", height = 4)

# -----------------------------------------------------------------------------
# 2. Maternal Complications (RMNCAH-0006) - real per-condition Method 1b cases
#    (Pre-eclampsia/Eclampsia shown split, not pre-combined into PET-Eclampsia,
#    for a more informative distribution chart)
# -----------------------------------------------------------------------------
d2 <- tibble::tribble(
  ~label,                          ~value,
  "Pre-eclampsia",                 20560,
  "Postpartum haemorrhage (PPH)",  11477,
  "Puerperal sepsis",               5571,
  "Eclampsia",                       5402
)
p2 <- plot_distribution(
  df = d2, accent = colors_cema[2],
  title = "Maternal Complication Management",
  subtitle = "Cases by condition, Method 1b (Level 4-6 weighted), 2022-2025",
  caption = "Source: DHIS2 M&M tracker. INTERV-RMNCAH-2026-04-0006."
)
save_plot(p2, "Outputs/Plots/Maternal_Conditions", height = 4)

# -----------------------------------------------------------------------------
# 3. Anti-D Serum & Blood Thinner - by ICD condition (Method 1b)
# -----------------------------------------------------------------------------
d3 <- read_excel("Outputs/AntiD_BloodThinner_Condition_Proportions_20260814.xlsx", sheet = "Condition_Proportions")
p3 <- plot_distribution(
  df = d3 %>% transmute(label = str_wrap(icd_category, 40), value = method1b_cases),
  accent = colors_cema[3],
  title = "Anti-D Serum & Blood Thinner for Expectant Women",
  subtitle = "Cases by ICD-11 condition, Method 1b (Level 4-6 weighted), 2022-2025",
  caption = "Source: DHIS2 M&M tracker. INTERV-2026-03-30-0005."
)
save_plot(p3, "Outputs/Plots/Anti-D_Serum", height = 5)
save_plot(p3, "Outputs/Plots/Blood_Thinner", height = 5)

# -----------------------------------------------------------------------------
# 4. Preconception Care Package - full 14-condition burden (Method 1b)
# -----------------------------------------------------------------------------
d4 <- read_excel("Outputs/Preconception_Care_Full_BoD_by_Condition_20260814.xlsx", sheet = "Condition_Burden")
p4 <- plot_distribution(
  df = d4 %>% transmute(label = str_wrap(condition, 45), value = cases),
  accent = colors_cema[4],
  title = "Preconception Care Package",
  subtitle = "Cases by condition, Method 1b (Level 4-6 weighted), 2022-2025",
  caption = "Source: DHIS2 M&M tracker. INTERV-RMNCAH-2026-04-0001."
)
save_plot(p4, "Outputs/Plots/Preconception_Care", height = 7)

# -----------------------------------------------------------------------------
# 5. Post-Abortion Care (PAC) - by abortion type (KHIS-triangulated estimated cases)
# -----------------------------------------------------------------------------
d5 <- read_excel("Outputs/Post_Abortion_Care_20260812.xlsx", sheet = "Proportions")
p5 <- plot_distribution(
  df = d5 %>% transmute(label = str_wrap(abortion_type, 30), value = estimated_cases),
  accent = colors_cema[5],
  title = "Post-Abortion Care (PAC) - Medical and Surgical",
  subtitle = "Estimated cases by abortion type, KHIS-triangulated, 2022-2025",
  caption = "Source: DHIS2 M&M tracker + KHIS aggregate. INTERV-RMNCAH-2026-04-0011."
)
save_plot(p5, "Outputs/Plots/Post_Abortion_Care", height = 4)

# -----------------------------------------------------------------------------
# 6. Combined overview - all 5 packages' top category, one comparison chart
# -----------------------------------------------------------------------------
overview <- bind_rows(
  d1 %>% slice_max(cases, n = 1) %>% transmute(package = "Delivery L6 (top group)", label = delivery_group, value = cases),
  d2 %>% slice_max(value, n = 1) %>% transmute(package = "Maternal Complications (top)", label = label, value = value),
  d3 %>% slice_max(method1b_cases, n = 1) %>% transmute(package = "Anti-D/Blood Thinner (top)", label = icd_category, value = method1b_cases),
  d4 %>% slice_max(cases, n = 1) %>% transmute(package = "Preconception Care (top)", label = condition, value = cases),
  d5 %>% slice_max(estimated_cases, n = 1) %>% transmute(package = "PAC (top)", label = abortion_type, value = estimated_cases)
) %>% arrange(value) %>% mutate(package = factor(package, levels = package))

# Exactly 5 packages here (<= 6 CEMA colors) - use the distinct swatches
# directly rather than colorRampPalette, which produces muddy in-between
# hues when interpolating across only a handful of points.
n_pkg <- nrow(overview)
bar_colors <- if (n_pkg <= length(colors_cema)) colors_cema[seq_len(n_pkg)] else colorRampPalette(colors_cema)(n_pkg)

p6 <- ggplot(overview, aes(x = package, y = value)) +
  geom_col(aes(fill = package), width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = comma(value)), hjust = -0.1, size = 3.2, color = "grey20") +
  coord_flip(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18)), labels = comma) +
  scale_fill_manual(values = setNames(bar_colors, levels(overview$package))) +
  labs(
    title = "Maternal packages - leading condition/category by cases",
    subtitle = "Highest-volume category within each package, Method 1b / KHIS-triangulated, 2022-2025",
    caption = "See individual package charts for full distributions.",
    y = "Cases"
  ) +
  theme_cema()
save_plot(p6, "Outputs/Plots/Package_Summary", height = 4.5)

cat("\nAll distribution plots generated.\n")
