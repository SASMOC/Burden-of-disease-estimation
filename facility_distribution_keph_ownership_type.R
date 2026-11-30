# =============================================================================
# Distribution of facilities by KEPH level, ownership, and facility type
# Uses df_dfs (already joined to facilities_df) in the current R session
# =============================================================================

library(dplyr)
library(ggplot2)
library(scales)

stopifnot(exists("df_dfs"))

# CEMA color palette
colors_cema <- c(
  "#27aae1",
  "#fe7501",
  "#084887",
  "#efca08",
  "#497048",
  "#006d77"
)
cema_palette <- function(n) {
  if (n <= length(colors_cema)) colors_cema[seq_len(n)] else grDevices::colorRampPalette(colors_cema)(n)
}

# -----------------------------------------------------------------------------
# 1. Reduce to one row per unique facility (df_dfs is record-level)
# -----------------------------------------------------------------------------
facility_cols <- c(
  "official_name", "keph_level_name",
  "facility_type_name", "owner_type_name"
)
stopifnot(all(facility_cols %in% names(df_dfs)))

facilities_unique <- df_dfs |>
  distinct(official_name, .keep_all = TRUE) |>
  select(all_of(facility_cols))

cat("Unique facilities in df_dfs:", nrow(facilities_unique), "\n\n")

# -----------------------------------------------------------------------------
# 2. Distribution tables
# -----------------------------------------------------------------------------
dist_keph <- facilities_unique |>
  count(keph_level_name, name = "n_facilities") |>
  mutate(percent = round(100 * n_facilities / sum(n_facilities), 1)) |>
  arrange(desc(n_facilities))

dist_owner <- facilities_unique |>
  count(owner_type_name, name = "n_facilities") |>
  mutate(percent = round(100 * n_facilities / sum(n_facilities), 1)) |>
  arrange(desc(n_facilities))

dist_type <- facilities_unique |>
  count(facility_type_name, name = "n_facilities") |>
  mutate(percent = round(100 * n_facilities / sum(n_facilities), 1)) |>
  arrange(desc(n_facilities))

cat("=== By KEPH level ===\n"); print(dist_keph)
cat("\n=== By ownership ===\n"); print(dist_owner)
cat("\n=== By facility type ===\n"); print(dist_type)

# -----------------------------------------------------------------------------
# 2b. Cross-tabulated table: KEPH level x ownership x facility type
# -----------------------------------------------------------------------------
cross_tab <- facilities_unique |>
  count(keph_level_name, owner_type_name, facility_type_name,
        name = "n_facilities") |>
  mutate(percent = round(100 * n_facilities / sum(n_facilities), 1)) |>
  arrange(keph_level_name, owner_type_name, desc(n_facilities))

cat("\n=== Cross-tab: KEPH level x Ownership x Facility type ===\n")
print(cross_tab, n = Inf)

# Wide version: KEPH level x ownership, counts of facilities (summed across type)
cross_tab_wide_keph_owner <- facilities_unique |>
  count(keph_level_name, owner_type_name, name = "n_facilities") |>
  tidyr::pivot_wider(
    names_from = owner_type_name,
    values_from = n_facilities,
    values_fill = 0
  )

cat("\n=== KEPH level x Ownership (wide) ===\n")
print(cross_tab_wide_keph_owner)

# -----------------------------------------------------------------------------
# 3. Plots
# -----------------------------------------------------------------------------
plot_dist <- function(data, cat_col, title) {
  ggplot(data, aes(x = reorder(.data[[cat_col]], n_facilities), y = n_facilities,
                    fill = .data[[cat_col]])) +
    geom_col() +
    geom_text(aes(label = paste0(n_facilities, " (", percent, "%)")),
              hjust = -0.1, size = 3.3) +
    coord_flip() +
    scale_fill_manual(values = cema_palette(nrow(data)), guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18)), labels = comma) +
    labs(title = title, x = NULL, y = "Number of facilities") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"))
}

p_keph  <- plot_dist(dist_keph,  "keph_level_name",    "Facilities by KEPH Level")
p_owner <- plot_dist(dist_owner, "owner_type_name",    "Facilities by Ownership")
p_type  <- plot_dist(dist_type,  "facility_type_name", "Facilities by Facility Type")

print(p_keph)
print(p_owner)
print(p_type)

# Stacked bar: KEPH level x ownership
p_cross <- facilities_unique |>
  count(keph_level_name, owner_type_name, name = "n_facilities") |>
  ggplot(aes(x = keph_level_name, y = n_facilities, fill = owner_type_name)) +
  geom_col(position = "stack") +
  scale_fill_manual(values = cema_palette(n_distinct(facilities_unique$owner_type_name))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08)), labels = comma) +
  labs(title = "Facilities by KEPH Level and Ownership",
       x = NULL, y = "Number of facilities", fill = "Ownership") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        axis.text.x = element_text(angle = 30, hjust = 1))

print(p_cross)

# -----------------------------------------------------------------------------
# 4. Optional: save plots
# -----------------------------------------------------------------------------
ggsave("facilities_by_keph.png", p_keph, width = 8, height = 5, dpi = 300)
ggsave("facilities_by_ownership.png", p_owner, width = 8, height = 5, dpi = 300)
ggsave("facilities_by_type.png", p_type, width = 9, height = 7, dpi = 300)
ggsave("facilities_by_keph_ownership.png", p_cross, width = 9, height = 6, dpi = 300)
