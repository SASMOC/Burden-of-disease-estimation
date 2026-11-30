# =============================================================================
# GBD_Kenya_Prevalence_99pct_Analysis.R
# Reads the IHME GBD subnational-Kenya extract (GBD.rds - 19.9M rows, 47
# counties + national "Kenya" aggregate, 16 causes, 2013-2023), combines the
# relevant Kenya-national slices into one Excel workbook, and identifies the
# smallest set of causes whose cumulative Prevalence reaches 99% of Kenya's
# total (most recent year, 2023).
#
# NOTE ON DOUBLE-COUNTING: "Osteoarthritis knee/hand/hip/other" are GBD
# sub-site breakdowns of the parent cause "Osteoarthritis" (their values sum
# to ~1.98M vs the parent's 1.82M - consistent with a cause-hierarchy
# relationship, not 4 independent causes). Including both the parent and its
# sub-sites in a cumulative ranking would double-count the same burden, so
# the 99% ranking below uses only the 12 top-level causes (parent
# Osteoarthritis, not its 4 sub-sites).
# =============================================================================

suppressMessages({ library(data.table); library(dplyr); library(openxlsx); library(ggplot2); library(scales) })

colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")

d <- readRDS("GBD.rds")
setDT(d)

OSTEO_SUBSITES <- c("Osteoarthritis knee", "Osteoarthritis hand", "Osteoarthritis hip", "Osteoarthritis other")

# -----------------------------------------------------------------------------
# 1. Kenya-national, Both sexes, All ages, absolute Number, 2023 - all 6 measures
# -----------------------------------------------------------------------------
kenya_national_2023 <- d[location_name == "Kenya" & sex_name == "Both" & age_name == "All ages" &
                          metric_name == "Number" & year == 2023,
                          .(measure_name, cause_name, val, upper, lower)]

# -----------------------------------------------------------------------------
# 2. Prevalence cumulative-to-99% ranking (top-level causes only)
# -----------------------------------------------------------------------------
prev_2023 <- kenya_national_2023[measure_name == "Prevalence" & !cause_name %in% OSTEO_SUBSITES][order(-val)]
prev_2023[, Rank := .I]
fmt_n <- function(x) formatC(round(x, 0), format = "f", digits = 0, big.mark = ",")
prevalence_99pct_ranking <- prev_2023[, .(
  Rank,
  `Cause (IHME GBD)` = cause_name,
  `Prevalence (cases)` = fmt_n(val),
  `95% UI` = paste0(fmt_n(lower), " - ", fmt_n(upper)),
  `% of Total Prevalence` = round(val / sum(val) * 100, 2),
  `Cumulative %` = round(cumsum(val) / sum(val) * 100, 2)
)]

n_causes_99pct <- which(prevalence_99pct_ranking$`Cumulative %` >= 99)[1]

cat("=== Kenya Prevalence 2023 - causes ranked, cumulative % ===\n")
print(as.data.frame(prevalence_99pct_ranking))
cat("\n", n_causes_99pct, "of", nrow(prevalence_99pct_ranking),
    "top-level causes account for >=99% of Kenya's total prevalence (",
    round(prevalence_99pct_ranking$`Cumulative %`[n_causes_99pct], 2), "%).\n", sep = "")

# -----------------------------------------------------------------------------
# 3. All-measures ranking (Deaths, DALYs, YLDs, YLLs, Incidence too, for reference)
# -----------------------------------------------------------------------------
all_measures_ranked <- kenya_national_2023[!cause_name %in% OSTEO_SUBSITES] %>%
  group_by(measure_name) %>%
  arrange(measure_name, desc(val)) %>%
  mutate(Rank = row_number(),
         `% of Total` = round(val / sum(val) * 100, 2),
         `Cumulative %` = round(cumsum(val) / sum(val) * 100, 2)) %>%
  ungroup() %>%
  transmute(Measure = measure_name, Rank, Cause = cause_name,
           Value = fmt_n(val), `% of Total`, `Cumulative %`)

# -----------------------------------------------------------------------------
# Export to Excel
# -----------------------------------------------------------------------------
wb <- createWorkbook()
header_style <- createStyle(fgFill = "#084887", fontColour = "#FFFFFF", textDecoration = "bold",
                             halign = "center", valign = "center", wrapText = TRUE,
                             fontSize = 11, fontName = "Calibri")
write_sheet <- function(wb, sheet_name, df) {
  addWorksheet(wb, sheet_name, gridLines = FALSE)
  writeDataTable(wb, sheet_name, df, tableStyle = "TableStyleMedium2", headerStyle = header_style,
                 withFilter = TRUE, bandedRows = TRUE)
  setColWidths(wb, sheet_name, cols = seq_along(names(df)), widths = "auto")
  freezePane(wb, sheet_name, firstRow = TRUE)
}

write_sheet(wb, "Prevalence_99pct_Ranking", as.data.frame(prevalence_99pct_ranking))
write_sheet(wb, "All_Measures_Ranked_2023", as.data.frame(all_measures_ranked))
write_sheet(wb, "Kenya_National_2023_Raw", as.data.frame(kenya_national_2023))

metadata <- data.frame(
  Parameter = c("Source", "Location", "Year", "Sex", "Age group", "Metric",
               "Osteoarthritis note", "Causes to reach 99% cumulative prevalence", "Date generated"),
  Value = c("IHME Global Burden of Disease (GBD), subnational Kenya extract (GBD.rds)",
           "Kenya (national aggregate)", "2023", "Both", "All ages", "Number (absolute cases)",
           "Osteoarthritis knee/hand/hip/other excluded from ranking - sub-sites of the parent Osteoarthritis cause, included separately would double-count",
           paste0(n_causes_99pct, " of ", nrow(prevalence_99pct_ranking), " top-level causes"),
           format(Sys.Date(), "%d %B %Y")),
  check.names = FALSE
)
write_sheet(wb, "Metadata", metadata)

out_file <- file.path("Outputs", paste0("GBD_Kenya_Prevalence_Analysis_", format(Sys.Date(), "%Y%m%d"), ".xlsx"))
saveWorkbook(wb, out_file, overwrite = TRUE)
cat("\nSaved:", normalizePath(out_file), "\n")

# -----------------------------------------------------------------------------
# Plot - Pareto chart: bars = prevalence, line = cumulative %
# -----------------------------------------------------------------------------
plot_df <- prev_2023[order(-val)] %>%
  transmute(cause_name = factor(cause_name, levels = rev(cause_name)),
           val, cum_pct = cumsum(val) / sum(val) * 100)

scale_factor <- max(plot_df$val) / 100

p <- ggplot(plot_df, aes(x = cause_name)) +
  geom_col(aes(y = val), fill = colors_cema[1], width = 0.65) +
  geom_line(aes(y = cum_pct * scale_factor, group = 1), color = colors_cema[2], linewidth = 1) +
  geom_point(aes(y = cum_pct * scale_factor), color = colors_cema[2], size = 2.2) +
  geom_hline(yintercept = 99 * scale_factor, linetype = "dashed", color = "grey50", linewidth = 0.4) +
  annotate("text", x = 1.5, y = 99 * scale_factor, label = "99%", vjust = -0.6, size = 3.5, color = "grey40") +
  scale_y_continuous(
    name = "Prevalence (cases)", labels = comma,
    sec.axis = sec_axis(~ . / scale_factor, name = "Cumulative % of Total Prevalence")
  ) +
  coord_flip() +
  labs(
    title = "Kenya - Causes Ranked by Prevalence, 2023 (IHME GBD)",
    subtitle = paste0(n_causes_99pct, " of ", nrow(plot_df), " top-level causes account for at least 99% of total prevalence"),
    x = NULL,
    caption = "Source: IHME Global Burden of Disease (GBD) subnational Kenya extract. Osteoarthritis sub-sites excluded (double-counting)."
  ) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 18),
        plot.subtitle = element_text(size = 13, color = "grey40"),
        plot.caption = element_text(size = 9, color = "grey50", hjust = 0))

dir.create("Outputs/Plots/GBD_Kenya", showWarnings = FALSE, recursive = TRUE)
out_plot <- "Outputs/Plots/GBD_Kenya/Prevalence_Pareto_2023.png"
ggsave(out_plot, p, width = 12, height = 8, dpi = 300)
cat("Saved:", out_plot, "\n")
