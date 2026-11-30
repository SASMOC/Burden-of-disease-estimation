# Re-draws the three charts of the orthopaedic KEPH summary from its saved long CSV (no model refit)
# and replaces the 'Charts' sheet of the workbook. Same chart code as ortho_keph_summary.R.
suppressMessages({library(tidyverse); library(scales); library(openxlsx)})
d0 <- list.files("Outputs", "^Orthopaedic_KEPH_Summary_[0-9]+$", full.names = TRUE) |> sort() |> tail(1)
f_x <- list.files(d0, "xlsx$", full.names = TRUE)[1]
L <- read_csv(file.path(d0, "Orthopaedic_KEPH_long.csv"), show_col_types = FALSE)
KEPH <- paste("Level", 2:6); groups <- unique(L$group)
PAL <- c("#2a78d6", "#eb6834", "#1baf7a", "#eda100", "#e87ba4", "#008300", "#6250d6")
LAB <- c("Unadjusted", "M1 Facility", "M2 Catchment", "M3 Bed capacity", "M1b Level 4-6", "M5 MOH 718", "M7 Bayesian (95% CrI)")
names(PAL) <- LAB; SHP <- setNames(c(16, 17, 15, 18, 3, 4, 8), LAB)
theme_o <- theme_minimal(base_size = 12) + theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank(),
  panel.grid.major.x = element_blank(), legend.position = "bottom", strip.text = element_text(face = "bold"))
chart_ms <- function(ms, ttl, kind) {
  tot <- L |> filter(keph == "All levels", method == "Unadjusted", measure == ms)
  keep <- tot$group[tot$value > 0]; dropped <- setdiff(groups, keep)
  d <- L |> filter(group %in% keep, measure == ms, keph %in% KEPH, method %in% LAB) |>
    mutate(m = factor(method, levels = LAB), group = factor(group, levels = groups))
  ggplot(d, aes(keph, value, colour = m, shape = m)) +
    geom_errorbar(data = ~ filter(.x, value > 0), aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.5, position = position_dodge(0.8)) +
    geom_point(size = 2.4, position = position_dodge(0.8)) + facet_wrap(~ group, scales = "free_y", ncol = 2) +
    scale_colour_manual(values = PAL, name = NULL) + scale_shape_manual(values = SHP, name = NULL) + scale_x_discrete(limits = KEPH) +
    scale_y_continuous(labels = comma, expand = expansion(mult = c(0.02, 0.08))) +
    guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
    labs(title = ttl, subtitle = "Annual average 2022-2025 by KEPH level of the reporting facility; bars = 95% interval (not drawn where the estimate is 0)",
         caption = if (length(dropped)) paste0("Not shown: ", paste(dropped, collapse = ", "), " (no ", kind, " recorded in the tracker)") else NULL, x = NULL, y = NULL) + theme_o
}
ggsave(file.path(d0, "charts", "cases_by_keph.png"), chart_ms("Morbidity: cases per year", "Orthopaedic procedures: cases per year by KEPH level, Methods 1-7", "cases"), width = 12, height = 8.5, dpi = 150, bg = "white")
ggsave(file.path(d0, "charts", "deaths_by_keph.png"), chart_ms("Mortality: deaths per year", "Orthopaedic procedures: in-facility deaths per year by KEPH level, Methods 1-7", "deaths"), width = 12, height = 8.5, dpi = 150, bg = "white")
wb <- loadWorkbook(f_x); removeWorksheet(wb, "Charts"); addWorksheet(wb, "Charts"); r <- 1
for (nm in c("cases_by_keph", "deaths_by_keph", "share_by_keph")) {
  h <- if (nm == "share_by_keph") 4.2 else 8.5
  insertImage(wb, "Charts", file.path(d0, "charts", paste0(nm, ".png")), startRow = r, startCol = 1, width = 11 * 0.85, height = h * 0.85 * 11 / 12, units = "in")
  r <- r + ceiling(h * 0.85 * 5) + 3
}
worksheetOrder(wb) <- c(1, length(names(wb)), seq_len(length(names(wb)) - 2) + 1)
saveWorkbook(wb, f_x, overwrite = TRUE); cat("charts replaced in", f_x, "\n"); print(names(wb))
