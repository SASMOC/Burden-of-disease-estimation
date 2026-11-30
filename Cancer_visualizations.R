# Visualizations for the cancer triangulation (CEMA palette). PNGs in Outputs/cancer_viz/ and a Charts sheet in the workbook.
suppressMessages({library(dplyr); library(tidyr); library(ggplot2); library(openxlsx); library(scales)})
colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
th <- theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold", colour = "#084887"), legend.position = "top", panel.grid.minor = element_blank())
out <- "Outputs/cancer_viz/"; dir.create(out, showWarnings = FALSE)
sv <- function(p, f, w = 10, h = 5.6) ggsave(paste0(out, f), p, width = w, height = h, dpi = 200, bg = "white")
r <- readRDS("Cache/cancer_triangulation_stepwise.rds"); k <- readRDS("Cache/cancer_knbs_comparison.rds")
meth_lab <- c(Unadjusted = "Unadjusted", M1_Facility = "M1 Facility", M1b_Level4_6 = "M1b Level 4-6", M2_Catchment = "M2 Catchment",
              M3_BedCapacity = "M3 Bed capacity", `Adjusted median (M1,M1b,M2,M3)` = "Adjusted median")

# 1. Mortality: tracker deaths by method vs KNBS facility deaths
d1 <- r$step3 %>% filter(Method %in% names(meth_lab) | grepl("KNBS facility", Method)) %>%
  transmute(Method = ifelse(grepl("KNBS", Method), "KNBS facility deaths", meth_lab[Method]), v = `Deaths, all cancers (2023-24 avg)`)
p1 <- d1 %>% mutate(Method = reorder(Method, v), ref = Method == "KNBS facility deaths") %>%
  ggplot(aes(Method, v, fill = ref)) + geom_col(width = 0.7) + geom_text(aes(label = comma(v)), hjust = -0.1, size = 4) + coord_flip() +
  scale_fill_manual(values = c(`FALSE` = colors_cema[1], `TRUE` = colors_cema[3]), guide = "none") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Step 1: tracker deaths by method vs KNBS facility cancer deaths",
       subtitle = "All cancers, 2023-2024 average; M5 (MOH 718) omitted as an outlier", x = NULL, y = "Deaths a year") + th
sv(p1, "1_mortality_methods_vs_KNBS.png")

# 2. Morbidity: ratio to KHIS aggregate
d2a <- r$m2a %>% filter(Method %in% names(meth_lab)) %>% transmute(Method = meth_lab[as.character(Method)], `All cancers 2023` = `Ratio 2023`, `All cancers 2024` = `Ratio 2024`)
d2b <- r$m2b %>% filter(Method %in% names(meth_lab)) %>% transmute(Method = meth_lab[as.character(Method)], `Five cancers 2025` = `Ratio 2025`)
d2 <- left_join(d2a, d2b, "Method") %>% pivot_longer(-Method) %>% mutate(Method = factor(Method, unname(meth_lab)))
p2 <- ggplot(d2, aes(Method, value, fill = name)) + geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "#084887", linewidth = 0.9) +
  geom_text(aes(label = sprintf("%.1f", value)), position = position_dodge(0.8), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = colors_cema[c(3, 1, 2)], name = NULL) +
  labs(title = "Step 2: tracker cases by method as a multiple of the KHIS aggregate",
       subtitle = "Dashed line = KHIS aggregate (1.0); M5 omitted", x = NULL, y = "Ratio to KHIS aggregate new cases") +
  th + theme(axis.text.x = element_text(angle = 25, hjust = 1))
sv(p2, "2_morbidity_methods_vs_KHIS.png")

# 3. All estimates: deaths scaled for community deaths, and cases, vs GLOBOCAN
s3 <- r$step3
dd <- s3 %>% filter(Method %in% names(meth_lab)) %>%
  transmute(Method = meth_lab[Method], `Deaths, all cancers (scaled / 0.46)` = `Deaths, all cancers, scaled for community deaths (÷ KNBS facility share 46.0%)`,
            `Cases, all cancers` = `Cases, all cancers (2023-25 avg)`) %>% pivot_longer(-Method)
gl <- tibble(name = c("Deaths, all cancers (scaled / 0.46)", "Cases, all cancers"), g = c(22888, 35867))
p3 <- ggplot(dd, aes(factor(Method, unname(meth_lab)), value, fill = name)) + geom_col(width = 0.7) +
  geom_hline(data = gl, aes(yintercept = g), colour = "#084887", linetype = "dashed", linewidth = 0.9) + facet_wrap(~name, scales = "free_y") +
  geom_text(aes(label = comma(value)), vjust = -0.4, size = 3.4) + scale_fill_manual(values = colors_cema[c(1, 2)], guide = "none") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Step 3: method outputs vs GLOBOCAN (dashed line)", subtitle = "Deaths scaled for community deaths using the KNBS facility share (46.0%)", x = NULL, y = NULL) +
  th + theme(axis.text.x = element_text(angle = 35, hjust = 1))
sv(p3, "3_all_methods_vs_GLOBOCAN.png", 11, 5.6)

# 4. Prevalence: tracker-based vs GLOBOCAN vs IHME
pv <- tribble(~Cancer, ~Source, ~v,
  "Breast", "Tracker-based", 5095, "Breast", "GLOBOCAN 5-year", 13271, "Breast", "IHME GBD", 72437,
  "Cervical", "Tracker-based", 9300, "Cervical", "GLOBOCAN 5-year", 11794, "Cervical", "IHME GBD", 57204,
  "Prostate", "Tracker-based", 3494, "Prostate", "GLOBOCAN 5-year", 6198, "Prostate", "IHME GBD", 11810,
  "Colorectal", "Tracker-based", 3755, "Colorectal", "GLOBOCAN 5-year", 5232, "Colorectal", "IHME GBD", 9569,
  "Liver", "Tracker-based", 818, "Liver", "GLOBOCAN 5-year", 951, "Liver", "IHME GBD", 1713)
p4 <- pv %>% mutate(Cancer = factor(Cancer, c("Breast", "Cervical", "Prostate", "Colorectal", "Liver"))) %>%
  ggplot(aes(Cancer, v, fill = Source)) + geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_text(aes(label = comma(v)), position = position_dodge(0.8), vjust = -0.4, size = 3.3) +
  scale_fill_manual(values = colors_cema[c(2, 3, 5)], name = NULL) + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Living with cancer: tracker-based, GLOBOCAN 5-year and IHME GBD prevalence", x = NULL, y = "People") + th
sv(p4, "4_prevalence_three_sources.png")

# 5. Reporting rate: county completeness vs tracker cancer deaths per 100,000
lab <- k$ct %>% filter(completeness > 55 | per100k_yr > 10)
p5 <- k$ct %>% ggplot(aes(completeness, per100k_yr)) + geom_point(colour = colors_cema[3], size = 3, alpha = 0.85) +
  geom_smooth(method = "lm", se = FALSE, colour = colors_cema[2], linewidth = 1, formula = y ~ x) +
  geom_text(data = lab, aes(label = county), size = 3.4, colour = "#0b2239", vjust = -0.8, check_overlap = TRUE) +
  labs(title = "Reporting rate matters: county death-registration completeness vs recorded cancer deaths",
       subtitle = paste0("Spearman rho = ", round(k$rho, 2), "; completeness from KNBS 2024, deaths from the KHIS tracker (2023-25)"),
       x = "Death registration completeness, 2024 (%)", y = "Tracker cancer deaths per 100,000 a year") + th
sv(p5, "5_completeness_vs_recorded_deaths.png")

# 6. Source coverage of GLOBOCAN
cv <- tribble(~Measure, ~Source, ~pct,
  "New cases (five cancers)", "DHIS2/KHIS new", 35, "New cases (five cancers)", "Tracker, unadjusted", 21, "New cases (five cancers)", "Tracker, adjusted", 59,
  "Deaths (all cancers)", "KNBS registered", 79, "Deaths (all cancers)", "Tracker, adjusted, facility", 41, "Deaths (all cancers)", "Tracker, adjusted, scaled", 94,
  "Deaths (all cancers)", "KNBS scaled by completeness", 176, "Living with cancer (five cancers)", "Tracker-based", 60, "Living with cancer (five cancers)", "IHME GBD", 408)
p6 <- cv %>% ggplot(aes(reorder(Source, pct), pct, fill = Measure)) + geom_col(width = 0.7) + geom_hline(yintercept = 100, linetype = "dashed", colour = "#084887") +
  coord_flip() + geom_text(aes(label = paste0(pct, "%")), hjust = -0.1, size = 4) + facet_grid(Measure ~ ., scales = "free_y", space = "free_y") +
  scale_fill_manual(values = colors_cema[c(1, 2, 5)], guide = "none") + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Each source as a share of GLOBOCAN (dashed = 100%)", x = NULL, y = "% of GLOBOCAN") + th
sv(p6, "6_share_of_GLOBOCAN_by_source.png", 10, 6.5)

# workbook Charts sheet
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); if ("Charts" %in% names(wb)) removeWorksheet(wb, "Charts"); addWorksheet(wb, "Charts")
files <- c("1_mortality_methods_vs_KNBS.png", "2_morbidity_methods_vs_KHIS.png", "3_all_methods_vs_GLOBOCAN.png",
           "4_prevalence_three_sources.png", "5_completeness_vs_recorded_deaths.png", "6_share_of_GLOBOCAN_by_source.png")
writeData(wb, "Charts", "Charts (also saved as PNG in Outputs/cancer_viz/; treatment and method charts are in Outputs/)", startRow = 1)
row <- 3
for (f in files) { insertImage(wb, "Charts", paste0(out, f), startRow = row, startCol = 1, width = 9.5, height = 5.4, units = "in"); row <- row + 30 }
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
cat("done\n")
