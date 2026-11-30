# Visualizations for the triangulated cancer cases (CEMA palette). Observed values only.
suppressMessages({library(tidyverse); library(data.table); library(scales); library(ggplot2)})
cc <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
th <- theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold", colour = "#084887"), legend.position = "top", panel.grid.minor = element_blank())
out <- "Outputs/cancer_viz/"; sv <- function(p, f, w = 11, h = 6) ggsave(paste0(out, f), p, width = w, height = h, dpi = 200, bg = "white")
x <- readRDS("Cache/cancer_triangulated_max.rds"); ob <- readRDS("Cache/cancer_total_observed.rds")
site <- function(u) { c <- tolower(u); case_when(u == "Breast cancer" ~ "Breast", u == "Cervical cancer" ~ "Cervix uteri", u == "Prostate cancer" ~ "Prostate", u == "Colorectal cancer" ~ "Colorectum", u == "Liver cancer" ~ "Liver", TRUE ~ NA_character_) }
five <- tibble(unit = c("Breast cancer", "Cervical cancer", "Prostate cancer", "Colorectal cancer", "Liver cancer"), globocan = c(5822, 4294, 3601, 2525, 658))
# 12: five cancers, every source
f5 <- x %>% inner_join(five, "unit") %>% transmute(cancer = sub(" cancer", "", unit), `GLOBOCAN new cases` = globocan, `KHIS tracker (adjusted)` = tracker, `KHIS aggregate (new 2025)` = khis_new_2025, `SHA first-time patients` = sha_first_time, `Triangulated (larger)` = triangulated) %>%
  pivot_longer(-cancer) %>% mutate(name = factor(name, c("GLOBOCAN new cases", "KHIS tracker (adjusted)", "KHIS aggregate (new 2025)", "SHA first-time patients", "Triangulated (larger)")), cancer = factor(cancer, c("Breast", "Cervical", "Prostate", "Colorectal", "Liver")))
p12 <- ggplot(f5, aes(cancer, value, fill = name)) + geom_col(position = position_dodge(0.85), width = 0.8) + geom_text(aes(label = comma(value)), position = position_dodge(0.85), vjust = -0.4, size = 2.9) +
  scale_fill_manual(values = cc[c(3, 1, 4, 2, 5)], name = NULL) + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) + labs(title = "Five cancers: each source beside GLOBOCAN and the triangulated figure", x = NULL, y = "Cases a year") + th
sv(p12, "12_five_cancers_sources_triangulated.png", 12, 6)
# 13: top 20 types, triangulated value coloured by source used
t20 <- x %>% slice_max(triangulated, n = 20, with_ties = FALSE) %>% mutate(lab = reorder(`Cancer type`, triangulated))
p13 <- ggplot(t20, aes(lab, triangulated, fill = source_used)) + geom_col(width = 0.75) + geom_text(aes(label = comma(triangulated)), hjust = -0.15, size = 3.5) + coord_flip() +
  scale_fill_manual(values = c("SHA claims" = cc[2], "Tracker" = cc[1], "KHIS aggregate" = cc[4]), name = "Larger source") + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.14))) +
  labs(title = "Triangulated cases a year, top 20 cancer types (larger of tracker, SHA, KHIS aggregate)", x = NULL, y = "Cases a year") + th
sv(p13, "13_top20_types_triangulated.png", 11.5, 7)
# 14: SHA first-time patients by month (not steady state)
src <- Sys.getenv("ONC_CLAIMS_CSV"); stopifnot(nzchar(src))
d <- fread(src, select = c("cr_id", "admission_date", "status")); d[, ad := as.Date(admission_date, "%d/%m/%Y")]; d <- d[!status %in% c("REJECTED", "DECLINE") & !is.na(ad)]; d[, ym := format(ad, "%Y-%m")]
ft <- d[, .(ym = min(ym)), by = cr_id][, .N, by = ym][ym >= "2025-01" & ym <= "2025-09"][order(ym)]
p14 <- ggplot(ft, aes(ym, N)) + geom_col(fill = cc[1], width = 0.7) + geom_text(aes(label = comma(N)), vjust = -0.4, size = 3.8) + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
  labs(title = "SHA oncology claims: first-time patients each month", subtitle = "Still falling in September 2025, so first-time patients x 12 is not a steady-state annual count of new cases", x = NULL, y = "Patients first seen in claims") + th
sv(p14, "14_SHA_first_time_by_month.png", 10, 5.2)
# 15: tracker by year (raw and methods) + KHIS aggregate all-cancer new patients
tk <- ob$tk %>% transmute(Year, `Raw (unadjusted)` = `Raw tracker cases (unadjusted, all counties)`, `M1 Facility` = M1_Facility, `M1b Level 4-6` = M1b_Level4_6, `M2 Catchment` = M2_Catchment, `M3 Bed capacity` = M3_BedCapacity) %>% pivot_longer(-Year) %>% mutate(name = factor(name, unique(name)))
p15 <- ggplot(tk, aes(factor(Year), value, fill = name)) + geom_col(position = position_dodge(0.85), width = 0.8) + geom_text(aes(label = comma(value)), position = position_dodge(0.85), vjust = -0.4, size = 2.8) +
  geom_hline(yintercept = 35867, linetype = "dashed", colour = cc[3]) + annotate("text", x = 1.5, y = 35867 + 1800, label = "GLOBOCAN 35,867", hjust = 0.5, colour = cc[3], size = 3.6) +
  scale_fill_manual(values = cc[c(4, 1, 2, 3, 5)], name = NULL) + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(title = "KHIS tracker, all cancer codes: raw and method-adjusted cases by year", subtitle = "Raw reports fell 39% from 2023 to 2024, so the year chosen changes the adjusted total", x = NULL, y = "Cases") + th
sv(p15, "15_tracker_all_cancers_by_year.png", 11, 6)
ag <- ob$ag %>% filter(Year >= 2021) %>% pivot_longer(-Year) %>% mutate(name = sub("KHIS aggregate: ", "", name))
p16 <- ggplot(ag %>% filter(value > 0), aes(factor(Year), value, fill = name)) + geom_col(position = position_dodge(0.8), width = 0.75) + geom_text(aes(label = comma(value)), position = position_dodge(0.8), vjust = -0.4, size = 3.2) +
  scale_fill_manual(values = cc[c(3, 2)], name = NULL) + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(title = "KHIS aggregate: new cancer patients reported", subtitle = "All-cancer indicator is complete to 2023; the five-cancer elements start in 2024", x = NULL, y = "New cases reported") + th
sv(p16, "16_KHIS_aggregate_by_year.png", 10, 5.2)
# 17: IHME vs GLOBOCAN prevalence
ih <- tibble(cancer = c("Breast", "Cervical", "Prostate", "Colorectal", "Liver"), IHME = c(72436.76, 57204.28, 11809.85, 9569.14, 1712.74), GLOBOCAN = c(13271, 11794, 6198, 5232, 951)) %>% pivot_longer(-cancer) %>% mutate(cancer = factor(cancer, c("Breast", "Cervical", "Prostate", "Colorectal", "Liver")))
p17 <- ggplot(ih, aes(cancer, value, fill = name)) + geom_col(position = position_dodge(0.8), width = 0.75) + geom_text(aes(label = comma(round(value))), position = position_dodge(0.8), vjust = -0.4, size = 3.4) +
  scale_fill_manual(values = cc[c(3, 2)], name = NULL) + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Prevalence: IHME GBD 2023 beside GLOBOCAN 5-year prevalence", subtitle = "IHME is 1.8 to 5.5 times GLOBOCAN: different duration or model, so IHME is a ceiling, not a count of new cases", x = NULL, y = "Prevalent cases") + th
sv(p17, "17_IHME_vs_GLOBOCAN_prevalence.png", 10, 5.4)
cat("saved 12-17\n")
