# SHA oncology claims: entry-rate (new-to-SHA patients per month) and visualizations (CEMA palette).
suppressMessages({library(data.table); library(dplyr); library(tidyr); library(ggplot2); library(scales); library(openxlsx)})
colors_cema <- c("#27aae1", "#fe7501", "#084887", "#efca08", "#497048", "#006d77")
th <- theme_minimal(base_size = 13) + theme(plot.title = element_text(face = "bold", colour = "#084887"), legend.position = "top", panel.grid.minor = element_blank())
out <- "Outputs/cancer_viz/"; dir.create(out, showWarnings = FALSE)
sv <- function(p, f, w = 10, h = 5.6) ggsave(paste0(out, f), p, width = w, height = h, dpi = 200, bg = "white")
a <- readRDS("Cache/sha_oncology_aggregates.rds")
src <- Sys.getenv("ONC_CLAIMS_CSV", "https://warehouse.cema.africa/api/v2/dataset/social-health-insuarance-oncology-claim/CKmbjJIQYe0?fmt=csv")
d <- fread(src, select = c("cr_id", "admission_date", "status", "icd_codes"))
d[, `:=`(ad = as.Date(admission_date, "%d/%m/%Y"), icd4 = toupper(substr(icd_codes, 1, 4)))]; d <- d[!status %in% c("REJECTED", "DECLINE") & !is.na(ad)]
d[, five := fcase(grepl("^2C82", icd4), "Prostate", grepl("^2C6", icd4), "Breast", grepl("^2B9[0-2]", icd4), "Colorectal", grepl("^2C12", icd4), "Liver", grepl("^2C77", icd4), "Cervical", default = NA_character_)]
d[, ym := format(ad, "%Y-%m")]
first_all <- d[, .(ym = min(ym)), by = cr_id][, .N, by = ym][order(ym)]
first_5 <- d[!is.na(five), .(ym = min(ym)), by = .(cr_id, five)][, .N, by = .(five, ym)]
steady <- c("2025-07", "2025-08", "2025-09")
entry_all <- first_all[ym %in% steady, mean(N)] * 12
entry_5 <- first_5[ym %in% steady, .(entry_annual = round(mean(N) * 12)), by = five]
F5 <- c("Breast", "Cervical", "Prostate", "Colorectal", "Liver")
g <- tibble(five = F5, g_inc = c(5822, 4294, 3601, 2525, 658))
entry <- g %>% left_join(as_tibble(entry_5), "five") %>% mutate(entry_per100_new = round(100 * entry_annual / g_inc))
entry <- bind_rows(entry, tibble(five = "Five cancers", g_inc = 16900, entry_annual = sum(entry$entry_annual), entry_per100_new = round(100 * sum(entry$entry_annual) / 16900)),
                   tibble(five = "All cancers", g_inc = 35867, entry_annual = round(entry_all), entry_per100_new = round(100 * entry_all / 35867)))
print(as.data.frame(entry)); print(as.data.frame(first_all))
a$entry <- entry; a$first_all <- first_all; saveRDS(a, "Cache/sha_oncology_aggregates.rds")

# ---------------- charts ----------------------------------------------------------------------------------------------------------
t15 <- a$types %>% slice_head(n = 15) %>% mutate(lab = reorder(specific_cancer, patients_annualised))
gs <- a$bysite %>% select(`GLOBOCAN site` = gsite, g_inc)
p1 <- t15 %>% left_join(gs, by = c("gsite" = "GLOBOCAN site")) %>%
  ggplot(aes(lab, patients_annualised)) + geom_col(fill = colors_cema[1], width = 0.7) + geom_point(aes(y = g_inc), colour = colors_cema[2], size = 3.5, shape = 18) +
  geom_text(aes(label = comma(patients_annualised)), hjust = -0.15, size = 3.6) + coord_flip() + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.18))) +
  labs(title = "SHA oncology patients by type vs GLOBOCAN new cases (diamonds)", subtitle = paste0("Top 15 of ", n_distinct(a$types$specific_cancer), " types; rank correlation with GLOBOCAN incidence = ", round(a$rho_inc, 2)), x = NULL, y = "Patients a year") + th
sv(p1, "7_SHA_types_vs_GLOBOCAN.png", 11, 6.2)
f5 <- a$fcmp %>% filter(cancer != "Five cancers") %>% transmute(cancer, `SHA patients (annualised)` = patients_annualised, `SHA entry rate (new patients a year)` = a$entry$entry_annual[match(cancer, a$entry$five)], `GLOBOCAN new cases` = g_inc, `Tracker, adjusted` = tracker_adj, `KHIS new 2025` = khis_new) %>%
  pivot_longer(-cancer) %>% mutate(cancer = factor(cancer, F5), name = factor(name, c("GLOBOCAN new cases", "SHA patients (annualised)", "SHA entry rate (new patients a year)", "Tracker, adjusted", "KHIS new 2025")))
p2 <- ggplot(f5, aes(cancer, value, fill = name)) + geom_col(position = position_dodge(0.85), width = 0.8) + geom_text(aes(label = comma(value)), position = position_dodge(0.85), vjust = -0.4, size = 2.9) +
  scale_fill_manual(values = colors_cema[c(3, 1, 4, 2, 5)], name = NULL) + scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Five cancers: SHA claims patients beside GLOBOCAN, the adjusted tracker and KHIS", x = NULL, y = "Patients or cases a year") + th
sv(p2, "8_SHA_five_cancers_vs_sources.png", 12, 5.8)
ag <- a$age_tab %>% mutate(ageg = factor(ageg, c("<20", "20-39", "40-59", "60-74", "75+")))
p3 <- ggplot(ag, aes(five, share, fill = ageg)) + geom_col(width = 0.7) + coord_flip() + geom_text(aes(label = ifelse(share >= 5, paste0(round(share), "%"), "")), position = position_stack(vjust = 0.5), colour = "white", size = 3.8) +
  scale_fill_manual(values = colors_cema[c(4, 1, 2, 3, 6)], name = "Age") + scale_x_discrete(limits = rev(F5)) + labs(title = "Age profile of SHA oncology patients", x = NULL, y = "% of patients") + th
sv(p3, "9_SHA_age_profile.png", 10, 4.8)
cc <- a$cty %>% filter(!is.na(pop)) %>% slice_max(all_per100k, n = 15) %>% mutate(County = reorder(County, all_per100k))
p4 <- ggplot(cc, aes(County, all_per100k)) + geom_col(fill = colors_cema[3], width = 0.7) + geom_text(aes(label = all_per100k), hjust = -0.15, size = 3.8) + coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "SHA oncology patients per 100,000 population by county of residence (annualised)", subtitle = paste0("Top 15 counties; county ranking correlates with tracker cancer deaths (rho = ", round(a$rho_cty, 2), ")"), x = NULL, y = "Patients per 100,000") + th
sv(p4, "10_SHA_county_rates.png", 10, 6)
tr <- a$trend %>% filter(ym >= "2025-01", ym <= "2025-09") %>% mutate(ym = factor(ym))
p5 <- ggplot(tr, aes(ym, patients, group = 1)) + geom_col(fill = colors_cema[1], width = 0.7) + geom_line(aes(y = cumulative_patients), colour = colors_cema[2], linewidth = 1.3) + geom_point(aes(y = cumulative_patients), colour = colors_cema[2], size = 2.5) +
  scale_y_continuous(labels = comma) + labs(title = "SHA oncology claims: patients each month (bars) and cumulative distinct patients (line)", subtitle = "Claims ramp up from February 2025; October is a partial month", x = NULL, y = "Patients") + th + theme(axis.text.x = element_text(angle = 30, hjust = 1))
sv(p5, "11_SHA_monthly_trend.png", 10, 5)
wb <- loadWorkbook("Cancer_case_estimates.xlsx")
if ("SHA_onc_charts" %in% names(wb)) removeWorksheet(wb, "SHA_onc_charts"); addWorksheet(wb, "SHA_onc_charts")
writeData(wb, "SHA_onc_charts", "SHA oncology claims charts (also saved in Outputs/cancer_viz/)", startRow = 1)
row <- 3; for (f in c("7_SHA_types_vs_GLOBOCAN.png", "8_SHA_five_cancers_vs_sources.png", "9_SHA_age_profile.png", "10_SHA_county_rates.png", "11_SHA_monthly_trend.png")) { insertImage(wb, "SHA_onc_charts", paste0(out, f), startRow = row, startCol = 1, width = 9.5, height = 5.2, units = "in"); row <- row + 29 }
w <- "SHA_onc_five_cancers"; writeData(wb, w, "Entry rate: patients first appearing in SHA oncology claims per month (Jul-Sep average x 12) vs GLOBOCAN new cases", startRow = 40)
writeData(wb, w, entry %>% rename(Cancer = five, `GLOBOCAN new cases` = g_inc, `SHA entry rate a year` = entry_annual, `Entry per 100 GLOBOCAN new` = entry_per100_new), startRow = 41, headerStyle = createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE))
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE); cat("done\n")
