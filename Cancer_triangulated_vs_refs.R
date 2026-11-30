# Triangulated (larger of tracker / SHA / KHIS) against GLOBOCAN 2024 and IHME GBD 2023, by GLOBOCAN site. Ratios only; no conversion factors.
suppressMessages({library(tidyverse); library(openxlsx)}); options(width = 200)
x <- readRDS("Cache/cancer_triangulated_max.rds")
site <- function(u) { c <- tolower(u); case_when(u == "Breast cancer" ~ "Breast", u == "Cervical cancer" ~ "Cervix uteri", u == "Prostate cancer" ~ "Prostate", u == "Colorectal cancer" ~ "Colorectum", u == "Liver cancer" ~ "Liver",
  grepl("^2b70|^2b71", c) ~ "Oesophagus", grepl("^2b72", c) ~ "Stomach", grepl("^2a6|^2a7|^2a2[0-2]|^2a82", c) ~ "Leukaemia", grepl("^2a8[0-6]|^2a8z", c) ~ "NHL", grepl("^2a83", c) ~ "Multiple myeloma",
  grepl("^2c25", c) ~ "Lung", grepl("^2c73", c) ~ "Ovary", grepl("^2c76|^2c78", c) ~ "Corpus uteri", grepl("^2c10", c) ~ "Pancreas", grepl("^2b6b", c) ~ "Nasopharynx", grepl("^2b6a|^2b60|^2b61", c) ~ "Lip, oral cavity",
  grepl("^2c23", c) ~ "Larynx", grepl("^2b6d", c) ~ "Hypopharynx", grepl("^2b6c", c) ~ "Oropharynx", grepl("^2b67", c) ~ "Salivary glands", grepl("^2a00|^2a01|^2a02", c) ~ "Brain CNS", grepl("^2c90", c) ~ "Kidney", grepl("^2c94", c) ~ "Bladder",
  grepl("^2d10|^2c2[0-9]", c) & FALSE ~ "x", grepl("^2d1", c) ~ "Thyroid", grepl("^2c70", c) ~ "Vulva", grepl("^2b30", c) ~ "Hodgkin lymphoma", grepl("^2b57", c) ~ "Kaposi sarcoma", grepl("^2c30", c) ~ "Melanoma",
  grepl("^2c13", c) ~ "Gallbladder", grepl("^2c71", c) ~ "Vagina", grepl("^2c81", c) ~ "Penis", grepl("^2c80", c) ~ "Testis", TRUE ~ "Not a GLOBOCAN site") }
code <- function(unit) { m <- str_match(unit, "\\(([0-9A-Za-z]{4})\\)$")[, 2]; ifelse(is.na(m), unit, m) }
x <- x %>% mutate(site = site(ifelse(unit %in% c("Breast cancer", "Cervical cancer", "Prostate cancer", "Colorectal cancer", "Liver cancer"), unit, unit)))
by_site <- x %>% group_by(site) %>% summarise(tracker = sum(tracker), sha = sum(sha_first_time), khis = sum(khis_new_2025, na.rm = TRUE), triangulated = sum(triangulated), .groups = "drop")
gl <- readxl::read_excel("Cancer_case_estimates.xlsx", "All_cancers_Kenya") %>% filter(!is.na(rank)) %>% transmute(site = cancer, globocan_new = new_cases, globocan_prev = prevalent_5yr)
ih <- tibble(site = c("Breast", "Cervix uteri", "Prostate", "Colorectum", "Liver"), ihme_prev_2023 = c(72436.76, 57204.28, 11809.85, 9569.14, 1712.74))
tab <- by_site %>% filter(site != "Not a GLOBOCAN site") %>% left_join(gl, "site") %>% left_join(ih, "site") %>% arrange(desc(globocan_new)) %>%
  mutate(`Triangulated / GLOBOCAN new (%)` = round(100 * triangulated / globocan_new), `IHME prevalence / GLOBOCAN 5-yr prevalence` = round(ihme_prev_2023 / globocan_prev, 1), `Triangulated as % of IHME prevalence` = round(100 * triangulated / ihme_prev_2023, 1))
other <- by_site %>% filter(site == "Not a GLOBOCAN site")
tot <- tibble(site = "TOTAL, all cancers", tracker = sum(by_site$tracker), sha = sum(by_site$sha), khis = sum(by_site$khis), triangulated = sum(by_site$triangulated), globocan_new = 35867, globocan_prev = 76165, ihme_prev_2023 = 238840.95) %>%
  mutate(`Triangulated / GLOBOCAN new (%)` = round(100 * triangulated / globocan_new), `IHME prevalence / GLOBOCAN 5-yr prevalence` = round(ihme_prev_2023 / globocan_prev, 1), `Triangulated as % of IHME prevalence` = round(100 * triangulated / ihme_prev_2023, 1))
res <- bind_rows(tab, tot) %>% rename(`GLOBOCAN site` = site, `Tracker adjusted` = tracker, `SHA first-time` = sha, `KHIS aggregate new 2025` = khis, `Triangulated (larger)` = triangulated, `GLOBOCAN new cases` = globocan_new, `GLOBOCAN 5-yr prevalence` = globocan_prev, `IHME 2023 prevalence` = ihme_prev_2023)
res$`KHIS aggregate new 2025`[res$`KHIS aggregate new 2025` == 0] <- NA
print(as.data.frame(res)); cat("triangulated types not matching a GLOBOCAN site:", other$triangulated, "\n")
five <- res %>% filter(`GLOBOCAN site` %in% c("Breast", "Cervix uteri", "Prostate", "Colorectum", "Liver")); cat("Five cancers: triangulated", sum(five$`Triangulated (larger)`), "GLOBOCAN", sum(five$`GLOBOCAN new cases`), "IHME", round(sum(five$`IHME 2023 prevalence`)), "\n")
notes <- tibble(Note = c("Triangulated = larger of adjusted tracker, SHA first-time patients and KHIS aggregate new cases 2025 (sheet Triangulated_max), summed to the GLOBOCAN site.",
 "GLOBOCAN 2024 Kenya: new cases, 5-year prevalence. IHME GBD 2023 Kenya: prevalence only, for five cancers and all cancers; IHME has no incidence, so it is compared with prevalence and as a plain ratio. No conversion between prevalence and new cases is applied.",
 "IHME prevalence is 3-4 times GLOBOCAN 5-year prevalence, so the two prevalence measures use different durations or models; IHME is a ceiling for relative burden, not a count of new cases.",
 "Types without a GLOBOCAN site (e.g. GTD, anal, bone, ill-defined) are in the 'Not a GLOBOCAN site' total below the table."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE); s <- "Triangulated_vs_GLOBOCAN_IHME"
if (s %in% names(wb)) removeWorksheet(wb, s); addWorksheet(wb, s); writeData(wb, s, "Triangulated cases vs GLOBOCAN and IHME, by site", startRow = 1); writeData(wb, s, res, startRow = 2, headerStyle = hs)
writeData(wb, s, paste0("Triangulated cases in types without a GLOBOCAN site: ", other$triangulated), startRow = nrow(res) + 4); writeData(wb, s, notes, startRow = nrow(res) + 6, headerStyle = hs)
setColWidths(wb, s, 1:12, c(24, rep(16, 11))); freezePane(wb, s, firstActiveRow = 3, firstActiveCol = 2)
ord <- names(wb); neworder <- append(setdiff(ord, s), s, after = match("Triangulated_max", ord)); worksheetOrder(wb) <- match(neworder, ord); saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE)
