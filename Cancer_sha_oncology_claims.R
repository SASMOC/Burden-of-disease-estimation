# SHA oncology claims (CEMA data warehouse): counter-check of cancer types and full distribution analysis.
# Source: https://warehouse.cema.africa/api/v2/dataset/social-health-insuarance-oncology-claim/CKmbjJIQYe0?fmt=csv
# The file holds patient identifiers: only aggregates are written to the project (no ids, names or dates of birth).
suppressMessages({library(data.table); library(dplyr); library(tidyr); library(openxlsx); library(stringr)})
src <- Sys.getenv("ONC_CLAIMS_CSV", "https://warehouse.cema.africa/api/v2/dataset/social-health-insuarance-oncology-claim/CKmbjJIQYe0?fmt=csv")
d <- fread(src)
d[, `:=`(ad = as.Date(admission_date, "%d/%m/%Y"), dob = as.Date(date_of_birth, "%d/%m/%Y"), price = as.numeric(approved_price), claimed = as.numeric(claimed_total))]
d[, age := floor(as.numeric(ad - dob) / 365.25)]; d[age < 0 | age > 110, age := NA]
d[, ageg := cut(age, c(-Inf, 19, 39, 59, 74, Inf), labels = c("<20", "20-39", "40-59", "60-74", "75+"))]
d[, ym := format(ad, "%Y-%m")]; d[, icd4 := toupper(substr(icd_codes, 1, 4))]
d[, valid := !status %in% c("REJECTED", "DECLINE")]
d[, ckey := gsub("[^a-z]", "", tolower(patientcounty))]; d[ckey == "nairobicity", ckey := "nairobi"]
# five cancers by ICD-11 (as in the tracker) and by the file's own label
d[, five := fcase(grepl("^2C82", icd4), "Prostate", grepl("^2C6", icd4), "Breast", grepl("^2B9[0-2]", icd4), "Colorectal", grepl("^2C12", icd4), "Liver", grepl("^2C77", icd4), "Cervical", default = NA_character_)]
d[, five_label := fcase(specific_cancer == "Prostate cancer", "Prostate", specific_cancer == "Breast cancer", "Breast", specific_cancer == "Intestinal cancer", "Colorectal*", specific_cancer == "Liver cancer", "Liver", specific_cancer == "Cervical cancer", "Cervical", default = NA_character_)]
V <- d[valid == TRUE]
months_obs <- 10; ann <- 12 / months_obs         # Jan-Oct 2025 (ramp-up from Feb); same x1.2 annualisation as the earlier SHA extracts
cat("lines", nrow(d), "| valid", nrow(V), "| patients", uniqueN(V$cr_id), "| claims", uniqueN(V$claim_id), "\n")

# ---------------- A. cancer types, counter-check against GLOBOCAN ----------------------------------------------------------
site <- function(x) fcase(grepl("^Breast", x), "Breast", grepl("^Cervical", x), "Cervix uteri", grepl("^Prostate", x), "Prostate", grepl("Esophag", x), "Oesophagus", grepl("^Intestinal", x), "Colorectum",
  grepl("Gastric|^Stomach", x), "Stomach", grepl("leuk", x, ignore.case = TRUE), "Leukaemia", grepl("^Lung", x), "Lung", grepl("^Oral|^Lip|^Tongue", x), "Lip, oral cavity",
  grepl("Hodgkin", x) & !grepl("Non-Hodgkin", x), "Hodgkin lymphoma", grepl("lymphoma|lymphocytic", x, ignore.case = TRUE), "NHL", grepl("Plasma cell|myeloma", x), "Multiple myeloma", grepl("^Ovarian", x), "Ovary",
  grepl("Pancrea", x), "Pancreas", grepl("Endometrial|^Uterine", x), "Corpus uteri", grepl("Nasopharyng", x), "Nasopharynx", grepl("^Liver|Hepato", x), "Liver",
  grepl("Glioblastoma|Glioma|Medullo|Mening|^Brain|Astro|Ependym", x), "Brain CNS", grepl("Renal|Kidney", x), "Kidney", grepl("^Bladder", x), "Bladder", grepl("Laryng", x), "Larynx",
  grepl("^Thyroid", x), "Thyroid", grepl("^Vulvar", x), "Vulva", grepl("Kaposi", x), "Kaposi sarcoma", grepl("^Melanoma", x), "Melanoma", grepl("Salivary", x), "Salivary glands",
  grepl("Gallbladder", x), "Gallbladder", grepl("Hypopharyng", x), "Hypopharynx", grepl("Oropharyng", x), "Oropharynx", grepl("Vagin", x), "Vagina", grepl("Penile", x), "Penis", grepl("Testic", x), "Testis", default = "Other / not in GLOBOCAN list")
V[, gsite := site(specific_cancer)]
types <- V[, .(lines = .N, claims = uniqueN(claim_id), patients = uniqueN(cr_id), pct_female = round(100 * mean(gender == "female"), 1), median_age = median(age, na.rm = TRUE),
               approved_KES = sum(price, na.rm = TRUE), top_icd4 = names(sort(table(icd4), TRUE))[1], top_icd4_share = round(100 * max(table(icd4)) / .N, 1), n_icd4 = uniqueN(icd4),
               gsite = first(gsite)), by = specific_cancer][order(-patients)]
types[, `:=`(patients_annualised = round(patients * ann), share_of_patients = round(100 * patients / uniqueN(V$cr_id), 1), mean_cost_per_patient_KES = round(approved_KES / patients))]
glob <- tribble(~gsite, ~g_inc, ~g_prev, ~g_rank, "Breast", 5822, 13271, 1, "Cervix uteri", 4294, 11794, 2, "Prostate", 3601, 6198, 3, "Oesophagus", 2532, 3664, 4, "Colorectum", 2525, 5232, 5, "Stomach", 1296, 1990, 6,
  "Leukaemia", 1287, 3336, 7, "Lung", 1017, 1484, 8, "Lip, oral cavity", 882, 1885, 9, "NHL", 879, 2079, 10, "Multiple myeloma", 859, 1807, 11, "Ovary", 857, 1858, 12, "Pancreas", 842, 915, 13, "Corpus uteri", 821, 2075, 14,
  "Nasopharynx", 684, 1704, 15, "Liver", 658, 951, 16, "Brain CNS", 651, 1717, 17, "Kidney", 501, 1546, 18, "Bladder", 399, 868, 19, "Larynx", 382, 827, 20, "Thyroid", 340, 893, 21, "Vulva", 286, 647, 22,
  "Hodgkin lymphoma", 286, 703, 22, "Kaposi sarcoma", 272, 579, 24, "Melanoma", 213, 562, 25, "Salivary glands", 205, 506, 26, "Gallbladder", 170, NA, 27, "Hypopharynx", 161, NA, 28, "Oropharynx", 129, NA, 29,
  "Vagina", 64, NA, 30, "Penis", 46, NA, 31, "Testis", 42, NA, 32)
bysite <- V[gsite != "Other / not in GLOBOCAN list", .(patients = uniqueN(cr_id)), by = gsite]
bysite <- merge(bysite, glob, by = "gsite", all = TRUE); bysite[is.na(patients), patients := 0L]
bysite[, `:=`(patients_annualised = round(patients * ann), sha_rank = frank(-patients, ties.method = "min"))]
bysite[, `:=`(patients_per_100_new_cases = round(100 * patients_annualised / g_inc, 0), patients_per_100_prevalent = round(100 * patients_annualised / g_prev, 0))]
bysite <- bysite[order(g_rank)]
rho_inc <- cor(bysite$patients, bysite$g_inc, method = "spearman"); rho_prev <- cor(bysite$patients[!is.na(bysite$g_prev)], bysite$g_prev[!is.na(bysite$g_prev)], method = "spearman")
other_n <- V[gsite == "Other / not in GLOBOCAN list", uniqueN(cr_id)]
cat("Spearman SHA patients vs GLOBOCAN incidence:", round(rho_inc, 2), "| vs 5-yr prevalence:", round(rho_prev, 2), "| patients in other types:", other_n, "\n")

# ---------------- B. five cancers by ICD-11 -----------------------------------------------------------------------------------
F5 <- c("Breast", "Cervical", "Prostate", "Colorectal", "Liver")
glob5 <- tibble(cancer = F5, g_inc = c(5822, 4294, 3601, 2525, 658), g_prev = c(13271, 11794, 6198, 5232, 951), tracker_adj = c(2235, 3386, 2030, 1812, 566), khis_new = c(2234, 1700, 1238, 522, 187), ihme_prev = c(72437, 57204, 11810, 9569, 1713))
five <- V[!is.na(five), .(lines = .N, claims = uniqueN(claim_id), patients = uniqueN(cr_id), female = uniqueN(cr_id[gender == "female"]), male = uniqueN(cr_id[gender == "male"]),
        median_age = median(age, na.rm = TRUE), approved_KES = sum(price, na.rm = TRUE)), by = five][match(F5, five)]
five[, `:=`(patients_annualised = round(patients * ann), mean_cost_per_patient_KES = round(approved_KES / patients))]
fcmp <- five %>% rename(cancer = five) %>% left_join(glob5, "cancer") %>% mutate(per100_new = round(100 * patients_annualised / g_inc), per100_prev = round(100 * patients_annualised / g_prev),
        per100_tracker = round(100 * patients_annualised / tracker_adj), per100_khis_new = round(100 * patients_annualised / khis_new))
fcmp <- bind_rows(fcmp, fcmp %>% summarise(cancer = "Five cancers", across(c(lines, claims, patients, female, male, approved_KES, patients_annualised, g_inc, g_prev, tracker_adj, khis_new, ihme_prev), sum)) %>%
        mutate(per100_new = round(100 * patients_annualised / g_inc), per100_prev = round(100 * patients_annualised / g_prev), per100_tracker = round(100 * patients_annualised / tracker_adj), per100_khis_new = round(100 * patients_annualised / khis_new),
               mean_cost_per_patient_KES = round(approved_KES / patients)))
all_pat <- uniqueN(V$cr_id)
print(as.data.frame(fcmp %>% select(cancer, patients, patients_annualised, g_inc, g_prev, tracker_adj, per100_new, per100_prev, per100_tracker)))
cat("All-cancer patients:", all_pat, "annualised", round(all_pat * ann), "\n")
# sex and age within the five cancers
sexage <- V[!is.na(five), .(patients = uniqueN(cr_id)), by = .(five, gender, ageg)]
age_tab <- sexage[!is.na(ageg), .(patients = sum(patients)), by = .(five, ageg)][, share := round(100 * patients / sum(patients), 1), by = five] %>% as_tibble() %>% mutate(five = factor(five, F5)) %>% arrange(five, ageg)
sex_tab <- V[!is.na(five), .(patients = uniqueN(cr_id)), by = .(five, gender)][, share := round(100 * patients / sum(patients), 1), by = five] %>% as_tibble() %>% mutate(five = factor(five, F5)) %>% arrange(five, gender)
age_prev <- V[, .(patients = uniqueN(cr_id)), by = ageg][!is.na(ageg)][, share := round(100 * patients / sum(patients), 1)][order(ageg)]

# ---------------- C. county ---------------------------------------------------------------------------------------------------
pop <- read.csv("Population per county,sex,age group.csv") %>% filter(year == 2025) %>% group_by(county) %>% summarise(pop = sum(population), .groups = "drop") %>%
  mutate(ckey = gsub("[^a-z]", "", tolower(gsub("-\n", "-", county))), ckey = ifelse(ckey == "nairobicity", "nairobi", ckey), County = sub(" City$", "", gsub("-\n", "-", county)))
cty <- V[!is.na(five), .(patients = uniqueN(cr_id)), by = .(ckey, five)] %>% as_tibble() %>% pivot_wider(names_from = five, values_from = patients, values_fill = 0) %>%
  left_join(V[, .(All_cancers = uniqueN(cr_id)), by = ckey], "ckey") %>% left_join(pop %>% select(ckey, County, pop), "ckey") %>%
  mutate(across(c(any_of(F5), All_cancers), ~ round(.x * ann), .names = "{.col}_annualised"), all_per100k = round(1e5 * All_cancers_annualised / pop, 1)) %>%
  select(County, pop, all_of(F5), All_cancers, ends_with("_annualised"), all_per100k) %>% arrange(desc(All_cancers))
tk <- readRDS("Cache/cancer_knbs_comparison.rds")$ct %>% mutate(ckey = gsub("[^a-z]", "", tolower(county)), ckey = ifelse(ckey == "nairobicity", "nairobi", ckey))
cty_tk <- cty %>% mutate(ckey = gsub("[^a-z]", "", tolower(County))) %>% left_join(tk %>% select(ckey, tracker_cancer_deaths_3yr, completeness), "ckey")
rho_cty <- cor(cty_tk$All_cancers, cty_tk$tracker_cancer_deaths_3yr, method = "spearman", use = "complete.obs")
provider <- V[, .(patients = uniqueN(cr_id), lines = .N), by = providercounty][order(-patients)][, share := round(100 * patients / sum(patients), 1)]
cross <- V[, .(n = uniqueN(cr_id)), by = .(patient = ckey, provider = gsub("[^a-z]", "", tolower(providercounty)))]
travel <- round(100 * cross[patient != provider, sum(n)] / cross[, sum(n)], 1)
cat("county Spearman SHA patients vs tracker deaths:", round(rho_cty, 2), "| share of patient-county/provider-county pairs that differ:", travel, "%\n")

# ---------------- D. facility, cost, status, trend, procedures ----------------------------------------------------------------
lvl <- V[, .(patients = uniqueN(cr_id), lines = .N, approved_KES = sum(price, na.rm = TRUE)), by = .(level, ownership)][order(level, -patients)]
lvl5 <- V[!is.na(five), .(patients = uniqueN(cr_id)), by = .(five, level)] %>% as_tibble() %>% group_by(five) %>% mutate(share = round(100 * patients / sum(patients), 1)) %>% ungroup() %>% mutate(five = factor(five, F5)) %>% arrange(five, level)
stat <- d[, .(lines = .N, patients = uniqueN(cr_id)), by = status][order(-lines)][, share_of_lines := round(100 * lines / sum(lines), 1)]
trend <- d[!is.na(ym), .(lines = .N, patients = uniqueN(cr_id), approved_KES = sum(price, na.rm = TRUE)), by = ym][order(ym)]
trend[, cumulative_patients := sapply(ym, function(m) uniqueN(d[ym <= m & valid == TRUE, cr_id]))]
proc <- V[, .(lines = .N, patients = uniqueN(cr_id), median_price_KES = median(price, na.rm = TRUE), total_KES = sum(price, na.rm = TRUE)), by = code][order(-lines)][1:15]
cost5 <- V[!is.na(five), .(patients = uniqueN(cr_id), total_KES = sum(price, na.rm = TRUE), median_claim_KES = median(price, na.rm = TRUE)), by = five][match(F5, five)][, mean_per_patient := round(total_KES / patients)]
print(trend); print(as.data.frame(cost5))

# ---------------- E. quality counter-checks ------------------------------------------------------------------------------------
conc <- types[, .(specific_cancer, patients, top_icd4, top_icd4_share, n_icd4, gsite)][1:20]
sexflag <- tibble(check = c("Prostate cancer, female patients", "Cervical cancer, male patients", "Breast cancer, male patients", "Endometrial/uterine/ovarian, male patients", "Penile/testicular, female patients"),
  patients = c(V[specific_cancer == "Prostate cancer" & gender == "female", uniqueN(cr_id)], V[specific_cancer == "Cervical cancer" & gender == "male", uniqueN(cr_id)], V[specific_cancer == "Breast cancer" & gender == "male", uniqueN(cr_id)],
               V[grepl("Endometrial|^Uterine|^Ovarian", specific_cancer) & gender == "male", uniqueN(cr_id)], V[grepl("Penile|Testic", specific_cancer) & gender == "female", uniqueN(cr_id)]))
agechk <- tibble(check = c("Missing or invalid age", "Age under 15 with a prostate, breast, cervical or colorectal label", "Admission outside Jan-Oct 2025", "Claims with missing approved price", "Multi-line claims (claim_id repeated)", "Rejected or declined lines (excluded)"),
  n = c(V[is.na(age), .N], V[age < 15 & !is.na(five), .N], d[ad < as.Date("2025-01-01") | ad > as.Date("2025-10-31"), .N], V[is.na(price), .N], d[duplicated(claim_id) | duplicated(claim_id, fromLast = TRUE), .N], d[valid == FALSE, .N]))
lab_icd <- V[!is.na(five) & !is.na(five_label), .N]; lab_icd_agree <- V[!is.na(five) & !is.na(five_label) & sub("\\*", "", five_label) == five, .N]
chk <- tibble(Check = c("Label vs ICD-11: five-cancer lines where the label and the ICD-11 prefix agree", "Cancer types in the file", "Patients with more than one cancer type", "Spearman: SHA patients vs GLOBOCAN incidence (mapped sites)", "Spearman: SHA patients vs GLOBOCAN 5-year prevalence", "Spearman: SHA county patients vs tracker cancer deaths by county"),
  Result = c(paste0(round(100 * lab_icd_agree / lab_icd, 1), "% (", format(lab_icd_agree, big.mark = ","), " of ", format(lab_icd, big.mark = ","), ")"), paste0(uniqueN(d$specific_cancer), " labels; ", types[gsite != "Other / not in GLOBOCAN list", .N], " map to a GLOBOCAN site"),
    paste0(round(100 * V[, .(k = uniqueN(specific_cancer)), by = cr_id][k > 1, .N] / all_pat, 1), "%"), round(rho_inc, 2), round(rho_prev, 2), round(rho_cty, 2)))
print(as.data.frame(chk)); print(as.data.frame(sexflag)); print(as.data.frame(agechk))

# save aggregates (no identifiers)
saveRDS(list(types = types, bysite = bysite, fcmp = fcmp, age_tab = age_tab, sex_tab = sex_tab, age_prev = age_prev, cty = cty, cty_tk = cty_tk, provider = provider, lvl = lvl, lvl5 = lvl5, stat = stat, trend = trend, proc = proc, cost5 = cost5,
  chk = chk, sexflag = sexflag, agechk = agechk, rho_inc = rho_inc, rho_prev = rho_prev, rho_cty = rho_cty, travel = travel, all_pat = all_pat, other_n = other_n, ann = ann), "Cache/sha_oncology_aggregates.rds")

# ---------------- workbook ------------------------------------------------------------------------------------------------------
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
for (n in c("SHA_onc_types", "SHA_onc_vs_GLOBOCAN", "SHA_onc_five_cancers", "SHA_onc_county", "SHA_onc_facility_cost", "SHA_onc_quality")) if (n %in% names(wb)) removeWorksheet(wb, n)
note <- data.frame(Note = c("Source: CEMA data warehouse, social-health-insuarance-oncology-claim (SHA oncology claims). 182,557 claim lines, Oct 2024 to Oct 2025, essentially Jan-Oct 2025; claims ramp up from February.",
  "Valid lines exclude REJECTED and DECLINE. Patients are distinct cr_id; a patient with several cancer types appears once per type. Annualised = distinct patients in the window x 1.2 (10 months), the same convention as the earlier SHA extracts; the ramp-up means this is conservative.",
  "SHA patients are people receiving oncology services paid by SHA (treated, largely prevalent patients), not new diagnoses. They are compared with GLOBOCAN incidence and 5-year prevalence.",
  "Colorectal* = the file's 'Intestinal cancer' label (includes anal and small-bowel codes); the five-cancer analysis uses ICD-11 2B90-2B92 for colorectal. No identifiers are stored in the project."))
w <- "SHA_onc_types"; addWorksheet(wb, w); writeData(wb, w, types %>% select(specific_cancer, gsite, patients, patients_annualised, share_of_patients, lines, claims, pct_female, median_age, top_icd4, top_icd4_share, n_icd4, approved_KES, mean_cost_per_patient_KES) %>% rename(`GLOBOCAN site` = gsite), headerStyle = hs)
writeData(wb, w, note, startRow = nrow(types) + 4, headerStyle = hs); setColWidths(wb, w, 1:14, 18); setColWidths(wb, w, 1, 40)
w <- "SHA_onc_vs_GLOBOCAN"; addWorksheet(wb, w); writeData(wb, w, bysite %>% rename(`GLOBOCAN site` = gsite, `SHA patients` = patients, `SHA patients annualised` = patients_annualised, `SHA rank` = sha_rank, `GLOBOCAN new cases` = g_inc, `GLOBOCAN 5-yr prevalence` = g_prev, `GLOBOCAN rank` = g_rank,
  `SHA patients per 100 new cases` = patients_per_100_new_cases, `SHA patients per 100 prevalent` = patients_per_100_prevalent), headerStyle = hs)
writeData(wb, w, data.frame(Result = c(paste0("Spearman rank correlation, SHA patients vs GLOBOCAN incidence: ", round(rho_inc, 2)), paste0("Spearman, SHA patients vs GLOBOCAN 5-year prevalence: ", round(rho_prev, 2)), paste0("SHA patients in cancer types not in the GLOBOCAN site list: ", other_n))), startRow = nrow(bysite) + 4, headerStyle = hs); setColWidths(wb, w, 1:9, 20)
w <- "SHA_onc_five_cancers"; addWorksheet(wb, w); writeData(wb, w, "Five cancers (ICD-11): SHA patients vs other sources", startRow = 1)
writeData(wb, w, fcmp %>% select(cancer, patients, patients_annualised, female, male, median_age, g_inc, g_prev, tracker_adj, khis_new, ihme_prev, per100_new, per100_prev, per100_tracker, per100_khis_new, approved_KES, mean_cost_per_patient_KES) %>%
  rename(Cancer = cancer, `SHA patients (10 mo)` = patients, `SHA patients annualised` = patients_annualised, Female = female, Male = male, `Median age` = median_age, `GLOBOCAN new cases` = g_inc, `GLOBOCAN 5-yr prevalence` = g_prev, `Tracker adjusted cases` = tracker_adj, `KHIS new 2025` = khis_new, `IHME prevalence` = ihme_prev,
  `SHA per 100 GLOBOCAN new` = per100_new, `SHA per 100 GLOBOCAN prevalent` = per100_prev, `SHA per 100 tracker adjusted` = per100_tracker, `SHA per 100 KHIS new` = per100_khis_new, `Approved KES` = approved_KES, `Mean KES per patient` = mean_cost_per_patient_KES), startRow = 2, headerStyle = hs)
writeData(wb, w, "Age distribution of patients (%)", startRow = 12); writeData(wb, w, age_tab %>% select(-patients) %>% pivot_wider(names_from = ageg, values_from = share), startRow = 13, headerStyle = hs)
writeData(wb, w, "Sex distribution of patients", startRow = 21); writeData(wb, w, sex_tab %>% select(-patients) %>% pivot_wider(names_from = gender, values_from = share), startRow = 22, headerStyle = hs)
writeData(wb, w, "All cancer types, age distribution of patients", startRow = 30); writeData(wb, w, as.data.frame(age_prev), startRow = 31, headerStyle = hs); setColWidths(wb, w, 1:17, 17)
w <- "SHA_onc_county"; addWorksheet(wb, w); writeData(wb, w, "Patients by patient county of residence (10-month distinct patients; annualised columns x1.2)", startRow = 1)
writeData(wb, w, cty_tk %>% select(-ckey) %>% rename(`Population 2025` = pop, `All cancers per 100,000 (annualised)` = all_per100k, `Tracker cancer deaths 2023-25` = tracker_cancer_deaths_3yr, `Death registration completeness (%)` = completeness), startRow = 2, headerStyle = hs)
writeData(wb, w, data.frame(Result = c(paste0("Spearman, SHA patients by county vs tracker cancer deaths by county: ", round(rho_cty, 2)), paste0("Patients treated outside their county of residence (pairs differing): ", travel, "%"))), startRow = nrow(cty_tk) + 5, headerStyle = hs)
writeData(wb, w, "By provider county", startRow = nrow(cty_tk) + 9); writeData(wb, w, as.data.frame(provider), startRow = nrow(cty_tk) + 10, headerStyle = hs); setColWidths(wb, w, 1:20, 17)
w <- "SHA_onc_facility_cost"; addWorksheet(wb, w); writeData(wb, w, "Patients by facility level and ownership", startRow = 1); writeData(wb, w, as.data.frame(lvl), startRow = 2, headerStyle = hs)
writeData(wb, w, "Five cancers: share of patients by facility level (%)", startRow = 12); writeData(wb, w, lvl5 %>% select(-patients) %>% pivot_wider(names_from = level, values_from = share), startRow = 13, headerStyle = hs)
writeData(wb, w, "Claim status", startRow = 21); writeData(wb, w, as.data.frame(stat), startRow = 22, headerStyle = hs)
writeData(wb, w, "Monthly trend", startRow = 37); writeData(wb, w, as.data.frame(trend), startRow = 38, headerStyle = hs)
writeData(wb, w, "Five cancers: approved cost", startRow = 54); writeData(wb, w, as.data.frame(cost5), startRow = 55, headerStyle = hs)
writeData(wb, w, "Top 15 SHA intervention codes", startRow = 63); writeData(wb, w, as.data.frame(proc), startRow = 64, headerStyle = hs); setColWidths(wb, w, 1:10, 20)
w <- "SHA_onc_quality"; addWorksheet(wb, w); writeData(wb, w, "Counter-checks of the cancer types and data quality", startRow = 1); writeData(wb, w, chk, startRow = 2, headerStyle = hs)
writeData(wb, w, "Sex plausibility", startRow = 11); writeData(wb, w, sexflag, startRow = 12, headerStyle = hs); writeData(wb, w, "Other checks", startRow = 20); writeData(wb, w, agechk, startRow = 21, headerStyle = hs)
writeData(wb, w, "Label vs ICD-11 concordance (top 20 types: most frequent ICD-11 code and its share)", startRow = 30); writeData(wb, w, as.data.frame(conc), startRow = 31, headerStyle = hs); setColWidths(wb, w, 1:6, 40)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE); cat("workbook updated\n")
