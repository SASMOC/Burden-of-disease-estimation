# Case estimates for the SHA oncology classes (Gynaecological, Head and neck, Haematological, Bone, Brain, GI, Urological, Lung, Kaposi, Breast).
# Sources per class: GLOBOCAN 2024 (site, allocated to sub-classes), SHA oncology claims (patients, annualised; entry rate), adjusted tracker
# (BoD methods M1, M1b, M2, M3; 2023-2025), KHIS aggregate (group level). Central estimate = median of the available estimates.
suppressMessages({library(tidyverse); library(data.table); library(openxlsx)})
source("R/00_setup.R"); source("R/01_helpers.R"); source("R/04_load_reference.R"); source("R/10_auto_update_bod.R")
options(width = 220)

# ---------------- class definition ---------------------------------------------------------------------------------------------------
cls <- tribble(
  ~grp, ~class, ~lab, ~icd, ~gsite, ~alloc,
  "Gynaecological", "Cervical cancer", "^Cervical cancer$", "^2c77", "Cervix uteri", "direct",
  "Gynaecological", "Ovarian cancer", "^Ovarian cancer$", "^2c73", "Ovary", "direct",
  "Gynaecological", "Endometrial carcinoma", "^Endometrial cancer$|^Uterine cancer$", "^2c76|^2c78", "Corpus uteri", "direct",
  "Gynaecological", "Gestational trophoblastic disease", "^Placental cancer$", "^2c75", NA, "none",
  "Head and neck", "Squamous cell cancers (oral, oro-/hypopharynx, larynx, nasal)", "^Oral cancer$|^Hypopharyngeal|^Laryngeal|^Oropharyngeal|^Nasal/sinus", "^2b6[^b7]|^2c23|^2c20", "HN", "direct",
  "Head and neck", "Nasopharyngeal cancer", "^Nasopharyngeal", "^2b6b", "Nasopharynx", "direct",
  "Adult haematological", "NHL: diffuse large B-cell", "^Diffuse large B-cell", "^2a81", "NHL", "sha",
  "Adult haematological", "Follicular lymphoma", "^Follicular lymphoma", "^2a80", "NHL", "sha",
  "Adult haematological", "NHL: Burkitt lymphoma", "^Burkitt", "^2a85", "NHL", "sha",
  "Adult haematological", "Classic Hodgkin lymphoma (incl. nodular lymphocyte-predominant)", "^Hodgkin", "^2b30", "Hodgkin lymphoma", "direct",
  "Adult haematological", "Acute myeloid leukaemia", "^Acute myeloid|^Therapy-related AML", "^2a60", "Leukaemia", "tracker",
  "Adult haematological", "Acute lymphoblastic leukaemia", "^Acute lymphoblastic", "^2a70", "Leukaemia", "tracker",
  "Adult haematological", "Chronic myeloid leukaemia", "^Chronic myeloid", "^2a20", "Leukaemia", "tracker",
  "Adult haematological", "Chronic lymphocytic leukaemia", "^CLL", "^2a82", "Leukaemia", "tracker",
  "Adult haematological", "Multiple myeloma", "^Multiple myeloma$|^Plasma cell neoplasm$", "^2a83", "Multiple myeloma", "direct",
  "Bone tumours", "Chordoma", "^Chordoma", NA, NA, "none",
  "Bone tumours", "Ewing sarcoma / mesenchymal chondrosarcoma", "^Ewing sarcoma", "^2b52", NA, "none",
  "Bone tumours", "Osteosarcoma / dedifferentiated chondrosarcoma", "^Osteosarcoma|^Chondrosarcoma", "^2b51|^2b50", NA, "none",
  "Brain tumours", "Low-grade glioma / oligodendroglioma (and anaplastic gliomas)", "^Glioma$|^Glioma \\(spinal", "^2a00", "Brain CNS", "tracker",
  "Brain tumours", "Glioblastoma", "^Glioblastoma", "^2a00", "Brain CNS", "tracker",
  "Brain tumours", "Medulloblastoma / PNET", "^Medulloblastoma|^Primitive neuroectodermal|^Embryonal brain", "^2a00", "Brain CNS", "tracker",
  "Gastrointestinal", "Oesophageal and gastro-oesophageal junction", "^Esophageal", "^2b70", "Oesophagus", "direct",
  "Gastrointestinal", "Colon cancer", "^NOMATCH$", "^2b90", "Colorectum", "sha",
  "Gastrointestinal", "Rectal cancer", "^NOMATCH$", "^2b91|^2b92", "Colorectum", "sha",
  "Gastrointestinal", "Anal carcinoma", "^Anal", "^2b80", NA, "none",
  "Gastrointestinal", "Gastric cancer", "^Gastric", "^2b72", "Stomach", "direct",
  "Gastrointestinal", "Gallbladder carcinoma / bile duct (cholangiocarcinoma)", "^Gallbladder|^Bile duct", "^2c13|^2c17", "Gallbladder", "direct",
  "Urological", "Prostate cancer", "^Prostate", "^2c82", "Prostate", "direct",
  "Urological", "Renal cell carcinoma", "^Renal pelvis", "^2c90", "Kidney", "direct",
  "Urological", "Bladder cancer", "^Bladder", "^2c94", "Bladder", "direct",
  "Urological", "Testicular carcinoma", "^Testicular", "^2c80", "Testis", "direct",
  "Lung and thoracic", "Lung cancer (NSCLC + SCLC)", "^Lung cancer", "^2c25", "Lung", "direct",
  "Lung and thoracic", "Mesothelioma", "^Pleural cancer", "^2c26", NA, "none",
  "Skin", "Kaposi sarcoma", "^Kaposi", "^2b57", "Kaposi sarcoma", "direct",
  "Breast", "Breast cancer", "^Breast", "^2c6", "Breast", "direct")

# ---------------- GLOBOCAN ------------------------------------------------------------------------------------------------------------
gl <- read.xlsx("Cancer_case_estimates.xlsx", "All_cancers_Kenya", sep.names = " ") %>% filter(!is.na(rank)) %>% transmute(gsite = cancer, g_inc = new_cases, g_death = deaths, g_prev = prevalent_5yr)
gl <- bind_rows(gl, tibble(gsite = "HN", g_inc = sum(gl$g_inc[gl$gsite %in% c("Lip, oral cavity", "Larynx", "Hypopharynx", "Oropharynx")]),
                           g_death = sum(gl$g_death[gl$gsite %in% c("Lip, oral cavity", "Larynx", "Hypopharynx", "Oropharynx")]),
                           g_prev = sum(gl$g_prev[gl$gsite %in% c("Lip, oral cavity", "Larynx", "Hypopharynx", "Oropharynx")], na.rm = TRUE)))

# ---------------- SHA claims: patients and entry rate by class -----------------------------------------------------------------------
src <- Sys.getenv("ONC_CLAIMS_CSV"); stopifnot(nzchar(src))
d <- fread(src, select = c("cr_id", "admission_date", "status", "icd_codes", "specific_cancer"))
d[, `:=`(ad = as.Date(admission_date, "%d/%m/%Y"), icd4 = tolower(substr(icd_codes, 1, 4)))]
d <- d[!status %in% c("REJECTED", "DECLINE") & !is.na(ad)]; d[, ym := format(ad, "%Y-%m")]
shared <- c("2a00", "2a81", "2a85", "2b30", "2a80", "2a60", "2a82", "2a83")  # ICD-shared with other labels: use the label only
sha <- map_dfr(seq_len(nrow(cls)), function(i) {
  lab_hit <- grepl(cls$lab[i], d$specific_cancer, ignore.case = FALSE)
  icd_hit <- if (is.na(cls$icd[i]) || grepl("2a00|2a81|2a85|2b30|2a80|2a60|2a82|2a83|2a70|2a20", cls$icd[i])) FALSE else grepl(cls$icd[i], d$icd4, perl = TRUE)
  x <- d[lab_hit | icd_hit]
  if (!nrow(x)) return(tibble(class = cls$class[i], sha_patients = 0, sha_annual = 0, sha_entry = 0))
  p <- x[, .(ym = min(ym)), by = cr_id]
  tibble(class = cls$class[i], sha_patients = uniqueN(x$cr_id), sha_annual = round(uniqueN(x$cr_id) * 12 / 10),
         sha_entry = round(mean(c(sum(p$ym == "2025-07"), sum(p$ym == "2025-08"), sum(p$ym == "2025-09"))) * 12))
})
# all SHA patients by GLOBOCAN site (for sub-class allocation): from the saved aggregates
a <- readRDS("Cache/sha_oncology_aggregates.rds")
sha_site <- a$bysite %>% transmute(gsite, sha_site_patients = patients)

# ---------------- tracker: adjusted cases (M1, M1b, M2, M3 median, 2023-2025 average) for every cancer ICD-11 code --------------------
store <- readRDS(BOD_STORE); years <- 2023:2025; r <- bod_reference(years)
rec <- store %>% filter(Year %in% years, !is.na(county), !is.na(Final_Code), grepl("^2[a-d]", tolower(Final_Code))) %>% mutate(cond = tolower(substr(Final_Code, 1, 4)))
res <- map_dfr(years, function(y) bod_classical(copy(rec[rec$Year == y, ]), r, y) %>% mutate(Year = y))
tk <- res %>% mutate(cond = tolower(cond)) %>% group_by(cond, Year, method) %>% summarise(cases = sum(cases), deaths = sum(deaths), .groups = "drop") %>%
  filter(method %in% c("M1_Facility", "M1b_Level4_6", "M2_Catchment", "M3_BedCapacity")) %>%
  group_by(cond, Year) %>% summarise(cases = median(cases), deaths = median(deaths), .groups = "drop") %>%
  group_by(cond) %>% summarise(tk_cases = sum(cases) / length(years), tk_deaths = sum(deaths) / length(years), .groups = "drop")
raw_n <- rec %>% filter(mode == "Morbidity") %>% count(cond, name = "tk_raw_events")
tk_cls <- map_dfr(seq_len(nrow(cls)), function(i) {
  if (is.na(cls$icd[i])) return(tibble(class = cls$class[i], tk_cases = NA_real_, tk_deaths = NA_real_))
  hit <- tk %>% filter(grepl(cls$icd[i], cond, perl = TRUE)); tibble(class = cls$class[i], tk_cases = sum(hit$tk_cases), tk_deaths = sum(hit$tk_deaths))
})
# classes that share one ICD code (2A00 brain; 2A81/2A85 NHL) split the code by SHA patient share
share_split <- function(df, key) df %>% group_by(.data[[key]]) %>% mutate(w = ifelse(sum(sha_patients) > 0, sha_patients / sum(sha_patients), 1 / n())) %>% ungroup()
brain <- c("Low-grade glioma / oligodendroglioma (and anaplastic gliomas)", "Glioblastoma", "Medulloblastoma / PNET")

est <- cls %>% left_join(sha, "class") %>% left_join(tk_cls, "class")
bw <- est %>% filter(class %in% brain) %>% mutate(w = sha_patients / sum(sha_patients))
est <- est %>% left_join(bw %>% dplyr::select(class, w), "class") %>% mutate(tk_cases = ifelse(!is.na(w), tk_cases * w, tk_cases), tk_deaths = ifelse(!is.na(w), tk_deaths * w, tk_deaths)) %>% dplyr::select(-w)

# ---------------- GLOBOCAN allocation to sub-classes -----------------------------------------------------------------------------------
est <- est %>% left_join(gl, "gsite")
sub <- est %>% filter(alloc %in% c("sha", "tracker")) %>% left_join(sha_site, "gsite") %>% group_by(gsite) %>%
  mutate(w = if (first(alloc) == "sha") sha_patients / ifelse(first(gsite) == "Colorectum", sum(sha_patients), first(sha_site_patients)) else tk_cases / sum(tk_cases, na.rm = TRUE)) %>% ungroup()
# SHA-share allocation uses all SHA patients in the GLOBOCAN site as the denominator (so unlisted sub-types keep their share)
est <- est %>% left_join(sub %>% dplyr::select(class, w), "class") %>%
  mutate(globocan_new = case_when(alloc == "direct" ~ g_inc, TRUE ~ NA_real_),
         globocan_deaths = case_when(alloc == "direct" ~ g_death, TRUE ~ NA_real_),
         globocan_prev5 = case_when(alloc == "direct" ~ g_prev, TRUE ~ NA_real_))
# Lung split: NSCLC 85% / SCLC 15% (external assumption, not data) added as two memo rows below
# ---------------- KHIS aggregate (group level; new + revisit visits) ---------------------------------------------------------------------
khis <- tribble(~grp, ~khis_visits_2025, "Head and neck", 3319, "Adult haematological", 2469, "Gastrointestinal", 7531 + 2410 + 3035, "Gynaecological", 9335 + 1041, "Urological", 9264, "Lung and thoracic", 92, "Breast", 15141)
vpn <- median(c(15141 / 2234, 9335 / 1700, 9264 / 1238, 3035 / 522, 702 / 187))   # visits (new+revisit) per new case, five cancers
cat("visits per new case (median, five cancers):", round(vpn, 2), "\n")
est <- est %>% left_join(khis, "grp") %>% mutate(khis_implied_new = round(khis_visits_2025 / vpn))

# ---------------- central estimate ---------------------------------------------------------------------------------------------------
est <- est %>% rowwise() %>% mutate(v = list(c(globocan_new, round(tk_cases), sha_entry)[!is.na(c(globocan_new, round(tk_cases), sha_entry)) & c(globocan_new, round(tk_cases), sha_entry) > 0]),
  central = if (length(v)) round(median(v)) else NA_real_, low = if (length(v)) min(v) else NA_real_, high = if (length(v)) max(v) else NA_real_, n_src = length(v)) %>% ungroup() %>% dplyr::select(-v)
est <- est %>% mutate(tk_cases = round(tk_cases), tk_deaths = round(tk_deaths),
  basis = case_when(n_src == 0 ~ "no data in any source", n_src == 1 ~ "single source", TRUE ~ paste0("median of ", n_src, " sources")))
out <- est %>% transmute(Group = grp, Class = class, `GLOBOCAN new cases (site-level only)` = globocan_new, `Tracker adjusted cases a year (2023-2025)` = tk_cases, `SHA first-time patients a year (Jul-Sep 2025 x12)` = sha_entry,
  `SHA patients Jan-Oct 2025 (observed)` = sha_patients, `GLOBOCAN deaths (site-level only)` = globocan_deaths, `Tracker adjusted deaths a year` = tk_deaths, `GLOBOCAN 5-yr prevalent (site-level only)` = globocan_prev5)
print(as.data.frame(out %>% dplyr::select(1:6)), right = FALSE)
saveRDS(list(out = out, tk = tk), "Cache/cancer_oncology_classes.rds")
notes <- tibble(Note = c(
  "Only observed or directly computed values are shown; there is no central estimate, median, allocated GLOBOCAN share, KHIS conversion or lung histology split.",
  "Tracker adjusted = median of M1, M1b, M2, M3 per year per ICD-11 code, averaged over 2023-2025. SHA first-time patients = patients first seen in the claims in Jul, Aug, Sep 2025, averaged and x12. SHA observed = distinct patients with an approved claim Jan-Oct 2025.",
  "GLOBOCAN is shown only where the class is a GLOBOCAN site. Sub-classes (e.g. lymphoma types, leukaemia types, brain types, colon vs rectum, NSCLC/SCLC) and classes with no GLOBOCAN site are blank.",
  "Tracker ICD-11 codes 2A00, 2A81 and 2A85 serve several classes; the tracker figure for brain classes is split by SHA patient share, and Burkitt takes all of 2A85 (includes mantle cell).",
  "Chordoma has no data in any source. Anaplastic glioma, ependymoma and nodular lymphocyte-predominant Hodgkin are not coded separately and sit inside glioma, medulloblastoma or classic Hodgkin."))
wb <- loadWorkbook("Cancer_case_estimates.xlsx"); hs <- createStyle(textDecoration = "bold", fgFill = "#D9E2F3", wrapText = TRUE)
if ("Oncology_classes" %in% names(wb)) removeWorksheet(wb, "Oncology_classes"); addWorksheet(wb, "Oncology_classes")
writeData(wb, "Oncology_classes", "Estimated cases a year by SHA oncology class (Kenya)", startRow = 1)
writeData(wb, "Oncology_classes", out, startRow = 2, headerStyle = hs)
r5 <- nrow(out) + 5; writeData(wb, "Oncology_classes", "Method and caveats", startRow = r5); writeData(wb, "Oncology_classes", notes, startRow = r5 + 1, headerStyle = hs)
setColWidths(wb, "Oncology_classes", 1:14, c(22, 52, rep(15, 12))); freezePane(wb, "Oncology_classes", firstActiveRow = 3, firstActiveCol = 3)
ord <- names(wb); neworder <- append(setdiff(ord, "Oncology_classes"), "Oncology_classes", after = match("Seven_source_comparison", ord)); worksheetOrder(wb) <- match(neworder, ord)
saveWorkbook(wb, "Cancer_case_estimates.xlsx", overwrite = TRUE); cat("workbook updated\n")
